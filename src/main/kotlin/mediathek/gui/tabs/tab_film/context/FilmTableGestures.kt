package mediathek.gui.tabs.tab_film.context

import mediathek.daten.DatenFilm
import mediathek.gui.tabs.tab_film.table.PENDING_FILM_REMOVALS
import mediathek.gui.tabs.tab_film.table.PendingRemoval
import java.awt.event.ActionEvent
import java.awt.event.MouseEvent
import javax.swing.*

/** A view coordinate alone cannot identify a film across a sort or reload. */
internal class FilmTableGestures(
    private val table: JTable,
    private val filmAt: (Int) -> DatenFilm?,
    private val isButton: (Int) -> Boolean,
    private val click: (Int, Int) -> Unit,
    private val createPopup: (DatenFilm, () -> DatenFilm?) -> JPopupMenu,
) {
    private class Press(val row: Int, val column: Int, val modelColumn: Int, val film: DatenFilm)
    private var pressed: Press? = null
    private var popupPress: Pair<Int, DatenFilm>? = null
    private var popup: JPopupMenu? = null
    private var popupFilm: DatenFilm? = null

    init {
        table.model.addTableModelListener { invalidate() }
        table.addPropertyChangeListener("model") { invalidate() }
        table.addPropertyChangeListener(PENDING_FILM_REMOVALS) {
            if (popup != null && !isSelected(popupFilm)) closePopup()
        }
        table.selectionModel.addListSelectionListener {
            if (popup != null && !isSelected(popupFilm)) closePopup()
        }
    }

    private fun invalidate() {
        popupPress = null
        pressed = null
        closePopup()
    }

    private fun closePopup() {
        val old = popup ?: return
        popup = null
        popupFilm = null
        old.isVisible = false
        // Disarm queued clicks without disabling shared toolbar actions.
        disarm(old)
    }

    // A listener already captured by Swing can run even after its item is disabled.
    // Keep toolbar actions intact and guard only the popup's delegates.
    private fun guardCallbacks(menu: JPopupMenu, valid: () -> Boolean) {
        for (item in menu.components) {
            if (item is JMenu) {
                guardCallbacks(item.popupMenu, valid)
            } else if (item is JMenuItem) {
                val action = item.action
                for (listener in item.actionListeners) {
                    if (listener === action) continue
                    item.removeActionListener(listener)
                    item.addActionListener { event -> if (valid()) listener.actionPerformed(event) }
                }
                if (action != null) {
                    val label = item.text
                    item.action = object : Action by action {
                        // Keep Swing's enabled-state check on the wrapper.
                        override fun accept(sender: Any?): Boolean = super.accept(sender)

                        override fun actionPerformed(event: ActionEvent?) {
                            if (valid() && action.isEnabled) action.actionPerformed(event)
                        }
                    }
                    item.text = label
                }
            }
        }
    }

    private fun disarm(menu: JPopupMenu) {
        for (item in menu.components) {
            if (item is JMenu) disarm(item.popupMenu)
            if (item is JMenuItem) {
                item.action = null
                item.isEnabled = false
            }
        }
    }

    private fun isSelected(film: DatenFilm?): Boolean = film != null &&
        table.selectedRowCount == 1 && filmAt(table.selectedRow) === film &&
        (table.getClientProperty(PENDING_FILM_REMOVALS) as? PendingRemoval)?.films?.contains(film) != true

    fun press(event: MouseEvent) {
        invalidate()
        if (event.isPopupTrigger) return showPopup(event)
        val row = table.rowAtPoint(event.point)
        if (row < 0) return
        if (SwingUtilities.isRightMouseButton(event) || event.isControlDown) {
            popupPress = filmAt(row)?.let { row to it }
        }
        if (!SwingUtilities.isLeftMouseButton(event) || event.clickCount != 1) return
        val column = table.columnAtPoint(event.point)
        if (column < 0 || !isButton(column)) return
        val film = filmAt(row) ?: return
        pressed = Press(row, column, table.convertColumnIndexToModel(column), film)
    }

    fun release(event: MouseEvent) {
        val start = pressed
        pressed = null
        val context = popupPress
        popupPress = null
        if (event.isPopupTrigger) {
            // Windows triggers the menu on release, after a possible model change.
            if (context != null && table.rowAtPoint(event.point) == context.first &&
                filmAt(context.first) === context.second
            ) showPopup(event)
            return
        }
        if (start == null || !SwingUtilities.isLeftMouseButton(event) || event.clickCount != 1) return
        if (table.rowAtPoint(event.point) == start.row && table.columnAtPoint(event.point) == start.column &&
            table.convertColumnIndexToModel(start.column) == start.modelColumn && isSelected(start.film) &&
            filmAt(start.row) === start.film
        ) click(start.row, start.column)
    }

    private fun showPopup(event: MouseEvent) {
        val row = table.rowAtPoint(event.point)
        if (row < 0) return
        val menu = menuFor(row) ?: return
        menu.show(event.component, event.x, event.y)
    }

    internal fun menuFor(row: Int): JPopupMenu? {
        invalidate()
        val film = filmAt(row) ?: return null
        table.setRowSelectionInterval(row, row)
        if (!isSelected(film)) return null
        popupFilm = film
        lateinit var menu: JPopupMenu
        fun valid() = popup === menu && isSelected(film) && filmAt(row) === film
        menu = createPopup(film) { film.takeIf { valid() } }
        guardCallbacks(menu, ::valid)
        popup = menu
        return menu
    }
}
