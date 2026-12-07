package mediathek.gui.tabs.tab_downloads

import mediathek.config.application.ApplicationConfiguration
import mediathek.controller.DownloadColumn
import javax.swing.JCheckBoxMenuItem
import javax.swing.JMenuItem
import javax.swing.JPopupMenu
import javax.swing.RowSorter
import javax.swing.SortOrder
import javax.swing.event.PopupMenuEvent
import javax.swing.event.PopupMenuListener

/** Keeps the existing downloads column order, widths and sort key readable by older versions. */
internal class DownloadsTableColumns(
    private val table: DownloadsTable,
    private val configuration: ApplicationConfiguration,
) {
    fun load() {
        val parts = configuration.downloadTableColumnConfiguration.split('|')
        val widths = parts.getOrNull(0)?.let(::parseColumns)
        val order = parts.getOrNull(1)?.let(::parseColumns)
        val columns = DownloadColumn.entries.indices.toSet()
        if (parts.size == 4 && widths != null && order != null && order.toSet() == columns) {
            applyColumns(widths, order)
            val index = parts[2].toIntOrNull()
            val sortOrder = when (parts[3]) {
                "ASCENDING" -> SortOrder.ASCENDING
                "DESCENDING" -> SortOrder.DESCENDING
                else -> null
            }
            val key = if (index != null && index in columns && sortOrder != null && sortable(index)) {
                RowSorter.SortKey(index, sortOrder)
            } else {
                null
            }
            table.rowSorter.sortKeys = listOfNotNull(key)
            table.calculateRowHeight()
        } else {
            reset()
        }
    }

    fun save() {
        val widths = DownloadColumn.entries.joinToString(",") { columnWidth(it.index).toString() }
        val order = DownloadColumn.entries.indices.joinToString(",") { table.convertColumnIndexToModel(it).toString() }
        val sortKey = table.rowSorter.sortKeys.firstOrNull()
        configuration.downloadTableColumnConfiguration =
            "$widths|$order|${sortKey?.column ?: ""}|${sortKey?.sortOrder?.name.orEmpty()}"
        configuration.downloadTableShowSenderIcons = table.showSenderIcons
        configuration.downloadTableUseSmallSenderIcons = table.useSmallSenderIcons
    }

    fun installMenu() {
        val popup = JPopupMenu()
        popup.addPopupMenuListener(object : PopupMenuListener {
            override fun popupMenuWillBecomeVisible(event: PopupMenuEvent) {
                populateMenu(popup)
            }

            override fun popupMenuWillBecomeInvisible(event: PopupMenuEvent) = Unit

            override fun popupMenuCanceled(event: PopupMenuEvent) = Unit
        })
        populateMenu(popup)
        table.tableHeader.componentPopupMenu = popup
    }

    private fun populateMenu(popup: JPopupMenu) {
        popup.removeAll()
        for (column in DownloadColumn.entries) {
            if (column in menuExcludedColumns) continue
            popup.add(checkBox(column.title, columnWidth(column.index) > 0) { show ->
                setVisible(column.index, show)
            })
        }
        popup.addSeparator()
        popup.add(checkBox("Buttons anzeigen", columnWidth(DownloadColumn.BUTTON_START.index) > 0) { show ->
            setVisible(DownloadColumn.BUTTON_START.index, show)
            setVisible(DownloadColumn.BUTTON_DELETE.index, show)
        })
        popup.addSeparator()
        popup.add(checkBox("Sendericons anzeigen", table.showSenderIcons) {
            table.showSenderIcons = it
            table.calculateRowHeight()
            table.repaint()
        })
        popup.add(checkBox("Kleine Sendericons anzeigen", table.useSmallSenderIcons) {
            table.useSmallSenderIcons = it
            table.calculateRowHeight()
            table.repaint()
        })
        popup.addSeparator()
        popup.add(checkBox("Zeilen umbrechen", table.lineBreak) {
            table.lineBreak = it
            configuration.downloadTableLineBreak = it
            table.calculateRowHeight()
            table.repaint()
        })
        popup.addSeparator()
        popup.add(JMenuItem("Spalten zurücksetzen").apply { addActionListener { reset() } })
    }

    private fun checkBox(title: String, checked: Boolean, update: (Boolean) -> Unit): JCheckBoxMenuItem =
        JCheckBoxMenuItem(title, checked).apply { addActionListener { update(isSelected) } }

    private fun reset() {
        applyColumns(DownloadColumn.entries.map(::defaultWidth), DownloadColumn.entries.map { it.index })
        table.rowSorter.sortKeys = emptyList()
        table.calculateRowHeight()
    }

    private fun columnWidth(index: Int): Int =
        table.columnModel.getColumn(table.convertColumnIndexToView(index)).width

    private fun setVisible(index: Int, visible: Boolean) {
        val width = columnWidth(index)
        setWidth(index, if (visible) width.takeIf { it > 0 } ?: 100 else 0)
    }

    private fun applyColumns(widths: List<Int>, order: List<Int>) {
        for ([index, width] in widths.withIndex()) setWidth(index, width)
        for ([view, model] in order.withIndex()) {
            table.columnModel.moveColumn(table.convertColumnIndexToView(model), view)
        }
    }

    private fun setWidth(index: Int, width: Int) {
        val column = table.columnModel.getColumn(table.convertColumnIndexToView(index))
        if (width > 0) {
            column.maxWidth = 3000
            column.minWidth = 10
        } else {
            column.minWidth = 0
            column.maxWidth = 0
        }
        column.preferredWidth = width.coerceIn(column.minWidth, column.maxWidth)
        column.width = column.preferredWidth
    }

    private fun parseColumns(value: String): List<Int>? {
        val parts = value.split(',')
        if (parts.size != DownloadColumn.COUNT) return null
        val values = parts.mapNotNull(String::toIntOrNull)
        return values.takeIf { it.size == parts.size }
    }

    private fun sortable(index: Int): Boolean =
        index != DownloadColumn.BUTTON_START.index && index != DownloadColumn.BUTTON_DELETE.index

    private fun defaultWidth(column: DownloadColumn): Int =
        when (column) {
            DownloadColumn.FILM_URL, DownloadColumn.RTMP_URL, DownloadColumn.SUBTITLE_URL,
            DownloadColumn.PROGRAM, DownloadColumn.PROGRAM_INVOCATION, DownloadColumn.PROGRAM_INVOCATION_ARRAY,
            DownloadColumn.PROGRAM_RESTART, DownloadColumn.DOWNLOAD_MANAGER, DownloadColumn.TARGET_FILE_NAME,
            DownloadColumn.TARGET_PATH, DownloadColumn.TYPE, DownloadColumn.SOURCE, DownloadColumn.DEFERRED,
            DownloadColumn.HISTORY_URL, DownloadColumn.REF, DownloadColumn.SPOTLIGHT, DownloadColumn.INFO_FILE,
            DownloadColumn.SUBTITLE, DownloadColumn.INTERRUPTED,
            -> 0

            DownloadColumn.NUMBER, DownloadColumn.FILM_NUMBER -> 75
            DownloadColumn.BUTTON_START, DownloadColumn.BUTTON_DELETE,
            DownloadColumn.HIGH_QUALITY, DownloadColumn.SUBTITLE_AVAILABLE,
            -> 50

            DownloadColumn.TITLE -> 250
            DownloadColumn.ABO, DownloadColumn.TOPIC -> 150
            DownloadColumn.DATE, DownloadColumn.TIME, DownloadColumn.SIZE, DownloadColumn.BANDWIDTH,
            DownloadColumn.SENDER, DownloadColumn.PROGRESS, DownloadColumn.REMAINING_TIME,
            DownloadColumn.DURATION, DownloadColumn.GEO,
            -> 100

            else -> 200
        }

    private companion object {
        val menuExcludedColumns = setOf(
            DownloadColumn.BUTTON_START, DownloadColumn.BUTTON_DELETE, DownloadColumn.REF, DownloadColumn.RTMP_URL,
        )
    }
}
