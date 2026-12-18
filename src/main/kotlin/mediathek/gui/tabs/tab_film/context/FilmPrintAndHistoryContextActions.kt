/*
 * Copyright (c) 2026 derreisende77.
 * This code was developed as part of the MediathekView project https://github.com/mediathekview/MediathekView
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */

package mediathek.gui.tabs.tab_film.context

import mediathek.controller.history.FilmSeenHistoryController
import mediathek.daten.DatenFilm
import mediathek.gui.tabs.actions.MarkSingleFilmAsSeenAction
import mediathek.gui.tabs.actions.MarkSingleFilmAsUnseenAction
import mediathek.gui.tabs.actions.hasBeenSeenInHistory
import org.apache.logging.log4j.LogManager
import java.awt.event.ActionEvent
import java.awt.event.ActionListener
import java.awt.print.PrinterException
import javax.swing.JMenuItem
import javax.swing.JPopupMenu
import javax.swing.SwingUtilities

class FilmPrintAndHistoryContextActions(
    private val host: TableContextMenuHandler.Host,
    private val popupTarget: () -> DatenFilm?,
) {
    private val history = FilmSeenHistoryController.writer
    private val unseenAction = MarkSingleFilmAsUnseenAction { currentTarget(seen = true) }
    private val seenAction = MarkSingleFilmAsSeenAction { currentTarget(seen = false) }
    private val printActionListener = PrintActionListener()

    fun addActions(popupMenu: JPopupMenu, selectedFilm: DatenFilm?) {
        val printTableMenuItem = JMenuItem("Tabelle drucken")
        printTableMenuItem.addActionListener(printActionListener)
        popupMenu.add(printTableMenuItem)

        popupMenu.add(host.actions().showFilmInformation)
        selectedFilm?.let { film -> setupHistoryContextActions(popupMenu, film) }
    }

    // A command may have arrived after the popup was built.
    private fun currentTarget(seen: Boolean): DatenFilm? {
        val film = popupTarget() ?: return null
        if (history.isPending(film)) return null
        if (film.seenHistoryAnnotationEpoch != FilmSeenHistoryController.revision) {
            // Validate and apply this click in one ordered command, without blocking Swing.
            history.markIfUnchanged(film, seen)
            return null
        }
        return film.takeIf { hasBeenSeenInHistory(it) == seen }
    }

    private fun currentState(film: DatenFilm): Boolean? {
        if (history.isPending(film) || film.seenHistoryAnnotationEpoch != FilmSeenHistoryController.revision) {
            return null
        }
        return hasBeenSeenInHistory(film)
    }

    internal fun setupHistoryContextActions(popupMenu: JPopupMenu, film: DatenFilm) {
        if (film.isLivestream) return
        val state = currentState(film)
        if (state != null) {
            popupMenu.add(if (state) unseenAction else seenAction)
            return
        }

        // A reset or a commit on a duplicate may precede the displayed row refresh.
        // Keep the listener installed so the gesture guard still wraps it after the read.
        val item = JMenuItem("Verlauf wird aktualisiert …")
        item.isEnabled = false
        var resolved: Boolean? = null
        item.addActionListener { event ->
            val seen = resolved ?: return@addActionListener
            (if (seen) unseenAction else seenAction).actionPerformed(event)
        }
        popupMenu.add(item)
        fun refresh() {
            history.readFilm(film) { seen, revision ->
                SwingUtilities.invokeLater {
                    if (popupTarget() !== film) return@invokeLater
                    if (revision != FilmSeenHistoryController.revision || history.isPending(film)) {
                        refresh()
                        return@invokeLater
                    }
                    if (seen == null) {
                        item.text = "Verlauf nicht verfügbar"
                    } else {
                        resolved = seen
                        item.text = (if (seen) unseenAction else seenAction).getValue(javax.swing.Action.NAME) as String
                        item.isEnabled = true
                    }
                }
            }
        }
        refresh()
    }

    private inner class PrintActionListener : ActionListener {
        override fun actionPerformed(event: ActionEvent?) {
            try {
                host.table().print()
            } catch (ex: PrinterException) {
                logger.error(ex)
            }
        }
    }

    private companion object {
        private val logger = LogManager.getLogger()
    }
}
