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

import mediathek.swing.swingCoroutineScope
import mediathek.controller.starter.DownloadServices
import mediathek.daten.DatenFilm
import mediathek.daten.DatenPset
import mediathek.daten.ProgramSetRepository
import mediathek.daten.abo.AboServices
import mediathek.daten.blacklist.BlacklistServices
import mediathek.daten.watchlist.WatchlistServices
import mediathek.filmlisten.FilmCatalog
import mediathek.gui.actions.CreateNewAboAction
import mediathek.gui.dialog.MissingProgramSetDialog
import mediathek.gui.tabs.tab_film.JDownloadHelper
import mediathek.gui.tabs.tab_film.PyLoadHelper
import mediathek.gui.tabs.tab_film.actions.FilmUiActions
import mediathek.gui.tabs.tab_film.table.FilmTableButtonClickHandler
import mediathek.tool.GuiFunktionenProgramme
import mediathek.tool.ProgramSetExporter
import mediathek.tool.ReplacementRules
import java.awt.event.MouseAdapter
import java.awt.event.MouseEvent
import javax.swing.JFrame
import javax.swing.JTable
import javax.swing.JPopupMenu

/**
 * Implements the context menu for tab film.
 */
class TableContextMenuHandler(
    private val host: Host,
) : MouseAdapter() {
    interface Host {
        fun table(): JTable
        fun downloads(): DownloadServices
        fun programSets(): ProgramSetRepository
        fun filmCatalog(): FilmCatalog
        fun abos(): AboServices
        fun watchlist(): WatchlistServices
        fun replacementRules(): ReplacementRules
        fun blacklist(): BlacklistServices
        fun programSetExporter(): ProgramSetExporter
        fun getCurrentlySelectedFilm(): DatenFilm?
        fun getFilm(row: Int): DatenFilm?
        fun playSelectedFilm()
        fun saveSelectedFilm()
        fun startFilmWithPset(pSet: DatenPset)
        fun setSelectionUpdatesSuspended(suspended: Boolean)
        fun showFilmInfo()
        fun ownerFrame(): JFrame
        fun actions(): FilmUiActions
    }

    private val uiScope = swingCoroutineScope()
    private val filmTableButtonClickHandler = FilmTableButtonClickHandler(host, host.downloads())
    private val createAboAction = CreateNewAboAction(
        host.programSets(),
        host.filmCatalog(),
        host.abos(),
        host.replacementRules(),
        { host.ownerFrame() },
        { parent ->
            MissingProgramSetDialog.ensureAboProgramSetAvailable(parent, host.programSets()) { importParent, standardSets ->
                GuiFunktionenProgramme.addSetVorlagen(
                    importParent,
                    host.programSets(),
                    standardSets,
                    true,
                    host.programSetExporter(),
                )
            }
        },
    )
    private fun aboActions(target: () -> DatenFilm?) = FilmAboAndBlacklistContextActions(
        host,
        host.abos(),
        host.blacklist(),
        { film, withTitle ->
            createAboAction.createAbo(
                aboname = film.thema,
                filmSender = film.sender,
                filmThema = film.thema,
                filmTitel = if (withTitle) film.title else "",
            )
        },
        target,
    )
    private val filmWatchlistContextActions = FilmWatchlistContextActions(host.watchlist())
    private val jDownloadHelper = JDownloadHelper(host.ownerFrame())
    private val pyLoadHelper = PyLoadHelper(host.ownerFrame())
    private val filmSpecificContextMenuBuilder = FilmSpecificContextMenuBuilder(host, jDownloadHelper, pyLoadHelper)
    private val filmFileAndDuplicateContextActions =
        FilmFileAndDuplicateContextActions(host, host.filmCatalog(), host.blacklist(), uiScope)
    private val gestures = FilmTableGestures(
        host.table(), host::getFilm, filmTableButtonClickHandler::isButtonColumn,
        filmTableButtonClickHandler::handleButtonClick, ::createPopup,
    )

    private fun createPopup(film: DatenFilm, target: () -> DatenFilm?): JPopupMenu =
        FilmContextMenuBuilder(
            host,
            host.programSets(),
            aboActions(target),
            filmWatchlistContextActions,
            filmSpecificContextMenuBuilder,
            FilmPrintAndHistoryContextActions(host, target)::addActions,
            filmFileAndDuplicateContextActions::addActions,
        ).createContextMenu(film)

    override fun mouseClicked(event: MouseEvent) {
        if (event.button == MouseEvent.BUTTON1 && event.clickCount > 1) host.showFilmInfo()
    }

    override fun mousePressed(event: MouseEvent) = gestures.press(event)
    override fun mouseReleased(event: MouseEvent) = gestures.release(event)
}
