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

package mediathek.mainwindow

import mediathek.controller.starter.DownloadServices
import mediathek.daten.DatenFilm
import mediathek.daten.ProgramSetRepository
import mediathek.gui.actions.UrlHyperlinkAction
import mediathek.gui.dialog.add_download.DialogAddDownload
import mediathek.gui.tabs.tab_film.startDownloads
import mediathek.gui.tabs.tab_online_search.OnlineSearchFilmAdapter
import mediathek.gui.tabs.tab_online_search.OnlineSearchHost
import mediathek.gui.tabs.tab_online_search.OnlineSearchResult
import mediathek.tool.ProgramSetExporter
import javax.swing.JFrame

class MainWindowOnlineSearchHost(
    private val programSets: ProgramSetRepository,
    private val downloads: DownloadServices,
    private val programSetExporter: ProgramSetExporter,
    private val ownerFrame: JFrame,
    private val updateCurrentFilm: (DatenFilm?) -> Unit,
    private val showFilmInfoAction: Runnable,
) : OnlineSearchHost {
    override fun updateCurrentResult(result: OnlineSearchResult?) {
        updateCurrentFilm(result?.toDatenFilm())
    }

    override fun showFilmInfo(result: OnlineSearchResult) {
        updateCurrentResult(result)
        showFilmInfoAction.run()
    }

    override fun startDownload(results: List<OnlineSearchResult>) {
        startDownloads(
            programSets,
            downloads,
            ownerFrame,
            results.map { it.toDatenFilm() },
            null,
            programSetExporter,
        ) { film, pSet ->
            DialogAddDownload(
                ownerFrame,
                programSets,
                downloads,
                film,
                pSet
            ).isVisible = true
        }
    }

    override fun playResult(result: OnlineSearchResult) {
        UrlHyperlinkAction.openURL(result.normalQualityUrl)
    }

    private fun OnlineSearchResult.toDatenFilm(): DatenFilm =
        OnlineSearchFilmAdapter.toDatenFilm(this)
}
