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

package mediathek.gui.tabs.tab_film.table

import kotlinx.coroutines.*
import mediathek.swing.swingCoroutineScope
import mediathek.controller.history.FilmSeenHistoryController
import mediathek.daten.DatenFilm
import mediathek.filmlisten.FilmCatalog
import mediathek.gui.tabs.tab_film.filter.FilmFilterController
import mediathek.gui.tabs.tab_film.helpers.FilmQueryEngine
import mediathek.gui.tabs.tab_film.helpers.GuiModelHelperFactory
import mediathek.gui.tabs.tab_film.search.SearchFieldData
import org.apache.logging.log4j.LogManager
import java.awt.Component
import java.util.concurrent.ConcurrentHashMap
import kotlin.time.Duration
import kotlin.time.Duration.Companion.milliseconds

class FilmTableReloader(
    private val host: Host,
    private val queryEngineFactory: (Host) -> FilmQueryEngine = { queryHost ->
        GuiModelHelperFactory.createGuiModelHelper(
            queryHost.filmCatalog(),
            queryHost.owner(),
            queryHost.searchFieldData(),
            queryHost.filterController(),
        )
    },
) {
    interface Host {
        fun tableBinding(): FilmTableModelBinding

        fun filmCatalog(): FilmCatalog

        fun owner(): Component

        fun searchFieldData(): SearchFieldData

        fun filterController(): FilmFilterController

        fun applyBlacklist()

        fun setSelectionUpdatesSuspended(suspended: Boolean)

        fun updateFilmData()

        fun onReloadCompleted(fromSearchField: Boolean)
    }

    private val uiScope = swingCoroutineScope()
    private val modelDispatcher = Dispatchers.Default.limitedParallelism(1)
    private var modelJob: Job? = null
    private var generation = 0L
    private var activeRequest: ReloadRequest? = null

    fun loadTable() {
        submit(ReloadRequest())
    }

    fun dispose() {
        invalidate()
        // A cancelled query can still be inside a blocking history lookup.
        // Track the parent so this also covers previously superseded queries.
        val parent = uiScope.coroutineContext.job
        draining.add(parent)
        parent.invokeOnCompletion { draining.remove(parent) }
        parent.cancel()
    }

    fun invalidate() {
        generation += 1
        modelJob?.cancel()
        modelJob = null
        activeRequest = null
    }

    fun loadTable(fromSearchField: Boolean) {
        submit(ReloadRequest(fromSearchField = fromSearchField))
    }

    fun requestTableReload() {
        submit(ReloadRequest(debounce = RELOAD_TABLE_DATA_DELAY))
    }

    fun requestZeitraumReload() {
        submit(ReloadRequest(rebuildBlacklist = true))
    }

    private fun submit(request: ReloadRequest) {
        val mergedRequest = activeRequest?.merge(request) ?: request
        activeRequest = mergedRequest
        val requestedGeneration = ++generation
        modelJob?.cancel()
        modelJob = uiScope.launch {
            val result = runCatching {
                delay(mergedRequest.debounce)
                withContext(modelDispatcher) {
                    if (mergedRequest.rebuildBlacklist) {
                        host.applyBlacklist()
                    }
                    val revision = FilmSeenHistoryController.revision
                    revision to queryEngineFactory(host).query()
                }
            }

            result.fold(
                onSuccess = { (revision, films) ->
                    if (requestedGeneration == generation) {
                        if (revision != FilmSeenHistoryController.revision) {
                            // A history write overtook this query. Preserve its search/blacklist obligations.
                            requestTableReload()
                        } else {
                            applyFilteredFilms(films, mergedRequest.fromSearchField, revision)
                            if (generation == requestedGeneration) activeRequest = null
                        }
                    }
                },
                onFailure = { thrown ->
                    if (thrown is CancellationException) {
                        return@fold
                    }
                    logger.error("Model filtering failed!", thrown)
                    if (requestedGeneration == generation) {
                        activeRequest = null
                        host.setSelectionUpdatesSuspended(false)
                        host.onReloadCompleted(mergedRequest.fromSearchField)
                    }
                },
            )
        }
    }

    private suspend fun applyFilteredFilms(
        films: Collection<DatenFilm>,
        fromSearchField: Boolean,
        historyRevision: Int,
    ) {
        host.setSelectionUpdatesSuspended(true)
        try {
            host.tableBinding().replaceFilms(films, historyRevision)
            if (historyRevision != FilmSeenHistoryController.revision) {
                requestTableReload()
                return
            }
            host.updateFilmData()
        } finally {
            host.setSelectionUpdatesSuspended(false)
        }
        host.onReloadCompleted(fromSearchField)
    }

    internal companion object {
        private val draining = ConcurrentHashMap.newKeySet<Job>()

        // Called off Swing, after tab disposal on Swing.
        suspend fun awaitDisposedQueries() = draining.toTypedArray().asList().joinAll()

        private val logger = LogManager.getLogger()
        private val RELOAD_TABLE_DATA_DELAY = 250.milliseconds
    }

    private data class ReloadRequest(
        val fromSearchField: Boolean = false,
        val rebuildBlacklist: Boolean = false,
        val debounce: Duration = Duration.ZERO,
    ) {
        fun merge(newer: ReloadRequest): ReloadRequest = ReloadRequest(
            fromSearchField = fromSearchField || newer.fromSearchField,
            rebuildBlacklist = rebuildBlacklist || newer.rebuildBlacklist,
            debounce = newer.debounce,
        )
    }
}
