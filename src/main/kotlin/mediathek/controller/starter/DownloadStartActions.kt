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

package mediathek.controller.starter

import mediathek.controller.history.FilmHistoryWriter
import mediathek.controller.history.FilmSeenHistoryController
import mediathek.daten.DatenDownload
import mediathek.daten.DatenFilm
import mediathek.daten.DownloadType
import mediathek.gui.messages.FilmsDownloadStartedEvent
import mediathek.gui.messages.StartEvent
import mediathek.tool.MessageBus
import java.util.IdentityHashMap

object DownloadStartActions {
    private val admission = DownloadAdmission(FilmSeenHistoryController.writer)

    fun start(download: DatenDownload) = startAll(listOf(download))

    fun startAll(downloads: Iterable<DatenDownload>) {
        val _ = admission.startAll(downloads)
    }

    internal fun reserveSelected(requests: List<DownloadStartRequest>) = admission.reserveSelected(requests)

    internal fun reconnect(download: DatenDownload, film: DatenFilm) = admission.reconnect(download, film)

    internal fun retry(download: DatenDownload, previous: DownloadRunState): Boolean =
        admission.startAll(listOf(download), previous)

    internal fun acceptingStarts() = admission.acceptingStarts()

    internal fun stopAdmission() = admission.stop()

    fun finishSeenHistory() = admission.finish()

    fun flushSeenHistory() = FilmSeenHistoryController.writer.flush()
}

internal class AcceptedStarts(val publish: () -> Unit)

internal class DownloadAdmission(private val writer: FilmHistoryWriter) {
    private var accepting = true

    @Synchronized
    fun acceptingStarts() = accepting

    @Synchronized
    fun stop() {
        accepting = false
    }

    fun finish(): Boolean {
        stop()
        return writer.finish()
    }

    @Synchronized
    fun reconnect(download: DatenDownload, film: DatenFilm) {
        if (accepting) download.runtime.runState?.let { writer.reconnect(it, film.urlNormalQuality) }
        download.film = film
    }

    fun startAll(
        downloads: Iterable<DatenDownload>,
        retryOf: DownloadRunState? = null,
    ): Boolean {
        val candidates = downloads.toList()
        // Serialize the final eligibility check and run replacement with requestStop().
        val targets = synchronized(this) {
            if (!accepting) return false
            if (retryOf == null) reserve(candidates, null)
            else synchronized(retryOf) {
                if (retryOf.stoppen || !retryOf.isError || !retryOf.autoRetryAllowed ||
                    retryOf.outputReservations.get() != 0
                ) return false
                reserve(candidates, retryOf)
            }
        } ?: return false

        publish(targets)
        return true
    }

    // Caller holds the queue lock. Defer event dispatch until both locks are released.
    @Synchronized
    fun reserveSelected(requests: List<DownloadStartRequest>): AcceptedStarts? {
        if (!accepting) return null
        if (requests.isEmpty() || requests.any { !it.current() }) return null
        val targets = reserve(requests.map { it.download }, null, stopPrevious = true) ?: return null
        return AcceptedStarts { publish(targets) }
    }

    private fun publish(targets: List<Pair<DownloadRunState, DatenFilm?>>) {
        MessageBus.messageBus.publishAsync(StartEvent())
        val distinctFilms = targets.mapNotNull { it.second }.distinctBy { film -> film.sha256 }
        if (distinctFilms.isNotEmpty()) {
            MessageBus.messageBus.publish(FilmsDownloadStartedEvent(distinctFilms))
        }
    }

    private fun reserve(
        candidates: List<DatenDownload>,
        retryOf: DownloadRunState?,
        stopPrevious: Boolean = false,
    ): List<Pair<DownloadRunState, DatenFilm?>>? {
        val unique = IdentityHashMap<DatenDownload, DownloadRunState>()
        val runs = candidates.mapNotNull { download ->
            val current = download.runtime.runState
            if (retryOf != null && current !== retryOf) return null
            if (current != null && current.isBeforeFinished && !current.stoppen) return@mapNotNull null
            if (download in unique) return@mapNotNull null
            val film = download.film
            val run = DownloadRunState(
                unlinkedFilmUrl = if (film == null) download.filmUrl else "",
                unlinkedDownloadUrl = if (film == null) download.downloadUrl else "",
                autoRetryAllowed = download.art == DownloadType.DIRECT,
            )
            if (retryOf != null) run.countRestarted = retryOf.countRestarted + 1
            unique[download] = run
            run to film
        }
        // Reserve marks before exposing runs. Never publish bus events under this lock.
        if (!writer.startDownloads(runs, retryOf)) return null
        unique.forEach { (download, run) ->
            if (stopPrevious) download.runtime.runState?.requestStop()
            download.runtime.install(run)
        }
        return runs
    }
}
