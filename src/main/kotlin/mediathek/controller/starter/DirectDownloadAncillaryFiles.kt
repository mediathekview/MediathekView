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

import kotlinx.coroutines.*
import kotlinx.coroutines.selects.select
import kotlin.time.Duration.Companion.seconds
import mediathek.daten.DatenDownload
import mediathek.daten.DownloadSource
import mediathek.tool.MVInfoFile
import mediathek.tool.subtitles.SubtitleExportResult
import mediathek.tool.subtitles.SubtitleExportService
import org.apache.logging.log4j.Logger
import java.io.IOException
import java.nio.file.Files
import java.nio.file.Path
import mediathek.daten.DatenFilm
import mediathek.tool.FileUtils
import okhttp3.HttpUrl.Companion.toHttpUrlOrNull
import java.time.Duration
import java.util.concurrent.CompletableFuture

internal class DirectDownloadAncillaryFiles private constructor(
    private val jobs: List<Deferred<Unit>>,
    private val logger: Logger,
    private val run: DownloadRunState? = null,
    private val publication: CompletableFuture<PublishedDownload?> = CompletableFuture(),
) {
    suspend fun await(movie: PublishedDownload?) {
        // Called after the primary transfer has reached its terminal state.
        val success = run?.isFinished == true
        publication.complete(movie)
        if (!success) {
            jobs.forEach { it.cancel() }
            jobs.joinAll()
            return
        }
        try {
            for (job in jobs) {
                job.await()
            }
        } catch (_: CancellationException) {
            throw CancellationException()
        } catch (ex: Exception) {
            logger.error("awaitAncillaryDownloads().", ex)
        }
    }

    companion object {
        fun empty(logger: Logger): DirectDownloadAncillaryFiles {
            return DirectDownloadAncillaryFiles(emptyList(), logger)
        }

        fun start(
            scope: CoroutineScope,
            datenDownload: DatenDownload,
            run: DownloadRunState,
            logger: Logger,
            exportSubtitles: Boolean = true,
        ): DirectDownloadAncillaryFiles {
            val info = datenDownload.isInfoFile
            val subtitle = datenDownload.subtitleUrl.takeIf { exportSubtitles && datenDownload.isSubtitle && it.isNotBlank() }
            if (run.shuttingDown || run.stoppen || (!info && subtitle == null)) return empty(logger)
            val delegated = datenDownload.isDownloadManager || datenDownload.quelle == DownloadSource.BUTTON
            val target = datenDownload.targetPathFileName
            val base = Path.of(datenDownload.fileNameWithoutSuffix).toAbsolutePath()
            val runtime = datenDownload.runtime
            val film = datenDownload.film
            val duration = film?.filmLength?.takeIf { it > 0 }?.let { Duration.ofSeconds(it.toLong()) }
                ?: parseDuration(datenDownload.duration)
            val downloadUrl = datenDownload.downloadUrl
            val infoFilm = if (info && film != null) DatenFilm(film) else null

            val publication = CompletableFuture<PublishedDownload?>()
            val initial = buildMap<Path, FileState?> {
                val destinations = buildList {
                    if (infoFilm != null) add(base.resolveSibling("${base.fileName}.txt"))
                    if (subtitle != null) addAll(SubtitleExportService.possibleTargets(base))
                }
                for (destination in destinations) {
                    try {
                        put(destination, destination.toFile().state())
                    } catch (ex: IOException) {
                        logger.warn("Cannot verify ancillary destination {}", destination, ex)
                    }
                }
            }

            fun current() = scope.isActive && !run.shuttingDown && !run.stoppen && runtime.runState === run && datenDownload.targetPathFileName == target

            // Do network and conversion work privately. Only the final moves
            // share the locks used by cancellation and run replacement.
            fun publish(artifact: Path, movie: PublishedDownload?) {
                if (!current() || artifact.fileName.toString().endsWith(".tmp")) return
                val destination = base.parent.resolve(artifact.fileName)
                val reservation = DownloadReservation(destination.toFile(), run, suffix = null)
                try {
                    if (destination !in initial || !reservation.acquire()) return
                    synchronized(run) {
                        synchronized(runtime) {
                            if (current() && run.isFinished && movie?.matches() != false &&
                                destination.toFile().state() == initial[destination]
                            ) FileUtils.moveAtomicallyWithFallback(artifact, destination)
                        }
                    }
                } catch (ex: IOException) {
                    logger.warn("Cannot publish ancillary file {}", destination, ex)
                } finally {
                    reservation.releaseAfter(null)
                }
            }

            fun stage(write: (Path) -> Unit) {
                if (!current()) return
                val directory = Files.createTempDirectory(base.parent, ".mv-ancillary-")
                try {
                    if (!current()) return
                    write(directory)
                    val movie = publication.get()
                    // Playback and delegated download managers need not produce a local movie.
                    if (!run.isFinished || movie == null && !delegated) return
                    Files.list(directory).use { files ->
                        files.forEach { publish(it, movie) }
                    }
                } finally {
                    Files.list(directory).use { files -> files.forEach { Files.deleteIfExists(it) } }
                    Files.deleteIfExists(directory)
                }
            }

            // Interrupting a virtual thread also closes blocking JDK socket reads.
            // Keep cleanup on that thread and bound the wait even for a stuck converter.
            suspend fun export(write: (Path) -> Unit) {
                if (!current()) return
                val done = CompletableDeferred<Unit>()
                val worker = Thread.startVirtualThread {
                    try {
                        stage(write)
                    } catch (ex: Exception) {
                        if (current()) logger.warn("Ancillary export failed", ex)
                    } finally {
                        done.complete(Unit)
                    }
                }
                try {
                    select<Unit> {
                        done.onAwait {}
                        run.stopSignal.onAwait {}
                    }
                } finally {
                    if (!done.isCompleted) {
                        worker.interrupt()
                        withContext(NonCancellable) {
                            withTimeoutOrNull(2.seconds) { done.await() }
                        }
                    }
                }
            }

            val jobs = mutableListOf<Deferred<Unit>>()
            if (infoFilm != null) jobs += scope.async(Dispatchers.IO) {
                export { directory ->
                    val url = downloadUrl.toHttpUrlOrNull() ?: throw IOException("Invalid download URL")
                    MVInfoFile().writeInfoFile(infoFilm, directory.resolve("${base.fileName}.txt"), url)
                }
            }
            if (subtitle != null) jobs += scope.async {
                export { directory -> writeSubtitleFile(subtitle, directory.resolve(base.fileName), duration, logger) }
            }
            return DirectDownloadAncillaryFiles(jobs, logger, run, publication)
        }

        private fun writeSubtitleFile(
            subtitleUrl: String, destinationPath: Path, filmDuration: Duration?, logger: Logger,
        ) {
            when (val result = SubtitleExportService.doDownloadAndExport(subtitleUrl, destinationPath, filmDuration)) {
                SubtitleExportResult.InvalidFormat -> logger.error("Invalid subtitle format.")
                SubtitleExportResult.UnsupportedFormat -> logger.error("Unsupported subtitle format.")
                is SubtitleExportResult.Failure -> logger.error("Failed to write subtitle file", result.exception)
                is SubtitleExportResult.Success -> {
                    if (result.failures.isNotEmpty()) {
                        logger.warn(
                            "Subtitle export partially failed: {}",
                            result.failures.keys.joinToString(", ")
                        )
                    }
                }
            }
        }

        private fun parseDuration(value: String): Duration? {
            val parts = value.split(':')
            if (parts.size != 3) {
                return null
            }
            val hours = parts[0].toLongOrNull() ?: return null
            val minutes = parts[1].toLongOrNull() ?: return null
            val seconds = parts[2].toLongOrNull() ?: return null
            if (hours < 0 || minutes !in 0..59 || seconds !in 0..59) {
                return null
            }
            return Duration.ofHours(hours).plusMinutes(minutes).plusSeconds(seconds)
        }
    }
}
