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

import kotlinx.coroutines.CompletableDeferred
import kotlinx.coroutines.Deferred
import mediathek.config.application.ApplicationConfiguration
import mediathek.controller.history.AboHistoryController
import mediathek.controller.history.FilmSeenHistoryController
import mediathek.daten.*
import mediathek.mainwindow.MainWindowHandle
import mediathek.tool.CdnDetector
import mediathek.tool.notification.NotificationPublisher
import org.apache.logging.log4j.LogManager
import java.time.LocalDateTime
import java.util.concurrent.CancellationException
import java.util.concurrent.FutureTask
import java.util.concurrent.TimeoutException
import java.util.concurrent.Executors
import java.util.concurrent.ScheduledExecutorService
import java.util.concurrent.ScheduledFuture
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicBoolean
import kotlin.time.Duration
import kotlin.time.Duration.Companion.seconds

private val logger = LogManager.getLogger(DownloadStartCoordinator::class.java)
private const val DOWNLOAD_DELAY_SECONDS = 2L
private const val NEW_START_PAUSE_SECONDS = 5L

class DownloadStartCoordinator(
    private val downloads: DownloadServices,
    private val aboHistoryControllerProvider: () -> AboHistoryController,
    private val notificationPublisher: NotificationPublisher,
    private val cdnEnabled: () -> Boolean = { ApplicationConfiguration.getInstance().useCdnAwareDirectDownload },
    private val detectionTimeout: Duration = 5.seconds,
    private val detectCdn: (String, Deferred<Unit>) -> CdnDetector.Result = CdnDetector::detect,
) {
    private val starterScheduler: ScheduledExecutorService = Executors.newSingleThreadScheduledExecutor { runnable ->
        Thread.ofPlatform().name("StarterScheduler").daemon(true).unstarted(runnable)
    }
    private var closed = false
    private var starterFuture: ScheduledFuture<*>? = null
    private val pause = AtomicBoolean(false)
    @Volatile
    private var pauseUntilEpochMillis: Long = 0
    @Volatile
    private var dialogOwner: MainWindowHandle? = null

    @Synchronized
    fun start() {
        if (closed || starterFuture != null) {
            return
        }
        starterFuture = starterScheduler.scheduleWithFixedDelay(
            ::processStarterTick,
            0,
            DOWNLOAD_DELAY_SECONDS,
            TimeUnit.SECONDS,
        )
    }

    fun setDialogOwner(owner: MainWindowHandle?) {
        dialogOwner = owner
    }

    @Synchronized
    fun urlMitProgrammStarten(pSet: DatenPset, film: DatenFilm, aufloesung: String) {
        if (closed || downloads.runningOnlyWait) return
        // url mit dem Programm mit der Nr. starten (Button oder TabDownload "rechte Maustaste")
        // Quelle "Button" ist immer ein vom User gestarteter Film, also Quelle_Button!!!!!!!!!!!
        val url = film.urlNormalQuality
        if (url.isNotEmpty()) {
            val download = DatenDownload(pSet, film, DownloadSource.BUTTON, null, "", "", aufloesung, downloads.replacementRules)
            download.runtime.startRun()
            if (!launchDownloadThread(download, checkNotNull(download.runtime.runState))) return
            // gestartete Filme (originalURL des Films) auch in die History eintragen
            FilmSeenHistoryController.markSeen(film)

            // und jetzt noch in die Downloadliste damit die Farbe im Tab Filme passt
            downloads.addButtonDownload(download)
        }
    }

    fun delayNewStarts() {
        pause.set(true)
    }

    fun shutdown() {
        synchronized(this) {
            closed = true
            starterFuture?.cancel(true)
            starterFuture = null
            starterScheduler.shutdownNow()
        }
        // A running scheduler tick may still need the coordinator monitor.
        starterScheduler.close()
    }

    private fun reStartmeldung(datenDownload: DatenDownload) {
        val start = checkNotNull(datenDownload.runtime.runState)
        val text = mutableListOf<String>()
        text.add("Fehlerhaften Download neu starten - Restart (Summe Starts: ${start.countRestarted})")
        text.add("Ziel: ${datenDownload.targetPathFileName}")
        text.add("URL: ${datenDownload.downloadUrl}")
        logger.info(text)
    }

    internal fun processStarterTick() {
        try {
            if (isPauseActive()) {
                return
            }

            val datenDownload = getNextStart()
            if (datenDownload != null) {
                val run = datenDownload.runtime.runState ?: return
                launchDownloadThread(datenDownload, run)
                return
            }

            downloads.cleanupFinishedButtonDownloads() // Button Starts aus der Liste löschen
        } catch (ex: Exception) {
            logger.error("Fehler im Starter-Scheduler:", ex)
        }
    }

    private fun isPauseActive(): Boolean {
        if (pause.getAndSet(false)) {
            pauseUntilEpochMillis = System.currentTimeMillis() + NEW_START_PAUSE_SECONDS.seconds.inWholeMilliseconds
        }
        return System.currentTimeMillis() < pauseUntilEpochMillis
    }

    @Synchronized
    private fun getNextStart(): DatenDownload? {
        if (closed) return null
        // get: erstes passendes Element der Liste zurückgeben oder null
        // und versuchen dass bei mehreren laufenden Downloads ein anderer Sender gesucht wird
        var download = downloads.nextStart()
        if (download == null) {
            // dann versuchen einen Fehlerhaften nochmal zu starten
            download = downloads.restartDownload()
            if (download != null) {
                reStartmeldung(download)
            }
        }
        return download
    }

    private fun dialogOwnerFrame() = dialogOwner?.ownerFrame()

    // DNS providers need not respond to interruption. Never make the single
    // starter wait for their cleanup after cancellation or a probe timeout.
    private fun isCdn(url: String, run: DownloadRunState): Boolean {
        val stop = CompletableDeferred<Unit>()
        val probe = FutureTask { CdnDetector.isCdn(detectCdn(url, stop)) }
        val registration = run.stopSignal.invokeOnCompletion { probe.cancel(false) }
        val worker = Thread.ofVirtual().name("CDN detection").start(probe)
        return try {
            probe.get(detectionTimeout.inWholeNanoseconds, TimeUnit.NANOSECONDS)
        } catch (_: CancellationException) {
            false
        } catch (_: TimeoutException) {
            false
        } finally {
            registration.dispose()
            stop.complete(Unit)
            worker.interrupt()
        }
    }

    private fun launchDownloadThread(download: DatenDownload, run: DownloadRunState): Boolean {
        fun current() = download.runtime.runState === run && !run.stoppen && run.status == StartStatus.INITIALIZED
        if (!current()) return false
        try {
            val type = download.art
            val cdn = type == DownloadType.DIRECT && cdnEnabled() && isCdn(download.downloadUrl, run)

            // Detection can block. Recheck admission and keep the selected run stable
            // until the worker has captured it and transitioned it to RUNNING.
            synchronized(this) {
                if (closed || downloads.runningOnlyWait) return false
                synchronized(run) {
                    synchronized(download.runtime) {
                        if (!current()) return false
                        run.startTime = LocalDateTime.now()
                        DownloadProgressEventPublisher.publishThrottled()
                        val worker = when (type) {
                            DownloadType.PROGRAM -> ExternalProgramDownload(
                                aboHistoryControllerProvider, download, notificationPublisher, ::dialogOwnerFrame,
                            )
                            DownloadType.DIRECT -> if (cdn) {
                                CdnAwareDirectDownloadThread(
                                    aboHistoryControllerProvider, download, notificationPublisher, ::dialogOwnerFrame,
                                )
                            } else {
                                DirectHttpDownload(
                                    aboHistoryControllerProvider, download, notificationPublisher, ::dialogOwnerFrame,
                                )
                            }
                        }
                        worker.start()
                        if (download.quelle != DownloadSource.BUTTON) downloads.trackWorker(worker, run)
                    }
                }
            }
            return true
        } catch (ex: Exception) {
            synchronized(this) {
                synchronized(run) {
                    if (!closed && !run.stoppen && download.runtime.runState === run) {
                        run.markError()
                        DownloadStartEventPublisher.publish(download)
                    }
                }
            }
            throw ex
        }
    }
}
