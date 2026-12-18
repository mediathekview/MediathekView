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

import kotlinx.coroutines.CancellationException
import kotlinx.coroutines.CompletableDeferred
import mediathek.controller.MVBandwidthCountingInputStream
import okhttp3.Call
import okhttp3.Response
import java.time.LocalDateTime
import java.util.concurrent.atomic.AtomicInteger

class DownloadRunState(
    // A restored download can start before its film has been associated with the catalog.
    internal val unlinkedFilmUrl: String = "",
    internal val unlinkedDownloadUrl: String = "",
    autoRetryAllowed: Boolean = true,
) {
    @Volatile
    var status: StartStatus = StartStatus.INITIALIZED

    @Volatile
    internal var autoRetryAllowed = autoRetryAllowed
        private set

    // A rename can temporarily own both the original and the proposed output.
    internal val outputReservations = AtomicInteger()

    // A worker can exit exceptionally after the transfer and seen decision are
    // already terminal. Keep that outcome separate from retry and history status.
    @Volatile
    internal var cleanupFailed = false
        private set

    internal fun recordCleanupFailure() {
        cleanupFailed = true
    }

    // A stop can race a notification or an output close. Even cancellation exceptions
    // from those steps are failures, regardless of the transfer's stop flag.
    internal inline fun runFinalization(action: () -> Unit) {
        try {
            action()
        } catch (failure: Throwable) {
            recordCleanupFailure()
            throw failure
        }
    }

    internal fun runWorker(action: () -> Unit) {
        try {
            action()
        } catch (failure: Throwable) {
            val cancelled = stoppen && (failure is CancellationException || failure is InterruptedException)
            if (!cancelled || failure.suppressed.isNotEmpty()) recordCleanupFailure()
            throw failure
        }
    }

    internal val stopSignal = CompletableDeferred<Unit>()

    @Volatile
    internal var shuttingDown = false
        private set

    @Synchronized
    internal fun beginShutdown() {
        if (shuttingDown) return
        // Cancelling an HTTP call can wake its worker immediately.
        // Settle cancellation before exposing a socket error to the worker.
        if (!isFinished) requestStop()
        shuttingDown = true
        stopSignal.complete(Unit)
    }

    // Register before execute, including on retries. Registration after stop
    // cancels immediately. Keep it installed until the response body closes.
    internal inline fun <T> execute(call: Call, consume: (Response) -> T): T {
        val registration = stopSignal.invokeOnCompletion { call.cancel() }
        try {
            return call.execute().use(consume)
        } finally {
            registration.dispose()
        }
    }

    internal fun preventAutomaticRetry() {
        autoRetryAllowed = false
    }

    var startcounter: Int = 0

    /**
     * Prozess des Download
     */
    var process: Process? = null

    // A failed remux or probe ends metadata processing, but the child can
    // outlive the download thread even after destroyForcibly().
    @Volatile
    internal var survivingMetadataProcess: Process? = null

    /**
     * Prozent fertiggestellt: -1=nix, 999=99,9%
     */
    var percent: Int = -1

    /**
     * Downloadbandbreite: bytes per second
     */
    var bandbreite: Long = -1

    @Volatile
    var stoppen: Boolean = false

    var countRestarted: Int = 0

    var startTime: LocalDateTime? = null

    var restSekunden: Long = -1

    var mVBandwidthCountingInputStream: MVBandwidthCountingInputStream? = null

    val isFinished: Boolean
        get() = status == StartStatus.FINISHED

    val isRunning: Boolean
        get() = status == StartStatus.RUNNING

    val isError: Boolean
        get() = status == StartStatus.ERROR

    val isBeforeFinished: Boolean
        get() = status.isBefore(StartStatus.FINISHED)

    val isAtLeastFinished: Boolean
        get() = status.isAtLeast(StartStatus.FINISHED)

    fun markRunning() {
        status = StartStatus.RUNNING
    }

    // Read and written only by the ordered history worker, including across automatic retries.
    internal var historySequence: Long = 0

    private var historyCompletion: ((Boolean) -> Unit)? = null

    @Synchronized
    internal fun onHistoryCompletion(completion: (Boolean) -> Unit) {
        check(historyCompletion == null)
        historyCompletion = completion
    }

    // Settle exactly once, before a later shutdown stop can reclassify a failure.
    @Synchronized
    internal fun completeHistory(failed: Boolean) {
        val complete = historyCompletion ?: return
        historyCompletion = null
        complete(failed && !stoppen)
    }

    @Synchronized
    fun markFinished() {
        completeHistory(failed = false)
        status = StartStatus.FINISHED
    }

    @Synchronized
    fun markError() {
        completeHistory(failed = true)
        status = StartStatus.ERROR
    }

    fun markCompletedProgress() {
        restSekunden = -1
        percent = PROGRESS_FERTIG
    }

    @Synchronized
    fun requestStop() {
        completeHistory(failed = false)
        stoppen = true
        stopSignal.complete(Unit)
    }

    fun incrementStartCounter() {
        startcounter++
    }

    fun updateProgress(progress: Int) {
        percent = progress
    }

    fun updateBandwidth(bytesPerSecond: Long) {
        bandbreite = bytesPerSecond
    }

    fun updateRemainingSeconds(seconds: Long) {
        restSekunden = seconds
    }

    companion object {
        const val PROGRESS_NICHT_GESTARTET: Int = -1
        const val PROGRESS_WARTEN: Int = 0
        const val PROGRESS_GESTARTET: Int = 1
        const val PROGRESS_FERTIG: Int = 1000
    }
}
