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

import mediathek.daten.DatenDownload
import mediathek.gui.messages.RestartDownloadEvent
import mediathek.tool.MessageBus

object DownloadLifecycleActions {
    fun reset(download: DatenDownload) {
        download.runtime.reset()
    }

    fun defer(download: DatenDownload) {
        val runtime = download.runtime
        val run = runtime.runState
        synchronized(run ?: runtime) {
            synchronized(runtime) {
                if (runtime.runState !== run || run != null && run.status != StartStatus.INITIALIZED) return
                download.isDeferred = true
                runtime.resetIfCurrent(run)
            }
        }
    }

    fun clearDeferred(download: DatenDownload) {
        download.isDeferred = false
    }

    // Take locks in admission order. A cancellation waiting on an old worker must
    // never detach a replacement or change its persisted interruption flag.
    internal fun cancelIfCurrent(download: DatenDownload, run: DownloadRunState, shutdown: Boolean = false): Boolean {
        synchronized(run) {
            synchronized(download.runtime) {
                if (download.runtime.runState !== run) return false
                if (run.isBeforeFinished) {
                    run.requestStop()
                    if (run.isRunning || shutdown) markInterrupted(download)
                } else if (!shutdown) {
                    // A terminal worker can still own the destination. Wake it
                    // before detaching so the replacement can await release.
                    // The run's history completion has already settled.
                    run.requestStop()
                }
                if (!shutdown || run.status == StartStatus.INITIALIZED) download.runtime.resetIfCurrent(run)
                return true
            }
        }
    }

    fun markInterrupted(download: DatenDownload) {
        download.isInterruptedFlag = true
    }

    // requestStop() uses this same monitor. Do not clear the interruption flag
    // or launch ancillary jobs when the response arrived after cancellation.
    internal fun beginTransfer(
        download: DatenDownload,
        run: DownloadRunState,
        offset: Long,
        startAncillary: () -> Unit,
    ): Boolean {
        synchronized(run) {
            if (run.stoppen) return false
            if (!download.runtime.updateSize(run) {
                    aktSize = offset
                    download.isInterruptedFlag = false
                }) return false
            startAncillary()
        }
        MessageBus.messageBus.publishAsync(RestartDownloadEvent())
        return true
    }
}
