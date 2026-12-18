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

import mediathek.tool.DownloadSizeState

class DownloadRuntimeState(
    var filmSize: DownloadSizeState = DownloadSizeState(),
    @Volatile var runState: DownloadRunState? = null,
) {
    @Volatile
    internal var generation = 0L
        private set

    fun startRun() = install(DownloadRunState())

    @Synchronized
    internal fun install(run: DownloadRunState) {
        generation++
        filmSize.reset()
        runState = run
    }

    // Keep ownership checks and progress changes atomic with replacement.
    @Synchronized
    internal fun updateSize(run: DownloadRunState, update: DownloadSizeState.() -> Unit): Boolean {
        if (runState !== run) return false
        filmSize.update()
        return true
    }

    fun reset() = resetIfCurrent(runState)

    internal fun resetIfCurrent(expected: DownloadRunState?) {
        synchronized(this) {
            if (runState !== expected) return
            filmSize.reset()
            runState = null
        }
        // Admission takes the run monitor before the runtime monitor.
        expected?.completeHistory(failed = false)
    }

    fun copyFrom(other: DownloadRuntimeState) {
        filmSize = other.filmSize
        runState = other.runState
    }
}
