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

package mediathek.swing

import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.SupervisorJob
import kotlinx.coroutines.cancel
import kotlinx.coroutines.isActive
import kotlinx.coroutines.swing.Swing

internal fun swingCoroutineScope(): CoroutineScope =
    CoroutineScope(SupervisorJob() + Dispatchers.Swing)

/** Owns a scope for a component that can be removed and reattached. Change its lifecycle on the EDT. */
internal class RestartableSwingCoroutineScope {
    @Volatile
    var scope = swingCoroutineScope()
        private set

    fun cancel() {
        scope.cancel()
    }

    /** Returns true when the owner needs to reinstall its bindings. */
    fun restartIfCancelled(): Boolean {
        if (scope.isActive) return false
        scope = swingCoroutineScope()
        return true
    }
}
