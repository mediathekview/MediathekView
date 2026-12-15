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

import org.apache.logging.log4j.LogManager

private val logger = LogManager.getLogger()

/**
 * Disposes one UI resource and swallows failures.
 *
 * Swing dialogs own several disposable Glazed Lists objects; one failing disposal must not prevent
 * the remaining ones from being released. This helper was previously copied privately into every
 * dialog that disposes such resources.
 */
internal fun disposeResource(name: String, dispose: () -> Unit) {
    runCatching(dispose)
        .onFailure { failure -> logger.warn("Failed to dispose {}", name, failure) }
}
