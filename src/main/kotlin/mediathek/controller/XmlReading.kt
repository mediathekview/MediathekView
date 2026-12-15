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

package mediathek.controller

import javax.xml.stream.XMLStreamConstants
import javax.xml.stream.XMLStreamReader

/**
 * Reads one element into [target], stopping at the END_ELEMENT of [endTag] and invoking
 * [onStartElement] with the local name of every nested start element.
 *
 * The legacy XML readers each carried their own copy of this loop. The reader stays positioned on the
 * current start element while the callback runs, so callbacks can consume the element text
 * themselves.
 */
internal inline fun <T> XMLStreamReader.readElement(
    endTag: String,
    target: T,
    onStartElement: (name: String, target: T) -> Unit,
): T {
    while (hasNext()) {
        when (next()) {
            XMLStreamConstants.END_ELEMENT -> if (localName == endTag) break
            XMLStreamConstants.START_ELEMENT -> onStartElement(localName, target)
        }
    }
    return target
}
