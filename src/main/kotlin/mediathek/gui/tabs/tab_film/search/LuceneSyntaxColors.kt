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

package mediathek.gui.tabs.tab_film.search

import com.formdev.flatlaf.FlatLaf
import mediathek.gui.tabs.tab_film.search.LuceneSyntaxScanner.Kind
import java.awt.Color

internal object LuceneSyntaxColors {
    private val light = mapOf(
        Kind.FIELD to Color(0xDCEBFA),
        Kind.BOOLEAN to Color(0xF5E7CB),
        Kind.PHRASE to Color(0xE0F0E3),
        Kind.RANGE to Color(0xEDE3F6),
        Kind.GROUP to Color(0xE9E9ED),
    )

    private val dark = mapOf(
        Kind.FIELD to Color(0x30465D),
        Kind.BOOLEAN to Color(0x53452D),
        Kind.PHRASE to Color(0x304D3C),
        Kind.RANGE to Color(0x4B3B59),
        Kind.GROUP to Color(0x45454E),
    )

    fun background(kind: Kind): Color = (if (FlatLaf.isLafDark()) dark else light).getValue(kind)
}
