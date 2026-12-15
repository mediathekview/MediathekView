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

package mediathek.gui.abo

import mediathek.daten.DatenFilm
import mediathek.daten.abo.AboFilmMatcher
import mediathek.daten.abo.DatenAbo
import java.util.*

internal object AboFilmCounts {
    fun countMatchingFilms(abos: Iterable<DatenAbo>, films: Iterable<DatenFilm>): Map<DatenAbo, Int> {
        val matchers = abos
            .filterNot { abo -> abo.isInvalid }
            .map(::AboFilmMatcher)
        if (matchers.isEmpty()) {
            return emptyMap()
        }

        val counts = IdentityHashMap<DatenAbo, Int>()
        for (film in films) {
            for (matcher in matchers) {
                if (matcher.matches(film)) {
                    val abo = matcher.abo
                    counts[abo] = (counts[abo] ?: 0) + 1
                }
            }
        }
        return Collections.unmodifiableMap(IdentityHashMap(counts))
    }

    fun changedAbos(previous: Map<DatenAbo, Int>, current: Map<DatenAbo, Int>): Set<DatenAbo> {
        val changedAbos = Collections.newSetFromMap(IdentityHashMap<DatenAbo, Boolean>())
        for (abo in previous.keys) {
            if ((previous[abo] ?: 0) != (current[abo] ?: 0)) {
                changedAbos.add(abo)
            }
        }
        for (abo in current.keys) {
            if ((previous[abo] ?: 0) != (current[abo] ?: 0)) {
                changedAbos.add(abo)
            }
        }
        return changedAbos
    }
}