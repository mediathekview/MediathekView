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

package mediathek.daten.abo

import mediathek.daten.DatenFilm
import mediathek.tool.Filter

/**
 * Length condition of an abo.
 *
 * Kept as one shared function so the abo counter in the GUI and the abo assignment cannot drift apart.
 */
internal fun aboLengthMatches(abo: DatenAbo, film: DatenFilm): Boolean =
    Filter.laengePruefen(
        abo.mindestDauerMinuten,
        film.filmLength.toLong(),
        abo.filmLengthState == FilmLengthState.MINIMUM,
    )

/**
 * Compiled text/length matcher for one abo.
 *
 * Shared by abo counting (`AboFilmCounts`) and abo assignment (`AboFilmAssignmentService`) so an abo
 * counts exactly the films it selects. The two callers differ only in how they combine the parts:
 * counting evaluates everything per film, while assignment buckets candidates by sender and separates
 * the text match from the length match to prefer a length-matching abo.
 */
internal class AboFilmMatcher(val abo: DatenAbo) {
    val sender: String = abo.sender
    val matchesAnySender: Boolean = sender.isEmpty()

    private val titelFilterPattern = createFilterPattern(abo.title)
    private val themaFilterPattern = createFilterPattern(abo.themaTitel)
    private val irgendwoFilterPattern = createFilterPattern(abo.irgendwo)

    /** Sender condition. Assignment buckets by sender instead of evaluating this per film. */
    fun matchesSender(film: DatenFilm): Boolean =
        matchesAnySender || film.sender == sender

    /** Text conditions only: title, thema/thema title and irgendwo, without sender and film length. */
    fun matchesText(film: DatenFilm): Boolean =
        themaConditionExists(film) &&
            filterMatches(titelFilterPattern, film.title) &&
            (filterMatches(themaFilterPattern, film.thema) ||
                filterMatches(themaFilterPattern, film.title)) &&
            (filterMatches(irgendwoFilterPattern, film.description) ||
                filterMatches(irgendwoFilterPattern, film.thema) ||
                filterMatches(irgendwoFilterPattern, film.title))

    fun matchesLength(film: DatenFilm): Boolean =
        aboLengthMatches(abo, film)

    fun matches(film: DatenFilm): Boolean =
        matchesSender(film) && matchesText(film) && matchesLength(film)

    private fun themaConditionExists(film: DatenFilm): Boolean =
        abo.thema.isEmpty() || film.thema.equals(abo.thema, ignoreCase = true)

    private fun filterMatches(filter: Array<String>, text: String): Boolean {
        val firstFilter = filter[0]
        if (filter.size == 1) {
            if (firstFilter.isEmpty()) {
                return true
            }

            Filter.makePattern(firstFilter)?.let { pattern ->
                return pattern.matcher(text).matches()
            }
        }

        return Filter.checkContainsIgnoreCase(filter, text)
    }

    private companion object {
        private val EMPTY_FILTER = arrayOf("")

        /**
         * Tokens are split but not case-folded: [filterMatches] compares with
         * `Filter.checkContainsIgnoreCase`, which folds both sides per character. A whole-string
         * lowercase() is lossy (it expands 'İ' to "i" + U+0307) and made the abo count depend on the
         * default locale, so counting and assignment could disagree.
         */
        private fun createFilterPattern(value: String): Array<String> =
            when {
                value.isEmpty() -> EMPTY_FILTER
                Filter.isPattern(value) -> arrayOf(value)
                else -> value.split(",").toTypedArray()
            }
    }
}
