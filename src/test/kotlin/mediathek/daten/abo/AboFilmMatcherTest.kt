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
import mediathek.daten.ListeFilme
import mediathek.gui.abo.AboFilmCounts
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import java.util.*

internal class AboFilmMatcherTest {

    @Test
    fun matchesTextIgnoresSenderAndFilmLength() {
        val matcher = AboFilmMatcher(abo(sender = "ZDF", title = "Tagesschau"))

        assertTrue(matcher.matchesText(film(sender = "ARD", title = "Tagesschau", lengthSeconds = 60)))
        assertFalse(matcher.matchesSender(film(sender = "ARD", title = "Tagesschau", lengthSeconds = 60)))
        assertFalse(matcher.matches(film(sender = "ARD", title = "Tagesschau", lengthSeconds = 60)))
    }

    @Test
    fun matchesCombinesSenderTextAndLength() {
        val matcher = AboFilmMatcher(
            abo(sender = "ZDF", title = "Tagesschau", minimumMinutes = 10, filmLengthState = FilmLengthState.MINIMUM),
        )

        assertTrue(matcher.matches(film(sender = "ZDF", title = "Tagesschau", lengthSeconds = 20 * 60)))
        assertFalse(matcher.matches(film(sender = "ZDF", title = "Tagesschau", lengthSeconds = 5 * 60)))
        assertFalse(matcher.matches(film(sender = "ARD", title = "Tagesschau", lengthSeconds = 20 * 60)))
    }

    @Test
    fun matchesSupportsRegexAndCommaSeparatedTokens() {
        val regexMatcher = AboFilmMatcher(abo(sender = "ZDF", title = "#:.*tagesschau.*"))
        val tokenMatcher = AboFilmMatcher(abo(sender = "ZDF", title = "Tagesschau,heute journal"))

        assertTrue(regexMatcher.matchesText(film(sender = "ZDF", title = "Die Tagesschau um acht")))
        assertTrue(tokenMatcher.matchesText(film(sender = "ZDF", title = "Heute Journal")))
        assertFalse(tokenMatcher.matchesText(film(sender = "ZDF", title = "Sportschau")))
    }

    @Test
    fun emptyTextConditionsMatchEveryFilm() {
        val matcher = AboFilmMatcher(abo(sender = "ZDF"))

        assertTrue(matcher.matchesText(film(sender = "ARD", title = "anything")))
        assertTrue(matcher.matches(film(sender = "ZDF", title = "anything")))
    }

    @Test
    fun themaConditionRequiresAnExactThema() {
        val matcher = AboFilmMatcher(abo(sender = "ZDF", thema = "News"))

        assertTrue(matcher.matchesText(film(sender = "ZDF", thema = "news", title = "x")))
        assertFalse(matcher.matchesText(film(sender = "ZDF", thema = "Sport", title = "x")))
    }

    @Test
    fun countingAndAssignmentAgreeOnTheSelectedFilms() {
        val abo = abo(sender = "ZDF", title = "Tagesschau")
        val films = listeFilme(
            film(sender = "ZDF", title = "Tagesschau"),
            film(sender = "ARD", title = "Tagesschau"),
        )

        val counts = AboFilmCounts.countMatchingFilms(listOf(abo), films)
        AboFilmAssignmentService().assignAbosToFilms(listOf(abo), films, removeMissingAbos = false)

        assertEquals(1, counts[abo])
        assertEquals(1, films.count { it.abo === abo })
    }

    @Test
    fun countedFilmsAreAlwaysAssignedToAnAbo() {
        val abos = listOf(
            abo(sender = "ZDF", title = "Tagesschau"),
            abo(sender = "ARD", title = "Sportschau"),
        )
        val films = listeFilme(
            film(sender = "ZDF", title = "Tagesschau"),
            film(sender = "ARD", title = "Sportschau"),
            film(sender = "ARTE", title = "Dokumentation"),
        )

        val counts = AboFilmCounts.countMatchingFilms(abos, films)
        val countedFilms = films.filter { film -> abos.any { abo -> AboFilmMatcher(abo).matches(film) } }
        AboFilmAssignmentService().assignAbosToFilms(abos, films, removeMissingAbos = false)

        assertEquals(2, countedFilms.size)
        countedFilms.forEach { film -> assertTrue(film.abo != null, "counted film must be assigned: ${film.title}") }
        assertNull(films.single { it.title == "Dokumentation" }.abo)
        assertEquals(1, counts[abos[0]])
    }

    @Test
    fun assignmentKeepsTheFirstTextMatchWhenNoAboMatchesTheLength() {
        val shortAbo = abo(sender = "ZDF", title = "Tagesschau", minimumMinutes = 30, filmLengthState = FilmLengthState.MINIMUM)
        val films = listeFilme(film(sender = "ZDF", title = "Tagesschau", lengthSeconds = 60))

        AboFilmAssignmentService().assignAbosToFilms(listOf(shortAbo), films, removeMissingAbos = false)

        assertNull(
            AboFilmCounts.countMatchingFilms(listOf(shortAbo), films)[shortAbo],
            "the length filter rejects the only film, so the abo is not counted",
        )
        assertTrue(films.single().abo === shortAbo, "the text match is kept even though the length filter rejects it")
    }

    @Test
    fun countingIsIndependentOfTheDefaultLocale() {
        val abo = abo(sender = "ZDF", title = "\u0130STANBUL")
        val films = listOf(film(sender = "ZDF", title = "\u0130STANBUL"))

        val results = LOCALES.associateWith { locale ->
            withDefaultLocale(locale) { AboFilmCounts.countMatchingFilms(listOf(abo), films)[abo] }
        }

        assertEquals(setOf(1), results.values.toSet(), "counts differ per locale: $results")
    }

    @Test
    fun countingAndAssignmentStayInSyncUnderEveryDefaultLocale() {
        val abo = abo(sender = "ZDF", title = "\u0130STANBUL")
        val films = listeFilme(film(sender = "ZDF", title = "\u0130STANBUL"))

        for (locale in LOCALES) {
            withDefaultLocale(locale) {
                val assigned = listeFilme(film(sender = "ZDF", title = "\u0130STANBUL"))
                AboFilmAssignmentService().assignAbosToFilms(listOf(abo), assigned, removeMissingAbos = false)
                val count = AboFilmCounts.countMatchingFilms(listOf(abo), films)[abo]

                assertEquals(
                    1,
                    count,
                    "abo must be counted under $locale",
                )
                assertEquals(
                    count,
                    assigned.count { it.abo === abo },
                    "counting and assignment disagree under $locale",
                )
            }
        }
    }

    private fun abo(
        sender: String = "",
        thema: String = "",
        title: String = "",
        minimumMinutes: Int = 0,
        filmLengthState: FilmLengthState = FilmLengthState.MINIMUM,
    ): DatenAbo =
        DatenAbo().apply {
            this.sender = sender
            this.thema = thema
            this.title = title
            mindestDauerMinuten = minimumMinutes
            this.filmLengthState = filmLengthState
        }

    private fun film(
        sender: String = "",
        thema: String = "",
        title: String = "",
        lengthSeconds: Int = 0,
    ): DatenFilm =
        DatenFilm().apply {
            this.sender = sender
            this.thema = thema
            this.title = title
            setFilmLengthSeconds(lengthSeconds)
        }

    private fun listeFilme(vararg films: DatenFilm): ListeFilme =
        ListeFilme().apply { addAll(films.toList()) }

    private inline fun <T> withDefaultLocale(locale: Locale, block: () -> T): T {
        val previous = Locale.getDefault()
        Locale.setDefault(locale)
        return try {
            block()
        } finally {
            Locale.setDefault(previous)
        }
    }

    private companion object {
        private val LOCALES = listOf(Locale.ROOT, Locale.GERMANY, Locale.forLanguageTag("tr-TR"), Locale.US)
    }
}
