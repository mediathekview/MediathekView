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

package mediathek.tool

import mediathek.daten.DatenFilm
import mediathek.daten.blacklist.BlacklistRule
import mediathek.daten.blacklist.CompiledBlacklistMatcher
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import java.util.*

/**
 * Locks the locale policy of the case-insensitive matching helpers.
 *
 * Filter tokens are built with `Locale.ROOT` (see `ListeAbo`, `SearchFieldData`, `LuceneIndexWorker`),
 * so every haystack has to be folded the same way. A locale-sensitive fold silently stops matching
 * under a Turkish default locale, where `"ISTANBUL"` folds to `"ıstanbul"` and `"i"`/`"I"` are
 * different letters.
 */
internal class CaseInsensitiveMatchingLocaleTest {

    @Test
    fun pruefenMatchesRegardlessOfTheDefaultLocale() {
        val filter = arrayOf("istanbul")
        val text = "ISTANBUL"

        for (locale in LOCALES) {
            withDefaultLocale(locale) {
                assertTrue(Filter.pruefen(filter, text), "pruefen must match under $locale")
            }
        }
    }

    @Test
    fun pruefenFoldsTheHaystackWithLocaleRoot() {
        withDefaultLocale(TURKISH) {
            assertTrue(Filter.pruefen(arrayOf("istanbul"), "ISTANBUL"))
            assertTrue(Filter.pruefen(arrayOf("sendung"), "Die SENDUNG"))
            assertTrue(Filter.pruefen(arrayOf("i"), "I"))
            assertFalse(Filter.pruefen(arrayOf("istanbul"), "IZMIR"))
        }
    }

    @Test
    fun pruefenIsLocaleIndependentForEverySamplePair() {
        val samples = listOf(
            arrayOf("istanbul") to "ISTANBUL",
            arrayOf("istanbul") to "Istanbul",
            arrayOf("i") to "I",
            arrayOf("zdf") to "ZDF heute",
            arrayOf("ard", "zdf") to "ZDF heute",
            arrayOf("sendung") to "die SENDUNG",
            arrayOf("strasse") to "STRASSE",
        )

        val expected = samples.map { (filter, text) -> withDefaultLocale(Locale.ROOT) { Filter.pruefen(filter, text) } }

        for (locale in listOf(Locale.GERMANY, TURKISH, Locale.US)) {
            withDefaultLocale(locale) {
                samples.forEachIndexed { index, (filter, text) ->
                    assertEquals(
                        expected[index],
                        Filter.pruefen(filter, text),
                        "pruefen(${filter.toList()}, $text) must not depend on $locale",
                    )
                }
            }
        }
    }

    @Test
    fun tokenLoopHelpersAgreeOnPreLowercasedText() {
        val samples = listOf(
            arrayOf("") to "",
            arrayOf("") to "anything",
            arrayOf("ard") to "ard",
            arrayOf("ard", "zdf") to "zdf heute",
            arrayOf("zdf") to "ard",
            arrayOf("istanbul") to "i\u0307stanbul",
            arrayOf("istanbul", "izmir") to "izmir",
        )

        for ((filter, text) in samples) {
            assertEquals(
                Filter.checkLowercase(filter, text),
                Filter.checkContainsIgnoreCase(filter, text),
                "token loop helpers disagree for filter=${filter.toList()} text=$text",
            )
        }
    }

    @Test
    fun blacklistTokenFoldingIsLocaleIndependent() {
        val film = film(title = "\u0130STANBUL")
        val rule = BlacklistRule(sender = "ARD", titel = "\u0130STANBUL")

        val results = LOCALES.associateWith { locale ->
            withDefaultLocale(locale) { CompiledBlacklistMatcher(listOf(rule)).matches(film) }
        }

        assertEquals(
            setOf(true),
            results.values.toSet(),
            "blacklist matching must not depend on the default locale: $results",
        )
    }

    @Test
    fun blacklistMatcherFoldsWithoutLosingDottedCapitalI() {
        val film = film(title = "\u0130STANBUL")

        for (locale in LOCALES) {
            withDefaultLocale(locale) {
                assertTrue(
                    CompiledBlacklistMatcher(listOf(BlacklistRule(sender = "ARD", titel = "\u0130STANBUL"))).matches(film),
                    "dotted capital I rule must match under $locale",
                )
                assertTrue(
                    CompiledBlacklistMatcher(listOf(BlacklistRule(sender = "ARD", titel = "istanbul"))).matches(film),
                    "plain rule must match under $locale",
                )
            }
        }
    }

    @Test
    fun urlPrefixAndSuffixChecksAreLocaleIndependent() {
        for (locale in LOCALES) {
            withDefaultLocale(locale) {
                assertTrue(GuiFunktionenProgramme.checkPrefix("ISTANBUL", "istanbul-mediathek"))
                assertTrue(GuiFunktionenProgramme.checkSuffix("ISTANBUL", "mediathek-istanbul"))
                assertTrue(GuiFunktionenProgramme.checkPrefix("https://example.com/", "HTTPS://EXAMPLE.COM/foo"))
                assertFalse(GuiFunktionenProgramme.checkPrefix("ISTANBUL", "izmir-mediathek"))
            }
        }
    }

    private fun film(title: String): DatenFilm =
        DatenFilm().apply {
            sender = "ARD"
            thema = "News"
            this.title = title
        }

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
        private val TURKISH = Locale.forLanguageTag("tr-TR")
        private val LOCALES = listOf(Locale.ROOT, Locale.GERMANY, TURKISH, Locale.US)
    }
}
