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

import mediathek.gui.tabs.tab_film.search.LuceneSyntaxScanner.Kind
import mediathek.gui.tabs.tab_film.search.LuceneSyntaxScanner.Kind.*
import mediathek.gui.tabs.tab_film.search.LuceneSyntaxScanner.Span
import org.junit.jupiter.api.Assertions.assertEquals
import org.junit.jupiter.api.Test

internal class LuceneSyntaxScannerTest {
    @Test
    fun `highlights field clauses, groups, and standalone Boolean operators`() {
        assertHighlights(
            """(titel:"Rock AND Roll" OR thema=Jazz) && NOT sender:ZDF || (+titel:Blues -thema:Jazz !sender:ARD)""",
            GROUP to "(", FIELD to "titel", PHRASE to """"Rock AND Roll"""", BOOLEAN to "OR",
            FIELD to "thema", GROUP to ")", BOOLEAN to "&&", BOOLEAN to "NOT", FIELD to "sender",
            BOOLEAN to "||", GROUP to "(", BOOLEAN to "+", FIELD to "titel", BOOLEAN to "-",
            FIELD to "thema", BOOLEAN to "!", FIELD to "sender", GROUP to ")",
        )
        assertHighlights("and or not ANDromeda Rock&&Roll Jazz||Blues 123:film")
    }

    @Test
    fun `recognizes fields only at clause boundaries`() {
        assertHighlights(
            """titel: value:extra "phrase":plain /regex/:plain titel:(thema : Musik) fn:ordered(Rock Roll)""",
            FIELD to "titel", PHRASE to """"phrase"""", FIELD to "titel", GROUP to "(",
            FIELD to "thema", GROUP to ")", GROUP to "(", GROUP to ")",
        )
    }

    @Test
    fun `honors escapes in terms, field names, phrases, and regex literals`() {
        assertHighlights(
            """titel\:Tat \AND foo\"bar \(literal\) my\:field:"A \"OR\" B" OR titel:/A\/(OR)[a:b]/""",
            FIELD to """my\:field""", PHRASE to """"A \"OR\" B"""", BOOLEAN to "OR", FIELD to "titel",
        )
    }

    @Test
    fun `keeps range bounds together and handles mixed delimiters and comparisons`() {
        assertHighlights(
            """title:{"A ] AND B" TO "Z }"} OR length:[10 TO 90} AND length >= 30""",
            FIELD to "title", RANGE to """{"A ] AND B" TO "Z }"}""", BOOLEAN to "OR",
            FIELD to "length", RANGE to "[10 TO 90}", BOOLEAN to "AND", FIELD to "length", RANGE to ">= 30",
        )
        assertHighlights("""titel:[a"b TO z]""", FIELD to "titel", RANGE to """[a"b TO z]""")
    }

    @Test
    fun `a lone quote in a bare range bound leaves following clauses outside the range`() {
        for (range in listOf("""["abc TO xyz]""", """{abc TO "xyz]""")) {
            assertHighlights(
                "titel:$range OR sender:ard",
                FIELD to "titel", RANGE to range, BOOLEAN to "OR", FIELD to "sender",
            )
        }
    }

    @Test
    fun `quoted range bounds can contain escaped quotes and closing brackets`() {
        val range = """["a \" ] b" TO z]"""
        assertHighlights(
            "titel:$range OR sender:ard",
            FIELD to "titel", RANGE to range, BOOLEAN to "OR", FIELD to "sender",
        )
    }

    @Test
    fun `tolerates unfinished input`() {
        assertHighlights("titel:\"Tat", FIELD to "titel", PHRASE to "\"Tat")
        assertHighlights("titel:\"A\\", FIELD to "titel", PHRASE to "\"A\\")
        assertHighlights("titel:/A AND (b", FIELD to "titel")
        assertHighlights("length:{10 TO ", FIELD to "length", RANGE to "{10 TO ")
        assertHighlights("(titel:", GROUP to "(", FIELD to "titel")
        assertHighlights("length >=", FIELD to "length", RANGE to ">=")
    }

    @Test
    fun `returns Swing document offsets across supplementary characters`() {
        assertEquals(
            listOf(Span(FIELD, 3, 8), Span(PHRASE, 9, 15), Span(BOOLEAN, 16, 19)),
            LuceneSyntaxScanner.scan("🎬 titel:\"🎵 ä\" AND Ende"),
        )
    }

    private fun assertHighlights(query: String, vararg expected: Pair<Kind, String>) {
        var offset = 0
        val spans = expected.map { [kind, token] ->
            val start = query.indexOf(token, offset)
            check(start >= 0)
            offset = start + token.length
            Span(kind, start, offset)
        }
        assertEquals(spans, LuceneSyntaxScanner.scan(query), query)
    }
}
