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

internal object LuceneSyntaxScanner {
    enum class Kind { FIELD, BOOLEAN, PHRASE, RANGE, GROUP }

    /** UTF-16 offsets with an exclusive end, as used by Swing documents. */
    data class Span(val kind: Kind, val start: Int, val end: Int)

    private val booleanTerms = setOf("AND", "OR", "NOT", "&&", "||")
    private val number = Regex("[0-9]+(?:\\.[0-9]+)?")

    // Follow StandardQueryParser's token boundaries without requiring a complete query.
    fun scan(query: String): List<Span> = buildList {
        var index = 0
        var fieldValuePending = false

        while (index < query.length) {
            val start = index
            val ch = query[index]
            when {
                ch.isQuerySpace() -> index++
                ch == '"' -> {
                    index = query.afterLiteral(index, '"') ?: query.length
                    add(Span(Kind.PHRASE, start, index))
                    fieldValuePending = false
                }
                ch == '/' -> {
                    index = query.afterLiteral(index, '/') ?: query.length
                    fieldValuePending = false
                }
                ch == '[' || ch == '{' -> {
                    index = query.afterRange(index)
                    add(Span(Kind.RANGE, start, index))
                    fieldValuePending = false
                }
                ch == '(' || ch == ')' -> {
                    index++
                    add(Span(Kind.GROUP, start, index))
                    fieldValuePending = false
                }
                ch in "!+-" -> {
                    index++
                    add(Span(Kind.BOOLEAN, start, index))
                }
                ch in ":=<>^@" -> {
                    index++
                    fieldValuePending = true
                }
                ch in "]}~" -> index++
                else -> {
                    index = query.afterTerm(index)
                    val term = query.substring(start, index)
                    val separator = query.afterSpace(index)
                    val separatorChar = query.getOrNull(separator)
                    when {
                        term in booleanTerms -> {
                            add(Span(Kind.BOOLEAN, start, index))
                            if (term != "NOT") fieldValuePending = false
                        }
                        term == "fn" && query.getOrNull(index) == ':' -> {
                            // The parser reserves the exact prefix fn: for interval functions.
                            index++
                            fieldValuePending = true
                        }
                        !fieldValuePending && separatorChar != null &&
                            separatorChar in ":=<>" && !number.matches(term) -> {
                            add(Span(Kind.FIELD, start, index))
                            if (separatorChar == '<' || separatorChar == '>') {
                                index = query.afterComparison(separator)
                                add(Span(Kind.RANGE, separator, index))
                            } else {
                                index = separator + 1
                                fieldValuePending = true
                            }
                        }
                        else -> fieldValuePending = false
                    }
                }
            }
        }
    }

    private fun String.afterTerm(start: Int): Int {
        var index = start
        while (index < length && !this[index].isTermEnd()) {
            index = if (this[index] == '\\') skipEscape(index) else index + 1
        }
        return index
    }

    private fun String.afterLiteral(start: Int, delimiter: Char): Int? {
        var index = start + 1
        while (index < length) {
            when (this[index]) {
                '\\' -> index = skipEscape(index)
                delimiter -> return index + 1
                else -> index++
            }
        }
        return null
    }

    private fun String.afterRange(start: Int): Int {
        var index = start + 1
        while (index < length) {
            when (this[index]) {
                '\\' -> index = skipEscape(index)
                '"' -> index = if (index == start + 1 || this[index - 1].isQuerySpace()) {
                    // Lucene allows a lone quote as part of a bare range bound.
                    afterLiteral(index, '"') ?: (index + 1)
                } else index + 1
                ']', '}' -> return index + 1
                else -> index++
            }
        }
        return index
    }

    private fun String.afterComparison(start: Int): Int {
        val operatorEnd = start + if (getOrNull(start + 1) == '=') 2 else 1
        val bound = afterSpace(operatorEnd)
        val first = getOrNull(bound) ?: return operatorEnd
        return when {
            first == '"' -> afterLiteral(bound, '"') ?: length
            first.isTermEnd() || first in "+-" -> operatorEnd
            else -> afterTerm(bound)
        }
    }

    private fun String.skipEscape(index: Int): Int = (index + 2).coerceAtMost(length)

    private fun String.afterSpace(start: Int): Int {
        var index = start
        while (index < length && this[index].isQuerySpace()) index++
        return index
    }

    private fun Char.isQuerySpace(): Boolean = this in " \t\r\n\u3000"

    private fun Char.isTermEnd(): Boolean = isQuerySpace() || this in "!():=<>[]{}^~@\"/"
}
