/* Glazed Lists                                                 (c) 2003-2006 */
/* http://publicobject.com/glazedlists/                      publicobject.com,*/
/*                                                     O'Dell Engineering Ltd.*/
package ca.odell.glazedlists.impl.filter

/**
 * Shared optional character mapping and locale-independent case folding for text-search strategies.
 *
 * The folding lives here so every case-insensitive strategy compares code points the same way. Folding
 * per code point keeps the comparison length-stable, which whole-string case conversion does not: a
 * `String.uppercase()` turns `ß` into `SS` and `İ` into two characters, so any strategy that folds a
 * whole subtext into a `CharArray` and then indexes it by position reads the wrong characters.
 */
internal abstract class AbstractTextSearchStrategy : TextSearchStrategy {
    private var characterMap: CharArray? = null

    override fun setCharacterMap(charMap: CharArray?) {
        characterMap = charMap
    }

    /** Maps [character] when the configured map contains an entry for it. */
    protected open fun map(character: Char): Char {
        val currentMap = characterMap
        return if (currentMap != null && character.code < currentMap.size) {
            currentMap[character.code]
        } else {
            character
        }
    }

    /** Folds [value] at [index] to lower case, without applying the configured character map. */
    protected fun foldCaseAt(value: String, index: Int): Char = foldCaseAt(value, index, applyCharacterMap = false)

    /** Folds [value] at [index] to lower case, after applying the configured character map. */
    protected fun foldMappedCaseAt(value: String, index: Int): Char =
        foldCaseAt(value, index, applyCharacterMap = true)

    /**
     * Folds one code point of [value] to lower case, independent of the JVM default locale.
     *
     * Surrogate pairs are folded as a single code point so astral characters compare correctly; the
     * returned `Char` is the corresponding half of the folded pair.
     */
    private fun foldCaseAt(value: String, index: Int, applyCharacterMap: Boolean): Char {
        val character = characterAt(value, index, applyCharacterMap)

        if (character.isHighSurrogate() && index + 1 < value.length) {
            val lowSurrogate = characterAt(value, index + 1, applyCharacterMap)
            if (lowSurrogate.isLowSurrogate()) {
                val foldedCodePoint = foldCase(Character.toCodePoint(character, lowSurrogate))
                if (Character.isSupplementaryCodePoint(foldedCodePoint)) {
                    return Character.highSurrogate(foldedCodePoint)
                }
            }
        } else if (character.isLowSurrogate() && index > 0) {
            val highSurrogate = characterAt(value, index - 1, applyCharacterMap)
            if (highSurrogate.isHighSurrogate()) {
                val foldedCodePoint = foldCase(Character.toCodePoint(highSurrogate, character))
                if (Character.isSupplementaryCodePoint(foldedCodePoint)) {
                    return Character.lowSurrogate(foldedCodePoint)
                }
            }
        }

        return foldCase(character.code).toChar()
    }

    private fun characterAt(value: String, index: Int, applyCharacterMap: Boolean): Char {
        val character = value[index]
        return if (applyCharacterMap) map(character) else character
    }
}

/** Applies the locale-independent code-point folding used by case-insensitive string comparison. */
private fun foldCase(codePoint: Int): Int = Character.toLowerCase(Character.toUpperCase(codePoint))
