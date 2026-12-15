/* Glazed Lists                                                 (c) 2003-2006 */
/* http://publicobject.com/glazedlists/                      publicobject.com,*/
/*                                                     O'Dell Engineering Ltd.*/
package ca.odell.glazedlists.impl.filter

/**
 * Matches a configured subtext against the start of an input string without regard to case.
 *
 * The subtext is folded one code point at a time through the shared folding in
 * [AbstractTextSearchStrategy], so the comparison never depends on the JVM default locale and a
 * length-changing case conversion cannot shift the compared characters.
 *
 * @author James Lemieux
 */
internal open class StartsWithCaseInsensitiveTextSearchStrategy : AbstractTextSearchStrategy() {
    private var subtextChars: CharArray? = null

    override fun setSubtext(subtext: String) {
        subtextChars = CharArray(subtext.length) { index -> foldCaseAt(subtext, index) }
    }

    override fun indexOf(text: String): Int {
        val currentSubtextChars = checkNotNull(subtextChars) {
            "setSubtext must be called with a valid value before this method can operate"
        }

        if (text.length < currentSubtextChars.size) return -1

        for (index in currentSubtextChars.indices) {
            if (currentSubtextChars[index] != foldMappedCaseAt(text, index)) return -1
        }
        return 0
    }
}
