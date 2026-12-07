package mediathek.tool

import org.junit.jupiter.api.Assertions.assertEquals
import org.junit.jupiter.api.Test

class UrlQueryTest {
    @Test
    fun removesQueryAndRetainsFragmentWithLegacyUriNormalization() {
        assertEquals(
            "https://example.invalid/a/b%20c.mp4#part?next",
            "https://example.invalid/a%2Fb%20c.mp4?token=example#part?next".withoutUrlQuery(),
        )
    }

    @Test
    fun leavesQuerylessAndInvalidUrlsUnchanged() {
        val queryless = "https://example.invalid/a%2Fb.mp4#part"
        assertEquals(queryless, queryless.withoutUrlQuery())
        val invalid = "https://example.invalid/bad path.mp4?token=example"
        assertEquals(invalid, invalid.withoutUrlQuery())
    }
}
