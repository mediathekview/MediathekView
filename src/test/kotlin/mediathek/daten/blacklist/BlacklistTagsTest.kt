package mediathek.daten.blacklist

import org.junit.jupiter.api.Assertions.assertEquals
import org.junit.jupiter.api.Assertions.assertNotNull
import org.junit.jupiter.api.Test

class BlacklistTagsTest {

    @Test
    fun fromXmlTag() {
        val r = BlacklistTags.fromXmlTag("black-sender")
        assertNotNull(r)
        assertEquals(BlacklistTags.SENDER, r!!)
    }
}