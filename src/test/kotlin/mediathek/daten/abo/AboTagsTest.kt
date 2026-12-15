package mediathek.daten.abo

import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test

class AboTagsTest {

    @Test
    fun fromXmlTag() {
        val r = AboTags.fromXmlTag("Sender")
        assertNotNull(r)
        assertEquals(AboTags.SENDER, r!!)
    }

    @Test
    fun fromIndex() {
        val r = AboTags.fromIndex(DatenAbo.ABO_SENDER)
        assertNotNull(r)
        assertEquals(AboTags.SENDER, r!!)
    }

    @Test
    fun doNotStartAutomaticallyTag() {
        val xmlTag = AboTags.fromXmlTag("nicht_automatisch_starten")
        assertNotNull(xmlTag)
        assertEquals(AboTags.DO_NOT_START_AUTOMATICALLY, xmlTag!!)

        val indexTag = AboTags.fromIndex(DatenAbo.ABO_DO_NOT_START_AUTOMATICALLY)
        assertNotNull(indexTag)
        assertEquals(AboTags.DO_NOT_START_AUTOMATICALLY, indexTag!!)
    }

    @Test
    fun filmCountColumnIsNotAConfigTag() {
        assertNull(AboTags.fromIndex(DatenAbo.ABO_FILM_COUNT))
    }
}
