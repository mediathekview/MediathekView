package mediathek.tool

import mediathek.tool.sender_icon_cache.SenderIconCacheLoader
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import java.util.concurrent.atomic.AtomicBoolean

class ArteSenderTest {
    @Test
    fun baseAndSupportedLocalesAreRecognizedRegardlessOfCase() {
        assertTrue(ArteSender.matches("ARTE"))
        assertTrue(ArteSender.matchesSupported("ARTE"))
        assertNull(ArteSender.localeCode("ARTE"))
        for (locale in listOf("de", "en", "es", "fr", "it", "pl")) {
            val sender = "ArTe.${locale.uppercase()}"
            assertTrue(ArteSender.matches(sender))
            assertTrue(ArteSender.matchesSupported(sender))
            assertEquals(locale, ArteSender.localeCode(sender))
            assertEquals(locale, ArteSender.supportedLocaleCode(sender))
        }
    }

    @Test
    fun unlistedLocaleIsAcceptedForQualityAndBadgesButHasNoHlsOrIconSupport() {
        assertTrue(ArteSender.matches("ARTE.RO"))
        assertEquals("ro", ArteSender.localeCode("ARTE.RO"))
        assertFalse(ArteSender.matchesSupported("ARTE.RO"))
        assertNull(ArteSender.supportedLocaleCode("ARTE.RO"))
        for (mode in listOf(true, false)) {
            val loader = SenderIconCacheLoader(AtomicBoolean(mode))
            assertTrue(loader.load(" ARTE.FR ").isPresent)
            assertTrue(loader.load("ARTE").isPresent)
            assertTrue(loader.load("ARTE.RO").isEmpty)
        }
    }

    @Test
    fun matchingPoliciesKeepWhitespaceAndUnicodeBehavior() {
        for (malformed in listOf(" ARTE", "ARTE.DE ", "ARTE.DEU", "ARTE.", "ARTEFACT")) {
            assertFalse(ArteSender.matches(malformed))
            assertFalse(ArteSender.matchesSupported(malformed))
            assertNull(ArteSender.localeCode(malformed))
        }
        assertTrue(ArteSender.matchesSupported("ARTE.İT"))
        assertNull(ArteSender.localeCode("ARTE.İT"))
        assertTrue(ArteSender.matchesSupported("ARTE.Eſ"))
        assertNull(ArteSender.supportedLocaleCode("ARTE.Eſ"))
    }
}
