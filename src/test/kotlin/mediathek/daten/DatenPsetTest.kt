package mediathek.daten

import mediathek.config.Daten
import org.junit.jupiter.api.AfterEach
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.BeforeEach
import org.junit.jupiter.api.Test

internal class DatenPsetTest {
    private lateinit var daten: Daten

    @BeforeEach
    fun setUp() {
        daten = Daten()
    }

    @AfterEach
    fun tearDown() {
        daten.downloads.shutdown()
    }

    @Test
    fun editingAbspielenFlagDoesNotResetGlobalPlaybackSelection() {
        val listePset = daten.programSets.list
        val originalState = ListePset()
        originalState.addAll(listePset)
        try {
            listePset.clear()

            val active = DatenPset("active")
            val other = DatenPset("other")
            listePset.add(active)
            listePset.add(other)
            listePset.activateAsPlayer(active)

            val temporary = DatenPset()
            temporary.setAbspielen(true)

            assertTrue(active.istAbspielen())
            assertFalse(other.istAbspielen())
            assertTrue(temporary.istAbspielen())
        } finally {
            listePset.clear()
            listePset.addAll(originalState)
        }
    }

    @Test
    fun directAddKeepsOnlyOnePlaybackSelection() {
        val listePset = ListePset()

        val first = DatenPset("first")
        first.setAbspielen(true)
        listePset.add(first)

        val second = DatenPset("second")
        second.setAbspielen(true)
        listePset.add(second)

        assertFalse(first.istAbspielen())
        assertTrue(second.istAbspielen())
        assertEquals(second, listePset.psetAbspielen)
    }

    @Test
    fun addAllKeepsOnlyLastPlaybackSelectionFromIncomingCollection() {
        val listePset = ListePset()

        val existing = DatenPset("existing")
        existing.setAbspielen(true)
        listePset.add(existing)

        val firstIncoming = DatenPset("firstIncoming")
        firstIncoming.setAbspielen(true)
        val secondIncoming = DatenPset("secondIncoming")
        secondIncoming.setAbspielen(true)

        listePset.addAll(listOf(firstIncoming, secondIncoming))

        assertFalse(existing.istAbspielen())
        assertFalse(firstIncoming.istAbspielen())
        assertTrue(secondIncoming.istAbspielen())
        assertEquals(secondIncoming, listePset.psetAbspielen)
    }

    @Test
    fun copyPreservesMetadataAndCopiesProgramsWithoutInheritingPlayback() {
        val source = DatenPset("Set").apply {
            infoUrl = "https://example.invalid/info"
            setMp4Metadata(true)
            setAbspielen(true)
            addProg(DatenProg("Program"))
        }

        val copy = source.copy()
        copy.getProg(0).name = "Edited"

        assertEquals("Kopie-Set", copy.name)
        assertEquals(source.infoUrl, copy.infoUrl)
        assertTrue(copy.shouldWriteMp4Metadata())
        assertTrue(copy.istButton())
        assertFalse(copy.istAbspielen())
        assertTrue(source.istAbspielen())
        assertEquals("Program", source.getProg(0).name)
    }

    @Test
    fun newProgramSetUsesLegacyDefaults() {
        val set = DatenPset()

        assertTrue(set.isThemaAnlegen)
        assertFalse(set.istAbspielen())
        assertFalse(set.istSpeichern())
        assertFalse(set.istButton())
        assertFalse(set.istAbo())
        assertFalse(set.shouldCreateInfofile())
        assertFalse(set.shouldDownloadSubtitle())
        assertFalse(set.shouldWriteMp4Metadata())
        assertEquals(FilmResolution.Enum.NORMAL, set.aufloesung)
    }
}
