package mediathek.filmlisten

import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test

class FilmListLoadProgressTest {
    @Test
    fun `completed creates successful completion progress`() {
        (val senderUrl, val text, val max, val progress, val failed) = FilmListLoadProgress.completed(failed = false)

        assertEquals("", senderUrl)
        assertEquals("", text)
        assertEquals(100, max)
        assertEquals(100, progress)
        assertFalse(failed)
    }

    @Test
    fun `completed creates failed completion progress`() {
        (val senderUrl, val text, val max, val progress, val failed) = FilmListLoadProgress.completed(failed = true)

        assertEquals("", senderUrl)
        assertEquals("", text)
        assertEquals(100, max)
        assertEquals(100, progress)
        assertTrue(failed)
    }

    @Test
    fun `started creates reader start progress`() {
        (val senderUrl, val text, val max, val progress, val failed) = FilmListLoadProgress.started("https://example.invalid/list.json")

        assertEquals("https://example.invalid/list.json", senderUrl)
        assertEquals("", text)
        assertEquals(100, max)
        assertEquals(0, progress)
        assertFalse(failed)
    }

    @Test
    fun `downloading creates reader download progress`() {
        (
            val senderUrl,
            val text,
            val max,
            val progress,
            val failed,
        ) = FilmListLoadProgress.downloading("https://example.invalid/list.json", progress = 42)

        assertEquals("https://example.invalid/list.json", senderUrl)
        assertEquals("Download", text)
        assertEquals(100, max)
        assertEquals(42, progress)
        assertFalse(failed)
    }

    @Test
    fun `finished creates reader finished progress`() {
        (
            val senderUrl,
            val text,
            val max,
            val progress,
            val failed,
        ) = FilmListLoadProgress.finished("https://example.invalid/list.json", progress = 87)

        assertEquals("https://example.invalid/list.json", senderUrl)
        assertEquals("", text)
        assertEquals(100, max)
        assertEquals(87, progress)
        assertFalse(failed)
    }
}
