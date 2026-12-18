package mediathek.controller.starter

import mediathek.controller.history.*
import mediathek.daten.DatenFilm
import mediathek.tool.sql.SqlDatabaseConfig
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.io.TempDir
import java.nio.file.Path
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit

internal class DownloadSeenHistoryWriterTest {
    private val film = DatenFilm().apply { urlNormalQuality = "https://example.invalid/a" }
    private val first = DownloadRunState()
    private val second = DownloadRunState()
    private val events = mutableListOf<Boolean>()

    @Test
    fun slowDownloadWriteDoesNotBlockManualActionAndCloseDrainsInOrder() {
        val started = CountDownLatch(1)
        val release = CountDownLatch(1)
        FilmHistoryWriter({
            started.countDown()
            check(release.await(5, TimeUnit.SECONDS))
            setOf(film.urlNormalQuality)
        }, { true }, { seen, _ -> events += seen }).use { writer ->
            writer.startDownloads(listOf(first to film))
            try {
                assertTrue(started.await(5, TimeUnit.SECONDS))
                writer.mark(listOf(film), false)
                assertTrue(events.isEmpty())
            } finally {
                release.countDown()
            }
        }
        assertEquals(listOf(true, false), events)
    }

    private fun withStore(dir: Path, test: (FilmHistoryWriter, SeenHistoryStore) -> Unit) {
        val path = dir.resolve("history.db")
        SeenHistoryStore(SqlDatabaseConfig.createDataSource(path), path).use { store ->
            FilmHistoryWriter(store::insertSeenEntries, {
                store.removeSeenUrls(SeenHistorySource.FILM, it)
                true
            }, { seen, _ -> events += seen }).use { writer -> test(writer, store) }
        }
    }

    @Test
    fun failurePreservesPreexistingAndLaterExplicitMarks(@TempDir dir: Path) = withStore(dir) { writer, store ->
        val other = DatenFilm().apply { urlNormalQuality = "https://example.invalid/b" }
        writer.mark(listOf(film), true)
        writer.startDownloads(listOf(first to film, second to other))
        writer.mark(listOf(other), true)
        first.markError()
        second.markError()
        writer.flush()
        assertEquals(setOf(film.urlNormalQuality, other.urlNormalQuality), store.loadUrls(SeenHistorySource.FILM))
        assertFalse(false in events)
    }

    @Test
    fun onlyLastFailureCanUndoAnOverlappingDownloadMark(@TempDir dir: Path) = withStore(dir) { writer, store ->
        writer.startDownloads(listOf(first to film))
        writer.startDownloads(listOf(second to film))
        first.markError()
        writer.flush()
        assertTrue(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
        second.markError()
        writer.flush()
        assertFalse(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
        assertEquals(listOf(true, true, false), events)
    }

    @Test
    fun resetAndSuccessfulSiblingProtectNewerMark(@TempDir dir: Path) = withStore(dir) { writer, store ->
        val old = DownloadRunState()
        writer.startDownloads(listOf(old to film))
        writer.reset {
            store.removeAllEntries()
            true
        }
        writer.startDownloads(listOf(first to film, second to film))
        old.markError()
        first.markFinished()
        second.markError()
        writer.flush()
        assertTrue(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
        assertFalse(false in events)
    }

    @Test
    fun mixedBatchDeduplicatesStorageButPublishesAllEligibleOccurrences() {
        val other = DatenFilm().apply { urlNormalQuality = film.urlNormalQuality }
        val live = DatenFilm().apply {
            isLivestream = true
            urlNormalQuality = "https://example.invalid/live"
        }
        val urls = mutableListOf<String>()
        val published = mutableListOf<DatenFilm>()
        FilmHistoryWriter({ rows ->
            urls += rows.map { it.url }
            urls.toSet()
        }, { false }, { _, films -> published += films }).use { writer ->
            writer.mark(listOf(film, live, DatenFilm(), other), true)
        }
        assertEquals(listOf(film.urlNormalQuality), urls)
        assertEquals(2, published.size)
        assertSame(film, published.first())
        assertSame(other, published.last())
    }

    @Test
    fun failedResetRetainsOwnershipAndLaterSuccessfulResetOrdersSubsequentWrites(@TempDir dir: Path) =
        withStore(dir) { writer, store ->
            writer.startDownloads(listOf(first to film))
            writer.reset { false }
            first.markError()
            assertFalse(writer.flush())
            assertFalse(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
            writer.startDownloads(listOf(second to film))
            writer.reset {
                store.removeAllEntries()
                true
            }
            writer.mark(listOf(film), true)
            second.markError()
            assertTrue(writer.flush())
            assertTrue(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
        }
}
