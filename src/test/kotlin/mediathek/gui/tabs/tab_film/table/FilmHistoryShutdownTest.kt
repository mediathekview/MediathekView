package mediathek.gui.tabs.tab_film.table

import java.util.concurrent.CompletableFuture
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import kotlinx.coroutines.runBlocking
import mediathek.cli.DownloadAndQuitRunner
import mediathek.config.Daten
import mediathek.controller.history.*
import mediathek.controller.starter.DownloadAdmission
import mediathek.controller.starter.DownloadLifecycleActions
import mediathek.controller.starter.DownloadRunState
import mediathek.controller.starter.DownloadStartActions
import mediathek.daten.DatenDownload
import mediathek.daten.DatenFilm
import mediathek.daten.DatenPset
import mediathek.daten.ListeFilme
import mediathek.gui.bookmark.BookmarkData
import mediathek.gui.bookmark.BookmarkDataList
import mediathek.gui.bookmark.BookmarkJsonStore
import mediathek.gui.bookmark.finishHistoryAndBookmarks
import mediathek.tool.MessageBus
import mediathek.tool.sql.SqlDatabaseConfig
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.ValueSource

internal class FilmHistoryShutdownTest : FilmHistoryFixture() {
    @Test
    fun finalSaveReconcilesHashOnlyBookmarkWithDifferentFilmSharingUrl() = withSelectedFilm { film ->
        val other = DatenFilm(film).apply { sender = "different sender" }
        assertNotEquals(film.sha256, other.sha256)
        val file = dir.resolve("detached-at-shutdown.json")
        val bookmarks = BookmarkDataList(ListeFilme().apply { add(film) })
        val writer = FilmSeenHistoryController.writer
        try {
            val detached = BookmarkData().apply { filmHashCode = film.sha256 }
            bookmarks.getEventList().add(detached)
            writer.mark(listOf(other), true)
            assertTrue(writer.flush())
            assertNull(detached.datenFilm)
            assertFalse(detached.seen)
            assertTrue(bookmarks.finishAndSave(file))
            assertTrue(BookmarkJsonStore.read(file).single().seen)
        } finally {
            MessageBus.messageBus.unsubscribe(bookmarks)
            writer.mark(listOf(film), false)
            writer.flush()
        }
    }

    @Test
    fun shutdownDrainsAcceptedRefreshAndRejectsLateCallbacks() = withSelectedFilm { film ->
        val file = dir.resolve("last-refresh.json")
        val catalog = ListeFilme().apply { add(film) }
        val bookmarks = BookmarkDataList(catalog)
        val entered = CountDownLatch(1)
        val release = CountDownLatch(1)
        val saved = CompletableFuture<Unit>()
        val bookmark = BookmarkData().apply {
            filmHashCode = film.sha256
            addPropertyChangeListener { event ->
                if (event.propertyName == "datenFilm" && event.newValue === film) {
                    entered.countDown()
                    check(release.await(5, TimeUnit.SECONDS))
                    note = "refresh finished"
                }
            }
        }
        try {
            bookmarks.getEventList().add(bookmark)
            assertTrue(bookmarks.refreshFromCurrentFilmListAsync())
            assertTrue(entered.await(5, TimeUnit.SECONDS))
            bookmarks.stopRefreshes()
            assertFalse(bookmarks.refreshFromCurrentFilmListAsync())
            Thread.ofVirtual().start {
                try {
                    assertTrue(bookmarks.finishAndSave(file))
                    saved.complete(Unit)
                } catch (ex: Throwable) {
                    saved.completeExceptionally(ex)
                }
            }
            assertFalse(saved.isDone)
            release.countDown()
            saved.get(5, TimeUnit.SECONDS)
            assertEquals("refresh finished", BookmarkJsonStore.read(file).single().note)
            catalog.clear()
            bookmarks.refreshFromCurrentFilmList()
            assertFalse(bookmarks.refreshFromCurrentFilmListAsync())
            assertSame(film, bookmark.datenFilm)
        } finally {
            release.countDown()
            MessageBus.messageBus.unsubscribe(bookmarks)
        }
    }

    @Test
    fun shutdownRejectsLateStartsBeforePublishingRunsOrWritingHistory() = withSelectedFilm { film ->
        withHistory { writer, store, _ ->
            val admission = DownloadAdmission(writer)
            val item = DatenDownload().apply { this.film = film }
            admission.stop()
            assertFalse(admission.startAll(listOf(item)))
            assertNull(item.runtime.runState)
            assertTrue(admission.finish())
            // Even a separate caller racing with writer closure cannot expose a rejected run.
            assertFalse(DownloadAdmission(writer).startAll(listOf(item)))
            assertNull(item.runtime.runState)
            assertTrue(store.loadUrls(SeenHistorySource.FILM).isEmpty())
        }
    }

    @Test
    fun shutdownRejectsPlaybackAndSchedulerRestarts() = withSelectedFilm { film ->
        val downloads = Daten().downloads
        downloads.shutdown()
        downloads.startStarter()
        downloads.startWithProgram(DatenPset(), film, "")
        assertTrue(downloads.buttonDownloads().isEmpty())
        assertTrue(DownloadStartActions.flushSeenHistory())
        FilmSeenHistoryController().use { assertFalse(it.hasBeenSeen(film)) }
    }

    @Test
    fun finalHistoryStatusIncludesBookmarkLookupAndFileFailures() = withSelectedFilm { film ->
        val bookmarks = BookmarkDataList(ListeFilme().apply { add(film) })
        val file = dir.resolve("final.json")
        val writer = FilmSeenHistoryController.writer
        try {
            bookmarks.getEventList().add(BookmarkData().apply { filmHashCode = film.sha256 })
            writer.mark(listOf(film), true)
            assertTrue(writer.flush())
            assertFalse(finishHistoryAndBookmarks(
                saveBookmarks = { bookmarks.finishAndSave(file) { false } },
                drainHistory = writer::flush,
                maintenance = { true },
            ))
            assertTrue(bookmarks.finishAndSave(file))
            assertTrue(BookmarkJsonStore.read(file).single().seen)
            assertFalse(finishHistoryAndBookmarks(
                saveBookmarks = { bookmarks.finishAndSave(file.resolve("invalid.json")) },
                drainHistory = writer::flush,
                maintenance = { true },
            ))
        } finally {
            MessageBus.messageBus.unsubscribe(bookmarks)
            writer.mark(listOf(film), false)
            writer.flush()
        }
    }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun finalBookmarkReflectsMaintenanceAfterLastWrite(detached: Boolean) = withSelectedFilm { film ->
        val bookmarks = BookmarkDataList(ListeFilme().apply { if (!detached) add(film) })
        val file = dir.resolve("after-maintenance.json")
        val writer = FilmSeenHistoryController.writer
        try {
            val bookmark = BookmarkData().apply {
                if (detached) url = film.urlNormalQuality else filmHashCode = film.sha256
            }
            bookmarks.getEventList().add(bookmark)
            val legacy = DatenFilm(film).apply { thema = "Livestream" }
            assertTrue(finishHistoryAndBookmarks(
                saveBookmarks = { bookmarks.finishAndSave(file) },
                drainHistory = {
                    writer.mark(listOf(legacy), true)
                    assertTrue(writer.flush())
                    if (detached) assertTrue(bookmark.seen)
                    FilmSeenHistoryController().use { it.hasBeenSeen(film) }
                },
            ))
            FilmSeenHistoryController().use { assertFalse(it.hasBeenSeen(film)) }
            assertFalse(BookmarkJsonStore.read(file).single().seen)
        } finally {
            MessageBus.messageBus.unsubscribe(bookmarks)
            writer.mark(listOf(film), false)
            writer.flush()
        }
    }

    @Test
    fun cliCountsRestoredFailureButExcludesCurrentCancellation() = withSelectedFilm { film ->
        withHistory { writer, _, data ->
            val admission = DownloadAdmission(writer)
            val runner = DownloadAndQuitRunner(
                data.downloads, data.filmCatalog, data.filmListLoader, data.abos, data.configurationPersistence,
            )
            val restored = DatenDownload().apply {
                this.film = film
                DownloadLifecycleActions.markInterrupted(this)
            }
            val cancelled = DatenDownload().apply { this.film = film }
            assertTrue(admission.startAll(listOf(restored, cancelled)))
            checkNotNull(restored.runtime.runState).markError()
            val active = checkNotNull(cancelled.runtime.runState)
            active.markRunning()
            DownloadLifecycleActions.cancelIfCurrent(cancelled, active, shutdown = true)
            active.markError()
            assertTrue(restored.isInterrupted)
            assertTrue(cancelled.isInterrupted)
            runBlocking {
                assertEquals(1, runner.monitorDownloads(listOf(restored)))
                assertEquals(0, runner.monitorDownloads(listOf(cancelled)))
            }
            assertTrue(writer.flush())
        }
    }

    @Test
    fun failedDownloadOnExistingRowCannotHideUnresolvedUnseenAtShutdown() = withSelectedFilm { film ->
        val path = dir.resolve("history.db")
        SeenHistoryStore(SqlDatabaseConfig.createDataSource(path), path).use { store ->
            val writer = FilmHistoryWriter(store::insertSeenEntries, { false }, { _, _ -> })
            writer.mark(listOf(film), true)
            assertTrue(writer.flush())
            writer.mark(listOf(film), false)
            assertFalse(writer.flush())
            val run = DownloadRunState()
            writer.startDownloads(listOf(run to film))
            run.markError()
            assertFalse(writer.finish())
            assertTrue(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
        }
    }

    @Test
    fun shutdownRetriesFalseCleanupBeforeReturning() = withSelectedFilm { film ->
        var attempts = 0
        val events = mutableListOf<Boolean>()
        val run = DownloadRunState()
        FilmHistoryWriter({ setOf(film.urlNormalQuality) }, { ++attempts == 2 }, { seen, _ -> events += seen })
            .use { writer ->
                writer.startDownloads(listOf(run to film))
                run.markError()
                assertTrue(writer.finish())
                assertEquals(listOf(true, false), events)
                assertEquals(2, attempts)
            }
    }

    @Test
    fun rejectedLastWriteFailsDrainAndCloseWithoutSkippingBookmarkSave() = withSelectedFilm { film ->
        val path = dir.resolve("history.db")
        SeenHistoryStore(SqlDatabaseConfig.createDataSource(path), path).use { store ->
            sql("CREATE TRIGGER reject_insert BEFORE INSERT ON seen_history BEGIN SELECT RAISE(ABORT,'blocked'); END")
            val writer = FilmHistoryWriter(store::insertSeenEntries, { true }, { _, _ -> error("Unexpected event") })
            var saved = false
            writer.mark(listOf(film), true)
            assertFalse(writer.flush())
            assertFalse(finishHistoryAndBookmarks(
                saveBookmarks = { saved = true; true },
                drainHistory = writer::finish,
                maintenance = { true },
            ))
            assertTrue(saved)
            assertFalse(writer.finish())
            assertThrows(IllegalStateException::class.java) { writer.close() }
            assertFalse(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
        }
    }

    @Test
    fun terminalFailureBeforeShutdownSettlesBeforeAncillaryWorkFinishes() = withSelectedFilm { film ->
        withHistory { writer, store, data ->
            val start = DownloadRunState()
            writer.startDownloads(listOf(start to film))
            data.downloads.addDownload(DatenDownload().apply { runtime.runState = start })
            writer.flush()
            assertTrue(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
            start.markError()
            // The transfer has failed, but the worker has not reached finalizeDownload yet.
            data.downloads.requestStopForShutdown()
            writer.close()
            assertFalse(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
        }
    }

    @Test
    fun shutdownPersistsBookmarkAfterBlockedHistoryPublication() = withSelectedFilm { film ->
        withHistory { writer, _, data ->
            val bookmark = BookmarkData().apply { datenFilm = film }
            film.bookmark = bookmark
            val file = dir.resolve("bookmarks.json")
            val entered = CountDownLatch(1)
            val release = CountDownLatch(1)
            writer.submitAudio(film.urlNormalQuality) {
                entered.countDown()
                check(release.await(5, TimeUnit.SECONDS))
            }
            try {
                assertTrue(entered.await(5, TimeUnit.SECONDS))
                writer.mark(listOf(film), true)
                assertFalse(bookmark.seen)
                data.downloads.requestStopForShutdown()
                assertTrue(finishHistoryAndBookmarks(
                    saveBookmarks = {
                        BookmarkJsonStore.write(file, listOf(bookmark))
                        true
                    },
                    drainHistory = {
                        release.countDown()
                        writer.finish()
                    },
                    maintenance = { true },
                ))
                assertTrue(BookmarkJsonStore.read(file).single().seen)
            } finally {
                release.countDown()
            }
        }
    }
}
