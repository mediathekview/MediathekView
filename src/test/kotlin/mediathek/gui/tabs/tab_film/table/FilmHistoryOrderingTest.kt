package mediathek.gui.tabs.tab_film.table

import javax.swing.JTable
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.swing.Swing
import kotlinx.coroutines.withContext
import mediathek.config.Daten
import mediathek.controller.history.*
import mediathek.controller.starter.DownloadAdmission
import mediathek.controller.starter.DownloadLifecycleActions
import mediathek.controller.starter.DownloadRunSelection
import mediathek.controller.starter.DownloadRunState
import mediathek.controller.starter.DownloadStartActions
import mediathek.daten.DatenDownload
import mediathek.daten.DatenFilm
import mediathek.daten.DownloadType
import mediathek.daten.ListeFilme
import mediathek.gui.bookmark.BookmarkData
import mediathek.gui.bookmark.BookmarkDataList
import mediathek.gui.bookmark.BookmarkJsonStore
import mediathek.gui.messages.history.FilmSeenStateChangedEvent
import mediathek.tool.MessageBus
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test

internal class FilmHistoryOrderingTest : FilmHistoryFixture() {
    @Test
    fun restoredRunKeepsItsOriginAcrossReconnectionAndMultipleAutomaticRetries() = withSelectedFilm { film ->
        withHistory { writer, store, data ->
            val starts = DownloadAdmission(writer)
            data.filmCatalog.allFilms.add(film)
            for (reset in listOf(false, true)) {
                val item = DatenDownload().apply {
                    filmUrl = film.urlNormalQuality
                    downloadUrl = filmUrl
                }
                data.downloads.addDownload(item)
                assertTrue(starts.startAll(listOf(item)))
                assertNull(item.film)
                data.downloads.reconnectFilms()
                assertSame(film, item.film)
                if (reset) {
                    writer.reset {
                        store.removeAllEntries()
                        true
                    }
                } else {
                    writer.mark(listOf(film), false)
                }
                repeat(2) {
                    val previous = checkNotNull(item.runtime.runState)
                    previous.markError()
                    assertTrue(starts.startAll(listOf(item), previous))
                    assertTrue(writer.flush())
                    assertFalse(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
                }
                checkNotNull(item.runtime.runState).markFinished()
                assertTrue(starts.startAll(listOf(item)))
                assertTrue(writer.flush())
                assertTrue(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
                checkNotNull(item.runtime.runState).markFinished()
            }
        }
    }

    @Test
    fun bulkUnseenRetainsOnlyRetryableRunsAndReleasesCancelledOnes() = withSelectedFilm { film ->
        FilmHistoryWriter({ rows -> rows.mapTo(hashSetOf()) { it.url } }, { true }, { _, _ -> }).use { writer ->
            val retryTargets = FilmHistoryWriter::class.java.getDeclaredField("retryTargets").apply { isAccessible = true }
            fun trackedRuns(): Int {
                assertTrue(writer.flush())
                return (retryTargets.get(writer) as Map<*, *>).size
            }
            val others = List(4096) { index ->
                DatenFilm().apply { urlNormalQuality = film.urlNormalQuality + "/$index" }
            }
            writer.mark(others, false)
            assertEquals(0, trackedRuns())
            val run = DownloadRunState()
            writer.startDownloads(listOf(run to film))
            writer.mark(others + film, false)
            assertEquals(1, trackedRuns())
            run.requestStop()
            assertEquals(0, trackedRuns())
            val external = DatenDownload().apply {
                this.film = film
                art = DownloadType.PROGRAM
            }
            assertTrue(DownloadAdmission(writer).startAll(listOf(external)))
            assertEquals(0, trackedRuns())
            checkNotNull(external.runtime.runState).markError()
            assertEquals(0, trackedRuns())
        }
    }

    @Test
    fun failedMixedBatchStillProtectsSuccessfulAndCancelledSiblings() = withSelectedFilm { film ->
        withHistory { writer, store, _ ->
            val other = DatenFilm().apply { urlNormalQuality = "https://example.invalid/rejected" }
            for (cancel in listOf(false, true)) {
                val first = DownloadRunState()
                val sibling = DownloadRunState()
                writer.startDownloads(listOf(first to film))
                assertTrue(writer.flush())
                sql("CREATE TRIGGER reject_insert BEFORE INSERT ON seen_history BEGIN SELECT RAISE(ABORT,'blocked'); END")
                writer.startDownloads(listOf(sibling to DatenFilm(film), DownloadRunState() to other))
                assertFalse(writer.flush())
                sql("DROP TRIGGER reject_insert")
                if (cancel) sibling.requestStop() else sibling.markFinished()
                first.markError()
                assertFalse(writer.flush())
                assertEquals(setOf(film.urlNormalQuality), store.loadUrls(SeenHistorySource.FILM))
                // Only the rejected URL needs recovery. The sibling already owned a stored row.
                writer.mark(listOf(other), false)
                assertTrue(writer.flush())
                writer.mark(listOf(film), false)
                assertTrue(writer.flush())
            }
        }
    }

    @Test
    fun automaticRetriesRespectUnseenUntilExplicitRestart() = withSelectedFilm { film ->
        val data = Daten()
        val writer = FilmSeenHistoryController.writer
        val download = DatenDownload().apply { this.film = film }
        try {
            data.downloads.addDownload(download)
            DownloadStartActions.start(download)
            writer.mark(listOf(film), false)
            checkNotNull(download.runtime.runState).markError()
            assertSame(download, data.downloads.restartDownload())
            checkNotNull(download.runtime.runState).markFinished()
            assertTrue(writer.flush())
            FilmSeenHistoryController().use { history ->
                assertFalse(history.hasBeenSeen(film))
                DownloadStartActions.start(download)
                checkNotNull(download.runtime.runState).markError()
                assertSame(download, data.downloads.restartDownload())
                checkNotNull(download.runtime.runState).markFinished()
                assertTrue(writer.flush())
                assertTrue(history.hasBeenSeen(film))
            }
        } finally {
            data.downloads.shutdown()
            writer.mark(listOf(film), false)
            writer.flush()
        }
    }

    @Test
    fun resetAlsoSuppressesAnAlreadyScheduledAutomaticRetry() = withSelectedFilm { film ->
        withHistory { writer, store, _ ->
            val first = DownloadRunState()
            writer.startDownloads(listOf(first to film))
            first.markError()
            writer.reset {
                store.removeAllEntries()
                true
            }
            val retry = DownloadRunState()
            writer.startDownloads(listOf(retry to film), first)
            retry.markFinished()
            assertTrue(writer.flush())
            assertFalse(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
        }
    }

    @Test
    fun hashOnlyBookmarksReceiveEventsAndReconcileMissedChangesOnAssociation() = withSelectedFilm { film ->
        val file = dir.resolve("detached.json")
        val saved = BookmarkData(film).apply { filmHashCode = film.sha256 }
        BookmarkJsonStore.write(file, listOf(saved))
        val bookmarks = BookmarkDataList(ListeFilme().apply { add(film) })
        val writer = FilmSeenHistoryController.writer
        try {
            val detached = BookmarkJsonStore.read(file).single()
            assertNull(detached.datenFilm)
            assertNull(detached.url)
            bookmarks.getEventList().add(detached)
            writer.mark(listOf(film), true)
            assertTrue(writer.flush())
            assertTrue(detached.seen)
            BookmarkJsonStore.write(file, listOf(detached))
            assertTrue(BookmarkJsonStore.read(file).single().seen)
            writer.mark(listOf(film), false)
            assertTrue(writer.flush())
            assertFalse(detached.seen)
            // Simulate loading an older file after the unseen event has already passed.
            val stale = BookmarkJsonStore.read(file).single()
            bookmarks.getEventList()[0] = stale
            bookmarks.refreshFromCurrentFilmList()
            assertSame(film, stale.datenFilm)
            assertFalse(stale.seen)
        } finally {
            MessageBus.messageBus.unsubscribe(bookmarks)
            writer.mark(listOf(film), false)
            writer.flush()
        }
    }

    @Test
    fun cancellationOfLargeBatchSettlesEachUrlIndependently() = withSelectedFilm { film ->
        val films = List(2048) { index ->
            DatenFilm().apply { urlNormalQuality = film.urlNormalQuality + "/$index" }
        }
        val runs = films.map { DownloadRunState() to it }
        val siblings = films.map { DownloadRunState() to it }
        val deleted = mutableSetOf<String>()
        var inserts = 0
        FilmHistoryWriter({ entries ->
            inserts += entries.size
            entries.mapTo(hashSetOf()) { it.url }
        }, { urls -> deleted.addAll(urls) }, { _, _ -> }).use { writer ->
            writer.startDownloads(runs)
            writer.startDownloads(siblings)
            runs.forEachIndexed { index, (run, _) ->
                if (index % 2 == 0) run.requestStop() else run.markError()
            }
            siblings.forEach { (run, _) -> run.markError() }
            assertTrue(writer.finish())
            assertEquals(films.size, inserts)
            assertEquals(films.filterIndexed { index, _ -> index % 2 == 1 }.map { it.urlNormalQuality }.toSet(), deleted)
        }
    }

    @Test
    fun repeatedStartsKeepTheQueuedRunAndItsCleanup() = withSelectedFilm { film ->
        val item = DatenDownload().apply { this.film = film }
        DownloadStartActions.startAll(listOf(item, item))
        val queued = checkNotNull(item.runtime.runState)
        DownloadStartActions.start(item)
        assertSame(queued, item.runtime.runState)
        queued.markRunning()
        DownloadStartActions.start(item)
        assertSame(queued, item.runtime.runState)
        assertTrue(DownloadStartActions.flushSeenHistory())
        FilmSeenHistoryController().use { history ->
            assertTrue(history.hasBeenSeen(film))
            queued.markError()
            assertTrue(DownloadStartActions.flushSeenHistory())
            assertFalse(history.hasBeenSeen(film))
        }
    }

    @Test
    fun catalogRefillCannotRetargetDisplayedRowsOrSeenRefresh() = runBlocking {
        val binding = withContext(Dispatchers.Swing) { FilmTableBinding(JTable()) }
        val original = DatenFilm().apply { urlNormalQuality = "https://example.invalid/original" }
        val catalog = ListeFilme().apply { add(original) }
        try {
            binding.replaceFilms(catalog)
            catalog.replaceContents(listOf(DatenFilm()))
            val event = FilmSeenStateChangedEvent(true, listOf(DatenFilm(original)), FilmSeenHistoryController.revision)
            withContext(Dispatchers.Swing) {
                binding.refreshSeenState(event)
                assertSame(original, binding.selectedFilms().single())
                assertTrue(original.isSeenInHistory)
                assertFalse(catalog.single().isSeenInHistory)
            }
        } finally {
            binding.dispose()
        }
    }

    @Test
    fun reconnectedHdDownloadUsesCurrentHistoryIdentityOnRetry() = withSelectedFilm { film ->
        val data = Daten()
        val writer = FilmSeenHistoryController.writer
        film.highQualityUrl = film.urlNormalQuality + "/hd"
        val item = DatenDownload().apply {
            filmUrl = film.urlNormalQuality + "/old"
            downloadUrl = film.highQualityUrl
        }
        try {
            data.downloads.addDownload(item)
            DownloadStartActions.start(item)
            assertNull(item.film)
            data.filmCatalog.allFilms.add(film)
            data.downloads.reconnectFilms()
            assertSame(film, item.film)
            writer.mark(listOf(film), true)
            assertTrue(writer.flush())
            FilmSeenHistoryController().use { history ->
                assertTrue(history.hasBeenSeen(film))
                writer.mark(listOf(film), false)
                checkNotNull(item.runtime.runState).markError()
                assertSame(item, data.downloads.restartDownload())
                checkNotNull(item.runtime.runState).markFinished()
                assertTrue(writer.flush())
                assertFalse(history.hasBeenSeen(film))
            }
        } finally {
            data.downloads.shutdown()
            writer.mark(listOf(film), false)
            writer.flush()
        }
    }

    @Test
    fun stopThenLateErrorCannotRestartOrRestoreSeenMark() = withSelectedFilm { film ->
        withHistory { writer, store, data ->
            val starts = DownloadAdmission(writer)
            val item = DatenDownload().apply { this.film = film }
            data.downloads.addDownload(item)
            assertTrue(starts.startAll(listOf(item)))
            val run = checkNotNull(item.runtime.runState)
            run.markRunning()
            writer.mark(listOf(film), false)
            run.requestStop()
            run.markError()
            assertNull(data.downloads.restartDownload())
            assertFalse(starts.startAll(listOf(item), run))
            assertSame(run, item.runtime.runState)
            assertTrue(writer.flush())
            assertFalse(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
            assertTrue(starts.startAll(listOf(item)))
            checkNotNull(item.runtime.runState).markFinished()
            assertTrue(writer.flush())
            assertTrue(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
        }
    }

    @Test
    fun unseenBeforeReconnectionMatchesOnlyTheResolvedFilmAcrossRetries() = withSelectedFilm { film ->
        withHistory { writer, store, data ->
            val starts = DownloadAdmission(writer)
            film.highQualityUrl = film.urlNormalQuality + "/hd"
            val other = DatenFilm().apply {
                urlNormalQuality = film.urlNormalQuality + "/other"
                highQualityUrl = film.highQualityUrl
            }
            data.filmCatalog.allFilms.add(film)
            for (decision in listOf(other, film)) {
                val item = DatenDownload().apply {
                    filmUrl = film.urlNormalQuality + "/old"
                    downloadUrl = film.highQualityUrl
                }
                assertTrue(starts.startAll(listOf(item)))
                writer.mark(listOf(decision), true)
                writer.mark(listOf(decision), false)
                assertTrue(writer.flush())
                starts.reconnect(item, film)
                repeat(2) {
                    val previous = checkNotNull(item.runtime.runState)
                    previous.markError()
                    assertTrue(starts.startAll(listOf(item), previous))
                }
                checkNotNull(item.runtime.runState).markFinished()
                assertTrue(writer.flush())
                assertEquals(decision === other, store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
                writer.mark(listOf(film), false)
            }
        }
    }

    @Test
    fun cancellationCapturedBeforeReplacementCannotDetachOrSettleNewRun() = withSelectedFilm { film ->
        withHistory { writer, store, _ ->
            val admission = DownloadAdmission(writer)
            val item = DatenDownload().apply { this.film = film }
            assertTrue(admission.startAll(listOf(item)))
            val captured = checkNotNull(item.runtime.runState)
            captured.markRunning()
            assertTrue(writer.flush())
            captured.markError()
            assertTrue(admission.startAll(listOf(item)))
            val replacement = checkNotNull(item.runtime.runState)
            replacement.markRunning()
            DownloadLifecycleActions.cancelIfCurrent(item, captured)
            assertSame(replacement, item.runtime.runState)
            assertFalse(item.isInterrupted)
            assertFalse(replacement.stoppen)
            replacement.markError()
            assertTrue(writer.flush())
            assertFalse(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
        }
    }

    @Test
    fun abandoningQueuedRunKeepsMarkWhenItsSiblingFails() = withSelectedFilm { film ->
        withHistory { writer, store, data ->
            val downloads = data.downloads
            val abandon: List<(DatenDownload) -> Unit> = listOf(
                { downloads.cancelCaptured(listOf(DownloadRunSelection(it, checkNotNull(it.runtime.runState)))) },
                { downloads.deleteDownloads(listOf(it)) },
                DownloadLifecycleActions::defer,
                { downloads.clearQueuedDownloads() },
            )
            for ((index, cancel) in abandon.withIndex()) {
                val queued = DownloadRunState()
                val sibling = DownloadRunState()
                val item = DatenDownload().apply { runtime.runState = queued }
                downloads.addDownload(item)
                writer.startDownloads(listOf(queued to film, sibling to film))
                cancel(item)
                // Force the equivalent of a later stale terminal callback without relying on GC.
                queued.markError()
                sibling.markError()
                writer.flush()
                assertTrue(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality), "case $index")
                writer.mark(listOf(film), false)
                writer.flush()
                assertFalse(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
            }
        }
    }
}
