package mediathek.gui.tabs.tab_film.table

import java.net.URI
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import mediathek.audiothek.model.AudioEntry
import mediathek.controller.history.*
import mediathek.controller.starter.DownloadAdmission
import mediathek.controller.starter.DownloadRunState
import mediathek.controller.starter.DownloadStartActions
import mediathek.daten.DatenDownload
import mediathek.daten.DatenFilm
import mediathek.daten.ListeFilme
import mediathek.gui.bookmark.BookmarkData
import mediathek.gui.bookmark.BookmarkDataList
import mediathek.gui.bookmark.BookmarkJsonStore
import mediathek.gui.messages.history.SeenHistoryChangedEvent
import mediathek.tool.MessageBus
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.ValueSource

internal class FilmHistoryPersistenceTest : FilmHistoryFixture() {
    @Test
    fun firstRejectedInsertStillProtectsTheLaterRowUntilBothRunsFail() = withSelectedFilm { film ->
        withHistory { writer, store, _ ->
            for (outcome in listOf("success", "stop", "error")) {
                val first = DownloadRunState()
                val second = DownloadRunState()
                sql("CREATE TRIGGER reject_insert BEFORE INSERT ON seen_history BEGIN SELECT RAISE(ABORT,'blocked'); END")
                writer.startDownloads(listOf(first to film))
                assertFalse(writer.flush())
                sql("DROP TRIGGER reject_insert")
                writer.startDownloads(listOf(second to DatenFilm(film)))
                assertTrue(writer.flush())
                assertTrue(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
                second.markError()
                assertTrue(writer.flush())
                assertTrue(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
                when (outcome) {
                    "success" -> first.markFinished()
                    "stop" -> first.requestStop()
                    else -> first.markError()
                }
                assertTrue(writer.flush())
                assertEquals(outcome != "error", store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
                writer.mark(listOf(film), false)
                assertTrue(writer.flush())
            }
        }
    }

    @Test
    fun compensationResolvesOnlyTheMatchingFailedUnseenDecision() = withSelectedFilm { film ->
        withHistory { writer, store, _ ->
            val first = DownloadRunState()
            writer.startDownloads(listOf(first to film))
            assertTrue(writer.flush())
            sql("CREATE TRIGGER reject_delete BEFORE DELETE ON seen_history BEGIN SELECT RAISE(ABORT,'blocked'); END")
            writer.mark(listOf(film), false)
            assertFalse(writer.flush())
            first.markError()
            assertFalse(writer.flush())
            sql("DROP TRIGGER reject_delete")
            assertTrue(writer.flush())
            assertFalse(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
            val retry = DownloadRunState()
            writer.startDownloads(listOf(retry to film), first)
            retry.markFinished()
            assertTrue(writer.finish())
            assertFalse(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
        }
    }

    @Test
    fun recoveredWritesClearOnlyTheirOwnSourceAndUrl() = withSelectedFilm { film ->
        withHistory { writer, store, _ ->
            val other = DatenFilm().apply { urlNormalQuality = "https://example.invalid/other" }
            sql("CREATE TRIGGER reject_insert BEFORE INSERT ON seen_history BEGIN SELECT RAISE(ABORT,'blocked'); END")
            writer.mark(listOf(film, other), true)
            writer.submitAudio(film.urlNormalQuality) { error("audio failed") }
            assertFalse(writer.flush())
            sql("DROP TRIGGER reject_insert")
            writer.mark(listOf(film), true)
            assertFalse(writer.flush())
            writer.mark(listOf(other), false)
            assertFalse(writer.flush())
            writer.submitAudio(film.urlNormalQuality) { }
            assertTrue(writer.flush())
            assertEquals(setOf(film.urlNormalQuality), store.loadUrls(SeenHistorySource.FILM))
            assertTrue(writer.finish())
        }
    }

    @Test
    fun duplicateFilmAndResetUpdatePersistedBookmarks() = withSelectedFilm { film ->
        val original = DatenFilm(film)
        val bookmarks = BookmarkDataList(ListeFilme().apply { add(original) })
        try {
            bookmarks.checkAndBookmarkMovies(listOf(original))
            val bookmark = checkNotNull(original.bookmark)
            val unrelated = BookmarkData().apply { seen = true }
            bookmarks.getEventList().add(unrelated)
            FilmSeenHistoryController.markSeen(film)
            assertTrue(DownloadStartActions.flushSeenHistory())
            assertTrue(bookmark.seen)
            FilmSeenHistoryController.writer.mark(listOf(film), false)
            assertTrue(DownloadStartActions.flushSeenHistory())
            assertFalse(bookmark.seen)
            assertTrue(unrelated.seen)
            bookmark.seen = true
            // Exercise the real bus subscriber without clearing the shared database.
            MessageBus.messageBus.publish(SeenHistoryChangedEvent())
            val path = dir.resolve("bookmarks.json")
            BookmarkJsonStore.write(path, listOf(bookmark, unrelated))
            assertEquals(listOf(false, false), BookmarkJsonStore.read(path).map { it.seen })
        } finally {
            MessageBus.messageBus.unsubscribe(bookmarks)
        }
    }

    @Test
    fun failedProvisionalInsertExpiresOnlyAfterLastFailureAndPreservesManualFailure() = withSelectedFilm { film ->
        withHistory { writer, store, _ ->
            sql("CREATE TRIGGER reject_insert BEFORE INSERT ON seen_history BEGIN SELECT RAISE(ABORT,'blocked'); END")
            val first = DownloadRunState()
            val second = DownloadRunState()
            writer.startDownloads(listOf(first to film, second to film))
            first.markError()
            assertFalse(writer.flush())
            second.markError()
            assertTrue(writer.flush())
            assertFalse(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))

            val retained = DownloadRunState()
            writer.startDownloads(listOf(retained to film))
            retained.markFinished()
            val later = DownloadRunState()
            writer.startDownloads(listOf(later to film))
            later.markError()
            assertFalse(writer.flush())
            writer.mark(listOf(film), false)
            assertTrue(writer.flush())

            writer.mark(listOf(film), true)
            val third = DownloadRunState()
            writer.startDownloads(listOf(third to film))
            third.markError()
            assertFalse(writer.flush())
            sql("DROP TRIGGER reject_insert")
            writer.mark(listOf(film), false)
            assertTrue(writer.finish())
        }
    }

    @Test
    fun laterProvisionalInsertRepairsDurableSeenDecisionEvenWhenRunFails() = withSelectedFilm { film ->
        withHistory { writer, store, _ ->
            for (manual in listOf(true, false)) {
                sql("CREATE TRIGGER reject_insert BEFORE INSERT ON seen_history BEGIN SELECT RAISE(ABORT,'blocked'); END")
                if (manual) {
                    writer.mark(listOf(film), true)
                } else {
                    val successful = DownloadRunState()
                    writer.startDownloads(listOf(successful to film))
                    successful.markFinished()
                }
                assertFalse(writer.flush())
                assertFalse(writer.isPending(film))
                sql("DROP TRIGGER reject_insert")
                val temporary = DownloadRunState()
                writer.startDownloads(listOf(temporary to film))
                assertTrue(writer.flush())
                temporary.markError()
                assertTrue(writer.flush())
                assertTrue(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
                writer.mark(listOf(film), false)
                assertTrue(writer.flush())
            }
            assertTrue(writer.finish())
        }
    }

    @Test
    fun compensationCannotSuppressExplicitRunStartedAfterFailedUnseen() = withSelectedFilm { film ->
        withHistory { writer, store, _ ->
            val original = DownloadRunState()
            writer.startDownloads(listOf(original to film))
            assertTrue(writer.flush())
            sql("CREATE TRIGGER reject_delete BEFORE DELETE ON seen_history BEGIN SELECT RAISE(ABORT,'blocked'); END")
            writer.mark(listOf(film), false)
            assertFalse(writer.flush())
            sql("DROP TRIGGER reject_delete")
            val later = DownloadRunState()
            writer.startDownloads(listOf(later to film))
            original.markError()
            later.markError()
            assertTrue(writer.flush())
            assertFalse(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
            for (previous in listOf(original, later)) {
                val retry = DownloadRunState()
                writer.startDownloads(listOf(retry to film), previous)
                retry.markFinished()
                assertTrue(writer.flush())
                assertEquals(previous === later, store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
            }
        }
    }

    @Test
    fun recoveredUnseenKeepsAlternateUrlsFromTheManualDecision() = withSelectedFilm { film ->
        withHistory { writer, store, _ ->
            val starts = DownloadAdmission(writer)
            val prior = DatenFilm(film)
            film.highQualityUrl = film.urlNormalQuality + "/hd"
            film.lowQualityUrl = film.urlNormalQuality + "/low"
            for (alternate in listOf(film.highQualityUrl, film.lowQualityUrl)) {
                val original = DownloadRunState()
                writer.startDownloads(listOf(original to prior))
                val restored = DatenDownload().apply {
                    filmUrl = film.urlNormalQuality + "/obsolete"
                    downloadUrl = alternate
                }
                assertTrue(starts.startAll(listOf(restored)))
                assertTrue(writer.flush())
                sql("CREATE TRIGGER reject_delete BEFORE DELETE ON seen_history BEGIN SELECT RAISE(ABORT,'blocked'); END")
                writer.mark(listOf(film), false)
                assertFalse(writer.flush())
                sql("DROP TRIGGER reject_delete")
                original.markError()
                assertTrue(writer.flush())
                starts.reconnect(restored, film)
                val run = checkNotNull(restored.runtime.runState)
                run.markError()
                assertTrue(starts.startAll(listOf(restored), run))
                checkNotNull(restored.runtime.runState).markFinished()
                assertTrue(writer.flush())
                assertFalse(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
            }
        }
    }

    @Test
    fun conditionalLookupFailureSurvivesFlushAndShutdownUntilRepaired() = withSelectedFilm { film ->
        for (recover in listOf(false, true)) {
            var current: Boolean? = null
            var deletes = 0
            val writer = FilmHistoryWriter(
                inserted = { error("Unexpected insert") },
                delete = { deletes++; true },
                publish = { _, _ -> },
                lookup = { current },
            )
            writer.markIfUnchanged(film, true)
            assertFalse(writer.flush())
            current = false
            writer.markIfUnchanged(film, true)
            assertFalse(writer.flush())
            assertEquals(0, deletes)
            if (recover) {
                current = true
                writer.markIfUnchanged(film, true)
                assertTrue(writer.flush())
                assertEquals(1, deletes)
            }
            assertEquals(recover, writer.finish())
        }
    }

    @Test
    fun failedDownloadOnExistingRowLeavesUnseenUnresolvedUntilSuccess() = withSelectedFilm { film ->
        withHistory { writer, store, _ ->
            writer.mark(listOf(film), true)
            assertTrue(writer.flush())
            sql("CREATE TRIGGER reject_delete BEFORE DELETE ON seen_history BEGIN SELECT RAISE(ABORT,'blocked'); END")
            writer.mark(listOf(film), false)
            assertFalse(writer.flush())
            sql("DROP TRIGGER reject_delete")
            val run = DownloadRunState()
            writer.startDownloads(listOf(run to film))
            assertFalse(writer.flush())
            run.markError()
            assertFalse(writer.flush())
            assertTrue(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
            val newer = DownloadRunState()
            writer.startDownloads(listOf(newer to film))
            newer.markFinished()
            assertTrue(writer.finish())
        }
    }

    @Test
    fun successfulOverlappingOwnerRepairsFailedSeenOnlyAfterRetention() = withSelectedFilm { film ->
        withHistory { writer, store, _ ->
            for (olderFirst in listOf(false, true)) {
                val older = DownloadRunState()
                val newer = DownloadRunState()
                writer.startDownloads(listOf(older to film))
                assertTrue(writer.flush())
                sql("CREATE TRIGGER reject_insert BEFORE INSERT ON seen_history BEGIN SELECT RAISE(ABORT,'blocked'); END")
                writer.mark(listOf(film), true)
                assertFalse(writer.flush())
                sql("DROP TRIGGER reject_insert")
                writer.startDownloads(listOf(newer to film))
                if (olderFirst) older.markFinished()
                assertFalse(writer.flush())
                newer.markFinished()
                if (!olderFirst) older.markError()
                assertTrue(writer.flush())
                assertTrue(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
                writer.mark(listOf(film), false)
                assertTrue(writer.flush())
            }
            assertTrue(writer.finish())
        }
    }

    @Test
    fun successfulNewerOwnerSupersedesFailedUnseenInEitherCompletionOrder() = withSelectedFilm { film ->
        withHistory { writer, store, _ ->
            for (olderFirst in listOf(true, false)) {
                val older = DownloadRunState()
                val newer = DownloadRunState()
                writer.startDownloads(listOf(older to film))
                assertTrue(writer.flush())
                sql("CREATE TRIGGER reject_delete BEFORE DELETE ON seen_history BEGIN SELECT RAISE(ABORT,'blocked'); END")
                writer.mark(listOf(film), false)
                assertFalse(writer.flush())
                sql("DROP TRIGGER reject_delete")
                writer.startDownloads(listOf(newer to film))
                if (olderFirst) {
                    older.markFinished()
                    assertFalse(writer.flush())
                }
                newer.markFinished()
                if (!olderFirst) older.markFinished()
                assertTrue(writer.flush())
                assertTrue(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
                writer.mark(listOf(film), false)
                assertTrue(writer.flush())
            }
            assertTrue(writer.finish())
        }
    }

    @ParameterizedTest
    @ValueSource(strings = ["single", "olderFirst", "newerFirst", "cancel", "repairFirst", "repairLast", "repairCancel"])
    fun newerSuccessfulRunSupersedesFailedBulkUnseenEvenWhenInsertionFails(order: String) = withSelectedFilm { film ->
        withHistory { writer, store, _ ->
            val other = DatenFilm().apply { urlNormalQuality = "https://example.invalid/other" }
            writer.mark(listOf(other), true)
            assertTrue(writer.flush())
            sql("CREATE TRIGGER reject_insert BEFORE INSERT ON seen_history BEGIN SELECT RAISE(ABORT,'blocked'); END")
            val older = DownloadRunState()
            if (order != "single") writer.startDownloads(listOf(older to film))
            sql("CREATE TRIGGER reject_delete BEFORE DELETE ON seen_history BEGIN SELECT RAISE(ABORT,'blocked'); END")
            writer.mark(listOf(other, film), false)
            assertFalse(writer.flush())
            sql("DROP TRIGGER reject_delete")
            writer.mark(listOf(other), false)
            assertFalse(writer.flush())

            val successful = DownloadRunState()
            writer.startDownloads(listOf(successful to film))
            val intervening = order.startsWith("repair")
            if (intervening || order == "olderFirst" || order == "cancel") older.markFinished()
            if (order == "cancel") successful.requestStop() else if (!intervening) successful.markFinished()
            if (order == "newerFirst") older.markFinished()
            assertFalse(writer.flush())
            sql("DROP TRIGGER reject_insert")
            val repair = DownloadRunState()
            writer.startDownloads(listOf(repair to film))
            if (intervening) {
                assertFalse(writer.flush())
                assertTrue(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
                if (order == "repairLast") successful.markFinished()
            }
            repair.markError()
            if (order == "repairFirst") successful.markFinished()
            if (order == "repairCancel") successful.requestStop()
            assertTrue(writer.flush())
            assertTrue(writer.finish())
            assertTrue(store.containsUrl(SeenHistorySource.FILM, film.urlNormalQuality))
        }
    }

    @Test
    fun failedCleanupTransfersToRetryAndRespectsNewerManualDecision() = withSelectedFilm { film ->
        withHistory { writer, store, _ ->
            val url = film.urlNormalQuality
            for (confirm in listOf(false, true)) {
                val run = DownloadRunState()
                writer.startDownloads(listOf(run to film))
                assertTrue(writer.flush())
                sql("CREATE TRIGGER reject_delete BEFORE DELETE ON seen_history BEGIN SELECT RAISE(ABORT,'blocked'); END")
                run.markError()
                assertFalse(writer.flush())
                assertTrue(store.containsUrl(SeenHistorySource.FILM, url))
                sql("DROP TRIGGER reject_delete")
                if (confirm) {
                    writer.mark(listOf(film), true)
                } else {
                    val retry = DownloadRunState()
                    writer.startDownloads(listOf(retry to film))
                    assertTrue(writer.flush())
                    assertTrue(store.containsUrl(SeenHistorySource.FILM, url))
                    retry.markError()
                }
                assertTrue(writer.flush())
                assertEquals(confirm, store.containsUrl(SeenHistorySource.FILM, url))
            }
        }
    }

    @Test
    fun ignoredPartialResetRollsBackAndKeepsDownloadOwnership() = withSelectedFilm { film ->
        withHistory { writer, store, _ ->
            val run = DownloadRunState()
            val other = DatenFilm().apply {
                title = "protected"
                urlNormalQuality = "https://example.invalid/other"
            }
            writer.startDownloads(listOf(run to film))
            writer.mark(listOf(other), true)
            assertTrue(writer.flush())
            sql("CREATE TRIGGER ignore_delete BEFORE DELETE ON seen_history WHEN OLD.titel='protected' BEGIN SELECT RAISE(IGNORE); END")
            writer.reset {
                store.removeAllEntries()
                true
            }
            assertFalse(writer.flush())
            assertEquals(setOf(film.urlNormalQuality, other.urlNormalQuality), store.loadUrls(SeenHistorySource.FILM))
            run.markError()
            assertFalse(writer.flush())
            assertEquals(setOf(other.urlNormalQuality), store.loadUrls(SeenHistorySource.FILM))
            sql("DROP TRIGGER ignore_delete")
            writer.reset {
                store.removeAllEntries()
                true
            }
            assertTrue(writer.flush())
            assertTrue(store.loadUrls(SeenHistorySource.FILM).isEmpty())
        }
    }

    @Test
    fun audioSubmittedAfterBlockedResetSurvivesEvenWhenSubmittingControllerCloses() = withSelectedFilm { film ->
        val url = film.urlNormalQuality
        val audio = AudioEntry("", "", "", "Audio", null, null, "", URI(url), null, false, false, false, null)
        val writer = FilmSeenHistoryController.writer
        val entered = CountDownLatch(1)
        val release = CountDownLatch(1)
        SeenHistoryController().use { store ->
            // Restrict the reset to this test's unique URL, even outside the build's isolated profile.
            writer.reset {
                entered.countDown()
                check(release.await(5, TimeUnit.SECONDS))
                store.markUnseen(SeenHistorySource.AUDIOTHEK, url)
            }
            try {
                assertTrue(entered.await(5, TimeUnit.SECONDS))
                AudioSeenHistoryController().use { it.markSeen(audio) }
                assertFalse(store.hasBeenSeen(SeenHistorySource.AUDIOTHEK, url))
            } finally {
                release.countDown()
                writer.flush()
            }
            try {
                assertTrue(store.hasBeenSeen(SeenHistorySource.AUDIOTHEK, url))
            } finally {
                AudioSeenHistoryController().use { it.markUnseen(audio) }
                writer.flush()
            }
            assertFalse(store.hasBeenSeen(SeenHistorySource.AUDIOTHEK, url))
        }
    }
}
