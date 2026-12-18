package mediathek.controller.starter

import java.util.concurrent.CountDownLatch
import java.util.concurrent.FutureTask
import java.util.concurrent.TimeUnit
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.async
import kotlinx.coroutines.swing.Swing
import kotlinx.coroutines.withContext
import mediathek.controller.history.AboHistoryController
import mediathek.controller.history.AboHistoryEntry
import mediathek.controller.history.FilmSeenHistoryController
import mediathek.daten.DatenDownload
import mediathek.daten.DownloadType
import mediathek.gui.tabs.tab_downloads.DownloadListFilter
import mediathek.gui.tabs.tab_downloads.DownloadStopActions
import mediathek.gui.tabs.tab_downloads.DownloadsTable
import mediathek.gui.tabs.tab_downloads.DownloadsTableSelection
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.ValueSource

internal class SubscriptionRestartTest : DownloadFilmFixture() {
    @ParameterizedTest
    @ValueSource(strings = ["stop", "restart", "accepted", "waiting"])
    fun guiActionKeepsTheRunObservedBeforeConfirmation(mode: String) = withQueuedFilm { item, data ->
        loadSubscriptionHistory(data)
        val downloads = data.downloads
        item.aboName = "Test"
        item.historyUrl = checkNotNull(item.film).urlNormalQuality
        val original = checkNotNull(item.runtime.runState)
        val selected = listOf(DownloadRunSelection(item, original))
        if (mode == "waiting") {
            original.markRunning()
            assertTrue(downloads.cancelCaptured(selected, waitingOnly = true).isEmpty())
            assertFalse(original.stoppen)
            original.markError()
        } else {
            original.markError()
            val request = DownloadStartRequest(item)
            if (mode != "accepted") assertSame(item, downloads.restartDownload())
            val current = checkNotNull(item.runtime.runState)
            if (mode != "accepted") {
                assertNotSame(original, current)
                current.markRunning()
            }
            val removed = mutableListOf<String>()
            if (mode == "stop") {
                assertTrue(downloads.cancelCaptured(selected).isEmpty())
            } else {
                downloads.startSelected(listOf(request)) { removed.add(it) }
                if (mode == "accepted") {
                    assertEquals(listOf(item.historyUrl), removed)
                    assertTrue(original.stoppen)
                    assertEquals(StartStatus.INITIALIZED, item.runtime.runState?.status)
                    return@withQueuedFilm
                }
                assertTrue(removed.isEmpty())
            }
            assertSame(current, item.runtime.runState)
            assertFalse(current.stoppen)
            current.markError()
            // Even a delayed start must not replace a newly terminal run.
            downloads.startSelected(listOf(request))
            assertSame(current, item.runtime.runState)
        }
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertFalse(checkNotNull(item.film).isSeenInHistory)
    }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun scheduledErrorExcludesAutomaticRetryUntilRelease(admit: Boolean) = withQueuedFilm { item, data ->
        loadSubscriptionHistory(data)
        val downloads = data.downloads
        item.aboName = "Test"
        item.historyUrl = checkNotNull(item.film).urlNormalQuality
        val run = checkNotNull(item.runtime.runState)
        run.markError()
        val removed = mutableListOf<String>()
        downloads.ScheduledStarts(listOf(item)).use { schedule ->
            assertNull(downloads.restartDownload())
            assertSame(run, item.runtime.runState)
            assertFalse(run.stoppen)
            assertTrue(FilmSeenHistoryController.writer.flush())
            assertFalse(checkNotNull(item.film).isSeenInHistory)
            if (admit) assertEquals(StartResult.STARTED, downloads.startSelected(schedule.requests) { removed.add(it) })
        }
        assertEquals(if (admit) listOf(item.historyUrl) else emptyList(), removed)
        if (!admit) assertSame(item, downloads.restartDownload())
        assertNotSame(run, item.runtime.runState)
        assertSame(item, downloads.nextStart())
    }

    @ParameterizedTest
    @ValueSource(strings = ["cancel", "shutdown", "delete", "admit", "selected", "all", "waiting", "dialog"])
    fun stalledSubscriptionHistoryLeavesQueueAndSwingResponsive(mode: String) = withQueuedFilm { item, data ->
        loadSubscriptionHistory(data)
        val downloads = data.downloads
        item.aboName = "Test"
        item.historyUrl = checkNotNull(item.film).urlNormalQuality
        val run = checkNotNull(item.runtime.runState)
        run.markError()
        val history = data.abos.historyController
        history.add(AboHistoryEntry.today("topic", "test", item.historyUrl))
        assertTrue(history.urlExists(item.historyUrl))
        val gui = mode in setOf("selected", "all", "waiting")
        val idle = DatenDownload().apply { title = "pending idle" }
        if (gui) downloads.addDownload(idle)
        val items = downloads.queuedDownloads()
        val entered = CountDownLatch(1)
        val release = CountDownLatch(1)
        kotlinx.coroutines.coroutineScope {
            val result = async(Dispatchers.Swing) {
                downloads.startSelected(items.map(::DownloadStartRequest)) {
                    assertFalse(javax.swing.SwingUtilities.isEventDispatchThread())
                    entered.countDown()
                    check(release.await(15, TimeUnit.SECONDS))
                }
            }
            try {
                assertTrue(entered.await(5, TimeUnit.SECONDS))
                val tick = FutureTask {
                    assertNull(downloads.nextStart())
                    assertNull(downloads.restartDownload())
                    assertFalse(downloads.workFinished())
                    assertEquals(items.size.toLong(), downloads.unfinishedDownloads())
                    when (mode) {
                        "cancel" -> assertEquals(listOf(item), downloads.cancelCaptured(listOf(DownloadRunSelection(item, run))))
                        "shutdown" -> {
                            downloads.shutdown()
                            downloads.requestStopForShutdown()
                            assertFalse(downloads.pendingFinalizations().isDone)
                            assertFalse(downloads.awaitShutdownCleanup(kotlin.time.Duration.ZERO))
                        }
                        "delete" -> downloads.deleteDownloads(listOf(item))
                        "dialog" -> result.cancel()
                    }
                    Unit
                }
                Thread.startVirtualThread(tick)
                tick.get(5, TimeUnit.SECONDS)
                withContext(Dispatchers.Swing) {
                    assertFalse(result.isCompleted)
                    if (gui) {
                        val table = DownloadsTable(downloads::reorderVisibleDownloads)
                        table.reload(items, DownloadListFilter(false, false, false, false, false, false, false))
                        assertEquals(2, table.rowCount)
                        table.setRowSelectionInterval(0, 1)
                        val selection = DownloadsTableSelection(table, table)
                        val stops = DownloadStopActions(downloads, { table }, selection::selectedDownloadsOrShowError) {}
                        when (mode) {
                            "selected" -> stops.selected.actionPerformed(null)
                            "all" -> stops.all.actionPerformed(null)
                            "waiting" -> stops.waiting.actionPerformed(null)
                        }
                    }
                }
            } finally {
                release.countDown()
            }
            val admitted = mode == "admit"
            if (mode == "dialog") result.join()
            else assertEquals(if (admitted) StartResult.STARTED else StartResult.EMPTY, result.await())
            assertTrue(downloads.pendingFinalizations().isDone)
            assertEquals(admitted, downloads.nextStart() === item)
            assertNull(idle.runtime.runState)
            if (gui) {
                assertSame(run, item.runtime.runState)
                assertNull(downloads.restartDownload())
            }
            assertEquals(!admitted, history.urlExists(item.historyUrl))
            assertEquals(!admitted, history.getDataList().any { it.url == item.historyUrl })
            assertTrue(FilmSeenHistoryController.writer.flush())
            val film = checkNotNull(item.film)
            assertEquals(admitted, film.isSeenInHistory)
            FilmSeenHistoryController().use { assertEquals(admitted, it.hasBeenSeen(film)) }
        }
    }

    @ParameterizedTest
    @ValueSource(strings = ["cancel", "stop", "shutdown", "fail", "failStop", "failShutdown"])
    fun restartStaysProvisionalUntilJdbcCommitReturns(mode: String) = withQueuedFilm { item, data ->
        loadSubscriptionHistory(data)
        val downloads = data.downloads
        val history = data.abos.historyController
        val film = checkNotNull(item.film)
        val original = checkNotNull(item.runtime.runState)
        original.markError()
        item.aboName = "Test"
        item.historyUrl = film.urlNormalQuality
        val entry = AboHistoryEntry.today("topic", "original", item.historyUrl)
        history.add(entry)
        val idle = DatenDownload()
        downloads.addDownload(idle)
        val items = listOf(item, idle)
        val entered = CountDownLatch(1)
        val release = CountDownLatch(1)

        // Intercept only JDBC commit. All statements, rollback and reads use real SQLite.
        val field = history.javaClass.getDeclaredField("dataSource").apply { isAccessible = true }
        val source = field.get(history) as org.sqlite.SQLiteDataSource
        field.set(history, object : org.sqlite.SQLiteDataSource() {
            override fun getConnection(): java.sql.Connection {
                val connection = source.connection
                return object : java.sql.Connection by connection {
                    override fun commit() {
                        entered.countDown()
                        check(release.await(10, TimeUnit.SECONDS))
                        if (mode.startsWith("fail")) throw java.sql.SQLException("Injected commit failure")
                        connection.commit()
                    }
                }
            }
        })
        try {
            kotlinx.coroutines.coroutineScope {
                val task = async(Dispatchers.Swing) { downloads.startSelected(items.map(::DownloadStartRequest)) }
                try {
                    assertTrue(entered.await(5, TimeUnit.SECONDS))
                    assertSame(original, item.runtime.runState)
                    assertFalse(original.stoppen)
                    assertNull(idle.runtime.runState)
                    assertNull(downloads.nextStart())
                    assertFalse(downloads.pendingFinalizations().isDone)
                    assertTrue(FilmSeenHistoryController.writer.flush())
                    assertFalse(film.isSeenInHistory)
                    FilmSeenHistoryController().use { assertFalse(it.hasBeenSeen(film)) }
                    when (mode) {
                        "cancel" -> task.cancel()
                        "stop", "failStop" -> withContext(Dispatchers.Swing) { downloads.stopFromGui(items) }
                        "shutdown", "failShutdown" -> {
                            downloads.shutdown()
                            downloads.requestStopForShutdown()
                        }
                    }
                } finally {
                    release.countDown()
                }
                if (mode == "cancel") task.join() else assertEquals(StartResult.EMPTY, task.await())
            }
        } finally {
            field.set(history, source)
        }
        assertSame(original, item.runtime.runState)
        assertNull(idle.runtime.runState)
        assertNull(downloads.nextStart())
        assertTrue(downloads.pendingFinalizations().isDone)
        assertTrue(history.urlExists(item.historyUrl))
        assertEquals(entry, history.getDataList().single { it.url == item.historyUrl })
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertFalse(film.isSeenInHistory)
        FilmSeenHistoryController().use { assertFalse(it.hasBeenSeen(film)) }
    }

    @ParameterizedTest
    @ValueSource(strings = ["selected", "all", "waiting"])
    fun guiStopDuringRetryGapSuppressesOnlyAutomaticRetry(mode: String) = withQueuedFilm { item, data ->
        val downloads = data.downloads
        val run = checkNotNull(item.runtime.runState)
        run.outputReservations.incrementAndGet()
        run.markError()
        assertFalse(downloads.workFinished())
        withContext(Dispatchers.Swing) {
            val table = DownloadsTable(downloads::reorderVisibleDownloads)
            table.reload(listOf(item), DownloadListFilter(false, false, false, false, false, false, false))
            table.setRowSelectionInterval(0, 0)
            val selection = DownloadsTableSelection(table, table)
            val stops = DownloadStopActions(downloads, { table }, selection::selectedDownloadsOrShowError) {}
            when (mode) {
                "selected" -> stops.selected.actionPerformed(null)
                "all" -> stops.all.actionPerformed(null)
                "waiting" -> stops.waiting.actionPerformed(null)
            }
        }
        run.outputReservations.decrementAndGet()
        assertNull(downloads.restartDownload())
        assertSame(run, item.runtime.runState)
        assertTrue(downloads.workFinished())
        assertTrue(FilmSeenHistoryController.writer.flush())
        val film = checkNotNull(item.film)
        assertFalse(film.isSeenInHistory)
        FilmSeenHistoryController().use { assertFalse(it.hasBeenSeen(film)) }
        assertEquals(StartResult.STARTED, downloads.startSelected(listOf(DownloadStartRequest(item))))
        assertSame(item, downloads.nextStart())
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertTrue(film.isSeenInHistory)
    }

    @ParameterizedTest
    @ValueSource(strings = ["exit", "restoreFailure", "ignoredRestore", "retry"])
    fun restartJournalSurvivesProcessLossAndFailedCompensation(mode: String) = withQueuedFilm { item, data ->
        // Use a dedicated store for fault injection. No triggers are installed on the application database.
        val path = dir.resolve("subscriptions.db")
        val legacy = dir.resolve("missing.txt")
        val history = AboHistoryController(legacy, path)
        data.abos.javaClass.getDeclaredField("completedAboHistory").apply {
            isAccessible = true
            set(data.abos, history)
        }
        val downloads = data.downloads
        val film = checkNotNull(item.film)
        val run = checkNotNull(item.runtime.runState)
        run.markError()
        item.aboName = "Test"
        item.historyUrl = film.urlNormalQuality
        val entry = AboHistoryEntry.today("topic", "original", item.historyUrl)
        val other = AboHistoryEntry.today("topic", "other", item.historyUrl + "/other")
        history.add(listOf(entry, other))
        val snapshot = dir.resolve("interrupted.db")
        java.sql.DriverManager.getConnection("jdbc:sqlite:$path").use { connection ->
            if (mode != "exit") connection.createStatement().use {
                val fault = if (mode == "ignoredRestore") "IGNORE" else "ABORT, 'Injected restore failure'"
                it.executeUpdate("""
                    CREATE TRIGGER reject_restore BEFORE INSERT ON abo_history
                    BEGIN SELECT RAISE($fault); END
                """.trimIndent())
            }
            val result = downloads.startSelected(listOf(DownloadStartRequest(item))) {
                // Capture only committed state, as a fresh process would see it.
                if (mode == "exit") connection.prepareStatement("VACUUM INTO ?").use { statement ->
                    statement.setString(1, snapshot.toString())
                    statement.execute()
                }
                downloads.stopFromGui(listOf(item))
            }
            assertEquals(StartResult.EMPTY, result)
            assertSame(run, item.runtime.runState)
            assertNull(downloads.nextStart())
            if (mode != "exit") {
                assertTrue(history.restartRecoveryPending)
                assertFalse(history.urlExists(entry.url))
                assertEquals(listOf(other), history.getDataList())
                val clean = downloads.awaitShutdownCleanup(kotlin.time.Duration.ZERO)
                assertFalse(clean)
                assertFalse(mediathek.mainwindow.completeShutdown(true, clean, true) { error("Unexpected power off") })
                connection.createStatement().use { it.executeUpdate("DROP TRIGGER reject_restore") }
                if (mode == "retry") {
                    history.add(other)
                    assertFalse(history.restartRecoveryPending)
                    assertTrue(downloads.awaitShutdownCleanup(kotlin.time.Duration.ZERO))
                    assertTrue(history.urlExists(entry.url))
                }
            }
        }
        val recoveryPath = if (mode == "exit") snapshot else path
        repeat(2) {
            val reopened = AboHistoryController(legacy, recoveryPath)
            assertEquals(listOf(entry, other), reopened.getDataList())
            assertTrue(reopened.urlExists(entry.url))
            assertFalse(reopened.restartRecoveryPending)
        }
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertFalse(film.isSeenInHistory)
        FilmSeenHistoryController().use { assertFalse(it.hasBeenSeen(film)) }
    }

    @Test
    fun partialStopRollsBackOnlyTheCancelledSubscription() = withQueuedFilm { item, data ->
        loadSubscriptionHistory(data)
        val history = data.abos.historyController
        val downloads = data.downloads
        val film = checkNotNull(item.film)
        val survivor = DatenDownload().apply {
            art = DownloadType.DIRECT
            historyUrl = film.urlNormalQuality + "/other"
            runtime.startRun()
        }
        downloads.addDownload(survivor)
        item.historyUrl = film.urlNormalQuality
        val items = listOf(item, survivor)
        for (download in items) {
            download.aboName = "Test"
            checkNotNull(download.runtime.runState).markError()
            history.add(AboHistoryEntry.today("topic", "test", download.historyUrl))
        }
        val result = downloads.startSelected(items.map(::DownloadStartRequest)) { url ->
            if (url == item.historyUrl) downloads.stopFromGui(listOf(item))
        }
        assertEquals(StartResult.STARTED, result)
        assertSame(survivor, downloads.nextStart())
        assertTrue(history.urlExists(item.historyUrl))
        assertFalse(history.urlExists(survivor.historyUrl))
        val stored = history.getDataList().map { it.url }
        assertTrue(item.historyUrl in stored)
        assertFalse(survivor.historyUrl in stored)
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertFalse(film.isSeenInHistory)
        FilmSeenHistoryController().use { assertFalse(it.hasBeenSeen(film)) }
    }

    @Test
    fun cancelledTimedRestartLeavesSubscriptionAndOriginalRunIntact() = withQueuedFilm { item, data ->
        loadSubscriptionHistory(data)
        item.aboName = "Test"
        item.historyUrl = checkNotNull(item.film).urlNormalQuality
        val run = checkNotNull(item.runtime.runState)
        run.markFinished()
        val pending = listOf(DownloadStartRequest(item))
        val removed = mutableListOf<String>()
        val scheduled = suspend { data.downloads.startSelected(pending) { removed.add(it) } }
        assertSame(run, item.runtime.runState)
        assertFalse(run.stoppen)
        assertTrue(removed.isEmpty())
        assertEquals(StartResult.STARTED, scheduled())
        assertEquals(StartResult.EMPTY, scheduled())
        assertTrue(run.stoppen)
        assertEquals(listOf(item.historyUrl), removed)
        assertEquals(StartStatus.INITIALIZED, item.runtime.runState?.status)
    }
}
