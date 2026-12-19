package mediathek.controller.starter

import com.sun.net.httpserver.HttpServer
import java.net.InetSocketAddress
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardOpenOption
import java.time.LocalDateTime
import java.util.concurrent.CountDownLatch
import java.util.concurrent.FutureTask
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger
import kotlin.time.Duration.Companion.seconds
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.coroutineScope
import kotlinx.coroutines.withTimeout
import kotlinx.coroutines.async
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.swing.Swing
import kotlinx.coroutines.withContext
import mediathek.cli.DownloadAndQuitRunner
import mediathek.controller.history.AboHistoryEntry
import mediathek.controller.history.FilmSeenHistoryController
import mediathek.daten.DatenDownload
import mediathek.daten.DownloadType
import mediathek.gui.tabs.tab_downloads.DownloadStopActions
import mediathek.gui.tabs.tab_downloads.DownloadsTable
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.ValueSource
import org.mockito.Mockito

internal class DownloadShutdownTest : DownloadFilmFixture() {
    @ParameterizedTest
    @ValueSource(strings = ["history", "bookmarks", "cleanup", "success", "unrequested"])
    fun shutdownRequiresSuccessfulPersistenceBeforePowerOff(mode: String) = withQueuedFilm { item, data ->
        checkNotNull(item.runtime.runState).markFinished()
        data.downloads.requestStopForShutdown()
        val saved = mediathek.gui.bookmark.finishHistoryAndBookmarks(
            saveBookmarks = { mode != "bookmarks" },
            drainHistory = { FilmSeenHistoryController.writer.flush() && mode != "history" },
            maintenance = { true },
        )
        var requests = 0
        val completed = mediathek.mainwindow.completeShutdown(mode != "unrequested", mode != "cleanup", saved) {
            requests++
        }
        assertEquals(mode == "success" || mode == "unrequested", completed)
        assertEquals(if (mode == "success") 1 else 0, requests)
    }

    @ParameterizedTest
    @ValueSource(strings = ["delete", "refresh", "defer", "cancelledReplacement", "admit"])
    fun timedStartRevalidatesTheQueueBeforeReservingHistory(mode: String) = withQueuedFilm { item, data ->
        val downloads = data.downloads
        item.aboName = "Test"
        val first = checkNotNull(item.runtime.runState)
        first.markError()
        item.runtime.resetIfCurrent(first)
        val pending = listOf(DownloadStartRequest(item))
        when (mode) {
            "delete" -> downloads.deleteDownloads(listOf(item))
            "refresh" -> downloads.refreshAboDownloads()
            "defer" -> DownloadLifecycleActions.defer(item)
            "cancelledReplacement" -> {
                item.runtime.startRun()
                item.runtime.reset()
            }
        }
        val result = downloads.startSelected(pending) { fail("Idle download removed subscription history") }
        val admitted = mode == "admit"
        assertEquals(if (admitted) StartResult.STARTED else StartResult.EMPTY, result)
        assertEquals(admitted, item.runtime.runState != null)
        assertEquals(admitted, downloads.nextStart() === item)
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertEquals(admitted, checkNotNull(item.film).isSeenInHistory)
    }

    @Test
    fun onlyActiveWorkAllowsWaitingWithoutAnAdmission() = withQueuedFilm { item, data ->
        val downloads = data.downloads
        val run = checkNotNull(item.runtime.runState)
        run.markRunning()
        assertEquals(StartResult.WAITING_FOR_ACTIVE, downloads.startSelected(emptyList()))
        run.markFinished()
        assertEquals(StartResult.EMPTY, downloads.startSelected(emptyList()))
        val request = DownloadStartRequest(item)
        downloads.deleteDownloads(listOf(item))
        assertEquals(StartResult.EMPTY, downloads.startSelected(listOf(request)))
    }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun runningOnlyQuitInvalidatesHiddenPreparationsEvenIfQuitIsCancelled(cancel: Boolean) =
        withQueuedFilm { item, data ->
            val downloads = data.downloads
            loadSubscriptionHistory(data)
            val history = data.abos.historyController
            val film = checkNotNull(item.film)
            item.aboName = "Test"
            item.historyUrl = film.urlNormalQuality
            val entry = AboHistoryEntry.today("topic", "original", item.historyUrl)
            history.add(entry)
            val original = checkNotNull(item.runtime.runState)
            original.markError()
            val active = DatenDownload().apply { runtime.startRun() }
            val running = checkNotNull(active.runtime.runState)
            running.markRunning()
            downloads.addDownload(active)
            val entered = CountDownLatch(1)
            val release = CountDownLatch(1)
            coroutineScope {
                val task = async(Dispatchers.Swing) {
                    downloads.startSelected(listOf(DownloadStartRequest(item))) {
                        entered.countDown()
                        check(release.await(10, TimeUnit.SECONDS))
                    }
                }
                try {
                    assertWorkerEntered(entered)
                    withContext(Dispatchers.Swing) {
                        val table = DownloadsTable(downloads::reorderVisibleDownloads)
                        table.reload(downloads.queuedDownloads(),
                            allDownloads.copy(onlyRun = true))
                        assertEquals(listOf(active), table.downloadsInView())
                        downloads.setRunningOnlyWait(true)
                        assertFalse(downloads.workFinished(runningOnly = true))
                        assertFalse(running.stoppen)
                        running.markFinished()
                        assertTrue(downloads.workFinished(runningOnly = true))
                        assertEquals(StartResult.EMPTY, downloads.startSelected(listOf(DownloadStartRequest(active))))
                        if (cancel) downloads.setRunningOnlyWait(false)
                    }
                } finally {
                    release.countDown()
                }
                assertEquals(StartResult.EMPTY, task.await())
            }
            assertSame(original, item.runtime.runState)
            assertNull(downloads.nextStart())
            assertTrue(history.urlExists(entry.url))
            assertTrue(entry in history.getDataList())
            assertTrue(FilmSeenHistoryController.writer.flush())
            assertFalse(film.isSeenInHistory)
            FilmSeenHistoryController().use { assertFalse(it.hasBeenSeen(film)) }
            if (cancel) assertSame(item, downloads.restartDownload()) else assertNull(downloads.restartDownload())
        }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun runningOnlyQuitPreservesExistingRetryUnlessExplicitlyStopped(stop: Boolean) =
        withQueuedFilm { item, data ->
            val downloads = data.downloads
            val run = checkNotNull(item.runtime.runState)
            run.markError()
            run.outputReservations.incrementAndGet()
            withContext(Dispatchers.Swing) {
                val table = DownloadsTable(downloads::reorderVisibleDownloads)
                table.reload(downloads.queuedDownloads(), allDownloads)
                assertEquals(listOf(item), table.downloadsInView())
                downloads.setRunningOnlyWait(true)
                if (stop) DownloadStopActions(downloads, { table }, { listOf(item) }) {}.waiting.actionPerformed(null)
                run.outputReservations.decrementAndGet()
                assertNull(downloads.restartDownload())
                downloads.setRunningOnlyWait(false)
            }
            assertEquals(!stop, downloads.restartDownload() === item)
            assertTrue(FilmSeenHistoryController.writer.flush())
            val film = checkNotNull(item.film)
            assertEquals(!stop, film.isSeenInHistory)
            FilmSeenHistoryController().use { assertEquals(!stop, it.hasBeenSeen(film)) }
        }

    @Test
    fun runningOnlyQuitWaitPausesRetriesUntilQuitIsCancelled() = withQueuedFilm { item, data ->
        val downloads = data.downloads
        val run = checkNotNull(item.runtime.runState)
        run.markRunning()
        downloads.setRunningOnlyWait(true)
        assertFalse(downloads.workFinished(runningOnly = true))
        run.markError()
        assertTrue(downloads.workFinished(runningOnly = true))
        assertFalse(downloads.workFinished())
        assertNull(downloads.restartDownload())
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertFalse(checkNotNull(item.film).isSeenInHistory)
        downloads.setRunningOnlyWait(false)
        assertSame(item, downloads.restartDownload())
        assertFalse(downloads.workFinished())
        checkNotNull(item.runtime.runState).markFinished()
        assertTrue(downloads.workFinished())
    }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun scheduledCompletionWaitsAcrossRetryGap(success: Boolean) = withQueuedFilm { item, data ->
        val downloads = data.downloads
        val run = checkNotNull(item.runtime.runState)
        run.outputReservations.incrementAndGet()
        run.markError()
        assertEquals(0L, downloads.unfinishedDownloads())
        assertNull(downloads.restartDownload())
        assertFalse(downloads.workFinished())
        run.outputReservations.decrementAndGet()
        assertFalse(downloads.workFinished())
        assertSame(item, downloads.restartDownload())
        assertFalse(downloads.workFinished())
        val retry = checkNotNull(item.runtime.runState)
        if (success) retry.markFinished() else {
            retry.countRestarted = mediathek.config.Konstanten.MAX_DOWNLOAD_RESTARTS
            retry.markError()
        }
        assertTrue(downloads.workFinished())
        assertNull(downloads.restartDownload())
        assertTrue(FilmSeenHistoryController.writer.flush())
        val film = checkNotNull(item.film)
        assertEquals(success, film.isSeenInHistory)
        FilmSeenHistoryController().use { assertEquals(success, it.hasBeenSeen(film)) }
    }

    @Test
    fun survivingMetadataChildKeepsShutdownPendingUntilExit() = withBlockingQueuedFilm { item, data ->
        val run = checkNotNull(item.runtime.runState)
        run.markFinished()
        val process = Mockito.mock(Process::class.java)
        val waiting = CountDownLatch(1)
        val exit = CountDownLatch(1)
        Mockito.`when`(process.isAlive).thenAnswer { exit.count != 0L }
        Mockito.`when`(process.waitFor()).thenAnswer {
            waiting.countDown()
            check(exit.await(10, TimeUnit.SECONDS))
            0
        }
        data.downloads.shutdown()
        data.downloads.requestStopForShutdown()
        val task = FutureTask {
            var now = 0L
            Mp4Metadata.awaitRemux(process, { true }, run) {
                now += TimeUnit.SECONDS.toNanos(6)
                now
            }
        }
        data.downloads.trackWorker(Thread.startVirtualThread(task), run)
        try {
            assertFalse(task.get(5, TimeUnit.SECONDS))
            assertTrue(waiting.await(5, TimeUnit.SECONDS))
            Mockito.verify(process).destroyForcibly()
            val complete = data.downloads.awaitShutdownCleanup(kotlin.time.Duration.ZERO)
            assertFalse(complete)
            assertFalse(mediathek.mainwindow.completeShutdown(true, complete, true) { error("Unexpected power off") })
        } finally {
            exit.countDown()
        }
        assertTrue(data.downloads.awaitShutdownCleanup(kotlin.time.Duration.parse("5s")))
    }

    @Test
    fun terminalCliDecisionBlocksLateRetryAndKeepsCompensation() = withQueuedFilm { item, data ->
        val runner = DownloadAndQuitRunner(
            data.downloads, data.filmCatalog, data.filmListLoader, data.abos, data.configurationPersistence,
        )
        val batch = listOf(item)
        assertNull(data.downloads.finishCliBatchIfIdle(batch))
        checkNotNull(item.runtime.runState).markError()
        assertSame(item, data.downloads.restartDownload())
        assertNull(data.downloads.finishCliBatchIfIdle(batch))
        checkNotNull(item.runtime.runState).markError()
        assertEquals(1, runner.monitorDownloads(batch))
        assertNull(data.downloads.restartDownload())
        data.downloads.cleanupFinishedDownloads()
        data.downloads.requestStopForShutdown()
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertFalse(checkNotNull(item.film).isSeenInHistory)
    }

    @Test
    fun shutdownClassifiesCancellationBeforeClosingHttpCall() = withQueuedFilm { item, data ->
        val run = checkNotNull(item.runtime.runState)
        run.markRunning()
        var stoppedAtSignal = false
        run.stopSignal.invokeOnCompletion {
            stoppedAtSignal = run.stoppen
            if (!run.stoppen) run.markError()
        }
        data.downloads.requestStopForShutdown()
        assertTrue(stoppedAtSignal)
        assertFalse(run.isError)
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertTrue(checkNotNull(item.film).isSeenInHistory)
    }

    @ParameterizedTest
    @ValueSource(strings = ["normal", "timeout", "interrupt"])
    fun cliDrainsQueuedSubtitleBeforeShutdown(mode: String) = withQueuedFilm(DownloadType.PROGRAM) { item, data ->
        val expire = mode != "normal"
        val movie = publishMovie(item)
        val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
        val requests = AtomicInteger()
        val terminal = CountDownLatch(1)
        val release = CountDownLatch(1)
        val runner = DownloadAndQuitRunner(
            data.downloads, data.filmCatalog, data.filmListLoader, data.abos, data.configurationPersistence,
        )
        val run = checkNotNull(item.runtime.runState)
        run.markRunning()
        try {
            server.createContext("/") { exchange ->
                exchange.use {
                    requests.incrementAndGet()
                    val bytes = "WEBVTT\n\n00:00:01.000 --> 00:00:03.000\nline\n\n".toByteArray()
                    it.sendResponseHeaders(200, bytes.size.toLong())
                    it.responseBody.write(bytes)
                }
            }
            server.start()
            item.isSubtitle = true
            item.subtitleUrl = "http://127.0.0.1:${server.address.port}/file.vtt"
            val task = FutureTask {
                runBlocking {
                    val jobs = DirectDownloadAncillaryFiles.start(this, item, run, org.apache.logging.log4j.LogManager.getLogger())
                    run.markFinished()
                    terminal.countDown()
                    // This latch deliberately holds the dedicated subtitle worker.
                    @Suppress("BlockingMethodInNonBlockingContext")
                    check(release.await(10, TimeUnit.SECONDS))
                    jobs.await(movie)
                }
            }
            data.downloads.trackWorker(Thread.ofPlatform().start(task), run)
            assertTrue(terminal.await(5, TimeUnit.SECONDS))
            assertEquals(0, data.downloads.finishCliBatchIfIdle(listOf(item)))
            data.downloads.cleanupFinishedDownloads()
            data.downloads.shutdown()
            assertEquals(0, runner.finalExitCode(0, true))
            assertEquals(1, runner.finalExitCode(0, false))
            assertEquals(2, runner.finalExitCode(2, true))
            coroutineScope {
                if (mode == "interrupt") {
                    val drain = async(start = kotlinx.coroutines.CoroutineStart.UNDISPATCHED) { runner.drainCompletedBatch() }
                    assertFalse(drain.isCompleted)
                    // Keep the process-wide admission gate open for subsequent tests.
                    assertTrue(runner.requestShutdown {})
                    withTimeout(5.seconds) { drain.await() }
                    data.downloads.requestStopForShutdown()
                    release.countDown()
                } else if (expire) {
                    runner.drainCompletedBatch(kotlin.time.Duration.ZERO)
                    data.downloads.requestStopForShutdown()
                    release.countDown()
                } else {
                    val drain = async(start = kotlinx.coroutines.CoroutineStart.UNDISPATCHED) { runner.drainCompletedBatch() }
                    assertFalse(drain.isCompleted)
                    release.countDown()
                    drain.await()
                    assertTrue(data.downloads.pendingFinalizations().isDone)
                    data.downloads.requestStopForShutdown()
                }
            }
            task.get(5, TimeUnit.SECONDS)
            assertEquals(if (mode == "interrupt") 130 else 0, runner.finalExitCode(0, true))
            assertEquals(if (expire) 0 else 1, requests.get())
            assertEquals(!expire, Files.exists(dir.resolve("existing.vtt")))
            assertTrue(run.isFinished)
            assertTrue(FilmSeenHistoryController.writer.flush())
            assertTrue(checkNotNull(item.film).isSeenInHistory)
        } finally {
            release.countDown()
            server.stop(0)
        }
    }

    @ParameterizedTest
    @ValueSource(strings = ["success", "blockedReservation", "customExtra", "deadline", "conflict"])
    fun shutdownKeepsPartialAndWaitsForProcessExitBeforeCleanup(mode: String) = withQueuedFilm(DownloadType.PROGRAM) { item, data ->
        val file = Path.of(item.targetPathFileName)
        item.programInvocationArray = "custom<>$file"
        val run = checkNotNull(item.runtime.runState)
        run.startTime = LocalDateTime.now()
        val process = Mockito.mock(Process::class.java)
        val exit = java.util.concurrent.CompletableFuture<Process>()
        Mockito.`when`(process.isAlive).thenReturn(true)
        Mockito.`when`(process.onExit()).thenReturn(exit)
        val partial = Path.of("$file.partial")
        var ticks = 0L
        val worker = ExternalProgramDownload({ error("Unexpected subscription") }, item, {}, recoveryNanoTime = {
            // Advance between blocks, or occupy the chosen path after the existence check.
            if (mode == "conflict" && ticks == 0L) Files.createDirectory(partial)
            ticks += if (mode == "deadline") TimeUnit.SECONDS.toNanos(2) else 1L
            ticks
        })
        lateinit var staged: Path
        Mockito.mockConstruction(RuntimeExec::class.java) { runtime, context ->
            staged = Path.of((context.arguments()[4] as List<*>).last() as String)
            Mockito.`when`(runtime.exec(true)).thenAnswer {
                Files.write(staged, ByteArray(400000))
                data.downloads.requestStopForShutdown()
                process
            }
        }.use { worker.runSynchronously() }
        data.downloads.trackWorker(worker, run)
        data.downloads.shutdown()
        val pending = data.downloads.pendingFinalizations()
        assertFalse(pending.isDone)
        assertFalse(data.downloads.awaitShutdownCleanup(kotlin.time.Duration.ZERO))
        assertEquals(1, run.outputReservations.get())
        assertFalse(pending.isDone)
        assertFalse(Files.exists(partial))
        assertEquals(400000L, Files.size(staged))
        Files.write(staged, byteArrayOf(1), StandardOpenOption.APPEND)
        // Force a real directory-removal failure after the worker returned. A custom
        // program's extra output in its own directory is intentionally retained.
        val extra = when (mode) {
            "blockedReservation" -> Files.newDirectoryStream(dir, ".mv-reservation-*").use {
                Files.writeString(it.single().resolve("blocker"), "keep")
            }
            "customExtra" -> Files.writeString(staged.parent.resolve("extra.bin"), "keep")
            else -> null
        }
        exit.complete(process)
        pending.get(5, TimeUnit.SECONDS)
        val clean = mode != "blockedReservation" && mode != "conflict"
        assertEquals(clean, data.downloads.awaitShutdownCleanup(kotlin.time.Duration.ZERO))
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertTrue(checkNotNull(item.film).isSeenInHistory)
        if (extra != null) assertEquals("keep", Files.readString(extra))
        assertEquals(0, run.outputReservations.get())
        if (mode == "deadline" || mode == "conflict") {
            assertTrue(ticks > 1)
            if (mode == "deadline") assertFalse(Files.exists(partial)) else assertTrue(Files.isDirectory(partial))
            assertEquals(400001L, Files.size(staged))
            Files.newDirectoryStream(staged.parent).use { assertEquals(staged, it.single()) }
        } else {
            assertEquals(400001L, Files.size(partial))
            assertEquals(mode == "customExtra", Files.exists(staged.parent))
        }
        assertFalse(Files.exists(file))
    }
}
