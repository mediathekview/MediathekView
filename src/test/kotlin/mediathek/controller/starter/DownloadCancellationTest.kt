package mediathek.controller.starter

import com.sun.net.httpserver.HttpServer
import java.net.InetSocketAddress
import java.nio.file.Files
import java.nio.file.Path
import java.time.LocalDateTime
import java.util.concurrent.CountDownLatch
import java.util.concurrent.FutureTask
import java.util.concurrent.TimeUnit
import mediathek.config.CommandLineOptions
import mediathek.controller.history.FilmSeenHistoryController
import mediathek.daten.DownloadType
import mediathek.tool.CdnDetector
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.CsvSource
import org.junit.jupiter.params.provider.ValueSource
import org.mockito.Mockito
import picocli.CommandLine

internal class DownloadCancellationTest : DownloadFilmFixture() {
    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun inheritedErrorPipeCannotBlockCompletionOrChangeLaterProgress(cancel: Boolean) =
        withQueuedFilm(DownloadType.PROGRAM) { item, _ ->
            val run = checkNotNull(item.runtime.runState)
            run.startTime = LocalDateTime.now()
            run.markRunning()
            val entered = CountDownLatch(1)
            val release = CountDownLatch(1)
            val consumed = CountDownLatch(1)
            val pipe = object : java.io.ByteArrayInputStream("size= 123 KiB\n".toByteArray()) {
                override fun read(bytes: ByteArray, off: Int, len: Int): Int {
                    entered.countDown()
                    check(release.await(10, TimeUnit.SECONDS))
                    return super.read(bytes, off, len)
                }

                override fun close() {
                    consumed.countDown()
                }
            }
            val process = Mockito.mock(Process::class.java)
            Mockito.`when`(process.inputStream).thenReturn(java.io.InputStream.nullInputStream())
            Mockito.`when`(process.errorStream).thenReturn(pipe)
            val exec = RuntimeExec(item.runtime.filmSize, run, "unused", "")
            exec.startStreamConsumers(process)
            try {
                assertWorkerEntered(entered)
                if (cancel) run.requestStop()
                val drained = FutureTask { exec.awaitProgress() }
                Thread.ofPlatform().start(drained)
                drained.get(5, TimeUnit.SECONDS)
                item.runtime.filmSize.aktSize = 789
            } finally {
                release.countDown()
            }
            assertTrue(consumed.await(5, TimeUnit.SECONDS))
            assertEquals(789L, item.runtime.filmSize.aktSize)
            if (!cancel) run.markFinished()
        }

    @Test
    fun deferCannotDetachRunThatStartedWhileWaiting() = withBlockingQueuedFilm { item, _ ->
        val run = checkNotNull(item.runtime.runState)
        val task = FutureTask { DownloadLifecycleActions.defer(item) }
        synchronized(run) {
            synchronized(item.runtime) {
                val thread = Thread.ofPlatform().start(task)
                val limit = System.nanoTime() + TimeUnit.SECONDS.toNanos(5)
                while (thread.state != Thread.State.BLOCKED && System.nanoTime() < limit) Thread.onSpinWait()
                assertEquals(Thread.State.BLOCKED, thread.state)
                run.markRunning()
            }
        }
        task.get(5, TimeUnit.SECONDS)
        assertSame(run, item.runtime.runState)
        assertFalse(item.isDeferred)
        run.markError()
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertFalse(checkNotNull(item.film).isSeenInHistory)
    }

    @Test
    fun automaticRetryWaitsForReleaseWithoutLosingHistoryCompensation() = withQueuedFilm { item, data ->
        val run = checkNotNull(item.runtime.runState)
        run.markRunning()
        val ready = DirectDownloadTarget.Ready(Path.of(item.targetPathFileName).toFile())
        DirectDownloadOutput(ready, run).use { output ->
            // Seed the partial file before releasing the reservation.
            @Suppress("BlockingMethodInNonBlockingContext")
            output.open(0).use { it.write(ByteArray(400000)) }
            run.markError()
            assertTrue(FilmSeenHistoryController.writer.flush())
            assertFalse(checkNotNull(item.film).isSeenInHistory)
            assertNull(data.downloads.restartDownload())
            assertSame(run, item.runtime.runState)
        }
        assertSame(item, data.downloads.restartDownload())
        val retry = checkNotNull(item.runtime.runState)
        assertEquals(1, retry.countRestarted)
        val resumed = resolveDirectDownloadTarget(item, { null }, cliMode = true) as DirectDownloadTarget.Ready
        DirectDownloadOutput(resumed, retry).use {
            assertEquals(400000L, resumed.resumeOffset)
            retry.markError()
        }
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertFalse(checkNotNull(item.film).isSeenInHistory)
    }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun terminalRestartInterruptsSubtitleAndHandsOffReservation(cdn: Boolean) = withBlockingQueuedFilm { item, data ->
        val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
        val entered = CountDownLatch(1)
        val release = CountDownLatch(1)
        val cli = CommandLine(CommandLineOptions)
        val target = Path.of(item.targetPathFileName)
        val old = checkNotNull(item.runtime.runState)
        val executor = java.util.concurrent.Executors.newVirtualThreadPerTaskExecutor()
        try {
            cli.parseArgs("--download-quit")
            server.executor = executor
            server.createContext("/") { exchange ->
                exchange.use {
                    when {
                        it.requestURI.path == "/sub.vtt" -> {
                            entered.countDown()
                            check(release.await(15, TimeUnit.SECONDS))
                        }
                        it.requestMethod == "HEAD" -> {
                            it.responseHeaders.set("Content-Length", "400000")
                            it.sendResponseHeaders(200, -1)
                        }
                        !cdn && it.requestHeaders.containsKey("Range") -> {
                            it.responseHeaders.set("Content-Range", "bytes */400000")
                            it.sendResponseHeaders(416, -1)
                        }
                        else -> {
                            if (cdn) it.responseHeaders.set("Content-Range", "bytes 0-399999/400000")
                            it.sendResponseHeaders(if (cdn) 206 else 200, 400000)
                            it.responseBody.write(ByteArray(400000))
                        }
                    }
                }
            }
            server.start()
            item.downloadUrl = "http://127.0.0.1:${server.address.port}/"
            item.isSubtitle = true
            item.subtitleUrl = item.downloadUrl + "sub.vtt"
            fun launch(run: DownloadRunState) {
                run.startTime = LocalDateTime.now()
                val worker = if (cdn) CdnAwareDirectDownloadThread({ error("Unexpected subscription") }, item, {})
                    else DirectHttpDownload({ error("Unexpected subscription") }, item, {})
                worker.start()
                data.downloads.trackWorker(worker, run)
            }
            launch(old)
            assertWorkerEntered(entered)
            // The server cannot finish the subtitle until after both workers exit.
            assertTrue(old.isFinished)
            assertEquals(400000L, Files.size(target))
            assertEquals(1, old.outputReservations.get())
            data.downloads.cancelCaptured(listOf(DownloadRunSelection(item, checkNotNull(item.runtime.runState))))
            assertTrue(old.stopSignal.isCompleted)
            assertFalse(item.isInterrupted)
            item.isSubtitle = false
            DownloadStartActions.start(item)
            val next = checkNotNull(item.runtime.runState)
            assertNotSame(old, next)
            launch(next)
            data.downloads.pendingFinalizations().get(8, TimeUnit.SECONDS)
            assertTrue(next.isFinished)
            assertEquals(0, old.outputReservations.get())
            assertEquals(0, next.outputReservations.get())
            assertTrue(FilmSeenHistoryController.writer.flush())
            assertTrue(checkNotNull(item.film).isSeenInHistory)
        } finally {
            release.countDown()
            server.stop(0)
            executor.close()
            cli.parseArgs()
        }
    }

    @ParameterizedTest
    @CsvSource("false,HEAD", "true,HEAD", "false,GET", "true,GET", "false,416")
    fun stopInterruptsInflightHttpCall(cdn: Boolean, phase: String) = withBlockingQueuedFilm { item, data ->
        val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
        val entered = CountDownLatch(1)
        val release = CountDownLatch(1)
        val run = checkNotNull(item.runtime.runState)
        val cli = CommandLine(CommandLineOptions)
        val target = Path.of(item.targetPathFileName)
        if (phase == "416") Files.write(Path.of("$target.part"), ByteArray(450000))
        try {
            cli.parseArgs("--download-quit")
            server.createContext("/") { exchange ->
                exchange.use {
                    when {
                        it.requestMethod == "HEAD" && phase != "HEAD" -> {
                            it.responseHeaders.set("Content-Length", "400000")
                            it.sendResponseHeaders(200, -1)
                        }
                        phase == "416" && it.requestHeaders.containsKey("Range") -> {
                            it.responseHeaders.set("Content-Range", "bytes */400000")
                            it.sendResponseHeaders(416, -1)
                        }
                        else -> {
                            if (phase == "GET") {
                                if (cdn) it.responseHeaders.set("Content-Range", "bytes 0-399999/400000")
                                it.sendResponseHeaders(if (cdn) 206 else 200, 400000)
                                it.responseBody.write(ByteArray(100))
                                it.responseBody.flush()
                            }
                            entered.countDown()
                            check(release.await(15, TimeUnit.SECONDS))
                        }
                    }
                }
            }
            server.start()
            item.downloadUrl = "http://127.0.0.1:${server.address.port}/"
            run.startTime = LocalDateTime.now()
            val worker = if (cdn) CdnAwareDirectDownloadThread({ error("Unexpected subscription") }, item, {})
                else DirectHttpDownload({ error("Unexpected subscription") }, item, {})
            worker.start()
            data.downloads.trackWorker(worker, run)
            assertWorkerEntered(entered)
            if (phase == "GET") data.downloads.cancelCaptured(listOf(DownloadRunSelection(item, checkNotNull(item.runtime.runState))))
            else data.downloads.requestStopForShutdown()
            data.downloads.pendingFinalizations().get(5, TimeUnit.SECONDS)
            assertTrue(run.stoppen)
            assertFalse(run.isError)
            assertFalse(Files.exists(target))
            assertEquals(0, run.outputReservations.get())
            if (phase == "416") assertEquals(450000L, Files.size(Path.of("$target.part")))
            assertTrue(FilmSeenHistoryController.writer.flush())
            assertTrue(checkNotNull(item.film).isSeenInHistory)
        } finally {
            release.countDown()
            server.stop(0)
            cli.parseArgs()
        }
    }

    @ParameterizedTest
    @CsvSource("copy,2", "verify,6", "compare,2")
    fun blockOperationsObserveCancellation(phase: String, stopAt: Int) = withQueuedFilm(DownloadType.PROGRAM) { item, data ->
        val run = checkNotNull(item.runtime.runState)
        run.markRunning()
        val bytes = ByteArray(800000) { 17 }
        val original = Files.write(dir.resolve("attempt"), bytes)
        val snapshot = Files.write(dir.resolve("snapshot"), bytes)
        var checks = 0
        fun current(): Boolean {
            if (++checks == stopAt) {
                if (phase == "verify") data.downloads.requestStopForShutdown() else run.requestStop()
            }
            return !run.stoppen && !run.shuttingDown
        }
        assertThrows(java.io.InterruptedIOException::class.java) {
            if (phase == "compare") ExternalFileSnapshot.matches(original, snapshot, bytes.size.toLong(), ::current)
            else ExternalFileSnapshot.copy(original, snapshot, bytes.size.toLong(), ::current)
        }
        assertEquals(stopAt, checks)
        if (phase == "copy") assertEquals(262144L, Files.size(snapshot))
        assertArrayEquals(bytes, Files.readAllBytes(original))
        assertFalse(Files.exists(Path.of(item.targetPathFileName)))
    }

    @Test
    fun cancelledExternalWorkerCannotCleanUpAnExistingFile() = withQueuedFilm(DownloadType.PROGRAM) { item, data ->
        val file = Files.writeString(Path.of(item.targetPathFileName), "original")
        val run = checkNotNull(item.runtime.runState)
        run.startTime = LocalDateTime.now()
        val worker = ExternalProgramDownload({ error("Unexpected subscription") }, item, {})
        data.downloads.requestStopForShutdown()
        worker.runSynchronously()
        assertNull(run.process)
        assertEquals("original", Files.readString(file))
    }

    @Test
    fun cancellingDetectionReleasesStarterAndClosesPendingHead() = withBlockingQueuedFilm { item, data ->
        val coordinator = DownloadStartCoordinator(data.downloads, { error("Unexpected subscription") }, {}, { true })
        val run = checkNotNull(item.runtime.runState)
        java.net.ServerSocket(0, 1, java.net.InetAddress.getByName("127.0.0.1")).use { server ->
            server.soTimeout = 5000
            item.downloadUrl = "http://127.0.0.1:${server.localPort}/movie"
            val tick = FutureTask { coordinator.processStarterTick() }
            Thread.startVirtualThread(tick)
            try {
                server.accept().use { socket ->
                    socket.soTimeout = 3000
                    val input = socket.getInputStream().bufferedReader()
                    assertTrue(input.readLine().startsWith("HEAD "))
                    while (!input.readLine().isNullOrEmpty()) { /* drain headers */ }
                    data.downloads.cancelCaptured(listOf(DownloadRunSelection(item, checkNotNull(item.runtime.runState))))
                    // No response is sent. The captured call must close before
                    // the detection timeout, even if DNS is still running.
                    tick.get(2, TimeUnit.SECONDS)
                    assertEquals(-1, input.read())
                    assertTrue(run.stoppen)
                    assertNull(run.startTime)
                }
            } finally {
                coordinator.shutdown()
            }
        }
    }

    @Test
    fun restartDuringDetectionLeavesReplacementQueued() = withBlockingQueuedFilm { item, data ->
        val original = checkNotNull(item.runtime.runState)
        val restarted = CountDownLatch(1)
        val coordinator = DownloadStartCoordinator(data.downloads, { error("Unexpected subscription") }, {}, { true }) { _, _ ->
            data.downloads.cancelCaptured(listOf(DownloadRunSelection(item, checkNotNull(item.runtime.runState))))
            DownloadStartActions.start(item)
            restarted.countDown()
            CdnDetector.Result("example.invalid", CdnDetector.Classification.UNKNOWN, emptyList())
        }
        try {
            coordinator.processStarterTick()
            assertTrue(restarted.await(5, TimeUnit.SECONDS))
            val replacement = checkNotNull(item.runtime.runState)
            assertNotSame(original, replacement)
            assertTrue(original.stoppen)
            assertEquals(StartStatus.INITIALIZED, replacement.status)
            assertNull(replacement.startTime)
            assertSame(item, data.downloads.nextStart())
        } finally {
            coordinator.shutdown()
        }
    }

    @Test
    fun detectionFailureSettlesRunAndCompensatesHistory() = withQueuedFilm { item, data ->
        val coordinator = DownloadStartCoordinator(data.downloads, { error("Unexpected subscription") }, {}, { true }) { _, _ ->
            throw IllegalArgumentException("Invalid header")
        }
        try {
            coordinator.processStarterTick()
            assertTrue(checkNotNull(item.runtime.runState).isError)
            assertNull(data.downloads.nextStart())
            assertTrue(FilmSeenHistoryController.writer.flush())
            assertFalse(checkNotNull(item.film).isSeenInHistory)
        } finally {
            coordinator.shutdown()
        }
    }
}
