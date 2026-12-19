package mediathek.controller.starter

import com.sun.net.httpserver.HttpServer
import java.net.InetSocketAddress
import java.nio.channels.FileChannel
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardOpenOption
import java.time.LocalDateTime
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger
import kotlinx.coroutines.runBlocking
import mediathek.config.CommandLineOptions
import mediathek.controller.history.FilmSeenHistoryController
import mediathek.daten.DatenDownload
import mediathek.daten.DownloadSource
import mediathek.daten.DownloadType
import mediathek.gui.dialog.DialogContinueDownload.DownloadResult
import mediathek.tool.FileSpecifier
import mediathek.tool.notification.MessageType
import mediathek.tool.notification.NotificationPublisher
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.CsvSource
import org.junit.jupiter.params.provider.ValueSource
import org.mockito.Mockito
import picocli.CommandLine

internal class DirectDownloadPreparationTest : DownloadFilmFixture() {
    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun failedResumeReportsErrorAndLeavesExistingTargetIntact(cdn: Boolean) =
        exercise(cdn, Scenario.FAILED_MOVE)

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun stoppedBeforeCliResumeDoesNotMoveOrDeleteExistingTarget(cdn: Boolean) =
        exercise(cdn, Scenario.STOP_BEFORE)

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun stoppedDuringPromptCannotCommitResume(cdn: Boolean) =
        exercise(cdn, Scenario.STOP_IN_PROMPT)

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun partCreatedDuringPromptCannotBeOverwritten(cdn: Boolean) =
        exercise(cdn, Scenario.PART_APPEARED)

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun oldCompletionCannotClearRetryProgress(cdn: Boolean) =
        exercise(cdn, Scenario.RETRY)

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun sameNameRestartRejectsNewPart(cdn: Boolean) = exercise(cdn, Scenario.RESTART)

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun cancelledRenameCannotRetargetReplacement(cdn: Boolean) = exercise(cdn, Scenario.RENAME)

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun unexpectedPreparationFailureSettlesRunAndHistory(cdn: Boolean) = exercise(cdn, Scenario.THROW)

    @Test
    fun cancellationBeforeResponsePreservesInterruptionAndSkipsAncillaryWork() =
        transfer(false, Response.CANCEL)

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun competingPartBeforeResponseIsPreserved(cdn: Boolean) = transfer(cdn, Response.PART)

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun competingFinalBeforePublicationIsPreserved(cdn: Boolean) = transfer(cdn, Response.FINAL)

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun freshTransferPublishesOwnedFile(cdn: Boolean) = transfer(cdn, Response.SUCCESS)

    @Test
    fun completeCdnPartRequiresExclusiveOwnership() = transfer(true, Response.LOCKED)

    @Test
    fun oversizedCdnPartCannotBePublished() = transfer(true, Response.OVERSIZED)

    @Test
    fun exactUnlockedCdnPartCompletesWithoutGet() = transfer(true, Response.COMPLETE)

    private enum class Response { CANCEL, PART, FINAL, SUCCESS, LOCKED, OVERSIZED, COMPLETE }

    private fun transfer(cdn: Boolean, response: Response) = withBlockingDownloadFilm { selected ->
        val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
        val cli = CommandLine(CommandLineOptions)
        val requested = CountDownLatch(1)
        val target = dir.resolve("late.mp4")
        val part = dir.resolve("late.mp4.part")
        val info = dir.resolve("late.txt")
        val noGet = response in setOf(Response.LOCKED, Response.OVERSIZED, Response.COMPLETE)
        val conflict = response !in setOf(Response.CANCEL, Response.SUCCESS, Response.COMPLETE)
        if (conflict) Files.writeString(info, "original info")
        if (noGet) Files.write(part, ByteArray(if (response == Response.OVERSIZED) 400001 else 400000))
        val release = CountDownLatch(1)
        val writer = FilmSeenHistoryController.writer
        try {
            cli.parseArgs("--download-quit")
            server.createContext("/") { exchange ->
                exchange.use {
                    it.responseHeaders.set("Content-Length", "400000")
                    if (it.requestMethod == "HEAD") {
                        it.sendResponseHeaders(200, -1)
                    } else {
                        requested.countDown()
                        check(release.await(10, TimeUnit.SECONDS))
                        if (cdn) it.responseHeaders.set("Content-Range", "bytes 0-399999/400000")
                        it.sendResponseHeaders(if (cdn) 206 else 200, 400000)
                        it.responseBody.write(ByteArray(400000))
                    }
                }
            }
            server.start()
            val download = DatenDownload().apply {
                this.film = selected
                targetPath = dir.toString()
                targetPathFileName = target.toString()
                quelle = if (response == Response.SUCCESS || response == Response.COMPLETE) DownloadSource.BUTTON else DownloadSource.ALL
                downloadUrl = "http://127.0.0.1:${server.address.port}/"
                isInfoFile = response == Response.CANCEL || conflict
                if (conflict) DownloadLifecycleActions.markInterrupted(this)
            }
            DownloadStartActions.start(download)
            val run = checkNotNull(download.runtime.runState)
            run.startTime = LocalDateTime.now()
            val notifications = mutableListOf<MessageType>()
            val publisher = NotificationPublisher { notifications += it.type }
            val worker = if (cdn) {
                CdnAwareDirectDownloadThread({ error("Unexpected subscription") }, download, publisher)
            } else {
                DirectHttpDownload({ error("Unexpected subscription") }, download, publisher)
            }
            val failure = java.util.concurrent.atomic.AtomicReference<Throwable>()
            worker.setUncaughtExceptionHandler { _, ex -> failure.set(ex) }
            if (noGet) {
                release.countDown()
                fun runWorker() {
                    worker.start()
                    worker.join(10_000)
                    assertFalse(worker.isAlive)
                    assertEquals(1L, requested.count)
                }
                if (response == Response.LOCKED) {
                    FileChannel.open(part, StandardOpenOption.WRITE).use { channel ->
                        channel.lock().use { runWorker() }
                    }
                } else {
                    runWorker()
                }
            } else {
                worker.start()
                try {
                    assertTrue(requested.await(10, TimeUnit.SECONDS))
                    when (response) {
                        Response.CANCEL -> {
                            run.requestStop()
                            DownloadLifecycleActions.markInterrupted(download)
                        }
                        Response.PART -> Files.writeString(part, "second transfer")
                        Response.FINAL -> Files.writeString(target, "other final")
                        else -> Unit
                    }
                } finally {
                    release.countDown()
                    worker.join(10_000)
                }
            }
            assertFalse(worker.isAlive)
            assertNull(failure.get())
            assertTrue(writer.flush())
            when (response) {
                Response.CANCEL -> {
                    assertNull(download.runtime.runState)
                    assertTrue(download.isInterrupted)
                    assertTrue(Files.list(dir).use { it.findAny().isEmpty })
                    assertTrue(selected.isSeenInHistory)
                    assertTrue(notifications.isEmpty())
                }
                Response.SUCCESS, Response.COMPLETE -> {
                    assertTrue(run.isFinished)
                    assertEquals(400000L, Files.size(target))
                    assertFalse(Files.exists(part))
                    assertTrue(selected.isSeenInHistory)
                }
                Response.PART, Response.FINAL, Response.LOCKED, Response.OVERSIZED -> {
                    assertTrue(download.isInterrupted)
                    assertEquals("original info", Files.readString(info))
                    assertTrue(run.isError)
                    assertFalse(DownloadStartActions.retry(download, run))
                    assertFalse(selected.isSeenInHistory)
                    assertEquals(listOf(MessageType.ERROR), notifications)
                    when (response) {
                        Response.PART -> {
                            assertEquals("second transfer", Files.readString(part))
                            assertFalse(Files.exists(target))
                        }
                        Response.FINAL -> {
                            assertEquals("other final", Files.readString(target))
                            assertFalse(Files.exists(part))
                        }
                        else -> {
                            assertFalse(Files.exists(target))
                            assertEquals(if (response == Response.LOCKED) 400000L else 400001L, Files.size(part))
                        }
                    }
                }
            }
        } finally {
            release.countDown()
            server.stop(0)
            cli.parseArgs()
        }
    }

    @ParameterizedTest
    @ValueSource(ints = [0, 1])
    fun incompleteCdnChunksHaveBoundedRetries(bytes: Int) = withBlockingQueuedFilm { item, _ ->
        val file = Files.writeString(Path.of(item.targetPathFileName), "original")
        val part = Files.write(Path.of("$file.part"), ByteArray(300000))
        val cli = CommandLine(CommandLineOptions)
        val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
        val requests = AtomicInteger()
        try {
            cli.parseArgs("--download-quit")
            server.createContext("/") { exchange ->
                exchange.use {
                    if (it.requestMethod == "HEAD") {
                        it.responseHeaders.set("Content-Length", "400000")
                        it.sendResponseHeaders(200, -1)
                    } else if (requests.incrementAndGet() > 3) {
                        it.sendResponseHeaders(404, -1)
                    } else {
                        val offset = 300000 + (requests.get() - 1) * bytes
                        it.responseHeaders.set("Content-Range", "bytes $offset-399999/400000")
                        it.sendResponseHeaders(206, if (bytes == 0) -1L else bytes.toLong())
                        if (bytes > 0) it.responseBody.write(ByteArray(bytes))
                    }
                }
            }
            server.start()
            item.downloadUrl = "http://127.0.0.1:${server.address.port}/"
            val run = checkNotNull(item.runtime.runState)
            run.startTime = LocalDateTime.now()
            CdnAwareDirectDownloadThread({ error("Unexpected subscription") }, item, {}).runSynchronously()
            assertEquals(3, requests.get())
            assertTrue(run.isError)
            assertEquals(300000L + bytes * 3, Files.size(part))
            assertEquals("original", Files.readString(file))
            assertTrue(FilmSeenHistoryController.writer.flush())
            assertFalse(checkNotNull(item.film).isSeenInHistory)
        } finally {
            server.stop(0)
            cli.parseArgs()
        }
    }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun oversizedCdnResponseCannotBePublishedOnRetry(chunked: Boolean) = withBlockingQueuedFilm { item, data ->
        val cli = CommandLine(CommandLineOptions)
        val file = Files.writeString(Path.of(item.targetPathFileName), "original")
        val prefix = ByteArray(300000) { 31 }
        val part = Files.write(Path.of("$file.part"), prefix)
        val requests = AtomicInteger()
        val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
        try {
            cli.parseArgs("--download-quit")
            server.createContext("/") { exchange ->
                exchange.use {
                    if (it.requestMethod == "HEAD") {
                        it.responseHeaders.set("Content-Length", "18000000")
                        it.sendResponseHeaders(200, -1)
                    } else if (requests.incrementAndGet() == 1) {
                        it.responseHeaders.set("Content-Range", "bytes 300000-17077215/18000000")
                        it.sendResponseHeaders(206, if (chunked) 0L else 17700000L)
                        val _ = runCatching { it.responseBody.write(ByteArray(17700000)) }
                    } else it.sendResponseHeaders(404, -1)
                }
            }
            server.start()
            item.downloadUrl = "http://127.0.0.1:${server.address.port}/"
            repeat(2) { attempt ->
                if (attempt == 1) assertSame(item, data.downloads.restartDownload())
                val run = checkNotNull(item.runtime.runState)
                run.startTime = LocalDateTime.now()
                CdnAwareDirectDownloadThread({ error("Unexpected subscription") }, item, {}).runSynchronously()
                assertTrue(run.isError)
                assertArrayEquals(prefix, Files.readAllBytes(part))
                assertEquals("original", Files.readString(file))
            }
            assertEquals(2, requests.get())
            assertTrue(FilmSeenHistoryController.writer.flush())
            assertFalse(checkNotNull(item.film).isSeenInHistory)
        } finally {
            server.stop(0)
            cli.parseArgs()
        }
    }

    @ParameterizedTest
    @CsvSource("append,true", "inherited,false", "inPlace,true", "touch,false", "curl,true", "identical,true", "unchanged,false", "rewrite,true", "smaller,true", "truncate,false", "cancel,false")
    fun ordinaryRetryRequiresFreshProgress(mode: String, success: Boolean) = withQueuedFilm(DownloadType.PROGRAM) { item, _ ->
        val file = Path.of(item.targetPathFileName)
        item.programInvocationArray = when (mode) {
            "inPlace" -> "ffmpeg<>-y<>$file"
            "curl" -> "curl<>-o<>$file"
            else -> "custom<>$file"
        }
        item.isRestart = true
        val run = checkNotNull(item.runtime.runState)
        run.startTime = LocalDateTime.now()
        lateinit var inherited: FileChannel
        val previous = ByteArray(400000)
        val rewritten = ByteArray(if (mode == "smaller") 300000 else 400000) { 17 }
        Mockito.mockConstruction(RuntimeExec::class.java) { runtime, context ->
            val output = Path.of((context.arguments()[4] as List<*>).last() as String)
            val process = Mockito.mock(Process::class.java)
            val first = context.count == 1
            Mockito.`when`(process.exitValue()).thenReturn(if (first || mode == "truncate") 1 else 0)
            if (first) Mockito.doAnswer {
                run.updateProgress(500)
                null
            }.`when`(runtime).awaitProgress()
            Mockito.`when`(runtime.exec(true)).thenAnswer {
                if (!first) assertEquals(DownloadRunState.PROGRESS_NICHT_GESTARTET, run.percent)
                if (first) {
                    Files.write(output, previous)
                    if (mode == "inherited") inherited = FileChannel.open(output, StandardOpenOption.APPEND)
                } else when (mode) {
                    "inherited" -> inherited.use { it.write(java.nio.ByteBuffer.wrap(byteArrayOf(1))) }
                    "append" -> Files.write(output, byteArrayOf(1), StandardOpenOption.APPEND)
                    "inPlace", "curl" -> {
                        assertFalse(Files.exists(output))
                        Files.write(output, previous)
                    }
                    "touch" -> {
                        assertArrayEquals(previous, Files.readAllBytes(output))
                        Files.setLastModifiedTime(output, java.nio.file.attribute.FileTime.fromMillis(1234567890000))
                    }
                    "identical" -> {
                        val replacement = Files.write(output.resolveSibling("new"), previous)
                        Files.move(replacement, output, java.nio.file.StandardCopyOption.REPLACE_EXISTING)
                    }
                    "rewrite", "smaller" -> Files.write(output, rewritten)
                    "truncate", "cancel" -> {
                        Files.writeString(output, "broken")
                        if (mode == "cancel") run.requestStop()
                    }
                }
                process
            }
        }.use {
            ExternalProgramDownload({ error("Unexpected subscription") }, item, {}).runSynchronously()
            Mockito.verify(it.constructed().first()).awaitProgress()
            assertEquals(if (mode == "truncate") mediathek.config.Konstanten.MAX_EXTERNAL_STARTS else 2, it.constructed().size)
        }
        assertEquals(success, run.isFinished)
        assertEquals(!success && mode != "cancel", run.isError)
        assertEquals(success, Files.exists(file))
        val partial = Path.of("$file.partial")
        if (success) {
            assertFalse(Files.exists(partial))
            val expected = when (mode) {
                "append" -> previous + byteArrayOf(1)
                "inPlace", "curl", "identical" -> previous
                else -> rewritten
            }
            assertArrayEquals(expected, Files.readAllBytes(file))
            assertEquals(Files.size(file), item.runtime.filmSize.size)
        } else assertArrayEquals(previous, Files.readAllBytes(partial))
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertEquals(success || mode == "cancel", checkNotNull(item.film).isSeenInHistory)
        assertEquals(1L, Files.list(dir).use { it.count() })
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertEquals(success || mode == "cancel", checkNotNull(item.film).isSeenInHistory)
    }

    @ParameterizedTest
    @CsvSource("265000,false", "290000,false", "290000,true")
    fun shortChunkedFilmUsesHeadWhenDetectionDisabledOrExpired(bytes: Int, enabled: Boolean) = withBlockingQueuedFilm { item, data ->
        val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
        val stopped = CountDownLatch(1)
        val coordinator = DownloadStartCoordinator(
            data.downloads, { error("Unexpected subscription") }, {}, { enabled },
            if (enabled) kotlin.time.Duration.ZERO else kotlin.time.Duration.INFINITE,
        ) { _, signal ->
            if (!enabled) error("Detection disabled")
            signal.invokeOnCompletion { stopped.countDown() }
            runBlocking { signal.await() }
            error("Expired detector must not select a route")
        }
        val cli = CommandLine(CommandLineOptions)
        val run = checkNotNull(item.runtime.runState)
        val target = Path.of(item.targetPathFileName)
        try {
            cli.parseArgs("--download-quit")
            server.createContext("/") { exchange ->
                exchange.use {
                    if (it.requestMethod == "HEAD") {
                        it.responseHeaders.set("Content-Length", "290000")
                        it.sendResponseHeaders(200, -1)
                    } else {
                        it.sendResponseHeaders(200, 0)
                        it.responseBody.write(ByteArray(bytes))
                    }
                }
            }
            server.start()
            item.downloadUrl = "http://127.0.0.1:${server.address.port}/movie"
            coordinator.processStarterTick()
            data.downloads.pendingFinalizations().get(10, TimeUnit.SECONDS)
            if (enabled) assertTrue(stopped.await(5, TimeUnit.SECONDS))
            else assertEquals(1L, stopped.count)
            val complete = bytes == 290000
            assertEquals(complete, run.isFinished)
            assertEquals(!complete, run.isError)
            assertEquals(complete, Files.exists(target))
            assertTrue(FilmSeenHistoryController.writer.flush())
            assertEquals(complete, checkNotNull(item.film).isSeenInHistory)
        } finally {
            coordinator.shutdown()
            server.stop(0)
            cli.parseArgs()
        }
    }

    @ParameterizedTest
    @ValueSource(ints = [20, 399000, 99000])
    fun invalidHttpBodyPreservesExistingFinal(bytes: Int) = withBlockingQueuedFilm { item, _ ->
        val resume = bytes == 99000
        val tooSmall = bytes == 20
        val file = Files.writeString(Path.of(item.targetPathFileName), "original")
        val part = Path.of("${file}.part")
        if (resume) Files.write(part, ByteArray(300000))
        val cli = CommandLine(CommandLineOptions)
        val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
        val requested = CountDownLatch(1)
        try {
            cli.parseArgs("--download-quit")
            server.createContext("/") { exchange ->
                exchange.use {
                    if (it.requestMethod == "HEAD") {
                        it.responseHeaders.set("Content-Length", if (tooSmall) "20" else "400000")
                        it.sendResponseHeaders(200, -1)
                    } else {
                        if (resume) {
                            check(it.requestHeaders.getFirst("Range") == "bytes=300000-")
                            it.responseHeaders.set("Content-Range", "bytes 300000-398999/400000")
                        }
                        requested.countDown()
                        it.sendResponseHeaders(if (resume) 206 else 200, if (resume || tooSmall) bytes.toLong() else 0L)
                        it.responseBody.write(ByteArray(bytes))
                    }
                }
            }
            server.start()
            item.downloadUrl = "http://127.0.0.1:${server.address.port}/"
            val run = checkNotNull(item.runtime.runState)
            run.startTime = LocalDateTime.now()
            val worker = DirectHttpDownload({ error("Unexpected subscription") }, item, {}, resolveTarget = {
                DirectDownloadTarget.Ready(file.toFile(), resumeOffset = if (resume) 300000 else 0)
            })
            worker.runSynchronously()
            assertEquals(0L, requested.count)
            assertTrue(run.isError)
            assertEquals("original", Files.readString(file))
            assertEquals(if (resume) 300000L else bytes.toLong(), Files.size(part))
            assertTrue(FilmSeenHistoryController.writer.flush())
            assertFalse(checkNotNull(item.film).isSeenInHistory)
        } finally {
            server.stop(0)
            cli.parseArgs()
        }
    }

    private enum class Scenario { FAILED_MOVE, STOP_BEFORE, STOP_IN_PROMPT, PART_APPEARED, RETRY, RESTART, RENAME, THROW }

    private fun exercise(cdn: Boolean, scenario: Scenario) = withBlockingDownloadFilm { selected ->
        val writer = FilmSeenHistoryController.writer
        val target = Files.writeString(dir.resolve("film.mp4"), "original")
        val part = dir.resolve("film.mp4.part")
        val download = DatenDownload().apply {
            this.film = selected
            targetPath = dir.toString()
            targetPathFileName = target.toString()
        }
        DownloadStartActions.start(download)
        val run = checkNotNull(download.runtime.runState)
        run.startTime = LocalDateTime.now()
        assertTrue(writer.flush())
        assertTrue(selected.isSeenInHistory)
        val notifications = mutableListOf<MessageType>()
        val publisher = NotificationPublisher {
            notifications += it.type
            if (scenario == Scenario.RETRY) {
                assertTrue(DownloadStartActions.retry(download, run))
                checkNotNull(download.runtime.runState).markRunning()
                download.runtime.filmSize.aktSize = 54321
            }
        }
        val resolve: suspend (DownloadRunState) -> DirectDownloadTarget = { current ->
            resolveDirectDownloadTarget(download, { null }, cliMode = scenario == Scenario.STOP_BEFORE, prompt = {
                when (scenario) {
                    Scenario.PART_APPEARED, Scenario.RESTART -> Files.writeString(part, "second transfer")
                    Scenario.THROW -> throw IllegalArgumentException("Invalid header")
                    Scenario.RENAME -> {
                        current.requestStop()
                        DownloadStartActions.start(download)
                    }
                    Scenario.FAILED_MOVE, Scenario.RETRY -> {
                        // Make replacement fail on every OS, even when running as root.
                        Files.createDirectory(part)
                        Files.writeString(part.resolve("keep"), "occupied")
                    }
                    Scenario.STOP_IN_PROMPT -> current.requestStop()
                    Scenario.STOP_BEFORE -> error("Unexpected prompt")
                }
                when (scenario) {
                    Scenario.RENAME -> DirectDownloadChoice(
                        DownloadResult.RESTART_WITH_NEW_NAME, FileSpecifier(dir.toString(), "stale.mp4"),
                    )
                    Scenario.RESTART -> DirectDownloadChoice(DownloadResult.RESTART_WITH_NEW_NAME)
                    else -> DirectDownloadChoice(DownloadResult.CONTINUE)
                }
            }, run = current)
        }
        val worker = if (cdn) {
            CdnAwareDirectDownloadThread({ error("Unexpected transfer") }, download, publisher, resolveTarget = resolve)
        } else {
            DirectHttpDownload({ error("Unexpected transfer") }, download, publisher, resolveTarget = resolve)
        }
        if (scenario == Scenario.STOP_BEFORE) run.requestStop()
        worker.runSynchronously()
        assertTrue(writer.flush())
        assertEquals("original", Files.readString(target))
        if (scenario == Scenario.PART_APPEARED || scenario == Scenario.RESTART) {
            assertEquals("second transfer", Files.readString(part))
        }
        if (scenario == Scenario.RETRY) {
            val retry = checkNotNull(download.runtime.runState)
            assertNotSame(run, retry)
            assertTrue(retry.isRunning)
            assertEquals(54321L, download.runtime.filmSize.aktSize)
            retry.markFinished()
            assertTrue(writer.flush())
            assertTrue(selected.isSeenInHistory)
        } else if (scenario == Scenario.RENAME) {
            val replacement = checkNotNull(download.runtime.runState)
            assertNotSame(run, replacement)
            assertEquals(target.toString(), download.targetPathFileName)
            assertTrue(notifications.isEmpty())
            replacement.markFinished()
            assertTrue(writer.flush())
            assertTrue(selected.isSeenInHistory)
        } else if (scenario != Scenario.STOP_BEFORE && scenario != Scenario.STOP_IN_PROMPT) {
            assertEquals(StartStatus.ERROR, run.status)
            assertFalse(run.isRunning)
            assertNotEquals(DownloadRunState.PROGRESS_FERTIG, run.percent)
            assertEquals(listOf(MessageType.ERROR), notifications)
            assertFalse(selected.isSeenInHistory)
        } else {
            assertFalse(Files.exists(part))
            assertNull(download.runtime.runState)
            assertTrue(notifications.isEmpty())
            assertTrue(selected.isSeenInHistory)
        }
    }
}
