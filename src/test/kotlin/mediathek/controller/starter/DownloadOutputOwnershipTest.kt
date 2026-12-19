package mediathek.controller.starter

import com.sun.net.httpserver.HttpServer
import java.io.IOException
import java.net.InetSocketAddress
import java.nio.channels.FileChannel
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardOpenOption
import java.time.LocalDateTime
import java.util.concurrent.CountDownLatch
import java.util.concurrent.FutureTask
import java.util.concurrent.TimeUnit
import kotlinx.coroutines.runBlocking
import mediathek.config.CommandLineOptions
import mediathek.controller.history.FilmSeenHistoryController
import mediathek.daten.DatenDownload
import mediathek.daten.DownloadType
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.CsvSource
import org.junit.jupiter.params.provider.ValueSource
import org.mockito.Mockito
import picocli.CommandLine

internal class DownloadOutputOwnershipTest : DownloadFilmFixture() {
    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun invalidFilmIsRejectedBeforeReplacingApprovedTarget(lowProgress: Boolean) = withBlockingQueuedFilm { item, _ ->
        val original = Files.write(Path.of(item.targetPathFileName), ByteArray(400000) { 17 })
        val run = checkNotNull(item.runtime.runState)
        val target = DirectDownloadTarget.Ready(original.toFile())
        DirectDownloadOutput(target, run).use { output ->
            val size = if (lowProgress) 400000 else 20
            if (lowProgress) run.updateProgress(500)
            output.open(0).use { it.write(ByteArray(size)) }
            assertThrows(IOException::class.java) { output.publish(size.toLong()) }
            assertEquals(size.toLong(), target.partFile.length())
        }
        assertArrayEquals(ByteArray(400000) { 17 }, Files.readAllBytes(original))
    }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun directAndFfmpegExcludeEachOther(directFirst: Boolean) = withBlockingQueuedFilm { item, _ ->
        val file = dir.resolve("shared.mp4").toFile()
        item.targetPathFileName = file.path
        item.programInvocationArray = "ffmpeg<>-i<>${item.downloadUrl}<>-c<>copy<>-bsf:a<>aac_adtstoasc<>${file.path}"
        val ffmpeg = checkNotNull(FfmpegMp4Output.forDownload(item, DownloadRunState()))
        val direct = DirectDownloadOutput(DirectDownloadTarget.Ready(file), checkNotNull(item.runtime.runState))
        try {
            if (directFirst) {
                direct.open(0).use { it.write("direct".toByteArray()) }
                assertThrows(IOException::class.java) { ffmpeg.prepareAttempt(null) }
            } else {
                assertNotNull(ffmpeg.prepareAttempt(null))
                assertThrows(IOException::class.java) { direct.open(0) }
                assertFalse(ffmpeg.partFile.exists())
            }
        } finally {
            direct.close()
            ffmpeg.releaseAfter(null)
        }
        // Windows blocks a second reader until DirectDownloadOutput releases its file lock.
        if (directFirst) assertEquals("direct", ffmpeg.partFile.readText())
    }

    @ParameterizedTest
    @CsvSource("movie,movie", "movie,Movie", "Straße,STRAẞE", "İ,i\u0307", "ı,I")
    // The runBlocking fixture checks files synchronously between test steps.
    @Suppress("BlockingMethodInNonBlockingContext")
    fun resumeOwnsPartEvenBeforeFirstResponse(name: String, alias: String) = withQueuedFilm { item, _ ->
        val file = Files.writeString(dir.resolve("$name.mp4"), "legacy")
        item.targetPathFileName = file.toString()
        val run = checkNotNull(item.runtime.runState)
        val ready = resolveDirectDownloadTarget(item, { null }, cliMode = true) as DirectDownloadTarget.Ready
        val other = dir.resolve("$alias.mp4")
        val second = DatenDownload().apply {
            downloadUrl = item.downloadUrl
            targetPathFileName = other.toString()
            programInvocationArray = "ffmpeg<>-i<>$downloadUrl<>-c<>copy<>-bsf:a<>aac_adtstoasc<>$other"
        }
        val ffmpeg = checkNotNull(FfmpegMp4Output.forDownload(second, DownloadRunState()))
        DirectDownloadOutput(ready, run).use { output ->
            try {
                if (ffmpeg.partFile.exists()) {
                    assertThrows(IOException::class.java) { ffmpeg.prepareAttempt(null) }
                } else {
                    assertNotEquals(name, alias)
                    assertNotNull(ffmpeg.prepareAttempt(null))
                }
                assertEquals("legacy", ready.partFile.readText())
                output.open(ready.resumeOffset).use { it.write(1) }
                run.requestStop()
            } finally {
                ffmpeg.releaseAfter(null)
            }
        }
        val next = DownloadReservation(file.toFile(), DownloadRunState())
        assertTrue(next.acquire())
        next.releaseAfter(null)
    }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun finalAndPartNamesConflictInEitherOrder(reverse: Boolean) = withBlockingQueuedFilm { item, _ ->
        val file = Path.of(item.targetPathFileName)
        val part = Path.of("$file.part")
        val run = checkNotNull(item.runtime.runState)
        val first = if (reverse) part else file
        val second = if (reverse) file else part
        val ready = DirectDownloadTarget.Ready(first.toFile())
        DirectDownloadOutput(ready, run).use { output ->
            output.open(0).use { it.write(ByteArray(400000)) }
            val other = DatenDownload().apply {
                targetPath = dir.toString()
                targetPathFileName = second.toString()
                runtime.startRun()
            }
            assertThrows(IOException::class.java) {
                runBlocking { resolveDirectDownloadTarget(other, { null }, cliMode = true) }
            }
            assertEquals(400000L, ready.partFile.length())
            output.publish(400000)
        }
        run.markFinished()
        assertEquals(400000L, Files.size(first))
    }

    @Test
    fun directOutputExcludesCompetingReservationThroughMetadata() = withBlockingQueuedFilm { item, _ ->
        val target = dir.resolve("download.mp4").toFile()
        item.title = "Tagged"
        item.isMp4Metadata = true
        item.targetPathFileName = target.path
        val run = checkNotNull(item.runtime.runState)
        run.markRunning()
        run.startTime = LocalDateTime.now()
        val next = DownloadReservation(target, DownloadRunState())
        var called = false
        DirectDownloadOutput(DirectDownloadTarget.Ready(target), run).use { output ->
            output.open(0).use { it.write(ByteArray(400000)) }
            val published = output.publish(400000)
            run.markFinished()
            DownloadCompletionHandler.finalizeDownload(item, run, HttpDownloadState.DOWNLOAD, {}, publishedTarget = published) { _, owns ->
                called = true
                assertTrue(owns())
                assertThrows(IOException::class.java) { next.acquire() }
            }
        }
        assertTrue(called)
        assertTrue(next.acquire())
        next.releaseAfter(null)
        assertEquals(0, run.outputReservations.get())
    }

    @ParameterizedTest
    @ValueSource(strings = ["short", "success", "cancel", "short416", "success416"])
    fun rangeFallbackPreservesOriginalUntilCommit(mode: String) = withBlockingQueuedFilm { item, _ ->
        val target = Path.of(item.targetPathFileName)
        val original = ByteArray(450000) { 17 }
        val part = Files.write(Path.of("$target.part"), original)
        val run = checkNotNull(item.runtime.runState)
        run.startTime = LocalDateTime.now()
        val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
        val cli = CommandLine(CommandLineOptions)
        val fallback = CountDownLatch(1)
        try {
            cli.parseArgs("--download-quit")
            server.createContext("/") { exchange ->
                exchange.use {
                    when {
                        it.requestMethod == "HEAD" && mode.endsWith("416") -> it.sendResponseHeaders(405, -1)
                        it.requestMethod == "HEAD" -> {
                            it.responseHeaders.set("Content-Length", "400000")
                            it.sendResponseHeaders(200, -1)
                        }
                        it.requestHeaders.containsKey("Range") -> {
                            it.responseHeaders.set("Content-Range", "bytes */400000")
                            it.sendResponseHeaders(416, -1)
                        }
                        else -> {
                            fallback.countDown()
                            it.sendResponseHeaders(200, 0)
                            it.responseBody.write(ByteArray(if (mode.startsWith("success")) 400000 else 300000))
                            if (mode == "cancel") run.requestStop()
                        }
                    }
                }
            }
            server.start()
            item.downloadUrl = "http://127.0.0.1:${server.address.port}/"
            DirectHttpDownload({ error("Unexpected subscription") }, item, {}).runSynchronously()
            assertEquals(0L, fallback.count)
            assertTrue(FilmSeenHistoryController.writer.flush())
            assertEquals(!mode.startsWith("short"), checkNotNull(item.film).isSeenInHistory)
            if (mode.startsWith("success")) {
                assertTrue(run.isFinished)
                assertEquals(400000L, Files.size(target))
                assertFalse(Files.exists(part))
            } else {
                assertArrayEquals(original, Files.readAllBytes(part))
                assertFalse(Files.exists(target))
            }
            assertEquals(1L, Files.list(dir).use { it.count() })
        } finally {
            cli.parseArgs()
            server.stop(0)
        }
    }

    @ParameterizedTest
    @ValueSource(strings = ["normal", "long", "longFailure", "failure", "cancel"])
    fun publishedFileIsIndependentOfInheritedDescriptor(mode: String) = withQueuedFilm(DownloadType.PROGRAM) { item, _ ->
        val target = if (!mode.startsWith("long")) dir.resolve("short.avi") else dir.resolve("a".repeat(248) + ".avi")
        item.targetPathFileName = target.toString()
        item.programInvocationArray = "custom<>$target"
        val run = checkNotNull(item.runtime.runState)
        run.startTime = LocalDateTime.now()
        val failed = mode in setOf("longFailure", "failure", "cancel")
        var child: FileChannel? = null
        // The callback opens the handle inside the try block, after use would capture null.
        @Suppress("ConvertTryFinallyToUseCall")
        try {
            Mockito.mockConstruction(RuntimeExec::class.java) { runtime, context ->
                val path = Path.of((context.arguments()[4] as List<*>).last() as String)
                val process = Mockito.mock(Process::class.java)
                Mockito.`when`(process.exitValue()).thenReturn(if (failed) 1 else 0)
                Mockito.`when`(runtime.exec(true)).thenAnswer {
                    Files.write(path, ByteArray(400000))
                    child = FileChannel.open(path, StandardOpenOption.APPEND)
                    if (mode == "cancel") run.requestStop()
                    process
                }
            }.use {
                ExternalProgramDownload({ error("Unexpected subscription") }, item, {}).runSynchronously()
                assertEquals(1, it.constructed().size)
            }
            assertEquals(!failed, run.isFinished)
            assertEquals(5, checkNotNull(child).write(java.nio.ByteBuffer.wrap(ByteArray(5))))
            if (failed) {
                val recovery = Files.list(dir).use { it.toList().single() }
                assertTrue(recovery.fileName.toString().endsWith(".partial"))
                assertEquals(400000L, Files.size(recovery))
            } else {
                assertEquals(400000L, Files.size(target))
            }
            assertTrue(FilmSeenHistoryController.writer.flush())
            assertEquals(!failed || mode == "cancel", checkNotNull(item.film).isSeenInHistory)
        } finally {
            child?.close()
        }
    }

    @Test
    fun terminalErrorCannotBypassPendingFileRecovery() = withQueuedFilm(DownloadType.PROGRAM) { item, data ->
        val file = Path.of(item.targetPathFileName)
        item.programInvocationArray = "custom<>$file"
        val run = checkNotNull(item.runtime.runState)
        run.startTime = LocalDateTime.now()
        val notified = CountDownLatch(1)
        val release = CountDownLatch(1)
        val worker = ExternalProgramDownload({ error("Unexpected subscription") }, item, {
            notified.countDown()
            check(release.await(10, TimeUnit.SECONDS))
        })
        val task = FutureTask {
            Mockito.mockConstruction(RuntimeExec::class.java) { runtime, context ->
                val output = Path.of((context.arguments()[4] as List<*>).last() as String)
                val process = Mockito.mock(Process::class.java)
                Mockito.`when`(process.exitValue()).thenReturn(1)
                Mockito.`when`(runtime.exec(true)).thenAnswer {
                    Files.write(output, ByteArray(400000))
                    process
                }
            }.use { worker.runSynchronously() }
        }
        val thread = Thread.ofPlatform().start(task)
        data.downloads.trackWorker(thread, run)
        val pending = try {
            assertTrue(notified.await(5, TimeUnit.SECONDS))
            assertEquals(1, data.downloads.finishCliBatchIfIdle(listOf(item)))
            data.downloads.cleanupFinishedDownloads()
            data.downloads.shutdown()
            data.downloads.requestStopForShutdown()
            data.downloads.pendingFinalizations().also { assertFalse(it.isDone) }
        } finally {
            release.countDown()
        }
        pending.get(5, TimeUnit.SECONDS)
        task.get(5, TimeUnit.SECONDS)
        assertEquals(400000L, Files.size(Path.of("$file.partial")))
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertFalse(checkNotNull(item.film).isSeenInHistory)
    }

    @Test
    fun publicationRechecksAfterWaitingForRunMonitor() = withBlockingQueuedFilm { item, _ ->
        val file = Files.writeString(Path.of(item.targetPathFileName), "approved")
        val run = checkNotNull(item.runtime.runState)
        val target = DirectDownloadTarget.Ready(file.toFile())
        DirectDownloadOutput(target, run).use { output ->
            output.open(0).use { it.write(ByteArray(400000)) }
            val attempt = FutureTask { runCatching { output.publish(400000) }.exceptionOrNull() }
            synchronized(run) {
                val worker = Thread.ofPlatform().start(attempt)
                val limit = System.nanoTime() + TimeUnit.SECONDS.toNanos(5)
                while (worker.state != Thread.State.BLOCKED && !attempt.isDone && System.nanoTime() < limit) {
                    Thread.onSpinWait()
                }
                assertEquals(Thread.State.BLOCKED, worker.state)
                Files.move(file, dir.resolve("saved.avi"))
                Files.writeString(file, "replacement")
            }
            assertInstanceOf(IOException::class.java, attempt.get(5, TimeUnit.SECONDS))
            assertEquals("replacement", Files.readString(file))
            assertEquals(400000L, target.partFile.length())
        }
    }

    @Test
    fun approvedRestartReplacesOnlyTheVerifiedFile() = withBlockingQueuedFilm { item, _ ->
        val file = Files.writeString(Path.of(item.targetPathFileName), "approved")
        val target = DirectDownloadTarget.Ready(file.toFile())
        DirectDownloadOutput(target, checkNotNull(item.runtime.runState)).use { output ->
            output.open(0).use { it.write(ByteArray(400000)) }
            assertTrue(output.publish(400000).matches())
        }
        assertEquals(400000L, Files.size(file))
        assertEquals(1L, Files.list(dir).use { it.count() })
    }
}
