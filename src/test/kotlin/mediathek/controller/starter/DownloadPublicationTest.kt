package mediathek.controller.starter

import com.sun.net.httpserver.HttpServer
import java.io.IOException
import java.net.InetSocketAddress
import java.nio.channels.FileChannel
import java.nio.file.Files
import java.nio.file.StandardOpenOption
import java.time.LocalDateTime
import java.util.UUID
import java.util.concurrent.CountDownLatch
import java.util.concurrent.FutureTask
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger
import kotlin.time.Duration.Companion.seconds
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.coroutineScope
import kotlinx.coroutines.withTimeout
import kotlinx.coroutines.withContext
import mediathek.config.Daten
import mediathek.daten.DatenDownload
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.ValueSource
import org.mockito.Mockito

internal class DownloadPublicationTest : DownloadFilmFixture() {
    @Test
    fun metadataSnapshotCannotBeChangedByInheritedHandle() = withPublishedFilm { item, _, published ->
        var handle: FileChannel? = null
        // The callback opens the handle inside the try block, after use would capture null.
        @Suppress("ConvertTryFinallyToUseCall")
        try {
            val written = Mp4Metadata.writeCheckedTags(item, dir.resolve("ffmpeg"), published::matches, { _, _, temporary, _ ->
                Files.write(temporary, taggedMp4())
                handle = FileChannel.open(temporary, StandardOpenOption.APPEND)
                true
            }, published) { listOf(videoReport) }
            assertTrue(written)
            assertTrue(published.matches())
            assertEquals(4, checkNotNull(handle).write(java.nio.ByteBuffer.wrap(ByteArray(4))))
            assertArrayEquals(taggedMp4(), published.file.readBytes())
        } finally {
            handle?.close()
        }
        assertEquals(1L, Files.list(dir).use { it.count() })
    }

    private val videoReport = "codec_name=h264|codec_type=video|duration=2.0|nb_frames=50|nb_read_packets=50"

    private val audioReport = "codec_name=aac|codec_type=audio|duration=2.0|nb_frames=94|nb_read_packets=94"

    @ParameterizedTest
    @ValueSource(strings = ["empty", "lostAudio", "changedCodec", "unavailable", "reordered", "short", "frames", "packets", "unknown"])
    fun remuxMustPreserveEveryStream(mode: String) = withPublishedFilm { item, _, published ->
        val original = listOf(videoReport, audioReport, audioReport)
        val before = published.file.readBytes()
        val written = Mp4Metadata.writeCheckedTags(item, dir.resolve("ffmpeg"), published::matches, { _, _, temporary, _ ->
            Files.write(temporary, taggedMp4())
            true
        }) { path ->
            if (path == published.file.toPath()) original else when (mode) {
                "empty" -> emptyList()
                "lostAudio" -> original.dropLast(1)
                "changedCodec" -> listOf(videoReport.replace("h264", "hevc"), audioReport, audioReport)
                "short" -> original.map { it.replace("duration=2.0", "duration=0.04") }
                "frames" -> original.map { it.replace("nb_frames=50", "nb_frames=1") }
                "packets" -> original.map { it.replace("nb_read_packets=94", "nb_read_packets=1") }
                "unknown" -> original.map { it.replace("nb_read_packets=50", "nb_read_packets=N/A") }
                "unavailable" -> throw IOException("probe unavailable")
                else -> original.reversed()
            }
        }
        assertEquals(mode == "reordered", written)
        assertArrayEquals(if (written) taggedMp4() else before, published.file.readBytes())
        assertEquals(1L, Files.list(dir).use { it.count() })
    }

    private fun taggedMp4(): ByteArray = java.nio.ByteBuffer.allocate(41)
        .putInt(16).put("ftypisom0000".toByteArray())
        .putInt(16).put("moov".toByteArray()).putInt(8).put("free".toByteArray())
        .putInt(9).put("mdat".toByteArray()).put(1).array()

    @Test
    fun successfulExitWithBrokenRemuxPreservesMovie() = withPublishedFilm { item, _, published ->
        for (bytes in listOf("other".toByteArray(), taggedMp4().dropLast(1).toByteArray())) {
            assertFalse(Mp4Metadata.writeDefaultTags(item, dir.resolve("ffmpeg")) { _, _, temporary, _ ->
                Files.write(temporary, bytes)
                true
            })
            assertEquals(400000L, published.file.length())
            assertEquals(1L, Files.list(dir).use { it.count() })
        }
    }

    @ParameterizedTest
    @ValueSource(strings = ["success", "replaced", "cancelled"])
    fun shutdownDrainsMetadataAndRemovesTemporaryOutput(outcome: String) = withPublishedFilm { item, run, published ->
        val data = Daten()
        data.downloads.addDownload(item)
        val entered = CountDownLatch(1)
        val release = CountDownLatch(1)
        val task = FutureTask {
            DownloadCompletionHandler.finalizeDownload(
                item, run, HttpDownloadState.DOWNLOAD, {}, publishedTarget = published,
            ) { download, owns ->
                val written = Mp4Metadata.writeCheckedTags(download, dir.resolve("ffmpeg"), owns, { _, _, temporary, _ ->
                    Files.write(temporary, taggedMp4())
                    entered.countDown()
                    check(release.await(10, TimeUnit.SECONDS))
                    true
                }) { listOf(videoReport) }
                assertEquals(outcome == "success", written)
            }
        }
        val worker = Thread.ofPlatform().start(task)
        data.downloads.trackWorker(worker, run)
        val drain = try {
            assertWorkerEntered(entered)
            data.downloads.cleanupFinishedDownloads()
            when (outcome) {
                "replaced" -> Files.writeString(published.file.toPath(), "replacement")
                "cancelled" -> run.requestStop()
            }
            data.downloads.shutdown()
            data.downloads.requestStopForShutdown()
            assertTrue(run.shuttingDown)
            data.downloads.pendingFinalizations().also { assertFalse(it.isDone) }
        } finally {
            release.countDown()
        }
        task.get(5, TimeUnit.SECONDS)
        drain.get(5, TimeUnit.SECONDS)
        when (outcome) {
            "cancelled" -> assertEquals(400000L, published.file.length())
            "replaced" -> assertEquals("replacement", published.file.readText())
            else -> assertArrayEquals(taggedMp4(), published.file.readBytes())
        }
        assertEquals(1L, Files.list(dir).use { it.count() })
    }

    @ParameterizedTest
    @ValueSource(strings = ["queued", "downloading", "current", "reserved", "released", "failed", "replacedMovie", "deletedMovie", "shutdownQueued", "shutdownActive"])
    // The runBlocking fixture checks files synchronously between test steps.
    @Suppress("BlockingMethodInNonBlockingContext")
    fun subtitlePublicationBelongsToOriginalRun(mode: String) = withQueuedFilm { item, data ->
        val movie = publishMovie(item)
        val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
        val requests = AtomicInteger()
        val release = CountDownLatch(1)
        val entered = CountDownLatch(1)
        val run = checkNotNull(item.runtime.runState)
        run.markRunning()
        val original = Files.writeString(dir.resolve("existing.vtt"), "untouched")
        try {
            server.createContext("/") { exchange ->
                exchange.use {
                    requests.incrementAndGet()
                    entered.countDown()
                    check(release.await(10, TimeUnit.SECONDS))
                    val bytes = "WEBVTT\n\n00:00:01.000 --> 00:00:03.000\nline\n\n".toByteArray()
                    it.sendResponseHeaders(200, bytes.size.toLong())
                    it.responseBody.write(bytes)
                }
            }
            server.start()
            item.isSubtitle = true
            item.subtitleUrl = "http://127.0.0.1:${server.address.port}/file.vtt"
            coroutineScope {
                val jobs = DirectDownloadAncillaryFiles.start(this, item, run, org.apache.logging.log4j.LogManager.getLogger())
                if (mode in setOf("downloading", "shutdownActive", "reserved", "released", "failed", "replacedMovie", "deletedMovie")) {
                    withContext(Dispatchers.IO) { assertWorkerEntered(entered) }
                }
                if (mode == "current" || mode == "reserved" || mode == "released") run.markFinished()
                if (mode == "failed") {
                    run.markError()
                } else if (mode == "replacedMovie" || mode == "deletedMovie") {
                    run.markFinished()
                    if (mode == "deletedMovie") data.downloads.deleteDownloads(listOf(item))
                    Files.delete(movie.file.toPath())
                    if (mode == "replacedMovie") Files.writeString(movie.file.toPath(), "another transfer")
                } else if (mode == "released") {
                    val owner = DownloadReservation(original.toFile(), DownloadRunState())
                    assertTrue(owner.acquire())
                    try {
                        Files.writeString(original, "independent transfer")
                    } finally {
                        owner.releaseAfter(null)
                    }
                } else if (mode.startsWith("shutdown")) {
                    run.markFinished()
                    data.downloads.shutdown()
                    data.downloads.requestStopForShutdown()
                    assertTrue(run.shuttingDown)
                    assertFalse(run.stoppen)
                    withTimeout(5.seconds) { jobs.await(movie) }
                } else if (mode == "reserved") {
                    val owner = DownloadReservation(original.toFile(), DownloadRunState())
                    assertTrue(owner.acquire())
                    try {
                        release.countDown()
                        jobs.await(movie)
                    } finally {
                        owner.releaseAfter(null)
                    }
                } else if (mode != "current") {
                    data.downloads.cancelCaptured(listOf(DownloadRunSelection(item, checkNotNull(item.runtime.runState))))
                    item.targetPathFileName = dir.resolve("replacement.mp4").toString()
                    DownloadStartActions.start(item)
                }
                release.countDown()
                jobs.await(movie)
            }
            assertEquals(if (mode == "queued" || mode == "shutdownQueued") 0 else 1, requests.get())
            if (mode == "current") {
                assertTrue(Files.readString(original).contains("WEBVTT"))
            } else if (mode == "released") {
                assertEquals("independent transfer", Files.readString(original))
            } else {
                assertEquals("untouched", Files.readString(original))
                if (mode != "reserved") assertEquals(1L, Files.list(dir).use { files -> files.filter { it != movie.file.toPath() }.count() })
            }
        } finally {
            release.countDown()
            server.stop(0)
        }
    }

    @ParameterizedTest
    @ValueSource(strings = ["timeout", "shutdown", "cancel", "lost"])
    fun stalledMetadataProcessCannotBlockCleanup(mode: String) = withPublishedFilm { item, run, published ->
        val process = Mockito.mock(Process::class.java)
        Mockito.`when`(process.isAlive).thenReturn(true)
        Mockito.`when`(process.waitFor(2, TimeUnit.SECONDS)).thenReturn(true)
        var elapsed = 0L
        var owns = true
        Mockito.`when`(process.waitFor(200, TimeUnit.MILLISECONDS)).thenAnswer {
            check(elapsed == 0L)
            when (mode) {
                "cancel" -> run.requestStop()
                "lost" -> owns = false
            }
            elapsed = TimeUnit.SECONDS.toNanos(if (mode == "timeout") 600 else 5)
            false
        }
        if (mode == "shutdown") run.beginShutdown()
        assertFalse(Mp4Metadata.writeDefaultTags(item, dir.resolve("ffmpeg"), published::matches) { _, _, temporary, _ ->
            Files.writeString(temporary, "incomplete")
            Mp4Metadata.awaitRemux(process, { owns }, run) { elapsed }
        })
        Mockito.verify(process).destroyForcibly()
        Mockito.verify(process).waitFor(2, TimeUnit.SECONDS)
        assertTrue(published.matches())
        assertEquals(1L, Files.list(dir).use { it.count() })
    }

    @ParameterizedTest
    @ValueSource(strings = ["current", "cancel", "reserved", "shutdown", "replacedMovie"])
    // The runBlocking fixture checks files synchronously between test steps.
    @Suppress("BlockingMethodInNonBlockingContext")
    fun infoFileRechecksOwnershipAfterSizeLookup(mode: String) = withQueuedFilm { item, data ->
        val movie = publishMovie(item)
        val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
        val entered = CountDownLatch(1)
        val release = CountDownLatch(1)
        val run = checkNotNull(item.runtime.runState)
        run.markRunning()
        val info = Files.writeString(dir.resolve("existing.txt"), "untouched")
        val owner = DownloadReservation(info.toFile(), DownloadRunState())
        try {
            server.createContext("/") { exchange ->
                exchange.use {
                    entered.countDown()
                    check(release.await(10, TimeUnit.SECONDS))
                    it.responseHeaders.set("Content-Length", "400000")
                    it.sendResponseHeaders(200, -1)
                }
            }
            server.start()
            item.isInfoFile = true
            item.downloadUrl = "http://127.0.0.1:${server.address.port}/${UUID.randomUUID()}.mp4"
            coroutineScope {
                val jobs = DirectDownloadAncillaryFiles.start(this, item, run, org.apache.logging.log4j.LogManager.getLogger())
                try {
                    assertWorkerEntered(entered)
                    if (mode == "current" || mode == "reserved") run.markFinished()
                    if (mode == "replacedMovie") {
                        run.markFinished()
                        Files.writeString(movie.file.toPath(), "new owner")
                    }
                    if (mode == "reserved") assertTrue(owner.acquire())
                    if (mode == "shutdown") {
                        run.markFinished()
                        data.downloads.shutdown()
                        data.downloads.requestStopForShutdown()
                        withTimeout(5.seconds) { jobs.await(movie) }
                    }
                    if (mode == "cancel") {
                        data.downloads.cancelCaptured(listOf(DownloadRunSelection(item, checkNotNull(item.runtime.runState))))
                        item.targetPathFileName = dir.resolve("replacement.mp4").toString()
                        DownloadStartActions.start(item)
                    }
                } finally {
                    release.countDown()
                }
                jobs.await(movie)
            }
            assertEquals(mode != "current", Files.readString(info) == "untouched")
        } finally {
            owner.releaseAfter(null)
            release.countDown()
            server.stop(0)
        }
        assertEquals(1L, Files.list(dir).use { files -> files.filter { it != movie.file.toPath() }.count() })
    }

    private fun withPublishedFilm(test: (DatenDownload, DownloadRunState, PublishedDownload) -> Unit) = withBlockingDownloadFilm { selected ->
        val target = dir.resolve("published.mp4")
        val download = DatenDownload().apply {
            this.film = selected
            title = "Published"
            targetPathFileName = target.toString()
            isMp4Metadata = true
        }
        DownloadStartActions.start(download)
        val start = checkNotNull(download.runtime.runState)
        start.startTime = LocalDateTime.now()
        start.markRunning()
        val published = DirectDownloadOutput(DirectDownloadTarget.Ready(target.toFile()), start).use { output ->
            output.open(0).use { it.write(ByteArray(400000)) }
            output.publish(400000)
        }
        start.markFinished()
        test(download, start, published)
    }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun lateCleanupPreservesReplacementEvenWithoutNewRun(restart: Boolean) = withPublishedFilm { download, old, published ->
        if (restart) DownloadStartActions.start(download)
        val target = published.file.toPath()
        Files.move(target, dir.resolve("original.mp4"))
        Files.writeString(target, "new file")
        DownloadCompletionHandler.finalizeDownload(
            download, old, HttpDownloadState.DOWNLOAD, {}, publishedTarget = published,
        )
        assertEquals("new file", Files.readString(target))
        if (restart) {
            val current = checkNotNull(download.runtime.runState)
            assertNotSame(old, current)
            current.requestStop()
        }
    }

    @Test
    fun metadataCannotReplaceNewFileAfterRemux() = withPublishedFilm { download, _, published ->
        val target = published.file.toPath()
        val written = Mp4Metadata.writeDefaultTags(
            download, dir.resolve("ffmpeg"), ownsFile = published::matches,
        ) { _, _, temporary, _ ->
            Files.write(temporary, taggedMp4())
            Files.move(target, dir.resolve("original.mp4"))
            Files.writeString(target, "replacement")
            true
        }
        assertFalse(written)
        assertEquals("replacement", Files.readString(target))
        assertEquals(2L, Files.list(dir).use { it.count() })
    }
}
