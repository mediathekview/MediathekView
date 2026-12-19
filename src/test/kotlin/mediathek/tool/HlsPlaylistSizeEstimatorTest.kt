package mediathek.tool

import kotlinx.coroutines.CancellationException
import kotlinx.coroutines.delay
import kotlinx.coroutines.runBlocking
import okhttp3.HttpUrl.Companion.toHttpUrl
import okhttp3.OkHttpClient
import okhttp3.Protocol
import okhttp3.Request
import okhttp3.Response
import okhttp3.ResponseBody.Companion.toResponseBody
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import java.net.InetAddress
import java.net.UnknownHostException
import java.util.concurrent.atomic.AtomicInteger
import kotlin.time.Duration.Companion.milliseconds

internal class HlsPlaylistSizeEstimatorTest {
    private val estimator = HlsPlaylistSizeEstimator(segmentParallelism = 2)

    @Test
    fun optionalAudioCancellationKeepsVideoBytesButVideoPlaylistCancellationPropagates() {
        val master = "https://example.org/master.m3u8".toHttpUrl()
        val playlist = """
            #EXTM3U
            #EXT-X-MEDIA:TYPE=AUDIO,GROUP-ID="de",NAME="Deutsch",URI="audio.m3u8"
            #EXT-X-STREAM-INF:BANDWIDTH=500000,AUDIO="de"
            video.m3u8
        """.trimIndent()
        var audioRequested = false
        fun estimate(cancelVideo: Boolean) = runBlocking {
            estimator.estimate(
                playlistUrl = master,
                textLoader = { url ->
                    when (url.encodedPath) {
                        "/master.m3u8" -> playlist
                        "/video.m3u8" -> {
                            if (cancelVideo) throw CancellationException("video")
                            mediaPlaylist("video.ts")
                        }
                        "/audio.m3u8" -> {
                            audioRequested = true
                            throw CancellationException("audio")
                        }
                        else -> error("Unexpected playlist $url")
                    }
                },
                contentLengthLoader = { 1234L },
            )
        }

        assertEquals(1234L, estimate(cancelVideo = false).totalBytes)
        assertTrue(audioRequested)
        assertThrows(CancellationException::class.java) { estimate(cancelVideo = true) }
    }

    @Test
    fun cancellationOfOneSegmentWorkerLeavesTheOtherWorkersTotal() {
        val result = runBlocking {
            estimator.estimate(
                playlistUrl = "https://example.org/video.m3u8".toHttpUrl(),
                textLoader = { mediaPlaylist("first.ts") + "\n#EXTINF:4.0,\nsecond.ts" },
                contentLengthLoader = { url ->
                    if (url.encodedPath == "/first.ts") throw CancellationException("first worker")
                    1234L
                },
            )
        }
        assertEquals(1234L, result.totalBytes)
    }

    @Test
    fun selectsLargestVariantAndReportsAllAvailableBitrates() {
        val masterUrl = "https://example.org/master.m3u8".toHttpUrl()
        val playlists = mapOf(
            masterUrl to """
                #EXTM3U
                #EXT-X-STREAM-INF:BANDWIDTH=500000,RESOLUTION=640x360,CODECS="avc1.42e01e,mp4a.40.2"
                low.m3u8
                #EXT-X-STREAM-INF:BANDWIDTH=1500000,AVERAGE-BANDWIDTH=1400000,RESOLUTION=1280x720
                https://cdn.example.org/high.m3u8
            """.trimIndent(),
            "https://cdn.example.org/high.m3u8".toHttpUrl() to """
                #EXTM3U
                #EXTINF:4.0,
                seg-1.ts
                #EXTINF:4.0,
                seg-2.ts
            """.trimIndent(),
        )
        val segmentSizes = mapOf(
            "https://cdn.example.org/seg-1.ts".toHttpUrl() to 1_000L,
            "https://cdn.example.org/seg-2.ts".toHttpUrl() to 2_000L,
        )

        (val availableVariants, val selectedVariant, val segmentCount, val totalBytes) = runBlocking {
            estimator.estimate(
                playlistUrl = masterUrl,
                textLoader = { url -> playlists.getValue(url) },
                contentLengthLoader = { url -> segmentSizes.getValue(url) },
            )
        }

        assertEquals(2, availableVariants.size)
        assertEquals(listOf(1_500_000L, 500_000L), availableVariants.map { it.bandwidth })
        assertEquals(1_500_000L, selectedVariant.bandwidth)
        assertEquals("1280x720", selectedVariant.resolution)
        assertEquals(2, segmentCount)
        assertEquals(3_000L, totalBytes)
    }

    @Test
    fun selectsRequestedHlsQualityVariant() {
        val masterUrl = "https://example.org/master.m3u8".toHttpUrl()
        val playlists = mapOf(
            masterUrl to """
                #EXTM3U
                #EXT-X-STREAM-INF:BANDWIDTH=2000000,RESOLUTION=768x432,CODECS="avc1.4d401e,mp4a.40.2"
                v432.m3u8
                #EXT-X-STREAM-INF:BANDWIDTH=4800000,RESOLUTION=1920x1080,CODECS="avc1.4d0028,mp4a.40.2"
                v1080.m3u8
                #EXT-X-STREAM-INF:BANDWIDTH=3600000,RESOLUTION=1280x720,CODECS="avc1.4d401f,mp4a.40.2"
                v720.m3u8
                #EXT-X-STREAM-INF:BANDWIDTH=1200000,RESOLUTION=640x360,CODECS="avc1.4d401e,mp4a.40.2"
                v360.m3u8
                #EXT-X-STREAM-INF:BANDWIDTH=5000000,RESOLUTION=1920x1080,CODECS="hev1.2.4.L123.B0,mp4a.40.2"
                v1080_h265.m3u8
            """.trimIndent(),
            "https://example.org/v1080.m3u8".toHttpUrl() to mediaPlaylist("high.ts"),
            "https://example.org/v720.m3u8".toHttpUrl() to mediaPlaylist("normal.ts"),
            "https://example.org/v360.m3u8".toHttpUrl() to mediaPlaylist("low.ts"),
        )
        val segmentSizes = mapOf(
            "https://example.org/high.ts".toHttpUrl() to 3_000L,
            "https://example.org/normal.ts".toHttpUrl() to 2_000L,
            "https://example.org/low.ts".toHttpUrl() to 1_000L,
        )

        fun estimate(quality: String) = runBlocking {
            estimator.estimate(
                playlistUrl = masterUrl,
                quality = quality,
                textLoader = { url -> playlists.getValue(url) },
                contentLengthLoader = { url -> segmentSizes.getValue(url) },
            )
        }

        assertEquals("1920x1080", estimate("HIGH_QUALITY").selectedVariant.resolution)
        assertEquals("1280x720", estimate("NORMAL").selectedVariant.resolution)
        assertEquals("640x360", estimate("LOW").selectedVariant.resolution)
    }

    @Test
    fun estimatesDirectMediaPlaylistWithoutVariantMetadata() {
        val mediaUrl = "https://example.org/video/chunklist.m3u8".toHttpUrl()
        val playlists = mapOf(
            mediaUrl to """
                #EXTM3U
                #EXTINF:5.0,
                media_0.ts
                #EXTINF:5.0,
                media_1.ts
            """.trimIndent(),
        )
        val segmentSizes = mapOf(
            "https://example.org/video/media_0.ts".toHttpUrl() to 123L,
            "https://example.org/video/media_1.ts".toHttpUrl() to 456L,
        )

        (val availableVariants, val selectedVariant, val segmentCount, val totalBytes) = runBlocking {
            estimator.estimate(
                playlistUrl = mediaUrl,
                textLoader = { url -> playlists.getValue(url) },
                contentLengthLoader = { url -> segmentSizes.getValue(url) },
            )
        }

        assertEquals(0, availableVariants.size)
        assertEquals(null, selectedVariant.bandwidth)
        assertEquals(2, segmentCount)
        assertEquals(579L, totalBytes)
    }

    @Test
    fun boundsConcurrentSegmentLengthLookups() {
        val mediaUrl = "https://example.org/video/chunklist.m3u8".toHttpUrl()
        val segmentCount = 10
        val playlist = buildString {
            appendLine("#EXTM3U")
            repeat(segmentCount) { index ->
                appendLine("#EXTINF:4.0,")
                appendLine("media_$index.ts")
            }
        }
        val activeLookups = AtomicInteger(0)
        val maxActiveLookups = AtomicInteger(0)
        val lookupCount = AtomicInteger(0)
        val boundedEstimator = HlsPlaylistSizeEstimator(segmentParallelism = 3)

        (val resultSegmentCount = segmentCount, val resultTotalBytes = totalBytes) = runBlocking {
            boundedEstimator.estimate(
                playlistUrl = mediaUrl,
                textLoader = { playlist },
                contentLengthLoader = {
                    val active = activeLookups.incrementAndGet()
                    maxActiveLookups.updateAndGet { current -> maxOf(current, active) }
                    lookupCount.incrementAndGet()
                    try {
                        delay(10.milliseconds)
                        100L
                    } finally {
                        activeLookups.decrementAndGet()
                    }
                },
            )
        }

        assertEquals(segmentCount, resultSegmentCount)
        assertEquals(segmentCount * 100L, resultTotalBytes)
        assertEquals(segmentCount, lookupCount.get())
        assertTrue(
            maxActiveLookups.get() <= 3,
            "segment length lookups exceeded configured parallelism: ${maxActiveLookups.get()}",
        )
    }

    @Test
    fun fallsBackToVariantBandwidthWhenSegmentLengthsAreUnavailable() {
        val masterUrl = "https://example.org/master.m3u8".toHttpUrl()
        val playlists = mapOf(
            masterUrl to """
                #EXTM3U
                #EXT-X-STREAM-INF:BANDWIDTH=800000,RESOLUTION=960x540
                stream.m3u8
            """.trimIndent(),
            "https://example.org/stream.m3u8".toHttpUrl() to """
                #EXTM3U
                #EXTINF:4.0,
                seg-1.ts
                #EXTINF:6.0,
                seg-2.ts
            """.trimIndent(),
        )

        (val segmentCount, val totalBytes) = runBlocking {
            estimator.estimate(
                playlistUrl = masterUrl,
                textLoader = { url -> playlists.getValue(url) },
                contentLengthLoader = { url ->
                    throw IllegalStateException("Missing Content-Length for segment: $url")
                },
            )
        }

        assertEquals(2, segmentCount)
        assertEquals(1_000_000L, totalBytes)
    }

    @Test
    fun sumsCmafInitializationAndByteRangeSegmentLengths() {
        val mediaUrl = "https://example.org/video/chunklist.m3u8".toHttpUrl()
        val playlists = mapOf(
            mediaUrl to """
                #EXTM3U
                #EXT-X-MAP:URI="init.mp4",BYTERANGE="1000@0"
                #EXTINF:4.0,
                #EXT-X-BYTERANGE:1200@1000
                medias/video.mp4
                #EXTINF:4.0,
                #EXT-X-BYTERANGE:1800@2200
                medias/video.mp4
                #EXTINF:4.0,
                #EXT-X-BYTERANGE:2400
                medias/video.mp4
            """.trimIndent(),
        )

        (val segmentCount, val totalBytes) = runBlocking {
            estimator.estimate(
                playlistUrl = mediaUrl,
                textLoader = { url -> playlists.getValue(url) },
                contentLengthLoader = { url -> error("byte-range segment size should not be probed for $url") },
            )
        }

        assertEquals(3, segmentCount)
        assertEquals(6_400L, totalBytes)
    }

    @Test
    fun estimatesFromVariantBandwidthWithoutSegmentProbing() {
        val masterUrl = "https://example.org/master.m3u8".toHttpUrl()
        val playlists = mapOf(
            masterUrl to """
                #EXTM3U
                #EXT-X-STREAM-INF:BANDWIDTH=800000,RESOLUTION=960x540
                stream.m3u8
            """.trimIndent(),
            "https://example.org/stream.m3u8".toHttpUrl() to """
                #EXTM3U
                #EXTINF:4.0,
                seg-1.ts
                #EXTINF:6.0,
                seg-2.ts
            """.trimIndent(),
        )

        (val segmentCount, val totalBytes) = runBlocking {
            estimator.estimate(
                playlistUrl = masterUrl,
                probeSegments = false,
                textLoader = { url -> playlists.getValue(url) },
                contentLengthLoader = { error("segment sizes should not be requested") },
            )
        }

        assertEquals(2, segmentCount)
        assertEquals(1_000_000L, totalBytes)
    }

    @Test
    fun readsTotalLengthFromContentRangeWhenProbeReturnsPartialResponse() {
        val response = Response.Builder()
            .request(Request.Builder().url("https://example.org/segment.ts").get().build())
            .protocol(Protocol.HTTP_1_1)
            .code(206)
            .message("Partial Content")
            .header("Content-Range", "bytes 0-0/12345")
            .body("x".toResponseBody())
            .build()

        response.use {
            assertEquals(12_345L, estimator.contentLengthOrRangeLength(it))
        }
    }

    @Test
    fun rejectsPrivateVariantPlaylistUrls() {
        val masterUrl = "https://example.org/master.m3u8".toHttpUrl()
        val playlists = mapOf(
            masterUrl to """
                #EXTM3U
                #EXT-X-STREAM-INF:BANDWIDTH=1500000,RESOLUTION=1280x720
                http://127.0.0.1/private.m3u8
            """.trimIndent(),
        )

        val exception = assertThrows(IllegalArgumentException::class.java) {
            runBlocking {
                estimator.estimate(
                    playlistUrl = masterUrl,
                    textLoader = { url -> playlists.getValue(url) },
                    contentLengthLoader = { error("private variant should be rejected before size lookup") },
                )
            }
        }

        assertTrue(exception.message!!.contains("HLS URL host is not allowed"))
    }

    @Test
    fun rejectsPrivateSegmentUrls() {
        val mediaUrl = "https://example.org/video/chunklist.m3u8".toHttpUrl()
        val playlists = mapOf(
            mediaUrl to """
                #EXTM3U
                #EXTINF:5.0,
                http://192.168.1.10/segment.ts
            """.trimIndent(),
        )

        val exception = assertThrows(IllegalArgumentException::class.java) {
            runBlocking {
                estimator.estimate(
                    playlistUrl = mediaUrl,
                    textLoader = { url -> playlists.getValue(url) },
                    contentLengthLoader = { error("private segment should be rejected before size lookup") },
                )
            }
        }

        assertTrue(exception.message!!.contains("HLS URL host is not allowed"))
    }

    @Test
    fun hlsSpecificClientRejectsPrivateResolvedAddresses() {
        val client = HlsEgressPolicy.clientFor(
            OkHttpClient.Builder()
                .dns { listOf(InetAddress.getByName("10.0.0.5")) }
                .build(),
        )

        val exception = assertThrows(UnknownHostException::class.java) {
            client.dns.lookup("cdn.example.org")
        }

        assertTrue(exception.message!!.contains("local or private address"))
    }

    private fun mediaPlaylist(segment: String): String = """
        #EXTM3U
        #EXTINF:4.0,
        $segment
    """.trimIndent()
}
