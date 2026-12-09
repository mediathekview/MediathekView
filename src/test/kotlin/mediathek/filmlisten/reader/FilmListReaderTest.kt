package mediathek.filmlisten.reader

import com.sun.net.httpserver.HttpExchange
import com.sun.net.httpserver.HttpServer
import mediathek.controller.SenderFilmlistLoadApprover
import mediathek.daten.DatenFilm
import mediathek.daten.ListeFilme
import mediathek.filmlisten.FilmListEtag
import mediathek.filmlisten.FilmListLoadListener
import mediathek.filmlisten.FilmListLoadProgress
import mediathek.tool.xz.NativeXzDecoder
import org.junit.jupiter.api.AfterEach
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Assumptions.assumeTrue
import org.junit.jupiter.api.BeforeEach
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.condition.EnabledOnOs
import org.junit.jupiter.api.condition.OS
import org.junit.jupiter.api.io.TempDir
import org.junit.jupiter.api.parallel.ResourceLock
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.ValueSource
import org.tukaani.xz.LZMA2Options
import org.tukaani.xz.XZOutputStream
import tools.jackson.core.JsonParser
import java.io.ByteArrayOutputStream
import java.io.IOException
import java.io.OutputStream
import java.net.InetSocketAddress
import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.nio.file.Files
import java.nio.file.Path
import java.time.Instant
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicInteger

@ResourceLock("SenderFilmlistLoadApprover")
class FilmListReaderTest {
    @TempDir
    lateinit var tempDir: Path

    private lateinit var approvedSenders: Set<String>

    @BeforeEach
    fun rememberApprovedSenders() {
        approvedSenders = SenderFilmlistLoadApprover.senderSet.toSet()
    }

    @AfterEach
    fun restoreApprovedSenders() {
        SenderFilmlistLoadApprover.senderSet.clear()
        SenderFilmlistLoadApprover.senderSet.addAll(approvedSenders)
    }

    @Test
    fun `filtered senders still update compressed theme state`() {
        approveOnly("APPROVED")
        val filmListFile = writeFilmList(
            "filtered-theme-state.json",
            filmEntry("BLOCKED", "Shared Thema", "Blocked title"),
            filmEntry("APPROVED", "", "Approved title"),
        )

        val films = ListeFilme()

        FilmListReader().readFilmListe(filmListFile.toString(), films, 0)

        assertEquals(1, films.size)
        assertEquals("APPROVED", films[0].sender)
        assertEquals("Shared Thema", films[0].thema)
    }

    @Test
    fun `compressed field state is reset for each read`() {
        approveOnly("APPROVED")
        val reader = FilmListReader()
        val firstFilms = ListeFilme()
        val secondFilms = ListeFilme()

        reader.readFilmListe(
            writeFilmList("first-read.json", filmEntry("APPROVED", "Previous Thema", "First title")).toString(),
            firstFilms,
            0,
        )
        reader.readFilmListe(
            writeFilmList("second-read.json", filmEntry("APPROVED", "", "Second title")).toString(),
            secondFilms,
            0,
        )

        assertEquals(1, secondFilms.size)
        assertEquals("", secondFilms[0].thema)
    }

    @Test
    fun `title and theme normalize typographic double quotes`() {
        approveOnly("APPROVED")
        val filmListFile = writeFilmList(
            "normalized-quotes.json",
            filmEntry("APPROVED", "„Thema“", "„Solingen, wie geht's dir?”"),
        )

        val films = ListeFilme()

        FilmListReader().readFilmListe(filmListFile.toString(), films, 0)

        assertEquals(1, films.size)
        assertEquals("\"Thema\"", films[0].thema)
        assertEquals("\"Solingen, wie geht's dir?\"", films[0].title)
    }

    @Test
    fun `progress listeners receive start and finish events until reader is closed`() {
        approveOnly("APPROVED")
        val filmListFile = writeFilmList(
            "progress-events.json",
            filmEntry("APPROVED", "Thema", "Title"),
        )
        val reader = FilmListReader()
        val firstListener = RecordingProgressListener()
        val secondListener = RecordingProgressListener()
        reader.addProgressListener(firstListener)
        reader.addProgressListener(secondListener)

        reader.readFilmListe(filmListFile.toString(), ListeFilme(), 0)
        reader.close()
        reader.readFilmListe(filmListFile.toString(), ListeFilme(), 0)

        assertEquals(listOf(filmListFile.toString()), firstListener.startedSources)
        assertEquals(listOf(filmListFile.toString()), firstListener.finishedSources)
        assertEquals(listOf(filmListFile.toString()), secondListener.startedSources)
        assertEquals(listOf(filmListFile.toString()), secondListener.finishedSources)
    }

    @Test
    fun `records removed by the date filter still set the compressed sender and theme`() {
        approveOnly("APPROVED")
        val filmList = writeFilmList(
            "date-filter.json",
            filmEntry("APPROVED", "Inherited theme", "Old title", epochSeconds = 946684800L),
            filmEntry("", "", "Recent title", epochSeconds = Instant.now().epochSecond),
        )
        val films = ListeFilme()

        FilmListReader().use { it.readFilmListe(filmList.toString(), films, 1) }

        assertEquals(listOf("Recent title"), films.map { it.title })
        assertEquals("APPROVED", films[0].sender)
        assertEquals("Inherited theme", films[0].thema)
    }

    @Test
    fun `a nested read cannot replace the outer destination or compressed fields`() {
        approveOnly("OUTER", "INNER")
        val outerFile = writeFilmList(
            "outer.json",
            filmEntry("OUTER", "Outer theme", "Outer first"),
            filmEntry("", "", "Outer second"),
        )
        val innerFile = writeFilmList("inner.json", filmEntry("INNER", "Inner theme", "Inner title"))
        val outerFilms = ListeFilme()
        val innerFilms = ListeFilme()
        val reader = object : FilmListReader() {
            override fun parseWebsiteLink(jp: JsonParser, datenFilm: DatenFilm) {
                if (datenFilm.title == "Outer first") {
                    readFilmListe(innerFile.toString(), innerFilms, 0)
                }
                super.parseWebsiteLink(jp, datenFilm)
            }
        }

        reader.use { it.readFilmListe(outerFile.toString(), outerFilms, 0) }

        assertEquals(listOf("Outer first", "Outer second"), outerFilms.map { it.title })
        assertEquals(listOf("OUTER", "OUTER"), outerFilms.map { it.sender })
        assertEquals(listOf("Outer theme", "Outer theme"), outerFilms.map { it.thema })
        assertEquals(listOf("Inner title"), innerFilms.map { it.title })
        assertEquals("Inner theme", innerFilms[0].thema)
    }

    @Test
    fun `a nested read does not leak progress into an unreadable outer source`() {
        approveOnly("APPROVED")
        val missing = tempDir.resolve("missing.json").toString()
        val inner = writeFilmList("inner.json", filmEntry("APPROVED", "Theme", "Title")).toString()
        val listener = RecordingProgressListener()
        FilmListReader().use { reader ->
            reader.addProgressListener(listener)
            reader.addProgressListener(object : FilmListLoadListener {
                override fun loadStarted(progress: FilmListLoadProgress) {
                    if (progress.senderUrl == missing) {
                        reader.readFilmListe(inner, ListeFilme(), 0)
                    }
                }
            })
            reader.readFilmListe(missing, ListeFilme(), 0)
        }

        assertEquals(mapOf(inner to 100, missing to 0), listener.finished.associate { (val senderUrl, val progress) -> senderUrl to progress })
    }

    @ParameterizedTest
    @ValueSource(strings = ["json", "xz"])
    fun `local and HTTP streams decode the same films, metadata and filtered rows`(extension: String) {
        approveOnly("APPROVED")
        val catalog = filmListPayload(
            filmEntry("BLOCKED", "Inherited theme", "Blocked title"),
            filmEntry("APPROVED", "", "Visible title"),
            filmEntry("", "", "Compressed title"),
        ).encodeToByteArray()
        val bytes = if (extension == "xz") {
            val output = ByteArrayOutputStream()
            XZOutputStream(output, LZMA2Options()).use { it.write(catalog) }
            output.toByteArray()
        } else {
            catalog
        }
        val file = Files.write(tempDir.resolve("filmlist.$extension"), bytes).toString()
        val local = ListeFilme()
        val remote = ListeFilme()
        val listener = RecordingProgressListener()
        FilmListReader(preferNativeXz = false).use { reader ->
            reader.addProgressListener(listener)
            assertNull(reader.readFilmListe(file, local, 0))
            withHttpFilmList(extension, serve = { exchange ->
                exchange.responseHeaders.set("ETag", "\"same-catalog\"")
                exchange.sendResponseHeaders(200, bytes.size.toLong())
                exchange.responseBody.write(bytes)
            }) { url ->
                assertEquals(FilmListEtag(url, "\"same-catalog\""), reader.readFilmListe(url, remote, 0))
                assertEquals(listOf(file, url), listener.startedSources)
                assertEquals(listOf(file, url), listener.finishedSources)
                assertEquals(listOf(100, 100), listener.finished.map { it.progress })
            }
        }

        val expected = listOf(
            Triple("APPROVED", "Inherited theme", "Visible title"),
            Triple("APPROVED", "Inherited theme", "Compressed title"),
        )
        assertEquals(expected, local.map { Triple(it.sender, it.thema, it.title) })
        assertEquals(expected, remote.map { Triple(it.sender, it.thema, it.title) })
        assertEquals("test-list", local.metaData.id)
        assertEquals(local.metaData.id, remote.metaData.id)
        assertEquals(local.metaData.datum, remote.metaData.datum)
    }

    @Test
    fun `a concatenated XZ catalog can be replayed locally and over HTTP without duplicate films`() {
        approveOnly("APPROVED")
        val titles = List(1_000) { "Title $it" }
        val catalog = filmListPayload(*titles.map { filmEntry("APPROVED", "Theme", it) }.toTypedArray())
            .encodeToByteArray()
        val midpoint = catalog.size / 2
        val archive = ByteArrayOutputStream().apply {
            XZOutputStream(this, LZMA2Options()).use { it.write(catalog, 0, midpoint) }
            write(ByteArray(4))
            XZOutputStream(this, LZMA2Options()).use { it.write(catalog, midpoint, catalog.size - midpoint) }
        }.toByteArray()
        val file = Files.write(tempDir.resolve("concatenated.xz"), archive)
        val requests = AtomicInteger()
        FilmListReader().use { reader ->
            val local = ListeFilme()
            reader.readFilmListe(file.toString(), local, 0)
            assertEquals(titles, local.map { it.title })

            withHttpFilmList("xz", serve = { exchange ->
                requests.incrementAndGet()
                exchange.sendResponseHeaders(200, archive.size.toLong())
                exchange.responseBody.write(archive)
            }) { url ->
                val remote = ListeFilme()
                reader.readFilmListe(url, remote, 0)
                assertEquals(titles, remote.map { it.title })
                assertEquals(local.metaData.id, remote.metaData.id)
            }
        }
        assertEquals(1, requests.get())
    }

    @ParameterizedTest
    @ValueSource(strings = ["json", "xz"])
    fun `HTTP parsing reaches the first film before the complete response is sent`(extension: String) {
        approveOnly("APPROVED")
        val firstRowParsed = CountDownLatch(1)
        val parsedBeforeEndOfResponse = AtomicBoolean()
        val firstChunk = filmListPayload(filmEntry("APPROVED", "Theme", "First")).dropLast(1) + ","
        val finalChunk = filmEntry("", "", "Second") + "}"
        val films = ListeFilme()

        val reader = object : FilmListReader(preferNativeXz = false) {
            override fun parseWebsiteLink(jp: JsonParser, datenFilm: DatenFilm) {
                if (datenFilm.title == "First") firstRowParsed.countDown()
                super.parseWebsiteLink(jp, datenFilm)
            }
        }

        reader.use {
            withHttpFilmList(extension, serve = { exchange ->
                exchange.sendResponseHeaders(200, 0)
                fun writeChunks(output: OutputStream) {
                    output.write(firstChunk.encodeToByteArray())
                    output.flush()
                    parsedBeforeEndOfResponse.set(firstRowParsed.await(5, TimeUnit.SECONDS))
                    output.write(finalChunk.encodeToByteArray())
                }
                if (extension == "xz") {
                    XZOutputStream(exchange.responseBody, LZMA2Options()).use { writeChunks(it) }
                } else {
                    writeChunks(exchange.responseBody)
                }
            }) { url ->
                reader.readFilmListe(url, films, 0)
            }
        }

        assertTrue(parsedBeforeEndOfResponse.get(), "The parser waited for the response tail before decoding the first film")
        assertEquals(listOf("First", "Second"), films.map { it.title })
    }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun `HTTP parses the first film without waiting for EOF even when Tukaani must replay a prefix`(
        rejectNative: Boolean,
    ) {
        approveOnly("APPROVED")
        val firstEntry = filmEntry("APPROVED", "Theme", "First")
        val secondEntry = filmEntry("", "", "Second")
        val prefix = if (rejectNative) {
            compress(filmListPayload(firstEntry).dropLast(1) + "," + " ".repeat(20_000)).apply {
                // Film-list Tukaani decoding ignores the payload CRC, unlike Apple's decoder.
                val footer = size - 12
                val backwardSize = ByteBuffer.wrap(this).order(ByteOrder.LITTLE_ENDIAN).getInt(footer + 4)
                val lastCheckByte = footer - (backwardSize + 1) * 4 - 1
                this[lastCheckByte] = (this[lastCheckByte].toInt() xor 1).toByte()
            }
        } else {
            compress(filmListPayload(firstEntry, secondEntry))
        }
        val tail = if (rejectNative) compress(secondEntry + "}") else ByteArray(0)
        val firstFilm = CountDownLatch(1)
        val parsedBeforeTail = AtomicBoolean()
        val films = ListeFilme()
        val requests = AtomicInteger()
        val reader = object : FilmListReader() {
            override fun parseWebsiteLink(jp: JsonParser, datenFilm: DatenFilm) {
                if (datenFilm.title == "First") firstFilm.countDown()
                super.parseWebsiteLink(jp, datenFilm)
            }
        }
        reader.use {
            withHttpFilmList("xz", serve = { exchange ->
                requests.incrementAndGet()
                exchange.sendResponseHeaders(200, 0)
                exchange.responseBody.write(prefix)
                exchange.responseBody.flush()
                parsedBeforeTail.set(firstFilm.await(5, TimeUnit.SECONDS))
                exchange.responseBody.write(tail)
            }) { url -> reader.readFilmListe(url, films, 0) }
        }
        assertTrue(parsedBeforeTail.get())
        assertEquals(listOf("First", "Second"), films.map { it.title })
        assertEquals(1, requests.get())
    }

    private fun compress(text: String): ByteArray = ByteArrayOutputStream().apply {
        XZOutputStream(this, LZMA2Options()).use { it.write(text.encodeToByteArray()) }
    }.toByteArray()

    @Test
    @EnabledOnOs(OS.MAC, OS.LINUX)
    fun `HTTP fallback replays a partially written chunk and continues on the same response`() {
        assumeTrue(NativeXzDecoder.isAvailable, "System XZ decoder is unavailable")
        approveOnly("APPROVED")
        val firstNativeRow = CountDownLatch(1)
        val firstReplayedRow = CountDownLatch(1)
        val parsedBeforeTail = AtomicBoolean()
        val partialWrite = AtomicBoolean()
        val requests = AtomicInteger()
        val first = filmListPayload(filmEntry("APPROVED", "Inherited theme", "First")).dropLast(1) +
            "," + " ".repeat(20_000)
        val second = filmEntry("", "", "Second") + ","
        val third = filmEntry("", "", "Third") + "}"
        val films = ListeFilme()

        val reader = object : FilmListReader(preferNativeXz = true, openReplayOutput = { path ->
            val file = Files.newOutputStream(path)
            object : OutputStream() {
                override fun write(value: Int) = write(byteArrayOf(value.toByte()), 0, 1)

                override fun write(bytes: ByteArray, offset: Int, length: Int) {
                    if (firstNativeRow.count == 0L && length > 1) {
                        file.write(bytes, offset, length / 2)
                        partialWrite.set(true)
                        throw IOException("Injected replay-file write failure")
                    }
                    file.write(bytes, offset, length)
                }

                override fun close() = file.close()
            }
        }) {
            override fun parseWebsiteLink(jp: JsonParser, datenFilm: DatenFilm) {
                if (datenFilm.title == "First") {
                    if (partialWrite.get()) firstReplayedRow.countDown() else firstNativeRow.countDown()
                }
                super.parseWebsiteLink(jp, datenFilm)
            }
        }

        reader.use {
            withHttpFilmList("xz", serve = { exchange ->
                requests.incrementAndGet()
                exchange.sendResponseHeaders(200, 0)
                XZOutputStream(exchange.responseBody, LZMA2Options()).use { output ->
                    output.write(first.encodeToByteArray())
                    output.flush()
                    if (!firstNativeRow.await(5, TimeUnit.SECONDS)) return@use
                    output.write(second.encodeToByteArray())
                    output.flush()
                    parsedBeforeTail.set(firstReplayedRow.await(5, TimeUnit.SECONDS))
                    output.write(third.encodeToByteArray())
                }
            }) { url -> reader.readFilmListe(url, films, 0) }
        }
        assertTrue(partialWrite.get(), "The replay write fault was not reached")
        assertTrue(parsedBeforeTail.get(), "Tukaani waited for the response tail")
        assertEquals(listOf("First", "Second", "Third"), films.map { it.title })
        assertEquals(List(3) { "Inherited theme" }, films.map { it.thema })
        assertEquals("test-list", films.metaData.id)
        assertEquals(1, requests.get())
    }

    private fun withHttpFilmList(extension: String, serve: (HttpExchange) -> Unit, read: (String) -> Unit) {
        val path = "/filmlist.$extension"
        val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
        server.createContext(path) { exchange ->
            exchange.use(serve)
        }
        server.start()
        try {
            read("http://127.0.0.1:${server.address.port}$path")
        } finally {
            server.stop(0)
        }
    }

    private fun approveOnly(vararg senders: String) {
        SenderFilmlistLoadApprover.senderSet.clear()
        SenderFilmlistLoadApprover.senderSet.addAll(senders)
    }

    private fun writeFilmList(fileName: String, vararg entries: String): Path =
        Files.writeString(tempDir.resolve(fileName), filmListPayload(*entries))

    private fun filmListPayload(vararg entries: String): String = buildString {
        append("{")
        append(""""Filmliste":["","15.05.2026, 12:00","","","test-list"],""")
        append(""""Filmliste":[""],""")
        append(entries.joinToString(","))
        append("}")
    }

    private fun filmEntry(sender: String, thema: String, title: String, epochSeconds: Long = 0): String =
        listOf(
            sender,
            thema,
            title,
            "15.05.2026",
            "12:00",
            "00:30:00",
            "",
            "Beschreibung",
            "https://example.test/$sender/$title.mp4",
            "https://example.test/$sender/$title",
            "", // subtitle
            "", // legacy RTMP
            "", // low quality URL
            "",
            "", // high quality URL
            "",
            epochSeconds.toString(),
            "", // history URL
            "", // geo
            "false",
        ).joinToString(prefix = "\"X\":[", postfix = "]") { "\"${it.escapeJson()}\"" }

    private fun String.escapeJson(): String =
        replace("\\", "\\\\")
            .replace("\"", "\\\"")

    private class RecordingProgressListener : FilmListLoadListener {
        val startedSources = mutableListOf<String>()
        val finished = mutableListOf<FilmListLoadProgress>()
        val finishedSources: List<String> get() = finished.map { it.senderUrl }

        override fun loadStarted(progress: FilmListLoadProgress) {
            startedSources += progress.senderUrl
        }

        override fun loadFinished(progress: FilmListLoadProgress) {
            finished += progress
        }
    }
}
