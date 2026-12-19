package mediathek.filmlisten

import com.sun.net.httpserver.HttpServer
import kotlinx.coroutines.delay
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withTimeout
import mediathek.config.StandardLocations
import mediathek.controller.SenderFilmlistLoadApprover
import mediathek.daten.ListeFilme
import mediathek.daten.abo.AboServices
import mediathek.daten.blacklist.BlacklistServices
import mediathek.filmlisten.reader.FilmListReader
import mediathek.tool.MessageBus
import org.junit.jupiter.api.AfterEach
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.BeforeEach
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.io.TempDir
import org.junit.jupiter.api.parallel.ResourceLock
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.EnumSource
import org.tukaani.xz.LZMA2Options
import org.tukaani.xz.XZOutputStream
import java.io.ByteArrayOutputStream
import java.net.InetSocketAddress
import java.nio.file.Files
import java.nio.file.Path
import java.time.LocalDate
import java.time.format.DateTimeFormatter
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicBoolean
import kotlin.time.Duration.Companion.milliseconds
import kotlin.time.Duration.Companion.seconds

@ResourceLock("SenderFilmlistLoadApprover")
class FilmListLoadCoordinatorTest {
    @TempDir
    lateinit var tempDir: Path

    private var previousPortableBaseDirectory: String? = null
    private lateinit var approvedSenders: Set<String>

    @BeforeEach
    fun setUp() {
        previousPortableBaseDirectory = StandardLocations.portableBaseDirectory
        StandardLocations.portableBaseDirectory = tempDir.toString()
        approvedSenders = SenderFilmlistLoadApprover.senderSet.toSet()
        SenderFilmlistLoadApprover.senderSet.clear()
        SenderFilmlistLoadApprover.senderSet.add("APPROVED")
    }

    @AfterEach
    fun tearDown() {
        StandardLocations.portableBaseDirectory = previousPortableBaseDirectory
        SenderFilmlistLoadApprover.senderSet.clear()
        SenderFilmlistLoadApprover.senderSet.addAll(approvedSenders)
    }

    @ParameterizedTest
    @EnumSource(FilmListDownloadType::class)
    // The runBlocking fixture checks files synchronously between test steps.
    @Suppress("BlockingMethodInNonBlockingContext")
    fun `interrupted download can be retried and publishes its ETag only on save`(type: FilmListDownloadType) = runBlocking {
        val date = if (type == FilmListDownloadType.DIFF_ONLY) {
            LocalDate.now().atTime(12, 0).format(DateTimeFormatter.ofPattern("dd.MM.yyyy, HH:mm"))
        } else {
            "15.05.2026, 12:00"
        }
        val savedPath = Path.of(StandardLocations.getFilmlistFilePathString())
        val expectedCatalog = filmListPayload(date, filmEntry("Old title"))
        Files.writeString(savedPath, expectedCatalog)

        fun assertCatalogUnchanged(actual: String) = assertEquals(expectedCatalog, actual)

        val filmCatalog = FilmCatalog()
        FilmListReader().use { assertNull(it.readFilmListe(savedPath.toString(), filmCatalog.allFilms, 0)) }

        val archive = ByteArrayOutputStream().also { bytes ->
            XZOutputStream(bytes, LZMA2Options()).use {
                it.write(filmListPayload(date, filmEntry()).encodeToByteArray())
            }
        }.toByteArray()
        val interrupted = AtomicBoolean(true)
        val gets = ConcurrentLinkedQueue<FilmListDownloadType>()
        val headEtags = ConcurrentLinkedQueue<String>()
        val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
        val oldEtag = "\"old\""
        val newEtag = "\"new\""
        try {
            fun path(downloadType: FilmListDownloadType) = "/${downloadType.name}.xz"
            fun url(downloadType: FilmListDownloadType) = "http://127.0.0.1:${server.address.port}${path(downloadType)}"
            for (downloadType in FilmListDownloadType.entries) {
                server.createContext(path(downloadType)) { exchange ->
                    exchange.use {
                        exchange.responseHeaders.set("ETag", newEtag)
                        if (exchange.requestMethod == "HEAD") {
                            val sentEtag = exchange.requestHeaders.getFirst("If-None-Match").orEmpty()
                            headEtags.add(sentEtag)
                            exchange.sendResponseHeaders(if (sentEtag == newEtag) 304 else 200, -1)
                        } else {
                            gets.add(downloadType)
                            exchange.sendResponseHeaders(200, archive.size.toLong())
                            // Cut off the XZ footer after sending the new ETag and catalog data.
                            val size = if (interrupted.get()) archive.size - 12 else archive.size
                            exchange.responseBody.write(archive, 0, size)
                            exchange.responseBody.flush()
                        }
                    }
                }
                FilmListMetadataStore.writeEtag(url(downloadType), oldEtag)
            }
            server.start()
            val presenter = BlockingFilmListLoadPresenter()
            val importer = FilmListImportService(presenter, object : FilmListLoadListener {}, ::url)
            val loader = FilmListLoadCoordinator(
                filmCatalog, AboServices(filmCatalog.allFilms), BlacklistServices(filmCatalog), importer,
            )
            suspend fun load(): FilmListLoadResult = withTimeout(10.seconds) {
                loader.startFilmlistLoad("", immerNeuLaden = false).completion.await()
            }

            assertTrue(load().failed)
            val firstGets = if (type == FilmListDownloadType.DIFF_ONLY) {
                listOf(type, FilmListDownloadType.FULL)
            } else {
                listOf(type)
            }
            assertEquals(firstGets, gets.toList())
            assertEquals(listOf("Old title"), filmCatalog.allFilms.map { it.title })
            assertCatalogUnchanged(Files.readString(savedPath))
            for (downloadType in FilmListDownloadType.entries) {
                assertEquals(oldEtag, FilmListMetadataStore.readEtag(url(downloadType)))
            }

            interrupted.set(false)
            loader.setLoadPresenter(presenter)
            val retry = loader.startFilmlistLoad("", immerNeuLaden = false)
            try {
                presenter.awaitEntered()
                assertEquals(firstGets + type, gets.toList())
                assertEquals(oldEtag, FilmListMetadataStore.readEtag(url(type)))
                assertCatalogUnchanged(Files.readString(savedPath))
            } finally {
                presenter.release()
            }
            assertFalse(withTimeout(10.seconds) { retry.completion.await() }.failed)
            assertEquals(newEtag, FilmListMetadataStore.readEtag(url(type)))
            val saved = ListeFilme()
            FilmListReader().use { assertNull(it.readFilmListe(savedPath.toString(), saved, 0)) }
            val expectedTitles = if (type == FilmListDownloadType.DIFF_ONLY) {
                setOf("Old title", "New title")
            } else {
                setOf("New title")
            }
            assertEquals(expectedTitles, saved.map { it.title }.toSet())
            for (downloadType in FilmListDownloadType.entries - type) {
                assertEquals(oldEtag, FilmListMetadataStore.readEtag(url(downloadType)))
            }

            assertFalse(load().failed)
            assertEquals(firstGets + type, gets.toList())
            assertEquals(listOf(oldEtag, oldEtag, newEtag), headEtags.toList())
            assertEquals(1, presenter.noUpdateAvailableCount.get())
        } finally {
            server.stop(0)
        }
    }

    @Test
    // The runBlocking fixture checks files synchronously between test steps.
    @Suppress("BlockingMethodInNonBlockingContext")
    fun `failed catalog save leaves the previous ETag in place`() = runBlocking {
        val source = "https://example.test/filmlist.xz"
        FilmListMetadataStore.writeEtag(source, "\"old\"")
        val savedPath = Path.of(StandardLocations.getFilmlistFilePathString())
        Files.createDirectory(savedPath)
        Files.writeString(savedPath.resolve("existing"), "Blocks replacement with a file")
        val filmCatalog = FilmCatalog()
        val catalog = writeFilmList(filmEntry())
        FilmListReader().use { assertNull(it.readFilmListe(catalog.toString(), filmCatalog.allFilms, 0)) }
        val importer = RecordingFilmListImporter(
            FilmListImportOutcome(FilmListImportResult.SUCCESS, etag = FilmListEtag(source, "\"new\"")),
        )
        val loader = FilmListLoadCoordinator(
            filmCatalog, AboServices(filmCatalog.allFilms), BlacklistServices(filmCatalog), importer,
        )
        val result = withTimeout(10.seconds) {
            loader.startFilmlistLoad("", immerNeuLaden = false).completion.await()
        }
        assertTrue(result.failed)
        assertEquals("\"old\"", FilmListMetadataStore.readEtag(source))
    }

    @Test
    fun `startStartupPostLoad skips new loads while post-load work is running`() = runBlocking {
        val loader = loader()
        val presenter = BlockingFilmListLoadPresenter()

        val firstLoad = loader.startStartupPostLoad(failed = false, presenter)
        assertTrue(firstLoad.started)
        presenter.awaitEntered()
        assertTrue(loader.isFilmListLoadRunning)

        val skippedLoad = loader.startStartupPostLoad(failed = false, NoOpFilmListLoadPresenter)

        assertFalse(skippedLoad.started)
        assertTrue(skippedLoad.completion.await().skipped)
        presenter.release()
        assertFalse(firstLoad.completion.await().failed)
        awaitNotRunning(loader)
    }

    @Test
    fun `startFilmlistLoad skips while another load is running`() = runBlocking {
        val loader = loader()
        val presenter = BlockingFilmListLoadPresenter()
        val runningLoad = loader.startStartupPostLoad(failed = false, presenter)
        presenter.awaitEntered()

        val skippedLoad = loader.startFilmlistLoad("", immerNeuLaden = false)

        assertFalse(skippedLoad.started)
        assertTrue(skippedLoad.completion.await().skipped)
        presenter.release()
        assertFalse(runningLoad.completion.await().failed)
        awaitNotRunning(loader)
    }

    @Test
    fun `startFilmlistUpdate skips while another load is running`() = runBlocking {
        val loader = loader()
        val presenter = BlockingFilmListLoadPresenter()
        val runningLoad = loader.startStartupPostLoad(failed = false, presenter)
        presenter.awaitEntered()

        val skippedLoad = loader.startFilmlistUpdate("https://example.invalid/filmlist.json")

        assertFalse(skippedLoad.started)
        assertTrue(skippedLoad.completion.await().skipped)
        presenter.release()
        assertFalse(runningLoad.completion.await().failed)
        awaitNotRunning(loader)
    }

    @Test
    fun `startFilmlistLoad routes non-empty source through file import`() = runBlocking {
        val importer = RecordingFilmListImporter(FilmListImportOutcome(FilmListImportResult.NO_UPDATE))
        val loader = loader(importer)

        val load = loader.startFilmlistLoad("/tmp/filmlist.json", immerNeuLaden = false)

        assertTrue(load.started)
        assertFalse(load.completion.await().failed)
        assertEquals(0, importer.importFromUrlCount.get())
        assertEquals(1, importer.importFromFileCount.get())
        assertEquals(0, importer.importAdditionalFromFileCount.get())
        assertEquals("/tmp/filmlist.json", importer.lastFileImportPath)
        awaitNotRunning(loader)
    }

    @Test
    fun `startFilmlistUpdate routes through additional file import`() = runBlocking {
        val importer = RecordingFilmListImporter(FilmListImportOutcome(FilmListImportResult.NO_UPDATE))
        val loader = loader(importer)

        val load = loader.startFilmlistUpdate("https://example.invalid/update.json")

        assertTrue(load.started)
        assertFalse(load.completion.await().failed)
        assertEquals(0, importer.importFromUrlCount.get())
        assertEquals(0, importer.importFromFileCount.get())
        assertEquals(1, importer.importAdditionalFromFileCount.get())
        assertEquals("https://example.invalid/update.json", importer.lastAdditionalImportPath)
        awaitNotRunning(loader)
    }

    @Test
    fun `startFilmlistLoad forwards reader start and progress events`() = runBlocking {
        val loader = loader()
        val listener = RecordingFilmListLoadListener()
        val source = writeFilmList(filmEntry()).toString()
        loader.addLoadListener(listener)

        val load = loader.startFilmlistLoad(source, immerNeuLaden = false)

        assertTrue(load.started)
        assertEquals(source, listener.awaitStarted().senderUrl)
        assertEquals(source, listener.awaitProgress().senderUrl)
        assertFalse(load.completion.await().failed)
        awaitNotRunning(loader)
    }

    @Test
    fun `startStartupPostLoad completes failed startup loads as failed`() = runBlocking {
        val loader = loader()

        val failedLoad = loader.startStartupPostLoad(failed = true, NoOpFilmListLoadPresenter)

        assertTrue(failedLoad.started)
        assertTrue(failedLoad.completion.await().failed)
        awaitNotRunning(loader)
    }

    @Test
    fun `startFilmlistLoad completes no-update loads without post-processing by default`() = runBlocking {
        val importer = RecordingFilmListImporter(FilmListImportOutcome(FilmListImportResult.NO_UPDATE))
        val loader = loader(importer)
        val presenter = BlockingFilmListLoadPresenter()
        val listener = RecordingFilmListLoadListener()
        loader.setLoadPresenter(presenter)
        loader.addLoadListener(listener)

        val load = loader.startFilmlistLoad("", immerNeuLaden = false)

        assertTrue(load.started)
        assertFalse(load.completion.await().failed)
        assertFalse(listener.awaitFinished().failed)
        assertEquals(1, importer.importFromUrlCount.get())
        assertFalse(loader.isFilmListLoadRunning)
        assertFalse(presenter.hasEntered)
    }

    @Test
    fun `startFilmlistLoad runs post-processing for no-update loads when requested`() = runBlocking {
        val importer = RecordingFilmListImporter(FilmListImportOutcome(FilmListImportResult.NO_UPDATE))
        val loader = loader(importer)
        val presenter = BlockingFilmListLoadPresenter()
        loader.setLoadPresenter(presenter)

        val load = loader.startFilmlistLoadWithNoUpdatePostProcessing(
            "",
            immerNeuLaden = true,
            persistAfterLoad = true,
        )
        presenter.awaitEntered()

        assertTrue(load.started)
        assertEquals(1, importer.importFromUrlCount.get())
        assertTrue(loader.isFilmListLoadRunning)
        presenter.release()
        assertFalse(load.completion.await().failed)
        awaitNotRunning(loader)
    }

    @Test
    fun `startFilmlistLoad completes successful imports after post-processing`() = runBlocking {
        val importer = RecordingFilmListImporter(FilmListImportOutcome(FilmListImportResult.SUCCESS))
        val loader = loader(importer)
        val presenter = BlockingFilmListLoadPresenter()
        val listener = RecordingFilmListLoadListener()
        loader.setLoadPresenter(presenter)
        loader.addLoadListener(listener)

        val load = loader.startFilmlistLoad("", immerNeuLaden = false)
        presenter.awaitEntered()

        assertTrue(load.started)
        assertEquals(1, importer.importFromUrlCount.get())
        assertEquals(0, importer.reloadSavedFilmListCount.get())
        assertEquals(0, presenter.loadFailedDialogCount.get())
        assertTrue(loader.isFilmListLoadRunning)
        presenter.release()
        assertFalse(load.completion.await().failed)
        assertFalse(listener.awaitFinished().failed)
        assertTrue(Files.exists(Path.of(StandardLocations.getFilmlistFilePathString())))
        awaitNotRunning(loader)
    }

    @Test
    fun `startFilmlistLoad publishes read stop event for successful full imports`() = runBlocking {
        val importer = RecordingFilmListImporter(FilmListImportOutcome(FilmListImportResult.SUCCESS))
        val loader = loader(importer)
        val presenter = BlockingFilmListLoadPresenter()
        val subscriber = RecordingFilmListReadStopSubscriber()
        loader.setLoadPresenter(presenter)

        val load = withReadStopSubscriber(subscriber) {
            loader.startFilmlistLoad("", immerNeuLaden = false)
        }
        presenter.awaitEntered()
        presenter.release()

        assertFalse(load.completion.await().failed)
        assertEquals(1, subscriber.readStopEventCount.get())
        awaitNotRunning(loader)
    }

    @Test
    fun `startFilmlistLoad publishes read stop event for failed full imports`() = runBlocking {
        val importer = RecordingFilmListImporter(FilmListImportOutcome(FilmListImportResult.FAILURE))
        val loader = loader(importer)
        val presenter = BlockingFilmListLoadPresenter()
        val subscriber = RecordingFilmListReadStopSubscriber()
        loader.setLoadPresenter(presenter)

        val load = withReadStopSubscriber(subscriber) {
            loader.startFilmlistLoad("", immerNeuLaden = false)
        }
        presenter.awaitEntered()
        presenter.release()

        assertTrue(load.completion.await().failed)
        assertEquals(1, subscriber.readStopEventCount.get())
        awaitNotRunning(loader)
    }

    @Test
    fun `startFilmlistLoad completes failed imports as failed after restoring saved list`() = runBlocking {
        val importer = RecordingFilmListImporter(FilmListImportOutcome(FilmListImportResult.FAILURE))
        val loader = loader(importer)
        val presenter = BlockingFilmListLoadPresenter()
        val listener = RecordingFilmListLoadListener()
        loader.setLoadPresenter(presenter)
        loader.addLoadListener(listener)

        val load = loader.startFilmlistLoad("", immerNeuLaden = false)
        presenter.awaitEntered()

        assertTrue(load.started)
        assertEquals(1, importer.importFromUrlCount.get())
        assertEquals(1, presenter.loadFailedDialogCount.get())
        assertEquals(1, importer.reloadSavedFilmListCount.get())
        presenter.release()
        assertTrue(load.completion.await().failed)
        assertTrue(listener.awaitFinished().failed)
        awaitNotRunning(loader)
    }

    private fun loader(): FilmListLoadCoordinator {
        val filmCatalog = FilmCatalog()
        return FilmListLoadCoordinator(
            filmCatalog,
            AboServices(filmCatalog.allFilms),
            BlacklistServices(filmCatalog),
        )
    }

    private fun loader(importer: FilmListImporter): FilmListLoadCoordinator {
        val filmCatalog = FilmCatalog()
        return FilmListLoadCoordinator(
            filmCatalog,
            AboServices(filmCatalog.allFilms),
            BlacklistServices(filmCatalog),
            importer,
        )
    }

    private fun withReadStopSubscriber(
        subscriber: RecordingFilmListReadStopSubscriber,
        block: () -> FilmListLoadHandle,
    ): FilmListLoadHandle {
        MessageBus.messageBus.subscribe(subscriber)
        val handle = try {
            block()
        } catch (ex: Throwable) {
            MessageBus.messageBus.unsubscribe(subscriber)
            throw ex
        }
        handle.completion.invokeOnCompletion {
            MessageBus.messageBus.unsubscribe(subscriber)
        }
        return handle
    }

    private suspend fun awaitNotRunning(loader: FilmListLoadCoordinator) {
        withTimeout(5.seconds) {
            while (loader.isFilmListLoadRunning) {
                delay(10.milliseconds)
            }
        }
    }

    private fun writeFilmList(vararg entries: String): Path {
        val file = tempDir.resolve("progress.json")
        Files.writeString(file, filmListPayload("15.05.2026, 12:00", *entries))
        return file
    }

    private fun filmListPayload(date: String, vararg entries: String): String = buildString {
        append("{")
        append("\"Filmliste\":[\"\",\"$date\",\"\",\"\",\"test-list\"],")
        append("\"Filmliste\":[\"\"],")
        append(entries.joinToString(","))
        append("}")
    }

    private fun filmEntry(title: String = "New title"): String {
        val sender = "APPROVED"
        return listOf(
            sender,
            "New",
            title,
            "15.05.2026",
            "12:00",
            "00:30:00",
            "",
            "Beschreibung",
            "https://example.test/$sender/$title.mp4",
            "https://example.test/$sender/$title",
            "",
            "",
            "",
            "",
            "",
            "",
            "",
            "",
            "",
            "false",
        ).joinToString(prefix = "\"X\":[", postfix = "]") { "\"${it.escapeJson()}\"" }
    }

    private fun String.escapeJson(): String =
        replace("\\", "\\\\")
            .replace("\"", "\\\"")
}
