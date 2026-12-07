package mediathek.controller

import mediathek.config.Daten
import mediathek.config.DatenXmlConfigDataFactory
import mediathek.controller.starter.DownloadRunState
import mediathek.controller.starter.StartStatus
import mediathek.daten.*
import mediathek.daten.abo.DatenAbo
import org.junit.jupiter.api.AfterEach
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.BeforeEach
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.io.TempDir
import java.awt.Color
import java.nio.file.Files
import java.nio.file.Path

internal class IoXmlSchreibenTest {
    @TempDir
    lateinit var tempDir: Path
    private lateinit var daten: Daten

    @BeforeEach
    fun setUp() {
        daten = Daten()
    }

    @AfterEach
    fun tearDown() {
        daten.downloads.shutdown()
    }

    @Test
    fun exportPsetWritesProgramSetAndProgramsInImportableFormat() {
        val pset = DatenPset("Save").apply {
            praefixDirekt = "http"
            suffixDirekt = "mp4"
            farbe = Color(12, 34, 56)
            zielPfad = "/tmp/downloads"
            zielDateiname = "%t-%T"
            infoUrl = "https://example.invalid/info"
            beschreibung = "Audio & <Video>"
            addOn = "example"
            setSpeichern(true)
            isThemaAnlegen = true
            isLaengeBeschraenken = true
            isLaengeFieldBeschraenken = true
            maxLaenge = 80
            maxLaengeField = 48
            aufloesung = FilmResolution.Enum.HIGH_QUALITY
            setInfodatei(true)
            setSubtitle(true)
            setMp4Metadata(true)
            addProg(
                DatenProg(
                    "ffmpeg",
                    "/usr/bin/ffmpeg",
                    "-i %f **",
                    isRestart = true,
                ).apply {
                    targetFileName = "%t.mp4"
                    prefix = "http"
                    suffix = "m3u8"
                },
            )
        }
        val exportFile = tempDir.resolve("pset.xml")

        IoXmlSchreiben(DatenXmlConfigDataFactory.from(daten)).exportPset(arrayOf(pset), exportFile.toString())

        val xml = Files.readString(exportFile)
        assertEquals(
            listOf(
                "Name", "Praefix", "Suffix", "Farbe", "Zielpfad", "Zieldateiname", "Thema-anlegen",
                "Abspielen", "Speichern", "Button", "Abo", "Laenge", "Laenge-Feld", "max-Laenge",
                "max-Laenge-Feld", "Aufloesung", "AddOn", "Beschreibung", "Info-URL", "Infodatei",
                "Spotlight", "Untertitel", "MP4-Metadaten",
            ),
            fieldNames(xml, "Programmset"),
        )
        assertEquals(
            listOf("Programmname", "Zieldateiname", "Programmpfad", "Programmschalter", "Praefix", "Suffix", "Restart", "Downloadmanager"),
            fieldNames(xml, "Programm"),
        )
        val imported = ListePsetVorlagen.importPsetFile(exportFile.toString(), false)

        assertNotNull(imported)
        requireNotNull(imported)
        assertEquals(1, imported.size)
        val importedPset = imported[0]
        assertEquals("Save", importedPset.name)
        assertEquals("http", importedPset.praefixDirekt)
        assertEquals("mp4", importedPset.suffixDirekt)
        assertEquals(Color(12, 34, 56), importedPset.farbe)
        assertEquals("/tmp/downloads", importedPset.zielPfad)
        assertEquals("%t-%T", importedPset.zielDateiname)
        assertEquals("https://example.invalid/info", importedPset.infoUrl)
        assertEquals("Audio & <Video>", importedPset.beschreibung)
        assertEquals("example", importedPset.addOn)
        assertTrue(importedPset.istSpeichern())
        assertTrue(importedPset.isLaengeBeschraenken)
        assertTrue(importedPset.isLaengeFieldBeschraenken)
        assertEquals(80, importedPset.maxLaenge)
        assertEquals(48, importedPset.maxLaengeField)
        assertEquals(FilmResolution.Enum.HIGH_QUALITY, importedPset.aufloesung)
        assertTrue(importedPset.shouldCreateInfofile())
        assertTrue(importedPset.shouldDownloadSubtitle())
        assertTrue(importedPset.shouldWriteMp4Metadata())
        assertEquals(1, importedPset.listeProg.size)

        val importedProg = importedPset.getProg(0)
        assertEquals("ffmpeg", importedProg.name)
        assertEquals("/usr/bin/ffmpeg", importedProg.programPath)
        assertEquals("-i %f **", importedProg.switches)
        assertEquals("%t.mp4", importedProg.targetFileName)
        assertEquals("http", importedProg.prefix)
        assertEquals("m3u8", importedProg.suffix)
        assertTrue(importedProg.isRestart)
    }

    @Test
    fun reExportPreservesLegacyTemplateFlagTextAndEmptyProgramSet() {
        val imported = requireNotNull(ListePsetVorlagen.importPsetText(
            """
            <Mediathek>
                <Programmset><Name>Save</Name><Aufloesung/></Programmset>
                <Programm><Programmname>ffmpeg</Programmname><Restart>TRUE</Restart></Programm>
                <Programmset/>
            </Mediathek>
            """.trimIndent(),
            false,
        ))
        assertTrue(imported[0].isThemaAnlegen)
        assertEquals(FilmResolution.Enum.NORMAL, imported[0].aufloesung)
        val program = imported[0].getProg(0)
        assertTrue(program.isRestart)
        assertFalse(program.isDownloadManager)
        assertTrue(imported[1].isFreeLine)

        val writer = IoXmlSchreiben(DatenXmlConfigDataFactory.from(daten))
        val exportFile = tempDir.resolve("legacy-template.xml")
        writer.exportPset(arrayOf(imported[0].copy(), imported[1]), exportFile.toString())
        val xml = Files.readString(exportFile)
        assertEquals(listOf("Programmname", "Restart"), fieldNames(xml, "Programm"))
        assertTrue(xml.contains("<Restart>TRUE</Restart>"))

        program.isRestart = false
        program.isDownloadManager = true
        writer.exportPset(arrayOf(imported[0]), exportFile.toString())
        val updatedXml = Files.readString(exportFile)
        assertTrue(updatedXml.contains("<Restart>false</Restart>"))
        assertTrue(updatedXml.contains("<Downloadmanager>true</Downloadmanager>"))
    }

    private fun fieldNames(xml: String, record: String): List<String> =
        Regex("<([A-Za-z][A-Za-z0-9-]*)>")
            .findAll(xml.substringAfter("<$record>").substringBefore("</$record>"))
            .map { it.groupValues[1] }
            .toList()

    @Test
    fun writeConfigurationFileWritesDownloadsToJsonOnly() {
        daten.downloads.clearQueuedDownloads()
        daten.downloads.addLoadedDownloads(
            listOf(
                DatenDownload().apply {
                    title = "Queued Download"
                    downloadUrl = "https://example.invalid/download.mp4"
                    targetPathFileName = "/tmp/download.mp4"
                    art = DownloadType.DIRECT
                    quelle = DownloadSource.DOWNLOAD
                    init()
                },
                DatenDownload().apply {
                    title = "Finished Download"
                    art = DownloadType.DIRECT
                    quelle = DownloadSource.DOWNLOAD
                    runtime.runState = DownloadRunState().also { it.status = StartStatus.FINISHED }
                    init()
                },
            ),
        )
        val configFile = tempDir.resolve("mediathek.xml")
        val storageFile = tempDir.resolve("downloads.json")

        IoXmlSchreiben(DatenXmlConfigDataFactory.from(daten), downloadStoragePath = storageFile)
            .writeConfigurationFile(configFile)

        val xml = Files.readString(configFile)
        assertTrue(Files.exists(storageFile))
        assertFalse(xml.contains("<Downlad>"))
        assertEquals(listOf("Queued Download"), DownloadStorage.read(storageFile).map(DatenDownload::title))
    }

    @Test
    fun writeConfigurationFileDoesNotWriteAbosToXml() {
        val abos = daten.abos.list
        val originalAbos = ArrayList(abos)
        try {
            abos.clearWithoutNotification()
            abos.addAboWithoutNotification(
                DatenAbo().apply {
                    name = "Legacy Writer Abo"
                    sender = "ARD"
                    title = "tagesschau"
                },
            )
            val configFile = tempDir.resolve("mediathek.xml")

            IoXmlSchreiben(
                DatenXmlConfigDataFactory.from(daten),
                downloadStoragePath = tempDir.resolve("downloads.json"),
            ).writeConfigurationFile(configFile)

            val xml = Files.readString(configFile)
            assertFalse(xml.contains("<Abonnement>"))
            assertFalse(xml.contains("Legacy Writer Abo"))
        } finally {
            abos.clearWithoutNotification()
            originalAbos.forEach(abos::addAboWithoutNotification)
        }
    }
}
