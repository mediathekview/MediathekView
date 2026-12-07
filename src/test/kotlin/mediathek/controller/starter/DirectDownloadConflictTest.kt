package mediathek.controller.starter

import kotlinx.coroutines.runBlocking
import mediathek.daten.DatenDownload
import mediathek.gui.dialog.DialogContinueDownload.DownloadResult
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.io.TempDir
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.ValueSource
import java.nio.file.Path
import javax.swing.SwingUtilities

class DirectDownloadConflictTest {
    @TempDir
    lateinit var directory: Path

    @Test
    fun `a new download creates its target directory without prompting`() {
        val finalFile = directory.resolve("new/film.mp4").toFile()
        val target = resolve(download(finalFile.toPath())) { error("Unexpected prompt") }

        assertEquals(DirectDownloadTarget.Ready(finalFile), target)
        assertTrue(finalFile.parentFile.isDirectory)
        assertFalse(finalFile.exists())
    }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun `resuming prefers the part file and preserves the existing final file`(cliMode: Boolean) {
        val finalFile = directory.resolve("film.mp4").toFile().apply { writeText("existing final") }
        val partFile = DirectDownloadPartFiles.partFileFor(finalFile).apply { writeText("partial") }
        val target = resolve(download(finalFile.toPath()), cliMode) { continueInSwing(cliMode) }

        assertEquals(DirectDownloadTarget.Ready(finalFile, partFile, 7), target)
        assertEquals("existing final", finalFile.readText())
        assertEquals("partial", partFile.readText())
    }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun `resuming moves a legacy partial file to the part path and uses its size`(cliMode: Boolean) {
        val finalFile = directory.resolve("film.mp4").toFile().apply { writeText("legacy partial") }
        val partFile = DirectDownloadPartFiles.partFileFor(finalFile)
        val target = resolve(download(finalFile.toPath()), cliMode) { continueInSwing(cliMode) }

        assertEquals(DirectDownloadTarget.Ready(finalFile, partFile, 14), target)
        assertFalse(finalFile.exists())
        assertEquals("legacy partial", partFile.readText())
    }

    @Test
    fun `same-name restart starts at byte zero without touching the old files`() {
        val finalFile = directory.resolve("film.mp4").toFile().apply { writeText("existing final") }
        val partFile = DirectDownloadPartFiles.partFileFor(finalFile).apply { writeText("partial") }
        val target = resolve(download(finalFile.toPath())) {
            DirectDownloadChoice(DownloadResult.RESTART_WITH_NEW_NAME)
        }

        assertEquals(DirectDownloadTarget.Ready(finalFile, partFile, 0), target)
        assertEquals("existing final", finalFile.readText())
        assertEquals("partial", partFile.readText())
    }

    @Test
    fun `renaming starts at byte zero at the selected target`() {
        val finalFile = directory.resolve("film.mp4").toFile().apply { writeText("existing final") }
        val partFile = DirectDownloadPartFiles.partFileFor(finalFile).apply { writeText("partial") }
        val newFile = directory.resolve("renamed/new-film.mp4").toFile()
        val download = download(finalFile.toPath())
        val target = resolve(download) {
            download.targetPath = newFile.parent
            download.targetPathFileName = newFile.path
            DirectDownloadChoice(DownloadResult.RESTART_WITH_NEW_NAME, isNewName = true)
        }

        assertEquals(DirectDownloadTarget.Ready(newFile), target)
        assertTrue(newFile.parentFile.isDirectory)
        assertFalse(newFile.exists())
        assertEquals("existing final", finalFile.readText())
        assertEquals("partial", partFile.readText())
    }

    @Test
    fun `cancelling preserves the final and part files`() {
        val finalFile = directory.resolve("film.mp4").toFile().apply { writeText("existing final") }
        val partFile = DirectDownloadPartFiles.partFileFor(finalFile).apply { writeText("partial") }
        val target = resolve(download(finalFile.toPath())) {
            DirectDownloadChoice(DownloadResult.CANCELLED)
        }

        assertEquals(DirectDownloadTarget.Stopped.CANCELLED, target)
        assertEquals("existing final", finalFile.readText())
        assertEquals("partial", partFile.readText())
    }

    @Test
    fun `a failed legacy move stops the download`() {
        val finalFile = directory.resolve("film.mp4").toFile().apply { writeText("legacy partial") }
        val target = resolve(download(finalFile.toPath())) {
            assertTrue(finalFile.delete())
            DirectDownloadChoice(DownloadResult.CONTINUE)
        }

        assertEquals(DirectDownloadTarget.Stopped.RESUME_FAILED, target)
        assertFalse(DirectDownloadPartFiles.partFileFor(finalFile).exists())
    }

    private fun download(path: Path) = DatenDownload().apply {
        targetPath = path.parent.toString()
        targetPathFileName = path.toString()
    }

    private fun resolve(
        download: DatenDownload,
        cliMode: Boolean = false,
        prompt: () -> DirectDownloadChoice,
    ): DirectDownloadTarget = runBlocking {
        resolveDirectDownloadTarget(download, { null }, cliMode, prompt)
    }

    private fun continueInSwing(cliMode: Boolean): DirectDownloadChoice {
        assertFalse(cliMode, "CLI resume must bypass the prompt")
        assertTrue(SwingUtilities.isEventDispatchThread())
        return DirectDownloadChoice(DownloadResult.CONTINUE)
    }
}
