package mediathek.gui.dialog.download

import mediathek.config.Konstanten
import mediathek.config.MVColor
import mediathek.config.application.ApplicationConfiguration
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.io.TempDir
import org.mockito.Mockito.mock
import java.nio.file.Path
import java.util.concurrent.ScheduledFuture
import javax.swing.JButton
import javax.swing.JCheckBox
import javax.swing.JComboBox
import javax.swing.SwingUtilities
import javax.swing.UIManager

class DownloadTargetPathControlTest {
    @TempDir
    lateinit var directory: Path

    @Test
    fun `history preserves order and honors the dialog's last-path preference`() = SwingUtilities.invokeAndWait {
        val configuration = configuration()
        val comboBox = pathComboBox()
        val control = DownloadTargetPathControl(comboBox, configuration)
        val showLastUsed = JCheckBox()
        configuration.savedDownloadTargetPaths = "recent<>default<>recent<>older"
        configuration.showLastUsedDownloadPath = true
        control.bindShowLastUsedPath(showLastUsed)
        assertTrue(showLastUsed.isSelected)

        control.loadHistory("default")
        assertEquals(listOf("recent", "default", "older"), comboBox.items())
        assertEquals("recent", comboBox.selectedItem)

        control.loadHistory("default", showLastUsedPath = false)
        assertEquals(listOf("default", "recent", "older"), comboBox.items())
        assertTrue(configuration.showLastUsedDownloadPath)

        showLastUsed.doClick()
        control.loadHistory("default")
        assertFalse(configuration.showLastUsedDownloadPath)
        assertEquals("default", comboBox.selectedItem)
    }

    @Test
    fun `saving prioritizes an edited selection and caps the stored history`() = SwingUtilities.invokeAndWait {
        val configuration = configuration()
        val comboBox = pathComboBox()
        val control = DownloadTargetPathControl(comboBox, configuration)
        val history = (1..Konstanten.MAX_PFADE_DIALOG_DOWNLOAD).map { "path-$it" }
        configuration.savedDownloadTargetPaths = history.joinToString("<>")
        configuration.showLastUsedDownloadPath = false
        control.loadHistory("default")

        comboBox.selectedItem = "edited"
        control.saveHistory("default")
        assertEquals(
            listOf("edited") + history.dropLast(1),
            configuration.savedDownloadTargetPaths.split("<>"),
        )

        val clear = JButton()
        control.bindClearHistory(clear) { "default" }
        clear.doClick()
        assertEquals("", configuration.savedDownloadTargetPaths)
        assertEquals(listOf("default"), comboBox.items())

        control.saveHistory("default")
        assertEquals("", configuration.savedDownloadTargetPaths)
        configuration.showLastUsedDownloadPath = true
        control.saveHistory("default")
        assertEquals("default", configuration.savedDownloadTargetPaths)
    }

    @Test
    fun `chooser cancellation preserves the path and deferred selection updates on the EDT`() {
        val selected = directory.resolve("chosen").toFile()
        lateinit var comboBox: JComboBox<String>
        SwingUtilities.invokeAndWait {
            comboBox = pathComboBox()
            val control = DownloadTargetPathControl(comboBox, configuration())
            control.loadHistory("default", showLastUsedPath = false)
            val cancel = JButton()
            control.bindDirectoryChooser(cancel) { initialPath ->
                assertEquals("default", initialPath)
                null
            }
            cancel.doClick()
            assertEquals(listOf("default"), comboBox.items())

            val choose = JButton()
            control.bindDirectoryChooser(choose, deferSelection = true) { selected }
            choose.doClick()
            assertEquals("default", comboBox.selectedItem)
        }
        SwingUtilities.invokeAndWait {
            assertEquals(listOf("default", selected.absolutePath), comboBox.items())
            assertEquals(selected.absolutePath, comboBox.selectedItem)
        }
    }

    @Test
    fun `path validation colors invalid text without changing it`() = SwingUtilities.invokeAndWait {
        val control = DownloadTargetPathControl(pathComboBox(), configuration())
        control.editor.text = "invalid>path"
        control.showPathValidation()

        assertEquals(MVColor.DOWNLOAD_FEHLER.color, control.editor.background)
        assertEquals("invalid>path", control.editor.text)

        control.editor.text = "valid-path"
        control.showPathValidation()
        assertEquals(UIManager.getColor("TextField.background"), control.editor.background)
    }

    private fun configuration() = ApplicationConfiguration(
        directory.resolve("settings.xml"),
        scheduleAutosave = { mock(ScheduledFuture::class.java) },
    )

    private fun pathComboBox() = JComboBox<String>().apply { isEditable = true }

    private fun JComboBox<String>.items() = (0 until itemCount).map(::getItemAt)
}
