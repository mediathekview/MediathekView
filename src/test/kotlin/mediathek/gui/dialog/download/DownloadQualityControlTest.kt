package mediathek.gui.dialog.download

import kotlinx.coroutines.CancellationException
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.swing.Swing
import mediathek.tool.FileSize
import org.jdesktop.swingx.JXBusyLabel
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import java.awt.Color
import javax.swing.JLabel
import javax.swing.JPanel
import javax.swing.JRadioButton
import javax.swing.SwingUtilities
import javax.swing.UIManager
import javax.swing.border.TitledBorder

class DownloadQualityControlTest {
    @Test
    fun `quality labels and disk warnings retain their presentation rules`() = SwingUtilities.invokeAndWait {
        val controls = Controls()
        controls.high.isEnabled = false
        controls.normal.isEnabled = false
        val sizes = DownloadQualityResolutionSizes(high = "300", normal = "200", low = "100")

        controls.quality.applyResolutionSizes(sizes)
        assertEquals(sizes, controls.quality.sizes)
        assertEquals("HD", controls.high.text)
        assertEquals("Standard   [ 200 MB ]", controls.normal.text)
        assertEquals("Low   [ 100 MB ]", controls.low.text)

        controls.quality.updateDiskSpace(100L * FileSize.ONE_MIB)
        assertEquals(Color.RED, controls.high.foreground)
        assertEquals(Color.RED, controls.normal.foreground)
        assertEquals(UIManager.getColor("Label.foreground"), controls.low.foreground)
        assertTrue(controls.border.title.contains("Freier Speicherplatz"))

        controls.quality.updateDiskSpace(0)
        assertEquals(UIManager.getColor("Label.foreground"), controls.high.foreground)
        assertEquals(UIManager.getColor("Label.foreground"), controls.normal.foreground)
        assertEquals("Download-Qualität", controls.border.title)
        controls.quality.applyResolutionSizes(DownloadQualityResolutionSizes())
        assertEquals("Standard", controls.normal.text)
        assertEquals("Low", controls.low.text)
    }

    @Test
    fun `inline probe runs off the EDT and renders results errors and cancellation`() = runBlocking(Dispatchers.Swing) {
        val controls = Controls()
        controls.quality.setBusy(true)
        assertTrue(controls.busy.isBusy)
        assertTrue(controls.busy.isVisible)

        controls.quality.loadInlineLiveInfo {
            assertFalse(SwingUtilities.isEventDispatchThread())
            DownloadQualityLiveInfoText("Video: H.264", "Audio: AAC")
        }
        assertEquals("Video: H.264", controls.video.text)
        assertEquals("Audio: AAC", controls.audio.text)

        controls.quality.loadInlineLiveInfo { error("Unavailable") }
        assertEquals("Unbekannter Fehler aufgetreten.", controls.video.text)
        assertEquals(Color.RED, controls.video.foreground)
        assertEquals("", controls.audio.text)

        controls.quality.loadInlineLiveInfo { throw CancellationException() }
        assertEquals("", controls.video.text)
        assertEquals("", controls.audio.text)
        assertEquals(UIManager.getColor("Label.foreground"), controls.video.foreground)
        controls.quality.setBusy(false)
        assertFalse(controls.busy.isBusy)
        assertFalse(controls.busy.isVisible)
    }

    private class Controls {
        val border = TitledBorder("")
        val high = JRadioButton("HD")
        val normal = JRadioButton("Standard")
        val low = JRadioButton("Low")
        val busy = JXBusyLabel()
        val video = JLabel()
        val audio = JLabel()
        val quality = DownloadQualityControl(
            JPanel().apply { border = this@Controls.border },
            high, normal, low, busy, video, audio,
        )
    }
}
