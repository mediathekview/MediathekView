package mediathek.gui.dialog.download

import com.github.kokorin.jaffree.process.JaffreeAbnormalExitException
import kotlinx.coroutines.CancellationException
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.runInterruptible
import mediathek.tool.FileSize
import org.jdesktop.swingx.JXBusyLabel
import java.awt.Color
import java.nio.file.Path
import javax.swing.JButton
import javax.swing.JLabel
import javax.swing.JPanel
import javax.swing.JRadioButton
import javax.swing.UIManager
import javax.swing.border.TitledBorder

/** Binds the quality controls supplied by the dialog's Swing form. */
internal class DownloadQualityControl(
    private val panel: JPanel,
    private val high: JRadioButton,
    private val normal: JRadioButton,
    private val low: JRadioButton,
    private val busy: JXBusyLabel,
    private val video: JLabel,
    private val audio: JLabel,
) {
    private val highLabel = high.text
    private val normalLabel = normal.text
    private val lowLabel = low.text

    var sizes = DownloadQualityResolutionSizes()
        private set

    fun initialize(probeButton: JButton, reservePreferredSize: Boolean): Path? {
        setBusy(false, clearText = true)
        showLiveInfo()
        showLiveInfo(placeholder)
        for (label in listOf(video, audio)) {
            val size = label.preferredSize
            if (reservePreferredSize) {
                label.preferredSize = size
            }
            label.minimumSize = size
        }
        showLiveInfo()

        return DownloadQualitySupport.findFfprobeExecutableDirectory().also { path ->
            if (path == null) {
                busy.isVisible = true
                busy.text = "Hilfsprogramm nicht gefunden!"
                busy.foreground = Color.RED
                probeButton.isEnabled = false
            }
        }
    }

    fun setBusy(active: Boolean, clearText: Boolean = false) {
        if (clearText) {
            busy.text = ""
        }
        busy.isVisible = active
        busy.isBusy = active
    }

    fun showLiveInfo(info: DownloadQualityLiveInfoText = DownloadQualityLiveInfoText()) {
        val foreground = UIManager.getColor("Label.foreground")
        video.foreground = foreground
        audio.foreground = foreground
        video.text = info.video
        audio.text = info.audio
    }

    fun showStatus(message: String, foreground: Color? = UIManager.getColor("Label.foreground")) {
        video.foreground = foreground
        video.text = message
        audio.foreground = UIManager.getColor("Label.foreground")
        audio.text = ""
    }

    suspend fun loadInlineLiveInfo(load: () -> DownloadQualityLiveInfoText) {
        try {
            showLiveInfo(runInterruptible(Dispatchers.IO, load))
        } catch (_: CancellationException) {
            showLiveInfo()
        } catch (ex: JaffreeAbnormalExitException) {
            showStatus(DownloadQualitySupport.getLiveInfoErrorString(ex), Color.RED)
        } catch (_: Exception) {
            showStatus("Unbekannter Fehler aufgetreten.", Color.RED)
        }
    }

    fun applyResolutionSizes(sizes: DownloadQualityResolutionSizes) {
        this.sizes = sizes
        high.text = DownloadQualitySupport.formatResolutionLabel(highLabel, sizes.high.takeIf { high.isEnabled })
        normal.text = DownloadQualitySupport.formatResolutionLabel(normalLabel, sizes.normal)
        low.text = DownloadQualitySupport.formatResolutionLabel(lowLabel, sizes.low.takeIf { low.isEnabled })
    }

    fun updateDiskSpace(usableSpaceBytes: Long) {
        val foreground = UIManager.getColor("Label.foreground")
        for (button in listOf(high, normal, low)) {
            button.foreground = foreground
        }
        val border = panel.border as? TitledBorder ?: return
        border.title = DownloadQualitySupport.qualityPanelTitle("Download-Qualität", usableSpaceBytes)
        panel.repaint()

        val usableSpaceInMiB = usableSpaceBytes / FileSize.ONE_MIB
        if (usableSpaceInMiB > 0) {
            markOversized(high, sizes.high, usableSpaceInMiB)
            markOversized(normal, sizes.normal, usableSpaceInMiB)
            markOversized(low, sizes.low, usableSpaceInMiB)
        }
    }

    private fun markOversized(button: JRadioButton, sizeText: String, usableSpaceInMiB: Long) {
        val size = sizeText.toIntOrNull() ?: return
        if (size > usableSpaceInMiB) {
            button.foreground = Color.RED
        }
    }

    companion object {
        private val placeholder = DownloadQualityLiveInfoText(
            video = "Video: 1920x1080, 2220 kBit/s, 50 fps (avg), H.264",
            audio = "Audio: 48000 Hz, 128 kBit/s, AAC (Advanced Audio Coding)",
        )
    }
}
