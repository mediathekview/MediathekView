package mediathek.gui.dialog

import mediathek.config.application.ApplicationConfiguration
import mediathek.daten.DatenDownload
import mediathek.tool.EscapeKeyHandler
import mediathek.tool.FileSpecifier
import mediathek.tool.GuiFunktionen
import org.pushingpixels.radiance.swing.ktx.addDelayedComponentListener
import org.pushingpixels.radiance.swing.ktx.addDelayedWindowListener
import java.awt.BorderLayout
import java.awt.event.ActionEvent
import java.awt.event.ActionListener
import javax.swing.JFrame
import javax.swing.JOptionPane
import javax.swing.Timer
import kotlin.time.Duration.Companion.seconds

class DialogContinueDownload(
    private val parent: JFrame?,
    datenDownload: DatenDownload,
    private val direkterDownload: Boolean,
) : DialogContinueDownloadBase(parent) {
    enum class DownloadResult {
        CANCELLED,
        CONTINUE,
        RESTART_WITH_NEW_NAME,
    }

    var result: DownloadResult = DownloadResult.CONTINUE
        private set

    internal var proposedTarget: FileSpecifier? = null
        private set

    private val downloadZielPanel = MVPanelDownloadZiel(null, datenDownload, false)
    private val countdownTimer = Timer(0, CountdownAction()).apply {
        isRepeats = true
    }

    init {
        if (!direkterDownload) {
            jButtonWeiter.text = "Überschreiben"
            if (!datenDownload.canBuildInvocation()) {
                jPanelNewName.isVisible = false
            }
        }

        jPanelPath.layout = BorderLayout(0, 0)
        jPanelPath.add(downloadZielPanel, BorderLayout.CENTER)

        parent?.let { setLocationRelativeTo(it) }

        jLabel1.text =
            "<html>Der Film \"${datenDownload.title}\" existiert bereits.<br>Wie möchten Sie fortfahren?</html>"

        jButtonNeuerName.addActionListener {
            val selected = downloadZielPanel.selectedTarget()
            if (!direkterDownload && GuiFunktionen.addsPfad(selected.path, selected.fileName) == datenDownload.targetPathFileName) {
                JOptionPane.showMessageDialog(
                    parent,
                    "Der Dateiname wurde nicht geändert!",
                    "Datei existiert bereits!",
                    JOptionPane.ERROR_MESSAGE,
                )
            } else {
                proposedTarget = selected
                result = DownloadResult.RESTART_WITH_NEW_NAME
                close()
            }
        }

        jButtonAbbrechen.addActionListener { cancel() }

        EscapeKeyHandler.installHandler(this) { cancel() }

        addDelayedWindowListener(onWindowClosing = { cancel() })

        jButtonWeiter.addActionListener {
            result = DownloadResult.CONTINUE
            close()
        }

        countdownTimer.start()

        pack()

        rootPane.defaultButton = jButtonWeiter

        addDelayedComponentListener(
            onComponentShown = {
                // Display dialog slightly lower than normal to prevent inadvertent presses from other dialogs (#686).
                val location = locationOnScreen
                setLocation(location.x, location.y + 70)
        }
        )
    }

    private fun cancel() {
        result = DownloadResult.CANCELLED
        close()
    }

    private fun close() {
        countdownTimer.stop()
        dispose()
    }

    private inner class CountdownAction : ActionListener {
        private var countdown = ApplicationConfiguration.getInstance().downloadContinuationTime

        override fun actionPerformed(event: ActionEvent) {
            if (countdown > 0) {
                jButtonWeiter.text = if (direkterDownload) {
                    "Weiterführen in ${countdown}s"
                } else {
                    "Überschreiben in ${countdown}s"
                }
                countdownTimer.delay = 1.seconds.inWholeMilliseconds.toInt()
            } else {
                result = DownloadResult.CONTINUE
                close()
            }
            countdown--
        }
    }
}
