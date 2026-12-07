package mediathek.gui.actions

import mediathek.config.Konstanten
import mediathek.config.application.ApplicationConfigurationCleanupStatistics
import mediathek.swing.SwingDispatch
import org.junit.jupiter.api.Assertions.assertEquals
import org.junit.jupiter.api.Assumptions.assumeFalse
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.CsvSource
import java.awt.AWTEvent
import java.awt.GraphicsEnvironment
import java.awt.Toolkit
import java.awt.event.AWTEventListener
import java.awt.event.WindowEvent
import java.nio.file.Path
import java.util.concurrent.CompletableFuture
import java.util.concurrent.TimeUnit
import javax.swing.JDialog
import javax.swing.JFrame
import javax.swing.JOptionPane
import javax.swing.SwingUtilities

class CleanupApplicationConfigurationActionTest {
    @ParameterizedTest
    @CsvSource("Trockenlauf, true, false", "Bereinigen, false, false", "Bereinigen, false, true")
    fun cleanupRunsOffEdtAndReenablesActionBeforeShowingResult(option: String, expectedDryRun: Boolean, fails: Boolean) {
        assumeFalse(GraphicsEnvironment.isHeadless(), "Swing dialog test requires a display")
        val owner = SwingDispatch.callAndWait { JFrame() }
        lateinit var action: CleanupApplicationConfigurationAction
        action = CleanupApplicationConfigurationAction(owner) { dryRun ->
            check(dryRun == expectedDryRun)
            check(!SwingUtilities.isEventDispatchThread())
            check(!SwingDispatch.callAndWait { action.isEnabled })
            if (fails) error("test failure")
            ApplicationConfigurationCleanupStatistics(Path.of("settings.xml"), null, 2, 1, listOf("old"), dryRun)
        }

        val presented = CompletableFuture<String>()
        val listener = AWTEventListener { event ->
            if (event !is WindowEvent || event.id != WindowEvent.WINDOW_OPENED) return@AWTEventListener
            val dialog = event.window as? JDialog ?: return@AWTEventListener
            if (dialog.owner !== owner) return@AWTEventListener
            try {
                if (dialog.title == "Konfiguration bereinigen") {
                    dialog.contentPane.components.filterIsInstance<JOptionPane>().single().value = option
                } else {
                    check(action.isEnabled)
                    if (fails) {
                        val pane = dialog.contentPane.components.filterIsInstance<JOptionPane>().single()
                        check(pane.messageType == JOptionPane.ERROR_MESSAGE)
                        check(pane.message.toString().endsWith("java.lang.IllegalStateException: test failure"))
                    } else {
                        check(dialog is ConfigurationCleanupStatisticsDialog)
                    }
                    presented.complete(dialog.title)
                    dialog.dispose()
                }
            } catch (failure: Throwable) {
                presented.completeExceptionally(failure)
                dialog.dispose()
            }
        }

        val toolkit = Toolkit.getDefaultToolkit()
        try {
            SwingDispatch.runAndWait {
                toolkit.addAWTEventListener(listener, AWTEvent.WINDOW_EVENT_MASK)
                SwingUtilities.invokeLater { action.actionPerformed(null) }
            }
            val expectedTitle = when {
                fails -> Konstanten.PROGRAMMNAME
                expectedDryRun -> "Konfiguration prüfen"
                else -> "Konfiguration bereinigt"
            }
            assertEquals(expectedTitle, presented.get(10, TimeUnit.SECONDS))
        } finally {
            SwingDispatch.runAndWait {
                toolkit.removeAWTEventListener(listener)
                owner.dispose()
            }
        }
    }
}
