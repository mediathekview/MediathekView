package mediathek.gui.dialog.lucene_tutorial

import com.formdev.flatlaf.FlatDarkLaf
import com.formdev.flatlaf.FlatLightLaf
import mediathek.config.Konstanten
import mediathek.swing.SwingDispatch
import org.junit.jupiter.api.Assertions.assertEquals
import org.junit.jupiter.api.Assertions.assertNotEquals
import org.junit.jupiter.api.Assertions.assertTrue
import org.junit.jupiter.api.Assumptions.assumeFalse
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.ValueSource
import java.awt.GraphicsEnvironment
import javax.swing.JEditorPane
import javax.swing.JFrame
import javax.swing.JScrollPane
import javax.swing.SwingUtilities
import javax.swing.UIManager

internal class LuceneTutorialDialogTest {
    @ParameterizedTest
    @ValueSource(strings = [Konstanten.PFAD_LUCENE_TUTORIAL_MARKDOWN, Konstanten.PFAD_AUDIOTHEK_SUCHE_HILFE_MARKDOWN])
    fun `switching themes preserves selected help text and caret direction`(resource: String) {
        assumeFalse(GraphicsEnvironment.isHeadless(), "Help dialog requires a display")
        SwingDispatch.runAndWait {
            val previousTheme = UIManager.getLookAndFeel()
            val owner = JFrame()
            try {
                UIManager.setLookAndFeel(FlatLightLaf())
                val dialog = LuceneTutorialDialog(owner, markdownResourcePath = resource)
                try {
                    val scrollPane = dialog.contentPane.components.filterIsInstance<JScrollPane>().single()
                    val help = scrollPane.viewport.view as JEditorPane
                    val text = help.document.getText(0, help.document.length)
                    val selectedText = "Suchfeld"
                    val start = text.indexOf(selectedText)
                    assertTrue(start > 0)
                    val end = start + selectedText.length
                    help.caret.isSelectionVisible = true
                    help.caret.setDot(end)
                    help.caret.moveDot(start)
                    val lightBackground = help.background

                    for (theme in listOf(FlatDarkLaf(), FlatLightLaf())) {
                        UIManager.setLookAndFeel(theme)
                        SwingUtilities.updateComponentTreeUI(dialog)
                        if (theme.isDark) {
                            assertNotEquals(lightBackground, help.background)
                        } else {
                            assertEquals(lightBackground, help.background)
                        }
                        assertEquals(selectedText, help.selectedText)
                        assertEquals(start, help.caret.dot)
                        assertEquals(end, help.caret.mark)
                        assertTrue(help.caret.isSelectionVisible)
                    }
                } finally {
                    dialog.dispose()
                }
            } finally {
                owner.dispose()
                UIManager.setLookAndFeel(previousTheme)
            }
        }
    }
}
