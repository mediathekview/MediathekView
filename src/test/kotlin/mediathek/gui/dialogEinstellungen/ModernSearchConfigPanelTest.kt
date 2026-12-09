package mediathek.gui.dialogEinstellungen

import mediathek.config.application.ApplicationConfiguration
import mediathek.gui.dialogEinstellungen.allgemein.ModernSearchConfigPanel
import mediathek.gui.dialogEinstellungen.allgemein.SearchConfigPanel
import mediathek.gui.tabs.tab_film.search.LuceneSearchField
import mediathek.gui.tabs.tab_film.search.SearchField
import org.junit.jupiter.api.Assertions.assertArrayEquals
import org.junit.jupiter.api.Assertions.assertEquals
import org.junit.jupiter.api.Assertions.assertFalse
import org.junit.jupiter.api.Assumptions.assumeFalse
import org.junit.jupiter.api.Test
import java.awt.GraphicsEnvironment
import java.awt.Window
import java.awt.event.ActionEvent
import javax.swing.AbstractAction
import javax.swing.Action
import javax.swing.JCheckBox
import javax.swing.JFrame
import javax.swing.SwingUtilities

internal class ModernSearchConfigPanelTest {
    @Test
    fun `syntax highlighting checkbox updates an existing search field and preserves selection`() {
        assumeFalse(GraphicsEnvironment.isHeadless(), "Mounted search field requires a display")
        val config = ApplicationConfiguration.getInstance()
        val previous = config.luceneSyntaxHighlightingEnabled
        try {
            config.luceneSyntaxHighlightingEnabled = true
            SwingUtilities.invokeAndWait {
                val owner = JFrame()
                try {
                    val field = LuceneSearchField(object : SearchField.Host {
                        override val showLuceneTutorialAction: Action = object : AbstractAction() {
                            override fun actionPerformed(event: ActionEvent) = Unit
                        }

                        override fun ownerWindow(): Window = owner
                        override fun loadTable() = error("Highlighting must not load the table")
                        override fun loadTable(fromSearchField: Boolean) = loadTable()
                    })
                    owner.add(field)
                    owner.pack()
                    field.text = """titel:"heute journal" AND sender:zdf"""
                    field.caret.isSelectionVisible = true
                    field.select(8, 13)
                    val selection = field.highlighter.highlights.single {
                        it.startOffset == 8 && it.endOffset == 13
                    }

                    val checkbox = ModernSearchConfigPanel().components.filterIsInstance<JCheckBox>()
                        .single { it.name == "luceneSyntaxHighlighting" }
                    checkbox.doClick()
                    assertFalse(config.luceneSyntaxHighlightingEnabled)
                    assertArrayEquals(arrayOf(selection), field.highlighter.highlights)

                    checkbox.doClick()
                    assertEquals(5, field.highlighter.highlights.size)
                    assertEquals(8, field.selectionStart)
                    assertEquals(13, field.selectionEnd)
                } finally {
                    owner.dispose()
                }
            }
        } finally {
            config.luceneSyntaxHighlightingEnabled = previous
        }
    }

    @Test
    fun `history checkbox reflects and updates the persisted choice`() {
        val config = ApplicationConfiguration.getInstance()
        val previous = config.useLruSearchHistory
        try {
            for (initial in listOf(false, true)) {
                config.useLruSearchHistory = initial
                SwingUtilities.invokeAndWait {
                    val panel = SearchConfigPanel()
                    val modernSearch = panel.components.filterIsInstance<ModernSearchConfigPanel>().single()
                    assertFalse(modernSearch.components.any { it.name == "useLruSearchHistory" })
                    val checkbox = panel.components.filterIsInstance<JCheckBox>()
                        .single { it.name == "useLruSearchHistory" }
                    assertEquals(initial, checkbox.isSelected)
                    checkbox.doClick()
                    assertEquals(!initial, config.useLruSearchHistory)
                }
            }
        } finally {
            config.useLruSearchHistory = previous
        }
    }
}
