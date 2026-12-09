package mediathek.gui.dialogEinstellungen.allgemein

import mediathek.config.application.ApplicationConfiguration
import mediathek.gui.messages.LuceneSyntaxHighlightingChangedEvent
import mediathek.tool.MessageBus
import net.miginfocom.layout.CC
import javax.swing.JCheckBox

class ModernSearchConfigPanel : ModernSearchConfigPanelBase() {
    init {
        val applicationConfiguration = ApplicationConfiguration.getInstance()

        cbActivateModernSearch.isSelected = applicationConfiguration.useModernSearch
        cbActivateModernSearch.addActionListener {
            applicationConfiguration.useModernSearch = cbActivateModernSearch.isSelected
        }

        val syntaxHighlighting = JCheckBox("Lucene-Syntax im Suchfeld farblich hervorheben").apply {
            name = "luceneSyntaxHighlighting"
            isSelected = applicationConfiguration.luceneSyntaxHighlightingEnabled
            addActionListener {
                applicationConfiguration.luceneSyntaxHighlightingEnabled = isSelected
                MessageBus.messageBus.publish(LuceneSyntaxHighlightingChangedEvent())
            }
        }
        add(syntaxHighlighting, CC().cell(0, 2))
    }
}
