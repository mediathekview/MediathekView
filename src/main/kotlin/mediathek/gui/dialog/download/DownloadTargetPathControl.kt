package mediathek.gui.dialog.download

import mediathek.config.Konstanten
import mediathek.config.MVColor
import mediathek.config.application.ApplicationConfiguration
import mediathek.tool.FilenameUtils
import mediathek.tool.SVGIconUtilities
import java.io.File
import javax.swing.DefaultComboBoxModel
import javax.swing.JButton
import javax.swing.JCheckBox
import javax.swing.JComboBox
import javax.swing.SwingUtilities
import javax.swing.UIManager
import javax.swing.text.JTextComponent

/** Shares path history and editor behavior across the download forms. */
internal class DownloadTargetPathControl(
    private val comboBox: JComboBox<String>,
    private val configuration: ApplicationConfiguration = ApplicationConfiguration.getInstance(),
) {
    val editor: JTextComponent
        get() = comboBox.editor.editorComponent as JTextComponent

    fun loadHistory(defaultPath: String, showLastUsedPath: Boolean = configuration.showLastUsedDownloadPath) {
        val paths = linkedSetOf<String>()
        if (!showLastUsedPath && defaultPath.isNotEmpty()) {
            paths.add(defaultPath)
        }
        val savedPaths = configuration.savedDownloadTargetPaths
        if (savedPaths.isNotEmpty()) {
            paths.addAll(savedPaths.split("<>"))
        }
        if (defaultPath.isNotEmpty()) {
            paths.add(defaultPath)
        }
        comboBox.model = DefaultComboBoxModel(paths.toTypedArray())
    }

    fun saveHistory(defaultPath: String) {
        val paths = linkedSetOf<String>()
        val selected = comboBox.selectedItem?.toString().orEmpty()
        if (selected != defaultPath || configuration.showLastUsedDownloadPath) {
            paths.add(selected)
        }
        for (index in 0 until comboBox.itemCount) {
            val path = comboBox.getItemAt(index)
            if (path != defaultPath) {
                paths.add(path)
            }
        }
        if (paths.isNotEmpty()) {
            configuration.savedDownloadTargetPaths =
                paths.filter(String::isNotEmpty).take(Konstanten.MAX_PFADE_DIALOG_DOWNLOAD).joinToString("<>")
        }
    }

    fun bindClearHistory(button: JButton, defaultPath: () -> String) {
        button.icon = SVGIconUtilities.createSVGIcon("icons/fontawesome/trash-can.svg")
        button.addActionListener {
            configuration.savedDownloadTargetPaths = ""
            comboBox.model = DefaultComboBoxModel(arrayOf(defaultPath()))
        }
    }

    fun bindShowLastUsedPath(checkBox: JCheckBox) {
        checkBox.isSelected = configuration.showLastUsedDownloadPath
        checkBox.addActionListener {
            configuration.showLastUsedDownloadPath = checkBox.isSelected
        }
    }

    fun bindDirectoryChooser(
        button: JButton,
        deferSelection: Boolean = false,
        chooseDirectory: (String) -> File?,
    ) {
        button.icon = SVGIconUtilities.createSVGIcon("icons/fontawesome/folder-open.svg")
        button.addActionListener {
            val path = chooseDirectory(comboBox.selectedItem?.toString().orEmpty())?.absolutePath
                ?: return@addActionListener
            val selectDirectory = Runnable {
                comboBox.addItem(path)
                comboBox.selectedItem = path
            }
            if (deferSelection) {
                SwingUtilities.invokeLater(selectDirectory)
            } else {
                selectDirectory.run()
            }
        }
    }

    fun showPathValidation(path: String = editor.text) {
        editor.showDownloadTargetValidation(isPath = true, value = path)
    }
}

internal fun JTextComponent.showDownloadTargetValidation(isPath: Boolean, value: String = text) {
    background = if (value == FilenameUtils.checkFilenameForIllegalCharacters(value, isPath)) {
        UIManager.getColor("TextField.background")
    } else {
        MVColor.DOWNLOAD_FEHLER.color
    }
}
