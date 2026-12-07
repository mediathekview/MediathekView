/*
 * Copyright (c) 2026 derreisende77.
 * This code was developed as part of the MediathekView project https://github.com/mediathekview/MediathekView
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */

package mediathek.gui.dialog.add_download

import mediathek.daten.DatenPset
import mediathek.gui.dialog.download.DownloadTargetPathControl
import mediathek.tool.EscapeKeyHandler
import mediathek.tool.FileDialogs
import javax.swing.JFrame
import javax.swing.event.DocumentEvent
import javax.swing.event.DocumentListener

class DialogAddMoreDownload(
    private val parent: JFrame,
    private val pSet: DatenPset,
) : DialogAddMoreDownloadBase(parent) {
    private val targetPathControl = DownloadTargetPathControl(jComboBoxPath)
    private val orgPfad: String
    private var addAll = false
    private var cancel = false
    private var info = false
    private var subtitle = false
    private var startImmediately = false

    init {
        chkSubtitle.configureDownloadSubtitleCheckBox()
        chkSubtitle.isSelected = pSet.shouldDownloadSubtitle()
        subtitle = chkSubtitle.isSelected
        chkSubtitle.addActionListener { subtitle = chkSubtitle.isSelected }

        chkInfo.isSelected = pSet.shouldCreateInfofile()
        info = chkInfo.isSelected
        chkInfo.addActionListener { info = chkInfo.isSelected }

        targetPathControl.bindShowLastUsedPath(jCheckBoxPfadSpeichern)

        btnChange.addActionListener { dispose() }
        btnStartImmediately.addActionListener {
            addAll = true
            startImmediately = true
            dispose()
        }
        btnQueueDownloads.addActionListener {
            addAll = true
            startImmediately = false
            dispose()
        }
        btnCancel.addActionListener {
            cancel = true
            dispose()
        }

        targetPathControl.bindDirectoryChooser(jButtonPath) { initialPath ->
            FileDialogs.chooseDirectoryLocation(parent, "Film speichern", initialPath)
        }
        targetPathControl.bindClearHistory(jButtonDelPath) { pSet.zielPfad }
        targetPathControl.loadHistory(pSet.zielPfad)
        orgPfad = pSet.zielPfad
        targetPathControl.editor.isOpaque = true
        targetPathControl.editor.document.addDocumentListener(object : DocumentListener {
            override fun insertUpdate(e: DocumentEvent) = targetPathControl.showPathValidation()
            override fun removeUpdate(e: DocumentEvent) = targetPathControl.showPathValidation()
            override fun changedUpdate(e: DocumentEvent) = targetPathControl.showPathValidation()
        })

        EscapeKeyHandler.installHandler(this) {
            cancel = true
            dispose()
        }

        rootPane.defaultButton = btnStartImmediately
        pack()
    }

    fun wasCancelled(): Boolean = cancel

    fun showDialog(): DialogResult {
        isVisible = true
        return DialogResult(addAll, info, subtitle, path, startImmediately)
    }

    private val path: String
        get() = jComboBoxPath.model.selectedItem?.toString().orEmpty().ifEmpty { pSet.zielPfad }

    override fun dispose() {
        targetPathControl.saveHistory(orgPfad)
        super.dispose()
    }

    class DialogResult(
        private val addAllWithDefaults: Boolean,
        private val info: Boolean,
        private val subtitle: Boolean,
        private val path: String,
        private val startImmediately: Boolean,
    ) {
        fun addAllWithDefaults(): Boolean = addAllWithDefaults

        fun info(): Boolean = info

        fun subtitle(): Boolean = subtitle

        fun path(): String = path

        fun startImmediately(): Boolean = startImmediately
    }
}
