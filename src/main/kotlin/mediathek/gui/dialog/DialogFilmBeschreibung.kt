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

package mediathek.gui.dialog

import kotlinx.coroutines.*
import kotlinx.coroutines.swing.Swing
import mediathek.config.Konstanten
import mediathek.config.StandardLocations
import mediathek.config.application.ApplicationConfiguration
import mediathek.daten.DatenFilm
import mediathek.daten.ProgramSetRepository
import mediathek.tool.*
import okhttp3.HttpUrl.Companion.toHttpUrlOrNull
import org.apache.logging.log4j.LogManager
import java.io.IOException
import java.nio.file.Path
import javax.swing.JFrame
import javax.swing.JOptionPane

class DialogFilmBeschreibung(
    parent: JFrame?,
    private val programSets: ProgramSetRepository,
    private val datenFilm: DatenFilm,
    private val replacementRules: ReplacementRules,
) : DialogFilmBeschreibungBase(parent) {
    private val dialogScope = CoroutineScope(SupervisorJob() + Dispatchers.Swing)

    init {
        title = TITLE
        if (parent != null) {
            setLocationRelativeTo(parent)
        }

        EscapeKeyHandler.installHandler(this) { dispose() }

        jTextArea1.text = datenFilm.description
        jTextFieldTitel.text = datenFilm.title

        jButtonOk.addActionListener {
            datenFilm.description = jTextArea1.text
            dispose()
        }

        jButtonHilfe.icon = SVGIconUtilities.createSVGIcon("icons/fontawesome/circle-question.svg")
        jButtonHilfe.addActionListener {
            JOptionPane.showMessageDialog(
                this,
                HELP_MESSAGE,
                Konstanten.PROGRAMMNAME,
                JOptionPane.INFORMATION_MESSAGE,
            )
        }

        jButtonSpeichern.addActionListener { saveInfoFile() }
    }

    override fun dispose() {
        dialogScope.cancel()
        super.dispose()
    }

    private fun saveInfoFile() {
        datenFilm.description = jTextArea1.text

        val destinationPath = buildDestinationPath()
        val destinationFile = FileDialogs.chooseSaveFileLocation(this, "Infos speichern", destinationPath)
            ?: return
        val path = destinationFile.toPath()

        jButtonSpeichern.isEnabled = false
        dialogScope.launch {
            try {
                writeInfoFile(path)
                JOptionPane.showMessageDialog(
                    this@DialogFilmBeschreibung,
                    "Infodatei wurde erfolgreich geschrieben.",
                    Konstanten.PROGRAMMNAME,
                    JOptionPane.INFORMATION_MESSAGE,
                )
            } catch (ex: IOException) {
                SwingErrorDialog.showExceptionMessage(
                    this@DialogFilmBeschreibung,
                    "Ein unbekannter Fehler ist aufgetreten!",
                    ex,
                )
                logger.error("Ziel: {}", path.toAbsolutePath().toString(), ex)
            } catch (ex: CancellationException) {
                throw ex
            } finally {
                jButtonSpeichern.isEnabled = true
            }
        }
    }

    private suspend fun writeInfoFile(path: Path) = withContext(Dispatchers.IO) {
        val url = datenFilm.urlNormalQuality.toHttpUrlOrNull()
            ?: throw IOException("Cannot write info file for invalid download URL: ${datenFilm.urlNormalQuality}")
        MVInfoFile().writeInfoFile(datenFilm, path, url)
    }

    private fun buildDestinationPath(): String {
        val applicationConfiguration = ApplicationConfiguration.getInstance()
        val title = FilenameUtils.replaceEmptyFilename(
            datenFilm.title,
            false,
            replacementRules.takeIf { applicationConfiguration.useFilenameReplaceTable },
            applicationConfiguration.onlyAsciiFilenames,
        )
        val saveProgramSets = programSets.list.listeSpeichern
        val targetPath = if (saveProgramSets.isEmpty()) {
            StandardLocations.getStandardDownloadPath()
        } else {
            saveProgramSets[0].zielPfad.ifEmpty { StandardLocations.getStandardDownloadPath() }
        }
        val fileName = if (title.isEmpty()) {
            "${datenFilm.sender.replace(" ", "-")}$SUFFIX"
        } else {
            "$title$SUFFIX"
        }

        return GuiFunktionen.addsPfad(targetPath, fileName)
    }

    private companion object {
        private val logger = LogManager.getLogger()
        private const val TITLE = "Beschreibung ändern"
        private const val SUFFIX = ".txt"
        private const val HELP_MESSAGE = """
            Diese Funktion richtet sich z.B. an Benutzer,welche eine angepasste Beschreibung der Sendung in Form der Infodatei ("Filmname.txt") anlegen und durch Drittprogramme einlesen lassen wollen.

            Achtung: Diese Änderungen gehen nach dem Neuladen einer Filmliste verloren.
        """.trimIndent()
    }
}
