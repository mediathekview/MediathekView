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

package mediathek.daten

import mediathek.tool.GuiFunktionenProgramme
import mediathek.tool.MVMessageDialog
import org.apache.commons.lang3.SystemUtils
import java.awt.Color
import javax.swing.JOptionPane

class DatenPset() {
    val listeProg = ListeProg()
    var name = ""
    var praefixDirekt = ""
    var suffixDirekt = ""
    var farbe: Color? = null
    var zielPfad = ""
    var zielDateiname = ""
    var isThemaAnlegen = true
    private var istAbspielen = false
    private var istSpeichern = false
    private var istButton = false
    private var istAbo = false
    var isLaengeBeschraenken = false
    var isLaengeFieldBeschraenken = false
    var maxLaenge: Int? = null
    var maxLaengeField: Int? = null
    var aufloesung: FilmResolution.Enum? = FilmResolution.Enum.NORMAL
        set(value) {
            field = value ?: FilmResolution.Enum.NORMAL
        }
    var addOn = ""
        internal set
    var beschreibung = ""
    var infoUrl = ""
    private var infodatei = false
    var isSpotlight = SystemUtils.IS_OS_MAC_OSX
    private var subtitle = false
    private var mp4Metadata = false

    val isLabel: Boolean
        get() = listeProg.isEmpty() && name.isNotEmpty()

    val isFreeLine: Boolean
        get() = name.isEmpty()

    /**
     * Return the specified foreground color if present.
     * @return the requested foreground color for the PSet, or null if none is set.
     */
    val foregroundColor: Color?
        get() = farbe

    constructor(name: String?) : this() {
        // neue Pset sind immer gleich Button
        this.name = name.orEmpty()
        istButton = true
    }

    /**
     * Indicate whether a subtitle file should be downloaded.
     * @return true if download, otherwise false.
     */
    fun shouldDownloadSubtitle(): Boolean = subtitle

    /**
     * Indicate wheter an Infofile should be created.
     * @return true for creation, false otherwise
     */
    fun shouldCreateInfofile(): Boolean = infodatei

    fun shouldWriteMp4Metadata(): Boolean = mp4Metadata

    fun setInfodatei(infodatei: Boolean) {
        this.infodatei = infodatei
    }

    fun setSubtitle(subtitle: Boolean) {
        this.subtitle = subtitle
    }

    fun setMp4Metadata(mp4Metadata: Boolean) {
        this.mp4Metadata = mp4Metadata
    }

    fun clearFarbe() {
        farbe = null
    }

    fun addProg(prog: DatenProg) {
        listeProg.addEntry(prog)
    }

    fun getProg(i: Int): DatenProg = listeProg[i]

    fun progsContainPath(): Boolean =
        listeProg.any { prog ->
            prog.switches.contains("**") ||
                prog.switches.contains("%a") ||
                prog.switches.contains("%b")
        }

    fun istAbspielen(): Boolean = istAbspielen

    fun setAbspielen(value: Boolean) {
        istAbspielen = value
    }

    fun istSpeichern(): Boolean = istSpeichern

    fun istButton(): Boolean = istButton

    fun istAbo(): Boolean = istAbo

    fun setSpeichern(set: Boolean) {
        istSpeichern = set
    }

    fun setButton(set: Boolean) {
        istButton = set
    }

    fun setAbo(set: Boolean) {
        istAbo = set
    }

    fun getProgUrl(url: String): DatenProg? {
        if (listeProg.isEmpty()) {
            MVMessageDialog.showMessageDialog(null, "Programme einrichten!", "Kein Programm", JOptionPane.INFORMATION_MESSAGE)
            return null
        }

        return if (listeProg.size == 1) {
            listeProg[0]
        } else {
            listeProg.firstOrNull { prog -> prog.urlTesten(url) } ?: listeProg[listeProg.size - 1]
        }
    }

    fun getZielDateiname(url: String): String {
        val prog = getProgUrl(url)
        var ret = zielDateiname
        if (!checkDownloadDirekt(url) && prog != null && prog.targetFileName.isNotEmpty()) {
            ret = prog.targetFileName
        }
        return ret
    }

    fun copy(): DatenPset =
        DatenPset().also { copy ->
            copy.name = "Kopie-$name"
            copy.praefixDirekt = praefixDirekt
            copy.suffixDirekt = suffixDirekt
            copy.farbe = farbe
            copy.zielPfad = zielPfad
            copy.zielDateiname = zielDateiname
            copy.isThemaAnlegen = isThemaAnlegen
            copy.istSpeichern = istSpeichern
            copy.istButton = istButton
            copy.istAbo = istAbo
            copy.isLaengeBeschraenken = isLaengeBeschraenken
            copy.isLaengeFieldBeschraenken = isLaengeFieldBeschraenken
            copy.maxLaenge = maxLaenge
            copy.maxLaengeField = maxLaengeField
            copy.aufloesung = aufloesung
            copy.addOn = addOn
            copy.beschreibung = beschreibung
            copy.infoUrl = infoUrl
            copy.infodatei = infodatei
            copy.isSpotlight = isSpotlight
            copy.subtitle = subtitle
            copy.mp4Metadata = mp4Metadata
            for (prog in listeProg) {
                copy.addProg(prog.copy())
            }
        }

    fun checkDownloadDirekt(url: String): Boolean =
        (praefixDirekt.isNotEmpty() || suffixDirekt.isNotEmpty()) &&
            GuiFunktionenProgramme.checkPrefix(praefixDirekt, url) &&
            GuiFunktionenProgramme.checkSuffix(suffixDirekt, url)

    override fun toString(): String =
        buildString {
            append("================================================")
            appendLine()
            append("| Programmset")
            appendLine()
            appendLine("| Setname: $name")
            appendLine("| Präfix: $praefixDirekt")
            appendLine("| Suffix: $suffixDirekt")
            appendLine("| Farbe: ${farbe?.let { "${it.red},${it.green},${it.blue}" }.orEmpty()}")
            appendLine("| Zielpfad: $zielPfad")
            appendLine("| Zieldateiname: $zielDateiname")
            appendLine("| Thema anlegen: $isThemaAnlegen")
            appendLine("| Abspielen: $istAbspielen")
            appendLine("| Speichern: $istSpeichern")
            appendLine("| Button: $istButton")
            appendLine("| Abo: $istAbo")
            appendLine("| Länge: $isLaengeBeschraenken")
            appendLine("| Länge Feld: $isLaengeFieldBeschraenken")
            appendLine("| max Länge: ${maxLaenge?.toString().orEmpty()}")
            appendLine("| max Länge Feld: ${maxLaengeField?.toString().orEmpty()}")
            appendLine("| Auflösung: $aufloesung")
            appendLine("| AddOn: $addOn")
            appendLine("| Beschreibung: $beschreibung")
            appendLine("| Url Info: $infoUrl")
            appendLine("| Infodatei: $infodatei")
            appendLine("| Spotlight: $isSpotlight")
            appendLine("| Untertitel: $subtitle")
            appendLine("| MP4-Metadaten: $mp4Metadata")
            for (prog in listeProg) {
                append("|")
                appendLine()
                append(prog)
            }
            append("|_______________________________________________")
            appendLine()
        }
}
