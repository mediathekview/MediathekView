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

import mediathek.controller.starter.RuntimeExec
import mediathek.tool.GuiFunktionenProgramme

class DatenProg(
    var name: String = "",
    var programPath: String = "",
    var switches: String = "",
    isRestart: Boolean = false,
    isDownloadManager: Boolean = false,
) {
    var targetFileName: String = ""
    var prefix: String = ""
    var suffix: String = ""

    var isRestart: Boolean = isRestart
        set(value) {
            field = value
            legacyRestartText = null
        }

    var isDownloadManager: Boolean = isDownloadManager
        set(value) {
            field = value
            legacyDownloadManagerText = null
        }

    // Keep imported flag spelling (including empty template flags) until the flag is edited.
    private var legacyRestartText: String? = null
    private var legacyDownloadManagerText: String? = null

    internal var restartXmlValue: String
        get() = legacyRestartText ?: isRestart.toString()
        set(value) {
            isRestart = value.toBoolean()
            legacyRestartText = value
        }

    internal var downloadManagerXmlValue: String
        get() = legacyDownloadManagerText ?: isDownloadManager.toString()
        set(value) {
            isDownloadManager = value.toBoolean()
            legacyDownloadManagerText = value
        }

    fun copy(): DatenProg =
        DatenProg(name, programPath, switches, isRestart, isDownloadManager).also {
            it.targetFileName = targetFileName
            it.prefix = prefix
            it.suffix = suffix
            it.legacyRestartText = legacyRestartText
            it.legacyDownloadManagerText = legacyDownloadManagerText
        }

    fun urlTesten(url: String?): Boolean =
        url != null &&
            GuiFunktionenProgramme.checkPrefix(prefix, url) &&
            GuiFunktionenProgramme.checkSuffix(suffix, url)

    val programmAufruf: String
        get() = "$programPath $switches"

    val programmAufrufArray: String
        get() = buildString {
            append(programPath)
            for (switch in switches.split(" ")) {
                append(RuntimeExec.TRENNER_PROG_ARRAY)
                append(switch)
            }
        }

    override fun toString(): String =
        listOf(
            "| ***|Beschreibung: $name",
            "|    |Zieldateiname: $targetFileName",
            "|    |Programm: $programPath",
            "|    |Schalter: $switches",
            "|    |Präfix: $prefix",
            "|    |Suffix: $suffix",
            "|    |Restart: $restartXmlValue",
            "|    |Downloadmanager: $downloadManagerXmlValue",
        ).joinToString(System.lineSeparator(), postfix = System.lineSeparator())

    companion object {
        fun makeProgAufrufArray(pArray: String): String =
            pArray.split(RuntimeExec.TRENNER_PROG_ARRAY)
                .joinToString(separator = " ")
                .trim()
    }
}
