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

package mediathek.gui.dialogEinstellungen.pset

import ca.odell.glazedlists.gui.AdvancedTableFormat
import mediathek.daten.DatenProg

internal enum class ProgramColumn(
    val title: String,
    val value: (DatenProg) -> Any,
    val preferredWidth: Int = 150,
    val isFlag: Boolean = false,
) {
    NAME("Beschreibung", DatenProg::name),
    TARGET_FILE_NAME("Zieldateiname", DatenProg::targetFileName),
    PROGRAM_PATH("Programm", DatenProg::programPath),
    SWITCHES("Schalter", DatenProg::switches),
    PREFIX("Präfix", DatenProg::prefix, preferredWidth = 75),
    SUFFIX("Suffix", DatenProg::suffix, preferredWidth = 75),
    RESTART("Restart", DatenProg::isRestart, preferredWidth = 75, isFlag = true),
    DOWNLOAD_MANAGER("Downloadmanager", DatenProg::isDownloadManager, preferredWidth = 75, isFlag = true),
}

internal class ProgramTableFormat : AdvancedTableFormat<DatenProg> {
    private val booleanComparator = Comparator<Boolean?> { first, second -> compareValues(first, second) }
    private val stringComparator = Comparator<String?> { first, second -> compareValues(first, second) }

    override fun getColumnCount(): Int = ProgramColumn.entries.size

    override fun getColumnName(column: Int): String = ProgramColumn.entries[column].title

    override fun getColumnClass(column: Int): Class<*> =
        if (ProgramColumn.entries[column].isFlag) Boolean::class.javaObjectType else Any::class.java

    override fun getColumnComparator(column: Int): Comparator<*> =
        if (ProgramColumn.entries[column].isFlag) booleanComparator else stringComparator

    override fun getColumnValue(baseObject: DatenProg, column: Int): Any =
        ProgramColumn.entries[column].value(baseObject)
}
