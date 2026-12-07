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

package mediathek.gui.tabs.tab_downloads

import ca.odell.glazedlists.BasicEventList
import ca.odell.glazedlists.TransactionList
import ca.odell.glazedlists.event.ListEvent
import ca.odell.glazedlists.gui.AdvancedTableFormat
import ca.odell.glazedlists.swing.DefaultEventTableModel
import mediathek.controller.DownloadColumn
import mediathek.controller.starter.DownloadProgressText
import mediathek.controller.starter.DownloadRunState
import mediathek.daten.DatenDownload
import javax.swing.SwingUtilities

internal class DownloadsTableModel private constructor(
    private val rows: TransactionList<DownloadTableRow>,
) : DefaultEventTableModel<DownloadTableRow>(rows, DownloadTableFormat) {
    constructor() : this(TransactionList(BasicEventList<DownloadTableRow>()))

    fun downloadAt(modelRow: Int): DatenDownload = getElementAt(modelRow).download

    fun reload(downloads: Iterable<DatenDownload>, filter: DownloadListFilter) {
        replaceRows(downloads.filter { it.matches(filter) })
    }

    fun replaceRows(downloads: List<DatenDownload>) {
        check(SwingUtilities.isEventDispatchThread())
        rows.withTransaction {
            clear()
            addAll(downloads.map(::DownloadTableRow))
        }
    }

    // One replacement event keeps JTable's sorter in sync with the final snapshot.
    override fun handleListChange(listChanges: ListEvent<DownloadTableRow>) {
        fireTableDataChanged()
    }

    fun updateProgress() {
        check(SwingUtilities.isEventDispatchThread())
        for ([index, row] in rows.withIndex()) {
            if (row.download.runtime.runState?.isRunning == true) {
                row.updateProgress()
                for (column in progressColumns) {
                    fireTableCellUpdated(index, column.index)
                }
            }
        }
    }

    private fun DatenDownload.matches(filter: DownloadListFilter): Boolean {
        if (isDeferred) {
            return false
        }

        val isAbo = isFromAbo
        if (filter.onlyAbos && !isAbo) {
            return false
        }
        if (filter.onlyDownloads && isAbo) {
            return false
        }

        val notStarted = notStarted()
        if (filter.onlyNotStarted && !notStarted) {
            return false
        }
        if (filter.onlyStarted && notStarted) {
            return false
        }

        if (filter.onlyWaiting && !isWaiting) {
            return false
        }
        if (filter.onlyRun && !running()) {
            return false
        }
        if (filter.onlyFinished && !isFinished) {
            return false
        }
        return true
    }

    private companion object {
        val progressColumns = listOf(
            DownloadColumn.REMAINING_TIME, DownloadColumn.BANDWIDTH, DownloadColumn.PROGRESS, DownloadColumn.SIZE,
        )
    }
}

private object DownloadTableFormat : AdvancedTableFormat<DownloadTableRow> {
    override fun getColumnCount(): Int = DownloadColumn.COUNT

    override fun getColumnName(column: Int): String = DownloadColumn.fromIndex(column).title

    override fun getColumnClass(column: Int): Class<*> = DownloadColumn.fromIndex(column).valueType

    // Sorting is handled by JTable's existing tri-state sorter.
    override fun getColumnComparator(column: Int): Comparator<*>? = null

    override fun getColumnValue(baseObject: DownloadTableRow, column: Int): Any {
        val download = baseObject.download
        val descriptor = DownloadColumn.fromIndex(column)
        return descriptor.valueFrom(download) ?: when (descriptor) {
            DownloadColumn.NUMBER -> download.nr
            DownloadColumn.FILM_NUMBER -> download.film?.filmNr ?: 0
            DownloadColumn.DATE -> download.datumFilm
            DownloadColumn.REMAINING_TIME -> baseObject.remainingTime
            DownloadColumn.BANDWIDTH -> baseObject.bandwidth
            DownloadColumn.PROGRESS -> baseObject.progress
            DownloadColumn.SIZE -> download.runtime.filmSize
            DownloadColumn.REF -> download
            else -> ""
        }
    }
}

internal class DownloadTableRow(val download: DatenDownload) {
    var remainingTime = download.textRestzeit
        private set
    var bandwidth = download.textBandbreite
        private set
    var progress = progressText()
        private set

    fun updateProgress() {
        remainingTime = download.textRestzeit
        bandwidth = download.textBandbreite
        progress = progressText()
    }

    private fun progressText(): String {
        val state = download.runtime.runState ?: return ""
        if (state.percent in 2 until DownloadRunState.PROGRESS_FERTIG) {
            return "${state.percent / 10.0}%".padStart(5, '0')
        }
        return DownloadProgressText.getTextProgress(download.isDownloadManager, state)
    }
}
