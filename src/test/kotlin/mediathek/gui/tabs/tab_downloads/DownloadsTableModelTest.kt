package mediathek.gui.tabs.tab_downloads

import mediathek.controller.DownloadColumn
import mediathek.controller.starter.DownloadRunState
import mediathek.controller.starter.StartStatus
import mediathek.daten.DatenDownload
import org.junit.jupiter.api.Assertions.assertEquals
import org.junit.jupiter.api.Assertions.assertSame
import org.junit.jupiter.api.Test
import javax.swing.JTable
import javax.swing.SwingUtilities
import javax.swing.event.TableModelEvent

class DownloadsTableModelTest {
    @Test
    fun `reload replaces rows and applies filters in queue order`() = SwingUtilities.invokeAndWait {
        val model = DownloadsTableModel()
        val finished = download(StartStatus.FINISHED, abo = true)
        val running = download(StartStatus.RUNNING, abo = true)
        val deferred = download(StartStatus.RUNNING, abo = true).apply { isDeferred = true }
        val manual = download(StartStatus.RUNNING)
        val next = download(StartStatus.RUNNING, abo = true)
        val queue = listOf(finished, running, deferred, manual, next)

        model.reload(queue, allDownloads)
        assertEquals(listOf(finished, running, manual, next), model.downloads())

        model.reload(queue, allDownloads.copy(onlyAbos = true, onlyRun = true))
        assertEquals(listOf(running, next), model.downloads())
    }

    @Test
    fun `progress refresh only updates running rows and leaves selection in place`() = SwingUtilities.invokeAndWait {
        val running = download(StartStatus.RUNNING)
        val waiting = download(StartStatus.INITIALIZED)
        val model = DownloadsTableModel()
        model.reload(listOf(running, waiting), allDownloads)
        val table = JTable(model)
        table.setRowSelectionInterval(1, 1)
        val waitingProgress = model.getValueAt(1, DownloadColumn.PROGRESS.index)
        val events = mutableListOf<TableModelEvent>()
        model.addTableModelListener { events += it }

        running.runtime.runState!!.apply {
            percent = 425
            restSekunden = 23
            bandbreite = 2048
        }
        waiting.runtime.runState!!.percent = 600
        model.updateProgress()

        assertEquals("42.5%", model.getValueAt(0, DownloadColumn.PROGRESS.index))
        assertEquals(running.textRestzeit, model.getValueAt(0, DownloadColumn.REMAINING_TIME.index))
        assertEquals(running.textBandbreite, model.getValueAt(0, DownloadColumn.BANDWIDTH.index))
        assertSame(running.runtime.filmSize, model.getValueAt(0, DownloadColumn.SIZE.index))
        assertEquals(waitingProgress, model.getValueAt(1, DownloadColumn.PROGRESS.index))
        assertEquals(listOf(running, waiting), model.downloads())
        assertEquals(1, table.selectedRow)
        assertEquals(
            listOf(DownloadColumn.REMAINING_TIME, DownloadColumn.BANDWIDTH, DownloadColumn.PROGRESS, DownloadColumn.SIZE)
                .map { Triple(TableModelEvent.UPDATE, 0..0, it.index) },
            events.map { Triple(it.type, it.firstRow..it.lastRow, it.column) },
        )
    }

    @Test
    fun `model exposes live values and column types even when the column is hidden`() = SwingUtilities.invokeAndWait {
        val download = download(StartStatus.INITIALIZED, abo = true)
        val model = DownloadsTableModel()
        model.reload(listOf(download), allDownloads)
        download.sender = "ZDF"
        download.aboName = "Daily Abo"

        assertEquals(DownloadColumn.COUNT, model.columnCount)
        assertEquals("Größe [MB]", model.getColumnName(DownloadColumn.SIZE.index))
        assertEquals(Boolean::class.javaObjectType, model.getColumnClass(DownloadColumn.DEFERRED.index))
        assertEquals("Daily Abo", model.getValueAt(0, DownloadColumn.ABO.index))
        assertEquals("ZDF", model.getValueAt(0, DownloadColumn.SENDER.index))
        assertSame(download, model.downloadAt(0))
    }

    private fun download(status: StartStatus, abo: Boolean = false) = DatenDownload().apply {
        if (abo) aboName = "Abo"
        runtime.runState = DownloadRunState().apply { this.status = status }
    }

    private fun DownloadsTableModel.downloads() = (0 until rowCount).map { getValueAt(it, DownloadColumn.REF.index) }

    private companion object {
        val allDownloads = DownloadListFilter(
            onlyAbos = false,
            onlyDownloads = false,
            onlyNotStarted = false,
            onlyStarted = false,
            onlyWaiting = false,
            onlyRun = false,
            onlyFinished = false,
        )
    }
}
