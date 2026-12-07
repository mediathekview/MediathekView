package mediathek.gui.tabs.tab_downloads

import mediathek.config.Daten
import mediathek.config.application.ApplicationConfiguration
import mediathek.controller.DownloadColumn
import mediathek.daten.DatenDownload
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.io.TempDir
import org.mockito.Mockito.mock
import java.nio.file.Path
import java.util.concurrent.ScheduledFuture
import javax.swing.JCheckBoxMenuItem
import javax.swing.JMenuItem
import javax.swing.RowSorter
import javax.swing.SortOrder
import javax.swing.SwingUtilities

class DownloadsTableTest {
    @TempDir
    lateinit var directory: Path

    @Test
    fun `legacy column settings round trip through XML including hidden widths and descending sort`() = SwingUtilities.invokeAndWait {
        val configuration = configuration()
        val widths = DownloadColumn.entries.map {
            when (it) {
                DownloadColumn.TITLE -> 322
                DownloadColumn.REF, DownloadColumn.SENDER -> 0
                else -> 75
            }
        }
        val order = listOf(DownloadColumn.TITLE.index) +
            DownloadColumn.entries.map { it.index }.filterNot { it == DownloadColumn.TITLE.index }
        val legacy = "${widths.joinToString(",")}|${order.joinToString(",")}|${DownloadColumn.TITLE.index}|DESCENDING"
        configuration.downloadTableColumnConfiguration = legacy
        configuration.downloadTableShowSenderIcons = false
        configuration.downloadTableLineBreak = false
        configuration.writeConfiguration()

        val reloaded = configuration()
        val table = DownloadsTable({ true }, reloaded)
        assertEquals(order, (0 until table.columnCount).map(table::convertColumnIndexToModel))
        assertEquals(widths, DownloadColumn.entries.map { table.widthOf(it) })
        assertEquals(listOf(RowSorter.SortKey(DownloadColumn.TITLE.index, SortOrder.DESCENDING)), table.rowSorter.sortKeys)
        assertFalse(table.showSenderIcons)
        assertFalse(table.lineBreak)
        table.saveSettings()
        reloaded.writeConfiguration()
        assertEquals(legacy, configuration().downloadTableColumnConfiguration)

        val menu = table.tableHeader.componentPopupMenu
        val sender = menu.components.filterIsInstance<JCheckBoxMenuItem>().single { it.text == DownloadColumn.SENDER.title }
        assertFalse(sender.isSelected)
        sender.doClick()
        assertEquals(100, table.widthOf(DownloadColumn.SENDER))
        assertEquals(10, table.columnModel.getColumn(table.convertColumnIndexToView(DownloadColumn.SENDER.index)).minWidth)
        val reset = menu.components.filterIsInstance<JMenuItem>().single { it.text == "Spalten zurücksetzen" }
        reset.doClick()
        assertEquals(DownloadColumn.TITLE.index, table.convertColumnIndexToView(DownloadColumn.TITLE.index))
        assertEquals(250, table.widthOf(DownloadColumn.TITLE))
        assertEquals(0, table.widthOf(DownloadColumn.REF))
        assertTrue(table.rowSorter.sortKeys.isEmpty())
    }

    @Test
    fun `reload retains selected download identities after sorting filtering and row removal`() = SwingUtilities.invokeAndWait {
        val table = DownloadsTable({ true }, configuration())
        val alpha = download("A")
        val beta = download("B").apply { aboName = "Abo" }
        val gamma = download("C").apply { aboName = "Abo" }
        table.reload(listOf(gamma, alpha, beta), allDownloads)
        table.rowSorter.toggleSortOrder(DownloadColumn.TITLE.index)
        table.setRowSelectionInterval(0, 1)
        assertEquals(listOf(alpha, beta), table.selectedDownloads())

        table.reload(listOf(beta, gamma, alpha), allDownloads.copy(onlyAbos = true))
        assertEquals(listOf(beta), table.selectedDownloads())
        assertEquals(listOf(beta, gamma), table.downloadsInView())

        table.reload(listOf(gamma), allDownloads)
        assertEquals(emptyList<DatenDownload>(), table.selectedDownloads())
    }

    @Test
    fun `dropping a sorted filtered multi-selection reorders visible queue slots only`() = SwingUtilities.invokeAndWait {
        val services = Daten().downloads
        try {
            val a = download("A").apply { aboName = "Abo" }
            val b = download("B").apply { aboName = "Abo" }
            val c = download("C").apply { aboName = "Abo" }
            val d = download("D").apply { aboName = "Abo" }
            val hidden = download("hidden")
            val queue = listOf(d, hidden, b, a, c)
            queue.forEach(services::addLoadedDownload)
            val filter = allDownloads.copy(onlyAbos = true)
            val table = DownloadsTable(services::reorderVisibleDownloads, configuration())
            table.reload(services.queuedDownloads(), filter)
            table.rowSorter.toggleSortOrder(DownloadColumn.TITLE.index)
            assertEquals(listOf(a, b, c, d), table.downloadsInView())
            table.setRowSelectionInterval(0, 0)
            table.addRowSelectionInterval(2, 2)

            assertTrue(table.moveDraggedDownloads(table.rowCount, table.selectedDownloads()))

            assertEquals(listOf(b, hidden, d, a, c), services.queuedDownloads())
            assertEquals(listOf(b, d, a, c), table.downloadsInView())
            assertEquals(listOf(a, c), table.selectedDownloads())
            assertTrue(table.rowSorter.sortKeys.isEmpty())
            table.reload(services.queuedDownloads(), filter)
            assertEquals(listOf(a, c), table.selectedDownloads())
        } finally {
            services.shutdown()
        }
    }

    private fun DownloadsTable.widthOf(column: DownloadColumn) =
        columnModel.getColumn(convertColumnIndexToView(column.index)).width

    private fun DownloadsTable.selectedDownloads() = selectedRows.map(::downloadAtViewRow)

    private fun configuration() = ApplicationConfiguration(
        directory.resolve("settings.xml"),
        scheduleAutosave = { mock(ScheduledFuture::class.java) },
    )

    private fun download(name: String) = DatenDownload().apply { title = name }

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
