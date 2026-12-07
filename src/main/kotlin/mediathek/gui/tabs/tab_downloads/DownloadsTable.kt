package mediathek.gui.tabs.tab_downloads

import mediathek.audiothek.ui.table.TriStateTableRowSorter
import mediathek.config.Konstanten
import mediathek.config.application.ApplicationConfiguration
import mediathek.controller.DownloadColumn
import mediathek.daten.DatenDownload
import org.apache.logging.log4j.LogManager
import org.apache.logging.log4j.Logger
import java.awt.GraphicsEnvironment
import java.awt.datatransfer.DataFlavor
import java.awt.datatransfer.Transferable
import java.awt.datatransfer.UnsupportedFlavorException
import java.awt.event.MouseEvent
import javax.swing.DropMode
import javax.swing.JComponent
import javax.swing.JTable
import javax.swing.JTable.DropLocation as TableDropLocation
import javax.swing.TransferHandler
import javax.swing.table.TableModel

internal class DownloadsTable(
    private val reorderVisibleDownloads: (List<DatenDownload>) -> Boolean,
    configuration: ApplicationConfiguration = ApplicationConfiguration.getInstance(),
) : JTable(DownloadsTableModel()) {
    private val downloadModel = model as DownloadsTableModel
    private val columns = DownloadsTableColumns(this, configuration)
    private val heightProbe = JTable()

    var lineBreak = configuration.downloadTableLineBreak
    var showSenderIcons = configuration.downloadTableShowSenderIcons
    var useSmallSenderIcons = configuration.downloadTableUseSmallSenderIcons

    init {
        autoResizeMode = AUTO_RESIZE_OFF
        rowSorter = TriStateTableRowSorter<TableModel>(downloadModel).apply {
            setSortable(DownloadColumn.BUTTON_START.index, false)
            setSortable(DownloadColumn.BUTTON_DELETE.index, false)
        }
        if (!GraphicsEnvironment.isHeadless()) {
            dragEnabled = true
        }
        dropMode = DropMode.INSERT_ROWS
        transferHandler = DownloadTransferHandler()
        tableHeader.reorderingAllowed = false
        columns.load()
        columns.installMenu()
    }

    fun saveSettings() = columns.save()

    fun calculateRowHeight() {
        val minimumHeight = when {
            !showSenderIcons -> Konstanten.TABLE_DEFAULT_ROW_HEIGHT
            useSmallSenderIcons -> maxOf(Konstanten.TABLE_DEFAULT_ROW_HEIGHT, heightProbe.rowHeight)
            else -> maxOf(Konstanten.TABLE_DEFAULT_LARGE_ICON_ROW_HEIGHT, heightProbe.rowHeight)
        }
        val lineHeight = getFontMetrics(font).height
        rowHeight = maxOf(minimumHeight, if (lineBreak) lineHeight * 3 else lineHeight)
    }

    fun downloadAtViewRow(viewRow: Int): DatenDownload =
        downloadModel.downloadAt(convertRowIndexToModel(viewRow))

    fun downloadsInView(): List<DatenDownload> = (0 until rowCount).map(::downloadAtViewRow)

    fun reload(downloads: List<DatenDownload>, filter: DownloadListFilter) {
        preserveSelection { downloadModel.reload(downloads, filter) }
    }

    fun updateProgress() = downloadModel.updateProgress()

    fun refreshRows() {
        preserveSelection(downloadModel::fireTableDataChanged)
    }

    private fun preserveSelection(update: () -> Unit) {
        val selected = selectedRows.map(::downloadAtViewRow).toHashSet()
        val previousAdjusting = selectionModel.valueIsAdjusting
        selectionModel.valueIsAdjusting = true
        try {
            update()
            clearSelection()
            var firstSelected = -1
            for (row in 0 until rowCount) {
                if (downloadAtViewRow(row) in selected) {
                    addRowSelectionInterval(row, row)
                    if (firstSelected < 0) firstSelected = row
                }
            }
            if (firstSelected >= 0) {
                scrollRectToVisible(getCellRect(firstSelected, 0, true))
            }
        } finally {
            selectionModel.valueIsAdjusting = previousAdjusting
        }
    }

    internal fun moveDraggedDownloads(dropRow: Int, dragged: List<DatenDownload>): Boolean {
        val visible = downloadsInView()
        val draggedSet = dragged.toHashSet()
        val moving = visible.filter { it in draggedSet }
        if (moving.isEmpty() || moving.size != draggedSet.size) return false

        val target = dropRow.coerceIn(0, visible.size)
        val insertion = visible.take(target).count { it !in draggedSet }
        val reordered = visible.filterNot { it in draggedSet }.toMutableList()
        reordered.addAll(insertion, moving)
        if (!reorderVisibleDownloads(reordered)) return false

        preserveSelection {
            rowSorter.sortKeys = emptyList()
            downloadModel.replaceRows(reordered)
        }
        return true
    }

    override fun getToolTipText(event: MouseEvent): String? {
        val column = columnAtPoint(event.point)
        if (column < 0 || convertColumnIndexToModel(column) != DownloadColumn.TITLE.index) {
            return super.getToolTipText(event)
        }
        val row = rowAtPoint(event.point)
        if (row < 0) return null
        val component = prepareRenderer(getCellRenderer(row, column), row, column)
        return if (component.preferredSize.width > getCellRect(row, column, false).width) {
            downloadAtViewRow(row).film?.title.orEmpty()
        } else {
            null
        }
    }

    private inner class DownloadTransferHandler : TransferHandler() {
        override fun getSourceActions(component: JComponent): Int = MOVE

        override fun createTransferable(component: JComponent): Transferable? {
            val selected = selectedRows.map(::downloadAtViewRow)
            return if (selected.isEmpty()) null else DownloadTransfer(this@DownloadsTable, selected)
        }

        override fun canImport(support: TransferSupport): Boolean =
            support.component === this@DownloadsTable && support.isDrop && support.isDataFlavorSupported(downloadFlavor)

        override fun importData(support: TransferSupport): Boolean {
            if (!canImport(support)) return false
            return try {
                val transfer = support.transferable.getTransferData(downloadFlavor) as DownloadTransfer
                val location = support.dropLocation as TableDropLocation
                transfer.source === this@DownloadsTable && moveDraggedDownloads(location.row, transfer.downloads)
            } catch (ex: Exception) {
                logger.error("Could not reorder downloads", ex)
                false
            }
        }
    }

    private class DownloadTransfer(val source: DownloadsTable, val downloads: List<DatenDownload>) : Transferable {
        override fun getTransferDataFlavors(): Array<DataFlavor> = arrayOf(downloadFlavor)

        override fun isDataFlavorSupported(flavor: DataFlavor): Boolean = flavor == downloadFlavor

        override fun getTransferData(flavor: DataFlavor): Any {
            if (!isDataFlavorSupported(flavor)) throw UnsupportedFlavorException(flavor)
            return this
        }
    }

    private companion object {
        val downloadFlavor = DataFlavor(
            "${DataFlavor.javaJVMLocalObjectMimeType};class=${DownloadTransfer::class.java.name}",
            "Download queue rows",
        )
        val logger: Logger = LogManager.getLogger()
    }
}
