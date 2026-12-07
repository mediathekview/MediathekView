package mediathek.gui.bookmark

import mediathek.config.application.ApplicationConfiguration
import mediathek.swing.table.TableColumnStateCodec
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.io.TempDir
import org.mockito.Mockito.mock
import java.nio.file.Path
import java.util.concurrent.ScheduledFuture
import javax.swing.JCheckBoxMenuItem
import javax.swing.JTable
import javax.swing.SwingUtilities
import javax.swing.table.DefaultTableModel

internal class BookmarkTableColumnSettingsManagerTest {
    @TempDir
    lateinit var directory: Path

    @Test
    fun `legacy bookmark layouts retain column order widths and hidden settings after saving`() = SwingUtilities.invokeAndWait {
        val configuration = configuration()
        configuration.setTableColumnSettings(PREFIX, """
            [
              {"id":"A","position":2,"width":124,"visible":true},
              {"id":"B","position":0,"width":138,"visible":true},
              {"id":"C","position":1,"width":153,"visible":false},
              {"id":"obsolete","position":0,"width":999,"visible":true}
            ]
        """.trimIndent())
        configuration.writeConfiguration()

        val reloaded = configuration()
        val table = createTable()
        val manager = BookmarkTableColumnSettingsManager<Any>(table, PREFIX, null, reloaded)
        manager.installContextMenu()

        assertEquals(listOf("B", "A"), table.columnIds())
        assertEquals(138, table.columnModel.getColumn(0).preferredWidth)
        assertEquals(124, table.columnModel.getColumn(1).preferredWidth)

        table.columnModel.moveColumn(1, 0)
        table.columnModel.getColumn(0).width = 210
        manager.save()
        reloaded.writeConfiguration()

        val restored = configuration()
        val reopened = createTable()
        BookmarkTableColumnSettingsManager<Any>(reopened, PREFIX, null, restored).load()
        assertEquals(listOf("A", "B"), reopened.columnIds())
        assertEquals(210, reopened.columnModel.getColumn(0).preferredWidth)
        val saved = TableColumnStateCodec.decode(restored.getTableColumnSettings(PREFIX)).associateBy { it.id }
        assertEquals(setOf("A", "B", "C"), saved.keys)
        assertEquals(false, saved.getValue("C").visible)
        assertEquals(153, saved.getValue("C").width)
    }

    @Test
    fun `bookmark menu remembers the current position when hiding a moved column`() = SwingUtilities.invokeAndWait {
        val table = createTable()
        BookmarkTableColumnSettingsManager<Any>(table, PREFIX, null, configuration()).installContextMenu()
        val firstColumnItem = table.tableHeader.componentPopupMenu.getComponent(0) as JCheckBoxMenuItem
        table.columnModel.moveColumn(0, 1)

        firstColumnItem.doClick()
        assertEquals(listOf("B", "C"), table.columnIds())
        firstColumnItem.doClick()
        assertEquals(listOf("B", "A", "C"), table.columnIds())
    }

    @Test
    fun allHiddenPersistedColumnsAreRecovered() = SwingUtilities.invokeAndWait {
        val configuration = configuration()
        configuration.setTableColumnSettings(PREFIX, """
            [
              {"id":"A","position":2,"width":75,"visible":false},
              {"id":"B","position":0,"width":75,"visible":false},
              {"id":"C","position":1,"width":75,"visible":false}
            ]
        """.trimIndent())
        val table = createTable()

        BookmarkTableColumnSettingsManager<Any>(table, PREFIX, null, configuration).load()

        assertEquals(listOf("B", "C", "A"), table.columnIds())
        val saved = TableColumnStateCodec.decode(configuration.getTableColumnSettings(PREFIX))
        assertEquals(3, saved.count { it.visible })
    }

    private fun configuration() = ApplicationConfiguration(
        directory.resolve("settings.xml"),
        scheduleAutosave = { mock(ScheduledFuture::class.java) },
    )

    private fun createTable() = JTable(DefaultTableModel(arrayOf<Any>("A", "B", "C"), 0))

    private fun JTable.columnIds() = (0 until columnCount).map { columnModel.getColumn(it).identifier.toString() }

    private companion object {
        const val PREFIX = "ui.bookmark-dialog"
    }
}
