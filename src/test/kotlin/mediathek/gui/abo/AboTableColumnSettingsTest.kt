package mediathek.gui.abo

import mediathek.config.application.ApplicationConfiguration
import mediathek.daten.ListeAbo
import mediathek.swing.table.TableColumnStateCodec
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.io.TempDir
import org.mockito.Mockito.mock
import java.nio.file.Path
import java.util.concurrent.ScheduledFuture
import javax.swing.JCheckBoxMenuItem
import javax.swing.SwingUtilities

class AboTableColumnSettingsTest {
    @TempDir
    lateinit var directory: Path

    @Test
    fun `legacy Abo layout restores column order widths and visibility and survives XML save`() = SwingUtilities.invokeAndWait {
        val configuration = configuration()
        configuration.setTableColumnSettings("abo", """
            [
              {"id":"Name","position":-2,"width":240,"visible":true},
              {"id":"Sender","position":-1,"width":132,"visible":true},
              {"id":"Filme","position":3,"width":114,"visible":false},
              {"id":"obsolete","position":0,"width":999,"visible":true}
            ]
        """.trimIndent())
        configuration.writeConfiguration()

        val reloaded = configuration()
        withTable(reloaded) { table, settings ->
            assertEquals(listOf("Name", "Sender"), table.columnIds().take(2))
            assertEquals(240, table.columnModel.getColumn(0).preferredWidth)
            assertEquals(132, table.columnModel.getColumn(1).preferredWidth)
            assertFalse("Filme" in table.columnIds())

            val senderItem = table.tableHeader.componentPopupMenu.components
                .filterIsInstance<JCheckBoxMenuItem>().single { it.text == "Sender" }
            senderItem.doClick()
            assertFalse("Sender" in table.columnIds())
            senderItem.doClick()
            assertEquals("Sender", table.columnIds().first())
            table.columnModel.getColumn(0).width = 185
            settings.save()
        }
        reloaded.writeConfiguration()

        val restored = configuration()
        withTable(restored) { table, _ ->
            assertEquals(listOf("Sender", "Name"), table.columnIds().take(2))
            assertEquals(185, table.columnModel.getColumn(0).preferredWidth)
            assertFalse("Filme" in table.columnIds())
        }
        val saved = TableColumnStateCodec.decode(restored.getTableColumnSettings("abo")).associateBy { it.id }
        assertFalse(saved.containsKey("obsolete"))
        assertEquals(114, saved.getValue("Filme").width)
    }

    private fun configuration() = ApplicationConfiguration(
        directory.resolve("settings.xml"),
        scheduleAutosave = { mock(ScheduledFuture::class.java) },
    )

    private fun withTable(configuration: ApplicationConfiguration, test: (AboTable, AboTableColumnSettings) -> Unit) {
        val table = AboTable()
        val binding = AboTableBinding(table, ListeAbo())
        try {
            val settings = AboTableColumnSettings(table, binding::clearSorting, configuration)
            settings.load()
            settings.installContextMenu()
            test(table, settings)
        } finally {
            binding.dispose()
        }
    }

    private fun AboTable.columnIds() = (0 until columnCount).map { columnModel.getColumn(it).identifier.toString() }
}
