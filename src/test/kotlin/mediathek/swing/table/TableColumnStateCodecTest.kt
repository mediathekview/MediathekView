package mediathek.swing.table

import org.junit.jupiter.api.Assertions.assertEquals
import org.junit.jupiter.api.Test

class TableColumnStateCodecTest {
    @Test
    fun `reads legacy arrays and writes the same field names and types`() {
        val legacy = """[{"id":"Sender {HD} \"ä\" \\ \u0001","position":-1,"width":120,"visible":false}]"""
        val expected = listOf(TableColumnState("Sender {HD} \"ä\" \\ \u0001", -1, 120, false))

        assertEquals(expected, TableColumnStateCodec.decode(legacy))
        assertEquals(legacy, TableColumnStateCodec.encode(expected))
    }

    @Test
    fun `an invalid entry does not prevent other valid column settings from loading`() {
        val legacy = """
            [
              {"id":"first","position":0,"width":100,"visible":true,"unknown":{"value":15}},
              {"id":123,"position":1,"width":100,"visible":true},
              {"id":"missing-width","position":1,"visible":true},
              {"id":"invalid-width","position":1,"width":2147483648,"visible":true},
              {"id":"quoted-width","position":1,"width":"120","visible":true},
              {"id":"invalid-visibility","position":1,"width":120,"visible":null},
              {"id":"last","position":2,"width":140,"visible":false},
            ]
        """.trimIndent()

        assertEquals(
            listOf(
                TableColumnState("first", 0, 100, true),
                TableColumnState("last", 2, 140, false),
            ),
            TableColumnStateCodec.decode(legacy),
        )
    }

    @Test
    fun `missing and unparseable layouts have no stored column state`() {
        for (invalid in listOf("", "not JSON", """{"columns":[]}""", """[{"id":""")) {
            assertEquals(emptyList<TableColumnState>(), TableColumnStateCodec.decode(invalid))
        }
    }
}
