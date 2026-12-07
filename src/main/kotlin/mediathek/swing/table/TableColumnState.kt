package mediathek.swing.table

import kotlinx.serialization.ExperimentalSerializationApi
import kotlinx.serialization.Serializable
import kotlinx.serialization.SerializationException
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.JsonArray
import kotlinx.serialization.json.JsonObject
import kotlinx.serialization.json.JsonPrimitive
import kotlinx.serialization.json.decodeFromJsonElement
import javax.swing.JTable
import javax.swing.table.TableColumn

@Serializable
internal data class TableColumnState(
    val id: String,
    val position: Int,
    val width: Int,
    val visible: Boolean,
)

internal object TableColumnStateCodec {
    @OptIn(ExperimentalSerializationApi::class)
    private val json = Json {
        ignoreUnknownKeys = true
        allowTrailingComma = true
    }

    fun decode(value: String): List<TableColumnState> {
        val entries = try {
            json.parseToJsonElement(value) as? JsonArray
        } catch (_: SerializationException) {
            null
        } ?: return emptyList()

        return entries.mapNotNull { entry ->
            val column = entry as? JsonObject ?: return@mapNotNull null
            // The old format requires a string ID and unquoted numeric and boolean fields.
            if ((column["id"] as? JsonPrimitive)?.isString != true ||
                (column["position"] as? JsonPrimitive)?.isString != false ||
                (column["width"] as? JsonPrimitive)?.isString != false ||
                (column["visible"] as? JsonPrimitive)?.isString != false
            ) {
                return@mapNotNull null
            }
            try {
                json.decodeFromJsonElement<TableColumnState>(column)
            } catch (_: SerializationException) {
                null
            }
        }
    }

    fun encode(states: List<TableColumnState>): String = json.encodeToString(states)
}

internal class TableColumnLayout(
    private val table: JTable,
    initialState: (TableColumn, Int) -> TableColumnState = { column, index ->
        TableColumnState(column.identifier.toString(), index, column.width, visible = true)
    },
) {
    class Column(internal val tableColumn: TableColumn, internal var state: TableColumnState) {
        val id: String get() = state.id
        val visible: Boolean get() = state.visible
    }

    private val model get() = table.columnModel

    val columns = List(model.columnCount) { index ->
        val column = model.getColumn(index)
        Column(column, initialState(column, index))
    }

    private val columnsById = columns.associateBy(Column::id)

    fun readSettings(value: String) {
        for (state in TableColumnStateCodec.decode(value)) {
            columnsById[state.id]?.state = state
        }
    }

    fun showAllIfNoneVisible(): Boolean {
        if (columns.isEmpty() || columns.any(Column::visible)) return false
        for (column in columns) {
            column.state = column.state.copy(visible = true)
        }
        return true
    }

    fun rebuild() {
        while (model.columnCount > 0) {
            model.removeColumn(model.getColumn(0))
        }
        for (column in columns.filter(Column::visible).sortedBy { it.state.position }) {
            model.addColumn(column.tableColumn)
            column.tableColumn.preferredWidth = column.state.width
        }
    }

    fun setVisible(column: Column, visible: Boolean, rememberPositionOnHide: Boolean = false) {
        val index = viewIndexOf(column)
        if (visible && index < 0) {
            model.addColumn(column.tableColumn)
            val lastIndex = model.columnCount - 1
            model.moveColumn(lastIndex, column.state.position.coerceIn(0, lastIndex))
        } else if (!visible && index >= 0) {
            if (rememberPositionOnHide) {
                column.state = column.state.copy(position = index)
            }
            model.removeColumn(column.tableColumn)
        }
        column.state = column.state.copy(visible = visible)
    }

    fun captureSettings(): String {
        for (column in columns) {
            val position = viewIndexOf(column)
            column.state = if (position >= 0) {
                column.state.copy(position = position, width = column.tableColumn.width, visible = true)
            } else {
                column.state.copy(visible = false)
            }
        }
        return TableColumnStateCodec.encode(columns.map(Column::state))
    }

    private fun viewIndexOf(column: Column): Int =
        (0 until model.columnCount).firstOrNull { model.getColumn(it) === column.tableColumn } ?: -1
}
