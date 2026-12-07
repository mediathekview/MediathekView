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

package mediathek.gui.abo

import mediathek.config.application.ApplicationConfiguration
import mediathek.daten.abo.DatenAbo
import mediathek.swing.table.TableColumnLayout
import mediathek.swing.table.TableColumnState
import org.apache.logging.log4j.LogManager
import javax.swing.JCheckBoxMenuItem
import javax.swing.JMenuItem
import javax.swing.JPopupMenu

class AboTableColumnSettings(
    private val table: AboTable,
    private val clearSorting: () -> Unit,
    private val applicationConfiguration: ApplicationConfiguration = ApplicationConfiguration.getInstance(),
) {
    private val layout = TableColumnLayout(table) { column, index ->
        val id = table.model.getColumnName(index)
        val width = defaultWidth(index)
        column.identifier = id
        column.preferredWidth = width
        TableColumnState(id, index, width, visible = index !in DEFAULT_HIDDEN_COLUMNS)
    }

    fun load() {
        val savedSettings = try {
            applicationConfiguration.getTableColumnSettings(CONFIG_PREFIX)
        } catch (_: NoSuchElementException) {
            ""
        }
        layout.readSettings(savedSettings)
        layout.rebuild()
    }

    fun save() {
        try {
            applicationConfiguration.setTableColumnSettings(CONFIG_PREFIX, layout.captureSettings())
            table.saveDisplaySettings()
        } catch (ex: RuntimeException) {
            logger.error("Failed to save abo table column settings", ex)
        }
    }

    fun installContextMenu() {
        val popup = JPopupMenu()
        for (column in layout.columns) {
            val item = JCheckBoxMenuItem(column.id, column.visible)
            item.addActionListener {
                layout.setVisible(column, item.isSelected)
                save()
            }
            popup.add(item)
        }

        popup.addSeparator()
        val showSenderIconsItem = JCheckBoxMenuItem("Sendericons anzeigen", table.showSenderIcons())
        showSenderIconsItem.addActionListener {
            table.setShowSenderIcons(showSenderIconsItem.isSelected)
            save()
        }
        popup.add(showSenderIconsItem)

        val smallSenderIconsItem = JCheckBoxMenuItem("Kleine Sendericons anzeigen", table.getUseSmallSenderIcons())
        smallSenderIconsItem.addActionListener {
            table.setUseSmallSenderIcons(smallSenderIconsItem.isSelected)
            save()
        }
        popup.add(smallSenderIconsItem)

        popup.addSeparator()
        val resetSortingItem = JMenuItem("Sortierschlüssel zurücksetzen")
        resetSortingItem.addActionListener { clearSorting() }
        popup.add(resetSortingItem)

        table.tableHeader.componentPopupMenu = popup
    }

    private fun defaultWidth(modelIndex: Int): Int =
        when (modelIndex) {
            DatenAbo.ABO_EINGESCHALTET,
            DatenAbo.ABO_MIN,
            DatenAbo.ABO_DO_NOT_START_AUTOMATICALLY,
            DatenAbo.ABO_FILM_COUNT,
            -> 75

            DatenAbo.ABO_DOWN_DATUM,
            DatenAbo.ABO_SENDER,
            -> 100

            else -> 200
        }

    private companion object {
        private const val CONFIG_PREFIX = "abo"
        private val DEFAULT_HIDDEN_COLUMNS = setOf(
            DatenAbo.ABO_ZIELPFAD,
            DatenAbo.ABO_PSET,
            DatenAbo.ABO_MINDESTDAUER,
            DatenAbo.ABO_MIN,
            DatenAbo.ABO_DOWN_DATUM,
        )
        private val logger = LogManager.getLogger()
    }
}
