/*
 * Copyright (c) 2025-2026 derreisende77.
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

package mediathek.gui.bookmark

import ca.odell.glazedlists.swing.TableComparatorChooser
import mediathek.config.application.ApplicationConfiguration
import mediathek.swing.IconUtils
import mediathek.swing.IconizedCheckBoxMenuItem
import mediathek.swing.table.TableColumnLayout
import org.apache.logging.log4j.LogManager
import org.apache.logging.log4j.Logger
import org.kordamp.ikonli.materialdesign2.MaterialDesignE
import org.kordamp.ikonli.materialdesign2.MaterialDesignN
import javax.swing.JCheckBoxMenuItem
import javax.swing.JMenuItem
import javax.swing.JPopupMenu
import javax.swing.JTable

class BookmarkTableColumnSettingsManager<E : Any>(
    private val table: JTable,
    private val configPrefix: String,
    private val comparatorChooser: TableComparatorChooser<E>?,
    private val applicationConfiguration: ApplicationConfiguration = ApplicationConfiguration.getInstance(),
) {
    private val layout = TableColumnLayout(table)

    private fun createMenuItem(columnName: String, visible: Boolean): JCheckBoxMenuItem =
        when {
            columnName.equals("Gesehen", ignoreCase = true) ->
                IconizedCheckBoxMenuItem(IconUtils.of(MaterialDesignE.EYE), visible)

            columnName.equals("Notiz", ignoreCase = true) ->
                IconizedCheckBoxMenuItem(IconUtils.of(MaterialDesignN.NOTE), visible)

            else -> JCheckBoxMenuItem(columnName, visible)
        }

    fun load() {
        val recoveredAllHiddenColumns = try {
            layout.readSettings(applicationConfiguration.getTableColumnSettings(configPrefix))
            layout.showAllIfNoneVisible()
        } catch (ex: Exception) {
            log.error("Failed to load column settings.", ex)
            false
        }

        layout.rebuild()
        if (recoveredAllHiddenColumns) {
            log.warn("Ignoring bookmark table settings that hide every column")
            save()
        }
    }

    fun save() {
        try {
            applicationConfiguration.setTableColumnSettings(configPrefix, layout.captureSettings())
        } catch (ex: Exception) {
            log.error("Failed to save column settings.", ex)
        }
    }

    fun installContextMenu() {
        load()
        val popup = JPopupMenu()

        for (column in layout.columns) {
            val item = createMenuItem(column.id, column.visible)
            item.addActionListener {
                layout.setVisible(column, item.isSelected, rememberPositionOnHide = true)
                save()
            }
            popup.add(item)
        }
        popup.addSeparator()
        val resetSortingItem = JMenuItem("Sortierschlüssel zurücksetzen")
        resetSortingItem.addActionListener { comparatorChooser?.clearComparator() }
        popup.add(resetSortingItem)

        table.tableHeader.componentPopupMenu = popup
    }

    private companion object {
        val log: Logger = LogManager.getLogger()
    }
}
