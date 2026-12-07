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

package mediathek.config.application

import org.apache.commons.configuration2.Configuration
import org.apache.commons.configuration2.XMLConfiguration
import org.apache.commons.configuration2.sync.LockMode
import kotlin.math.max

data class WindowPosition(val x: Int, val y: Int) {
    val isStored: Boolean get() = x != Int.MIN_VALUE && y != Int.MIN_VALUE
}

data class WindowBounds(val x: Int, val y: Int, val width: Int, val height: Int) {
    val hasStoredLocation: Boolean get() = x != Int.MIN_VALUE && y != Int.MIN_VALUE
    val hasStoredSize: Boolean get() = width != -1 && height != -1
    val hasStoredBounds: Boolean get() = hasStoredLocation && hasStoredSize

    fun hasSizeAtLeast(minimum: Int): Boolean = width >= minimum && height >= minimum

    fun hasBoundsAtLeast(minimum: Int): Boolean = hasStoredLocation && hasSizeAtLeast(minimum)
}

data class VisibleWindowState(val visible: Boolean, val bounds: WindowBounds)

class ApplicationWindowStateConfiguration internal constructor(
    private val config: XMLConfiguration,
) {
    var bandwidthMonitorVisible: Boolean
        get() = config.getBoolean(APPLICATION_UI_BANDWIDTH_MONITOR_VISIBLE, false)
        set(value) = config.setProperty(APPLICATION_UI_BANDWIDTH_MONITOR_VISIBLE, value)

    val bandwidthMonitorDialogBounds: WindowBounds
        get() = readCompleteBounds(bandwidthMonitorKeys)

    fun setBandwidthMonitorDialogBounds(x: Int, y: Int, width: Int, height: Int) =
        writeBounds(bandwidthMonitorKeys, x, y, width, height)

    val memoryMonitorDialogState: VisibleWindowState
        get() = readVisibleBounds(APPLICATION_UI_MEMORY_MONITOR_VISIBLE, memoryMonitorKeys)

    var memoryMonitorDialogVisible: Boolean
        get() = config.getBoolean(APPLICATION_UI_MEMORY_MONITOR_VISIBLE, false)
        set(value) = config.setProperty(APPLICATION_UI_MEMORY_MONITOR_VISIBLE, value)

    fun setMemoryMonitorDialogBounds(x: Int, y: Int, width: Int, height: Int) =
        writeBounds(memoryMonitorKeys, x, y, width, height)

    val filmInfoDialogState: VisibleWindowState
        get() = readVisibleBounds(APPLICATION_UI_FILM_INFO_VISIBLE, filmInfoKeys)

    var filmInfoDialogVisible: Boolean
        get() = config.getBoolean(APPLICATION_UI_FILM_INFO_VISIBLE, false)
        set(value) = config.setProperty(APPLICATION_UI_FILM_INFO_VISIBLE, value)

    fun setFilmInfoDialogBounds(x: Int, y: Int, width: Int, height: Int) =
        writeBounds(filmInfoKeys, x, y, width, height)

    val loadFilmListDialogBounds: WindowBounds
        get() = readBounds(loadFilmListDialogKeys, unsetBounds)

    fun setLoadFilmListDialogBounds(x: Int, y: Int, width: Int, height: Int) =
        writeBounds(loadFilmListDialogKeys, x, y, width, height)

    val settingsDialogBounds: WindowBounds
        get() = try {
            readBounds(settingsDialogKeys, unsetBounds)
        } catch (_: Exception) {
            WindowBounds(0, 0, 0, 0)
        }

    fun setSettingsDialogBounds(x: Int, y: Int, width: Int, height: Int) =
        writeBounds(settingsDialogKeys, x, y, width, height)

    var filterDialogVisible: Boolean
        get() = config.getBoolean(APPLICATION_UI_FILTER_DIALOG_VISIBLE, false)
        set(value) = config.setProperty(APPLICATION_UI_FILTER_DIALOG_VISIBLE, value)

    val filterDialogBounds: WindowBounds
        get() = readCompleteBounds(filterDialogKeys)

    fun setFilterDialogBounds(x: Int, y: Int, width: Int, height: Int) =
        writeBounds(filterDialogKeys, x, y, width, height)

    val editDownloadDialogBounds: WindowBounds
        get() = try {
            readBounds(editDownloadDialogKeys, unsetBounds, requireLocation = true)
        } catch (_: NoSuchElementException) {
            unsetBounds
        }

    fun setEditDownloadDialogBounds(x: Int, y: Int, width: Int, height: Int) =
        writeBounds(editDownloadDialogKeys, x, y, width, height)

    val addDownloadDialogPosition: WindowPosition
        get() = config.withLock(LockMode.READ) {
            try {
                WindowPosition(
                    getInt(APPLICATION_UI_ADD_DOWNLOAD_DIALOG_X),
                    getInt(APPLICATION_UI_ADD_DOWNLOAD_DIALOG_Y),
                )
            } catch (_: NoSuchElementException) {
                WindowPosition(Int.MIN_VALUE, Int.MIN_VALUE)
            }
        }

    fun setAddDownloadDialogPosition(x: Int, y: Int) {
        config.withLock(LockMode.WRITE) {
            setProperty(APPLICATION_UI_ADD_DOWNLOAD_DIALOG_X, x)
            setProperty(APPLICATION_UI_ADD_DOWNLOAD_DIALOG_Y, y)
        }
    }

    fun clearAddDownloadDialogSize() {
        config.withLock(LockMode.WRITE) {
            clearProperty(APPLICATION_UI_ADD_DOWNLOAD_DIALOG_WIDTH)
            clearProperty(APPLICATION_UI_ADD_DOWNLOAD_DIALOG_HEIGHT)
        }
    }

    val manageAboDialogBounds: WindowBounds
        get() = readCompleteBounds(manageAboDialogKeys)

    fun setManageAboDialogBounds(x: Int, y: Int, width: Int, height: Int) =
        writeBounds(manageAboDialogKeys, x, y, width, height)

    val duplicateFilmDetailsDialogBounds: WindowBounds
        get() = readCompleteBounds(duplicateFilmDetailsDialogKeys)

    fun setDuplicateFilmDetailsDialogBounds(x: Int, y: Int, width: Int, height: Int) =
        writeBounds(duplicateFilmDetailsDialogKeys, x, y, width, height)

    val duplicateStatisticsDialogBounds: WindowBounds
        get() = readCompleteBounds(duplicateStatisticsDialogKeys)

    fun setDuplicateStatisticsDialogBounds(x: Int, y: Int, width: Int, height: Int) =
        writeBounds(duplicateStatisticsDialogKeys, x, y, width, height)

    val editHistoryDialogBounds: WindowBounds
        get() = readCompleteBounds(editHistoryDialogKeys)

    fun setEditHistoryDialogBounds(x: Int, y: Int, width: Int, height: Int) =
        writeBounds(editHistoryDialogKeys, x, y, width, height)

    val bookmarkDialogBounds: WindowBounds
        get() = readBounds(bookmarkDialogKeys, bookmarkDefaults)

    fun setBookmarkDialogBounds(x: Int, y: Int, width: Int, height: Int) =
        writeBounds(bookmarkDialogKeys, x, y, width, height)

    val mainWindowMaximized: Boolean
        get() = config.getBoolean(APPLICATION_UI_MAINWINDOW_MAXIMIZED, true)

    fun getMainWindowBounds(minimumWidth: Int, minimumHeight: Int): WindowBounds {
        val defaults = WindowBounds(Int.MIN_VALUE, Int.MIN_VALUE, minimumWidth, minimumHeight)
        val bounds = readBounds(mainWindowKeys, defaults, requireLocation = true)
        return bounds.copy(width = max(bounds.width, minimumWidth), height = max(bounds.height, minimumHeight))
    }

    fun setMainWindowResizedState(maximized: Boolean, width: Int, height: Int) {
        config.withLock(LockMode.WRITE) {
            setProperty(APPLICATION_UI_MAINWINDOW_MAXIMIZED, maximized)
            setProperty(APPLICATION_UI_MAINWINDOW_WIDTH, width)
            setProperty(APPLICATION_UI_MAINWINDOW_HEIGHT, height)
        }
    }

    fun setMainWindowMovedState(maximized: Boolean, x: Int, y: Int) {
        config.withLock(LockMode.WRITE) {
            setProperty(APPLICATION_UI_MAINWINDOW_MAXIMIZED, maximized)
            setProperty(APPLICATION_UI_MAINWINDOW_LOCATION_X, x)
            setProperty(APPLICATION_UI_MAINWINDOW_LOCATION_Y, y)
        }
    }

    private fun readCompleteBounds(keys: BoundsKeys): WindowBounds = try {
        config.withLock(LockMode.READ) {
            WindowBounds(getInt(keys.x), getInt(keys.y), getInt(keys.width), getInt(keys.height))
        }
    } catch (_: NoSuchElementException) {
        unsetBounds
    }

    private fun readVisibleBounds(visibleKey: String, keys: BoundsKeys): VisibleWindowState =
        config.withLock(LockMode.READ) {
            VisibleWindowState(getBoolean(visibleKey, false), readBoundsValues(keys, unsetBounds))
        }

    private fun readBounds(keys: BoundsKeys, defaults: WindowBounds, requireLocation: Boolean = false): WindowBounds =
        config.withLock(LockMode.READ) {
            readBoundsValues(keys, defaults, requireLocation)
        }

    private fun Configuration.readBoundsValues(
        keys: BoundsKeys,
        defaults: WindowBounds,
        requireLocation: Boolean = false,
    ): WindowBounds = WindowBounds(
        if (requireLocation) getInt(keys.x) else getInt(keys.x, defaults.x),
        if (requireLocation) getInt(keys.y) else getInt(keys.y, defaults.y),
        getInt(keys.width, defaults.width),
        getInt(keys.height, defaults.height),
    )

    private fun writeBounds(keys: BoundsKeys, x: Int, y: Int, width: Int, height: Int) {
        config.withLock(LockMode.WRITE) {
            setProperty(keys.x, x)
            setProperty(keys.y, y)
            setProperty(keys.width, width)
            setProperty(keys.height, height)
        }
    }

    private data class BoundsKeys(val x: String, val y: String, val width: String, val height: String)

    private companion object {
        @field:ApplicationConfigKey
        const val APPLICATION_UI_MAINWINDOW_MAXIMIZED = "application.ui.mainwindow.maximized"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_MAINWINDOW_WIDTH = "application.ui.mainwindow.width"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_MAINWINDOW_HEIGHT = "application.ui.mainwindow.height"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_MAINWINDOW_LOCATION_X = "application.ui.mainwindow.location.x"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_MAINWINDOW_LOCATION_Y = "application.ui.mainwindow.location.y"

        @field:ApplicationConfigKey
        const val APPLICATION_UI_BANDWIDTH_MONITOR_VISIBLE = "application.ui.bandwidth_monitor.visible"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_BANDWIDTH_MONITOR_X = "bandwidth_monitor.x"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_BANDWIDTH_MONITOR_Y = "bandwidth_monitor.y"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_BANDWIDTH_MONITOR_WIDTH = "bandwidth_monitor.width"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_BANDWIDTH_MONITOR_HEIGHT = "bandwidth_monitor.height"

        @field:ApplicationConfigKey
        const val APPLICATION_UI_MEMORY_MONITOR_VISIBLE = "memory_monitor.visible"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_MEMORY_MONITOR_X = "memory_monitor.x"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_MEMORY_MONITOR_Y = "memory_monitor.y"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_MEMORY_MONITOR_WIDTH = "memory_monitor.width"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_MEMORY_MONITOR_HEIGHT = "memory_monitor.height"

        @field:ApplicationConfigKey
        const val APPLICATION_UI_FILM_INFO_VISIBLE = "film.information.visible"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_FILM_INFO_X = "film.information.location.x"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_FILM_INFO_Y = "film.information.location.y"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_FILM_INFO_WIDTH = "film.information.location.width"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_FILM_INFO_HEIGHT = "film.information.location.height"

        @field:ApplicationConfigKey
        const val APPLICATION_UI_LOAD_FILM_LIST_DIALOG_X = "dialog.load_filmlist.x"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_LOAD_FILM_LIST_DIALOG_Y = "dialog.load_filmlist.y"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_LOAD_FILM_LIST_DIALOG_WIDTH = "dialog.load_filmlist.width"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_LOAD_FILM_LIST_DIALOG_HEIGHT = "dialog.load_filmlist.height"

        @field:ApplicationConfigKey
        const val APPLICATION_UI_SETTINGS_DIALOG_X = "application.ui.settings_dialog.x"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_SETTINGS_DIALOG_Y = "application.ui.settings_dialog.y"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_SETTINGS_DIALOG_WIDTH = "application.ui.settings_dialog.width"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_SETTINGS_DIALOG_HEIGHT = "application.ui.settings_dialog.height"

        @field:ApplicationConfigKey
        const val APPLICATION_UI_FILTER_DIALOG_VISIBLE = "application.ui.filter_dialog.visible"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_FILTER_DIALOG_X = "application.ui.filter_dialog.location.x"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_FILTER_DIALOG_Y = "application.ui.filter_dialog.location.y"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_FILTER_DIALOG_WIDTH = "application.ui.filter_dialog.width"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_FILTER_DIALOG_HEIGHT = "application.ui.filter_dialog.height"

        @field:ApplicationConfigKey
        const val APPLICATION_UI_EDIT_DOWNLOAD_DIALOG_X = "edit_download_dialog.x"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_EDIT_DOWNLOAD_DIALOG_Y = "edit_download_dialog.y"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_EDIT_DOWNLOAD_DIALOG_WIDTH = "edit_download_dialog.width"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_EDIT_DOWNLOAD_DIALOG_HEIGHT = "edit_download_dialog.height"

        @field:ApplicationConfigKey
        const val APPLICATION_UI_ADD_DOWNLOAD_DIALOG_X = "application.ui.adddownload_dialog.location.x"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_ADD_DOWNLOAD_DIALOG_Y = "application.ui.adddownload_dialog.location.y"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_ADD_DOWNLOAD_DIALOG_WIDTH = "application.ui.adddownload_dialog.width"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_ADD_DOWNLOAD_DIALOG_HEIGHT = "application.ui.adddownload_dialog.height"

        @field:ApplicationConfigKey
        const val APPLICATION_UI_MANAGE_ABO_DIALOG_X = "manage_abo_dialog.x"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_MANAGE_ABO_DIALOG_Y = "manage_abo_dialog.y"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_MANAGE_ABO_DIALOG_WIDTH = "manage_abo_dialog.width"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_MANAGE_ABO_DIALOG_HEIGHT = "manage_abo_dialog.height"

        @field:ApplicationConfigKey
        const val APPLICATION_UI_DUPLICATE_FILM_DETAILS_DIALOG_X = "duplicate_film_details_dialog.x"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_DUPLICATE_FILM_DETAILS_DIALOG_Y = "duplicate_film_details_dialog.y"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_DUPLICATE_FILM_DETAILS_DIALOG_WIDTH = "duplicate_film_details_dialog.width"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_DUPLICATE_FILM_DETAILS_DIALOG_HEIGHT = "duplicate_film_details_dialog.height"

        @field:ApplicationConfigKey
        const val APPLICATION_UI_DUPLICATE_STATISTICS_DIALOG_X = "duplicate_statistics_dialog.x"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_DUPLICATE_STATISTICS_DIALOG_Y = "duplicate_statistics_dialog.y"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_DUPLICATE_STATISTICS_DIALOG_WIDTH = "duplicate_statistics_dialog.width"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_DUPLICATE_STATISTICS_DIALOG_HEIGHT = "duplicate_statistics_dialog.height"

        @field:ApplicationConfigKey
        const val APPLICATION_UI_EDIT_HISTORY_DIALOG_X = "edit_history.x"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_EDIT_HISTORY_DIALOG_Y = "edit_history.y"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_EDIT_HISTORY_DIALOG_WIDTH = "edit_history.width"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_EDIT_HISTORY_DIALOG_HEIGHT = "edit_history.height"

        const val APPLICATION_UI_BOOKMARK_DIALOG_PREFIX = "ui.bookmark-dialog"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_BOOKMARK_DIALOG_X = "$APPLICATION_UI_BOOKMARK_DIALOG_PREFIX.x"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_BOOKMARK_DIALOG_Y = "$APPLICATION_UI_BOOKMARK_DIALOG_PREFIX.y"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_BOOKMARK_DIALOG_WIDTH = "$APPLICATION_UI_BOOKMARK_DIALOG_PREFIX.width"
        @field:ApplicationConfigKey
        const val APPLICATION_UI_BOOKMARK_DIALOG_HEIGHT = "$APPLICATION_UI_BOOKMARK_DIALOG_PREFIX.height"

        private val unsetBounds = WindowBounds(Int.MIN_VALUE, Int.MIN_VALUE, -1, -1)
        private val bookmarkDefaults = WindowBounds(100, 100, 800, 600)

        private val bandwidthMonitorKeys = BoundsKeys(
            APPLICATION_UI_BANDWIDTH_MONITOR_X, APPLICATION_UI_BANDWIDTH_MONITOR_Y,
            APPLICATION_UI_BANDWIDTH_MONITOR_WIDTH, APPLICATION_UI_BANDWIDTH_MONITOR_HEIGHT,
        )

        private val memoryMonitorKeys = BoundsKeys(
            APPLICATION_UI_MEMORY_MONITOR_X, APPLICATION_UI_MEMORY_MONITOR_Y,
            APPLICATION_UI_MEMORY_MONITOR_WIDTH, APPLICATION_UI_MEMORY_MONITOR_HEIGHT,
        )

        private val filmInfoKeys = BoundsKeys(
            APPLICATION_UI_FILM_INFO_X, APPLICATION_UI_FILM_INFO_Y,
            APPLICATION_UI_FILM_INFO_WIDTH, APPLICATION_UI_FILM_INFO_HEIGHT,
        )

        private val loadFilmListDialogKeys = BoundsKeys(
            APPLICATION_UI_LOAD_FILM_LIST_DIALOG_X, APPLICATION_UI_LOAD_FILM_LIST_DIALOG_Y,
            APPLICATION_UI_LOAD_FILM_LIST_DIALOG_WIDTH, APPLICATION_UI_LOAD_FILM_LIST_DIALOG_HEIGHT,
        )

        private val settingsDialogKeys = BoundsKeys(
            APPLICATION_UI_SETTINGS_DIALOG_X, APPLICATION_UI_SETTINGS_DIALOG_Y,
            APPLICATION_UI_SETTINGS_DIALOG_WIDTH, APPLICATION_UI_SETTINGS_DIALOG_HEIGHT,
        )

        private val filterDialogKeys = BoundsKeys(
            APPLICATION_UI_FILTER_DIALOG_X, APPLICATION_UI_FILTER_DIALOG_Y,
            APPLICATION_UI_FILTER_DIALOG_WIDTH, APPLICATION_UI_FILTER_DIALOG_HEIGHT,
        )

        private val editDownloadDialogKeys = BoundsKeys(
            APPLICATION_UI_EDIT_DOWNLOAD_DIALOG_X, APPLICATION_UI_EDIT_DOWNLOAD_DIALOG_Y,
            APPLICATION_UI_EDIT_DOWNLOAD_DIALOG_WIDTH, APPLICATION_UI_EDIT_DOWNLOAD_DIALOG_HEIGHT,
        )

        private val manageAboDialogKeys = BoundsKeys(
            APPLICATION_UI_MANAGE_ABO_DIALOG_X, APPLICATION_UI_MANAGE_ABO_DIALOG_Y,
            APPLICATION_UI_MANAGE_ABO_DIALOG_WIDTH, APPLICATION_UI_MANAGE_ABO_DIALOG_HEIGHT,
        )

        private val duplicateFilmDetailsDialogKeys = BoundsKeys(
            APPLICATION_UI_DUPLICATE_FILM_DETAILS_DIALOG_X, APPLICATION_UI_DUPLICATE_FILM_DETAILS_DIALOG_Y,
            APPLICATION_UI_DUPLICATE_FILM_DETAILS_DIALOG_WIDTH, APPLICATION_UI_DUPLICATE_FILM_DETAILS_DIALOG_HEIGHT,
        )

        private val duplicateStatisticsDialogKeys = BoundsKeys(
            APPLICATION_UI_DUPLICATE_STATISTICS_DIALOG_X, APPLICATION_UI_DUPLICATE_STATISTICS_DIALOG_Y,
            APPLICATION_UI_DUPLICATE_STATISTICS_DIALOG_WIDTH, APPLICATION_UI_DUPLICATE_STATISTICS_DIALOG_HEIGHT,
        )

        private val editHistoryDialogKeys = BoundsKeys(
            APPLICATION_UI_EDIT_HISTORY_DIALOG_X, APPLICATION_UI_EDIT_HISTORY_DIALOG_Y,
            APPLICATION_UI_EDIT_HISTORY_DIALOG_WIDTH, APPLICATION_UI_EDIT_HISTORY_DIALOG_HEIGHT,
        )

        private val bookmarkDialogKeys = BoundsKeys(
            APPLICATION_UI_BOOKMARK_DIALOG_X, APPLICATION_UI_BOOKMARK_DIALOG_Y,
            APPLICATION_UI_BOOKMARK_DIALOG_WIDTH, APPLICATION_UI_BOOKMARK_DIALOG_HEIGHT,
        )

        private val mainWindowKeys = BoundsKeys(
            APPLICATION_UI_MAINWINDOW_LOCATION_X, APPLICATION_UI_MAINWINDOW_LOCATION_Y,
            APPLICATION_UI_MAINWINDOW_WIDTH, APPLICATION_UI_MAINWINDOW_HEIGHT,
        )
    }
}
