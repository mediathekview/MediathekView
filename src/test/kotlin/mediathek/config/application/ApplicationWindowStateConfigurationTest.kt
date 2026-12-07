package mediathek.config.application

import org.apache.commons.configuration2.XMLConfiguration
import org.apache.commons.configuration2.io.FileHandler
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.io.TempDir
import org.mockito.Mockito.mock
import java.nio.file.Path
import java.util.concurrent.ScheduledFuture

class ApplicationWindowStateConfigurationTest {
    @TempDir
    lateinit var directory: Path

    @Test
    fun `ordinary windows write and restore their original XML keys`() {
        val configuration = configuration()
        val windows = configuration.windowStateConfiguration
        val dialogs = listOf(
            Dialog("bandwidth_monitor", windows::setBandwidthMonitorDialogBounds) { it.bandwidthMonitorDialogBounds },
            Dialog("memory_monitor", windows::setMemoryMonitorDialogBounds) { it.memoryMonitorDialogState.bounds },
            Dialog("film.information.location", windows::setFilmInfoDialogBounds) { it.filmInfoDialogState.bounds },
            Dialog("dialog.load_filmlist", windows::setLoadFilmListDialogBounds) { it.loadFilmListDialogBounds },
            Dialog("application.ui.settings_dialog", windows::setSettingsDialogBounds) { it.settingsDialogBounds },
            Dialog("application.ui.filter_dialog", windows::setFilterDialogBounds, locationSuffix = ".location") { it.filterDialogBounds },
            Dialog("edit_download_dialog", windows::setEditDownloadDialogBounds) { it.editDownloadDialogBounds },
            Dialog("manage_abo_dialog", windows::setManageAboDialogBounds) { it.manageAboDialogBounds },
            Dialog("duplicate_film_details_dialog", windows::setDuplicateFilmDetailsDialogBounds) { it.duplicateFilmDetailsDialogBounds },
            Dialog("duplicate_statistics_dialog", windows::setDuplicateStatisticsDialogBounds) { it.duplicateStatisticsDialogBounds },
            Dialog("edit_history", windows::setEditHistoryDialogBounds) { it.editHistoryDialogBounds },
            Dialog("ui.bookmark-dialog", windows::setBookmarkDialogBounds) { it.bookmarkDialogBounds },
        )

        for ([index, dialog] in dialogs.withIndex()) {
            dialog.write(-400 + index, 10 + index, 500 + index, 300 + index)
        }
        windows.bandwidthMonitorVisible = true
        windows.memoryMonitorDialogVisible = true
        windows.filmInfoDialogVisible = true
        windows.filterDialogVisible = true
        configuration.writeConfiguration()

        val stored = XMLConfiguration().also { FileHandler(it).load(directory.resolve("settings.xml").toFile()) }
        val reopened = configuration().windowStateConfiguration
        for ([index, dialog] in dialogs.withIndex()) {
            val expected = WindowBounds(-400 + index, 10 + index, 500 + index, 300 + index)
            assertEquals(expected.x, stored.getInt("${dialog.keyPrefix}${dialog.locationSuffix}.x"))
            assertEquals(expected.y, stored.getInt("${dialog.keyPrefix}${dialog.locationSuffix}.y"))
            assertEquals(expected.width, stored.getInt("${dialog.keyPrefix}.width"))
            assertEquals(expected.height, stored.getInt("${dialog.keyPrefix}.height"))
            assertEquals(expected, dialog.read(reopened))
        }
        for (key in listOf(
            "application.ui.bandwidth_monitor.visible", "memory_monitor.visible",
            "film.information.visible", "application.ui.filter_dialog.visible",
        )) {
            assertTrue(stored.getBoolean(key))
        }
        assertTrue(reopened.bandwidthMonitorVisible)
        assertTrue(reopened.memoryMonitorDialogState.visible)
        assertTrue(reopened.filmInfoDialogState.visible)
        assertTrue(reopened.filterDialogVisible)
    }

    @Test
    fun `absent and partial settings retain each window's defaults`() {
        val xml = XMLConfiguration()
        val windows = ApplicationWindowStateConfiguration(xml)
        val unset = WindowBounds(Int.MIN_VALUE, Int.MIN_VALUE, -1, -1)
        assertEquals(unset, windows.bandwidthMonitorDialogBounds)
        assertEquals(VisibleWindowState(false, unset), windows.memoryMonitorDialogState)
        assertEquals(VisibleWindowState(false, unset), windows.filmInfoDialogState)
        assertEquals(unset, windows.loadFilmListDialogBounds)
        assertEquals(unset, windows.settingsDialogBounds)
        assertEquals(unset, windows.filterDialogBounds)
        assertEquals(unset, windows.editDownloadDialogBounds)
        assertEquals(WindowBounds(100, 100, 800, 600), windows.bookmarkDialogBounds)
        assertFalse(windows.addDownloadDialogPosition.isStored)
        assertTrue(windows.mainWindowMaximized)

        xml.setProperty("bandwidth_monitor.x", 11)
        xml.setProperty("application.ui.filter_dialog.location.x", 22)
        xml.setProperty("dialog.load_filmlist.x", -300)
        xml.setProperty("application.ui.settings_dialog.width", 620)
        xml.setProperty("application.ui.settings_dialog.height", 430)
        xml.setProperty("ui.bookmark-dialog.width", 910)
        xml.setProperty("memory_monitor.visible", true)
        xml.setProperty("memory_monitor.x", -200)
        assertEquals(unset, windows.bandwidthMonitorDialogBounds)
        assertEquals(unset, windows.filterDialogBounds)
        assertEquals(unset.copy(x = -300), windows.loadFilmListDialogBounds)
        assertEquals(unset.copy(width = 620, height = 430), windows.settingsDialogBounds)
        assertTrue(windows.settingsDialogBounds.hasSizeAtLeast(1))
        assertEquals(WindowBounds(100, 100, 910, 600), windows.bookmarkDialogBounds)
        assertEquals(VisibleWindowState(true, unset.copy(x = -200)), windows.memoryMonitorDialogState)

        xml.setProperty("application.ui.settings_dialog.width", "invalid")
        assertEquals(WindowBounds(0, 0, 0, 0), windows.settingsDialogBounds)
    }

    @Test
    fun `download dialogs retain their different position and size rules`() {
        val xml = XMLConfiguration()
        val windows = ApplicationWindowStateConfiguration(xml)
        val addPrefix = "application.ui.adddownload_dialog"
        xml.setProperty("$addPrefix.location.x", -20)
        xml.setProperty("$addPrefix.width", 700)
        xml.setProperty("$addPrefix.height", 500)
        xml.setProperty("edit_download_dialog.width", 650)
        assertFalse(windows.addDownloadDialogPosition.isStored)
        assertFalse(windows.editDownloadDialogBounds.hasStoredSize)

        windows.setAddDownloadDialogPosition(-20, 10)
        windows.clearAddDownloadDialogSize()
        assertEquals(WindowPosition(-20, 10), windows.addDownloadDialogPosition)
        assertTrue(windows.addDownloadDialogPosition.isStored)
        assertFalse(xml.containsKey("$addPrefix.width"))
        assertFalse(xml.containsKey("$addPrefix.height"))

        xml.setProperty("edit_download_dialog.x", -10)
        xml.setProperty("edit_download_dialog.y", 30)
        assertEquals(WindowBounds(-10, 30, 650, -1), windows.editDownloadDialogBounds)
        assertTrue(windows.editDownloadDialogBounds.hasStoredLocation)
        assertFalse(windows.editDownloadDialogBounds.hasStoredSize)
        xml.setProperty("edit_download_dialog.height", 400)
        assertTrue(windows.editDownloadDialogBounds.hasStoredSize)
    }

    @Test
    fun `main window movement and resize keep separate keys and clamp restored dimensions`() {
        val xml = XMLConfiguration()
        val windows = ApplicationWindowStateConfiguration(xml)
        windows.setMainWindowResizedState(false, 450, 480)
        assertThrows(NoSuchElementException::class.java) { windows.getMainWindowBounds(640, 480) }
        assertFalse(windows.mainWindowMaximized)

        windows.setMainWindowMovedState(true, -200, 15)
        assertEquals(WindowBounds(-200, 15, 640, 500), windows.getMainWindowBounds(640, 500))
        assertEquals(450, xml.getInt("application.ui.mainwindow.width"))
        assertEquals(480, xml.getInt("application.ui.mainwindow.height"))
        assertEquals(-200, xml.getInt("application.ui.mainwindow.location.x"))
        assertEquals(15, xml.getInt("application.ui.mainwindow.location.y"))
        assertTrue(xml.getBoolean("application.ui.mainwindow.maximized"))

        xml.clearProperty("application.ui.mainwindow.width")
        assertEquals(WindowBounds(-200, 15, 640, 480), windows.getMainWindowBounds(640, 470))
    }

    @Test
    fun `stored bounds permit old sentinel-only restores and preserve minimum-size checks`() {
        val bounds = WindowBounds(-1920, 0, 50, 100)
        assertTrue(bounds.hasStoredBounds)
        assertTrue(bounds.hasBoundsAtLeast(1))
        assertFalse(bounds.hasBoundsAtLeast(51))
        assertTrue(bounds.copy(width = 51).hasBoundsAtLeast(51))
        assertFalse(bounds.copy(width = 99).hasBoundsAtLeast(100))
        assertTrue(bounds.copy(width = 100).hasBoundsAtLeast(100))
        assertTrue(bounds.copy(width = 0).hasStoredBounds)
        assertFalse(bounds.copy(width = -1).hasStoredBounds)
        assertFalse(bounds.copy(x = Int.MIN_VALUE).hasBoundsAtLeast(1))
    }

    private fun configuration() = ApplicationConfiguration(
        directory.resolve("settings.xml"),
        scheduleAutosave = { mock(ScheduledFuture::class.java) },
    )

    private data class Dialog(
        val keyPrefix: String,
        val write: (Int, Int, Int, Int) -> Unit,
        val locationSuffix: String = "",
        val read: (ApplicationWindowStateConfiguration) -> WindowBounds,
    )
}
