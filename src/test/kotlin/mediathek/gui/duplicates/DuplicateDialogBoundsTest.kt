package mediathek.gui.duplicates

import mediathek.config.application.ApplicationWindowStateConfiguration
import mediathek.config.application.WindowBounds
import mediathek.daten.DatenFilm
import mediathek.filmlisten.FilmCatalog
import mediathek.gui.duplicates.details.DuplicateFilmDetailsDialog
import mediathek.gui.duplicates.statistics.DuplicateStatisticsDialog
import mediathek.swing.SwingDispatch
import mediathek.swing.bindPackedBoundsOnClose
import org.apache.commons.configuration2.XMLConfiguration
import org.apache.commons.configuration2.event.ConfigurationEvent
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Assumptions.assumeFalse
import org.junit.jupiter.api.Test
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.EnumSource
import org.junit.jupiter.params.provider.ValueSource
import java.awt.Dimension
import java.awt.GraphicsEnvironment
import java.awt.Point
import java.awt.Rectangle
import java.awt.event.ActionEvent
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import javax.swing.AbstractAction
import javax.swing.JDialog
import javax.swing.JFrame

internal class DuplicateDialogBoundsTest {
    @ParameterizedTest
    @EnumSource
    fun `duplicate dialog restores its own bounds and saves changes only after close`(kind: DialogKind) {
        assumeFalse(GraphicsEnvironment.isHeadless(), "Swing dialog test requires a display")
        val restoreReads = mutableListOf<String>()
        val xml = object : XMLConfiguration() {
            override fun getInt(key: String): Int {
                restoreReads.add(key)
                return super.getInt(key)
            }
        }
        val windowState = ApplicationWindowStateConfiguration(xml)
        val savedBounds = Rectangle(47, 50, 680, 440)
        xml.setProperty("${kind.key}.x", savedBounds.x)
        xml.setProperty("${kind.key}.y", savedBounds.y)
        xml.setProperty("${kind.key}.width", savedBounds.width)
        xml.setProperty("${kind.key}.height", savedBounds.height)
        val saved = CountDownLatch(1)
        xml.addEventListener(ConfigurationEvent.SET_PROPERTY) { event ->
            if (!event.isBeforeUpdate && event.propertyName == "${kind.key}.height") {
                saved.countDown()
            }
        }

        val owner = SwingDispatch.callAndWait { JFrame() }
        try {
            val dialog = SwingDispatch.callAndWait { kind.create(owner, windowState) }
            try {
                SwingDispatch.callAndWait {
                    assertEquals(listOf("x", "y", "width", "height").map { "${kind.key}.$it" }, restoreReads)
                    dialog.isModal = false
                    dialog.isVisible = true
                    dialog.setBounds(90, 110, 710, 490)
                }
                val closingBounds = SwingDispatch.callAndWait {
                    assertEquals(savedBounds, xml.readBounds(kind.key))
                    val bounds = dialog.bounds
                    assertNotEquals(savedBounds, bounds)
                    dialog.dispose()
                    bounds
                }
                assertTrue(saved.await(5, TimeUnit.SECONDS), "Expected bounds to be saved after closing")
                assertEquals(closingBounds, SwingDispatch.callAndWait { xml.readBounds(kind.key) })
                assertFalse(xml.containsKey("${kind.otherKey}.x"))
            } finally {
                SwingDispatch.callAndWait {
                    if (dialog.isDisplayable) dialog.dispose()
                }
            }
        } finally {
            SwingDispatch.callAndWait { owner.dispose() }
        }
    }

    @Test
    fun `a stored rectangle is applied in size then location order`() {
        assumeFalse(GraphicsEnvironment.isHeadless(), "Swing dialog test requires a display")
        SwingDispatch.callAndWait {
            val owner = JFrame()
            val dialog = RecordingDialog(owner)
            try {
                dialog.bindPackedBoundsOnClose(
                    readBounds = { WindowBounds(-70, 120, 640, 430) },
                    writeBounds = { _, _, _, _ -> },
                )
                assertEquals(listOf(Dimension(640, 430), Point(-70, 120)), dialog.geometryCalls)
                assertFalse(dialog.isDisplayable)
            } finally {
                dialog.dispose()
                owner.dispose()
            }
        }
    }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun `missing or unreadable bounds repack without recentering`(unreadable: Boolean) {
        assumeFalse(GraphicsEnvironment.isHeadless(), "Swing dialog test requires a display")
        SwingDispatch.callAndWait {
            val owner = JFrame()
            val dialog = RecordingDialog(owner)
            try {
                dialog.contentPane.preferredSize = Dimension(390, 230)
                dialog.setLocation(120, 135)
                dialog.geometryCalls.clear()

                dialog.bindPackedBoundsOnClose(
                    readBounds = {
                        if (unreadable) throw IllegalArgumentException("Invalid stored width")
                        WindowBounds(Int.MIN_VALUE, Int.MIN_VALUE, -1, -1)
                    },
                    writeBounds = { _, _, _, _ -> },
                )

                assertEquals(listOf("pack"), dialog.geometryCalls)
                assertTrue(dialog.isDisplayable)
            } finally {
                dialog.dispose()
                owner.dispose()
            }
        }
    }

    private class RecordingDialog(owner: JFrame) : JDialog(owner) {
        val geometryCalls = mutableListOf<Any>()

        // Window invokes setLocation during superclass construction, before recording is ready.
        private var recordingReady = true

        override fun setSize(width: Int, height: Int) {
            if (recordingReady) geometryCalls.add(Dimension(width, height))
            super.setSize(width, height)
        }

        override fun setLocation(x: Int, y: Int) {
            if (recordingReady) geometryCalls.add(Point(x, y))
            super.setLocation(x, y)
        }

        override fun pack() {
            if (recordingReady) geometryCalls.add("pack")
            super.pack()
        }
    }

    private fun XMLConfiguration.readBounds(key: String) =
        Rectangle(getInt("$key.x"), getInt("$key.y"), getInt("$key.width"), getInt("$key.height"))

    enum class DialogKind(val key: String, val otherKey: String) {
        DETAILS("duplicate_film_details_dialog", "duplicate_statistics_dialog"),
        STATISTICS("duplicate_statistics_dialog", "duplicate_film_details_dialog"),
        ;

        fun create(owner: JFrame, windowState: ApplicationWindowStateConfiguration): JDialog = when (this) {
            DETAILS -> DuplicateFilmDetailsDialog(owner, FilmCatalog(), DatenFilm(), windowState)
            STATISTICS -> DuplicateStatisticsDialog(owner, FilmCatalog(), object : AbstractAction() {
                override fun actionPerformed(event: ActionEvent) = Unit
            }, windowState)
        }
    }
}
