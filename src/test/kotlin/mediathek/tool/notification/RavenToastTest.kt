package mediathek.tool.notification

import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Assumptions.assumeFalse
import org.junit.jupiter.api.Assumptions.assumeTrue
import org.junit.jupiter.api.Test
import org.mockito.AdditionalAnswers.delegatesTo
import org.mockito.Mockito.mockConstruction
import org.mockito.Mockito.withSettings
import raven.toast.Notifications
import raven.toast.Notifications.Location
import raven.toast.Notifications.Type
import raven.toast.ToastClientProperties.*
import raven.toast.ui.DropShadowBorder
import raven.toast.ui.ToastNotificationPanel
import raven.toast.util.NotificationHolder
import raven.toast.util.ShadowRenderer
import java.awt.Color
import java.awt.GraphicsDevice.WindowTranslucency.PERPIXEL_TRANSLUCENT
import java.awt.GraphicsEnvironment
import java.awt.Insets
import java.awt.image.BufferedImage
import javax.swing.*

internal class RavenToastTest {
    @Test
    fun defaultShadowMatchesExplicitSettingsForPackedAndConvertedPixels() {
        val defaults = ShadowRenderer()
        val explicit = ShadowRenderer(5, 0.5f, Color.BLACK)
        val border = DropShadowBorder(Color.BLACK, Insets(0, 0, 6, 6), 0.1f)
        assertEquals(border.borderInsets, DropShadowBorder().borderInsets)

        for (type in listOf(BufferedImage.TYPE_INT_ARGB, BufferedImage.TYPE_4BYTE_ABGR)) {
            val input = BufferedImage(12, 12, type)
            input.setRGB(0, 0, 12, 12, IntArray(144) { Color.WHITE.rgb }, 0, 12)
            val shadow = defaults.createShadow(input)
            assertEquals(22, shadow.width)
            assertEquals(22, shadow.height)
            assertEquals(127, shadow.getRGB(11, 11) ushr 24)
            assertArrayEquals(
                explicit.createShadow(input).getRGB(0, 0, 22, 22, null, 0, 22),
                shadow.getRGB(0, 0, 22, 22, null, 0, 22),
            )
        }
    }

    @Test
    fun toastHonorsCustomIconsAndCloseButtonVisibility() = SwingUtilities.invokeAndWait {
        val keys = mapOf(
            Type.INFO to TOAST_INFO_ICON,
            Type.SUCCESS to TOAST_SUCCESS_ICON,
            Type.WARNING to TOAST_WARNING_ICON,
            Type.ERROR to TOAST_ERROR_ICON,
        )
        val icons = (keys.values + TOAST_CLOSE_ICON).associateWith {
            ImageIcon(BufferedImage(8, 8, BufferedImage.TYPE_INT_ARGB))
        }
        val previous = icons.mapValues { [key, icon] -> UIManager.put(key, icon) }
        try {
            val panel = ToastNotificationPanel()
            keys.forEach { [type, key] ->
                panel.set(type, "Message")
                assertSame(icons.getValue(key), panel.defaultIcon)
            }
            panel.putClientProperty(TOAST_SHOW_CLOSE_BUTTON, false)
            assertTrue(panel.components.none { it is JButton })
            panel.putClientProperty(TOAST_SHOW_CLOSE_BUTTON, true)
            assertSame(icons.getValue(TOAST_CLOSE_ICON), panel.components.filterIsInstance<JButton>().single().icon)
        } finally {
            previous.forEach { (key, value) -> UIManager.put(key, value) }
        }
    }

    @Test
    fun queuedToastsCanBeClearedByLocationOrTogether() {
        assumeFalse(GraphicsEnvironment.isHeadless())
        val screen = GraphicsEnvironment.getLocalGraphicsEnvironment().defaultScreenDevice
        assumeTrue(screen.isWindowTranslucencySupported(PERPIXEL_TRANSLUCENT))
        SwingUtilities.invokeAndWait {
            val holder = NotificationHolder()
            val settings = withSettings().defaultAnswer(delegatesTo<Any>(holder))
            val notifications = mockConstruction(NotificationHolder::class.java, settings).use { Notifications() }
            val panels = List(3) { JPanel() }
            val previous = UIManager.put("Toast.limit", 0)
            try {
                notifications.show(Location.TOP_LEFT, 1000L, panels[0])
                notifications.show(Location.BOTTOM_RIGHT, 2000L, panels[1])
                assertEquals(2, holder.holdCount)
                notifications.clearHold(Location.TOP_LEFT)
                assertNull(holder.getHold(Location.TOP_LEFT))
                assertEquals(2000L, holder.getHold(Location.BOTTOM_RIGHT).duration)
                notifications.clearHold()
                assertEquals(0, holder.holdCount)
                notifications.show(Location.TOP_LEFT, panels[2])
                assertEquals(1, holder.holdCount)
                notifications.clearAll()
                assertEquals(0, holder.holdCount)
            } finally {
                UIManager.put("Toast.limit", previous)
                panels.forEach { SwingUtilities.getWindowAncestor(it)?.dispose() }
            }
        }
    }
}
