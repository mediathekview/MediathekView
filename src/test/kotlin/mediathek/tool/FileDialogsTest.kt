package mediathek.tool

import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Assumptions.assumeFalse
import org.junit.jupiter.api.Test
import java.awt.GraphicsEnvironment
import javax.swing.*

internal class FileDialogsTest {
    @Test
    fun swingChooserShowsHiddenFilesOnlyWhenRequested() {
        SwingUtilities.invokeAndWait {
            val standard = FileDialogs.createSwingChooser("Open", JFileChooser.FILES_ONLY)
            val program = FileDialogs.createSwingChooser("Program", JFileChooser.FILES_ONLY, showHiddenFiles = true)

            assertTrue(standard.isFileHidingEnabled)
            assertFalse(program.isFileHidingEnabled)
        }
    }

    @Test
    fun nativeChooserUsesTheSuppliedWindowOrTheNearestEnclosingWindow() {
        assumeFalse(GraphicsEnvironment.isHeadless())
        SwingUtilities.invokeAndWait {
            val frame = JFrame()
            try {
                val dialog = JDialog(frame)
                val panel = JPanel()
                assertNull(FileDialogs.dialogOwner(panel))
                dialog.add(panel)

                assertSame(frame, FileDialogs.dialogOwner(frame))
                assertSame(dialog, FileDialogs.dialogOwner(dialog))
                assertSame(dialog, FileDialogs.dialogOwner(panel))
            } finally {
                frame.dispose()
            }
        }
    }
}
