package mediathek.swing

import mediathek.config.application.WindowBounds
import org.apache.logging.log4j.LogManager
import org.pushingpixels.radiance.swing.ktx.addDelayedWindowListener
import javax.swing.JDialog

/** Restores complete bounds or repacks at the dialog's current location. Saves after the dialog closes. */
internal fun JDialog.bindPackedBoundsOnClose(
    readBounds: () -> WindowBounds,
    writeBounds: (x: Int, y: Int, width: Int, height: Int) -> Unit,
) {
    try {
        val savedBounds = readBounds()
        if (savedBounds.hasStoredBounds) {
            setSize(savedBounds.width, savedBounds.height)
            setLocation(savedBounds.x, savedBounds.y)
        } else {
            pack()
        }
    } catch (ex: Exception) {
        LogManager.getLogger(javaClass).error("Unhandled Exception", ex)
        pack()
    }

    addDelayedWindowListener(onWindowClosed = {
        val currentSize = size
        val currentLocation = location
        writeBounds(currentLocation.x, currentLocation.y, currentSize.width, currentSize.height)
    })
}
