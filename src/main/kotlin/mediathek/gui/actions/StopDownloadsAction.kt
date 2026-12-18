package mediathek.gui.actions

import java.awt.event.ActionEvent
import javax.swing.AbstractAction

class StopDownloadsAction(private val stop: () -> Unit) : AbstractAction() {
    init {
        putValue(NAME, "Ausgewählte Downloads stoppen")
    }

    override fun actionPerformed(e: ActionEvent?) {
        stop()
    }
}
