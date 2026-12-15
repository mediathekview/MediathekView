package mediathek.gui.dialogEinstellungen.allgemein

import java.awt.event.ActionEvent
import java.awt.event.ActionListener
import javax.swing.JTextField

class TextFieldConfigWriter(
    private val control: JTextField,
    private val valueWriter: (String) -> Unit,
) : ActionListener {
    override fun actionPerformed(e: ActionEvent) {
        valueWriter(control.text)
    }
}
