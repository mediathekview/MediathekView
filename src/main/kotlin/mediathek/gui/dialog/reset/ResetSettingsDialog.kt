package mediathek.gui.dialog.reset

import mediathek.daten.ProgramSetRepository
import mediathek.gui.dialog.StandardCloseDialog
import mediathek.mainwindow.SettingsResetHost
import mediathek.tool.ProgramSetExporter

class ResetSettingsDialog(
    host: SettingsResetHost,
    programSets: ProgramSetRepository,
    programSetExporter: ProgramSetExporter,
) : StandardCloseDialog(
    host.ownerFrame(),
    "Programm zurücksetzen",
    true,
    ResetSettingsPanel(host, programSets, programSetExporter),
) {
    init {
        isResizable = false
    }
}
