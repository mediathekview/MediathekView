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

package mediathek.gui.actions

import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.launch
import kotlinx.coroutines.withContext
import mediathek.config.Konstanten
import mediathek.config.application.ApplicationConfiguration
import mediathek.config.application.ApplicationConfigurationCleanupStatistics
import mediathek.swing.swingCoroutineScope
import org.apache.logging.log4j.LogManager
import java.awt.event.ActionEvent
import javax.swing.AbstractAction
import javax.swing.JFrame
import javax.swing.JOptionPane

class CleanupApplicationConfigurationAction internal constructor(
    private val owner: JFrame,
    private val cleanupConfiguration: (Boolean) -> ApplicationConfigurationCleanupStatistics,
) : AbstractAction("Konfiguration bereinigen...") {
    constructor(owner: JFrame) : this(owner, { dryRun ->
        ApplicationConfiguration.getInstance().cleanupConfiguration(dryRun)
    })

    private val uiScope = swingCoroutineScope()

    init {
        putValue(
            SHORT_DESCRIPTION,
            "Entfernt veraltete oder unbekannte Einträge aus der Anwendungskonfiguration.",
        )
    }

    override fun actionPerformed(event: ActionEvent?) {
        val dryRunOption = "Trockenlauf"
        val cleanupOption = "Bereinigen"
        val cancelOption = "Abbrechen"
        val answer = JOptionPane.showOptionDialog(
            owner,
            "Die Anwendungskonfiguration kann zunächst als Trockenlauf geprüft werden.\n\n" +
                "Trockenlauf: zeigt nur, welche Einträge entfernt würden.\n" +
                "Bereinigen: entfernt unbekannte oder nicht mehr unterstützte Einträge.\n" +
                "Vor dem Bereinigen wird automatisch eine Sicherung der settings.xml erstellt.",
            "Konfiguration bereinigen",
            JOptionPane.YES_NO_CANCEL_OPTION,
            JOptionPane.WARNING_MESSAGE,
            null,
            arrayOf(dryRunOption, cleanupOption, cancelOption),
            dryRunOption,
        )
        val dryRun = when (answer) {
            0 -> true
            1 -> false
            else -> return
        }

        isEnabled = false
        uiScope.launch {
            val result = try {
                withContext(Dispatchers.IO) { runCatching { cleanupConfiguration(dryRun) } }
            } finally {
                isEnabled = true
            }
            val statistics = result.getOrElse { failure ->
                showFailure(failure, failure.toString())
                return@launch
            }
            try {
                ConfigurationCleanupStatisticsDialog(owner, statistics).isVisible = true
            } catch (ex: Exception) {
                showFailure(ex, ex.message)
            }
        }
    }

    private fun showFailure(failure: Throwable, message: String?) {
        logger.error("Unable to cleanup application configuration", failure)
        JOptionPane.showMessageDialog(
            owner,
            "Die Anwendungskonfiguration konnte nicht bereinigt werden:\n$message",
            Konstanten.PROGRAMMNAME,
            JOptionPane.ERROR_MESSAGE,
        )
    }

    private companion object {
        private val logger = LogManager.getLogger()
    }
}
