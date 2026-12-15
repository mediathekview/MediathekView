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

package mediathek.controller.starter

import mediathek.config.CommandLineOptions
import mediathek.config.Konstanten
import mediathek.daten.DatenDownload
import mediathek.gui.dialog.MeldungDownloadfehler
import mediathek.swing.SwingDispatch
import okhttp3.Response
import org.apache.logging.log4j.Logger
import javax.swing.JFrame

/**
 * Reports download failures for the download starters.
 *
 * All three starters (direct HTTP, CDN-aware direct HTTP and external program) used to carry byte
 * identical copies of this logic, so a change to the CLI/GUI split or to the error dialog had to be
 * made three times.
 *
 * The host logger is passed in so log routing keeps the starter's own logger name.
 */
internal class DownloadErrorReporter(
    private val datenDownload: DatenDownload,
    private val dialogOwnerProvider: () -> JFrame?,
    private val logger: Logger,
) {
    /**
     * Logs the failure in CLI mode, otherwise shows the modal download error dialog on the EDT.
     */
    fun showDownloadError(message: String?) {
        if (CommandLineOptions.isDownloadAndQuit()) {
            logger.error("Download failed for {}: {}", datenDownload.targetPathFileName, message)
            return
        }
        SwingDispatch.dispatch {
            MeldungDownloadfehler(dialogOwnerProvider(), message, datenDownload).isVisible = true
        }
    }

    /**
     * Logs an HTTP failure and reports it to the user once the restart budget is exhausted.
     */
    fun reportHttpError(response: Response, restarts: Int) {
        val responseCode = "Responsecode: ${response.code}\n${response.message}"
        logger.error("HTTP-Fehler: {} {}", response.code, response.message)

        if (restarts >= Konstanten.MAX_DOWNLOAD_RESTARTS) {
            showDownloadError("URL des Films:\n${datenDownload.downloadUrl}\n\n$responseCode\n")
        }
    }
}
