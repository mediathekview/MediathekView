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
import mediathek.daten.DatenDownload
import mediathek.gui.dialog.DialogContinueDownload
import mediathek.gui.dialog.DialogContinueDownload.DownloadResult
import mediathek.gui.messages.DownloadListChangedEvent
import mediathek.swing.SwingDispatch
import mediathek.tool.MessageBus
import org.apache.logging.log4j.LogManager
import java.io.File
import java.io.IOException
import javax.swing.JFrame

internal sealed interface DirectDownloadTarget {
    data class Ready(
        val finalFile: File,
        val partFile: File = DirectDownloadPartFiles.partFileFor(finalFile),
        val resumeOffset: Long = 0,
    ) : DirectDownloadTarget

    enum class Stopped(val state: HttpDownloadState) : DirectDownloadTarget {
        CANCELLED(HttpDownloadState.CANCEL),
        RESUME_FAILED(HttpDownloadState.ERROR),
    }
}

internal data class DirectDownloadChoice(val result: DownloadResult, val isNewName: Boolean = false)

internal suspend fun resolveDirectDownloadTarget(
    download: DatenDownload,
    dialogOwnerProvider: () -> JFrame?,
    cliMode: Boolean = CommandLineOptions.isDownloadAndQuit(),
    prompt: () -> DirectDownloadChoice = {
        val dialog = DialogContinueDownload(dialogOwnerProvider(), download, true)
        dialog.isVisible = true
        DirectDownloadChoice(dialog.result, dialog.isNewName)
    },
): DirectDownloadTarget {
    createDownloadTargetDirectory(download.targetPath)
    val target = DirectDownloadTarget.Ready(File(download.targetPathFileName))
    if (!target.partFile.exists() && !target.finalFile.exists()) {
        return target
    }

    if (cliMode) {
        logger.info("CLI download mode: continuing existing direct download for {}", download.targetPathFileName)
        return resumeDirectDownload(target, target.partFile.exists())
    }

    return SwingDispatch.call {
        val hasPartFile = target.partFile.exists()
        if (!hasPartFile && !target.finalFile.exists()) {
            return@call target
        }

        (val result, val isNewName) = prompt()
        when (result) {
            DownloadResult.CANCELLED -> DirectDownloadTarget.Stopped.CANCELLED
            DownloadResult.CONTINUE -> resumeDirectDownload(target, hasPartFile)
            DownloadResult.RESTART_WITH_NEW_NAME -> {
                if (isNewName) {
                    MessageBus.messageBus.publishAsync(DownloadListChangedEvent())
                    createDownloadTargetDirectory(download.targetPath)
                    DirectDownloadTarget.Ready(File(download.targetPathFileName))
                } else {
                    // Start at byte zero. The transfer replaces the final file only after completion.
                    target
                }
            }
        }
    }
}

private fun resumeDirectDownload(target: DirectDownloadTarget.Ready, hasPartFile: Boolean): DirectDownloadTarget {
    if (!hasPartFile) {
        try {
            DirectDownloadPartFiles.moveLegacyFinalFileToPart(target.finalFile, target.partFile)
        } catch (ex: IOException) {
            logger.error("Failed to move existing download to part file", ex)
            return DirectDownloadTarget.Stopped.RESUME_FAILED
        }
    }
    return target.copy(resumeOffset = target.partFile.length())
}

private val logger = LogManager.getLogger()
