package mediathek.controller.starter

import mediathek.config.Konstanten
import mediathek.config.application.ApplicationConfiguration
import mediathek.controller.history.AboHistoryController
import mediathek.controller.history.AboHistoryEntry
import mediathek.daten.DatenDownload
import mediathek.daten.DownloadSource
import mediathek.daten.DownloadType
import mediathek.gui.messages.ButtonStartEvent
import mediathek.gui.messages.StartEvent
import mediathek.mac.FinderCommentService
import mediathek.tool.BandwidthFormatter
import mediathek.tool.FileUtils
import mediathek.tool.MessageBus
import mediathek.tool.notification.MessageType
import mediathek.tool.notification.NotificationMessage
import mediathek.tool.notification.NotificationPublisher
import org.apache.commons.lang3.SystemUtils
import org.apache.logging.log4j.LogManager
import java.awt.GraphicsEnvironment
import java.awt.Taskbar
import java.awt.Toolkit
import java.io.File
import java.io.IOException
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.Paths
import java.time.Duration
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter

private val logger = LogManager.getLogger(DownloadCompletionHandler::class.java)
private const val MIN_COMPLETED_DOWNLOAD_PERCENT = 995

internal object DownloadCompletionValidator {
    fun recordSuccessfulAboDownload(aboHistoryController: AboHistoryController, datenDownload: DatenDownload) {
        if (datenDownload.isFromAbo) {
            val entry = AboHistoryEntry.today(
                datenDownload.topic,
                datenDownload.title,
                datenDownload.historyUrl,
            )
            aboHistoryController.add(entry)
        }
    }

    fun isSuccessfulDownload(
        file: File,
        start: DownloadRunState?,
        minimumOutputBytes: Long = Konstanten.MIN_FILM_FILE_SIZE_KB,
    ): Boolean {
        // prüfen ob der Download geklappt hat und die Datei existiert und eine min. Größe hat
        val filePath = file.path

        if (start != null && start.percent > -1 && start.percent < MIN_COMPLETED_DOWNLOAD_PERCENT) {
            // Prozent werden berechnet und es wurde vor 99,5% abgebrochen
            logger.error("Download fehlgeschlagen: 99,5% wurden nicht erreicht: {}", filePath)
            logger.error("Erreichte Prozente: {}%", start.percent / 10.0)
            return false
        }

        return when {
            !file.exists() -> {
                logger.error("Download fehlgeschlagen, Datei existiert nicht: {}", filePath)
                false
            }

            file.length() < minimumOutputBytes -> {
                logger.error("Download fehlgeschlagen, Datei zu klein:{}", filePath)
                false
            }

            else -> true
        }
    }
}

internal object DownloadFileCleanup {
    /**
     * Delete the file if filesize is less that a constant value.
     *
     * @param path The file which is to be deleted.
     */
    fun deleteIfEmpty(path: Path, minimumOutputBytes: Long = Konstanten.MIN_FILM_FILE_SIZE_KB) {
        try {
            if (Files.isRegularFile(path) && Files.size(path) < minimumOutputBytes) {
                // zum Wiederstarten/Aufräumen die leer/zu kleine Datei löschen, alles auf Anfang
                Files.delete(path)
            }
        } catch (_: IOException) {
            logger.trace("Fehler beim Löschen: {}", path.toAbsolutePath().toString())
        }
    }
}

internal object DownloadCompletionHandler {
    fun finalizeDownload(
        datenDownload: DatenDownload,
        start: DownloadRunState,
        state: HttpDownloadState,
        notificationPublisher: NotificationPublisher,
        handleTargetFile: Boolean = true,
        minimumOutputBytes: Long = Konstanten.MIN_FILM_FILE_SIZE_KB,
        publishedTarget: PublishedDownload? = null,
        writeMetadata: (DatenDownload, () -> Boolean) -> Unit = { download, owns ->
            writeMp4Metadata(download, owns, publishedTarget, start)
        },
    ) {
        val failed = !start.stoppen && state != HttpDownloadState.CANCEL &&
                (start.isError || state == HttpDownloadState.ERROR && !start.isFinished)
        start.completeHistory(failed)
        if (handleTargetFile) {
            val path = publishedTarget?.file?.toPath() ?: Paths.get(datenDownload.targetPathFileName)
            fun ownsFile() = datenDownload.runtime.runState === start &&
                Paths.get(datenDownload.targetPathFileName) == path && publishedTarget?.matches() != false
            synchronized(datenDownload.runtime) {
                if (ownsFile()) {
                    DownloadFileCleanup.deleteIfEmpty(path, minimumOutputBytes)
                    setFileSize(datenDownload, start)
                }
            }
            if (ownsFile()) {
                if (SystemUtils.IS_OS_MAC_OSX) writeSpotlightComment(datenDownload, state, path)
                // Keep remux and temporary-file cleanup inside the tracked worker.
                // Once accepted, finish it on shutdown unless ownership changes.
                if (state != HttpDownloadState.CANCEL && !start.stoppen && start.isFinished && datenDownload.isMp4Metadata) {
                    try {
                        writeMetadata(datenDownload) { !start.stoppen && ownsFile() }
                    } catch (ex: Exception) {
                        logger.warn("Cannot write MP4 metadata for {}", path, ex)
                    }
                }
            }
        }

        makeBeep()
        (val shouldNotify, val successful) =
            DownloadLogMessages.logCompletion(datenDownload, start, state == HttpDownloadState.CANCEL)
        if (shouldNotify) {
            addNotification(datenDownload, successful, notificationPublisher)
        }

        if (state == HttpDownloadState.CANCEL || start.stoppen) {
            datenDownload.runtime.resetIfCurrent(start)
        } else {
            if (!failed) start.markCompletedProgress()
            val _ = datenDownload.runtime.updateSize(start) { reset() }
        }
        DownloadStartEventPublisher.publish(datenDownload)

        if (SystemUtils.IS_OS_MAC_OSX && !GraphicsEnvironment.isHeadless() && Taskbar.isTaskbarSupported()) {
            Taskbar.getTaskbar().requestUserAttention(true, false)
        }
    }

    private fun makeBeep() {
        if (
            !GraphicsEnvironment.isHeadless() &&
            ApplicationConfiguration.getInstance().playSoundAfterDownload
        ) {
            Toolkit.getDefaultToolkit().beep()
        }
    }

    /**
     * Post a notification dialog whether download was successful or not.
     */
    private fun addNotification(
        datenDownload: DatenDownload,
        erfolgreich: Boolean,
        notificationPublisher: NotificationPublisher,
    ) {
        val notification = if (erfolgreich) {
            NotificationMessage(
                type = MessageType.INFO,
                title = "Download erfolgreich",
                message = String.format(
                    "\"%s\" vom %s wurde geladen.",
                    datenDownload.title,
                    datenDownload.sender,
                ),
            )
        } else {
            NotificationMessage(
                type = MessageType.ERROR,
                title = "Download fehlerhaft",
                message = String.format(
                    "Fehler beim Laden von \"%s\" des Senders %s aufgetreten.",
                    datenDownload.title,
                    datenDownload.sender,
                ),
            )
        }
        notificationPublisher.publish(notification)
    }

    private fun writeSpotlightComment(datenDownload: DatenDownload?, state: HttpDownloadState, filmPath: Path) {
        // we don´t write comments if download was cancelled...
        if (state != HttpDownloadState.CANCEL && datenDownload != null) {
            if (datenDownload.isSpotlight) {
                if (Files.exists(filmPath)) {
                    val strComment = datenDownload.film?.description
                    if (!strComment.isNullOrEmpty()) {
                        FinderCommentService.writeFinderComment(filmPath, strComment, true)
                    }
                }
            }
        }
    }

    private fun writeMp4Metadata(datenDownload: DatenDownload, ownsFile: () -> Boolean, published: PublishedDownload?, run: DownloadRunState) {
        val ffmpegExecutable = FfmpegExecutableResolver.resolve(datenDownload)
        if (ffmpegExecutable == null) {
            logger.warn("MP4-Metadaten konnten nicht geschrieben werden, ffmpeg wurde nicht gefunden: {}", datenDownload.targetPathFileName)
            return
        }

        Mp4Metadata.writeDefaultTags(datenDownload, ffmpegExecutable, ownsFile = ownsFile, published = published, run = run)
    }

    /**
     * tatsächliche Dateigröße eintragen
     *
     * @param datenDownload [DatenDownload] with the info of the file
     */
    private fun setFileSize(datenDownload: DatenDownload, start: DownloadRunState) {
        try {
            val testFile = File(datenDownload.targetPathFileName)
            if (testFile.exists()) {
                val length = testFile.length()
                if (length > 0) {
                    val _ = datenDownload.runtime.updateSize(start) { size = length }
                }
            }
        } catch (_: Exception) {
            logger.error(
                "Fehler beim Ermitteln der Dateigröße: {}",
                datenDownload.targetPathFileName,
            )
        }
    }
}

internal object DownloadStartEventPublisher {
    fun publish(datenDownload: DatenDownload?) {
        val messageBus = MessageBus.messageBus

        messageBus.publishAsync(StartEvent())

        if (datenDownload?.quelle == DownloadSource.BUTTON) {
            messageBus.publishAsync(ButtonStartEvent())
        }
    }
}

internal object DownloadLogMessages {
    fun logStart(datenDownload: DatenDownload, start: DownloadRunState) {
        val text = mutableListOf<String>()
        val abspielen = datenDownload.quelle == DownloadSource.BUTTON
        if (abspielen) {
            text.add("Film abspielen")
        } else {
            if (start.startcounter > 1) {
                text.add("Download starten - Restart (Summe Starts: ${start.startcounter})")
            } else {
                text.add("Download starten")
            }
            text.addProgramSetAndTarget(datenDownload)
        }
        text.addUrl(datenDownload)
        text.add("Startzeit: ${formatTime(requireStartTime(start))}")
        text.addInvocation(datenDownload)
        logger.info(text)
    }

    fun logCompletion(datenDownload: DatenDownload, start: DownloadRunState, abgebrochen: Boolean): CompletionMessage {
        val text = mutableListOf<String>()
        if (abgebrochen) {
            text.add("Download wurde abgebrochen")
        } else if (datenDownload.quelle == DownloadSource.BUTTON) {
            text.add("Film fertig")
        } else {
            if (start.stoppen) {
                text.add("Download abgebrochen")
            } else if (start.isFinished) {
                // dann ists gut
                text.add("Download ist fertig und hat geklappt")
            } else if (start.isError) {
                text.add("Download ist fertig und war fehlerhaft")
            }
            if (datenDownload.isDownloadManager) {
                text.add("Programm ist ein Downloadmanager")
            }
            text.addProgramSetAndTarget(datenDownload)
        }

        val startTime = requireStartTime(start)
        val endZeit = LocalDateTime.now()
        text.add("Startzeit: ${formatTime(startTime)}")
        text.add("Endzeit: ${formatTime(endZeit)}")
        text.add("Restarts: ${start.countRestarted}")
        text.add("Dauer: ${Duration.between(startTime, endZeit).toSeconds()} s")

        if (datenDownload.art == DownloadType.DIRECT) {
            start.mVBandwidthCountingInputStream?.let { bandwidthInput ->
                text.add("Bytes gelesen: ${FileUtils.humanReadableByteCountBinary(bandwidthInput.totalBytesRead)}")
                text.add("Bandbreite: ${BandwidthFormatter.format(bandwidthInput.averageBandwidth)}")
            }
        }
        text.addUrl(datenDownload)
        text.addInvocation(datenDownload)
        logger.info(text)

        return CompletionMessage(
            shouldNotify = !start.stoppen && !abgebrochen && datenDownload.quelle != DownloadSource.BUTTON,
            successful = !start.isError,
        )
    }

    private fun MutableList<String>.addProgramSetAndTarget(datenDownload: DatenDownload) {
        add("Programmset: ${datenDownload.programSetName}")
        add("Ziel: ${datenDownload.targetPathFileName}")
    }

    private fun MutableList<String>.addUrl(datenDownload: DatenDownload) {
        add("URL: ${datenDownload.downloadUrl}")
    }

    private fun MutableList<String>.addInvocation(datenDownload: DatenDownload) {
        if (datenDownload.art == DownloadType.DIRECT) {
            add(DownloadType.DIRECT.label)
        } else {
            add("Programmaufruf: ${datenDownload.programInvocation}")
            add("Programmaufruf[]: ${datenDownload.programInvocationArray}")
        }
    }

    private fun requireStartTime(start: DownloadRunState): LocalDateTime =
        checkNotNull(start.startTime) { "Download start time has not been initialized" }

    private fun formatTime(time: LocalDateTime): String = DateTimeFormatter.ISO_LOCAL_DATE_TIME.format(time)
}

internal data class CompletionMessage(
    val shouldNotify: Boolean,
    val successful: Boolean,
)
