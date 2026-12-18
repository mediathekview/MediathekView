package mediathek.controller.starter

import mediathek.controller.history.FilmHistoryWriter
import mediathek.daten.DatenFilm
import mediathek.daten.DatenDownload
import mediathek.daten.DownloadSource
import mediathek.daten.DownloadType
import mediathek.tool.notification.DisabledNotificationBackend
import mediathek.tool.notification.MessageType
import mediathek.tool.notification.NotificationMessage
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.io.TempDir
import java.nio.file.Files
import java.nio.file.Path
import java.time.LocalDateTime

internal class DownloadCompletionHandlerTest {
    @TempDir
    lateinit var tempDir: Path

    @Test
    fun stoppedDownloadIsNotLeftRunningAfterFinalization() {
        val download = download("Stopped")
        val start = DownloadRunState().apply {
            status = StartStatus.RUNNING
            startTime = LocalDateTime.now()
            requestStop()
        }
        download.runtime.runState = start
        DownloadLifecycleActions.markInterrupted(download)

        DownloadCompletionHandler.finalizeDownload(
            download,
            start,
            HttpDownloadState.DOWNLOAD,
            DisabledNotificationBackend,
        )

        assertNull(download.runtime.runState)
        assertTrue(download.isInterrupted)
    }

    @Test
    fun successfulDownloadPublishesNotification() {
        val download = download("Completed")
        Files.writeString(Path.of(download.targetPathFileName), "content")
        val start = DownloadRunState().apply {
            status = StartStatus.FINISHED
            startTime = LocalDateTime.now()
        }
        download.runtime.runState = start
        val notifications = mutableListOf<NotificationMessage>()

        DownloadCompletionHandler.finalizeDownload(
            download,
            start,
            HttpDownloadState.DOWNLOAD,
            notificationPublisher = { notifications += it },
        )

        assertEquals(
            listOf(
                NotificationMessage(
                    "Download erfolgreich",
                    "\"Completed\" vom Sender wurde geladen.",
                    MessageType.INFO,
                )
            ),
            notifications,
        )
    }

    @Test
    fun terminalErrorWithoutHttpErrorUndoesOnlyOwnedMarkAndCancellationKeepsIt() {
        val deleted = mutableListOf<String>()
        FilmHistoryWriter({ rows -> rows.map { it.url }.toSet() }, { deleted.addAll(it) }, { _, _ -> }).use { writer ->
            for (cancelled in listOf(false, true)) {
                val download = download("Run-$cancelled")
                val start = DownloadRunState().apply {
                    startTime = LocalDateTime.now()
                }
                download.runtime.runState = start
                val film = DatenFilm().apply { urlNormalQuality = download.filmUrl }
                writer.startDownloads(listOf(start to film))
                if (cancelled) start.requestStop()
                start.markError()
                DownloadCompletionHandler.finalizeDownload(
                    download, start, HttpDownloadState.DOWNLOAD, DisabledNotificationBackend,
                    handleTargetFile = false,
                )
            }
        }
        assertEquals(listOf("https://example.invalid/film/Run-false"), deleted)
    }

    private fun download(title: String): DatenDownload =
        DatenDownload().apply {
            sender = "Sender"
            topic = "Topic"
            this.title = title
            date = "01.06.2026"
            time = "20:15:00"
            duration = "00:45:00"
            historyUrl = "https://example.invalid/history/$title"
            filmUrl = "https://example.invalid/film/$title"
            downloadUrl = "https://example.invalid/download/$title.mp4"
            targetFileName = "$title.mp4"
            targetPath = tempDir.toString()
            targetPathFileName = tempDir.resolve("$title.mp4").toString()
            programSetName = "Set"
            art = DownloadType.DIRECT
            quelle = DownloadSource.ABO
            init()
        }
}
