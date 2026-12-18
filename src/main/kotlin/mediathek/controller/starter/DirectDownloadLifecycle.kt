package mediathek.controller.starter

import kotlinx.coroutines.CancellationException
import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.runBlocking
import mediathek.controller.history.AboHistoryController
import mediathek.daten.DatenDownload
import mediathek.daten.DownloadSource
import mediathek.gui.messages.DownloadFinishedEvent
import mediathek.gui.messages.DownloadStartEvent
import mediathek.tool.MessageBus
import mediathek.tool.notification.NotificationPublisher
import okhttp3.Response
import org.apache.logging.log4j.Logger
import java.io.IOException
import javax.swing.JFrame

/** Owns one direct download from target resolution through release of its output reservation. */
internal class DirectDownloadLifecycle(
    private val download: DatenDownload,
    private val start: DownloadRunState,
    private val resolveTarget: suspend (DownloadRunState) -> DirectDownloadTarget,
    private val aboHistoryControllerProvider: () -> AboHistoryController,
    private val notificationPublisher: NotificationPublisher,
    dialogOwnerProvider: () -> JFrame?,
    private val logger: Logger,
) {
    private val errorReporter = DownloadErrorReporter(download, dialogOwnerProvider, logger)
    private val messageBus = MessageBus.messageBus
    private var state = HttpDownloadState.DOWNLOAD
    private var publishedTarget: PublishedDownload? = null
    private var ancillary = DirectDownloadAncillaryFiles.empty(logger)
    lateinit var output: DirectDownloadOutput
        private set

    private fun current() = !start.stoppen && download.runtime.runState === start

    fun execute(worker: Thread, transfer: suspend CoroutineScope.(Long) -> Unit) = start.runWorker {
        try {
            executeTransfer(transfer)
        } finally {
            // Finished means the worker ended, including cancellation or failed cleanup.
            start.runFinalization {
                try {
                    messageBus.publishAsync(DownloadFinishedEvent(download))
                } finally {
                    messageBus.unsubscribe(worker)
                }
            }
        }
    }

    private fun executeTransfer(transfer: suspend CoroutineScope.(Long) -> Unit) {
        DownloadLogMessages.logStart(download, start)
        messageBus.publishAsync(DownloadStartEvent())
        runBlocking {
            try {
                when (val target = resolveTarget(start)) {
                    is DirectDownloadTarget.Ready -> {
                        output = DirectDownloadOutput(target, start)
                        if (current()) transfer(target.resumeOffset) else state = HttpDownloadState.CANCEL
                    }
                    is DirectDownloadTarget.Stopped -> {
                        state = target.state
                        if (state == HttpDownloadState.ERROR) start.markError() else start.requestStop()
                    }
                }
            } catch (ex: CancellationException) {
                start.requestStop()
                throw ex
            } catch (ex: Exception) {
                if (!start.stoppen) {
                    logger.error("Direct download failed for {}", download.targetPathFileName, ex)
                    fail()
                    if (ex is IOException) errorReporter.showDownloadError(ex.localizedMessage)
                }
            } finally {
                start.runFinalization { finish() }
            }
        }
    }

    // Subtitles must run in the worker scope. A nested coroutineScope would
    // wait for them before the worker could read the open HTTP response.
    fun beginTransfer(scope: CoroutineScope, offset: Long): Boolean =
        DownloadLifecycleActions.beginTransfer(download, start, offset) {
            ancillary = DirectDownloadAncillaryFiles.start(scope, download, start, logger)
        }

    fun fail(response: Response? = null) {
        if (response != null) errorReporter.reportHttpError(response, start.countRestarted)
        state = HttpDownloadState.ERROR
        start.markError()
    }

    fun publish(length: Long, onOutputError: (IOException) -> Unit = { throw it }) {
        if (!current()) return
        try {
            publishedTarget = output.publish(length, validateFilm = download.quelle != DownloadSource.BUTTON)
        } catch (ex: IOException) {
            onOutputError(ex)
            return
        }
        if (download.isFromAbo && download.quelle != DownloadSource.BUTTON) {
            DownloadCompletionValidator.recordSuccessfulAboDownload(aboHistoryControllerProvider(), download)
        }
        start.markFinished()
    }

    private suspend fun finish() {
        try {
            ancillary.await(publishedTarget)
        } finally {
            try {
                if (start.isRunning && !start.stoppen && state != HttpDownloadState.CANCEL) fail()
                DownloadCompletionHandler.finalizeDownload(
                    download, start, state, notificationPublisher,
                    handleTargetFile = publishedTarget != null, publishedTarget = publishedTarget,
                )
            } finally {
                if (::output.isInitialized) output.close()
            }
        }
    }
}
