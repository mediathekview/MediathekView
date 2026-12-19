package mediathek.controller.starter

import java.nio.file.Files
import java.nio.file.Path
import java.time.LocalDateTime
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicReference
import kotlin.time.Duration
import kotlin.time.Duration.Companion.seconds
import kotlinx.coroutines.CancellationException
import mediathek.controller.history.FilmSeenHistoryController
import mediathek.daten.DatenDownload
import mediathek.daten.DownloadType
import mediathek.gui.messages.DownloadFinishedEvent
import mediathek.mainwindow.completeShutdown
import mediathek.tool.MessageBus
import mediathek.tool.notification.NotificationPublisher
import net.engio.mbassy.listener.Handler
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.CsvSource
import org.junit.jupiter.params.provider.ValueSource
import org.mockito.Mockito

internal class DownloadWorkerCleanupTest : DownloadFilmFixture() {
    private class FinishedListener(private val item: DatenDownload) {
        val finished = CountDownLatch(1)

        @Handler
        fun onFinished(event: DownloadFinishedEvent) {
            if (event.download === item) finished.countDown()
        }
    }

    private fun checkCompletion(item: DatenDownload, worker: Thread, execute: () -> Unit) {
        val listener = FinishedListener(item)
        val bus = MessageBus.messageBus
        bus.subscribe(listener)
        try {
            execute()
            assertTrue(listener.finished.await(5, TimeUnit.SECONDS))
            if (item.art == DownloadType.DIRECT) {
                assertFalse(bus.unsubscribe(worker), "Worker remained subscribed after completion")
            }
        } finally {
            val _ = bus.unsubscribe(listener)
            val _ = bus.unsubscribe(worker)
        }
    }

    @ParameterizedTest
    @CsvSource(
        "false,false,error", "false,true,error", "true,false,error", "true,true,error",
        "false,false,cancel", "true,false,cancel", "false,false,interrupt", "true,false,interrupt",
    )
    fun finalizerFailureSurvivesWorkerRemovalAndBlocksPowerOff(cdn: Boolean, trackLate: Boolean, kind: String) =
        withBlockingQueuedFilm { item, data ->
            val run = checkNotNull(item.runtime.runState)
            run.startTime = LocalDateTime.now()
            val entered = CountDownLatch(1)
            val release = CountDownLatch(1)
            val failure = when (kind) {
                "cancel" -> CancellationException("Finalizer cancelled")
                "interrupt" -> InterruptedException("Finalizer interrupted")
                else -> IllegalStateException("Injected notification failure")
            }
            val publisher = NotificationPublisher {
                entered.countDown()
                check(release.await(10, TimeUnit.SECONDS))
                throw failure
            }
            val resolve: suspend (DownloadRunState) -> DirectDownloadTarget = {
                DirectDownloadTarget.Stopped.RESUME_FAILED
            }
            val worker = if (cdn) {
                CdnAwareDirectDownloadThread({ error("Unexpected subscription") }, item, publisher, resolveTarget = resolve)
            } else {
                DirectHttpDownload({ error("Unexpected subscription") }, item, publisher, resolveTarget = resolve)
            }
            val uncaught = AtomicReference<Throwable>()
            worker.setUncaughtExceptionHandler { _, error -> uncaught.set(error) }
            val downloads = data.downloads
            checkCompletion(item, worker) {
                worker.start()
                try {
                    assertWorkerEntered(entered)
                    if (!trackLate) {
                        downloads.trackWorker(worker, run)
                        assertFalse(downloads.pendingFinalizations().isDone)
                        downloads.requestStopForShutdown()
                        assertTrue(run.stoppen)
                    }
                } finally {
                    release.countDown()
                }
                assertTrue(worker.join(java.time.Duration.ofSeconds(5)))
                assertSame(failure, uncaught.get())
                if (trackLate) downloads.trackWorker(worker, run)
            }
            // The drain itself must succeed so CLI history and bookmarks can still be saved.
            downloads.pendingFinalizations().get(5, TimeUnit.SECONDS)
            repeat(2) {
                val clean = downloads.awaitShutdownCleanup(Duration.ZERO)
                assertFalse(clean)
                assertFalse(completeShutdown(true, clean, true) { error("Unexpected power-off") })
            }
            assertTrue(FilmSeenHistoryController.writer.flush())
            assertFalse(checkNotNull(item.film).isSeenInHistory)
        }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun ordinaryFailureAndCancellationStillAllowCleanShutdown(cancel: Boolean) = withQueuedFilm { item, data ->
        val run = checkNotNull(item.runtime.runState)
        run.startTime = LocalDateTime.now()
        val worker = DirectHttpDownload({ error("Unexpected subscription") }, item, {}, resolveTarget = {
            if (cancel) throw CancellationException("Requested stop")
            DirectDownloadTarget.Stopped.RESUME_FAILED
        })
        checkCompletion(item, worker) {
            if (cancel) assertThrows(CancellationException::class.java) { worker.runSynchronously() } else worker.runSynchronously()
            data.downloads.trackWorker(worker, run)
        }
        assertTrue(data.downloads.awaitShutdownCleanup(5.seconds))
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertEquals(cancel, checkNotNull(item.film).isSeenInHistory)
    }

    @Test
    fun outputCloseFailureDuringStopStillReleasesListenerAndSignalsCompletion() = withQueuedFilm { item, data ->
        val run = checkNotNull(item.runtime.runState)
        run.startTime = LocalDateTime.now()
        val worker = DirectHttpDownload({ error("Unexpected subscription") }, item, {}, resolveTarget = {
            it.requestStop()
            DirectDownloadTarget.Ready(dir.resolve("stopped.mp4").toFile())
        })
        checkCompletion(item, worker) {
            Mockito.mockConstruction(DirectDownloadOutput::class.java) { output, _ ->
                Mockito.doThrow(IllegalStateException("Injected close failure")).`when`(output).close()
            }.use {
                assertThrows(IllegalStateException::class.java) { worker.runSynchronously() }
            }
            data.downloads.trackWorker(worker, run)
        }
        assertFalse(data.downloads.awaitShutdownCleanup(5.seconds))
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertTrue(checkNotNull(item.film).isSeenInHistory)
    }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun customProgramFinalizerFailureKeepsPublishedMovieAndReleasesReservation(cancel: Boolean) =
        withQueuedFilm(DownloadType.PROGRAM) { item, data ->
            val file = Path.of(item.targetPathFileName)
            item.programInvocationArray = "custom<>$file"
            val run = checkNotNull(item.runtime.runState)
            run.startTime = LocalDateTime.now()
            val worker = ExternalProgramDownload({ error("Unexpected subscription") }, item, {
                if (cancel) {
                    run.requestStop()
                    throw CancellationException("Custom program finalizer cancelled")
                }
                throw IllegalStateException("Injected custom program notification failure")
            })
            checkCompletion(item, worker) {
                Mockito.mockConstruction(RuntimeExec::class.java) { runtime, context ->
                    val output = Path.of((context.arguments()[4] as List<*>).last() as String)
                    assertNotEquals(file, output)
                    val process = Mockito.mock(Process::class.java)
                    Mockito.`when`(runtime.exec(true)).thenAnswer {
                        Files.write(output, ByteArray(400000))
                        process
                    }
                }.use {
                    val failure = assertThrows(IllegalStateException::class.java) { worker.runSynchronously() }
                    assertEquals(cancel, failure is CancellationException)
                }
                data.downloads.trackWorker(worker, run)
            }
            assertFalse(data.downloads.awaitShutdownCleanup(5.seconds))
            assertTrue(run.isFinished)
            assertEquals(400000L, Files.size(file))
            assertEquals(0, run.outputReservations.get())
            assertTrue(FilmSeenHistoryController.writer.flush())
            assertTrue(checkNotNull(item.film).isSeenInHistory)
        }
}
