package mediathek.controller.starter

import kotlinx.coroutines.CancellationException
import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.runBlocking
import mediathek.config.CommandLineOptions
import mediathek.config.Konstanten
import mediathek.controller.history.AboHistoryController
import mediathek.daten.DatenDownload
import mediathek.daten.DownloadSource
import mediathek.gui.dialog.DialogContinueDownload
import mediathek.gui.messages.DownloadFinishedEvent
import mediathek.gui.messages.DownloadListChangedEvent
import mediathek.gui.messages.DownloadStartEvent
import mediathek.swing.SwingDispatch
import mediathek.tool.FileSpecifier
import mediathek.tool.MessageBus
import mediathek.tool.notification.NotificationPublisher
import org.apache.logging.log4j.LogManager
import java.io.File
import java.io.IOException
import java.nio.file.Files
import java.nio.file.LinkOption.NOFOLLOW_LINKS
import java.nio.file.Path
import java.nio.file.attribute.PosixFileAttributeView
import java.util.concurrent.TimeUnit.SECONDS
import javax.swing.JFrame

/**
 * Download files via an external program.
 */
class ExternalProgramDownload(
    private val aboHistoryControllerProvider: () -> AboHistoryController,
    private val datenDownload: DatenDownload,
    private val notificationPublisher: NotificationPublisher,
    private val dialogOwnerProvider: () -> JFrame? = { null },
    private val recoveryNanoTime: () -> Long = System::nanoTime,
) : Thread("EXTERNAL PROGRAM DL THREAD: ${datenDownload.title}") {

    private val start: DownloadRunState = checkNotNull(datenDownload.runtime.runState)
    private var file: File
    private var ffmpegOutput: FfmpegMp4Output? = null
    private var subtitleOnly = false
    private var approved: FileState? = null
    private var reservation: DownloadReservation? = null
    private var privateOutput: Path? = null
    private var publishedOutput: PublishedDownload? = null
    private var beforeAttempt: Path? = null
    private var previousIdentity: FileState? = null
    private var previousLink: Path? = null
    private val programArguments = ExternalDownloadArguments(datenDownload)
    private val snapshots = mutableListOf<Path>()
    private var priorCompanions = emptyMap<Path, FileState?>()

    internal fun awaitOutputRelease() {
        ffmpegOutput?.awaitRelease()
        reservation?.awaitRelease()
    }
    private var stagedAttempt: RuntimeExec? = null
    private var state = HttpDownloadState.DOWNLOAD
    private var ancillaryDownloads = DirectDownloadAncillaryFiles.empty(logger)

    init {
        start.markRunning()
        val targetFileName = datenDownload.targetPathFileName

        // JDK 25+ workaround
        val fileName = if (Runtime.version().feature() > 24 && targetFileName.isEmpty()) {
            EMPTY_FILENAME_JDK25_WORKAROUND
        } else {
            targetFileName
        }

        file = File(fileName)
        DownloadStartEventPublisher.publish(datenDownload)
    }

    override fun run() = start.runWorker {
        try {
            executeDownload()
        } finally {
            start.runFinalization { MessageBus.messageBus.publish(DownloadFinishedEvent(datenDownload)) }
        }
    }

    private fun executeDownload() {
        MessageBus.messageBus.publishAsync(DownloadStartEvent())

        runBlocking {
            try {
                subtitleOnly = programArguments.isSubtitleOnlyInvocation(file)
                ffmpegOutput = FfmpegMp4Output.forDownload(datenDownload, start)
                createDownloadTargetDirectory(datenDownload.targetPath)

                if (!start.stoppen && !cancelDownload() && !start.stoppen) {
                    processDownload()
                }
            } catch (ex: CancellationException) {
                start.requestStop()
                throw ex
            } catch (_: SnapshotCancelled) {
                // A detached run still needs failure compensation for its seen mark.
                if (!start.stoppen && !start.shuttingDown) start.markError()
            } catch (ex: Exception) {
                if (!start.stoppen) {
                    logger.error("External-program download failed for {}", datenDownload.targetPathFileName, ex)
                    start.markError()
                    state = HttpDownloadState.ERROR
                    showDownloadError(ex.localizedMessage)
                }
            } finally {
                start.runFinalization { finish() }
            }
        }
    }

    private suspend fun finish() {
        try {
            // A change at an arbitrary program's destination cannot establish ownership.
            val published = publishedOutput
            DownloadCompletionHandler.finalizeDownload(
                datenDownload, start, state, notificationPublisher,
                handleTargetFile = published != null,
                minimumOutputBytes = if (subtitleOnly) MIN_SUBTITLE_OUTPUT_BYTES else Konstanten.MIN_FILM_FILE_SIZE_KB,
                publishedTarget = published,
            )
        } finally {
            try {
                waitForPendingDownloads()
            } finally {
                ffmpegOutput?.releaseAfter(start.process)
                reservation?.releaseAfter(start.process, ::finishPrivateOutput)
            }
        }
    }

    private fun CoroutineScope.startAncillaryDownloads() {
        ancillaryDownloads = DirectDownloadAncillaryFiles.start(this, datenDownload, start, logger, exportSubtitles = !subtitleOnly)
    }

    private fun finishPrivateOutput() {
        val output = privateOutput ?: return
        privateOutput = null
        try {
            // Keep the largest attempt, even if a retry truncated the file.
            previousLink?.let { Files.deleteIfExists(it) }
            val candidates = snapshots + listOf(output)
            val best = if (subtitleOnly || publishedOutput != null) null else candidates
                .filter { Files.isRegularFile(it, NOFOLLOW_LINKS) }
                .maxByOrNull { Files.size(it) }
            if (best != null && Files.size(best) >= Konstanten.MIN_FILM_FILE_SIZE_KB) {
                val partial = checkNotNull(reservation).recoveryPath
                val destination = if (Files.exists(partial, NOFOLLOW_LINKS)) {
                    partial.resolveSibling(".mv-${java.util.UUID.randomUUID()}.partial")
                } else partial
                if (best == output) {
                    // A descendant may still hold the program's descriptor. Never
                    // expose it as a stable recovery file. Bound shutdown cleanup.
                    var stoppedAt: Long? = null
                    val recovery = Files.createTempFile(output.parent, "recovery-", ".tmp")
                    try {
                        ExternalFileSnapshot.copy(best, recovery, Files.size(best)) {
                            if (!transferCurrent()) {
                                val now = recoveryNanoTime()
                                val startTime = stoppedAt ?: now.also { stoppedAt = it }
                                now - startTime < SECONDS.toNanos(2)
                            } else true
                        }
                        Files.move(recovery, destination)
                    } catch (ex: SnapshotCancelled) {
                        // Only the bounded recovery copy timed out. Keep the original and
                        // retry snapshots private. A failed stream close still matters.
                        if (ex.suppressed.isNotEmpty()) throw ex
                        logger.warn("Recovery deadline reached. Incomplete external download retained at {}", output)
                        return
                    } finally {
                        Files.deleteIfExists(recovery)
                    }
                } else {
                    // A verified retry backup is already independent.
                    Files.move(best, destination)
                }
                logger.info("Incomplete external download retained at {}", destination)
            }
            candidates.forEach { Files.deleteIfExists(it) }
            Files.deleteIfExists(output.parent)
        } catch (_: java.nio.file.DirectoryNotEmptyException) {
            // Preserve files with a conflicting destination and unrecognized
            // program outputs. Never recursively delete a custom PSet's files.
            logger.warn("Additional program output retained in {}", output.parent)
        } catch (ex: IOException) {
            start.recordCleanupFailure()
            logger.warn("Could not finish temporary download output {}", output, ex)
        }
    }

    // Keep continuation files available to the program, but only publish
    // companions produced or updated during the successful attempt.
    private fun companionStates(output: Path): Map<Path, FileState> = buildMap {
        val prefix = file.nameWithoutExtension + "."
        Files.list(output.parent).use { files ->
            files.forEach { source ->
                if (source != output && source !in snapshots &&
                    programArguments.isCompanion(source, prefix) &&
                    Files.isRegularFile(source, NOFOLLOW_LINKS)
                ) source.toFile().state()?.let { put(source, it) }
            }
        }
    }

    private fun preservePermissions(source: Path, copy: Path) {
        val view = Files.getFileAttributeView(source, PosixFileAttributeView::class.java, NOFOLLOW_LINKS) ?: return
        Files.setPosixFilePermissions(copy, view.readAttributes().permissions())
    }

    private fun prepareCompanionRetry(output: Path): Map<Path, FileState?> =
        companionStates(output).mapValues { [source, identity] ->
            // Preserve continuation bytes but detach descriptors inherited by
            // the failed process's children before measuring the next attempt.
            try {
                val copy = Files.createTempFile(output.parent, "resume-", ".tmp")
                try {
                    ExternalFileSnapshot.copy(source, copy, identity.size, ::transferCurrent)
                    preservePermissions(source, copy)
                    if (source.toFile().state() != identity) return@mapValues null
                    Files.move(copy, source, java.nio.file.StandardCopyOption.REPLACE_EXISTING)
                    source.toFile().state()
                } finally {
                    Files.deleteIfExists(copy)
                }
            } catch (ex: SnapshotCancelled) {
                throw ex
            } catch (ex: IOException) {
                logger.warn("Cannot isolate companion for retry, retaining privately: {}", source, ex)
                null
            }
        }

    private fun publishCompanions(output: Path) {
        for ([source, identity] in companionStates(output)) {
            if (!transferCurrent()) return
            if (source in priorCompanions && (priorCompanions[source] == null || priorCompanions[source] == identity)) continue
            val name = source.fileName
            val destination = file.toPath().resolveSibling(name)
            val owner = DownloadReservation(destination.toFile(), start, suffix = null)
            try {
                if (!owner.acquire() || Files.exists(destination, NOFOLLOW_LINKS)) continue
                val copy = Files.createTempFile(output.parent, "companion-", ".tmp")
                try {
                    ExternalFileSnapshot.copy(source, copy, identity.size, ::transferCurrent)
                    preservePermissions(source, copy)
                    synchronized(start) {
                        synchronized(datenDownload.runtime) {
                            if (!transferCurrent() || source.toFile().state() != identity || publishedOutput?.matches() != true ||
                                File(datenDownload.targetPathFileName) != file
                            ) continue
                            Files.move(copy, destination)
                        }
                    }
                    Files.deleteIfExists(source)
                } finally {
                    Files.deleteIfExists(copy)
                }
            } catch (ex: IOException) {
                logger.warn("Cannot publish companion {}", destination, ex)
            } finally {
                owner.releaseAfter(null)
            }
        }
    }

    private fun CoroutineScope.processDownload() {
        var ancillaryStarted = false
        var stat = STAT_START

        while (stat < STAT_ENDE) {
            stat = when (stat) {
                STAT_START -> {
                    val started = !start.stoppen && starten()
                    if (started && !ancillaryStarted) {
                        synchronized(start) {
                            if (!start.stoppen && datenDownload.runtime.runState === start) {
                                startAncillaryDownloads()
                                ancillaryStarted = true
                            }
                        }
                    }
                    when {
                        start.stoppen -> {
                            // Cancellation may arrive while ProcessBuilder.start() is returning.
                            // Clean up before bypassing the normal running-process polling path.
                            stopProcess()
                            STAT_FERTIG_OK
                        }
                        started -> if (datenDownload.isDownloadManager) STAT_FERTIG_OK else STAT_LAUFEN
                        else -> STAT_RESTART
                    }
                }

                STAT_LAUFEN -> laufendenDownloadPruefen()
                STAT_RESTART -> when {
                    start.stoppen -> STAT_FERTIG_OK
                    datenDownload.isRestart && start.startcounter < Konstanten.MAX_EXTERNAL_STARTS -> STAT_START
                    else -> STAT_FERTIG_FEHLER
                }

                STAT_PRUEFEN -> if (finishSuccessfulProcess()) STAT_FERTIG_OK else STAT_FERTIG_FEHLER

                STAT_FERTIG_FEHLER -> {
                    if (!start.stoppen) start.markError()
                    STAT_ENDE
                }

                STAT_FERTIG_OK -> {
                    if (!start.stoppen) start.markFinished()
                    STAT_ENDE
                }

                else -> STAT_ENDE
            }
        }
    }

    private fun transferCurrent() = !start.stoppen && !start.shuttingDown && datenDownload.runtime.runState === start

    private fun finishSuccessfulProcess(): Boolean {
        if (datenDownload.isDownloadManager || (ffmpegOutput == null && datenDownload.quelle == DownloadSource.BUTTON)) return true
        val staged = ffmpegOutput
        val candidate = staged?.partFile ?: privateOutput?.toFile() ?: return false
        val original = candidate.state() ?: return false
        // A zero exit code alone must not publish the previous failed attempt.
        beforeAttempt?.let { previous ->
            with(checkNotNull(previousIdentity)) {
                val replaced = previousLink?.let { !Files.isSameFile(it, candidate.toPath()) }
                    ?: (key != null && original.key != null && key != original.key)
                // Continuation tools may merely restore the server timestamp.
                // Without a replacement or different bytes there is no evidence of progress.
                if (!replaced && size == original.size &&
                    ExternalFileSnapshot.matches(previous, candidate.toPath(), original.size, ::transferCurrent)
                ) return false
            }
        }
        // Subtitle cue timestamps do not measure completion of the conversion.
        val valid = if (subtitleOnly) {
            DownloadCompletionValidator.isSuccessfulDownload(candidate, null, MIN_SUBTITLE_OUTPUT_BYTES)
        } else {
            DownloadCompletionValidator.isSuccessfulDownload(candidate, start.takeUnless { datenDownload.quelle == DownloadSource.BUTTON })
        }
        if (!valid) return false
        // A descendant can retain an open descriptor even after the launcher
        // exits. Renaming that inode would let it modify the published film.
        val source = candidate.toPath()
        val snapshot = Files.createTempFile(source.toAbsolutePath().parent, ".mv-publish-", ".tmp")
        try {
            ExternalFileSnapshot.copy(source, snapshot, original.size, ::transferCurrent)
            // Temporary files default to owner-only access on POSIX. Retain the
            // external program's permissions for the completed film.
            preservePermissions(source, snapshot)
            val identity = snapshot.toFile().state() ?: return false
            synchronized(start) {
                synchronized(datenDownload.runtime) {
                    if (!transferCurrent() ||
                        File(datenDownload.targetPathFileName) != file || candidate.state() != original
                    ) return false
                    publishVerified(snapshot.toFile(), file, approved)
                    publishedOutput = PublishedDownload(file, identity)
                }
            }
            if (staged != null) {
                try {
                    if (candidate.state()?.key == original.key) Files.deleteIfExists(source)
                } catch (ex: IOException) {
                    logger.warn("Cannot remove staged FFmpeg output {}", source, ex)
                }
            }
        } finally {
            Files.deleteIfExists(snapshot)
        }
        // Complete companion publication while we still own the original
        // identity, before optional metadata processing replaces the movie.
        privateOutput?.let { output ->
            try {
                publishCompanions(output)
            } catch (ex: IOException) {
                logger.warn("Cannot enumerate companion files in {}", output.parent, ex)
            }
        }
        // The CLI must keep waiting until the subscription write has completed.
        if (datenDownload.isFromAbo) {
            DownloadCompletionValidator.recordSuccessfulAboDownload(aboHistoryControllerProvider(), datenDownload)
        }
        return true
    }

    private fun laufendenDownloadPruefen(): Int {
        val process = checkNotNull(start.process)
        if (start.stoppen) {
            stopProcess()
            return STAT_FERTIG_OK
        }
        val exitCode = try {
            process.exitValue()
        } catch (_: IllegalThreadStateException) {
            try {
                sleep(PROCESS_POLL_DELAY_MILLIS)
            } catch (_: InterruptedException) {
                currentThread().interrupt()
            }
            return STAT_LAUFEN
        }
        stagedAttempt?.awaitProgress()
        if (start.stoppen) return STAT_FERTIG_OK
        if (exitCode != 0) return STAT_RESTART

        // FFmpeg can skip frames, so near-complete progress counts as complete after a successful exit.
        if (start.percent > 990) start.updateProgress(DownloadRunState.PROGRESS_FERTIG)
        return STAT_PRUEFEN
    }

    private fun stopProcess() {
        val process = start.process ?: return
        process.destroy()
        if ((ffmpegOutput != null || privateOutput != null) && process.isAlive && !process.waitFor(FFMPEG_STOP_GRACE_SECONDS, SECONDS)) {
            // FFmpeg can defer SIGTERM while blocked reading a stream segment.
            process.destroyForcibly()
            process.waitFor(FFMPEG_STOP_GRACE_SECONDS, SECONDS)
        }
    }

    private suspend fun waitForPendingDownloads() {
        ancillaryDownloads.await(publishedOutput)
    }

    // Only a private path can establish that a successful process produced this file.
    // Keep the extension for programs that infer the output format from the name.
    private fun preparePrivateOutput(args: List<String>): List<String> {
        val output = privateOutput ?: run {
            val directory = Files.createTempDirectory(file.toPath().toAbsolutePath().parent, ".mv-download-")
            directory.resolve(file.name).also { privateOutput = it }
        }
        if (subtitleOnly) Files.deleteIfExists(output)
        // Keep the program's continuation path intact, but never let a later
        // invocation destroy the only recoverable copy of an earlier attempt.
        previousLink?.let { Files.deleteIfExists(it) }
        previousLink = null
        previousIdentity = output.toFile().state()
        beforeAttempt = previousIdentity?.let {
            val snapshot = Files.createTempFile(output.parent, "retry-", ".tmp")
            try {
                ExternalFileSnapshot.copy(output, snapshot, it.size, ::transferCurrent)
            } catch (ex: IOException) {
                Files.deleteIfExists(snapshot)
                throw ex
            }
            snapshots.add(snapshot)
            // Keep unknown custom programs resume-compatible. Known overwrite
            // commands can prove a fresh write even for byte-identical content.
            if (programArguments.writesFreshOutput(args)) {
                if (output.toFile().state() != it) throw IOException("Retry output changed during copy")
                Files.delete(output)
                return@let null
            }
            // Keep the command path and continuation bytes, but detach any
            // descriptor still held by a child of the previous invocation.
            val continuation = Files.createTempFile(output.parent, "resume-", ".tmp")
            try {
                ExternalFileSnapshot.copy(snapshot, continuation, it.size, ::transferCurrent)
                preservePermissions(output, continuation)
                if (output.toFile().state() != it) throw IOException("Retry output changed during copy")
                Files.move(continuation, output, java.nio.file.StandardCopyOption.REPLACE_EXISTING)
            } finally {
                Files.deleteIfExists(continuation)
            }
            previousIdentity = checkNotNull(output.toFile().state())
            // Some filesystems (notably Windows providers) omit fileKey.
            // Keep an identity witness separate from the independent backup.
            if (previousIdentity?.key == null) {
                val link = output.resolveSibling(java.util.UUID.randomUUID().toString())
                previousLink = try {
                    Files.createLink(link, output)
                } catch (_: UnsupportedOperationException) {
                    null
                } catch (_: IOException) {
                    null
                }
            }
            snapshot
        }
        priorCompanions = if (start.startcounter > 1) prepareCompanionRetry(output) else emptyMap()
        return programArguments.stage(args, file, output, checkNotNull(reservation)::matchesBasename)
    }

    private fun starten(): Boolean {
        // die Reihenfolge: startcounter - logStart ist wichtig!
        start.incrementStartCounter()
        DownloadLogMessages.logStart(datenDownload, start)
        val output = ffmpegOutput
        val preparedArguments = ArteHlsDownloadPreparer.prepare(datenDownload)
        if (start.stoppen) return false
        val arguments = if (output != null) {
            val stagedArguments = output.prepareAttempt(preparedArguments) ?: return false
            if (start.stoppen) return false
            start.updateProgress(DownloadRunState.PROGRESS_NICHT_GESTARTET)
            if (!datenDownload.runtime.updateSize(start) { aktSize = 0 }) return false
            stagedArguments
        } else if (datenDownload.quelle != DownloadSource.BUTTON && !datenDownload.isDownloadManager) {
            val owner = reservation ?: DownloadReservation(file, start, ".partial").also { reservation = it }
            if (!owner.acquire()) return false
            if (start.startcounter > 1) start.updateProgress(DownloadRunState.PROGRESS_NICHT_GESTARTET)
            preparePrivateOutput(preparedArguments ?: programArguments.invocationArguments())
        } else {
            preparedArguments
        }
        if (start.stoppen || datenDownload.runtime.runState !== start) return false
        val runtimeExec = RuntimeExec(
            datenDownload.runtime.filmSize,
            start,
            datenDownload.programInvocation,
            datenDownload.programInvocationArray,
            arguments,
        )
        if (output != null || privateOutput != null) stagedAttempt = runtimeExec
        start.process = runtimeExec.exec(true)
        return start.process != null
    }

    private suspend fun cancelDownload(): Boolean {
        if (datenDownload.isDownloadManager) {
            // da kuemmert sich ein anderes Programm darum
            return false
        }
        if (ffmpegOutput == null && datenDownload.quelle == DownloadSource.BUTTON) return false
        approved = file.state() ?: return false

        if (CommandLineOptions.isDownloadAndQuit) {
            return resolveExistingDownloadForCli()
        }

        return SwingDispatch.call(::abbrechen)
    }

    private fun abbrechen(): Boolean {
        if (start.stoppen || datenDownload.runtime.runState !== start) {
            state = HttpDownloadState.CANCEL
            return true
        }
        if (!targetExists()) {
            approved = null
            return false
        }
        val dialog = DialogContinueDownload(dialogOwnerProvider(), datenDownload, false)
        dialog.isVisible = true
        return applyDialogChoice(dialog.result, dialog.proposedTarget)
    }

    internal fun applyDialogChoice(result: DialogContinueDownload.DownloadResult, selection: FileSpecifier?): Boolean {
        synchronized(start) {
            synchronized(datenDownload.runtime) {
                if (!transferCurrent() ||
                    File(datenDownload.targetPathFileName) != file || result == DialogContinueDownload.DownloadResult.CANCELLED
                ) {
                    state = HttpDownloadState.CANCEL
                    return true
                }
                if (result == DialogContinueDownload.DownloadResult.CONTINUE) {
                    if (approved == null || file.state() != approved) throw IOException("Download target changed: $file")
                    return false
                }
                approved = null
                datenDownload.setTarget(checkNotNull(selection))
                datenDownload.rebuildInvocation()
                file = File(datenDownload.targetPathFileName)
                subtitleOnly = programArguments.isSubtitleOnlyInvocation(file)
                ffmpegOutput = FfmpegMp4Output.forDownload(datenDownload, start)
            }
        }
        MessageBus.messageBus.publishAsync(DownloadListChangedEvent())
        createDownloadTargetDirectory(checkNotNull(selection).path)
        return false
    }

    private fun resolveExistingDownloadForCli(): Boolean {
        logger.info(
            "CLI download mode: overwriting existing external-program target for {}",
            datenDownload.targetPathFileName
        )
        return applyDialogChoice(DialogContinueDownload.DownloadResult.CONTINUE, null)
    }

    private fun targetExists(): Boolean =
        if (ffmpegOutput == null) file.exists() else Files.exists(file.toPath(), NOFOLLOW_LINKS)

    private val errorReporter = DownloadErrorReporter(datenDownload, dialogOwnerProvider, logger)

    private fun showDownloadError(message: String?) = errorReporter.showDownloadError(message)

    companion object {
        private const val MIN_SUBTITLE_OUTPUT_BYTES = 1L
        private const val STAT_START = 0
        private const val STAT_LAUFEN = 1
        private const val STAT_RESTART = 3
        private const val STAT_PRUEFEN = 4

        // ab hier ist schluss
        private const val STAT_FERTIG_OK = 10
        private const val STAT_FERTIG_FEHLER = 11
        private const val STAT_ENDE = 99

        private const val PROCESS_POLL_DELAY_MILLIS = 2_000L
        private const val FFMPEG_STOP_GRACE_SECONDS = 1L
        private const val EMPTY_FILENAME_JDK25_WORKAROUND =
            "ORACLE/DO/NOT/FUCK/AROUND/WITH/CORE/JAVA/CLASSES/WITHOUT/COMPATIBILITY/SWITCH"

        private val logger = LogManager.getLogger(ExternalProgramDownload::class.java)
    }
}

private class SnapshotCancelled : java.io.InterruptedIOException("External file operation cancelled")

/** Work only on the captured extent, even if a descendant keeps appending. */
internal object ExternalFileSnapshot {
    private const val BLOCK = 256 * 1024

    fun copy(source: Path, destination: Path, size: Long, current: () -> Boolean) {
        Files.newInputStream(source, NOFOLLOW_LINKS).use { input ->
            Files.newOutputStream(destination, NOFOLLOW_LINKS, java.nio.file.StandardOpenOption.WRITE,
                java.nio.file.StandardOpenOption.TRUNCATE_EXISTING).use { output ->
                val buffer = ByteArray(BLOCK)
                blocks(size, current) { count ->
                    if (input.readNBytes(buffer, 0, count) != count) throw IOException("External output truncated")
                    output.write(buffer, 0, count)
                }
            }
        }
        if (!matches(source, destination, size, current)) throw IOException("External output changed during copy")
    }

    fun matches(first: Path, second: Path, size: Long, current: () -> Boolean): Boolean {
        Files.newInputStream(first, NOFOLLOW_LINKS).use { left ->
            Files.newInputStream(second, NOFOLLOW_LINKS).use { right ->
                val a = ByteArray(BLOCK)
                val b = ByteArray(BLOCK)
                blocks(size, current) { count ->
                    if (left.readNBytes(a, 0, count) != count || right.readNBytes(b, 0, count) != count ||
                        !java.util.Arrays.equals(a, 0, count, b, 0, count)
                    ) return false
                }
                return left.read() == -1 && right.read() == -1
            }
        }
    }

    private inline fun blocks(size: Long, current: () -> Boolean, consume: (Int) -> Unit) {
        var remaining = size
        while (remaining > 0) {
            if (!current()) throw SnapshotCancelled()
            val count = minOf(remaining, BLOCK.toLong()).toInt()
            consume(count)
            remaining -= count
        }
        if (!current()) throw SnapshotCancelled()
    }
}
