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
import mediathek.tool.FileSpecifier
import mediathek.tool.GuiFunktionen
import mediathek.tool.MessageBus
import org.apache.logging.log4j.LogManager
import java.io.File
import java.io.IOException
import java.io.OutputStream
import java.nio.channels.Channels
import java.nio.channels.FileChannel
import java.nio.channels.OverlappingFileLockException
import java.nio.file.FileAlreadyExistsException
import java.nio.file.Files
import java.nio.file.LinkOption
import java.nio.file.NoSuchFileException
import java.nio.file.StandardOpenOption
import java.nio.file.attribute.BasicFileAttributes
import javax.swing.JFrame

internal sealed interface DirectDownloadTarget {
    data class Ready(
        val finalFile: File,
        val partFile: File = DirectDownloadPartFiles.partFileFor(finalFile),
        val resumeOffset: Long = 0,
        val originalFinal: FileState? = finalFile.state(),
        val originalPart: FileState? = partFile.state(),
        val reservation: DownloadReservation? = null,
    ) : DirectDownloadTarget

    enum class Stopped(val state: HttpDownloadState) : DirectDownloadTarget {
        CANCELLED(HttpDownloadState.CANCEL),
        RESUME_FAILED(HttpDownloadState.ERROR),
    }
}

internal data class DirectDownloadChoice(val result: DownloadResult, val proposedTarget: FileSpecifier? = null)

internal suspend fun resolveDirectDownloadTarget(
    download: DatenDownload,
    dialogOwnerProvider: () -> JFrame?,
    cliMode: Boolean = CommandLineOptions.isDownloadAndQuit,
    prompt: () -> DirectDownloadChoice = {
        val dialog = DialogContinueDownload(dialogOwnerProvider(), download, true)
        dialog.isVisible = true
        DirectDownloadChoice(dialog.result, dialog.proposedTarget)
    },
    run: DownloadRunState? = download.runtime.runState,
): DirectDownloadTarget {
    if (run != null && (run.stoppen || download.runtime.runState !== run)) return DirectDownloadTarget.Stopped.CANCELLED
    createDownloadTargetDirectory(download.targetPath)
    val file = File(download.targetPathFileName)
    var owner: DownloadReservation? = null
    fun reserve(destination: File): Boolean {
        if (run == null) return true
        val next = DownloadReservation(destination, run)
        try {
            if (!next.acquire()) return false
        } catch (ex: IOException) {
            run.preventAutomaticRetry()
            throw ex
        }
        owner?.releaseAfter(null)
        owner = next
        return true
    }
    var transferred = false
    try {
        if (!reserve(file)) return DirectDownloadTarget.Stopped.CANCELLED
        val result = selectDirectTarget(download, file, cliMode, prompt, run, ::reserve)
        if (result !is DirectDownloadTarget.Ready) return result
        transferred = true
        return result.copy(reservation = owner)
    } finally {
        if (!transferred) owner?.releaseAfter(null)
    }
}

private suspend fun selectDirectTarget(
    download: DatenDownload,
    file: File,
    cliMode: Boolean,
    prompt: () -> DirectDownloadChoice,
    run: DownloadRunState?,
    reserve: (File) -> Boolean,
): DirectDownloadTarget {
    fun cancelled() = run != null && (run.stoppen || download.runtime.runState !== run)
    if (cancelled()) return DirectDownloadTarget.Stopped.CANCELLED
    val target = DirectDownloadTarget.Ready(file)
    if (target.originalPart == null && target.originalFinal == null) return target

    val choice = if (cliMode) {
        logger.info("CLI download mode: continuing existing direct download for {}", download.targetPathFileName)
        DirectDownloadChoice(DownloadResult.CONTINUE)
    } else {
        SwingDispatch.call { if (cancelled()) null else prompt() }
    }
    if (choice == null || choice.result == DownloadResult.CANCELLED || cancelled()) {
        return DirectDownloadTarget.Stopped.CANCELLED
    }

    val selection = choice.proposedTarget
    if (choice.result == DownloadResult.RESTART_WITH_NEW_NAME && selection != null) {
        val path = GuiFunktionen.addsPfad(selection.path, selection.fileName)
        if (path != target.finalFile.path) {
            createDownloadTargetDirectory(selection.path)
            val destination = File(path)
            if (!reserve(destination)) return DirectDownloadTarget.Stopped.CANCELLED
            val renamed = DirectDownloadTarget.Ready(destination)
            if (renamed.originalFinal != null || renamed.originalPart != null) {
                return DirectDownloadTarget.Stopped.RESUME_FAILED
            }
            // Admission and stop use the same lock order. The modal dialog only proposes a path.
            synchronized(run ?: download.runtime) {
                synchronized(download.runtime) {
                    if (cancelled() || download.targetPathFileName != target.finalFile.path) {
                        return DirectDownloadTarget.Stopped.CANCELLED
                    }
                    download.setTarget(selection)
                }
            }
            MessageBus.messageBus.publishAsync(DownloadListChangedEvent())
            return renamed
        }
    }

    if (cancelled()) return DirectDownloadTarget.Stopped.CANCELLED
    val unchanged = try {
        target.originalFinal == target.finalFile.state() && target.originalPart == target.partFile.state()
    } catch (ex: IOException) {
        logger.error("Cannot verify direct download target", ex)
        false
    }
    if (!unchanged) {
        return DirectDownloadTarget.Stopped.RESUME_FAILED
    }
    if (choice.result == DownloadResult.RESTART_WITH_NEW_NAME) return target
    return resumeDirectDownload(target, target.originalPart != null, run, ::cancelled)
}

internal data class FileState(val key: Any?, val size: Long, val modified: java.nio.file.attribute.FileTime)

internal fun File.state(): FileState? = try {
    val attributes = Files.readAttributes(toPath(), BasicFileAttributes::class.java, LinkOption.NOFOLLOW_LINKS)
    if (!attributes.isRegularFile) throw IOException("Not a regular download file: $this")
    FileState(attributes.fileKey(), attributes.size(), attributes.lastModifiedTime())
} catch (_: NoSuchFileException) {
    null
}

/** One worker owns the part across HTTP retries and CDN chunks. Never truncate before verification. */
internal class DirectDownloadOutput(
    private val target: DirectDownloadTarget.Ready,
    private val run: DownloadRunState,
    private val tryLock: (FileChannel) -> Boolean = { it.tryLock() != null },
) : AutoCloseable {
    private val reservation = target.reservation ?: DownloadReservation(target.finalFile, run)
    private var held: FileChannel? = null
    private var opened: FileState? = null
    private var restart: File? = null
    private var preserved: FileChannel? = null
    private var preservedState: FileState? = null

    // A 416 does not authorize destroying the existing partial. Keep its reservation
    // while a full response (including any transient retries) is validated.
    fun stageRestart() {
        if (restart != null) return
        val old = held ?: acquire()
        val state = target.partFile.state() ?: conflict()
        verify(state.key == opened?.key && state.size == old.size())
        val path = Files.createFile(target.partFile.toPath().resolveSibling(".mv-restart-${java.util.UUID.randomUUID()}.part"))
        restart = path.toFile()
        preserved = old
        preservedState = state
        held = FileChannel.open(path, StandardOpenOption.WRITE, LinkOption.NOFOLLOW_LINKS)
        opened = restart?.state()
    }

    private fun conflict(): Nothing {
        // An unattended retry would treat the other transfer's file as our own.
        run.preventAutomaticRetry()
        throw IOException("Download target changed: ${target.finalFile}")
    }

    private fun verify(condition: Boolean) {
        if (!condition) conflict()
    }

    private fun lockPartIfSupported(channel: FileChannel) {
        val locked = try {
            tryLock(channel)
        } catch (_: OverlappingFileLockException) {
            conflict()
        } catch (ex: IOException) {
            // UnixFileDispatcherImpl.lock0 exposes ENOTSUP only through the exception text.
            if (ex.message != "Operation not supported") throw ex
            logger.warn("Native locking unsupported for {}. Only this JVM's reservation applies.", target.partFile)
            return
        }
        verify(locked)
    }

    private fun acquire(): FileChannel {
        try {
            verify(reservation.acquire())
        } catch (_: IOException) {
            conflict()
        }
        val path = target.partFile.toPath()
        val previous = target.originalPart
        val channel = try {
            if (previous == null) {
                FileChannel.open(path, StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE)
            } else {
                FileChannel.open(path, StandardOpenOption.WRITE, LinkOption.NOFOLLOW_LINKS)
            }
        } catch (_: FileAlreadyExistsException) {
            conflict()
        } catch (_: NoSuchFileException) {
            conflict()
        }
        try {
            lockPartIfSupported(channel)
            val current = target.partFile.state() ?: conflict()
            verify(if (previous == null) current.size == 0L else current == previous)
            opened = current
            held = channel
            return channel
        } catch (ex: Exception) {
            channel.close()
            throw ex
        }
    }

    // Keep the channel and any native lock across chunk boundaries, transient retries and the final rename.
    fun open(offset: Long): OutputStream {
        verify(target.finalFile.state() == target.originalFinal)
        val channel = held ?: acquire()
        verify(offset == 0L || channel.size() == offset)
        synchronized(run) {
            if (run.stoppen) throw IOException("Download cancelled")
            if (offset == 0L) channel.truncate(0)
            channel.position(offset)
        }
        return object : java.io.FilterOutputStream(Channels.newOutputStream(channel)) {
            override fun write(bytes: ByteArray, off: Int, len: Int) = out.write(bytes, off, len)
            override fun close() = flush()
        }
    }

    fun rollback(offset: Long) {
        checkNotNull(held).truncate(offset)
    }

    fun publish(length: Long, validateFilm: Boolean = true): PublishedDownload {
        val channel = checkNotNull(held)
        val current = try {
            synchronized(run) {
                if (run.stoppen) throw IOException("Download cancelled")
                val candidate = restart ?: target.partFile
                if (restart != null) verify(target.partFile.state() == preservedState)
                val part = candidate.state() ?: conflict()
                verify(part.key == opened?.key && part.size == length && channel.size() == length)
                verify(target.finalFile.state() == target.originalFinal)
                if (validateFilm && !DownloadCompletionValidator.isSuccessfulDownload(candidate, run)) {
                    throw IOException("Invalid download output: ${target.partFile}")
                }
                publishVerified(candidate, target.finalFile, target.originalFinal)
                if (restart != null) {
                    restart = null
                    try {
                        if (target.partFile.state() == preservedState) Files.delete(target.partFile.toPath())
                    } catch (ex: IOException) {
                        logger.warn("Cannot remove superseded partial {}", target.partFile, ex)
                    }
                }
                part
            }
        } catch (_: FileAlreadyExistsException) {
            conflict()
        }
        // Windows can update the last-write timestamp when the last write handle closes.
        closeChannels()
        val published = target.finalFile.state() ?: conflict()
        verify(published.key == current.key && published.size == length)
        return PublishedDownload(target.finalFile, published)
    }

    private fun closeChannels() {
        try {
            held?.close()
        } finally {
            held = null
            preserved?.close()
            preserved = null
        }
    }

    // Retain the pathname through metadata replacement, even on Windows
    // where the write handle must close before checking the timestamp.
    override fun close() {
        try {
            closeChannels()
        } finally {
            try {
                restart?.let { Files.deleteIfExists(it.toPath()) }
            } finally {
                reservation.releaseAfter(null)
            }
        }
    }
}

// Move the approved destination aside and verify what actually moved. Never
// grant overwrite permission to a pathname another transfer can acquire.
internal fun publishVerified(part: File, target: File, approved: FileState?) {
    if (target.state() != approved) throw FileAlreadyExistsException(target.path)
    val destination = target.toPath()
    val backup = approved?.let {
        val saved = destination.resolveSibling(".${java.util.UUID.randomUUID()}.previous")
        Files.move(destination, saved)
    }
    try {
        if (backup != null && backup.toFile().state() != approved) throw FileAlreadyExistsException(target.path)
        DirectDownloadPartFiles.moveCompletedPartToFinal(part, target, false)
    } catch (failure: Exception) {
        if (backup != null) {
            try {
                Files.move(backup, destination)
            } catch (restore: IOException) {
                logger.error("Previous download retained at {}", backup, restore)
                failure.addSuppressed(restore)
            }
        }
        throw failure
    }
    if (backup != null) {
        try {
            Files.delete(backup)
        } catch (ex: IOException) {
            logger.warn("Previous download retained at {}", backup, ex)
        }
    }
}

internal class PublishedDownload(val file: File, private var identity: FileState) {
    // Use the verified snapshot identity, never adopt whatever happens to be
    // at the destination after the metadata move.
    fun metadataPublished(snapshot: FileState) {
        identity = snapshot
    }

    fun matches(): Boolean = try {
        file.state() == identity
    } catch (_: IOException) {
        false
    }
}

private fun resumeDirectDownload(
    target: DirectDownloadTarget.Ready,
    hasPartFile: Boolean,
    run: DownloadRunState?,
    cancelled: () -> Boolean,
): DirectDownloadTarget {
    if (cancelled()) return DirectDownloadTarget.Stopped.CANCELLED
    if (!hasPartFile) {
        try {
            synchronized(run ?: target) {
                if (cancelled()) return DirectDownloadTarget.Stopped.CANCELLED
                DirectDownloadPartFiles.moveLegacyFinalFileToPart(target.finalFile, target.partFile)
            }
        } catch (ex: IOException) {
            logger.error("Failed to move existing download to part file", ex)
            return DirectDownloadTarget.Stopped.RESUME_FAILED
        }
    }
    val part = target.originalPart ?: target.originalFinal ?: return DirectDownloadTarget.Stopped.RESUME_FAILED
    return target.copy(resumeOffset = part.size, originalPart = part, originalFinal = if (hasPartFile) target.originalFinal else null)
}

private val logger = LogManager.getLogger()
