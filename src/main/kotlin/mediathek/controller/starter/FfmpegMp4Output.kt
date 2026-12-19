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

import mediathek.daten.DatenDownload
import mediathek.tool.ProcessCommandUtils
import java.io.File
import java.io.IOException
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.NoSuchFileException
import java.nio.file.attribute.BasicFileAttributes
import org.apache.logging.log4j.LogManager
import org.apache.logging.log4j.Logger
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit.SECONDS

internal class FfmpegMp4Output private constructor(
    target: File,
    private val arguments: List<String>,
    private val run: DownloadRunState,
) {
    val partFile: File = DirectDownloadPartFiles.partFileFor(target)

    private val reservation = DownloadReservation(target, run)

    fun prepareAttempt(preparedArguments: List<String>?): List<String>? {
        if (run.stoppen || !reservation.acquire()) return null
        val path = partFile.toPath()
        if (Files.isDirectory(path)) throw IOException("FFmpeg output is a directory: ${partFile.path}")
        if (run.stoppen) return null
        // FFmpeg starts a new MP4 on each attempt.
        Files.deleteIfExists(path)
        return (preparedArguments ?: arguments).dropLast(1) + listOf("-f", "mp4", partFile.path)
    }

    fun releaseAfter(process: Process?) = reservation.releaseAfter(process)

    fun awaitRelease() = reservation.awaitRelease()

    companion object {
        private val programMapPattern = Regex("p:[0-9]+")
        private val copyOptions = listOf("-c", "copy", "-bsf:a", "aac_adtstoasc")

        fun forDownload(download: DatenDownload, run: DownloadRunState): FfmpegMp4Output? {
            val target = File(download.targetPathFileName)
            if (download.isDownloadManager || !target.extension.equals("mp4", ignoreCase = true)) return null

            val args = download.programInvocationArray.split(RuntimeExec.TRENNER_PROG_ARRAY)
                .takeIf { it.size > 1 }
                ?: ProcessCommandUtils.tokenizeCommand(download.programInvocation).asList()
            if (args.size < 8 || args.last().removeSurrounding("\"") != download.targetPathFileName) return null
            if (!ProcessCommandUtils.isFfmpeg(args.first())) return null

            val inputIndex = if (args.subList(1, 3) == listOf("-http_seekable", "0")) 3 else 1
            if (args[inputIndex] != "-i" || args[inputIndex + 1] != download.downloadUrl) return null
            val outputOptions = args.subList(inputIndex + 2, args.lastIndex)
            val automaticMap = download.automaticArteHlsProgramMap &&
                outputOptions.size == 8 && outputOptions[0] == "-map" &&
                outputOptions[1].matches(programMapPattern) &&
                outputOptions.subList(2, 4) == listOf("-map", "-0:s")
            val options = if (automaticMap) outputOptions.drop(4) else outputOptions
            return if (options == copyOptions) FfmpegMp4Output(target, args, run) else null
        }
    }
}

/** Direct and external workers must agree before touching the destination or its part. */
internal class DownloadReservation(
    private val target: File,
    private val run: DownloadRunState,
    private val suffix: String? = ".part",
) {
    private var markers = emptyList<Path>()
    val recoveryPath: Path
        get() = target.toPath().resolveSibling(markers.last().fileName)
    private val released = CountDownLatch(1)

    // Look up aliases in the private mirror, even when the real output does not exist yet.
    fun matchesBasename(name: String): Boolean {
        val marker = markers.first()
        val candidate = marker.resolveSibling(name)
        return Files.exists(candidate, java.nio.file.LinkOption.NOFOLLOW_LINKS) && Files.isSameFile(marker, candidate)
    }

    fun awaitRelease() {
        if (markers.isNotEmpty()) released.await()
    }

    fun releaseAfter(process: Process?, cleanup: () -> Unit = {}) {
        val paths = markers.ifEmpty { return }
        val release = {
            try {
                cleanup()
            } catch (failure: Throwable) {
                // A surviving process can release on its exit thread after the worker joined.
                run.recordCleanupFailure()
                throw failure
            } finally {
                if (synchronized(active) { active.remove(this) }) {
                    run.outputReservations.decrementAndGet()
                    try {
                        removeMarkers(paths)
                    } finally {
                        released.countDown()
                    }
                }
            }
        }
        if (process != null && process.isAlive) {
            process.onExit().thenRun { release() }
        } else {
            release()
        }
    }

    private fun removeMarkers(paths: List<Path>) {
        try {
            for (path in paths) Files.deleteIfExists(path)
            Files.deleteIfExists(paths.first().parent)
        } catch (ex: Exception) {
            run.recordCleanupFailure()
            if (ex !is IOException) throw ex
            logger.warn("Cannot remove download reservation {}", paths, ex)
        }
    }

    fun acquire(): Boolean {
        if (markers.isNotEmpty()) return true
        val path = target.toPath().toAbsolutePath()
        val parent = path.parent.toRealPath()
        val name = path.fileName
        // Mirror the exact basename inside a private directory on the same
        // filesystem. Lookups there follow its case and Unicode equivalence rules.
        val directory = Files.createTempDirectory(parent, ".mv-reservation-")
        val candidates = mutableListOf(directory.resolve(name))
        try {
            Files.createFile(candidates.first())
            val secondary = if (suffix == null) null else try {
                Files.createFile(directory.resolve("$name$suffix"))
            } catch (ex: java.nio.file.FileSystemException) {
                // A legal final basename can leave no room for an optional recovery suffix.
                if (suffix != ".partial") throw ex
                Files.createFile(directory.resolve(".mv-${java.util.UUID.randomUUID()}.partial"))
            }
            if (secondary != null) candidates.add(secondary)
            repeat(2) { attempt ->
                val previous = synchronized(active) {
                    val owner = active.firstOrNull { other ->
                        val existing = other.markers
                        val mirror = parent.resolve(existing.first().parent.fileName)
                        candidates.any { candidate ->
                            val alias = mirror.resolve(candidate.fileName)
                            try {
                                Files.readAttributes(alias, BasicFileAttributes::class.java)
                                existing.any { Files.isSameFile(it, alias) }
                            } catch (_: NoSuchFileException) {
                                false
                            }
                        }
                    }
                    if (owner == null) {
                        markers = candidates
                        run.outputReservations.incrementAndGet()
                        active.add(this)
                        return true
                    }
                    owner
                }
                if (suffix == null || attempt != 0 || !previous.run.stoppen || !previous.released.await(RELEASE_TIMEOUT_SECONDS, SECONDS)) {
                    throw IOException("Download output already in use: ${target.path}")
                }
                if (run.stoppen) return false
            }
            return false
        } finally {
            if (markers.isEmpty()) removeMarkers(candidates)
        }
    }

    private companion object {
        const val RELEASE_TIMEOUT_SECONDS = 5L
        val logger: Logger = LogManager.getLogger(DownloadReservation::class.java)
        val active = mutableSetOf<DownloadReservation>()
    }
}
