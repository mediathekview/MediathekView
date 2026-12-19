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

import com.github.kokorin.jaffree.ffmpeg.UrlOutput
import mediathek.config.application.ApplicationConfiguration
import mediathek.daten.DatenDownload
import mediathek.daten.DatenProg
import mediathek.tool.GuiFunktionenProgramme
import org.apache.logging.log4j.LogManager
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.Paths
import mediathek.tool.ProcessCommandUtils
import java.nio.ByteBuffer
import java.nio.channels.FileChannel
import java.nio.file.LinkOption.NOFOLLOW_LINKS
import java.nio.file.StandardOpenOption.READ
import java.nio.file.attribute.PosixFileAttributeView
import java.util.concurrent.TimeUnit
import java.time.LocalDate
import java.time.format.DateTimeFormatter

internal typealias Mp4MetadataRemuxer = (Path, Path, Path, Map<String, String>) -> Boolean

internal object Mp4Metadata {
    private val logger = LogManager.getLogger(Mp4Metadata::class.java)
    private val germanDateFormatter = DateTimeFormatter.ofPattern("dd.MM.yyyy")
    private val standardTagNames = setOf("title", "artist", "album", "date", "description", "synopsis", "comment")

    fun defaultFor(download: DatenDownload): Map<String, String> {
        val film = download.film
        val description = film?.description.orEmpty()
        return buildMap {
            putIfNotBlank("title", download.title.ifBlank { film?.title.orEmpty() })
            putIfNotBlank("artist", download.sender.ifBlank { film?.sender.orEmpty() })
            putIfNotBlank("album", download.topic.ifBlank { film?.thema.orEmpty() })
            putIfNotBlank("date", toIsoDate(download.date.ifBlank { film?.sendeDatum.orEmpty() }))
            putIfNotBlank("description", description)
            putIfNotBlank("synopsis", description)
            putIfNotBlank("comment", description)
        }.filterKeys { it in standardTagNames }
    }

    fun writeDefaultTags(
        download: DatenDownload,
        ffmpegExecutable: Path,
        ownsFile: () -> Boolean = { true },
        published: PublishedDownload? = null,
        run: DownloadRunState? = download.runtime.runState,
        remux: Mp4MetadataRemuxer? = null,
    ): Boolean = writeCheckedTags(download, ffmpegExecutable, ownsFile, remux, published, run) { path ->
        probeStreams(ffmpegExecutable, path, ownsFile, run)
    }

    internal fun writeCheckedTags(
        download: DatenDownload,
        ffmpegExecutable: Path,
        ownsFile: () -> Boolean,
        remux: Mp4MetadataRemuxer?,
        published: PublishedDownload? = null,
        run: DownloadRunState? = download.runtime.runState,
        probe: (Path) -> List<String>,
    ): Boolean {
        if (!download.isMp4Metadata || !ProcessCommandUtils.isFfmpeg(ffmpegExecutable.toString())) return false
        val target = Paths.get(download.targetPathFileName)
        if (!target.fileName.toString().endsWith(".mp4", ignoreCase = true)) return false
        if (!Files.isRegularFile(target)) return false

        val metadata = defaultFor(download)
        if (metadata.isEmpty()) return false

        if (!ownsFile()) return false
        val temporaryTarget = target.resolveSibling(".${java.util.UUID.randomUUID()}.metadata.tmp.mp4")
        return try {
            val completed = if (remux != null) {
                remux(ffmpegExecutable, target, temporaryTarget, metadata)
            } else {
                val command = listOf(ffmpegExecutable.toString(), "-nostdin", "-y", "-xerror", "-i", target.toString()) +
                    remuxOutput(temporaryTarget, metadata).buildArguments()
                val process = ProcessBuilder(command)
                    .redirectOutput(ProcessBuilder.Redirect.DISCARD)
                    .redirectError(ProcessBuilder.Redirect.DISCARD)
                    .start()
                awaitRemux(process, ownsFile, run)
            }
            if (!completed) return false
            if (!ownsFile() || !hasMediaBoxes(temporaryTarget)) return false
            // A descendant can retain the remuxer's descriptor. Probe and
            // publish only the independent copy that no child has opened for writing.
            val originalState = target.toFile().state() ?: return false
            val snapshot = Files.createTempFile(target.toAbsolutePath().parent, ".mv-tags-", ".mp4")
            try {
                var shutdownAt: Long? = null
                fun current(): Boolean {
                    if (run?.stoppen == true || !ownsFile()) return false
                    if (run?.shuttingDown != true) return true
                    val now = System.nanoTime()
                    val startTime = shutdownAt ?: now.also { shutdownAt = it }
                    return now - startTime < TimeUnit.SECONDS.toNanos(5)
                }
                ExternalFileSnapshot.copy(temporaryTarget, snapshot, Files.size(temporaryTarget), ::current)
                if (!hasMediaBoxes(snapshot) || !current()) return false
                val original = streams(probe(target))
                if (original == null || !current() || !preservesStreams(original, streams(probe(snapshot)))) {
                    logger.warn("Cannot verify MP4 streams after metadata update for {}", target)
                    return false
                }
                if (Files.getFileAttributeView(target, PosixFileAttributeView::class.java) != null) {
                    Files.setPosixFilePermissions(snapshot, Files.getPosixFilePermissions(target, NOFOLLOW_LINKS))
                }
                synchronized(download.runtime) {
                    if (!current()) return false
                    val identity = snapshot.toFile().state() ?: return false
                    publishVerified(snapshot.toFile(), target.toFile(), originalState)
                    published?.metadataPublished(identity)
                    true
                }
            } finally {
                Files.deleteIfExists(snapshot)
            }
        } catch (ex: Exception) {
            logger.warn("Fehler beim Schreiben der MP4-Metadaten: {}", target, ex)
            false
        } finally {
            val _ = runCatching { Files.deleteIfExists(temporaryTarget) }
        }
    }

    private data class Track(
        val codec: String, val type: String, val duration: Double?, val frames: Long?, val packets: Long?,
    ) {
        fun matches(other: Track): Boolean {
            if (codec != other.codec || type != other.type) return false
            if (frames != null && frames != other.frames || packets != null && packets != other.packets) return false
            // Container time bases can introduce a small rounding difference.
            return duration == null || other.duration != null && kotlin.math.abs(duration - other.duration) <= 0.05
        }
    }

    private fun streams(lines: List<String>): List<Track>? {
        val tracks = lines.map { line ->
            val fields = line.split('|').associate { it.substringBefore('=') to it.substringAfter('=') }
            val codec = fields["codec_name"] ?: return null
            val type = fields["codec_type"] ?: return null
            if (codec.isBlank() || codec == "unknown" || codec == "N/A") return null
            val duration = fields["duration"]?.toDoubleOrNull()?.takeIf { it.isFinite() && it > 0 }
            val frames = fields["nb_frames"]?.toLongOrNull()
            val packets = fields["nb_read_packets"]?.toLongOrNull()
            if (type in setOf("video", "audio") && (packets == null || packets <= 0)) return null
            Track(codec, type, duration, frames, packets)
        }
        return tracks.takeIf { it.any { track -> track.type == "video" || track.type == "audio" } }
    }

    private fun preservesStreams(original: List<Track>, result: List<Track>?): Boolean {
        if (result == null || original.size != result.size) return false
        val remaining = result.toMutableList()
        // Consume each match once, including duplicate tracks in a different order.
        for (track in original.sortedByDescending { it.duration != null }) {
            val index = remaining.indexOfFirst(track::matches)
            if (index < 0) return false
            remaining.removeAt(index)
        }
        return true
    }

    private fun probeStreams(
        ffmpeg: Path, path: Path, ownsFile: () -> Boolean, run: DownloadRunState?,
    ): List<String> {
        val name = if (ffmpeg.fileName.toString().endsWith(".exe", true)) "ffprobe.exe" else "ffprobe"
        val sibling = ffmpeg.resolveSibling(name)
        val executable = if (Files.isRegularFile(sibling) && Files.isExecutable(sibling)) sibling
            else GuiFunktionenProgramme.findExecutableOnPath("ffprobe")
        val report = Files.createTempFile("mv-streams-", ".csv")
        try {
            if (!ownsFile()) return emptyList()
            val process = ProcessBuilder(
                executable.toString(), "-v", "error", "-count_packets", "-show_entries",
                "stream=codec_name,codec_type,duration,nb_frames,nb_read_packets",
                "-of", "compact=p=0:nk=0", path.toAbsolutePath().toString(),
            ).redirectOutput(report.toFile()).redirectError(ProcessBuilder.Redirect.DISCARD).start()
            if (!awaitRemux(process, ownsFile, run) || Files.size(report) > 1024 * 1024) return emptyList()
            return Files.readAllLines(report).filter(String::isNotBlank)
        } finally {
            Files.deleteIfExists(report)
        }
    }

    // Check top-level ISO BMFF box boundaries without reading the media payload.
    private fun hasMediaBoxes(path: Path): Boolean {
        if (!Files.isRegularFile(path, NOFOLLOW_LINKS)) return false
        FileChannel.open(path, READ, NOFOLLOW_LINKS).use { channel ->
            val end = channel.size()
            val header = ByteBuffer.allocate(16)
            var format = false
            var movie = false
            var media = false
            while (channel.position() < end) {
                val offset = channel.position()
                header.clear()
                header.limit(minOf(end - offset, header.capacity().toLong()).toInt())
                while (header.hasRemaining()) {
                    if (channel.read(header) <= 0) return false
                }
                header.flip()
                if (header.remaining() < 8) return false
                val size = header.int.toUInt().toLong()
                val type = String(header.array(), 4, 4, Charsets.US_ASCII)
                val length = when (size) {
                    0L -> end - offset
                    1L -> if (header.limit() == 16) header.getLong(8) else return false
                    else -> size
                }
                val headerSize = if (size == 1L) 16 else 8
                if (length < headerSize || length > end - offset) return false
                val payload = length - headerSize
                when (type) {
                    "ftyp" -> format = payload >= 8
                    "moov" -> movie = payload >= 8
                    "mdat" -> if (payload > 0) media = true
                }
                channel.position(offset + length)
            }
            return format && movie && media
        }
    }

    internal fun awaitRemux(
        process: Process,
        ownsFile: () -> Boolean,
        run: DownloadRunState?,
        now: () -> Long = System::nanoTime,
    ): Boolean {
        var interrupted = false
        var deadline = now() + TimeUnit.MINUTES.toNanos(10)
        try {
            while (true) {
                if (run?.stoppen == true || !ownsFile()) return false
                val time = now()
                if (run?.shuttingDown == true) deadline = minOf(deadline, time + TimeUnit.SECONDS.toNanos(5))
                if (time >= deadline) {
                    logger.warn("Timed out writing MP4 metadata")
                    return false
                }
                if (process.waitFor(200, TimeUnit.MILLISECONDS)) {
                    val code = process.exitValue()
                    if (code != 0) logger.warn("FFmpeg metadata process exited with {}", code)
                    return code == 0
                }
            }
        } catch (_: InterruptedException) {
            interrupted = true
            return false
        } finally {
            val cleanupInterrupted = if (process.isAlive) {
                try {
                    process.destroyForcibly()
                    if (!process.waitFor(2, TimeUnit.SECONDS)) logger.warn("Metadata process did not terminate")
                    false
                } catch (_: InterruptedException) {
                    true
                } finally {
                    if (process.isAlive) run?.survivingMetadataProcess = process
                }
            } else false
            if (interrupted || cleanupInterrupted) Thread.currentThread().interrupt()
        }
    }

    internal fun remuxOutput(target: Path, metadata: Map<String, String>): UrlOutput {
        var output = UrlOutput.toPath(target)
            .addMap(0)
            .copyAllCodecs()

        metadata.forEach { (key, value) ->
            output = output.addArguments("-metadata", "$key=$value")
        }

        return output
    }

    private fun MutableMap<String, String>.putIfNotBlank(key: String, value: String) {
        if (value.isNotBlank()) {
            put(key, value)
        }
    }

    private fun toIsoDate(value: String): String =
        runCatching { LocalDate.parse(value, germanDateFormatter).toString() }
            .getOrDefault(value)
}

internal object FfmpegExecutableResolver {
    fun resolve(download: DatenDownload): Path? =
        resolve(
            download = download,
            configuredPath = ApplicationConfiguration.getInstance().standardFFmpegPath,
            pathLookup = { GuiFunktionenProgramme.findExecutableOnPath("ffmpeg") },
        )

    internal fun resolve(
        download: DatenDownload,
        configuredPath: String,
        pathLookup: () -> Path?,
    ): Path? =
        executableFromDownload(download)
            ?: runCatching { pathLookup() }.getOrNull()?.takeIf(::isExecutable)
            ?: executablePath(configuredPath)

    private fun executableFromDownload(download: DatenDownload): Path? {
        val programSet = download.pSet ?: return null
        val program = programSet.listeProg.firstOrNull { it.name == download.programName }
            ?: programSet.listeProg.firstOrNull { it.urlTesten(download.downloadUrl) }
            ?: return null
        return executableFromProgram(program)
    }

    private fun executableFromProgram(program: DatenProg): Path? = executablePath(program.programPath)

    private fun executablePath(path: String): Path? =
        path.takeIf(String::isNotBlank)
            ?.let(Paths::get)
            ?.takeIf(::isExecutable)

    private fun isExecutable(path: Path): Boolean =
        ProcessCommandUtils.isFfmpeg(path.toString()) && Files.isRegularFile(path) && Files.isExecutable(path)
}
