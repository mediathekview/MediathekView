package mediathek.controller.starter

import java.io.IOException
import java.nio.channels.FileChannel
import java.nio.channels.OverlappingFileLockException
import java.nio.file.Path
import java.nio.file.StandardOpenOption
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.io.TempDir
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.ValueSource

internal class DirectDownloadLockTest(@param:TempDir private val dir: Path) {
    private val file = dir.resolve("Film 360.mp4").toFile()
    private val part = DirectDownloadPartFiles.partFileFor(file)
    private val run = DownloadRunState()

    private fun output(tryLock: (FileChannel) -> Boolean = { throw IOException("Operation not supported") }) =
        DirectDownloadOutput(DirectDownloadTarget.Ready(file), run, tryLock)

    private fun assertOnlyPartialRemains() {
        assertEquals(listOf(part), dir.toFile().listFiles()?.toList())
        assertEquals(0, run.outputReservations.get())
    }

    @Test
    fun unsupportedLockAllowsChunksResumeAndPublication() {
        output().use { writer ->
            writer.open(0).use { it.write(1) }
            writer.open(1).use { it.write(2) }
        }
        output().use { writer ->
            writer.open(2).use { it.write(3) }
            assertTrue(writer.publish(3, validateFilm = false).matches())
        }
        assertArrayEquals(byteArrayOf(1, 2, 3), file.readBytes())
        assertEquals(listOf(file), dir.toFile().listFiles()?.toList())
        assertEquals(0, run.outputReservations.get())
    }

    @Test
    fun contentionNeverTruncatesOrRetries() {
        part.writeText("resume")
        output { false }.use { writer ->
            assertThrows(IOException::class.java) { writer.open(0) }
        }
        assertFalse(run.autoRetryAllowed)
        assertEquals("resume", part.readText())
        assertOnlyPartialRemains()
    }

    @ParameterizedTest
    @ValueSource(strings = ["Input/output error", "Operation not supported by this device"])
    fun otherLockFailuresPropagateWithoutTruncation(message: String) {
        part.writeText("resume")
        val failure = IOException(message)
        output { throw failure }.use { writer ->
            assertSame(failure, assertThrows(IOException::class.java) { writer.open(0) })
        }
        assertEquals("resume", part.readText())
        assertOnlyPartialRemains()
    }

    @Test
    fun cancelledRestartPreservesOriginalPartialAndReleasesReservation() {
        part.writeText("resume")
        output().use { writer ->
            writer.stageRestart()
            writer.open(0).use { it.write(1) }
            run.requestStop()
            assertThrows(IOException::class.java) { writer.publish(1, validateFilm = false) }
        }
        assertEquals("resume", part.readText())
        assertOnlyPartialRemains()
    }

    @Test
    fun fallbackDoesNotOverwriteLateDestination() {
        output().use { writer ->
            writer.open(0).use { it.write(1) }
            file.writeText("other")
            assertThrows(IOException::class.java) { writer.publish(1, validateFilm = false) }
        }
        assertEquals("other", file.readText())
        assertArrayEquals(byteArrayOf(1), part.readBytes())
        assertFalse(run.autoRetryAllowed)
    }

    @Test
    fun fallbackReservesPartialAcrossChunksUntilClose() {
        val contender = DownloadRunState()
        output().use { writer ->
            writer.open(0).use { it.write(42) }
            assertEquals(1, run.outputReservations.get())
            DirectDownloadOutput(DirectDownloadTarget.Ready(file), contender) {
                error("Reservation must reject the contender before locking")
            }.use { second ->
                assertThrows(IOException::class.java) { second.open(0) }
            }
            assertFalse(contender.autoRetryAllowed)
            assertEquals(0, contender.outputReservations.get())
            writer.open(1).use { it.write(43) }
        }
        assertArrayEquals(byteArrayOf(42, 43), part.readBytes())
        assertOnlyPartialRemains()
    }

    @Test
    fun fallbackRejectsPartialChangedAfterTargetSelection() {
        part.writeText("resume")
        output().use { writer ->
            part.writeText("another transfer")
            assertThrows(IOException::class.java) { writer.open(0) }
        }
        assertFalse(run.autoRetryAllowed)
        assertEquals("another transfer", part.readText())
    }

    @Test
    fun nativeLockIsHeldBetweenChunksAndReleasedOnClose() {
        part.writeText("resume")
        FileChannel.open(part.toPath(), StandardOpenOption.WRITE).use { other ->
            DirectDownloadOutput(DirectDownloadTarget.Ready(file), run).use { writer ->
                writer.open(part.length()).close()
                assertThrows(OverlappingFileLockException::class.java) { other.tryLock() }
            }
            other.tryLock().use { assertNotNull(it) }
        }
    }
}
