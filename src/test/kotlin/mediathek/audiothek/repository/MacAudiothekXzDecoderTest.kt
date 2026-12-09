package mediathek.audiothek.repository

import mediathek.tool.xz.NativeXzDecoder
import mediathek.tool.xz.NativeXzException
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.condition.EnabledOnOs
import org.junit.jupiter.api.condition.OS
import org.junit.jupiter.api.io.TempDir
import org.tukaani.xz.LZMA2Options
import org.tukaani.xz.XZOutputStream
import java.io.ByteArrayOutputStream
import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.nio.file.Files
import java.nio.file.Path
import kotlin.random.Random

@EnabledOnOs(OS.MAC)
class MacAudiothekXzDecoderTest {
    @TempDir
    lateinit var tempDir: Path

    @Test
    fun `native decoder reads an archive across multiple input and output buffers`() {
        val data = Random(42).nextBytes(200_000)
        val source = Files.write(tempDir.resolve("source.xz"), compress(data))
        val destination = tempDir.resolve("destination")

        assertTrue(NativeXzDecoder.decompress(source, destination))
        assertArrayEquals(data, Files.readAllBytes(destination))
    }

    @Test
    fun `native decoder rejects a missing footer`() {
        val archive = compress(ByteArray(100_000))
        assertRejected(archive.copyOf(archive.size - 12))
    }

    @Test
    fun `native decoder rejects a corrupt payload checksum`() {
        val archive = compress(ByteArray(100_000))
        // The footer stores the Index size in four-byte units minus one.
        val footer = archive.size - 12
        val backwardSize = ByteBuffer.wrap(archive).order(ByteOrder.LITTLE_ENDIAN).getInt(footer + 4)
        val indexStart = footer - (backwardSize + 1) * 4
        archive[indexStart - 1] = (archive[indexStart - 1].toInt() xor 1).toByte()
        assertRejected(archive)
    }

    @Test
    fun `native decoder rejects trailing data for the caller to handle`() {
        val archive = compress(ByteArray(100_000))
        assertRejected(archive + archive)
        assertRejected(archive + ByteArray(4))
    }

    private fun assertRejected(content: ByteArray) {
        val source = Files.write(tempDir.resolve("source.xz"), content)
        assertThrows(NativeXzException::class.java) {
            NativeXzDecoder.decompress(source, tempDir.resolve("destination"))
        }
    }

    private fun compress(data: ByteArray): ByteArray {
        val output = ByteArrayOutputStream()
        XZOutputStream(output, LZMA2Options()).use { it.write(data) }
        return output.toByteArray()
    }
}
