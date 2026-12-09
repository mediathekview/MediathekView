package mediathek.linux

import mediathek.tool.xz.NativeXzDecoder
import mediathek.tool.xz.NativeXzException
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Assumptions.assumeTrue
import org.junit.jupiter.api.BeforeEach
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

@EnabledOnOs(OS.LINUX)
class LinuxXzDecoderTest {
    @TempDir
    lateinit var tempDir: Path

    @BeforeEach
    fun requireNativeDecoder() {
        assumeTrue(NativeXzDecoder.isAvailable, "System liblzma is unavailable")
    }

    @Test
    fun `native decoder reads concatenated members with padding into a staged file`() {
        val first = Random(42).nextBytes(200_000)
        val second = ByteArray(150_000) { 42 }
        val archive = Files.write(tempDir.resolve("catalog.xz"), compress(first) + ByteArray(4) + compress(second))
        val result = tempDir.resolve("catalog")

        assertTrue(NativeXzDecoder.decompress(archive, result))
        assertArrayEquals(first + second, Files.readAllBytes(result))
    }

    @Test
    fun `payload checks match the policy of each importer`() {
        val data = ByteArray(100_000) { it.toByte() }
        val archive = compress(data)
        val footer = archive.size - 12
        val backwardSize = ByteBuffer.wrap(archive).order(ByteOrder.LITTLE_ENDIAN).getInt(footer + 4)
        val lastCheckByte = footer - (backwardSize + 1) * 4 - 1
        archive[lastCheckByte] = (archive[lastCheckByte].toInt() xor 1).toByte()

        assertThrows(NativeXzException::class.java) { decode(archive, verifyCheck = true) }
        assertArrayEquals(data, decode(archive, verifyCheck = false))
    }

    @Test
    fun `reading to EOF detects truncated archives and invalid trailing bytes`() {
        val archive = compress(ByteArray(100_000))
        assertThrows(NativeXzException::class.java) { decode(archive.copyOf(archive.size - 8), verifyCheck = true) }
        assertThrows(NativeXzException::class.java) { decode(archive + byteArrayOf(1), verifyCheck = true) }
    }

    private fun decode(archive: ByteArray, verifyCheck: Boolean): ByteArray =
        checkNotNull(NativeXzDecoder.open(archive.inputStream(), verifyCheck)).use { it.readAllBytes() }

    private fun compress(data: ByteArray): ByteArray = ByteArrayOutputStream().apply {
        XZOutputStream(this, LZMA2Options()).use { it.write(data) }
    }.toByteArray()
}
