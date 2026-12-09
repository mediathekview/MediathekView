package mediathek.tool.xz

import mediathek.linux.LinuxXzDecoder
import mediathek.mac.MacXzDecoder
import org.apache.commons.lang3.SystemUtils
import org.apache.logging.log4j.LogManager
import java.io.IOException
import java.io.InputStream
import java.nio.ByteBuffer
import java.nio.channels.Channels
import java.nio.channels.FileChannel
import java.nio.channels.ReadableByteChannel
import java.nio.file.Path
import java.nio.file.StandardOpenOption.*
import java.util.Objects

internal class NativeXzException(message: String) : IOException(message)

private val logger = LogManager.getLogger()

internal fun <T> loadNativeXzApi(component: String, load: () -> T): T? = try {
    load()
} catch (error: Throwable) {
    when (error) {
        is IllegalArgumentException, is IllegalCallerException, is NoSuchElementException, is LinkageError -> {
            logger.warn("Could not load $component for native XZ decoding. Tukaani will be used.", error)
            null
        }
        else -> throw error
    }
}

internal interface NativeXzStream : AutoCloseable {
    /** The returned buffer is valid until the next call or until the decoder closes. */
    fun nextBlock(): ByteBuffer?
}

internal object NativeXzDecoder {
    val isAvailable: Boolean
        get() = when {
            SystemUtils.IS_OS_MAC_OSX -> MacXzDecoder.isAvailable
            SystemUtils.IS_OS_LINUX -> LinuxXzDecoder.isAvailable
            else -> false
        }

    /** The caller owns the compressed input stream. */
    fun open(input: InputStream, verifyCheck: Boolean): InputStream? =
        open(Channels.newChannel(input), verifyCheck)?.let(::DecodedInputStream)

    private fun open(input: ReadableByteChannel, verifyCheck: Boolean): NativeXzStream? = when {
        SystemUtils.IS_OS_MAC_OSX -> MacXzDecoder.open(input)
        SystemUtils.IS_OS_LINUX -> LinuxXzDecoder.open(input, verifyCheck)
        else -> null
    }

    /** Returns false if the native library is unavailable. The destination is disposable staging. */
    fun decompress(archive: Path, destination: Path): Boolean {
        if (!isAvailable) return false
        FileChannel.open(archive, READ).use { input ->
            val decoder = open(input, verifyCheck = true) ?: return false
            decoder.use {
                FileChannel.open(destination, WRITE, CREATE, TRUNCATE_EXISTING).use { output ->
                    while (true) {
                        val block = decoder.nextBlock() ?: break
                        while (block.hasRemaining()) {
                            val _ = output.write(block)
                        }
                    }
                }
            }
        }
        return true
    }

    private class DecodedInputStream(private val decoder: NativeXzStream) : InputStream() {
        private var block: ByteBuffer? = null

        private fun readableBlock(): ByteBuffer? {
            val current = block
            if (current != null && current.hasRemaining()) return current
            return decoder.nextBlock().also { block = it }
        }

        override fun read(): Int = readableBlock()?.get()?.toInt()?.and(0xff) ?: -1

        override fun read(bytes: ByteArray, offset: Int, length: Int): Int {
            val _ = Objects.checkFromIndexSize(offset, length, bytes.size)
            if (length == 0) return 0
            val readable = readableBlock() ?: return -1
            val count = minOf(length, readable.remaining())
            readable.get(bytes, offset, count)
            return count
        }

        override fun close() = decoder.close()
    }

}
