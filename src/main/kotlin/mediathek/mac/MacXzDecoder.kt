package mediathek.mac

import org.apache.commons.lang3.SystemUtils
import java.io.IOException
import java.io.InputStream
import java.lang.foreign.*
import java.lang.foreign.MemoryLayout.PathElement.groupElement
import java.lang.foreign.ValueLayout.*
import java.nio.ByteBuffer
import java.nio.channels.Channels
import java.nio.channels.FileChannel
import java.nio.channels.ReadableByteChannel
import java.nio.file.Path
import java.nio.file.StandardOpenOption.*
import java.util.*

internal class MacXzException(message: String) : IOException(message)

internal object MacXzDecoder {
    private const val COMPRESSION_LZMA = 0x306
    private const val COMPRESSION_STREAM_DECODE = 1
    private const val COMPRESSION_STREAM_FINALIZE = 1
    private const val COMPRESSION_STATUS_OK = 0
    private const val COMPRESSION_STATUS_END = 1
    private const val BUFFER_SIZE = 64 * 1024L

    // Both supported macOS architectures use 64-bit pointers and size_t.
    private val streamLayout = MemoryLayout.structLayout(
        ADDRESS.withName("dst_ptr"),
        JAVA_LONG.withName("dst_size"),
        ADDRESS.withName("src_ptr"),
        JAVA_LONG.withName("src_size"),
        ADDRESS.withName("state"),
    )
    private val dstPointer = streamLayout.byteOffset(groupElement("dst_ptr"))
    private val dstSize = streamLayout.byteOffset(groupElement("dst_size"))
    private val srcPointer = streamLayout.byteOffset(groupElement("src_ptr"))
    private val srcSize = streamLayout.byteOffset(groupElement("src_size"))

    private val api by lazy {
        if (SystemUtils.IS_OS_MAC_OSX) loadApi() else null
    }

    private fun loadApi(): CompressionApi? = try {
        CompressionApi()
    } catch (_: IllegalArgumentException) {
        null
    } catch (_: IllegalCallerException) {
        null
    } catch (_: NoSuchElementException) {
        null
    } catch (_: LinkageError) {
        null
    }

    val isAvailable: Boolean
        get() = api != null

    /** The caller owns the compressed input stream. */
    fun open(input: InputStream): InputStream? {
        val compression = api ?: return null
        return DecodedInputStream(Decoder(compression, Channels.newChannel(input)))
    }

    /** Returns false if the native library is unavailable. The destination is disposable staging. */
    fun decompress(archive: Path, destination: Path): Boolean {
        val compression = api ?: return false
        FileChannel.open(archive, READ).use { input ->
            Decoder(compression, input).use { decoder ->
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

    private class DecodedInputStream(private val decoder: Decoder) : InputStream() {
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

    private class Decoder(
        private val compression: CompressionApi,
        private val input: ReadableByteChannel,
    ) : AutoCloseable {
        private val arena = Arena.ofConfined()
        private val stream: MemorySegment
        private val source: MemorySegment
        private val target: MemorySegment
        private val inputBuffer: ByteBuffer
        private val outputBuffer: ByteBuffer
        private var endOfInput = false
        private var finished = false

        init {
            try {
                stream = arena.allocate(streamLayout)
                source = arena.allocate(BUFFER_SIZE)
                target = arena.allocate(BUFFER_SIZE)
                inputBuffer = source.asByteBuffer()
                outputBuffer = target.asByteBuffer()
                stream.set(ADDRESS, srcPointer, source)
                val status = compression.init.invokeExact(stream, COMPRESSION_STREAM_DECODE, COMPRESSION_LZMA) as Int
                if (status != COMPRESSION_STATUS_OK) {
                    throw MacXzException("Could not initialize Apple XZ decoder (status $status)")
                }
            } catch (error: Throwable) {
                arena.close()
                throw error
            }
        }

        fun nextBlock(): ByteBuffer? {
            while (true) {
                if (finished) {
                    if (stream.get(JAVA_LONG, srcSize) != 0L || hasMoreInput()) {
                        // Tukaani handles concatenated members and stream padding.
                        throw MacXzException("XZ archive contains data after the first stream")
                    }
                    return null
                }
                if (stream.get(JAVA_LONG, srcSize) == 0L && !endOfInput) {
                    inputBuffer.clear()
                    val read = input.read(inputBuffer)
                    endOfInput = read < 0
                    stream.set(ADDRESS, srcPointer, source)
                    stream.set(JAVA_LONG, srcSize, read.coerceAtLeast(0).toLong())
                }

                val sourceSize = stream.get(JAVA_LONG, srcSize)
                stream.set(ADDRESS, dstPointer, target)
                stream.set(JAVA_LONG, dstSize, BUFFER_SIZE)
                val flags = if (endOfInput) COMPRESSION_STREAM_FINALIZE else 0
                val status = compression.process.invokeExact(stream, flags) as Int
                if (status != COMPRESSION_STATUS_OK && status != COMPRESSION_STATUS_END) {
                    throw MacXzException("Apple XZ decoder rejected archive (status $status)")
                }

                val remaining = stream.get(JAVA_LONG, srcSize)
                finished = status == COMPRESSION_STATUS_END
                // Deliver the final decoded bytes before checking for another member.
                val produced = (BUFFER_SIZE - stream.get(JAVA_LONG, dstSize)).toInt()
                if (produced > 0) return outputBuffer.clear().limit(produced)
                if (!finished && remaining == sourceSize) {
                    throw MacXzException("Apple XZ decoder stopped before the end of the stream")
                }
            }
        }

        private fun hasMoreInput(): Boolean {
            if (endOfInput) return false
            inputBuffer.clear()
            inputBuffer.limit(1)
            endOfInput = input.read(inputBuffer) == -1
            return !endOfInput
        }

        override fun close() {
            if (!arena.scope().isAlive) return
            arena.use {
                val _ = compression.destroy.invokeExact(stream) as Int
            }
        }
    }

    private class CompressionApi {
        private val lookup = SymbolLookup.libraryLookup("/usr/lib/libcompression.dylib", Arena.global())
        private val linker = Linker.nativeLinker()

        val init = downcall("compression_stream_init", ADDRESS, JAVA_INT, JAVA_INT)
        val process = downcall("compression_stream_process", ADDRESS, JAVA_INT)
        val destroy = downcall("compression_stream_destroy", ADDRESS)

        private fun downcall(name: String, vararg arguments: MemoryLayout) =
            linker.downcallHandle(lookup.find(name).orElseThrow(), FunctionDescriptor.of(JAVA_INT, *arguments))
    }
}
