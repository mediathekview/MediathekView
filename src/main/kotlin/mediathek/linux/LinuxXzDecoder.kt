package mediathek.linux

import mediathek.tool.xz.NativeXzException
import mediathek.tool.xz.NativeXzStream
import mediathek.tool.xz.loadNativeXzApi
import java.lang.foreign.*
import java.lang.invoke.MethodHandle
import java.lang.foreign.MemoryLayout.PathElement.groupElement
import java.lang.foreign.ValueLayout.*
import java.nio.ByteBuffer
import java.nio.channels.ReadableByteChannel

internal object LinuxXzDecoder {
    private const val LZMA_OK = 0
    private const val LZMA_STREAM_END = 1
    private const val LZMA_RUN = 0
    private const val LZMA_FINISH = 3
    private const val LZMA_TELL_UNSUPPORTED_CHECK = 0x02
    private const val LZMA_IGNORE_CHECK = 0x10
    private const val LZMA_CONCATENATED = 0x08
    private const val BUFFER_SIZE = 64 * 1024L

    private val api by lazy {
        // The layout below is the liblzma ABI on the two Linux installer architectures.
        if (System.getProperty("os.arch") in setOf("amd64", "x86_64", "aarch64")) {
            loadNativeXzApi("liblzma.so.5", ::LzmaApi)
        } else {
            null
        }
    }

    val isAvailable: Boolean
        get() = api != null

    fun open(input: ReadableByteChannel, verifyCheck: Boolean): NativeXzStream? =
        api?.let { Decoder(it, input, verifyCheck) }

    // lzma_stream from lzma/base.h. Include the reserved fields that lzma_end and lzma_code may access.
    private val streamLayout = MemoryLayout.structLayout(
        ADDRESS.withName("next_in"),
        JAVA_LONG.withName("avail_in"),
        JAVA_LONG.withName("total_in"),
        ADDRESS.withName("next_out"),
        JAVA_LONG.withName("avail_out"),
        JAVA_LONG.withName("total_out"),
        ADDRESS.withName("allocator"),
        ADDRESS.withName("internal"),
        MemoryLayout.sequenceLayout(4, ADDRESS),
        JAVA_LONG.withName("seek_pos"),
        MemoryLayout.sequenceLayout(3, JAVA_LONG),
        MemoryLayout.sequenceLayout(2, JAVA_INT),
    )
    private val nextIn = streamLayout.byteOffset(groupElement("next_in"))
    private val availIn = streamLayout.byteOffset(groupElement("avail_in"))
    private val nextOut = streamLayout.byteOffset(groupElement("next_out"))
    private val availOut = streamLayout.byteOffset(groupElement("avail_out"))

    private class Decoder(
        private val api: LzmaApi,
        private val input: ReadableByteChannel,
        verifyCheck: Boolean,
    ) : NativeXzStream {
        private val arena = Arena.ofConfined()
        private val stream: MemorySegment
        private val source: MemorySegment
        private val target: MemorySegment
        private val inputBuffer: ByteBuffer
        private val outputBuffer: ByteBuffer
        private var needsInput = true
        private var endOfInput = false
        private var finished = false

        init {
            try {
                // Arena allocations are zeroed, matching LZMA_STREAM_INIT.
                stream = arena.allocate(streamLayout)
                source = arena.allocate(BUFFER_SIZE)
                target = arena.allocate(BUFFER_SIZE)
                inputBuffer = source.asByteBuffer()
                outputBuffer = target.asByteBuffer()
                val baseFlags = LZMA_CONCATENATED or LZMA_TELL_UNSUPPORTED_CHECK
                val flags = if (verifyCheck) baseFlags else baseFlags or LZMA_IGNORE_CHECK
                // UINT64_MAX matches the existing Tukaani readers' unlimited memory setting.
                val status = api.init.invokeExact(stream, -1L, flags) as Int
                if (status != LZMA_OK) {
                    api.end(stream)
                    throw NativeXzException("Could not initialize liblzma decoder (status $status)")
                }
            } catch (error: Throwable) {
                arena.close()
                throw error
            }
        }

        override fun nextBlock(): ByteBuffer? {
            while (!finished) {
                if (needsInput && !endOfInput) {
                    inputBuffer.clear()
                    val read = input.read(inputBuffer)
                    endOfInput = read < 0
                    stream.set(ADDRESS, nextIn, source)
                    stream.set(JAVA_LONG, availIn, read.coerceAtLeast(0).toLong())
                }
                val inputSize = stream.get(JAVA_LONG, availIn)
                stream.set(ADDRESS, nextOut, target)
                stream.set(JAVA_LONG, availOut, BUFFER_SIZE)
                val action = if (endOfInput) LZMA_FINISH else LZMA_RUN
                val status = api.code.invokeExact(stream, action) as Int
                if (status != LZMA_OK && status != LZMA_STREAM_END) {
                    throw NativeXzException("liblzma rejected XZ archive (status $status)")
                }
                finished = status == LZMA_STREAM_END
                val remaining = stream.get(JAVA_LONG, availIn)
                val produced = BUFFER_SIZE - stream.get(JAVA_LONG, availOut)
                // A full output buffer can leave bytes pending inside liblzma, even with no input left.
                needsInput = remaining == 0L && produced < BUFFER_SIZE
                if (produced > 0) return outputBuffer.clear().limit(produced.toInt())
                if (!finished && remaining == inputSize && (endOfInput || !needsInput)) {
                    throw NativeXzException("liblzma stopped before the end of the XZ archive")
                }
            }
            return null
        }

        override fun close() {
            if (!arena.scope().isAlive) return
            arena.use { api.end(stream) }
        }
    }

    private class LzmaApi {
        private val lookup = SymbolLookup.libraryLookup("liblzma.so.5", Arena.global())
        private val linker = Linker.nativeLinker()

        val init: MethodHandle = downcall("lzma_stream_decoder", FunctionDescriptor.of(JAVA_INT, ADDRESS, JAVA_LONG, JAVA_INT))
        val code: MethodHandle = downcall("lzma_code", FunctionDescriptor.of(JAVA_INT, ADDRESS, JAVA_INT))
        private val endHandle = downcall("lzma_end", FunctionDescriptor.ofVoid(ADDRESS))

        fun end(stream: MemorySegment) {
            endHandle.invokeExact(stream)
        }

        private fun downcall(symbol: String, descriptor: FunctionDescriptor) =
            linker.downcallHandle(lookup.find(symbol).orElseThrow(), descriptor)
    }
}
