package mediathek.tool

import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.io.TempDir
import java.io.IOException
import java.nio.file.Files
import java.nio.file.Path

internal class FileUtilsTest {

    @TempDir
    lateinit var tempDir: Path

    @Test
    fun removeExtension() {
        val testStr = "file.jpeg"
        val result = FileUtils.removeExtension(testStr)
        assertEquals("file", result)
    }

    @Test
    fun humanReadableByteCountBinary_megabytes() {
        val bytes:Long = 25165824
        val result = FileUtils.humanReadableByteCountBinary(bytes)

        val expected = String.format("%.1f MiB", (bytes / FileUtils.ONE_MB.toDouble()))
        assertEquals(expected, result)
    }

    @Test
    fun humanReadableByteCountBinary_kilobytes() {
        val bytes:Long = 24*1024
        val result = FileUtils.humanReadableByteCountBinary(bytes)

        val expected = String.format("%.1f KiB", (bytes / FileUtils.ONE_KB.toDouble()))
        assertEquals(expected, result)
    }

    @Test
    fun readTextOrNullReturnsNullForMissingFile() {
        assertNull(FileUtils.readTextOrNull(tempDir.resolve("does-not-exist.json")))
    }

    @Test
    fun readTextOrNullReturnsContentOfExistingFile() {
        val path = tempDir.resolve("content.txt")
        Files.writeString(path, "hello")

        assertEquals("hello", FileUtils.readTextOrNull(path))
    }

    @Test
    fun writeTextAtomicallyCreatesMissingParentDirectories() {
        val path = tempDir.resolve("nested").resolve("deeper").resolve("state.json")

        FileUtils.writeTextAtomically(path, "{}")

        assertTrue(Files.exists(path))
        assertEquals("{}", Files.readString(path))
    }

    @Test
    fun writeTextAtomicallyReplacesExistingContentWithoutTempResidue() {
        val path = tempDir.resolve("state.json")
        FileUtils.writeTextAtomically(path, "a much longer original content")

        FileUtils.writeTextAtomically(path, "short")

        assertEquals("short", Files.readString(path))
        val remaining = Files.list(tempDir).use { stream -> stream.map { it.fileName.toString() }.toList() }
        assertEquals(listOf("state.json"), remaining.sorted())
    }

    @Test
    fun writeTextAtomicallyLeavesExistingTemporarySiblingUntouched() {
        val path = tempDir.resolve("state.json")
        val sibling = Files.writeString(tempDir.resolve("state.json.tmp"), "unrelated")

        FileUtils.writeTextAtomically(path, "updated")

        assertEquals("updated", Files.readString(path))
        assertEquals("unrelated", Files.readString(sibling))
    }

    @Test
    fun writeTextAtomicallyLeavesNoTempFileBehindWhenTheFinalMoveFails() {
        // A non-empty directory cannot be replaced by the temp file, so the move fails after the
        // temp file has already been written.
        val target = tempDir.resolve("state.json")
        Files.createDirectory(target)
        Files.writeString(target.resolve("child"), "blocking")

        assertThrows(IOException::class.java) { FileUtils.writeTextAtomically(target, "{}") }

        assertEquals("blocking", Files.readString(target.resolve("child")))
        val remaining = Files.list(tempDir).use { stream -> stream.map { it.fileName.toString() }.toList() }
        assertEquals(listOf("state.json"), remaining.sorted())
    }
}
