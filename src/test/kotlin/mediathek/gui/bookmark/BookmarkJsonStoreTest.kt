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

package mediathek.gui.bookmark

import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Assumptions.assumeTrue
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.io.TempDir
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.attribute.PosixFileAttributeView
import java.nio.file.attribute.PosixFilePermissions
import java.time.LocalDate

internal class BookmarkJsonStoreTest {
    @TempDir
    lateinit var tempDir: Path

    @Test
    fun saveUpdatesTheTargetOfARelativeBookmarkLink() {
        assumeTrue(Files.getFileStore(tempDir).supportsFileAttributeView(PosixFileAttributeView::class.java))
        val shared = Files.createDirectories(tempDir.resolve("shared"))
        val target = Files.writeString(shared.resolve("data.json"), "old")
        val link = Files.createSymbolicLink(tempDir.resolve("bookmarks.json"), tempDir.relativize(target))

        BookmarkJsonStore.write(link, listOf(bookmark("https://example.invalid/new")))

        assertEquals(tempDir.relativize(target), Files.readSymbolicLink(link))
        assertEquals("https://example.invalid/new", BookmarkJsonStore.read(target).single().url)
    }

    @Test
    fun savePreservesExistingPosixPermissions() {
        assumeTrue(Files.getFileStore(tempDir).supportsFileAttributeView(PosixFileAttributeView::class.java))
        val path = Files.createFile(tempDir.resolve("bookmarks.json"))
        for (mode in listOf("rw-------", "rw-r-----")) {
            val permissions = PosixFilePermissions.fromString(mode)
            Files.setPosixFilePermissions(path, permissions)

            BookmarkJsonStore.write(path, emptyList())

            assertEquals(permissions, Files.getPosixFilePermissions(path))
        }
    }

    @Test
    fun readReturnsEmptyListWhenTheStorageFileDoesNotExist() {
        assertTrue(BookmarkJsonStore.read(tempDir.resolve("bookmarks.json")).isEmpty())
    }

    @Test
    fun writeCreatesMissingParentDirectoriesAndLeavesNoTempFile() {
        val path = tempDir.resolve("nested").resolve("bookmarks.json")

        BookmarkJsonStore.write(path, listOf(bookmark(url = "https://example.invalid/a")))

        assertTrue(Files.exists(path))
        val remaining = Files.list(path.parent).use { stream -> stream.map { it.fileName.toString() }.toList() }
        assertEquals(listOf("bookmarks.json"), remaining.sorted())
    }

    @Test
    fun writeAndReadRoundTripsAllFields() {
        val path = tempDir.resolve("bookmarks.json")
        val added = LocalDate.of(2026, 2, 3)
        val availableUntil = LocalDate.of(2026, 3, 4)
        val expected = bookmark(url = "https://example.invalid/film").apply {
            seen = true
            note = "Notiz"
            this.availableUntil = availableUntil
            bookmarkAdded = added
            filmHashCode = "hash"
            originalSender = "Sender"
            originalTitle = "Titel"
            originalThema = "Thema"
        }

        BookmarkJsonStore.write(path, listOf(expected))

        val restored = BookmarkJsonStore.read(path).single()
        assertEquals(expected.seen, restored.seen)
        assertEquals(expected.url, restored.url)
        assertEquals(expected.note, restored.note)
        assertEquals(availableUntil, restored.availableUntil)
        assertEquals(added, restored.bookmarkAdded)
        assertEquals(expected.filmHashCode, restored.filmHashCode)
        assertEquals(expected.originalSender, restored.originalSender)
        assertEquals(expected.originalTitle, restored.originalTitle)
        assertEquals(expected.originalThema, restored.originalThema)
    }

    @Test
    fun writeReplacesThePreviousContentWithoutLeftovers() {
        val path = tempDir.resolve("bookmarks.json")
        BookmarkJsonStore.write(
            path,
            listOf(bookmark(url = "https://example.invalid/1"), bookmark(url = "https://example.invalid/2")),
        )

        BookmarkJsonStore.write(path, listOf(bookmark(url = "https://example.invalid/1")))

        assertEquals(
            listOf("https://example.invalid/1"),
            BookmarkJsonStore.read(path).map { it.url },
        )
    }

    @Test
    fun writeKeepsTheStoredJsonShapeWithoutNulls() {
        val path = tempDir.resolve("bookmarks.json")

        BookmarkJsonStore.write(path, listOf(bookmark(url = "https://example.invalid/film")))

        val json = Files.readString(path)
        assertTrue(json.contains("\"bookmarks\""))
        assertFalse(json.contains("null"))
    }

    @Test
    fun readAcceptsLegacyArrayDateRepresentation() {
        val path = tempDir.resolve("bookmarks.json")
        Files.writeString(
            path,
            """
            {
              "bookmarks": [
                {
                  "url": "https://example.invalid/legacy",
                  "availableUntil": [2026, 3, 4],
                  "bookmarkAdded": [2026, 2, 3]
                }
              ]
            }
            """.trimIndent(),
        )

        val restored = BookmarkJsonStore.read(path).single()
        assertEquals(LocalDate.of(2026, 3, 4), restored.availableUntil)
        assertEquals(LocalDate.of(2026, 2, 3), restored.bookmarkAdded)
    }

    private fun bookmark(url: String): BookmarkData =
        BookmarkData().apply {
            this.url = url
        }
}
