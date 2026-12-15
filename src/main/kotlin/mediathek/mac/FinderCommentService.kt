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

package mediathek.mac

import com.dd.plist.BinaryPropertyListWriter
import com.dd.plist.NSObject
import com.dd.plist.NSString
import com.dd.plist.PropertyListParser
import org.apache.logging.log4j.LogManager
import java.io.ByteArrayOutputStream
import java.lang.foreign.*
import java.lang.invoke.MethodHandle
import java.nio.file.Path

/**
 * Writes the macOS Finder comment of a downloaded file through the `xattr` syscalls.
 */
object FinderCommentService {
    private const val XATTR_FINDER_COMMENT = "com.apple.metadata:kMDItemFinderComment"
    private const val XATTR_COMMENT = "com.apple.metadata:kMDItemComment"

    private val setxattr: MethodHandle
    private val getxattr: MethodHandle
    private val logger = LogManager.getLogger()

    init {
        try {
            val linker = Linker.nativeLinker()
            val libc = linker.defaultLookup()

            setxattr = linker.downcallHandle(
                libc.find("setxattr").orElseThrow { RuntimeException("setxattr not found") },
                FunctionDescriptor.of(
                    ValueLayout.JAVA_INT, // return int
                    ValueLayout.ADDRESS, // const char *path
                    ValueLayout.ADDRESS, // const char *name
                    ValueLayout.ADDRESS, // const void *value
                    ValueLayout.JAVA_LONG, // size_t size
                    ValueLayout.JAVA_INT, // uint32_t position
                    ValueLayout.JAVA_INT, // int options
                ),
            )

            getxattr = linker.downcallHandle(
                libc.find("getxattr").orElseThrow { RuntimeException("getxattr not found") },
                FunctionDescriptor.of(
                    ValueLayout.JAVA_LONG, // return size_t
                    ValueLayout.ADDRESS, // const char *path
                    ValueLayout.ADDRESS, // const char *name
                    ValueLayout.ADDRESS, // void *value
                    ValueLayout.JAVA_LONG, // size_t size
                    ValueLayout.JAVA_INT, // uint32_t position
                    ValueLayout.JAVA_INT, // int options
                ),
            )
        } catch (t: Throwable) {
            throw ExceptionInInitializerError(t)
        }
    }

    /** Removes all line breaks, which a Finder comment must not contain. */
    fun cleanComment(comment: String): String = comment.replace(Regex("\\R"), "")

    /**
     * Writes [comment] as the Finder comment of [filePath].
     *
     * @param verify re-reads the attribute afterwards and logs whether it matches.
     */
    fun writeFinderComment(filePath: Path, comment: String, verify: Boolean) {
        if (filePath.toString().isEmpty()) {
            logger.warn("Empty file path detected, not writing finder comment.")
            return
        }

        try {
            Arena.ofConfined().use { arena ->
                ByteArrayOutputStream().use { out ->
                    val nsString = NSString(cleanComment(comment))
                    BinaryPropertyListWriter.write(nsString, out)
                    val plistBytes = out.toByteArray()

                    val pathSegment = arena.allocateFrom(filePath.toString())
                    val finderCommentAttrSegment = arena.allocateFrom(XATTR_FINDER_COMMENT)
                    val commentAttrSegment = arena.allocateFrom(XATTR_COMMENT)
                    val value = arena.allocate(plistBytes.size.toLong())
                    value.asByteBuffer().put(plistBytes)

                    var result = setxattr.invoke(
                        pathSegment,
                        finderCommentAttrSegment,
                        value,
                        plistBytes.size.toLong(),
                        0,
                        0,
                    ) as Int
                    checkError(result)

                    result = setxattr.invoke(
                        pathSegment,
                        commentAttrSegment,
                        value,
                        plistBytes.size.toLong(),
                        0,
                        0,
                    ) as Int
                    checkError(result)

                    logger.trace("Successfully wrote finder comment.")
                    if (verify) {
                        val newComment = getFinderComment(filePath)
                        if (newComment != null && newComment.equals(cleanComment(comment), ignoreCase = true)) {
                            logger.trace("Finder comment verified.")
                        } else {
                            logger.error("Finder comment verification failed.")
                        }
                    }
                }
            }
        } catch (t: Throwable) {
            logger.error("Failed to write finder comment.", t)
        }
    }

    private fun getFinderComment(filePath: Path): String? {
        Arena.ofConfined().use { arena ->
            val pathSegment = arena.allocateFrom(filePath.toString())
            val nameSegment = arena.allocateFrom(XATTR_FINDER_COMMENT)

            val size = getxattr.invoke(pathSegment, nameSegment, MemorySegment.NULL, 0L, 0, 0) as Long
            if (size <= 0L) {
                return null
            }

            val buffer = arena.allocate(size)
            val readSize = getxattr.invoke(pathSegment, nameSegment, buffer, size, 0, 0) as Long
            if (readSize != size) {
                error("Failed to read full attribute")
            }

            val plistData = buffer.toArray(ValueLayout.JAVA_BYTE)
            val obj: NSObject = PropertyListParser.parse(plistData)
            return if (obj is NSString) obj.content else null
        }
    }

    private fun checkError(result: Int) {
        check(result == 0) { "setxattr failed with error code: $result" }
    }
}
