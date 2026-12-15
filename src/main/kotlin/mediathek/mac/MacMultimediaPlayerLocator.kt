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

import org.apache.commons.lang3.SystemUtils
import org.apache.logging.log4j.LogManager
import java.lang.foreign.*
import java.lang.invoke.MethodHandle
import java.nio.file.Path
import java.nio.file.Paths

/**
 * Resolves installed multimedia player bundles on macOS through Launch Services and the FFM API.
 */
object MacMultimediaPlayerLocator {
    private const val CORE_FOUNDATION =
        "/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation"
    private const val CORE_SERVICES =
        "/System/Library/Frameworks/CoreServices.framework/CoreServices"
    private const val K_CF_STRING_ENCODING_UTF8 = 0x08000100
    private const val K_CF_URL_POSIX_PATH_STYLE = 0

    private val linker = Linker.nativeLinker()
    private val cfStringCreateWithCString: MethodHandle
    private val cfStringGetCString: MethodHandle
    private val cfRelease: MethodHandle
    private val lsCopyApplicationUrlsForBundleIdentifier: MethodHandle
    private val cfArrayGetCount: MethodHandle
    private val cfArrayGetValueAtIndex: MethodHandle
    private val cfUrlCopyFileSystemPath: MethodHandle
    private val logger = LogManager.getLogger()

    init {
        val global = Arena.global()
        val coreFoundation = SymbolLookup.libraryLookup(CORE_FOUNDATION, global)
        val coreServices = SymbolLookup.libraryLookup(CORE_SERVICES, global)

        try {
            cfStringCreateWithCString = linker.downcallHandle(
                coreFoundation.find("CFStringCreateWithCString")
                    .orElseThrow { RuntimeException("CFStringCreateWithCString not found") },
                FunctionDescriptor.of(
                    ValueLayout.ADDRESS,
                    ValueLayout.ADDRESS,
                    ValueLayout.ADDRESS,
                    ValueLayout.JAVA_INT,
                ),
            )

            cfStringGetCString = linker.downcallHandle(
                coreFoundation.find("CFStringGetCString")
                    .orElseThrow { RuntimeException("CFStringGetCString not found") },
                FunctionDescriptor.of(
                    ValueLayout.JAVA_INT,
                    ValueLayout.ADDRESS,
                    ValueLayout.ADDRESS,
                    ValueLayout.JAVA_LONG,
                    ValueLayout.JAVA_INT,
                ),
            )

            cfRelease = linker.downcallHandle(
                coreFoundation.find("CFRelease").orElseThrow { RuntimeException("CFRelease not found") },
                FunctionDescriptor.ofVoid(ValueLayout.ADDRESS),
            )

            lsCopyApplicationUrlsForBundleIdentifier = linker.downcallHandle(
                coreServices.find("LSCopyApplicationURLsForBundleIdentifier")
                    .orElseThrow { RuntimeException("LSCopyApplicationURLsForBundleIdentifier not found") },
                FunctionDescriptor.of(
                    ValueLayout.ADDRESS,
                    ValueLayout.ADDRESS,
                    ValueLayout.ADDRESS,
                ),
            )

            cfArrayGetCount = linker.downcallHandle(
                coreFoundation.find("CFArrayGetCount").orElseThrow { RuntimeException("CFArrayGetCount not found") },
                FunctionDescriptor.of(
                    ValueLayout.JAVA_LONG,
                    ValueLayout.ADDRESS,
                ),
            )

            cfArrayGetValueAtIndex = linker.downcallHandle(
                coreFoundation.find("CFArrayGetValueAtIndex")
                    .orElseThrow { RuntimeException("CFArrayGetValueAtIndex not found") },
                FunctionDescriptor.of(
                    ValueLayout.ADDRESS,
                    ValueLayout.ADDRESS,
                    ValueLayout.JAVA_LONG,
                ),
            )

            cfUrlCopyFileSystemPath = linker.downcallHandle(
                coreFoundation.find("CFURLCopyFileSystemPath")
                    .orElseThrow { RuntimeException("CFURLCopyFileSystemPath not found") },
                FunctionDescriptor.of(
                    ValueLayout.ADDRESS,
                    ValueLayout.ADDRESS,
                    ValueLayout.JAVA_INT,
                ),
            )
        } catch (t: Throwable) {
            throw ExceptionInInitializerError(t)
        }
    }

    /** @return path to the IINA binary, or null when IINA is not installed. */
    fun findIinaPlayer(): Path? =
        findAppBundle("com.colliderli.iina")?.resolve("Contents/MacOS/iina")

    /** @return path to the VLC binary, or null when VLC is not installed. */
    fun findVlcPlayer(): Path? =
        findAppBundle("org.videolan.vlc")?.resolve("Contents/MacOS/VLC")

    /**
     * Resolve an app bundle using macOS Launch Services and FFM.
     *
     * @return the bundle path, or null when the bundle is unknown or the lookup fails.
     */
    private fun findAppBundle(bundleId: String): Path? {
        if (!SystemUtils.IS_OS_MAC_OSX) {
            return null
        }

        try {
            Arena.ofConfined().use { arena ->
                val cBundleId = arena.allocateFrom(bundleId)
                val cfBundleId = cfStringCreateWithCString.invoke(
                    MemorySegment.NULL,
                    cBundleId,
                    K_CF_STRING_ENCODING_UTF8,
                ) as MemorySegment
                if (cfBundleId == MemorySegment.NULL) {
                    return null
                }

                try {
                    val outErrorPtr = arena.allocate(ValueLayout.ADDRESS)

                    val cfArray = lsCopyApplicationUrlsForBundleIdentifier.invoke(
                        cfBundleId,
                        outErrorPtr,
                    ) as MemorySegment
                    if (cfArray == MemorySegment.NULL) {
                        return null
                    }

                    try {
                        val count = cfArrayGetCount.invoke(cfArray) as Long
                        if (count == 0L) {
                            return null
                        }

                        val cfUrl = cfArrayGetValueAtIndex.invoke(cfArray, 0L) as MemorySegment
                        if (cfUrl == MemorySegment.NULL) {
                            return null
                        }

                        val cfPathStr = cfUrlCopyFileSystemPath.invoke(
                            cfUrl,
                            K_CF_URL_POSIX_PATH_STYLE,
                        ) as MemorySegment
                        if (cfPathStr == MemorySegment.NULL) {
                            return null
                        }

                        try {
                            val bufferSize = 4096L
                            val buffer = arena.allocate(bufferSize)

                            val ok = cfStringGetCString.invoke(
                                cfPathStr,
                                buffer,
                                bufferSize,
                                K_CF_STRING_ENCODING_UTF8,
                            ) as Int
                            if (ok == 0) {
                                return null
                            }

                            return Paths.get(buffer.getString(0))
                        } finally {
                            cfRelease.invoke(cfPathStr)
                        }
                    } finally {
                        cfRelease.invoke(cfArray)
                    }
                } finally {
                    cfRelease.invoke(cfBundleId)
                }
            }
        } catch (t: Throwable) {
            logger.error("Error while resolving app bundle via Launch Services / FFM.", t)
            return null
        }
    }
}
