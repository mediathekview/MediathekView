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

package mediathek.controller

import kotlinx.serialization.Serializable
import kotlinx.serialization.json.Json
import mediathek.daten.DatenDownload
import mediathek.tool.FileUtils
import java.nio.file.Path

object DownloadStorage {
    private const val FILE_VERSION = 1
    private val json = Json {
        ignoreUnknownKeys = true
        prettyPrint = true
        encodeDefaults = false
    }

    fun read(storagePath: Path): List<DatenDownload> {
        val content = FileUtils.readTextOrNull(storagePath) ?: return emptyList()

        return json.decodeFromString<DownloadFileDto>(content)
            .downloads
            .map(DatenDownload::fromConfig)
    }

    fun write(storagePath: Path, downloads: Iterable<DatenDownload>) {
        val file = DownloadFileDto(
            version = FILE_VERSION,
            downloads = downloadsToSave(downloads).map(DatenDownload::toConfig),
        )
        FileUtils.writeTextAtomically(storagePath, json.encodeToString(file))
    }

    private fun downloadsToSave(downloads: Iterable<DatenDownload>): List<DatenDownload> =
        downloads.filter { download ->
            download.isInterrupted || (!download.isFinished && !download.isFromAbo)
        }
}

@Serializable
private data class DownloadFileDto(
    val version: Int = 1,
    val downloads: List<DownloadConfig> = emptyList(),
)
