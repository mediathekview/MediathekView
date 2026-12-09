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

package mediathek.filmlisten

import mediathek.config.StandardLocations
import mediathek.daten.ListeFilme
import mediathek.filmlisten.reader.FilmListReader
import mediathek.tool.FilmListUpdateType
import mediathek.tool.http.MVHttpClient
import okhttp3.HttpUrl.Companion.toHttpUrl
import okhttp3.Request
import org.apache.logging.log4j.LogManager
import java.io.IOException
import java.net.UnknownHostException

internal enum class FilmListImportResult {
    SUCCESS,
    FAILURE,
    NO_UPDATE,
}

internal data class FilmListImportOutcome(
    val result: FilmListImportResult,
    val oldFilmUrlKeys: Set<String> = emptySet(),
    val importedDiffList: ListeFilme = ListeFilme(),
    val etag: FilmListEtag? = null,
)

internal interface FilmListImportFeedback {
    fun showNoUpdateAvailable(showDialogs: Boolean)

    fun showExceptionMessage(message: String, ex: Exception, showDialogs: Boolean)
}

internal interface FilmListImporter {
    fun importFromUrl(
        dateiUrl: String,
        listeFilme: ListeFilme,
        days: Int,
        immerNeuLaden: Boolean,
        prepareImport: () -> Set<String>,
    ): FilmListImportOutcome

    fun importFromFile(
        pfad: String,
        listeFilme: ListeFilme,
        days: Int,
        prepareImport: () -> Set<String>,
    ): FilmListImportOutcome

    fun importAdditionalFromFile(
        pfad: String,
        days: Int,
        oldFilmUrlKeys: Set<String>,
    ): FilmListImportOutcome

    fun reloadSavedFilmList(listeFilme: ListeFilme, days: Int)
}

internal class FilmListImportService(
    private val feedback: FilmListImportFeedback,
    progressListener: FilmListLoadListener,
    private val filmListUrl: (FilmListDownloadType) -> String = StandardLocations::getFilmListUrl,
) : FilmListImporter {
    private val filmListReader = FilmListReader()

    init {
        filmListReader.addProgressListener(progressListener)
    }

    override fun importFromUrl(
        dateiUrl: String,
        listeFilme: ListeFilme,
        days: Int,
        immerNeuLaden: Boolean,
        prepareImport: () -> Set<String>,
    ): FilmListImportOutcome {
        if (!performUpdateCheck(listeFilme, dateiUrl)) {
            return FilmListImportOutcome(FilmListImportResult.NO_UPDATE)
        }

        val oldFilmUrlKeys = prepareImport()
        if (immerNeuLaden) {
            // Preserve existing behavior: clear only after capturing old URL keys for new-film marking.
            listeFilme.clear()
        }

        if (listeFilme.isNotEmpty() && listeFilme.metaData.canUseDiffList()) {
            val diffList = ListeFilme()
            val diff = importFilmList(filmListUrl(FilmListDownloadType.DIFF_ONLY), diffList, days, oldFilmUrlKeys)
            if (diff.result == FilmListImportResult.SUCCESS) {
                return diff.copy(importedDiffList = diffList)
            }
        }

        listeFilme.clear()
        return importFilmList(filmListUrl(FilmListDownloadType.FULL), listeFilme, days, oldFilmUrlKeys)
    }

    override fun importFromFile(
        pfad: String,
        listeFilme: ListeFilme,
        days: Int,
        prepareImport: () -> Set<String>,
    ): FilmListImportOutcome {
        if (!performUpdateCheck(listeFilme, pfad)) {
            return FilmListImportOutcome(FilmListImportResult.NO_UPDATE)
        }

        val oldFilmUrlKeys = prepareImport()
        listeFilme.clear()
        return importFilmList(pfad, listeFilme, days, oldFilmUrlKeys)
    }

    override fun importAdditionalFromFile(
        pfad: String,
        days: Int,
        oldFilmUrlKeys: Set<String>,
    ): FilmListImportOutcome {
        val importedList = ListeFilme()
        return importFilmList(pfad, importedList, days, oldFilmUrlKeys).copy(importedDiffList = importedList)
    }

    override fun reloadSavedFilmList(listeFilme: ListeFilme, days: Int) {
        listeFilme.clear()
        FilmListReader().use { reader ->
            val _ = reader.readFilmListe(StandardLocations.getFilmlistFilePathString(), listeFilme, days)
        }
    }

    /** Check the remote source when a catalog is already loaded. */
    private fun performUpdateCheck(listeFilme: ListeFilme, dateiUrl: String): Boolean {
        if (listeFilme.isEmpty()) {
            return true
        }

        // remote download is using an empty file name!...
        // or somebody put a web adress into the text field
        if (dateiUrl.isEmpty() || dateiUrl.startsWith("http")) {
            val remoteSource = dateiUrl.ifEmpty {
                filmListUrl(
                    if (listeFilme.metaData.canUseDiffList()) FilmListDownloadType.DIFF_ONLY else FilmListDownloadType.FULL,
                )
            }
            return hasNewRemoteFilmlist(remoteSource)
        }

        return true
    }

    private fun hasNewRemoteFilmlist(sourceUrl: String): Boolean {
        var result = false
        logger.trace("hasNewRemoteFilmList()")
        val showDialogs = FilmListUpdateType.fromConfig() != FilmListUpdateType.AUTOMATIC

        val storedEtag = FilmListMetadataStore.readEtag(sourceUrl)
        val requestBuilder = Request.Builder()
            .url(sourceUrl.toHttpUrl())
            .head()
        if (!storedEtag.isNullOrBlank()) {
            requestBuilder.header("If-None-Match", storedEtag)
        }

        val request = requestBuilder.build()
        try {
            MVHttpClient.httpClient.newCall(request).execute().use { response ->
                response.body.close()
                result = when {
                    response.code == 304 -> false
                    response.isSuccessful -> {
                        val remoteEtag = response.header("ETag")
                        storedEtag.isNullOrBlank() || storedEtag != remoteEtag
                    }
                    else -> {
                        logger.warn(
                            "hasNewRemoteFilmlist HTTP Response Code: {} for {}",
                            response.code,
                            response.request.url,
                        )
                        response.code == HTTP_NOT_FOUND || response.code == 405
                    }
                }

                if (!result) {
                    feedback.showNoUpdateAvailable(showDialogs)
                }
            }
        } catch (ex: UnknownHostException) {
            logger.debug(ex)
            feedback.showExceptionMessage(NETWORK_NOT_AVAILABLE, ex, showDialogs)
            if (!showDialogs) {
                logger.warn(NETWORK_NOT_AVAILABLE)
            }
        } catch (ex: IOException) {
            logger.error("IOxception:", ex)
            feedback.showExceptionMessage("Netzwerkfehler aufgetreten!", ex, true)
        } catch (ex: Exception) {
            logger.error("Filmlist update check failed", ex)
            feedback.showExceptionMessage("Ein unbekannter Fehler ist aufgetreten.", ex, showDialogs)
        }

        return result
    }

    private fun importFilmList(
        source: String,
        films: ListeFilme,
        days: Int,
        oldFilmUrlKeys: Set<String>,
    ): FilmListImportOutcome {
        try {
            if (source.isNotEmpty()) {
                logger.trace("Filmliste laden von: {}", source)
                val etag = filmListReader.readFilmListe(source, films, days)
                if (films.isNotEmpty()) {
                    return FilmListImportOutcome(FilmListImportResult.SUCCESS, oldFilmUrlKeys, etag = etag)
                }
            }
        } catch (ex: Exception) {
            logger.error("Filmliste laden von: {}", source, ex)
        }
        return FilmListImportOutcome(FilmListImportResult.FAILURE, oldFilmUrlKeys)
    }

    private companion object {
        private val logger = LogManager.getLogger(FilmListImportService::class.java)
        private const val NETWORK_NOT_AVAILABLE = "Netzwerk nicht verfügbar"
        private const val HTTP_NOT_FOUND = 404
    }
}
