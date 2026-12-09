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

package mediathek.filmlisten.reader

import kotlinx.coroutines.*
import mediathek.config.CommandLineOptions
import mediathek.config.Konstanten
import mediathek.config.application.ApplicationConfiguration
import mediathek.controller.SenderFilmlistLoadApprover
import mediathek.daten.Country
import mediathek.daten.DatenFilm
import mediathek.daten.ListeFilme
import mediathek.filmlisten.FilmListEtag
import mediathek.filmlisten.FilmListLoadListener
import mediathek.filmlisten.FilmListLoadProgress
import mediathek.mac.MacXzDecoder
import mediathek.mac.MacXzException
import mediathek.tool.ProgressMonitorInputStream
import mediathek.tool.TrailerTeaserChecker
import mediathek.tool.datum.DateUtil
import mediathek.tool.episodes.RuleBasedTitleParser
import mediathek.tool.episodes.TitleParserManager
import mediathek.tool.http.MVHttpClient
import mediathek.tool.time.Stopwatch
import okhttp3.Request
import org.apache.commons.io.input.BoundedInputStream
import org.apache.commons.io.input.TeeInputStream
import org.apache.commons.lang3.SystemUtils
import org.apache.logging.log4j.LogManager
import org.tukaani.xz.XZInputStream
import tools.jackson.core.JsonParser
import tools.jackson.core.JsonToken
import tools.jackson.core.ObjectReadContext
import tools.jackson.core.json.JsonFactory
import java.io.BufferedInputStream
import java.io.ByteArrayInputStream
import java.io.FileNotFoundException
import java.io.IOException
import java.io.InputStream
import java.io.OutputStream
import java.io.SequenceInputStream
import java.net.URI
import java.net.URISyntaxException
import java.net.URL
import java.nio.file.Files
import java.nio.file.NoSuchFileException
import java.nio.file.Path
import java.time.Instant
import java.time.LocalDate
import java.time.LocalDateTime
import java.time.ZoneId
import java.time.format.DateTimeFormatter
import java.util.Collections
import java.util.Objects

open class FilmListReader internal constructor(
    private val preferNativeXz: Boolean,
    private val openReplayOutput: (Path) -> OutputStream = { Files.newOutputStream(it) },
) : AutoCloseable {
    constructor() : this(preferNativeXz = true)

    private val progressListeners = mutableListOf<FilmListLoadListener>()
    private val ttc = TrailerTeaserChecker()
    private val manager = TitleParserManager()

    private class ReadSession(val films: ListeFilme, days: Int) {
        var sender = ""
        var thema = ""
        var progress = 0
        val filmSink: (DatenFilm) -> Unit = if (days == 0) {
            { film -> films.add(film) }
        } else {
            val cutoffDate = LocalDate.now().minusDays(days.toLong())
            fun(film: DatenFilm) {
                if (film.isLivestream || !cutoffDate.isAfter(DateUtil.convertToLocalDate(film.datumFilmTimeMillis))) {
                    films.add(film)
                }
            }
        }
    }

    internal fun addProgressListener(listener: FilmListLoadListener) {
        progressListeners += listener
    }

    /**
     * Remove all registered listeners when we do not need them anymore.
     */
    private fun removeRegisteredListeners() {
        progressListeners.clear()
    }

    private fun selectDecompressor(source: String, input: InputStream, streaming: Boolean): InputStream =
        when (source.substring(source.lastIndexOf('.'))) {
            ".xz" -> if (streaming) {
                StreamingXzInputStream(input)
            } else {
                XZInputStream(input, DECOMPRESSOR_MEMORY_LIMIT, false)
            }
            ".json" -> input
            else -> throw UnsupportedOperationException("Unbekanntes Dateiformat entdeckt.")
        }

    private class StreamingXzInputStream(input: InputStream) :
        XZInputStream(input, DECOMPRESSOR_MEMORY_LIMIT, false) {
        override fun read(bytes: ByteArray, offset: Int, length: Int): Int {
            val _ = Objects.checkFromIndexSize(offset, length, bytes.size)
            // Return the current chunk without waiting for the next chunk, stream, or HTTP EOF.
            val count = if (length > 1) minOf(length, available().coerceAtLeast(1)) else length
            return super.read(bytes, offset, count)
        }
    }

    private fun parseNeu(jp: JsonParser, datenFilm: DatenFilm) {
        val value = nextTextValue(jp)
        datenFilm.isNew = value.toBoolean()
    }

    protected open fun parseWebsiteLink(jp: JsonParser, datenFilm: DatenFilm) {
        val value = nextTextValue(jp)
        if (!value.isNullOrEmpty()) {
            datenFilm.websiteUrl = value
        }
    }

    private fun parseDescription(jp: JsonParser, datenFilm: DatenFilm) {
        val value = nextTextValue(jp)
        if (!value.isNullOrEmpty()) {
            datenFilm.description = value
        }
    }

    protected open fun parseGeo(jp: JsonParser, datenFilm: DatenFilm) {
        val geoStr = checkedString(jp)

        if (geoStr.isEmpty()) {
            datenFilm.clearCountries()
        } else {
            /*
            This code is more performant than String.split as we do not allocate arrays on every call.
             */
            var start = 0
            val length = geoStr.length
            for (i in 0..length) {
                if (i < length && geoStr[i] != '-') {
                    continue
                }
                val geoItem = geoStr.substring(start, i)
                start = i + 1
                if (geoItem.isEmpty()) {
                    continue
                }
                try {
                    datenFilm.addCountry(Country.valueOf(geoItem))
                } catch (_: IllegalArgumentException) {
                    logger.error("Unable to parse string {} to Country enum", geoItem)
                }
            }
        }
    }

    private fun ReadSession.parseSender(jp: JsonParser, datenFilm: DatenFilm) {
        val parsedSender = checkedString(jp)
        if (parsedSender.isEmpty()) {
            datenFilm.sender = sender
        } else {
            datenFilm.sender = parsedSender
            // store for future reads
            sender = parsedSender
        }

        if (datenFilm.sender.equals(SENDER_RBTV, ignoreCase = true)) {
            datenFilm.sender = SENDER_RADIO_BREMEN
        }
    }

    private fun ReadSession.parseThema(jp: JsonParser, datenFilm: DatenFilm) {
        val value = normalizeTypographicDoubleQuotes(checkedString(jp))
        if (value.isEmpty()) {
            datenFilm.thema = thema
        } else {
            datenFilm.thema = value
            thema = value
        }

        // we need to check thema as well as (currently) ARD also puts teaser only into thema...
        if (ttc.check(datenFilm.thema)) {
            datenFilm.isTrailerTeaser = true
        }
    }

    private fun checkedString(jp: JsonParser): String = nextTextValue(jp) ?: ""

    private fun normalizeTypographicDoubleQuotes(value: String): String {
        for (index in value.indices) {
            if (isTypographicDoubleQuote(value[index])) {
                return normalizeTypographicDoubleQuotes(value, index)
            }
        }
        return value
    }

    private fun normalizeTypographicDoubleQuotes(value: String, firstQuoteIndex: Int): String {
        val normalized = value.toCharArray()
        for (index in firstQuoteIndex until normalized.size) {
            if (isTypographicDoubleQuote(normalized[index])) {
                normalized[index] = '"'
            }
        }
        return String(normalized)
    }

    private fun isTypographicDoubleQuote(value: Char): Boolean =
        value == '„' || value == '“' || value == '”'

    private fun nextTextValue(jp: JsonParser): String? {
        val token = jp.nextToken()
        if (token == null || token == JsonToken.VALUE_NULL) {
            return null
        }
        return jp.valueAsString
    }

    private fun parseMetaData(jp: JsonParser, updateMetadata: (String, String) -> Unit) {
        while (true) {
            val jsonToken = jp.nextToken() ?: return
            if (jsonToken == JsonToken.END_OBJECT) {
                break
            }
            if (jp.isExpectedStartArrayToken) {
                nextTextValue(jp)
                val date = nextTextValue(jp).orEmpty()
                nextTextValue(jp)
                nextTextValue(jp)
                updateMetadata(date, nextTextValue(jp).orEmpty())
                break
            }
        }
    }

    private fun skipFieldDescriptions(jp: JsonParser) {
        while (true) {
            val jsonToken = jp.nextToken() ?: return
            if (jsonToken == JsonToken.END_OBJECT) {
                break
            }
            if (jp.isExpectedStartArrayToken) {
                // sind nur die Feldbeschreibungen, brauch mer nicht
                jp.nextToken()
                break
            }
        }
    }

    private fun parseUrlSubtitle(jp: JsonParser, datenFilm: DatenFilm) {
        datenFilm.subtitleUrl = checkedString(jp)
    }

    private fun parseUrlKlein(jp: JsonParser, datenFilm: DatenFilm) {
        datenFilm.lowQualityUrl = checkedString(jp)
    }

    private fun parseUrlHd(jp: JsonParser, datenFilm: DatenFilm) {
        datenFilm.highQualityUrl = checkedString(jp)
    }

    private fun parseDatumLong(jp: JsonParser, datenFilm: DatenFilm) {
        val str = checkedString(jp)
        datenFilm.setDatumLongSeconds(parseSignedLong(str))
    }

    private fun parseSignedLong(value: String?): Long {
        if (value.isNullOrEmpty()) {
            return 0
        }

        var negative = false
        var start = 0
        if (value[0] == '-') {
            negative = true
            start = 1
        }

        if (start >= value.length) {
            logDatumLongParseError(value)
            return 0
        }

        var result = 0L
        for (i in start..<value.length) {
            val c = value[i]
            if (c !in '0'..'9') {
                logDatumLongParseError(value)
                return 0
            }
            result = result * 10 + (c - '0')
        }
        return if (negative) -result else result
    }

    private fun logDatumLongParseError(value: String) {
        if (CommandLineOptions.isDebugModeEnabled()) {
            logger.error("Failed to parse datum long string: {}", value)
        }
    }

    private fun parseSendedatum(jp: JsonParser, datenFilm: DatenFilm) {
        datenFilm.setSendeDatumFromFilmlistValue(checkedString(jp))
    }

    private fun parseFilmLength(jp: JsonParser, datenFilm: DatenFilm) {
        datenFilm.setFilmLengthSeconds(parseDurationSecondsOrZero(checkedString(jp)))
    }

    private fun parseDurationSecondsOrZero(value: String?): Int {
        if (value.isNullOrEmpty()) {
            return 0
        }

        val firstColon = value.indexOf(':')
        if (firstColon <= 0) {
            return 0
        }

        val secondColon = value.indexOf(':', firstColon + 1)
        if (secondColon <= firstColon + 1 || secondColon >= value.length - 1) {
            return 0
        }

        return try {
            val hours = parsePositiveInt(value, 0, firstColon)
            val minutes = parsePositiveInt(value, firstColon + 1, secondColon)
            val seconds = parsePositiveInt(value, secondColon + 1, value.length)
            hours * 3600 + minutes * 60 + seconds
        } catch (_: NumberFormatException) {
            0
        }
    }

    private fun parsePositiveInt(value: String, start: Int, end: Int): Int {
        if (start >= end) {
            throw NumberFormatException("Empty integer segment")
        }

        var result = 0
        for (i in start..<end) {
            val c = value[i]
            if (c !in '0'..'9') {
                throw NumberFormatException("Invalid integer segment")
            }
            result = result * 10 + (c - '0')
        }
        return result
    }

    private fun parseGroesse(jp: JsonParser, datenFilm: DatenFilm) {
        val value = checkedString(jp)
        datenFilm.setFileSize(value)
    }

    /**
     * Skip over file entry.
     * This is used when fields were deleted in DatenFilm but still exit in filmlist file.
     */
    private fun skipToken(jp: JsonParser) {
        jp.nextToken()
    }

    /**
     * Skip the remaining values of the current film row once we already know it will be rejected.
     */
    private fun skipRemainingArray(jp: JsonParser) {
        while (true) {
            val token = jp.nextToken() ?: return
            if (token == JsonToken.END_ARRAY) {
                return
            }
        }
    }

    private fun parseTime(jp: JsonParser, datenFilm: DatenFilm) {
        var zeit = checkedString(jp)
        if (zeit.isNotEmpty() && zeit.length < 8) {
            zeit += ":00" // add seconds
        }
        datenFilm.setSendeZeitFromFilmlistValue(zeit)
    }

    /**
     * Check if the title contains keywords which specify an audio version
     */
    private fun parseAudioVersion(title: String, film: DatenFilm) {
        if (title.contains("Hörfassung") ||
            title.contains("Audiodeskription") ||
            title.contains("AD |") ||
            title.endsWith("(AD)") ||
            title.contains("Hörspiel") ||
            title.contains("Hörfilm") ||
            title.contains("mit gesprochenen Untertiteln")
        ) {
            film.isAudioVersion = true
        }
    }

    private fun parseSignLanguage(title: String, film: DatenFilm) {
        if (title.contains("Gebärden")) {
            film.isSignLanguage = true
        }
    }

    private fun parseTrailerTeaser(title: String, film: DatenFilm) {
        if (ttc.check(title)) {
            film.isTrailerTeaser = true
        }
    }

    private fun parseTitel(jp: JsonParser, datenFilm: DatenFilm) {
        val title = normalizeTypographicDoubleQuotes(checkedString(jp))
        datenFilm.title = title
        // check title if it is audio version
        parseAudioVersion(title, datenFilm)
        // check if it is in sign language
        parseSignLanguage(title, datenFilm)
        parseTrailerTeaser(title, datenFilm)
        // check for burned in subtitles
        if (title.contains("(mit Untertitel)")) {
            datenFilm.setBurnedInSubtitles(true)
        }
    }

    private fun parseUrl(jp: JsonParser, datenFilm: DatenFilm) {
        datenFilm.urlNormalQuality = checkedString(jp)
    }

    private fun parseLivestream(datenFilm: DatenFilm) {
        if (datenFilm.thema == THEMA_LIVE) {
            datenFilm.isLivestream = true
        }
    }

    private fun ReadSession.readData(jp: JsonParser, updateMetadata: (String, String) -> Unit) {
        check(jp.nextToken() == JsonToken.START_OBJECT) { "Expected data to start with an Object" }

        parseMetaData(jp, updateMetadata)

        skipFieldDescriptions(jp)

        val config = ApplicationConfiguration.getInstance()
        val loadTrailer = config.filmListLoadTrailer
        val loadAudiodescription = config.filmListLoadAudioDescription
        val loadSignLanguage = config.filmListLoadSignLanguage
        val loadLivestreams = config.filmListLoadLivestreams

        while (true) {
            val jsonToken = jp.nextToken() ?: return
            if (jsonToken == JsonToken.END_OBJECT) {
                break
            }
            if (jp.isExpectedStartArrayToken) {
                val datenFilm = DatenFilm()
                parseSender(jp, datenFilm)
                val senderApproved = SenderFilmlistLoadApprover.isApproved(datenFilm.sender)
                parseThema(jp, datenFilm)
                if (!senderApproved) {
                    if (jp.currentToken() != JsonToken.END_ARRAY) {
                        skipRemainingArray(jp)
                    }
                    continue
                }
                parseTitel(jp, datenFilm)
                if (!loadTrailer && datenFilm.isTrailerTeaser) {
                    skipRemainingArray(jp)
                    continue
                }
                if (!loadAudiodescription && datenFilm.isAudioVersion) {
                    skipRemainingArray(jp)
                    continue
                }
                if (!loadSignLanguage && datenFilm.isSignLanguage) {
                    skipRemainingArray(jp)
                    continue
                }
                if (!loadLivestreams && datenFilm.thema == THEMA_LIVE) {
                    skipRemainingArray(jp)
                    continue
                }
                parseSendedatum(jp, datenFilm)
                parseTime(jp, datenFilm)
                parseFilmLength(jp, datenFilm)
                parseGroesse(jp, datenFilm)
                parseDescription(jp, datenFilm)
                parseUrl(jp, datenFilm)
                parseWebsiteLink(jp, datenFilm)
                parseUrlSubtitle(jp, datenFilm)
                skipToken(jp)
                parseUrlKlein(jp, datenFilm)
                skipToken(jp)
                parseUrlHd(jp, datenFilm)
                skipToken(jp)
                parseDatumLong(jp, datenFilm)
                skipToken(jp) // HISTORY_URL
                parseGeo(jp, datenFilm)
                parseNeu(jp, datenFilm)

                // this will check after all data has been read
                parseLivestream(datenFilm)
                checkPlayList(datenFilm)

                // just initialize the film object, rest will be done in one of the filters
                datenFilm.init()

                // this will add the film to the filmlist if it passes...
                filmSink(datenFilm)
            }
        }
    }

    /**
     * Check if this film entry is a playlist entry, ends with .m3u8
     *
     * @param datenFilm the film to check.
     */
    private fun checkPlayList(datenFilm: DatenFilm) {
        if (datenFilm.urlNormalQuality.endsWith(PLAYLIST_SUFFIX)) {
            datenFilm.isPlayList = true
        }
    }

    internal fun readFilmListe(source: String, listeFilme: ListeFilme, days: Int): FilmListEtag? {
        val session = ReadSession(listeFilme, days)
        var etag: FilmListEtag? = null
        try {
            logger.trace("Liste Filme lesen von: {}", source)
            listeFilme.clear()
            notifyStart(source)

            if (source.startsWith("http")) {
                etag = session.processFromWeb(URI(source).toURL())
            } else {
                session.processFromFile(source)
            }

            parseSeasonAndEpisode(listeFilme)
        } catch (ex: URISyntaxException) {
            logger.warn(ex)
        } catch (ex: java.io.IOException) {
            logger.warn(ex)
        }

        notifyFertig(source, listeFilme, session.progress)
        return etag
    }

    private fun parseSeasonAndEpisode(listeFilme: ListeFilme) {
        val stopwatch = Stopwatch.createStarted()

        val detectedCount = runBlocking {
            withContext(Dispatchers.Default) {
                val films = listeFilme.snapshot()
                if (films.isEmpty()) {
                    0
                } else {
                    parseSeasonAndEpisode(films)
                }
            }
        }

        stopwatch.stop()
        logger.info("Season and episode detection took: {}", stopwatch)
        logger.info("Number of detected seasons and episodes: {}", detectedCount)
    }

    private suspend fun parseSeasonAndEpisode(films: List<DatenFilm>): Int = coroutineScope {
        val workerCount = Runtime.getRuntime().availableProcessors().coerceAtLeast(1)
        val chunkSize = ((films.size + workerCount - 1) / workerCount).coerceAtLeast(1)
        val deferredCounts = ArrayList<Deferred<Int>>()
        var startIndex = 0
        while (startIndex < films.size) {
            val endIndex = (startIndex + chunkSize).coerceAtMost(films.size)
            val chunkStartIndex = startIndex
            deferredCounts.add(
                async {
                    parseSeasonAndEpisodeRange(films, chunkStartIndex, endIndex)
                }
            )
            startIndex = endIndex
        }

        deferredCounts.awaitAll().sum()
    }

    private fun parseSeasonAndEpisodeRange(films: List<DatenFilm>, startIndex: Int, endIndex: Int): Int {
        var detectedCount = 0
        var lastSender: String? = null
        var parser: RuleBasedTitleParser? = null
        var index = startIndex
        while (index < endIndex) {
            val film = films[index]
            val sender = film.sender
            if (sender != lastSender) {
                lastSender = sender
                parser = manager.parserFor(sender)
            }

            val seasonEpisode = parser?.parseOrNull(film.title)
            if (seasonEpisode != null) {
                film.setSeasonEpisode(seasonEpisode)
                detectedCount++
            }
            index++
        }
        return detectedCount
    }

    /**
     * Read a locally available filmlist.
     *
     * @param source file path as string
     */
    private fun ReadSession.processFromFile(source: String) {
        try {
            val filePath = Path.of(source)
            val fileSize = Files.size(filePath)
            if (fileSize == 0L) {
                Files.deleteIfExists(filePath)
            }

            readArchive(source, filePath, fileSize, progressMonitor(source))
        } catch (_: FileNotFoundException) {
            logNonExistingFilmList(source)
            films.clear()
        } catch (_: NoSuchFileException) {
            logNonExistingFilmList(source)
            films.clear()
        } catch (ex: Exception) {
            logger.error("FilmListe: {}", source, ex)
            films.clear()
        }
    }

    private fun logNonExistingFilmList(source: String) {
        logger.debug("FilmListe existiert nicht: {}", source)
    }

    private fun buildClientInfo(): String =
        listOf(
            Konstanten.PROGRAMMNAME,
            Konstanten.MVVERSION,
            SystemUtils.OS_ARCH,
            SystemUtils.OS_NAME,
            SystemUtils.OS_VERSION,
        ).joinToString(",") { it.toString() }

    /**
     * Download and process a filmliste from the web.
     *
     * @param source source url as string
     */
    private fun ReadSession.processFromWeb(source: URL): FilmListEtag? {
        val request = Request.Builder()
            .url(source)
            .header("MV-Client", buildClientInfo())
            .get()
            .build()

        return try {
            MVHttpClient.httpClient.newCall(request).execute().use { response ->
                response.body.use { body ->
                    if (response.isSuccessful) {
                        val endRequest = response.request
                        if (CommandLineOptions.isEnhancedLoggingEnabled()) {
                            logger.trace("Final Endpoint URL for filmlist: {}", endRequest.url.toString())
                        }
                        val sourceName = source.toString()
                        val progress = progressMonitor(sourceName)
                        if (canUseNativeXz(sourceName)) {
                            readDownloadedArchive(sourceName, body.byteStream(), body.contentLength(), progress)
                        } else {
                            ProgressMonitorInputStream(body.byteStream(), body.contentLength(), progress).use {
                                readStream(sourceName, it, streaming = true)
                            }
                        }
                        FilmListEtag(sourceName, response.header("ETag"))
                    } else {
                        logger.warn(
                            "processFromWeb HTTP Response Code: {} for {}",
                            response.code,
                            response.request.url.toUrl(),
                        )
                        null
                    }
                }
            }
        } catch (ex: Exception) {
            logger.error("FilmListe: {}", source, ex)
            films.clear()
            null
        }
    }

    private fun canUseNativeXz(source: String): Boolean =
        preferNativeXz && source.endsWith(".xz") && MacXzDecoder.isAvailable

    private fun ReadSession.readDownloadedArchive(
        source: String,
        input: InputStream,
        size: Long,
        progress: (Long, Long) -> Unit,
    ) {
        // Save the compressed bytes as they are decoded so a retry uses the same response.
        val archive = try {
            Files.createTempFile("mediathekview-filmlist-", ".xz")
        } catch (error: IOException) {
            logger.debug("Could not stage film list for native XZ decoding", error)
            ProgressMonitorInputStream(input, size, progress).use { readStream(source, it, streaming = true) }
            return
        }
        try {
            ProgressMonitorInputStream(input, size, progress).use { monitored ->
                val prefix = try {
                    Files.newInputStream(archive)
                } catch (error: IOException) {
                    logger.debug("Could not read film-list replay file", error)
                    readStream(source, monitored, streaming = true)
                    return
                }
                prefix.use {
                    val replay = try {
                        ReplayOutput(openReplayOutput(archive))
                    } catch (error: IOException) {
                        logger.debug("Could not write film-list replay file", error)
                        readStream(source, monitored, streaming = true)
                        return
                    }
                    replay.use {
                        if (!tryNativeXz(TeeInputStream(monitored, replay), streaming = true)) {
                            replay.resume(prefix, monitored).use { readStream(source, it, streaming = true) }
                        }
                    }
                }
            }
        } finally {
            try {
                Files.deleteIfExists(archive)
            } catch (error: IOException) {
                logger.warn("Could not remove film-list replay file {}", archive, error)
            }
        }
    }

    private fun ReadSession.readArchive(
        source: String,
        archive: Path,
        size: Long,
        progress: (Long, Long) -> Unit,
    ) {
        fun openArchive(): InputStream =
            ProgressMonitorInputStream(BufferedInputStream(Files.newInputStream(archive), BUFFER_SIZE), size, progress)

        if (canUseNativeXz(source) && openArchive().use { tryNativeXz(it) }) return
        openArchive().use { readStream(source, it) }
    }

    private fun ReadSession.tryNativeXz(input: InputStream, streaming: Boolean = false): Boolean {
        var metadata: Pair<String, String>? = null
        try {
            val decoded = checkNotNull(MacXzDecoder.open(input))
            decoded.use {
                parseStream(it, streaming) { date, id -> metadata = date to id }
            }
        } catch (error: Exception) {
            if (generateSequence<Throwable>(error) { it.cause }
                    .none { it is MacXzException || it is ReplayWriteException }
            ) throw error
            logger.debug("Retrying film list with Tukaani XZ decoder", error)
            films.clear()
            sender = ""
            thema = ""
            return false
        }
        metadata?.let { (date, id) -> publishMetadata(date, id) }
        return true
    }

    private class ReplayWriteException(cause: IOException) : IOException("Could not save compressed film-list bytes", cause)

    private class ReplayOutput(private val file: OutputStream) : OutputStream() {
        private var saved = 0L
        private var pending = ByteArray(0)

        override fun write(value: Int) = write(byteArrayOf(value.toByte()), 0, 1)

        override fun write(bytes: ByteArray, offset: Int, length: Int) {
            try {
                file.write(bytes, offset, length)
                saved += length
            } catch (error: IOException) {
                if (Thread.currentThread().isInterrupted) throw error
                // The failed write may have copied part of this chunk. Replay the whole chunk once.
                pending = bytes.copyOfRange(offset, offset + length)
                throw ReplayWriteException(error)
            }
        }

        fun resume(prefix: InputStream, tail: InputStream): InputStream {
            val savedPrefix = BoundedInputStream.builder()
                .setInputStream(prefix.buffered(BUFFER_SIZE))
                .setMaxCount(saved)
                .get()
            return SequenceInputStream(Collections.enumeration(listOf(savedPrefix, ByteArrayInputStream(pending), tail)))
        }

        override fun close() = file.close()
    }

    private fun ReadSession.publishMetadata(date: String, id: String) {
        val metadata = films.metaData
        metadata.datum = date
        metadata.id = id
        films.metaData = metadata
    }

    private fun ReadSession.readStream(source: String, stream: InputStream, streaming: Boolean = false) {
        selectDecompressor(source, stream, streaming).use {
            parseStream(it, streaming) { date, id -> publishMetadata(date, id) }
        }
    }

    private fun ReadSession.parseStream(
        decoded: InputStream,
        streaming: Boolean,
        updateMetadata: (String, String) -> Unit,
    ) {
        JsonFactory().createParser(ObjectReadContext.empty(), decoded).use { parser ->
            readData(parser, updateMetadata)
            if (streaming && !parser.isClosed) {
                // Finish reading the HTTP body and any archive footer after the JSON object ends.
                val _ = decoded.transferTo(OutputStream.nullOutputStream())
            }
        }
    }

    private fun notifyStart(url: String) {
        val startProgress = FilmListLoadProgress.started(url)
        for (listener in progressListeners.toList()) {
            listener.loadStarted(startProgress)
        }
    }

    private fun notifyProgress(url: String, progress: Int) {
        val currentProgress = FilmListLoadProgress.downloading(url, progress)
        for (listener in progressListeners.toList()) {
            listener.loadProgress(currentProgress)
        }
    }

    private fun notifyFertig(url: String, liste: ListeFilme, progress: Int) {
        logger.info(
            "Liste Filme gelesen am: {}",
            DateTimeFormatter.ofPattern("dd.MM.yyyy, HH:mm")
                .format(LocalDateTime.ofInstant(Instant.now(), ZoneId.systemDefault())),
        )
        logger.info("  erstellt am: {}", liste.metaData.generationDateTimeAsString)
        logger.info("  Anzahl Filme: {}", liste.size)
        val finishedProgress = FilmListLoadProgress.finished(url, progress)
        for (listener in progressListeners.toList()) {
            listener.loadFinished(finishedProgress)
        }
    }

    override fun close() {
        removeRegisteredListeners()
    }

    private fun ReadSession.progressMonitor(sourceString: String): (bytesRead: Long, size: Long) -> Unit {
        var oldProgress = 0
        var lastUpdate = 0L

        return { bytesRead, size ->
            if (size > 0) {
                val iProgress = (bytesRead * 100 / size).toInt()
                val now = System.currentTimeMillis()

                if (iProgress >= oldProgress &&
                    (iProgress > oldProgress || now - lastUpdate > MIN_TIME_BETWEEN_UPDATES_MS)
                ) {
                    oldProgress = iProgress
                    lastUpdate = now
                    progress = iProgress.coerceAtMost(PROGRESS_MAX)
                    notifyProgress(sourceString, progress)
                }
            }
        }
    }

    private companion object {
        private const val PROGRESS_MAX = 100

        private const val DECOMPRESSOR_MEMORY_LIMIT = -1
        private const val THEMA_LIVE = "Livestream"
        private const val PLAYLIST_SUFFIX = ".m3u8"
        private const val SENDER_RBTV = "rbtv"
        private const val SENDER_RADIO_BREMEN = "Radio Bremen TV"
        private const val BUFFER_SIZE = 64 * 1024
        private const val MIN_TIME_BETWEEN_UPDATES_MS = 500L
        private val logger = LogManager.getLogger()
    }
}
