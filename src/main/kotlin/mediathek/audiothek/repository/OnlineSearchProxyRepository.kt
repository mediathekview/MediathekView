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

package mediathek.audiothek.repository

import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.withContext
import kotlinx.serialization.DeserializationStrategy
import kotlinx.serialization.ExperimentalSerializationApi
import kotlinx.serialization.descriptors.SerialDescriptor
import kotlinx.serialization.descriptors.buildClassSerialDescriptor
import kotlinx.serialization.descriptors.element
import kotlinx.serialization.encoding.CompositeDecoder
import kotlinx.serialization.encoding.Decoder
import kotlinx.serialization.encoding.decodeStructure
import kotlinx.serialization.json.DecodeSequenceMode
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.JsonArray
import kotlinx.serialization.json.JsonElement
import kotlinx.serialization.json.JsonNull
import kotlinx.serialization.json.JsonObject
import kotlinx.serialization.json.JsonPrimitive
import kotlinx.serialization.json.contentOrNull
import kotlinx.serialization.json.decodeToSequence
import mediathek.audiothek.model.AudioEntry
import mediathek.config.Konstanten
import mediathek.config.application.ApplicationConfiguration
import mediathek.tool.http.MVHttpClient
import okhttp3.HttpUrl.Companion.toHttpUrlOrNull
import okhttp3.OkHttpClient
import okhttp3.Request
import okio.BufferedSource
import okio.ByteString.Companion.decodeHex
import org.apache.logging.log4j.LogManager
import java.io.InputStream
import java.net.URI
import java.nio.charset.Charset
import java.time.LocalDateTime
import kotlin.time.Duration.Companion.seconds
import kotlin.time.toJavaDuration

class OnlineSearchProxyRepository(
    private val clientProvider: () -> OkHttpClient = { searchClient() },
) {
    private val logger = LogManager.getLogger(OnlineSearchProxyRepository::class.java)

    suspend fun search(query: String): List<AudioEntry> = withContext(Dispatchers.IO) {
        val normalizedQuery = query.trim()
        if (normalizedQuery.isEmpty()) {
            return@withContext emptyList()
        }

        val requestUrl = AUDIOTHEK_ONLINE_SEARCH_PROXY_URL.toHttpUrlOrNull()
            ?.newBuilder()
            ?.addPathSegments("api/audiothek/podcast-search")
            ?.addQueryParameter("q", normalizedQuery)
            ?.build()
            ?: run {
                logger.warn(
                    "Ungültige Proxy-URL für die Audiothek-Onlinesuche: {}",
                    AUDIOTHEK_ONLINE_SEARCH_PROXY_URL
                )
                return@withContext emptyList()
            }

        val request = Request.Builder()
            .url(requestUrl)
            .header("User-Agent", readUserAgent())
            .header(AUDIOTHEK_PROXY_CLIENT_TOKEN_HEADER, AUDIOTHEK_PROXY_CLIENT_TOKEN)
            .get()
            .build()

        runCatching {
            clientProvider().newCall(request).execute().use { response ->
                if (!response.isSuccessful) {
                    logger.warn(
                        "Proxy request for Audiothek online search '{}' returned HTTP {}",
                        normalizedQuery,
                        response.code
                    )
                    return@withContext emptyList()
                }

                parseEntries(response.body.source())
            }
        }.getOrElse { error ->
            logger.warn("Audiothek online search proxy request for '{}' failed: {}", normalizedQuery, error.message)
            emptyList()
        }
    }

    @OptIn(ExperimentalSerializationApi::class)
    private fun parseEntries(source: BufferedSource): List<AudioEntry> =
        source.utf8JsonStream().use { stream ->
            // The proxy reader consumes the first response object.
            JSON.decodeToSequence(stream, ProxyResultsDeserializer, DecodeSequenceMode.WHITESPACE_SEPARATED)
                .firstOrNull()
                .orEmpty()
        }

    private fun readUserAgent(): String {
        return ApplicationConfiguration.getInstance()
            .userAgent
            .ifBlank { "MediathekView" }
    }

    private companion object {
        val JSON = Json { ignoreUnknownKeys = true }

        const val AUDIOTHEK_PROXY_CLIENT_TOKEN_HEADER = "X-MV-Client-Token"
        const val AUDIOTHEK_PROXY_CLIENT_TOKEN = "mv-audiothek-static-2026-03"
        const val AUDIOTHEK_ONLINE_SEARCH_PROXY_URL = "https://audiothek.mediathekview.de"

        private fun searchClient(): OkHttpClient =
            Konstanten.AUDIOTHEK_SEARCH_TIMEOUT_SECONDS.seconds.toJavaDuration().let { timeout ->
                MVHttpClient.httpClient.newBuilder()
                    .connectTimeout(timeout)
                    .readTimeout(timeout)
                    .writeTimeout(timeout)
                    .build()
            }
    }
}

private object ProxyResultsDeserializer : DeserializationStrategy<List<AudioEntry>> {
    override val descriptor: SerialDescriptor = buildClassSerialDescriptor("AudiothekProxyResponse") {
        element<JsonElement>("results", isOptional = true)
    }

    override fun deserialize(decoder: Decoder): List<AudioEntry> = decoder.decodeStructure(descriptor) {
        buildList {
            while (true) {
                when (decodeElementIndex(descriptor)) {
                    CompositeDecoder.DECODE_DONE -> break
                    0 -> {
                        val payload = decodeSerializableElement(descriptor, 0, JsonElement.serializer())
                        payload.requireValidScalars()
                        val results = payload as? JsonArray
                        results?.mapNotNullTo(this) { (it as? JsonObject)?.toAudioEntry() }
                    }
                    else -> error("Unexpected Audiothek proxy response field index")
                }
            }
        }
    }

    private fun JsonElement.requireValidScalars() {
        when (this) {
            is JsonObject -> values.forEach { it.requireValidScalars() }
            is JsonArray -> forEach { it.requireValidScalars() }
            is JsonPrimitive -> require(
                isString || content == "null" || content == "true" || content == "false" || JSON_NUMBER.matches(content),
            ) { "Invalid JSON scalar in Audiothek proxy results" }
        }
    }

    private fun JsonObject.toAudioEntry(): AudioEntry? {
        // Decode the fields before filtering untitled rows so numeric overflow rejects the same response.
        val durationMinutes = nonNegativeInt("durationMinutes")
        val sizeMb = nonNegativeInt("sizeMb")
        val isPodcast = (this["isPodcast"] as? JsonPrimitive).asPodcastFlag()
        val title = text("title")
        if (title.isBlank()) return null

        return AudioEntry(
            channel = text("channel").ifBlank { "Podcastindex" },
            genre = text("genre"),
            theme = text("theme"),
            title = title,
            durationMinutes = durationMinutes,
            sizeMb = sizeMb,
            description = text("description"),
            audioUrl = parseUri(text("audioUrl")),
            websiteUrl = parseUri(text("websiteUrl")),
            isNew = false,
            isPodcast = isPodcast,
            isDuplicate = false,
            publishedAt = parseLocalDateTime(text("publishedAt")),
        )
    }

    private fun JsonObject.text(name: String): String =
        (this[name] as? JsonPrimitive)?.contentOrNull.orEmpty()

    private fun JsonObject.nonNegativeInt(name: String): Int? =
        this[name]?.let { ((it as? JsonPrimitive)?.asProxyInt() ?: 0).takeIf { value -> value >= 0 } }

    private fun JsonPrimitive.asProxyInt(): Int {
        if (isString) {
            val value = content.trim { it <= ' ' }
            return if (INTEGER.matches(value)) {
                value.toIntOrNull() ?: 0
            } else {
                value.toDoubleOrNull()?.toInt() ?: 0
            }
        }

        return when (content) {
            "true" -> 1
            "false", "null" -> 0
            else -> if (INTEGER.matches(content)) {
                content.toInt()
            } else {
                val value = content.toDouble()
                require(value in Int.MIN_VALUE.toDouble()..Int.MAX_VALUE.toDouble()) {
                    "Audiothek proxy number is outside the integer range"
                }
                value.toInt()
            }
        }
    }

    private fun JsonPrimitive?.asPodcastFlag(): Boolean = when {
        this == null -> true
        this == JsonNull -> false
        isString -> when (content.trim { it <= ' ' }) {
            "false", "null" -> false
            else -> true
        }
        content == "false" -> false
        INTEGER.matches(content) -> content.toInt() != 0
        else -> true
    }

    private fun parseUri(value: String): URI? =
        value.takeUnless(String::isBlank)?.let { runCatching { URI(it) }.getOrNull() }

    private fun parseLocalDateTime(value: String): LocalDateTime? =
        value.takeUnless(String::isBlank)?.let { runCatching { LocalDateTime.parse(it) }.getOrNull() }

    private val INTEGER = Regex("[+-]?[0-9]+")
    private val JSON_NUMBER = Regex("-?(?:0|[1-9][0-9]*)(?:[.][0-9]+)?(?:[eE][+-]?[0-9]+)?")
}

private val UTF8_BOM = "efbbbf".decodeHex()
private val UTF16_BE_BOM = "feff".decodeHex()
private val UTF16_LE_BOM = "fffe".decodeHex()
private val UTF32_BE_BOM = "0000feff".decodeHex()
private val UTF32_LE_BOM = "fffe0000".decodeHex()

/** The JSON decoder reads UTF-8. Transcode only legacy streams with another Unicode encoding. */
private fun BufferedSource.utf8JsonStream(): InputStream {
    if (rangeEquals(0, UTF8_BOM)) {
        skip(UTF8_BOM.size.toLong())
        return inputStream()
    }
    if (!request(4)) return inputStream()

    val first = buffer[0].toInt()
    val second = buffer[1].toInt()
    val third = buffer[2].toInt()
    val fourth = buffer[3].toInt()
    val charset = when {
        rangeEquals(0, UTF32_BE_BOM) || rangeEquals(0, UTF32_LE_BOM) -> Charset.forName("UTF-32")
        rangeEquals(0, UTF16_BE_BOM) || rangeEquals(0, UTF16_LE_BOM) -> Charsets.UTF_16
        first == 0 && second == 0 -> Charset.forName("UTF-32BE")
        second == 0 && third == 0 && fourth == 0 -> Charset.forName("UTF-32LE")
        first == 0 -> Charsets.UTF_16BE
        second == 0 -> Charsets.UTF_16LE
        else -> return inputStream()
    }
    return readString(charset).byteInputStream()
}
