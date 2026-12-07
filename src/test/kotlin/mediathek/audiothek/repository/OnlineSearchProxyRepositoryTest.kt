package mediathek.audiothek.repository

import kotlinx.coroutines.runBlocking
import mediathek.audiothek.model.AudioEntry
import okhttp3.MediaType.Companion.toMediaType
import okhttp3.OkHttpClient
import okhttp3.Protocol
import okhttp3.Request
import okhttp3.Response
import okhttp3.ResponseBody
import okhttp3.ResponseBody.Companion.toResponseBody
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.ValueSource
import java.net.URI
import java.time.LocalDateTime

internal class OnlineSearchProxyRepositoryTest {
    @Test
    fun mapsProxyResultsAndSkipsUnusableRows() {
        val body = """
            {
                "meta": {"results": [{"title": "Metadata"}]},
                "results": [
                    7, null, [], {}, {"title": " "},
                    {
                        "channel": "Sender",
                        "genre": "Wissen",
                        "theme": "Natur",
                        "title": "Vögel",
                        "description": "Episode",
                        "audioUrl": "https://example.invalid/audio.mp3",
                        "websiteUrl": "/episode",
                        "publishedAt": "2026-03-01T10:15:00",
                        "durationMinutes": 20,
                        "sizeMb": 12,
                        "isPodcast": false,
                        "unknown": {"title": "Nested"}
                    },
                    {"title": "Fallback", "channel": " ", "audioUrl": "not a URI", "publishedAt": "yesterday"}
                ]
            }
        """.trimIndent()
        val entries = search(body) { request ->
            assertEquals("GET", request.method)
            assertEquals("/api/audiothek/podcast-search", request.url.encodedPath)
            assertEquals("Vögel & Natur", request.url.queryParameter("q"))
        }

        assertEquals(
            listOf(
                AudioEntry(
                    channel = "Sender",
                    genre = "Wissen",
                    theme = "Natur",
                    title = "Vögel",
                    durationMinutes = 20,
                    sizeMb = 12,
                    description = "Episode",
                    audioUrl = URI("https://example.invalid/audio.mp3"),
                    websiteUrl = URI("/episode"),
                    isNew = false,
                    isPodcast = false,
                    isDuplicate = false,
                    publishedAt = LocalDateTime.parse("2026-03-01T10:15:00"),
                ),
                AudioEntry(
                    channel = "Podcastindex",
                    genre = "",
                    theme = "",
                    title = "Fallback",
                    durationMinutes = null,
                    sizeMb = null,
                    description = "",
                    audioUrl = null,
                    websiteUrl = null,
                    isNew = false,
                    isPodcast = true,
                    isDuplicate = false,
                    publishedAt = null,
                ),
            ),
            entries,
        )
    }

    @Test
    fun preservesScalarCoercionAndDistinguishesMissingValuesFromNull() {
        val entries = search(
            """
            {"results": [
                {"title": 42, "theme": true, "description": null, "durationMinutes": null, "sizeMb": -4, "isPodcast": 0},
                {"title": "Converted", "durationMinutes": " +12.8 ", "sizeMb": true, "isPodcast": " false "},
                {"title": "Fallbacks", "durationMinutes": "overflow", "sizeMb": "2147483648", "isPodcast": "FALSE"},
                {"title": "Decimal", "durationMinutes": 8.9, "sizeMb": -0.5, "isPodcast": null},
                {"title": "Textual null", "isPodcast": "null"},
                {"title": "Float flag", "isPodcast": 0.0}
            ]}
            """.trimIndent(),
        )

        assertEquals("42", entries.first().title)
        assertEquals("true", entries.first().theme)
        assertEquals("", entries.first().description)
        assertEquals(listOf(0, 12, 0, 8, null, null), entries.map { it.durationMinutes })
        assertEquals(listOf(null, 1, 0, 0, null, null), entries.map { it.sizeMb })
        assertEquals(listOf(false, false, true, false, false, true), entries.map { it.isPodcast })
    }

    @Test
    fun collectsRepeatedResultsArraysFromTheFirstResponseObject() {
        val entries = search(
            """
            {"results":[{"title":"First"}],"results":false,"results":[{"title":"Second"}]}
            {"results":[{"title":"Ignored"}]}
            """.trimIndent(),
        )

        assertEquals(listOf("First", "Second"), entries.map { it.title })
    }

    @ParameterizedTest
    @ValueSource(strings = ["UTF-8", "UTF-16LE", "UTF-16BE", "UTF-32LE", "UTF-32BE"])
    fun readsUnicodeJsonWithABom(encoding: String) {
        val body = "\uFEFF{\"results\":[{\"title\":\"Vögel\"}]}".toByteArray(charset(encoding))
        val entries = search(body.toResponseBody(JSON))
        assertEquals(listOf("Vögel"), entries.map { it.title })
    }

    @ParameterizedTest
    @ValueSource(strings = ["UTF-16LE", "UTF-16BE", "UTF-32LE", "UTF-32BE"])
    fun readsUnicodeJsonWithoutABom(encoding: String) {
        val body = """{"results":[{"title":"Vögel"}]}""".toByteArray(charset(encoding))
        assertEquals(listOf("Vögel"), search(body.toResponseBody(JSON)).map { it.title })
    }

    @ParameterizedTest
    @ValueSource(strings = [
        "", "[]", "null", """{"results":{}}""", """{"results":[{"title":"Truncated"}""",
        """{"results":[{"title":"Valid"},{"title":"Overflow","durationMinutes":2147483648}]}""",
        """{"results":[{"title":unquoted}]}""",
        """{"results":[{"title":"Invalid number","sizeMb":012}]}""",
    ])
    fun returnsNoResultsForUnexpectedOrUnreadableResponses(body: String) {
        assertEquals(emptyList<AudioEntry>(), search(body))
    }

    @Test
    fun ignoresBodiesOfUnsuccessfulResponses() {
        val entries = search("""{"results":[{"title":"Ignored"}]}""".toResponseBody(JSON), status = 503)
        assertEquals(emptyList<AudioEntry>(), entries)
    }

    private fun search(body: String, inspectRequest: (Request) -> Unit = {}): List<AudioEntry> =
        search(body.toResponseBody(JSON), inspectRequest = inspectRequest)

    private fun search(
        body: ResponseBody,
        status: Int = 200,
        inspectRequest: (Request) -> Unit = {},
    ): List<AudioEntry> = runBlocking {
        val client = OkHttpClient.Builder().addInterceptor { chain ->
            inspectRequest(chain.request())
            Response.Builder()
                .request(chain.request())
                .protocol(Protocol.HTTP_1_1)
                .code(status)
                .message("test response")
                .body(body)
                .build()
        }.build()
        OnlineSearchProxyRepository { client }.search("  Vögel & Natur  ")
    }

    private companion object {
        val JSON = "application/json".toMediaType()
    }
}
