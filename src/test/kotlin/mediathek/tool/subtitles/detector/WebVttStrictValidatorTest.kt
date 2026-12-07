package mediathek.tool.subtitles.detector

import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.io.TempDir
import java.nio.file.Files
import java.nio.file.Path

internal class WebVttStrictValidatorTest {
    @TempDir
    lateinit var tempDir: Path

    @Test
    fun acceptsValidCueWithMiddleAlignAlias() {
        (val headerPresent, val valid, val cueCount, val errors) = validate(
            """
            WEBVTT

            00:00.000 --> 00:01.000 align:middle position:50% line:90% size:80%
            Hello
            """.trimIndent()
        )

        assertTrue(headerPresent)
        assertTrue(valid)
        assertEquals(1, cueCount)
        assertTrue(errors.isEmpty())
    }

    @Test
    fun rejectsMissingHeader() {
        (val headerPresent, val valid, val cueCount, val errors) = validate(
            """
            00:00.000 --> 00:01.000
            Hello
            """.trimIndent()
        )

        assertFalse(headerPresent)
        assertFalse(valid)
        assertEquals(0, cueCount)
        assertTrue(errors.any { it.contains("WEBVTT header") })
    }

    @Test
    fun rejectsHeaderOnlyFileWhenCueIsRequired() {
        (val headerPresent, val valid, val cueCount, val errors) = validate(
            """
            WEBVTT

            NOTE no cue here
            """.trimIndent()
        )

        assertTrue(headerPresent)
        assertFalse(valid)
        assertEquals(0, cueCount)
        assertTrue(errors.any { it.contains("No cues found") })
    }

    @Test
    fun allowsHeaderOnlyFileWhenCueIsNotRequired() {
        (val headerPresent, val valid, val cueCount, val errors) = validate(
            """
            WEBVTT

            NOTE no cue here
            """.trimIndent(),
            requireAtLeastOneCue = false
        )

        assertTrue(headerPresent)
        assertTrue(valid)
        assertEquals(0, cueCount)
        assertTrue(errors.isEmpty())
    }

    @Test
    fun rejectsUnknownCueSetting() {
        (val valid, val cueCount, val errors) = validate(
            """
            WEBVTT

            00:00.000 --> 00:01.000 unexpected:value
            Hello
            """.trimIndent()
        )

        assertFalse(valid)
        assertEquals(1, cueCount)
        assertTrue(errors.any { it.contains("Unknown cue setting key 'unexpected'") })
    }

    @Test
    fun rejectsCueEndBeforeStart() {
        (val valid, val cueCount, val errors) = validate(
            """
            WEBVTT

            00:02.000 --> 00:01.000
            Hello
            """.trimIndent()
        )

        assertFalse(valid)
        assertEquals(0, cueCount)
        assertTrue(errors.any { it.contains("Cue end must be > start") })
    }

    private fun validate(
        content: String,
        requireAtLeastOneCue: Boolean = true
    ): WebVttStrictValidator.ValidationResult {
        val path = tempDir.resolve("subtitle.vtt")
        Files.writeString(path, content)
        return WebVttStrictValidator.validate(path, requireAtLeastOneCue)
    }
}
