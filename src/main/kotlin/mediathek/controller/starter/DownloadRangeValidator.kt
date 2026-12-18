package mediathek.controller.starter

import okhttp3.Response
import java.io.IOException

/** Prevents appending bytes from a different entity or an unexpected range. */
internal class DownloadRangeValidator {
    var expectedLength: Long? = null
        private set

    fun expectLength(length: Long) {
        if (length < 0) return
        if (expectedLength != null && expectedLength != length) throw IOException("Download length changed")
        expectedLength = length
    }

    private var etag: String? = null

    fun rememberEntity(response: Response) {
        val currentEtag = response.header("ETag") ?: return
        val previousEtag = etag
        if (previousEtag != null && previousEtag != currentEtag) {
            throw IOException("Download entity changed during transfer")
        }
        etag = currentEtag
    }

    fun rememberUnsatisfiedRange(response: Response) {
        val header = response.header("Content-Range") ?: return
        val length = UNSATISFIED_RANGE.matchEntire(header)?.groupValues?.get(1)?.toLongOrNull()
            ?: throw IOException("Invalid unsatisfied Content-Range")
        expectLength(length)
        rememberEntity(response)
    }

    fun validate(
        response: Response,
        start: Long,
        end: Long? = null,
        total: Long? = null,
    ) {
        if (start > 0 || end != null || response.code == 206) {
            if (response.code != 206) throw IOException("Server ignored download byte range")
            val match = CONTENT_RANGE.matchEntire(response.header("Content-Range").orEmpty())
                ?: throw IOException("Missing or invalid Content-Range")
            val actualStart = match.groupValues[1].toLongOrNull()
            val actualEnd = match.groupValues[2].toLongOrNull()
            val actualTotal = match.groupValues[3].toLongOrNull()
            if (actualStart != start || actualEnd == null || actualEnd < start ||
                (end != null && actualEnd != end) || (total != null && actualTotal != total)
            ) {
                throw IOException("Unexpected download byte range: ${response.header("Content-Range")}")
            }
            if (end == null) {
                if (actualTotal != null) expectLength(actualTotal)
                val length = expectedLength ?: throw IOException("Unknown total for partial response")
                if (actualEnd != length - 1) throw IOException("Incomplete download range")
            }
        } else {
            expectLength(response.body.contentLength())
        }
        rememberEntity(response)
    }

    private companion object {
        val UNSATISFIED_RANGE = Regex("bytes +[*]/([0-9]+)", RegexOption.IGNORE_CASE)
        val CONTENT_RANGE = Regex("bytes (\\d+)-(\\d+)/(\\d+|\\*)")
    }
}
