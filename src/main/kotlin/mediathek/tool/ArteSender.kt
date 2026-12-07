package mediathek.tool

import java.util.Locale

internal object ArteSender {
    private val supportedLocales = setOf("de", "en", "es", "fr", "it", "pl")
    private val localizedSender = Regex("arte\\.([a-z]{2})")
    private val localizedSenderIgnoringCase = Regex(localizedSender.pattern, RegexOption.IGNORE_CASE)

    fun isBaseName(sender: String): Boolean = sender.equals("arte", ignoreCase = true)

    fun matches(sender: String): Boolean =
        isBaseName(sender) || localizedSenderIgnoringCase.matches(sender)

    fun matchesSupported(sender: String): Boolean =
        isBaseName(sender) || localizedSenderIgnoringCase.matchEntire(sender)?.groupValues?.get(1)?.let { locale ->
            supportedLocales.any { it.equals(locale, ignoreCase = true) }
        } == true

    fun localeCode(sender: String): String? =
        localizedSender.matchEntire(sender.lowercase(Locale.ROOT))?.groupValues?.get(1)

    fun supportedLocaleCode(sender: String): String? =
        localeCode(sender)?.takeIf(supportedLocales::contains)
}
