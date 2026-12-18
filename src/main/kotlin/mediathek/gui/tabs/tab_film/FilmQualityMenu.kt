package mediathek.gui.tabs.tab_film

import mediathek.daten.DatenFilm
import mediathek.daten.FilmResolution
import okhttp3.HttpUrl
import okhttp3.HttpUrl.Companion.toHttpUrl
import javax.swing.JMenu
import javax.swing.JMenuItem

internal fun JMenu.addFilmQualities(film: DatenFilm, download: (HttpUrl, DatenFilm) -> Unit) {
    val normal = film.urlNormalQuality.toHttpUrl()
    val high = film.getUrlFuerAufloesung(FilmResolution.Enum.HIGH_QUALITY).toHttpUrl()
    val low = film.getUrlFuerAufloesung(FilmResolution.Enum.LOW).toHttpUrl()

    fun quality(label: String, url: HttpUrl) {
        add(JMenuItem(label).apply { addActionListener { download(url, film) } })
    }

    if (film.isHighQuality) quality("in bester Qualität", high)
    quality("in normaler Qualität", normal)
    if (low !== normal) quality("in niedriger Qualität", low)
}
