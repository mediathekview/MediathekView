package mediathek.gui.tabs.tab_film.table

import java.util.UUID
import javax.swing.JTable
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.swing.Swing
import kotlinx.coroutines.withContext
import mediathek.daten.DatenFilm

internal fun withSelectedFilm(test: suspend (DatenFilm) -> Unit) = runBlocking {
    val binding = withContext(Dispatchers.Swing) { FilmTableBinding(JTable()) }
    try {
        val film = DatenFilm().apply { urlNormalQuality = "https://example.invalid/${UUID.randomUUID()}" }
        binding.replaceFilms(listOf(film))
        val selected = withContext(Dispatchers.Swing) { binding.selectedFilms().single() }
        test(selected)
    } finally {
        binding.dispose()
    }
}
