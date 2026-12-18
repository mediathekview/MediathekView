package mediathek.gui.bookmark

import mediathek.controller.history.SeenHistoryController
import mediathek.controller.starter.DownloadStartActions
import mediathek.daten.ListeFilme
import mediathek.filmlisten.FilmListLoadCoordinator
import mediathek.filmlisten.FilmListLoadListener
import mediathek.filmlisten.FilmListLoadProgress
import org.apache.logging.log4j.LogManager

class BookmarkServices(allFilms: ListeFilme) {
    val list: BookmarkDataList = BookmarkDataList(allFilms)

    private var loader: FilmListLoadCoordinator? = null
    private val refreshListener = object : FilmListLoadListener {
        override fun loadFinished(@Suppress("UNUSED_PARAMETER") progress: FilmListLoadProgress) {
            val _ = list.refreshFromCurrentFilmListAsync()
        }
    }

    @Synchronized
    internal fun observeFilmList(source: FilmListLoadCoordinator) {
        stopObserving()
        loader = source
        source.addLoadListener(refreshListener)
    }

    @Synchronized
    internal fun stopObserving() {
        loader?.removeLoadListener(refreshListener)
        loader = null
    }

    internal fun finishAndSave(): Boolean {
        list.stopRefreshes()
        stopObserving()
        return list.finishAndSave()
    }

    fun loadFromFile() {
        list.loadFromFile()
    }

    fun saveToFile() {
        list.saveToFile()
    }
}

// GUI and CLI must snapshot bookmarks after the last mutation, including maintenance.
// Keep attempting the remaining steps when one fails.
internal fun finishHistoryAndBookmarks(
    saveBookmarks: () -> Boolean,
    drainHistory: () -> Boolean = DownloadStartActions::finishSeenHistory,
    maintenance: () -> Boolean = { SeenHistoryController().use { it.performMaintenance() } },
): Boolean {
    fun attempt(description: String, action: () -> Boolean): Boolean = try {
        action()
    } catch (ex: Exception) {
        LogManager.getLogger(BookmarkServices::class.java).error(description, ex)
        false
    }

    val drained = attempt("Could not finish seen history", drainHistory)
    val maintained = attempt("Could not maintain seen history", maintenance)
    val saved = attempt("Could not save bookmarks", saveBookmarks)
    return drained && maintained && saved
}
