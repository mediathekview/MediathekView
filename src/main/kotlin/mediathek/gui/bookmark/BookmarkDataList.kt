/*
 * Copyright (c) 2025-2026 derreisende77.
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

package mediathek.gui.bookmark

import ca.odell.glazedlists.BasicEventList
import ca.odell.glazedlists.EventList
import mediathek.config.StandardLocations
import mediathek.controller.history.FilmSeenHistoryController
import mediathek.controller.history.SeenFilmUrls
import mediathek.controller.history.SeenHistoryController
import mediathek.daten.DatenFilm
import mediathek.daten.ListeFilme
import mediathek.gui.messages.BookmarkRefreshCompletedEvent
import mediathek.gui.messages.history.FilmSeenStateChangedEvent
import mediathek.gui.messages.history.SeenHistoryChangedEvent
import mediathek.tool.MessageBus
import mediathek.tool.snapshot
import mediathek.tool.withReadLock
import mediathek.tool.withWriteLock
import net.engio.mbassy.listener.Handler
import org.apache.logging.log4j.LogManager
import org.apache.logging.log4j.Logger
import java.nio.ByteBuffer
import java.nio.file.Path
import java.util.concurrent.Executors
import java.time.LocalDate
import java.util.*

/**
 * Stores a full list of bookmarked movies.
 */
class BookmarkDataList(
    private val allFilms: ListeFilme,
) {
    private val bookmarks = BasicEventList<BookmarkData>()
    private val refreshes = Executors.newSingleThreadExecutor(Thread.ofVirtual().factory())

    init {
        MessageBus.messageBus.subscribe(this)
    }

    /**
     * Remove all bookmarks and deassociate film data
     */
    fun clear() {
        bookmarks.withWriteLock {
            forEach { bookmark ->
                bookmark.datenFilm?.let { film -> film.bookmark = null }
            }
            clear()
        }
        saveToFile()
    }

    /**
     * Return data list for Bookmark window
     *
     * @return observable List
     */
    fun getEventList(): EventList<BookmarkData> = bookmarks

    fun removeBookmark(bookmark: BookmarkData) {
        bookmarks.withWriteLock {
            bookmark.datenFilm?.let { film -> film.bookmark = null }
            bookmark.datenFilm = null
            remove(bookmark)
        }
    }

    /**
     * Add given film(s) to List if not yet in list
     * otherwise remove them from list
     * Note: if one of the given films is not bookmarked all are bookmarked
     *
     * @param movies list of movies to be added
     */
    fun checkAndBookmarkMovies(movies: List<DatenFilm>) {
        val addList = ArrayList<DatenFilm>()
        val delList = LinkedHashSet<BookmarkData>()
        var add = false
        for (film in movies) {
            if (!film.isBookmarked) {
                add = true
                addList.add(film)
            } else {
                val bookmark = findBookmarkFromFilm(film)
                if (bookmark != null) {
                    delList.add(bookmark)
                }
            }
        }

        if (add) {
            // Check if history list is known.
            try {
                // A commit between the database read and insertion may already have
                // notified this list. Retry outside the list lock in that case.
                FilmSeenHistoryController().use { history ->
                    do {
                        val revision = FilmSeenHistoryController.revision
                        val seenStates = addList.map { movie -> movie to history.hasBeenSeen(movie) }
                        val added = bookmarks.withWriteLock {
                            if (revision != FilmSeenHistoryController.revision) return@withWriteLock false
                            seenStates.forEach { [movie, seen] ->
                                val bookmarkData = BookmarkData(movie)
                                movie.bookmark = bookmarkData
                                bookmarkData.seen = seen
                                bookmarkData.filmHashCode = movie.sha256
                                bookmarkData.bookmarkAdded = LocalDate.now()
                                bookmarks.add(bookmarkData)
                            }
                            true
                        }
                    } while (!added)
                }
            } catch (ex: Exception) {
                logger.error("history produced error", ex)
            }
        } else {
            movies.forEach { movie -> movie.bookmark = null }
            bookmarks.withWriteLock {
                bookmarks.removeAll(delList)
            }
        }
    }

    /**
     * Load Bookmarklist from backup medium
     */
    fun loadFromFile() {
        val filePath = StandardLocations.getBookmarkFilePath()

        try {
            val bookmarkList = BookmarkJsonStore.read(filePath)
            bookmarks.withWriteLock {
                addAll(bookmarkList)
            }
            bookmarkList.clear()
        } catch (e: Exception) {
            logger.error("Could not read bookmarks from file {}, error {} => file ignored", filePath.toString(), e.message)
        }
    }

    fun saveToFile() {
        val _ = saveToFile(StandardLocations.getBookmarkFilePath())
    }

    @Synchronized
    private fun saveToFile(filePath: Path): Boolean {
        return try {
            BookmarkJsonStore.write(filePath, bookmarks.snapshot())
            logger.trace("Bookmarks written")
            true
        } catch (e: Exception) {
            logger.error("Could not save bookmarks to {}", filePath, e)
            false
        }
    }

    @Synchronized
    fun refreshFromCurrentFilmList() {
        if (!refreshes.isShutdown) refresh()
    }

    @Synchronized
    private fun refresh() {
        try {
            val _ = updateBookMarksFromFilmList(SeenHistoryController::matchSeenFilmUrlsFromSharedStore)
        } finally {
            MessageBus.messageBus.publishAsync(BookmarkRefreshCompletedEvent())
        }
    }

    fun refreshFromCurrentFilmListAsync(): Boolean = synchronized(refreshes) {
        if (refreshes.isShutdown) return false
        refreshes.execute(::refresh)
        true
    }

    internal fun stopRefreshes() {
        synchronized(refreshes) { refreshes.shutdown() }
    }

    // Called off the EDT, after the last history commit. Never hold the list
    // monitor while waiting for an accepted refresh to acquire it.
    internal fun finishAndSave(
        filePath: Path = StandardLocations.getBookmarkFilePath(),
        matchSeen: (SeenFilmUrls) -> Boolean = SeenHistoryController::matchSeenFilmUrlsFromSharedStore,
    ): Boolean {
        stopRefreshes()
        refreshes.close()
        return synchronized(this) {
            val reconciled = try {
                updateBookMarksFromFilmList(matchSeen)
            } catch (ex: Exception) {
                logger.error("Could not reconcile bookmarks with seen history", ex)
                false
            }
            // Preserve independent bookmark edits even if the history lookup failed.
            saveToFile(filePath) && reconciled
        }
    }

    /**
     * Updates the seen state
     *
     * @param seen True if movies are seen
     * @param list List of movies
     */
    fun updateSeen(seen: Boolean, list: List<DatenFilm>) {
        val keys = list.mapTo(hashSetOf()) { it.storedNormalQualityUrl }
        val urls by lazy { list.mapTo(hashSetOf()) { it.urlNormalQuality } }
        val hashes by lazy { list.mapTo(hashSetOf()) { it.sha256 } }
        bookmarks.withWriteLock {
            list.forEach { it.bookmark?.seen = seen }
            for (bookmark in bookmarks) {
                val film = bookmark.datenFilm
                val matches = when {
                    film != null -> film.storedNormalQualityUrl in keys
                    bookmark.filmHashCode != null -> bookmark.filmHashCode in hashes
                    else -> bookmark.url in urls
                }
                if (matches) bookmark.seen = seen
            }
        }
    }

    @Handler
    private fun handleHistoryReset(@Suppress("UNUSED_PARAMETER") event: SeenHistoryChangedEvent) {
        bookmarks.withWriteLock {
            forEach { it.seen = false }
        }
    }


    @Handler
    private fun handleFilmSeenStateChanged(event: FilmSeenStateChangedEvent) {
        updateSeen(event.seen, event.films)
    }

    /**
     * Find Bookmark from film object.
     * @param film the film object
     * @return the associated bookmark or null.
     */
    private fun findBookmarkFromFilm(film: DatenFilm): BookmarkData? {
        bookmarks.withReadLock {
            for (bookmark in bookmarks) {
                val bookmarkFilm = bookmark.datenFilm
                if (bookmarkFilm != null && bookmarkFilm == film) {
                    return bookmark
                }
            }
        }
        return null
    }

    /**
     * Updates the stored bookmark data reference with actual film list
     * and links the entries
     * Executed in background
     */
    private fun updateBookMarksFromFilmList(matchSeen: (SeenFilmUrls) -> Boolean): Boolean {
        val bookmarkSnapshot = bookmarks.withReadLock {
            if (isEmpty()) {
                return true
            }
            ArrayList(bookmarks)
        }

        val filmSnapshot: List<DatenFilm> =
            synchronized(allFilms) {
                ArrayList(allFilms)
            }
        val requestedHashes = bookmarkSnapshot
            .asSequence()
            .mapNotNull { bookmark -> bookmark.filmHashCode }
            .toSet()
        val requestedUrls = bookmarkSnapshot
            .asSequence()
            .filter { bookmark -> bookmark.filmHashCode == null }
            .mapNotNull { bookmark -> bookmark.url?.lowercase(Locale.ROOT) }
            .toSet()
        val filmsByHash = createFilmHashIndex(filmSnapshot, requestedHashes)
        val filmsByUrl = createFilmUrlIndex(filmSnapshot, requestedUrls)

        val matches = (filmsByHash.values + filmsByUrl.values).distinctBy { it.storedNormalQualityUrl }

        // Legacy URL bookmarks can outlive their catalog entry and still need maintenance updates.
        val detachedUrls = bookmarkSnapshot.mapNotNull { bookmark ->
            bookmark.url?.takeIf { it.isNotBlank() && it.lowercase(Locale.ROOT) !in filmsByUrl }
        }
        val hasKeys = matches.isNotEmpty() || detachedUrls.isNotEmpty()

        // Hash-only bookmarks may have missed URL-based events before association.
        // Query outside the list lock and retry if a commit overtook the read.
        do {
            val revision = FilmSeenHistoryController.revision
            val seen = if (hasKeys) SeenFilmUrls(matches, detachedUrls).takeIf(matchSeen) else null
            val applied = bookmarks.withWriteLock {
                if (revision != FilmSeenHistoryController.revision) return@withWriteLock false
                for (bookmark in bookmarkSnapshot) {
                    if (bookmark !in bookmarks) continue
                    val hash = bookmark.filmHashCode
                    val film = if (hash != null) {
                        filmsByHash[hash]
                    } else {
                        val url = bookmark.url
                        if (url == null) {
                            logger.warn("Stored bookmark is invalid, url is null")
                            continue
                        }
                        filmsByUrl[url.lowercase(Locale.ROOT)]
                    }
                    assignData(bookmark, film)
                    if (film != null) {
                        if (hash == null) bookmark.filmHashCode = film.sha256
                    }
                    val url = film?.urlNormalQuality ?: bookmark.url
                    if (seen != null && !url.isNullOrBlank()) bookmark.seen = seen.isSeen(url)
                }
                true
            }
            if (applied) return !hasKeys || seen != null
        } while (true)
    }

    private fun assignData(bookmark: BookmarkData, film: DatenFilm?) {
        bookmark.datenFilm = film
        if (film != null) {
            film.bookmark = bookmark // Link backwards
        }
    }

    private fun createFilmHashIndex(films: List<DatenFilm>, targetHashes: Set<String>): Map<String, DatenFilm> {
        val hex = HexFormat.of()
        val unmatchedHashes = HashMap<ByteBuffer, String>(targetHashes.size)
        for (hash in targetHashes) {
            // The persisted hex string was compared case-sensitively.
            if (hash.length == 64 && hash.all { it in '0'..'9' || it in 'a'..'f' }) {
                unmatchedHashes[ByteBuffer.wrap(hex.parseHex(hash))] = hash
            }
        }
        if (unmatchedHashes.isEmpty()) {
            return emptyMap()
        }

        val hash = DatenFilm.BookmarkHash()
        val filmsByHash = HashMap<String, DatenFilm>(unmatchedHashes.size)
        for (film in films) {
            val matchedHash = unmatchedHashes.remove(hash.lookupKey(film)) ?: continue
            filmsByHash[matchedHash] = film
            if (unmatchedHashes.isEmpty()) {
                break
            }
        }
        return filmsByHash
    }

    private fun createFilmUrlIndex(films: List<DatenFilm>, targetUrls: Set<String>): Map<String, DatenFilm> {
        if (targetUrls.isEmpty()) {
            return emptyMap()
        }

        val unmatchedUrls = HashSet(targetUrls)
        val filmsByUrl = HashMap<String, DatenFilm>(targetUrls.size)
        for (film in films) {
            val normalizedUrl = film.urlNormalQuality.lowercase(Locale.ROOT)
            if (normalizedUrl in unmatchedUrls) {
                filmsByUrl.putIfAbsent(normalizedUrl, film)
                unmatchedUrls.remove(normalizedUrl)
                if (unmatchedUrls.isEmpty()) {
                    break
                }
            }
        }
        return filmsByUrl
    }

    private companion object {
        val logger: Logger = LogManager.getLogger()
    }
}
