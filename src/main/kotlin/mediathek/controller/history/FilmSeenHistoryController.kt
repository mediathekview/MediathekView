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

package mediathek.controller.history

import mediathek.daten.DatenFilm
import mediathek.gui.messages.history.FilmSeenStateChangedEvent
import mediathek.tool.MessageBus
import java.util.concurrent.atomic.AtomicInteger

class FilmSeenHistoryController : AutoCloseable {
    private val controller = SeenHistoryController()

    fun hasBeenSeen(film: DatenFilm): Boolean =
        controller.hasBeenSeen(SeenHistorySource.FILM, film.urlNormalQuality)

    override fun close() {
        controller.close()
    }

    companion object {
        internal val writer = FilmHistoryWriter(
            inserted = { entries -> SeenHistoryController().use { it.markFilmsSeen(entries) } },
            delete = { urls -> SeenHistoryController().use { it.markUnseen(SeenHistorySource.FILM, urls) } },
            publish = { seen, films ->
                val event = FilmSeenStateChangedEvent(seen, films, revision)
                applyCommittedState(seen, films, event.revision)
                // Publish in commit order. The film tab itself posts to Swing.
                MessageBus.messageBus.publish(event)
            },
        )

        fun markSeen(film: DatenFilm) = writer.mark(listOf(film), true)

        fun reset() = writer.reset { SeenHistoryController().use { it.removeAll() } }

        private val annotationEpoch = AtomicInteger(1)

        internal val revision: Int get() = annotationEpoch.get()

        // Serialize annotation writes with manual actions so an old query cannot overwrite a commit.
        @Synchronized
        fun prepareSeenState(films: Collection<DatenFilm>) {
            if (films.isEmpty()) {
                return
            }

            val currentEpoch = annotationEpoch.get()
            if (films.all { film -> film.seenHistoryAnnotationEpoch == currentEpoch }) {
                return
            }

            val seenUrls = SeenFilmUrls(films)
            if (!SeenHistoryController.matchSeenFilmUrlsFromSharedStore(seenUrls)) {
                return
            }
            films.parallelStream().forEach { film ->
                film.isSeenInHistory = seenUrls.isSeen(film.urlNormalQuality)
                film.seenHistoryAnnotationEpoch = currentEpoch
            }
        }

        fun invalidateSharedSeenState() {
            annotationEpoch.incrementAndGet()
        }

        @Synchronized
        internal fun applyCommittedState(seen: Boolean, films: Collection<DatenFilm>, revision: Int) {
            films.forEach { film ->
                if (film.seenHistoryAnnotationEpoch <= revision) {
                    film.isSeenInHistory = seen
                    film.seenHistoryAnnotationEpoch = revision
                }
            }
        }
    }
}
