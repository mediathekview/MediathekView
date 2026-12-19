package mediathek.gui.tabs.tab_film.table

import kotlinx.coroutines.CoroutineStart
import kotlinx.coroutines.async
import kotlinx.coroutines.runBlocking
import mediathek.config.application.ApplicationConfiguration
import mediathek.controller.history.FilmSeenHistoryController
import mediathek.daten.DatenFilm
import mediathek.filmlisten.FilmCatalog
import mediathek.gui.messages.history.FilmSeenStateChangedEvent
import mediathek.gui.tabs.tab_film.filter.FilmFilterController
import mediathek.gui.tabs.tab_film.helpers.FilmQueryEngine
import mediathek.gui.tabs.tab_film.search.SearchControlFieldMode
import mediathek.gui.tabs.tab_film.search.SearchFieldData
import org.junit.jupiter.api.Assertions.assertEquals
import org.junit.jupiter.api.Assertions.assertTrue
import org.junit.jupiter.api.Test
import java.awt.Component
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger
import javax.swing.JPanel
import javax.swing.JTable
import javax.swing.SwingUtilities
import mediathek.swing.SwingDispatch

internal class FilmTableReloaderTest {
    @Test
    fun onlyNewestOverlappingQueryIsAppliedAndTableStaysEnabled() {
        val binding = RecordingBinding()
        val completed = CountDownLatch(1)
        val firstStarted = CountDownLatch(1)
        val queryNumber = AtomicInteger()
        val firstFilm = film("first")
        val secondFilm = film("second")
        val host = TestHost(binding, completed = completed::countDown)
        val reloader = FilmTableReloader(host) {
            when (queryNumber.incrementAndGet()) {
                1 -> FilmQueryEngine {
                    firstStarted.countDown()
                    Thread.sleep(150)
                    listOf(firstFilm)
                }

                else -> FilmQueryEngine { listOf(secondFilm) }
            }
        }

        try {
            reloader.loadTable()
            assertTrue(firstStarted.await(5, TimeUnit.SECONDS))
            reloader.loadTable()
            assertTrue(completed.await(5, TimeUnit.SECONDS))

            assertEquals(listOf(listOf(secondFilm)), binding.replacements)
            assertTrue(binding.table.isEnabled)
        } finally {
            reloader.dispose()
        }
    }

    @Test
    fun debouncedReloadRetainsPendingBlacklistRebuild() {
        val binding = RecordingBinding()
        val completed = CountDownLatch(1)
        val blacklistApplications = AtomicInteger()
        val queryExecutions = AtomicInteger()
        val host = TestHost(binding, completed::countDown, blacklistApplications::incrementAndGet)
        val reloader = FilmTableReloader(host) {
            FilmQueryEngine {
                queryExecutions.incrementAndGet()
                emptyList()
            }
        }

        try {
            val swingThreadBlocked = CountDownLatch(1)
            val releaseSwingThread = CountDownLatch(1)
            SwingUtilities.invokeLater {
                swingThreadBlocked.countDown()
                releaseSwingThread.await(5, TimeUnit.SECONDS)
            }

            assertTrue(swingThreadBlocked.await(5, TimeUnit.SECONDS))
            try {
                reloader.requestZeitraumReload()
                reloader.requestTableReload()
            } finally {
                releaseSwingThread.countDown()
            }

            assertTrue(completed.await(5, TimeUnit.SECONDS))
            assertEquals(1, blacklistApplications.get())
            assertEquals(1, queryExecutions.get())
        } finally {
            reloader.dispose()
        }
    }

    @Test
    fun historyChangeDuringQueryDiscardsStaleResultBeforePublishingToRealTable() {
        lateinit var binding: FilmTableBinding
        val published = mutableListOf<String?>()
        SwingDispatch.runAndWait {
            binding = FilmTableBinding(JTable())
            binding.table.model.addTableModelListener { published += binding.filmAtViewRow(0)?.title }
        }
        val started = CountDownLatch(1)
        val release = CountDownLatch(1)
        val completed = CountDownLatch(1)
        val queries = AtomicInteger()
        val host = TestHost(binding, completed::countDown)
        val reloader = FilmTableReloader(host) {
            FilmQueryEngine {
                if (queries.incrementAndGet() == 1) {
                    started.countDown()
                    check(release.await(5, TimeUnit.SECONDS))
                    listOf(film("obsolete"))
                } else listOf(film("current"))
            }
        }
        try {
            SwingDispatch.runAndWait { reloader.loadTable() }
            assertTrue(started.await(5, TimeUnit.SECONDS))
            FilmSeenHistoryController.invalidateSharedSeenState()
            release.countDown()
            assertTrue(completed.await(5, TimeUnit.SECONDS))
            assertEquals(listOf("current"), published)
            assertEquals(2, queries.get())
        } finally {
            release.countDown()
            SwingDispatch.runAndWait {
                reloader.dispose()
                binding.dispose()
            }
        }
    }

    @Test
    fun historyChangeDuringPreparationRetriesWithoutPublishingStaleRows() {
        lateinit var binding: FilmTableBinding
        val published = mutableListOf<String?>()
        SwingDispatch.runAndWait {
            binding = FilmTableBinding(JTable())
        }
        // Seed a selection so preparation must inspect the candidate rows even without sorting.
        runBlocking { binding.replaceFilms(listOf(film("initial"))) }
        val started = CountDownLatch(1)
        val release = CountDownLatch(1)
        val completed = CountDownLatch(1)
        val attempts = AtomicInteger()
        val obsolete = object : AbstractList<DatenFilm>() {
            override val size = 2
            override fun get(index: Int): DatenFilm {
                started.countDown()
                check(release.await(5, TimeUnit.SECONDS))
                return film("stale-$index")
            }
        }
        val host = TestHost(binding, completed::countDown)
        val reloader = FilmTableReloader(host) {
            FilmQueryEngine {
                if (attempts.incrementAndGet() == 1) obsolete else listOf(film("current"))
            }
        }
        try {
            SwingDispatch.runAndWait {
                binding.table.model.addTableModelListener {
                    if (binding.rowCount > 0) published += binding.filmAtViewRow(0)?.title
                }
                reloader.loadTable()
            }
            assertTrue(started.await(5, TimeUnit.SECONDS))
            FilmSeenHistoryController.invalidateSharedSeenState()
            release.countDown()
            assertTrue(completed.await(5, TimeUnit.SECONDS))
            assertEquals(2, attempts.get())
            assertEquals(listOf("current"), published)
        } finally {
            release.countDown()
            SwingDispatch.runAndWait {
                reloader.dispose()
                binding.dispose()
            }
        }
    }

    @Test
    fun shutdownDrainsSupersededBlockingQueryAfterDisposalWithoutPublishingRows() = runBlocking {
        lateinit var binding: FilmTableBinding
        SwingDispatch.runAndWait { binding = FilmTableBinding(JTable()) }
        val started = CountDownLatch(1)
        val release = CountDownLatch(1)
        val completed = AtomicInteger()
        val candidate = film("late")
        val reloader = FilmTableReloader(TestHost(binding, { completed.incrementAndGet() })) {
            FilmQueryEngine {
                started.countDown()
                check(release.await(5, TimeUnit.SECONDS))
                FilmSeenHistoryController.prepareSeenState(listOf(candidate))
                listOf(candidate)
            }
        }
        try {
            SwingDispatch.runAndWait { reloader.loadTable() }
            // Wait on the test thread while the background operation is paused.
            @Suppress("BlockingMethodInNonBlockingContext")
            assertTrue(started.await(5, TimeUnit.SECONDS))
            SwingDispatch.runAndWait {
                reloader.loadTable()
                reloader.dispose()
                binding.dispose()
            }
            val drain = async(start = CoroutineStart.UNDISPATCHED) { FilmTableReloader.awaitDisposedQueries() }
            assertTrue(!drain.isCompleted)
            release.countDown()
            drain.await()
            assertEquals(FilmSeenHistoryController.revision, candidate.seenHistoryAnnotationEpoch)
            assertEquals(0, completed.get())
            SwingDispatch.runAndWait { assertEquals(0, binding.rowCount) }
        } finally {
            release.countDown()
            SwingDispatch.runAndWait {
                reloader.dispose()
                binding.dispose()
            }
        }
    }

    private class TestHost(
        private val binding: FilmTableModelBinding,
        private val completed: () -> Unit,
        private val applyBlacklistAction: () -> Unit = {},
    ) : FilmTableReloader.Host {
        private val catalog = FilmCatalog()
        private val filterController = FilmFilterController(
            ApplicationConfiguration.getInstance().createFilterConfiguration(),
        )

        override fun tableBinding(): FilmTableModelBinding = binding
        override fun filmCatalog(): FilmCatalog = catalog
        override fun owner(): Component = JPanel()
        override fun searchFieldData(): SearchFieldData = SearchFieldData("", SearchControlFieldMode.THEMA_TITEL)
        override fun filterController(): FilmFilterController = filterController
        override fun applyBlacklist() = applyBlacklistAction()
        override fun setSelectionUpdatesSuspended(suspended: Boolean) = Unit
        override fun updateFilmData() = Unit
        override fun onReloadCompleted(fromSearchField: Boolean) = completed()
    }

    private class RecordingBinding : FilmTableModelBinding {
        override val table = JTable()
        val replacements = mutableListOf<List<DatenFilm>>()
        override val rowCount: Int get() = replacements.lastOrNull()?.size ?: 0
        override fun filmAtViewRow(viewRow: Int): DatenFilm? = replacements.lastOrNull()?.getOrNull(viewRow)
        override fun selectedFilms(): List<DatenFilm> = emptyList()
        override suspend fun replaceFilms(films: Collection<DatenFilm>, historyRevision: Int?) {
            replacements += films.toList()
        }

        override fun removeFilms(films: Collection<DatenFilm>): Boolean = false
        override suspend fun refreshSeenState(event: FilmSeenStateChangedEvent) = Unit
        override fun dispose() = Unit
    }

    private fun film(title: String) = DatenFilm().apply {
        this.title = title
        urlNormalQuality = "https://example.invalid/$title.mp4"
    }
}
