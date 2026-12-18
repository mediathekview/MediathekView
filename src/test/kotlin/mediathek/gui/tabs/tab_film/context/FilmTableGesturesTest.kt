package mediathek.gui.tabs.tab_film.context

import kotlinx.coroutines.*
import kotlinx.coroutines.swing.Swing
import mediathek.config.application.FilterConfiguration
import mediathek.controller.history.FilmHistoryWriter
import mediathek.controller.history.FilmSeenHistoryController
import mediathek.controller.starter.DownloadServices
import mediathek.daten.DatenFilm
import mediathek.daten.abo.AboServices
import mediathek.daten.blacklist.BlacklistServices
import mediathek.gui.messages.history.FilmSeenStateChangedEvent
import mediathek.gui.tabs.tab_film.lifecycle.FilmLifecycleController
import mediathek.gui.tabs.tab_film.table.FilmTableBinding
import mediathek.gui.tabs.tab_film.table.FilmTableButtonClickHandler
import mediathek.tool.models.FilmColumn
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.mockito.Mockito.*
import java.awt.event.ActionEvent
import java.awt.event.MouseEvent
import java.sql.SQLException
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import javax.swing.*
import kotlin.time.Duration.Companion.seconds

internal class FilmTableGesturesTest {
    private fun film(name: String) = DatenFilm().apply {
        title = name
        urlNormalQuality = "https://example.invalid/$name"
    }

    private val first = film("Z")
    private val second = film("A")
    private val shown = mutableListOf<DatenFilm>()
    private val clicks = mutableListOf<DatenFilm>()
    private lateinit var binding: FilmTableBinding
    private lateinit var gestures: FilmTableGestures
    private val table get() = binding.table
    private val column = FilmColumn.PLAY.index
    private val shared = object : AbstractAction() {
        override fun actionPerformed(event: ActionEvent?) {
            clicks.addAll(binding.selectedFilms())
        }
    }

    private fun exercise(block: suspend () -> Unit) = runBlocking {
        withContext(Dispatchers.Swing) {
            binding = FilmTableBinding(JTable())
            try {
                binding.sorting.clear()
                binding.replaceFilms(listOf(first, second))
                table.setRowSelectionInterval(0, 0)
                val host = mock(TableContextMenuHandler.Host::class.java)
                `when`(host.table()).thenReturn(table)
                `when`(host.getCurrentlySelectedFilm()).thenAnswer { binding.selectedFilms().singleOrNull() }
                doAnswer { clicks.addAll(binding.selectedFilms()) }.`when`(host).playSelectedFilm()
                val buttons = FilmTableButtonClickHandler(host, mock(DownloadServices::class.java))
                gestures = FilmTableGestures(
                    table, binding::filmAtViewRow, buttons::isButtonColumn, buttons::handleButtonClick,
                ) { film, target ->
                    object : JPopupMenu() {
                        override fun show(invoker: java.awt.Component, x: Int, y: Int) {
                            shown += film
                        }
                    }.apply {
                        add(JMenuItem("Mark").apply { addActionListener { target()?.let(clicks::add) } })
                        add(JMenu("Nested").apply {
                            add(shared)
                            add(JMenuItem("Program").apply { addActionListener { clicks.addAll(binding.selectedFilms()) } })
                        })
                        FilmAboAndBlacklistContextActions(
                            host, mock(AboServices::class.java), mock(BlacklistServices::class.java),
                            { selected, _ -> clicks += selected }, target,
                        ).addAboMenu(this, film)
                    }
                }
                block()
            } finally {
                binding.sorting.clear()
                binding.dispose()
            }
        }
    }

    @Test
    fun menuDisablesHistoryWhileOverlappingDecisionsAreQueued() = exercise {
        val history = FilmSeenHistoryController.writer
        val host = mock(TableContextMenuHandler.Host::class.java)
        val actions = FilmPrintAndHistoryContextActions(host) { binding.selectedFilms().singleOrNull() }
        fun item() = JPopupMenu().apply {
            actions.setupHistoryContextActions(this, binding.selectedFilms().single())
        }.getComponent(0) as JMenuItem
        val firstGate = CountDownLatch(1)
        val secondGate = CountDownLatch(1)
        val between = CountDownLatch(1)
        try {
            withContext(Dispatchers.IO) { FilmSeenHistoryController.prepareSeenState(listOf(first)) }
            history.submitAudio("block-before") { check(firstGate.await(5, TimeUnit.SECONDS)) }
            item().doClick(0)
            assertFalse(item().isEnabled)
            history.submitAudio("block-between") {
                between.countDown()
                check(secondGate.await(5, TimeUnit.SECONDS))
            }
            history.mark(listOf(first), false)
            firstGate.countDown()
            withContext(Dispatchers.IO) { assertTrue(between.await(5, TimeUnit.SECONDS)) }
            assertTrue(first.isSeenInHistory)
            assertFalse(item().isEnabled)
            secondGate.countDown()
            withContext(Dispatchers.IO) { assertTrue(history.flush()) }
            assertTrue(item().isEnabled)
            assertEquals("Film als gesehen markieren", item().text)
            item().doClick(0)
            withContext(Dispatchers.IO) { assertTrue(history.flush()) }
            assertEquals("Film als ungesehen markieren", item().text)
        } finally {
            firstGate.countDown()
            secondGate.countDown()
            history.mark(listOf(first), false)
            withContext(Dispatchers.IO) { assertTrue(history.flush()) }
        }
    }

    @Test
    fun unrelatedCommitCannotStrandLookupOrDiscardHistoryClick() = exercise {
        val history = FilmSeenHistoryController.writer
        val host = mock(TableContextMenuHandler.Host::class.java)
        val actions = FilmPrintAndHistoryContextActions(host) { binding.selectedFilms().singleOrNull() }
        fun item() = JPopupMenu().apply {
            actions.setupHistoryContextActions(this, binding.selectedFilms().single())
        }.getComponent(0) as JMenuItem
        try {
            history.mark(listOf(first, second), false)
            withContext(Dispatchers.IO) { assertTrue(history.flush()) }
            history.mark(listOf(second), true)
            withContext(Dispatchers.IO) { assertTrue(history.flush()) }
            // Keep Swing occupied until both the lookup and the overtaking write have completed.
            val pending = item()
            assertFalse(pending.isEnabled)
            history.mark(listOf(second), false)
            assertTrue(history.flush())
            yield() // Run the stale callback, which submits a second lookup.
            withContext(Dispatchers.IO) { assertTrue(history.flush()) }
            assertTrue(pending.isEnabled)
            assertEquals("Film als gesehen markieren", pending.text)
            val fresh = item()
            history.mark(listOf(second), true)
            withContext(Dispatchers.IO) { assertTrue(history.flush()) }
            fresh.doClick(0)
            withContext(Dispatchers.IO) { assertTrue(history.flush()) }
            assertTrue(first.isSeenInHistory)
            val stale = item()
            val duplicate = DatenFilm(first)
            history.mark(listOf(duplicate), false)
            withContext(Dispatchers.IO) { assertTrue(history.flush()) }
            val revision = FilmSeenHistoryController.revision
            stale.doClick(0)
            withContext(Dispatchers.IO) { assertTrue(history.flush()) }
            assertEquals(revision, FilmSeenHistoryController.revision)
        } finally {
            history.mark(listOf(first, second), false)
            withContext(Dispatchers.IO) { assertTrue(history.flush()) }
        }
    }

    @Test
    fun staleDisplayedFilmResolvesMenuAfterDuplicateCommitAndReset() = exercise {
        val history = FilmSeenHistoryController.writer
        val host = mock(TableContextMenuHandler.Host::class.java)
        val actions = FilmPrintAndHistoryContextActions(host) { binding.selectedFilms().singleOrNull() }
        val duplicate = DatenFilm(first).apply { sender = "other" }
        try {
            for (reset in listOf(false, true)) {
                if (reset) FilmSeenHistoryController.reset() else history.mark(listOf(duplicate), true)
                withContext(Dispatchers.IO) { assertTrue(history.flush()) }
                assertFalse(history.isPending(first))
                assertEquals(reset, first.isSeenInHistory)
                val popup = JPopupMenu()
                actions.setupHistoryContextActions(popup, binding.selectedFilms().single())
                val item = popup.getComponent(0) as JMenuItem
                assertFalse(item.isEnabled)
                withContext(Dispatchers.IO) { assertTrue(history.flush()) }
                assertTrue(item.isEnabled)
                assertEquals(if (reset) "Film als gesehen markieren" else "Film als ungesehen markieren", item.text)
                assertEquals(!reset, first.isSeenInHistory)
            }
        } finally {
            history.mark(listOf(first), false)
            withContext(Dispatchers.IO) { assertTrue(history.flush()) }
        }
    }

    private fun mouse(id: Int): MouseEvent {
        val cell = table.getCellRect(0, column, true)
        return MouseEvent(table, id, 0, 0, cell.x + 1, cell.y + 1, 1, false, MouseEvent.BUTTON1)
    }

    private fun press() = gestures.press(mouse(MouseEvent.MOUSE_PRESSED))
    private fun release() = gestures.release(mouse(MouseEvent.MOUSE_RELEASED))

    private fun invokeMenu(menu: JPopupMenu) {
        (menu.getComponent(0) as JMenuItem).doClick(0)
        (menu.getComponent(1) as JMenu).getItem(0).doClick(0)
    }

    private fun nextPublication() = CompletableDeferred<Unit>().also { signal ->
        table.model.addTableModelListener { signal.complete(Unit) }
    }

    @Test
    fun validGesturesStillReachTheirFilm() = exercise {
        invokeMenu(checkNotNull(gestures.menuFor(0)))
        press()
        release()
        assertEquals(3, clicks.size)
        clicks.forEach { assertSame(first, it) }
    }

    @Test
    fun sortInvalidatesPopupIncludingSharedActions() = exercise {
        val menu = checkNotNull(gestures.menuFor(0))
        val abo = (menu.getComponent(2) as JMenu).getItem(0)
        val queued = abo.actionListeners.single()
        val nested = menu.getComponent(1) as JMenu
        val play = nested.getItem(0).action
        val program = nested.getItem(1).actionListeners.single()
        val signal = nextPublication()
        binding.sorting.restoreLegacySort(FilmColumn.TITLE.index, false)
        withTimeout(5.seconds) { signal.await() }
        assertSame(second, binding.filmAtViewRow(0))
        table.setRowSelectionInterval(0, 0)
        invokeMenu(menu)
        queued.actionPerformed(ActionEvent(abo, ActionEvent.ACTION_PERFORMED, "queued"))
        play.actionPerformed(ActionEvent(menu, ActionEvent.ACTION_PERFORMED, "play"))
        program.actionPerformed(ActionEvent(menu, ActionEvent.ACTION_PERFORMED, "program"))
        assertTrue(shared.isEnabled)
        assertTrue(clicks.isEmpty())
    }

    @Test
    fun releaseTriggeredPopupRequiresAnUnchangedPressTarget() = exercise {
        fun rightButton(id: Int) = MouseEvent(
            table, id, 0, 0, 2, 2, 1, id == MouseEvent.MOUSE_RELEASED, MouseEvent.BUTTON3,
        )
        gestures.press(rightButton(MouseEvent.MOUSE_PRESSED))
        binding.replaceFilms(listOf(second, first))
        gestures.release(rightButton(MouseEvent.MOUSE_RELEASED))
        assertTrue(shown.isEmpty())
        gestures.press(rightButton(MouseEvent.MOUSE_PRESSED))
        gestures.release(rightButton(MouseEvent.MOUSE_RELEASED))
        assertSame(second, shown.single())
    }

    @Test
    fun committedHistoryReachesReplacementWhileModelWorkerIsBusy() = exercise {
        val started = CompletableDeferred<Unit>()
        val release = CountDownLatch(1)
        val duplicate = film("Z")
        val incoming = object : AbstractList<DatenFilm>() {
            override val size = 1
            override fun get(index: Int): DatenFilm {
                if (!SwingUtilities.isEventDispatchThread()) {
                    started.complete(Unit)
                    check(release.await(5, TimeUnit.SECONDS))
                }
                return duplicate
            }
        }
        coroutineScope {
            val replacing = launch { binding.replaceFilms(incoming) }
            try {
                withTimeout(5.seconds) { started.await() }
                launch(start = CoroutineStart.UNDISPATCHED) {
                    binding.refreshSeenState(FilmSeenStateChangedEvent(true, listOf(first), 8))
                }
            } finally {
                release.countDown()
            }
            replacing.join()
        }
        assertSame(duplicate, binding.filmAtViewRow(0))
        assertTrue(duplicate.isSeenInHistory)
        assertEquals(8, duplicate.seenHistoryAnnotationEpoch)
    }

    @Test
    fun queuedTargetCannotReviveAfterSelectionChangesOrAnotherPopupOnSameFilm() = exercise {
        val menu = checkNotNull(gestures.menuFor(0))
        val queued = (menu.getComponent(0) as JMenuItem).actionListeners.single()
        table.addRowSelectionInterval(1, 1)
        table.setRowSelectionInterval(0, 0)
        val next = checkNotNull(gestures.menuFor(0))
        queued.actionPerformed(ActionEvent(menu, ActionEvent.ACTION_PERFORMED, "queued"))
        invokeMenu(menu)
        assertTrue(clicks.isEmpty())
        invokeMenu(next)
        assertEquals(2, clicks.size)
    }

    @Test
    fun removalBetweenPressAndReleaseCancelsEvenBeforeTheModelChanges() = exercise {
        press()
        binding.removeFilms(listOf(first))
        release()
        assertTrue(clicks.isEmpty())
    }

    @Test
    fun replacementSelectionAndColumnChangesCancelInlinePress() = exercise {
        press()
        binding.replaceFilms(listOf(second, first))
        table.setRowSelectionInterval(0, 0)
        release()
        press()
        table.setRowSelectionInterval(1, 1)
        release()
        table.setRowSelectionInterval(0, 0)
        press()
        table.moveColumn(column, column + 1)
        release()
        assertTrue(clicks.isEmpty())
    }

    @Test
    fun pendingRemovalRejectsMenuAndReleaseBeforeEdtPublication() = exercise {
        val menu = checkNotNull(gestures.menuFor(0))
        val signal = nextPublication()
        binding.removeFilms(listOf(film("Z")))
        invokeMenu(menu)
        assertNull(gestures.menuFor(0))
        press()
        release()
        assertTrue(clicks.isEmpty())
        withTimeout(5.seconds) { signal.await() }
        assertEquals(1, binding.rowCount)
        assertSame(second, binding.filmAtViewRow(0))
    }

    @Test
    fun sameUrlAcrossDifferentInstancesRepaintsWithoutChangingSelectionOrReplayingOldMarks() = exercise {
        val duplicate = film("Z").apply { thema = "Other" }
        binding.replaceFilms(listOf(first, second, duplicate))
        table.setRowSelectionInterval(1, 1)
        val seen = FilmSeenStateChangedEvent(true, listOf(film("Z")), 5)
        binding.refreshSeenState(seen)
        assertTrue(first.isSeenInHistory)
        assertTrue(duplicate.isSeenInHistory)
        assertFalse(second.isSeenInHistory)
        binding.refreshSeenState(FilmSeenStateChangedEvent(false, listOf(first), 6))
        binding.refreshSeenState(seen)
        assertFalse(first.isSeenInHistory)
        assertFalse(duplicate.isSeenInHistory)
        assertSame(second, binding.selectedFilms().single())
    }

    @Test
    fun failedWritesLeaveUnseenTableIntactAndCommittedMarkRemovesOnlyMatchingUrl() = exercise {
        val host = mock(FilmLifecycleController.Host::class.java)
        val filters = mock(FilterConfiguration::class.java)
        `when`(host.tableBinding()).thenReturn(binding)
        `when`(host.filterConfiguration()).thenReturn(filters)
        `when`(filters.isShowUnseenOnly).thenReturn(true)
        val controller = FilmLifecycleController(host)
        val signal = nextPublication()
        var fail = true
        val writer = FilmHistoryWriter({
            if (fail) throw SQLException("forced insert failure")
            setOf(it.single().url)
        }, { false }, { seen, films ->
            controller.handleFilmSeenStateChangedEvent(FilmSeenStateChangedEvent(seen, films, 1))
        })
        try {
            writer.mark(listOf(first), true)
            writer.mark(listOf(second), false)
            assertFalse(withContext(Dispatchers.IO) { writer.flush() })
            verify(host, never()).requestTableReload()
            verify(host, never()).tableBinding()
            assertEquals(2, binding.rowCount)
            fail = false
            press()
            writer.mark(listOf(film("Z")), true)
            withTimeout(5.seconds) { signal.await() }
            release()
            assertTrue(clicks.isEmpty())
            assertEquals(1, binding.rowCount)
            assertSame(second, binding.filmAtViewRow(0))
        } finally {
            // The later successful mark must not hide the rejected deletion.
            assertFalse(withContext(Dispatchers.IO) { writer.finish() })
        }
    }
}
