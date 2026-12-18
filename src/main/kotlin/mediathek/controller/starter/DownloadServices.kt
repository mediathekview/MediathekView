package mediathek.controller.starter

import kotlinx.coroutines.*
import mediathek.swing.swingCoroutineScope
import mediathek.config.CommandLineOptions
import mediathek.config.Konstanten
import mediathek.config.application.ApplicationConfiguration
import mediathek.daten.*
import mediathek.daten.abo.AboServices
import mediathek.daten.blacklist.BlacklistServices
import mediathek.filmlisten.FilmCatalog
import mediathek.gui.messages.ButtonStartEvent
import mediathek.gui.messages.DownloadListChangedEvent
import mediathek.gui.messages.DownloadQueueRankChangedEvent
import mediathek.gui.messages.StartEvent
import mediathek.mainwindow.MainWindowHandle
import mediathek.tool.MessageBus
import mediathek.tool.ReplacementRules
import mediathek.tool.datum.DateUtil
import mediathek.tool.notification.NotificationPublisher
import org.apache.logging.log4j.LogManager
import java.time.LocalDate
import java.util.*
import java.util.concurrent.CompletableFuture
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.TimeUnit
import javax.swing.JFrame
import kotlin.time.Duration
import kotlin.time.Duration.Companion.seconds

data class DownloadProgressSnapshot(
    val bandwidthText: String,
    val activeBytes: Long,
    val totalBytes: Long,
)

internal class DownloadRunSelection(val download: DatenDownload, val run: DownloadRunState)

internal enum class StartResult { STARTED, WAITING_FOR_ACTIVE, EMPTY }

internal class DownloadStartRequest(val download: DatenDownload) {
    private val generation = download.runtime.generation
    val previous = download.runtime.runState
    val subscriptionUrl = download.historyUrl.takeIf { previous != null && download.isFromAbo }
    private val deferred = download.isDeferred
    private val eligible = previous == null || previous.isAtLeastFinished

    fun current() = eligible && download.runtime.generation == generation && download.runtime.runState === previous &&
        (previous == null || previous.isAtLeastFinished && !previous.stoppen) &&
        download.isDeferred == deferred &&
        subscriptionUrl == download.historyUrl.takeIf { previous != null && download.isFromAbo }
}

class DownloadServices(
    private val filmCatalog: FilmCatalog,
    private val programSets: ProgramSetRepository,
    private val abos: AboServices,
    private val blacklist: BlacklistServices,
    internal val replacementRules: ReplacementRules,
    notificationPublisher: NotificationPublisher,
    private val showMissingAboProgramSet: (JFrame?) -> Unit,
) {
    private val queue: LinkedList<DatenDownload> = LinkedList()
    private val buttonQueue: LinkedList<DatenDownload> = LinkedList()
    private val info: DownloadInfos = DownloadInfos(::unfinishedDownloads)
    private val starter: DownloadStartCoordinator =
        DownloadStartCoordinator(this, abos::historyController, notificationPublisher)

    fun refreshAboDownloads() {
        synchronized(queue) {
            // fehlerhafte und nicht gestartete löschen, wird nicht gemeldet ob was gefunden wurde
            val iterator = queue.iterator()
            while (iterator.hasNext()) {
                val download = iterator.next()
                if (download.isInterrupted) {
                    // guter Rat teuer was da besser wäre??
                    download.setGroesseFromFilm() // bei den Abgebrochenen wird die tatsächliche Dateigröße angezeigt
                    continue
                }
                if (!download.isFromAbo) {
                    continue
                }
                when (download.runtime.runState?.status) {
                    null -> iterator.remove() // noch nicht gestartet
                    StartStatus.ERROR -> DownloadLifecycleActions.reset(download) // fehlerhafte
                    else -> Unit
                }
            }

            queue.forEach { download ->
                DownloadLifecycleActions.clearDeferred(download)
            }
        }
    }

    fun reconnectFilms() {
        logger.info("Filme in Downloads eintragen")
        synchronized(queue) {
            val films = filmCatalog.allFilms
            queue.filter { download -> download.film == null }
                .forEach { download ->
                    films.getFilmByAnyUrl(download.downloadUrl)?.let { film ->
                        DownloadStartActions.reconnect(download, film)
                    }
                    download.setGroesse("")
                }
        }
    }

    fun cleanupFinishedDownloads() {
        var found = false
        synchronized(queue) {
            val iterator = queue.iterator()
            while (iterator.hasNext()) {
                val download = iterator.next()
                when (download.runtime.runState?.status) {
                    StartStatus.FINISHED -> {
                        // alles was fertig/fehlerhaft ist, kommt beim putzen weg
                        iterator.remove()
                        found = true
                    }

                    StartStatus.ERROR -> {
                        // fehlerhafte werden zurückgesetzt
                        DownloadLifecycleActions.reset(download)
                        found = true
                    }

                    else -> Unit
                }
            }
        }
        if (found) {
            MessageBus.messageBus.publishAsync(DownloadListChangedEvent())
        }
    }

    fun cleanupFinishedDownload(download: DatenDownload) {
        var found = false
        synchronized(queue) {
            when (download.runtime.runState?.status) {
                StartStatus.FINISHED -> {
                    // alles was fertig/fehlerhaft ist, kommt beim putzen weg
                    queue.remove(download)
                    found = true
                }

                StartStatus.ERROR -> {
                    // fehlerhafte werden zurückgesetzt
                    DownloadLifecycleActions.reset(download)
                    found = true
                }

                else -> Unit
            }
        }
        if (found) {
            MessageBus.messageBus.publishAsync(DownloadListChangedEvent())
        }
    }

    // Capture before any modal confirmation. The scheduler may replace the
    // observed run while Swing is processing the dialog's nested event loop.
    internal fun cancelCaptured(
        selections: Collection<DownloadRunSelection>,
        waitingOnly: Boolean = false,
    ): List<DatenDownload> {
        val cancelled = synchronized(queue) {
            selections.mapNotNull { selection ->
                selection.download.takeIf { cancelRun(it, selection.run, waitingOnly) }
            }
        }
        if (cancelled.isNotEmpty()) MessageBus.messageBus.publishAsync(StartEvent())
        return cancelled
    }

    private fun cancelRun(download: DatenDownload, run: DownloadRunState, waitingOnly: Boolean): Boolean =
        synchronized(run) {
            download in queue && (!waitingOnly || run.status == StartStatus.INITIALIZED) &&
                DownloadLifecycleActions.cancelIfCurrent(download, run)
        }

    private val startScope = swingCoroutineScope()
    private val scheduled = mutableMapOf<DownloadRunState, DownloadStartRequest>()
    private val preparing = mutableMapOf<DatenDownload, DownloadStartRequest>()
    private var closed = false

    // Capture and exclude automatic retries in one queue operation, before any modal confirmation.
    internal inner class ScheduledStarts(downloads: List<DatenDownload>) : AutoCloseable {
        val requests = synchronized(queue) {
            downloads.map(::DownloadStartRequest).onEach { request ->
                request.previous?.takeIf { it.isError }?.let { scheduled.putIfAbsent(it, request) }
            }
        }

        fun release(request: DownloadStartRequest) {
            synchronized(queue) { request.previous?.let { scheduled.remove(it, request) } }
        }

        override fun close() = requests.forEach(::release)
    }

    internal fun startFromGui(requests: List<DownloadStartRequest>) {
        startScope.launch(start = CoroutineStart.UNDISPATCHED) {
            try {
                startSelected(requests)
            } catch (ex: CancellationException) {
                throw ex
            } catch (ex: Exception) {
                logger.error("Could not start selected downloads", ex)
            }
        }
    }

    // Capture pending and installed runs under the same lock as admission. A pending
    // restart still displays its previous terminal run, and an idle item has no run.
    internal fun stopFromGui(downloads: Collection<DatenDownload>, waitingOnly: Boolean = false) {
        var changed = false
        synchronized(queue) {
            for (download in downloads) {
                if (download !in queue) continue
                val request = preparing[download]
                if (request != null && request.current()) {
                    preparing.remove(download)
                    changed = true
                }
                val run = download.runtime.runState ?: continue
                // Keep the retry decision and cancellation atomic with markError()
                // and the scheduler, including while an old worker owns the output.
                synchronized(run) {
                    if (run.isError) run.preventAutomaticRetry()
                    else if (run.isBeforeFinished && cancelRun(download, run, waitingOnly)) changed = true
                }
            }
        }
        if (changed) MessageBus.messageBus.publishAsync(StartEvent())
    }

    internal suspend fun startSelected(
        requests: List<DownloadStartRequest>,
        beforeAdmission: (String) -> Unit = {},
    ): StartResult {
        val context = currentCoroutineContext()
        val done = CompletableFuture<Unit>()
        val candidates = synchronized(queue) {
            context.ensureActive()
            if (closed || runningOnlyWait || !DownloadStartActions.acceptingStarts()) return StartResult.EMPTY
            val queued = queue.toHashSet()
            val selected = requests.distinctBy { it.download }.filter {
                it.download in queued && it.current() && it.download !in preparing &&
                    (scheduled[it.previous] == null || scheduled[it.previous] === it)
            }
            if (selected.isEmpty()) {
                return if (requests.isEmpty() && queue.any { it.runNotFinished() && it.runtime.runState?.stoppen == false })
                    StartResult.WAITING_FOR_ACTIVE else StartResult.EMPTY
            }
            selected.forEach { preparing[it.download] = it }
            finalizations.add(done)
            selected
        }
        var accepted: AcceptedStarts? = null
        try {
            var pending = candidates
            while (pending.isNotEmpty()) {
                val urls = pending.mapNotNullTo(mutableSetOf()) { it.subscriptionUrl }
                fun admit(): Boolean = synchronized(queue) {
                    context.ensureActive()
                    if (closed || runningOnlyWait) return@synchronized false
                    val queued = queue.toHashSet()
                    val current = pending.filter {
                        preparing[it.download] === it && it.download in queued && it.current()
                    }
                    // If the set of history rows changed, roll back and try only
                    // the survivors. Each retry strictly reduces the candidate set.
                    if (current.mapNotNullTo(mutableSetOf()) { it.subscriptionUrl } != urls) {
                        pending = current
                        return@synchronized false
                    }
                    accepted = DownloadStartActions.reserveSelected(current)
                    accepted != null
                }

                val original = pending
                if (urls.isEmpty()) {
                    val _ = admit()
                } else {
                    withContext(Dispatchers.IO) {
                        abos.historyController.removeForRestart(urls) {
                            urls.forEach(beforeAdmission)
                            admit()
                        }
                    }
                }
                if (original === pending) break
            }
        } catch (ex: java.sql.SQLException) {
            logger.error("Could not commit subscription restart", ex)
        } finally {
            synchronized(queue) {
                candidates.forEach { preparing.remove(it.download, it) }
            }
            try {
                accepted?.publish()
            } finally {
                done.complete(Unit)
                finalizations.remove(done)
            }
        }
        return if (accepted != null) StartResult.STARTED else StartResult.EMPTY
    }

    fun deleteDownloads(downloads: Collection<DatenDownload>?) {
        var found = false
        if (downloads != null) {
            synchronized(queue) {
                for (download in downloads) {
                    val state = download.runtime.runState
                    if (state?.isBeforeFinished == true) {
                        state.requestStop()
                    }
                    if (queue.remove(download)) {
                        found = true
                    }
                }
            }
        }
        if (found) {
            MessageBus.messageBus.publishAsync(DownloadListChangedEvent())
        }
    }

    fun advanceDownloads(downloads: List<DatenDownload>) {
        synchronized(queue) {
            for (download in downloads) {
                queue.remove(download)
                queue.addFirst(download)
            }
        }

        MessageBus.messageBus.publishAsync(DownloadQueueRankChangedEvent())
    }

    fun reorderQueueToMatch(downloadsInOrder: List<DatenDownload>) {
        synchronized(queue) {
            for (download in downloadsInOrder) {
                if (queue.remove(download)) {
                    queue.add(download)
                }
            }
        }
    }

    /** Replaces the visible slots atomically, leaving filtered-out downloads in their queue positions. */
    internal fun reorderVisibleDownloads(downloadsInOrder: List<DatenDownload>): Boolean {
        val visible = downloadsInOrder.toHashSet()
        synchronized(queue) {
            if (visible.size != downloadsInOrder.size || queue.count { it in visible } != visible.size) {
                return false
            }
            val reordered = downloadsInOrder.iterator()
            val queued = queue.listIterator()
            while (queued.hasNext()) {
                if (queued.next() in visible) {
                    queued.set(reordered.next())
                }
            }
        }
        MessageBus.messageBus.publishAsync(DownloadQueueRankChangedEvent())
        return true
    }

    fun cancelRunningButtonDownloadByFilmUrl(filmUrl: String): Boolean {
        synchronized(buttonQueue) {
            for (download in buttonQueue) {
                val state = download.runtime.runState
                if (download.filmUrl == filmUrl && state?.status == StartStatus.RUNNING) {
                    state.requestStop()
                    download.runtime.resetIfCurrent(state)
                    MessageBus.messageBus.publishAsync(DownloadListChangedEvent())
                    return true
                }
            }
        }

        return false
    }

    fun cleanupFinishedButtonDownloads(): Boolean {
        var found = false
        synchronized(buttonQueue) {
            val iterator = buttonQueue.iterator()
            while (iterator.hasNext()) {
                val download = iterator.next()
                if (download.runtime.runState?.isAtLeastFinished == true && download.quelle == DownloadSource.BUTTON) {
                    iterator.remove()
                    found = true
                }
            }
        }
        if (found) {
            MessageBus.messageBus.publishAsync(ButtonStartEvent())
        }
        return found
    }

    fun setDialogOwner(owner: MainWindowHandle?) {
        starter.setDialogOwner(owner)
    }

    fun startStarter() {
        starter.start()
    }

    fun startWithProgram(pSet: DatenPset, film: DatenFilm, resolution: String) {
        starter.urlMitProgrammStarten(pSet, film, resolution)
    }

    fun delayNewStarts() {
        starter.delayNewStarts()
    }

    fun progressSnapshot(): DownloadProgressSnapshot =
        DownloadProgressSnapshot(
            bandwidthText = info.bandwidthStr,
            activeBytes = info.byteAktDownloads,
            totalBytes = info.byteAlleDownloads,
        )

    fun addDownload(download: DatenDownload) {
        synchronized(queue) {
            queue.add(download)
            renumber(queue)
        }
    }

    fun addButtonDownload(download: DatenDownload) {
        synchronized(buttonQueue) {
            buttonQueue.add(download)
            renumber(buttonQueue)
        }
    }

    fun addLoadedDownload(download: DatenDownload) {
        synchronized(queue) {
            queue.add(download)
        }
    }

    fun addLoadedDownloads(downloads: Collection<DatenDownload>) {
        synchronized(queue) {
            queue.addAll(downloads)
        }
    }

    fun findDownloadByFilmUrl(filmUrl: String): DatenDownload? = synchronized(queue) {
        queue.firstOrNull { download -> download.filmUrl == filmUrl }
    }

    fun findButtonDownloadByFilmUrl(filmUrl: String): DatenDownload? = synchronized(buttonQueue) {
        buttonQueue.firstOrNull { download -> download.filmUrl == filmUrl }
    }

    fun queuedDownloads(): List<DatenDownload> = synchronized(queue) {
        queue.toList()
    }

    fun buttonDownloads(): List<DatenDownload> = synchronized(buttonQueue) {
        buttonQueue.toList()
    }

    fun clearQueuedDownloads() {
        synchronized(queue) {
            queue.forEach { it.runtime.runState?.completeHistory(failed = false) }
            queue.clear()
        }
    }

    fun renumberQueuedDownloads() {
        synchronized(queue) {
            renumber(queue)
        }
    }

    fun nextStart(): DatenDownload? = synchronized(queue) {
        if (closed || runningOnlyWait) return@synchronized null
        val maxNumDownloads = ApplicationConfiguration.getInstance().maxSimultaneousDownloads
        if (queue.isNotEmpty() && canStartMore(maxNumDownloads)) {
            return@synchronized queue.firstOrNull { download ->
                download !in preparing && download.runtime.runState?.let { it.status == StartStatus.INITIALIZED && !it.stoppen } == true
            }
        }

        null
    }

    // A retry can replace ERROR with INITIALIZED between the monitor's progress
    // samples. Decide completion under the same queue lock as restartDownload.
    internal fun finishCliBatchIfIdle(batch: List<DatenDownload>): Int? = synchronized(queue) {
        val runs = batch.mapNotNull { it.runtime.runState }
        if (runs.any { it.isBeforeFinished }) return@synchronized null
        val failures = runs.filter { it.isError }
        failures.forEach { it.preventAutomaticRetry() }
        failures.count { !it.stoppen }
    }

    private fun canRetry(download: DatenDownload, state: DownloadRunState): Boolean =
        download.art == DownloadType.DIRECT && state.isError && state.autoRetryAllowed &&
            !state.stoppen && state.countRestarted < Konstanten.MAX_DOWNLOAD_RESTARTS &&
            download !in preparing && scheduled[state]?.current() != true

    @Volatile
    internal var runningOnlyWait = false
        private set

    // Same lock order as a scheduler tick. Freeze both admission and final launch
    // (including CDN probes) without changing the retry policy of existing runs.
    internal fun setRunningOnlyWait(enabled: Boolean) {
        synchronized(starter) {
            synchronized(queue) {
                runningOnlyWait = enabled
                // Invalidate in-flight requests even if quit is cancelled before
                // their database operation returns. Explicit stops stay independent.
                if (enabled) preparing.clear()
            }
        }
    }

    // A failed worker may still be releasing its output. Wait for its retry
    // even during that gap, until it succeeds or exhausts the retry budget.
    internal suspend fun awaitWorkFinished(runningOnly: Boolean = false) = withContext(Dispatchers.IO) {
        while (!workFinished(runningOnly)) {
            ensureActive()
            delay(1.seconds)
        }
    }

    internal fun workFinished(runningOnly: Boolean = false): Boolean = synchronized(queue) {
        if (runningOnly) return@synchronized queue.none { it.running() }
        preparing.isEmpty() && queue.none { download ->
            val run = download.runtime.runState ?: return@none false
            run.isBeforeFinished || canRetry(download, run)
        }
    }

    fun restartDownload(): DatenDownload? = synchronized(queue) {
        if (closed || runningOnlyWait || !canStartMore(1)) return@synchronized null
        for (download in queue) {
            val state = download.runtime.runState ?: continue
            if (canRetry(download, state) && DownloadStartActions.retry(download, state)) return@synchronized download
        }
        null
    }

    private val finalizations = ConcurrentHashMap.newKeySet<CompletableFuture<Unit>>()

    // Register before the starter releases its admission monitor. The queue
    // can lose a terminal run before its notification and file cleanup finish.
    private val trackedRuns = ConcurrentHashMap.newKeySet<DownloadRunState>()

    // A completed worker can disappear from finalizations before quit begins.
    // The CLI still needs a normal drain barrier so it can finish saving history.
    @Volatile
    private var workerCleanupFailed = false

    internal fun trackWorker(worker: Thread, run: DownloadRunState) {
        trackedRuns.add(run)
        val done = CompletableFuture<Unit>()
        finalizations.add(done)
        Thread.ofVirtual().name("Download finalization").start {
            try {
                worker.join()
                run.survivingMetadataProcess?.let { process ->
                    process.waitFor()
                    run.survivingMetadataProcess = null
                }
                if (worker is ExternalProgramDownload) worker.awaitOutputRelease()
            } catch (ex: Throwable) {
                if (ex is InterruptedException) Thread.currentThread().interrupt()
                run.recordCleanupFailure()
                logger.error("Could not await download cleanup", ex)
                if (ex is Error) throw ex
            } finally {
                if (run.cleanupFailed) workerCleanupFailed = true
                trackedRuns.remove(run)
                done.complete(Unit)
                finalizations.remove(done)
            }
        }
    }

    // Snapshot only after scheduler shutdown. Never wait under a queue/run lock.
    internal fun pendingFinalizations(): CompletableFuture<Void> =
        CompletableFuture.allOf(*finalizations.toTypedArray())

    // A surviving process retains its reservation and private output. Timing
    // out only ends the shutdown wait, never the owner's eventual cleanup.
    internal fun awaitShutdownCleanup(timeout: Duration = 30.seconds): Boolean {
        try {
            pendingFinalizations().get(timeout.inWholeNanoseconds, TimeUnit.NANOSECONDS)
            if (workerCleanupFailed) {
                logger.error("Download worker cleanup failed. Suppressing power-off.")
                return false
            }
            if (abos.restartRecoveryPending) {
                logger.error("Subscription history recovery is incomplete. Suppressing power-off.")
                return false
            }
            return true
        } catch (ex: Exception) {
            if (ex is InterruptedException) Thread.currentThread().interrupt()
            logger.error("Download cleanup incomplete at shutdown", ex)
            return false
        }
    }

    fun requestStopForShutdown() {
        synchronized(queue) { closed = true }
        // CLI cleanup may already have removed finished transfers from the queue.
        trackedRuns.forEach { it.beginShutdown() }
        synchronized(queue) {
            for (download in queue) {
                val run = download.runtime.runState ?: continue
                run.beginShutdown()
            }
        }
    }

    fun unfinishedDownloads(): Long = synchronized(queue) {
        queue.count { download -> download in preparing || download.runNotFinished() }.toLong()
    }

    fun unfinishedDownloads(source: DownloadSource): List<DatenDownload> = synchronized(queue) {
        queue.filter { download ->
            download.runtime.runState?.isBeforeFinished == true &&
                (source == DownloadSource.ALL || download.quelle == source)
        }
    }

    fun automaticAboDownloadsToStart(): List<DatenDownload> = synchronized(queue) {
        queue.filter { download ->
            download.isFromAbo &&
                !download.isAutomaticStartBlockedByAbo &&
                download.runtime.runState == null
        }
    }

    fun startInfo(): DownloadStartInfo = synchronized(queue) {
        val info = DownloadStartInfo()
        info.totalDownloadListEntries = queue.size

        for (download in queue) {
            if (!download.isDeferred) {
                info.totalStarts++
            }
            if (download.isFromAbo) {
                info.aboCount++
            } else {
                info.downloadCount++
            }
            val state = download.runtime.runState
            if (
                state != null &&
                (download.quelle == DownloadSource.ABO || download.quelle == DownloadSource.DOWNLOAD)
            ) {
                when (state.status) {
                    StartStatus.INITIALIZED -> info.initialized++
                    StartStatus.RUNNING -> info.running++
                    StartStatus.FINISHED -> info.finished++
                    StartStatus.ERROR -> info.error++
                }
            }
        }

        info
    }

    fun searchAboDownloads(parent: JFrame?): List<DatenDownload> {
        // in der Filmliste nach passenden Filmen suchen und
        // in die Liste der Downloads eintragen
        val downloadUrls = HashSet<String>()
        val addedDownloads = mutableListOf<DatenDownload>()
        var missingProgramSet = false
        // mit den bereits enthaltenen URL füllen
        synchronized(queue) {
            queue.forEach { download -> downloadUrls.add(download.downloadUrl) }
        }

        // prüfen ob in "alle Filme" oder nur "nach Blacklist" gesucht werden soll
        val checkWithBlackList = ApplicationConfiguration.getInstance().blacklistApplyToAbo
        val defaultPset = programSets.list.getPsetAbo("")
        val today = LocalDate.now(DateUtil.MV_DEFAULT_TIMEZONE)

        val aboHistoryController = abos.historyController
        val listeFilme = filmCatalog.allFilms
        val blacklistFilter: (DatenFilm) -> Boolean = if (checkWithBlackList) {
            blacklist.createDownloadsPredicate()
        } else {
            { _ -> true }
        }

        val preparedDownloads = mutableListOf<DatenDownload>()
        try {
            for (film in listeFilme) {
                val abo = abos.findAboForFilm(film, true) ?: continue
                if (!abo.isActive) {
                    continue
                }
                if (checkWithBlackList && !blacklistFilter(film)) {
                    // Blacklist auch bei Abos anwenden
                    continue
                }
                if (aboHistoryController.urlExists(film.urlNormalQuality)) {
                    // ist schon mal geladen worden
                    continue
                }

                val pset = if (abo.psetName.isEmpty()) defaultPset else programSets.list.getPsetAbo(abo.psetName)
                if (pset != null) {
                    // mit der tatsächlichen URL prüfen, ob die URL schon in der Downloadliste ist
                    val downloadUrl = film.getUrlFuerAufloesung(pset.aufloesung)
                    if (!downloadUrls.add(downloadUrl)) {
                        continue
                    }

                    // diesen Film in die Downloadliste eintragen
                    abo.downloadDate = today
                    if (abo.psetName != pset.name) {
                        // nur den Namen anpassen, falls geändert
                        abo.psetName = pset.name
                    }

                    // Prepare outside the queue lock; merge against current stored URLs below.
                    val download = DatenDownload(pset, film, DownloadSource.ABO, abo, "", "", "", replacementRules)
                    preparedDownloads.add(download)
                } else {
                    if (parent == null || CommandLineOptions.isDownloadAndQuit) {
                        throw IllegalStateException("Kein Programmset für Abo \"${abo.name}\" konfiguriert.")
                    }
                    missingProgramSet = true
                    break
                }
            }
        } finally {
            // Keep already prepared results even when a later film cannot be processed.
            if (preparedDownloads.isNotEmpty()) {
                synchronized(queue) {
                    val currentUrls = queue.mapTo(HashSet<String>()) { it.downloadUrl }
                    for (download in preparedDownloads) {
                        // Use the stored URL, including the constructor's query normalization.
                        if (currentUrls.add(download.downloadUrl)) {
                            queue.add(download)
                            addedDownloads.add(download)
                        }
                    }
                }
            }
        }

        if (addedDownloads.isNotEmpty()) {
            renumberQueuedDownloads()
        }
        if (missingProgramSet) {
            showMissingAboProgramSet(checkNotNull(parent))
        }
        return addedDownloads
    }

    private fun canStartMore(max: Int): Boolean {
        var count = 0
        for (download in queue) {
            if (download.runtime.runState?.isRunning == true) {
                ++count
                if (count >= max) {
                    return false
                }
            }
        }
        return true
    }

    private fun renumber(downloads: Iterable<DatenDownload>) {
        var index = 1
        for (download in downloads) {
            download.nr = index++
        }
    }

    fun shutdown() {
        synchronized(queue) { closed = true }
        startScope.cancel()
        starter.shutdown()
    }

    companion object {
        private val logger = LogManager.getLogger(DownloadServices::class.java)
    }
}
