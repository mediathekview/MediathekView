package mediathek.controller.history

import kotlinx.coroutines.*
import kotlinx.coroutines.channels.Channel
import mediathek.config.Konstanten
import mediathek.controller.starter.DownloadRunState
import mediathek.daten.DatenFilm
import mediathek.daten.FilmResolution
import org.apache.logging.log4j.LogManager
import java.util.*
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicInteger

/** One FIFO for manual actions, playback, download starts, compensation and reset.
 * Enqueue synchronously, including from the EDT. Never wait for Swing from this worker.
 */
internal class FilmHistoryWriter(
    private val inserted: (List<SeenHistoryEntry>) -> Set<String>,
    private val delete: (List<String>) -> Boolean,
    private val publish: (Boolean, List<DatenFilm>) -> Unit,
    private val lookup: (String) -> Boolean? = { url ->
        SeenHistoryController().use { it.lookupSeen(SeenHistorySource.FILM, url) }
    },
) : AutoCloseable {
    private val requests = Channel<() -> Unit>(Channel.UNLIMITED)
    private val logger = LogManager.getLogger(FilmHistoryWriter::class.java)

    // Popup creation must not wait for SQLite. Count overlapping requests, including failures.
    private val pending = ConcurrentHashMap<String, Int>()
    private val pendingResets = AtomicInteger()

    fun isPending(film: DatenFilm): Boolean =
        pendingResets.get() != 0 || pending.containsKey(film.urlNormalQuality)

    // Worker-confined. A successful reset supersedes all earlier decisions.
    private data class FailedDecision(
        val seen: Boolean,
        val through: Long,
        val alternateUrls: Set<String> = emptySet(),
    )
    private val failedFilms = mutableMapOf<String, FailedDecision>()
    // Only provisional insertion failures expire when the last owner fails.
    private val failedStarts = mutableSetOf<String>()
    private val failedAudio = mutableSetOf<String>()
    private var resetFailed = false
    private var sequence = 0L
    private var lastReset = 0L
    // Only runs that can still retry need a decision. Dropped downloads must not be kept alive.
    private class RetryTarget(var url: String, var downloadUrl: String) {
        var suppressed = false
        // Several catalog entries can share an alternate URL. Decide only when linked.
        var candidates: Set<String> = emptySet()

        fun link(normalUrl: String) {
            if (normalUrl in candidates) suppressed = true
            candidates = emptySet()
            downloadUrl = ""
            url = normalUrl
        }
    }
    private val retryTargets = WeakHashMap<DownloadRunState, RetryTarget>()
    private val active = mutableMapOf<String, DownloadMark>()
    private val pendingDeletes = mutableMapOf<String, DownloadMark>()

    private class DownloadMark(val url: String) {
        val films = mutableListOf<DatenFilm>()
        var owners = 0
        var inserted = false
        var confirmed = false
    }

    private class Ticket(val run: DownloadRunState, val film: DatenFilm?, val entry: SeenHistoryEntry?) {
        var mark: DownloadMark? = null

        fun join(group: DownloadMark) {
            group.owners++
            group.films.add(checkNotNull(film))
            mark = group
        }
    }

    private val worker = CoroutineScope(Dispatchers.IO).launch {
        for (request in requests) {
            try {
                request()
            } catch (ex: Exception) {
                logger.error("Seen history update failed", ex)
            }
        }
        retryDeletes()
        retryTargets.clear()
    }

    private fun submit(request: () -> Unit): Boolean {
        if (requests.trySend(request).isSuccess) return true
        logger.warn("Film history writer already closed")
        return false
    }

    private fun submitFilms(urls: List<String>, request: () -> Unit): Boolean {
        for (url in urls) pending.merge(url, 1, Int::plus)
        fun release() {
            for (url in urls) pending.computeIfPresent(url) { _, count -> if (count == 1) null else count - 1 }
        }
        val accepted = submit {
            try {
                request()
            } finally {
                release()
            }
        }
        if (!accepted) release()
        return accepted
    }

    private inline fun writeFilms(
        urls: List<String>,
        seen: Boolean,
        provisional: Boolean = false,
        targets: List<DatenFilm> = emptyList(),
        operation: () -> Unit,
    ) {
        try {
            operation()
            for (url in urls) {
                // Finding a pre-existing row does not settle a failed unseen command.
                if (!provisional || failedFilms[url]?.seen == true) failedFilms.remove(url)
                failedStarts.remove(url)
            }
        } catch (ex: Exception) {
            if (provisional) {
                failedStarts.addAll(urls)
            } else {
                // Compensation may come from a different catalog version of the same URL.
                val aliases = if (seen) emptyMap() else targets.groupBy { it.urlNormalQuality }
                for (url in urls) {
                    val alternates = buildSet {
                        for (film in aliases[url].orEmpty()) {
                            film.forEachAlternate { add(it) }
                        }
                    }
                    failedFilms[url] = FailedDecision(seen, sequence, alternates)
                }
            }
            throw ex
        }
    }

    fun mark(films: List<DatenFilm>, seen: Boolean) = enqueueMark(films, seen, null)

    fun markIfUnchanged(film: DatenFilm, expectedSeen: Boolean) =
        enqueueMark(listOf(film), !expectedSeen, expectedSeen)

    private fun enqueueMark(films: List<DatenFilm>, seen: Boolean, expectedSeen: Boolean?) {
        val targets = films.filter { (!seen || !it.isLivestream) && it.urlNormalQuality.isNotBlank() }
        if (targets.isEmpty()) return
        val entries = targets.map { it.historyEntry() }.distinctBy { it.url }
        val urls = entries.map { it.url }
        val _ = submitFilms(urls) {
            writeFilms(urls, seen, targets = targets) {
                if (expectedSeen != null) {
                    val current = lookup(urls.single())
                    check(current != null) { "Could not verify film history" }
                    // A superseded click must not clear an older unresolved failure.
                    if (current != expectedSeen) return@submitFilms
                }
                if (seen) {
                    val _ = inserted(entries)
                } else {
                    check(delete(urls)) { "Could not mark films unseen" }
                }
                for (url in urls) {
                    pendingDeletes.remove(url)
                    active.remove(url)
                }
                if (!seen) suppressRetries(urls, sequence) {
                    for (film in targets) {
                        film.forEachAlternate { alternate ->
                            getOrPut(alternate) { mutableSetOf() }.add(film.urlNormalQuality)
                        }
                    }
                }
                publish(seen, targets)
            }
        }
    }

    private inline fun DatenFilm.forEachAlternate(action: (String) -> Unit) {
        getUrlFuerAufloesung(FilmResolution.Enum.HIGH_QUALITY).takeIf { it.isNotBlank() }?.let(action)
        getUrlFuerAufloesung(FilmResolution.Enum.LOW).takeIf { it.isNotBlank() }?.let(action)
    }

    private fun suppressRetries(
        urls: List<String>,
        through: Long,
        collectAliases: MutableMap<String, MutableSet<String>>.() -> Unit,
    ) {
        if (retryTargets.isEmpty()) return
        val keys = urls.toHashSet()
        val alternateUrls by lazy { mutableMapOf<String, MutableSet<String>>().apply(collectAliases) }
        for ([run, target] in retryTargets) {
            if (run.historySequence > through || target.suppressed) continue
            if (target.url in keys) {
                target.suppressed = true
            } else if (target.downloadUrl.isNotBlank()) {
                if (target.downloadUrl in keys) target.candidates += target.downloadUrl
                alternateUrls[target.downloadUrl]?.let { target.candidates += it }
            }
        }
    }

    fun reconnect(run: DownloadRunState, url: String) {
        val _ = submit { retryTargets[run]?.link(url) }
    }

    fun startDownloads(
        runs: List<Pair<DownloadRunState, DatenFilm?>>,
        retryOf: DownloadRunState? = null,
    ): Boolean {
        val tickets = runs.map { [run, film] ->
            val entry = film?.takeIf { !it.isLivestream && it.urlNormalQuality.isNotBlank() }?.historyEntry()
            Ticket(run, film, entry)
        }
        val accepted = submitFilms(tickets.mapNotNull { it.entry?.url }.distinct()) {
            val previous = retryOf?.let { retryTargets.remove(it) }
            val origin = retryOf?.historySequence?.takeIf { it > 0 } ?: ++sequence
            val eligible = tickets.filter { ticket ->
                val run = ticket.run
                run.historySequence = origin
                val target = previous ?: RetryTarget(ticket.entry?.url ?: run.unlinkedFilmUrl, run.unlinkedDownloadUrl)
                if (ticket.entry != null) target.link(ticket.entry.url)
                if (origin <= lastReset) return@filter false
                if (run.autoRetryAllowed && run.countRestarted < Konstanten.MAX_DOWNLOAD_RESTARTS) {
                    retryTargets[run] = target
                }
                !target.suppressed && ticket.entry != null
            }
            if (eligible.isNotEmpty()) startEligible(eligible)
        }
        if (accepted) {
            tickets.forEach { ticket ->
                ticket.run.onHistoryCompletion { failed -> finishDownload(ticket, failed) }
            }
        }
        return accepted
    }

    private fun startEligible(tickets: List<Ticket>) {
        // Join existing groups before any fallible storage work. A mixed batch can
        // fail on a different URL while this run still protects a committed mark.
        for (ticket in tickets) {
            val url = checkNotNull(ticket.entry).url
            ticket.join(active.getOrPut(url) { pendingDeletes.remove(url) ?: DownloadMark(url) })
        }
        val entries = tickets.filter { it.mark?.inserted != true }.mapNotNull { it.entry }.distinctBy { it.url }
        // An insertion failure affects only the rows actually submitted to SQLite.
        writeFilms(entries.map { it.url }, true, provisional = true) {
            val created = if (entries.isEmpty()) emptySet() else inserted(entries)
            for (entry in entries) {
                // A successful insert also repairs an earlier durable seen decision.
                // Neither a repaired row nor a pre-existing one belongs to this run.
                active.getValue(entry.url).confirmed = true
                if (entry.url in created && failedFilms[entry.url]?.seen != true) {
                    active.getValue(entry.url).inserted = true
                } else {
                    active.remove(entry.url)
                }
            }
            publish(true, tickets.mapNotNull { it.film })
        }
    }

    private fun finishDownload(ticket: Ticket, failed: Boolean) {
        val changes = if (failed && ticket.entry != null) listOf(ticket.entry.url) else emptyList()
        val _ = submitFilms(changes) {
            if (!failed) retryTargets.remove(ticket.run)
            val mark = ticket.mark ?: return@submitFilms
            // A sibling may have retained this row and detached the group already.
            // Only a newer explicit origin can supersede an unresolved manual decision.
            if (!failed && mark.confirmed) {
                val decision = failedFilms[mark.url]
                if (decision != null && ticket.run.historySequence > decision.through) {
                    failedFilms.remove(mark.url)
                }
            }
            if (active[mark.url] !== mark) return@submitFilms
            if (!failed) {
                if (mark.confirmed) {
                    active.remove(mark.url)
                    return@submitFilms
                }
                // A failed INSERT leaves no row to retain. Keep the remaining
                // owners together so a later repair cannot be undone under them.
                failedStarts.remove(mark.url)
                val origin = ticket.run.historySequence
                val previous = failedFilms[mark.url]
                if (previous == null || origin > previous.through) {
                    failedFilms[mark.url] = FailedDecision(true, origin)
                }
                if (--mark.owners == 0) active.remove(mark.url)
            } else if (--mark.owners == 0) {
                active.remove(mark.url)
                if (!mark.inserted) {
                    failedStarts.remove(mark.url)
                    return@submitFilms
                }
                pendingDeletes[mark.url] = mark
                compensate(mark)
            }
        }
    }

    private fun compensate(mark: DownloadMark) {
        try {
            check(delete(listOf(mark.url))) { "Could not undo download history mark" }
            pendingDeletes.remove(mark.url)
            publish(false, mark.films)
            val decision = failedFilms[mark.url]
            if (decision != null && !decision.seen) {
                failedFilms.remove(mark.url)
                suppressRetries(listOf(mark.url), decision.through) {
                    for (alternate in decision.alternateUrls) put(alternate, mutableSetOf(mark.url))
                }
            }
        } catch (ex: Exception) {
            if (mark.url !in pendingDeletes) failedFilms[mark.url] = FailedDecision(false, sequence)
            logger.error("Download history cleanup failed", ex)
        }
    }

    // One bounded retry per barrier. A new run can take ownership before the retry.
    private fun retryDeletes() {
        pendingDeletes.values.toList().forEach(::compensate)
    }

    // Order a popup lookup after accepted writes and before the shutdown barrier.
    fun readFilm(film: DatenFilm, result: (Boolean?, Int) -> Unit) {
        val url = film.urlNormalQuality
        val _ = submit {
            val revision = FilmSeenHistoryController.revision
            val seen = lookup(url)
            if (seen != null) FilmSeenHistoryController.applyCommittedState(seen, listOf(film), revision)
            result(seen, revision)
        }
    }

    fun submitAudio(url: String, write: () -> Unit) {
        val _ = submit {
            failedAudio.add(url)
            write()
            failedAudio.remove(url)
        }
    }

    fun reset(clearStore: () -> Boolean) {
        pendingResets.incrementAndGet()
        val accepted = submit {
            try {
                resetFailed = true
                check(clearStore()) { "Could not reset seen history" }
                active.clear()
                pendingDeletes.clear()
                retryTargets.clear()
                lastReset = ++sequence
                failedFilms.clear()
                failedStarts.clear()
                failedAudio.clear()
                resetFailed = false
            } finally {
                pendingResets.decrementAndGet()
            }
        }
        if (!accepted) pendingResets.decrementAndGet()
    }

    private fun successful() =
        !resetFailed && failedStarts.isEmpty() && failedFilms.isEmpty() && failedAudio.isEmpty() && pendingDeletes.isEmpty()

    fun flush(): Boolean {
        val done = CompletableDeferred<Boolean>()
        val accepted = submit {
            retryDeletes()
            done.complete(successful())
        }
        return if (accepted) runBlocking { done.await() } else finish()
    }

    fun finish(): Boolean {
        requests.close()
        runBlocking { worker.join() }
        return !worker.isCancelled && successful()
    }

    override fun close() {
        check(finish()) { "Seen history writes did not complete successfully" }
    }

    private fun DatenFilm.historyEntry() =
        SeenHistoryEntry(SeenHistorySource.FILM, thema, title, urlNormalQuality)
}
