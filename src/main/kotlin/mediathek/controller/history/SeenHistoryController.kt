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

import kotlinx.coroutines.CoroutineDispatcher
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withContext
import mediathek.config.application.ApplicationConfiguration
import mediathek.gui.messages.history.SeenHistoryChangedEvent
import mediathek.sqlite.SeenHistoryCorruptionHandler
import mediathek.tool.MessageBus
import mediathek.tool.sql.SqlDatabaseConfig
import org.apache.logging.log4j.LogManager
import java.nio.file.Path
import java.sql.SQLException
import java.time.LocalDate
import java.time.temporal.ChronoUnit
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicBoolean

/**
 * Database based seen history controller.
 *
 * Public methods remain blocking for compatibility, while all JDBC access is confined
 * to a process-wide coroutine dispatcher with parallelism 1.
 */
class SeenHistoryController : AutoCloseable {
    private val closed = AtomicBoolean(false)
    private val store = sharedStore()

    internal fun removeAll(): Boolean {
        val removed = runStoreCatching("removeAll", false) {
            removeAllEntries()
            // The empty database is authoritative. Keep prepared caches usable
            // so repainting Audiothek never performs a query per row on Swing.
            SeenHistoryCache.resetPrepared()
            true
        }
        if (removed) {
            invalidatePreparedSeenState()
            sendChangeMessage()
        }
        return removed
    }

    internal fun markSeen(entry: SeenHistoryEntry): Boolean {
        val inserted = runStore {
            entry.url in insertSeenEntries(listOf(entry))
        }
        if (inserted) {
            SeenHistoryCache.add(entry.source, entry.url)
            invalidatePreparedSeenState(entry.source)
        }
        return inserted
    }

    internal fun markFilmsSeen(candidates: List<SeenHistoryEntry>): Set<String> {
        val inserted = runStore { insertSeenEntries(candidates) }
        SeenHistoryCache.add(SeenHistorySource.FILM, candidates.map { it.url })
        invalidatePreparedSeenState(SeenHistorySource.FILM)
        return inserted
    }

    internal fun markUnseen(source: SeenHistorySource, url: String): Boolean {
        val success = runStoreCatching("markUnseen", false) {
            removeSeenUrl(source, url)
            true
        }
        if (success) {
            SeenHistoryCache.remove(source, url)
            invalidatePreparedSeenState(source)
        }
        return success
    }

    internal fun markUnseen(source: SeenHistorySource, urls: Collection<String>): Boolean {
        val success = runStoreCatching("markUnseen", false) {
            if (urls.isNotEmpty()) {
                removeSeenUrls(source, urls)
            }
            true
        }
        if (success) {
            SeenHistoryCache.remove(source, urls)
            invalidatePreparedSeenState(source)
        }
        return success
    }

    /**
     * Load source-specific URLs from database and store them in the process-wide memory cache.
     */
    fun prepareMemoryCache(source: SeenHistorySource = SeenHistorySource.FILM) {
        if (SeenHistoryCache.isPrepared(source)) {
            return
        }

        runStoreCatching("prepareMemoryCache", Unit) {
            SeenHistoryCache.load(source, loadUrls(source))
        }
        logger.trace("cache size: {}", SeenHistoryCache.size(source))
    }

    fun isMemoryCachePrepared(source: SeenHistorySource = SeenHistorySource.FILM): Boolean =
        SeenHistoryCache.isPrepared(source)

    fun performMaintenance(): Boolean {
        logger.trace("Start maintenance")

        val applicationConfiguration = ApplicationConfiguration.getInstance()
        val lastRunDate = applicationConfiguration.seenHistoryMaintenanceLastRun
        val now = LocalDate.now()
        val shouldRunHeavyMaintenance = lastRunDate == null ||
            ChronoUnit.DAYS.between(lastRunDate, now) >= MAX_DAYS

        val success = runStoreCatching("Failed to execute maintenance script", false) {
            performMaintenance(shouldRunHeavyMaintenance)
            true
        }
        if (success) {
            SeenHistoryCache.clear()
            invalidatePreparedSeenState()
            if (shouldRunHeavyMaintenance) {
                applicationConfiguration.seenHistoryMaintenanceLastRun = now
            }
        }

        logger.trace("Finished maintenance")
        return success
    }

    fun performDatabaseCompact() {
        runStoreCatching("performDatabaseCompact", Unit) {
            compactDatabase()
        }
    }

    internal fun hasBeenSeen(source: SeenHistorySource, url: String): Boolean = lookupSeen(source, url) ?: false

    internal fun lookupSeen(source: SeenHistorySource, url: String): Boolean? {
        if (SeenHistoryCache.isPrepared(source)) {
            return SeenHistoryCache.contains(source, url)
        }

        return runStoreCatching("hasBeenSeen", null) {
            containsUrl(source, url)
        }
    }

    override fun close() {
        closed.set(true)
    }

    private fun <T> runStore(block: suspend SeenHistoryStore.() -> T): T = runBlocking {
        withContext(databaseDispatcher) {
            check(!closed.get()) { "SeenHistoryController is already closed." }
            if (terminated || store == null) throw SQLException("Seen history has shut down")
            store.block()
        }
    }

    private fun <T> runStoreCatching(
        errorMessage: String,
        fallback: T,
        block: suspend SeenHistoryStore.() -> T
    ): T {
        return try {
            runStore(block)
        } catch (ex: SQLException) {
            logger.error(errorMessage, ex)
            fallback
        }
    }

    private fun sendChangeMessage() {
        MessageBus.messageBus.publish(SeenHistoryChangedEvent())
    }

    private fun invalidatePreparedSeenState() {
        SeenHistorySource.entries.forEach(::invalidatePreparedSeenState)
    }

    private fun invalidatePreparedSeenState(source: SeenHistorySource) {
        if (source == SeenHistorySource.FILM) {
            FilmSeenHistoryController.invalidateSharedSeenState()
        }
    }


    companion object {
        private val logger = LogManager.getLogger()
        private const val MAX_DAYS: Long = 30
        private val databaseDispatcher: CoroutineDispatcher = Dispatchers.IO.limitedParallelism(1)
        private val sharedStoreLock = Any()
        @Volatile
        private var sharedStore: SeenHistoryStore? = null
        @Volatile
        private var terminated = false

        private fun sharedStore(): SeenHistoryStore? {
            sharedStore?.let { return it }

            if (terminated) return null
            val createdStore = createStore()

            synchronized(sharedStoreLock) {
                if (terminated) {
                    createdStore.close()
                    return null
                }
                sharedStore?.let { existingStore ->
                    runCatching { createdStore.close() }
                        .onFailure { logger.warn("Failed to close redundant seen history store", it) }
                    return existingStore
                }

                sharedStore = createdStore
                return createdStore
            }
        }

        private fun createStore(): SeenHistoryStore {
            return try {
                openStore(SqlDatabaseConfig.historyDbPath)
            } catch (ex: SeenHistoryCorruptionHandler.CorruptSeenHistoryDatabaseException) {
                SeenHistoryCorruptionHandler.resolveCorruption(ex.dbPath) { databasePath ->
                    openStore(databasePath)
                }
            }
        }

        private fun openStore(databasePath: Path): SeenHistoryStore {
            return SeenHistoryCorruptionHandler.openStoreOrThrowCorrupt(databasePath) { resolvedPath ->
                SeenHistoryStore(SqlDatabaseConfig.createDataSource(resolvedPath), resolvedPath)
            }
        }

        internal fun matchSeenFilmUrlsFromSharedStore(filmUrls: SeenFilmUrls): Boolean =
            SeenHistoryController().use { controller ->
                controller.runStoreCatching("matchSeenFilmUrls", false) {
                    matchSeenFilmUrls(filmUrls)
                    true
                }
            }

        fun closeSharedStore() {
            runBlocking {
                withContext(databaseDispatcher) {
                    val storeToClose = synchronized(sharedStoreLock) {
                        terminated = true
                        sharedStore.also { sharedStore = null }
                    }
                    runCatching {
                        storeToClose?.close()
                    }.onFailure {
                        logger.warn("Failed to close shared seen history store", it)
                    }
                }
            }
        }

    }
}

internal data class SeenHistoryEntry(
    val source: SeenHistorySource,
    val theme: String,
    val title: String,
    val url: String
)

internal object SeenHistoryCache {
    private val lock = Any()
    private val caches = SeenHistorySource.entries.associateWith { SourceCache() }

    fun isPrepared(source: SeenHistorySource): Boolean =
        cacheFor(source).seenUrls != null

    fun size(source: SeenHistorySource): Long =
        cacheFor(source).seenUrls?.size?.toLong() ?: 0L

    fun contains(source: SeenHistorySource, url: String): Boolean =
        url.isNotBlank() && cacheFor(source).seenUrls?.contains(url) == true

    fun load(source: SeenHistorySource, urls: Set<String>) {
        synchronized(lock) {
            if (isPrepared(source)) {
                return
            }
            val cache = cacheFor(source)
            cache.seenUrls = ConcurrentHashMap.newKeySet<String>().apply {
                addAll(urls.filter(String::isNotBlank))
            }
        }
    }

    fun add(source: SeenHistorySource, url: String) {
        if (url.isBlank()) {
            return
        }
        add(source, listOf(url))
    }

    fun add(source: SeenHistorySource, urls: Collection<String>) {
        if (!isPrepared(source) || urls.isEmpty()) {
            return
        }
        val seenUrls = cacheFor(source).seenUrls ?: return
        urls.asSequence()
            .filter(String::isNotBlank)
            .forEach(seenUrls::add)
    }

    fun remove(source: SeenHistorySource, url: String) {
        if (url.isBlank()) {
            return
        }
        remove(source, listOf(url))
    }

    fun remove(source: SeenHistorySource, urls: Collection<String>) {
        if (urls.isEmpty()) {
            return
        }
        val seenUrls = cacheFor(source).seenUrls ?: return
        urls.asSequence().filter(String::isNotBlank).forEach(seenUrls::remove)
    }

    fun resetPrepared() {
        synchronized(lock) {
            caches.values.forEach { cache -> cache.seenUrls?.clear() }
        }
    }

    fun clear() {
        synchronized(lock) {
            caches.values.forEach { cache ->
                cache.seenUrls = null
            }
        }
    }

    private fun cacheFor(source: SeenHistorySource): SourceCache =
        caches.getValue(source)

    private class SourceCache {
        @Volatile
        var seenUrls: MutableSet<String>? = null
    }
}
