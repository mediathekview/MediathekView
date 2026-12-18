package mediathek.gui.tabs.tab_film.table

import java.nio.file.Path
import mediathek.config.Daten
import mediathek.controller.history.*
import mediathek.tool.sql.SqlDatabaseConfig
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.io.TempDir

internal abstract class FilmHistoryFixture {
    @TempDir
    lateinit var dir: Path

    protected fun sql(statement: String) {
        SqlDatabaseConfig.createDataSource(dir.resolve("history.db")).connection.use { connection ->
            connection.createStatement().use { it.executeUpdate(statement) }
        }
    }

    protected fun withHistory(test: (FilmHistoryWriter, SeenHistoryStore, Daten) -> Unit) {
        val data = Daten()
        val path = dir.resolve("history.db")
        try {
            SeenHistoryStore(SqlDatabaseConfig.createDataSource(path), path).use { store ->
                FilmHistoryWriter(store::insertSeenEntries, {
                    store.removeSeenUrls(SeenHistorySource.FILM, it)
                    true
                }, data.bookmarks.list::updateSeen).use { writer -> test(writer, store, data) }
            }
        } finally {
            data.downloads.shutdown()
        }
    }
}
