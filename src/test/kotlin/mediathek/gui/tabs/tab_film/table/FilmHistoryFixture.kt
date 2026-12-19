package mediathek.gui.tabs.tab_film.table

import java.nio.file.Path
import java.sql.Statement
import mediathek.config.Daten
import mediathek.controller.history.*
import mediathek.daten.DatenFilm
import mediathek.tool.sql.SqlDatabaseConfig
import org.junit.jupiter.api.io.TempDir

internal abstract class FilmHistoryFixture {
    @TempDir
    lateinit var dir: Path

    protected fun withBlockingSelectedFilm(test: (DatenFilm) -> Unit) = withSelectedFilm(test)

    private fun updateHistory(action: Statement.() -> Unit) {
        SqlDatabaseConfig.createDataSource(dir.resolve("history.db")).connection.use { connection ->
            connection.createStatement().use(action)
        }
    }

    protected fun rejectInserts() = updateHistory {
        executeUpdate("CREATE TRIGGER reject_insert BEFORE INSERT ON seen_history BEGIN SELECT RAISE(ABORT,'blocked'); END")
    }

    protected fun allowInserts() = updateHistory {
        executeUpdate("DROP TRIGGER reject_insert")
    }

    protected fun rejectDeletes() = updateHistory {
        executeUpdate("CREATE TRIGGER reject_delete BEFORE DELETE ON seen_history BEGIN SELECT RAISE(ABORT,'blocked'); END")
    }

    protected fun allowDeletes() = updateHistory {
        executeUpdate("DROP TRIGGER reject_delete")
    }

    protected fun ignoreProtectedDeletes() = updateHistory {
        executeUpdate("CREATE TRIGGER ignore_delete BEFORE DELETE ON seen_history WHEN OLD.titel='protected' BEGIN SELECT RAISE(IGNORE); END")
    }

    protected fun stopIgnoringProtectedDeletes() = updateHistory {
        executeUpdate("DROP TRIGGER ignore_delete")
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
