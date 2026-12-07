package mediathek.tool.sql

import mediathek.tool.sql.SqlDatabaseConfig.Profile
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.io.TempDir
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.CsvSource
import org.sqlite.SQLiteErrorCode
import org.sqlite.SQLiteException
import java.nio.file.Files
import java.nio.file.Path
import java.sql.Connection
import java.sql.SQLException

internal class SqlDatabaseConfigTest {
    @TempDir
    lateinit var directory: Path

    @ParameterizedTest
    @CsvSource("DEFAULT, 0, 0, 3000", "ABO_HISTORY, 1, 0, 5000", "WATCHLIST, 1, 1, 5000")
    fun writableProfilesPreserveTheirSettings(profile: Profile, synchronous: Int, foreignKeys: Int, timeout: Int) {
        val source = SqlDatabaseConfig.createDataSource(directory.resolve("storage.db"), profile)
        val properties = source.config.toProperties()
        assertEquals("false", properties.getProperty("shared_cache"))
        assertEquals("false", properties.getProperty("enable_load_extension"))
        assertEquals(if (profile == Profile.ABO_HISTORY) null else "NORMAL", properties.getProperty("locking_mode"))
        assertEquals(if (profile == Profile.ABO_HISTORY) null else "4096", properties.getProperty("page_size"))
        assertEquals(
            when (profile) {
                Profile.ABO_HISTORY -> "false"
                Profile.WATCHLIST -> "true"
                else -> null
            },
            properties.getProperty("foreign_keys"),
        )

        source.connection.use { connection ->
            assertFalse(connection.isReadOnly)
            assertEquals("wal", connection.pragma("journal_mode"))
            assertEquals(synchronous.toString(), connection.pragma("synchronous"))
            assertEquals(foreignKeys.toString(), connection.pragma("foreign_keys"))
            assertEquals(timeout.toString(), connection.pragma("busy_timeout"))
            assertEquals("UTF-8", connection.pragma("encoding"))
        }
    }

    @Test
    fun readOnlyWatchlistCanInspectDatabaseWithoutChangingJournalModeOrWriting() {
        val path = directory.resolve("watchlist.db")
        val writer = SqlDatabaseConfig.createDataSource(path, Profile.WATCHLIST)
        writer.connection.use { connection ->
            connection.createStatement().use { statement ->
                statement.execute("PRAGMA journal_mode=DELETE")
                statement.execute("CREATE TABLE entry (id INTEGER PRIMARY KEY)")
            }
        }

        val reader = SqlDatabaseConfig.createDataSource(path, Profile.WATCHLIST_READ_ONLY)
        val properties = reader.config.toProperties()
        for (setting in listOf("journal_mode", "synchronous", "locking_mode", "page_size")) {
            assertNull(properties.getProperty(setting), setting)
        }
        reader.connection.use { connection ->
            assertTrue(connection.isReadOnly)
            assertEquals("delete", connection.pragma("journal_mode"))
            assertEquals("1", connection.pragma("foreign_keys"))
            assertEquals("5000", connection.pragma("busy_timeout"))
            connection.createStatement().use { statement ->
                statement.executeQuery("SELECT count(*) FROM entry").use { rows ->
                    assertTrue(rows.next())
                    assertEquals(0, rows.getInt(1))
                }
                val failure = assertThrows(SQLiteException::class.java) {
                    statement.executeUpdate("INSERT INTO entry VALUES (1)")
                }
                assertEquals(SQLiteErrorCode.SQLITE_READONLY, failure.resultCode)
            }
        }
    }

    @Test
    fun readOnlyWatchlistDoesNotCreateAMissingDatabase() {
        val path = directory.resolve("missing.db")
        val reader = SqlDatabaseConfig.createDataSource(path, Profile.WATCHLIST_READ_ONLY)
        assertThrows(SQLException::class.java) { reader.connection.use {} }
        assertFalse(Files.exists(path))
    }

    private fun Connection.pragma(name: String): String =
        createStatement().use { statement ->
            statement.executeQuery("PRAGMA $name").use { rows ->
                assertTrue(rows.next(), name)
                rows.getString(1)
            }
        }
}
