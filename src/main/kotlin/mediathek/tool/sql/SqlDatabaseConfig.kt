/*
 * Copyright (c) 2025 derreisende77.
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

package mediathek.tool.sql

import mediathek.config.StandardLocations
import org.sqlite.SQLiteConfig
import org.sqlite.SQLiteDataSource
import java.nio.file.Path

object SqlDatabaseConfig {
    internal enum class Profile {
        DEFAULT,
        ABO_HISTORY,
        WATCHLIST,
        WATCHLIST_READ_ONLY,
    }

    val historyDbPath: Path
        get() = StandardLocations.getSettingsDirectory().resolve("history.db")

    internal fun createDataSource(databasePath: Path, profile: Profile = Profile.DEFAULT): SQLiteDataSource =
        SQLiteDataSource(createConfig(profile)).apply {
            url = "jdbc:sqlite:${databasePath.toAbsolutePath()}"
        }

    private fun createConfig(profile: Profile): SQLiteConfig = SQLiteConfig().apply {
        setEncoding(SQLiteConfig.Encoding.UTF8)
        enableLoadExtension(false)
        if (profile != Profile.DEFAULT) {
            busyTimeout = 5_000
        }

        when (profile) {
            Profile.DEFAULT -> configureWalStorage(SQLiteConfig.SynchronousMode.OFF)
            Profile.ABO_HISTORY -> {
                enableWal(SQLiteConfig.SynchronousMode.NORMAL)
                enforceForeignKeys(false)
            }
            Profile.WATCHLIST -> {
                configureWalStorage(SQLiteConfig.SynchronousMode.NORMAL)
                enforceForeignKeys(true)
            }
            Profile.WATCHLIST_READ_ONLY -> {
                enforceForeignKeys(true)
                setSharedCache(false)
                setReadOnly(true)
            }
        }
    }

    private fun SQLiteConfig.configureWalStorage(synchronous: SQLiteConfig.SynchronousMode) {
        setLockingMode(SQLiteConfig.LockingMode.NORMAL)
        setSharedCache(false)
        setPageSize(4_096)
        enableWal(synchronous)
    }

    private fun SQLiteConfig.enableWal(synchronous: SQLiteConfig.SynchronousMode) {
        setJournalMode(SQLiteConfig.JournalMode.WAL)
        setSynchronous(synchronous)
    }
}
