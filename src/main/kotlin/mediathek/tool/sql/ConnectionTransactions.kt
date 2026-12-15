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

package mediathek.tool.sql

import java.sql.Connection

/**
 * Runs [block] as one transaction and restores the previous auto-commit flag afterwards.
 *
 * Every SQLite store in this project used to carry its own private copy of this helper, and the
 * copies disagreed on the rollback condition (`Exception` in two, `SQLException` in two). A single
 * implementation rolls back on any exception, so a non-SQL failure inside a transaction cannot leave
 * a half-applied change behind.
 */
internal fun <T> Connection.inTransaction(block: Connection.() -> T): T {
    val previousAutoCommit = autoCommit
    autoCommit = false
    return try {
        val result = block()
        commit()
        result
    } catch (exception: Exception) {
        rollback()
        throw exception
    } finally {
        autoCommit = previousAutoCommit
    }
}
