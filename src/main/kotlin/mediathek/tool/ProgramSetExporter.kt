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

package mediathek.tool

import mediathek.daten.DatenPset

/**
 * Exports the given program sets to a target path.
 *
 * This was a raw `java.util.function.BiConsumer<Array<DatenPset>, String>` threaded through the
 * constructor of every dialog that can export program sets. Naming the port keeps the Java
 * functional type out of Kotlin-owned signatures and gives the dependency a documented contract.
 */
fun interface ProgramSetExporter {
    fun export(programSets: Array<DatenPset>, target: String)
}
