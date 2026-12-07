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

package mediathek.swing

import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.channels.awaitClose
import kotlinx.coroutines.flow.Flow
import kotlinx.coroutines.flow.callbackFlow
import kotlinx.coroutines.flow.flowOn
import kotlinx.coroutines.swing.Swing
import javax.swing.event.DocumentEvent
import javax.swing.event.DocumentListener
import javax.swing.text.Document
import javax.swing.text.JTextComponent

/** Observes future document changes synchronously, including attribute changes. */
internal fun Document.onChange(action: () -> Unit): DocumentListener =
    object : DocumentListener {
        override fun insertUpdate(event: DocumentEvent) = action()
        override fun removeUpdate(event: DocumentEvent) = action()
        override fun changedUpdate(event: DocumentEvent) = action()
    }.also(::addDocumentListener)

/** Emits the current text on collection and follows the document attached at that point. */
internal fun JTextComponent.textChanges(): Flow<String> = callbackFlow {
    val observedDocument = document
    val listener = observedDocument.onChange { trySend(text) }
    trySend(text)
    awaitClose { observedDocument.removeDocumentListener(listener) }
}.flowOn(Dispatchers.Swing)
