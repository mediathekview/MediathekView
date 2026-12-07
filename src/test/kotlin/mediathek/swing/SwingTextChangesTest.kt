package mediathek.swing

import kotlinx.coroutines.cancelAndJoin
import kotlinx.coroutines.channels.Channel
import kotlinx.coroutines.launch
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withTimeout
import org.junit.jupiter.api.Assertions.assertEquals
import org.junit.jupiter.api.Test
import javax.swing.JTextField
import javax.swing.text.DefaultStyledDocument
import javax.swing.text.PlainDocument
import javax.swing.text.SimpleAttributeSet
import javax.swing.text.StyleConstants
import kotlin.time.Duration.Companion.seconds

class SwingTextChangesTest {
    @Test
    fun documentListenerRunsSynchronouslyForEachKindOfChange() = SwingDispatch.callAndWait {
        val document = DefaultStyledDocument()
        val updates = mutableListOf<String>()
        val listener = document.onChange { updates.add(document.getText(0, document.length)) }
        assertEquals(emptyList<String>(), updates)

        document.insertString(0, "ab", null)
        document.remove(1, 1)
        document.setCharacterAttributes(0, 1, SimpleAttributeSet().apply {
            StyleConstants.setBold(this, true)
        }, false)
        assertEquals(listOf("ab", "a", "a"), updates)

        document.removeDocumentListener(listener)
        document.insertString(1, "b", null)
        assertEquals(listOf("ab", "a", "a"), updates)
    }

    @Test
    fun flowEmitsInitialTextAndUnsubscribesFromTheOriginalDocumentOnCancellation() = runBlocking {
        withTimeout(5.seconds) {
            val field = SwingDispatch.call { JTextField("initial") }
            val document = SwingDispatch.call { field.document as PlainDocument }
            val originalListeners = SwingDispatch.call { document.documentListeners.toSet() }
            val updates = Channel<String>(Channel.UNLIMITED)
            val collector = launch { field.textChanges().collect { updates.send(it) } }
            try {
                assertEquals("initial", updates.receive())
                SwingDispatch.call { document.insertString(document.length, "!", null) }
                assertEquals("initial!", updates.receive())
                SwingDispatch.call { document.remove(document.length - 1, 1) }
                assertEquals("initial", updates.receive())

                SwingDispatch.call { field.document = PlainDocument() }
            } finally {
                collector.cancelAndJoin()
            }
            val remainingOriginalListeners = SwingDispatch.call { document.documentListeners.toSet() }
            assertEquals(emptySet<Any>(), remainingOriginalListeners - originalListeners)
        }
    }
}
