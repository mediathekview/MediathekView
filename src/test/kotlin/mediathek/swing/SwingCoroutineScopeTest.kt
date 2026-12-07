package mediathek.swing

import kotlinx.coroutines.CompletableDeferred
import kotlinx.coroutines.async
import kotlinx.coroutines.awaitCancellation
import kotlinx.coroutines.isActive
import kotlinx.coroutines.launch
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withTimeout
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import javax.swing.SwingUtilities
import kotlin.time.Duration.Companion.seconds

class SwingCoroutineScopeTest {
    @Test
    fun reattachingReplacesOnlyTheCancelledScope() = runBlocking {
        withTimeout(5.seconds) {
            val lifecycle = SwingDispatch.call { RestartableSwingCoroutineScope() }
            try {
                val initial = lifecycle.scope
                assertFalse(SwingDispatch.call { lifecycle.restartIfCancelled() })
                assertSame(initial, lifecycle.scope)
                val startedOnEdt = CompletableDeferred<Boolean>()
                val child = initial.launch {
                    startedOnEdt.complete(SwingUtilities.isEventDispatchThread())
                    awaitCancellation()
                }
                assertTrue(startedOnEdt.await())

                SwingDispatch.call { lifecycle.cancel() }
                child.join()
                assertTrue(child.isCancelled)
                assertFalse(initial.isActive)

                assertTrue(SwingDispatch.call { lifecycle.restartIfCancelled() })
                val reattached = lifecycle.scope
                assertNotSame(initial, reattached)
                assertTrue(reattached.async { SwingUtilities.isEventDispatchThread() }.await())
                assertFalse(SwingDispatch.call { lifecycle.restartIfCancelled() })
                assertSame(reattached, lifecycle.scope)
            } finally {
                SwingDispatch.call { lifecycle.cancel() }
            }
        }
    }
}
