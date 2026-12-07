package ca.odell.glazedlists.swing

import ca.odell.glazedlists.EventList
import ca.odell.glazedlists.TransformedList
import ca.odell.glazedlists.gui.TableFormat
import ca.odell.glazedlists.impl.swing.SwingThreadProxyEventList

/** Returns a view that publishes this list's changes on the Swing event dispatch thread. */
fun <E> EventList<E>.swingThreadProxyList(): TransformedList<E, E> =
    SwingThreadProxyEventList(this)

/** Returns whether this list publishes all changes on the Swing event dispatch thread. */
fun EventList<*>?.isSwingThreadProxyList(): Boolean =
    this is SwingThreadProxyEventList<*>

/** Creates a table model backed directly by this list. */
fun <E : Any> EventList<E>.eventTableModel(
    tableFormat: TableFormat<in E>,
): AdvancedTableModel<E> =
    DefaultEventTableModel(this, tableFormat)

/** Creates a table model backed by a Swing-thread proxy of this list. */
fun <E : Any> EventList<E>.eventTableModelWithThreadProxyList(
    tableFormat: TableFormat<in E>,
): AdvancedTableModel<E> =
    DefaultEventTableModel(createSwingThreadProxyList(), true, tableFormat)

/** Creates a list model backed by a Swing-thread proxy of this list. */
fun <E> EventList<E>.eventListModelWithThreadProxyList(): DefaultEventListModel<E> =
    DefaultEventListModel(createSwingThreadProxyList(), true)

/** Creates a combo-box model backed directly by this list. */
fun <E> EventList<E>.eventComboBoxModel(): DefaultEventComboBoxModel<E> =
    DefaultEventComboBoxModel(this)

private fun <E> EventList<E>.createSwingThreadProxyList(): EventList<E> {
    readWriteLock.readLock().lock()
    return try {
        swingThreadProxyList()
    } finally {
        readWriteLock.readLock().unlock()
    }
}
