package mediathek.gui.tabs.tab_film.search

import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test

internal class SearchFieldDataTest {

    @Test
    fun searchThroughDescriptions() {
        var data = SearchFieldData("", SearchControlFieldMode.IRGENDWO)
        assertTrue(data.searchThroughDescriptions())

        data = SearchFieldData("", SearchControlFieldMode.THEMA_TITEL)
        assertFalse(data.searchThroughDescriptions())
    }

    @Test
    fun isEmpty() {
        var data = SearchFieldData("", SearchControlFieldMode.THEMA_TITEL)
        assertTrue(data.isEmpty())

        data = SearchFieldData("test", SearchControlFieldMode.THEMA_TITEL)
        assertFalse(data.isEmpty())
    }

    @Test
    fun evaluateThemaTitel() {
        var data = SearchFieldData("Axel,Prahl", SearchControlFieldMode.THEMA_TITEL)
        var res = data.evaluateThemaTitel()
        assertEquals("axel", res[0])
        assertEquals("prahl", res[1])

        data = SearchFieldData("Axel Prahl", SearchControlFieldMode.THEMA_TITEL)
        res = data.evaluateThemaTitel()
        assertEquals("axel prahl", res[0])
    }

    @Test
    fun searchFieldText() {
        val data = SearchFieldData("testStr", SearchControlFieldMode.THEMA_TITEL)
        assertEquals("testStr", data.searchFieldText)
    }
}
