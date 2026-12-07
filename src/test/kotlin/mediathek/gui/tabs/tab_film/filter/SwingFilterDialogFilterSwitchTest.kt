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

package mediathek.gui.tabs.tab_film.filter

import mediathek.gui.tabs.tab_film.filter.SwingFilterDialogTestFixture.assumeUiAvailable
import mediathek.gui.tabs.tab_film.filter.SwingFilterDialogTestFixture.createDialogSetup
import mediathek.gui.tabs.tab_film.filter.SwingFilterDialogTestFixture.lockCurrentFilterCheckBox
import mediathek.gui.tabs.tab_film.filter.SwingFilterDialogTestFixture.onEdt
import mediathek.gui.tabs.tab_film.filter.SwingFilterDialogTestFixture.showNewOnlyCheckBox
import mediathek.gui.tabs.tab_film.filter.SwingFilterDialogTestFixture.triggerAddNewFilter
import mediathek.gui.tabs.tab_film.filter.SwingFilterDialogTestFixture.triggerCloneCurrentFilter
import mediathek.gui.tabs.tab_film.filter.SwingFilterDialogTestFixture.triggerDeleteCurrentFilter
import mediathek.gui.tabs.tab_film.filter.SwingFilterDialogTestFixture.triggerRenameCurrentFilter
import mediathek.gui.tabs.tab_film.filter.SwingFilterDialogTestFixture.triggerResetCurrentFilter
import mediathek.gui.tabs.tab_film.filter.SwingFilterDialogTestFixture.zeitraumSpinnerValue
import mediathek.tool.FilterDTO
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import kotlin.time.Duration.Companion.milliseconds
import kotlin.time.measureTime

internal class SwingFilterDialogFilterSwitchTest {

    @Test
    fun `combo box switch does not wait for theme catalog scan on EDT`() {
        assumeUiAvailable()

        val scanStarted = CountDownLatch(1)
        val releaseScan = CountDownLatch(1)
        (val comboBox, val secondFilter, val controller, val dialog, val model) = createDialogSetup {
            scanStarted.countDown()
            releaseScan.await(5, TimeUnit.SECONDS)
            emptyList()
        }

        try {
            assertTrue(scanStarted.await(2, TimeUnit.SECONDS))

            val elapsed = measureTime {
                onEdt {
                    comboBox.selectedItem = secondFilter
                }
            }

            assertTrue(elapsed < 500.milliseconds, "filter switch blocked the EDT for $elapsed")
            assertEquals(secondFilter, controller.currentFilter())
        } finally {
            releaseScan.countDown()
            onEdt {
                dialog.dispose()
                model.close()
            }
        }
    }

    @Test
    fun `combo box switch applies selected filter and requests table reload`() {
        assumeUiAvailable()

        (
            val secondFilter,
            val setupComboBox = comboBox,
            val setupController = controller,
            val setupReloadRequester = reloadRequester,
            val setupDialog = dialog,
            val setupModel = model,
        ) = createDialogSetup()

        try {
            onEdt {
                setupComboBox.selectedItem = secondFilter
            }
            onEdt {}

            assertEquals(secondFilter, setupController.currentFilter())
            assertEquals(true, setupController.state().showNewOnly)
            assertEquals(1, setupReloadRequester.tableReloadRequests)
            assertEquals(0, setupReloadRequester.zeitraumReloadRequests)
        } finally {
            onEdt {
                setupDialog.dispose()
                setupModel.close()
            }
        }
    }

    @Test
    fun `combo box switch to zeitraum filter requests zeitraum reload`() {
        assumeUiAvailable()

        (
            val zeitraumFilter,
            val setupComboBox = comboBox,
            val setupController = controller,
            val setupReloadRequester = reloadRequester,
            val setupDialog = dialog,
            val setupModel = model,
        ) = createDialogSetup()

        try {
            onEdt {
                setupComboBox.selectedItem = zeitraumFilter
            }
            onEdt {}

            assertEquals(zeitraumFilter, setupController.currentFilter())
            assertEquals("7", setupController.state().zeitraum)
            assertEquals(0, setupReloadRequester.tableReloadRequests)
            assertEquals(1, setupReloadRequester.zeitraumReloadRequests)
        } finally {
            onEdt {
                setupDialog.dispose()
                setupModel.close()
            }
        }
    }

    @Test
    fun `adding a filter and selecting it updates dialog state without duplicate reload`() {
        assumeUiAvailable()

        (val reloadRequester, val controller, val model, val comboBox, val dialog) = createDialogSetup()

        try {
            val tableReloadsBeforeAdd = reloadRequester.tableReloadRequests
            val addedFilter = when (val result = controller.addFilter("Added Filter")) {
                is FilmFilterController.AddFilterResult.Added -> result.filter
                FilmFilterController.AddFilterResult.NameAlreadyExists -> error("filter name unexpectedly existed")
            }

            onEdt {
                model.selectedItem = addedFilter
            }
            onEdt {}

            assertEquals(addedFilter, controller.currentFilter())
            assertEquals(addedFilter, comboBox.selectedItem)
            assertEquals(tableReloadsBeforeAdd, reloadRequester.tableReloadRequests)
        } finally {
            onEdt {
                dialog.dispose()
                model.close()
            }
        }
    }

    @Test
    fun `adding a filter from a zeitraum-limited selection resets zeitraum to unlimited`() {
        assumeUiAvailable()

        val setup = createDialogSetup()

        try {
            onEdt {
                setup.comboBox.selectedItem = setup.zeitraumFilter
            }
            onEdt {}

            onEdt {
                triggerAddNewFilter(setup, "Fresh Filter")
            }
            onEdt {}

            assertEquals("Fresh Filter", setup.controller.currentFilter().name)
            assertEquals(ZeitraumSpinner.INFINITE_TEXT, setup.controller.state().zeitraum)
            assertEquals(ZeitraumSpinner.INFINITE_VALUE, zeitraumSpinnerValue(setup.dialog))
            assertEquals(0, setup.reloadRequester.tableReloadRequests)
            assertEquals(2, setup.reloadRequester.zeitraumReloadRequests)
        } finally {
            onEdt {
                setup.dialog.dispose()
                setup.model.close()
            }
        }
    }

    @Test
    fun `cloning current filter copies state and selects cloned filter`() {
        assumeUiAvailable()

        (val comboBox, val zeitraumFilter, val dialog, val controller, val reloadRequester, val model) = createDialogSetup()

        try {
            onEdt {
                comboBox.selectedItem = zeitraumFilter
            }
            onEdt {}

            onEdt {
                triggerCloneCurrentFilter(dialog)
            }
            onEdt {}

            assertEquals("Filter 3 Kopie", controller.currentFilter().name)
            assertEquals("7", controller.state().zeitraum)
            assertEquals(controller.currentFilter(), comboBox.selectedItem)
            assertEquals(1, reloadRequester.tableReloadRequests)
            assertEquals(1, reloadRequester.zeitraumReloadRequests)
        } finally {
            onEdt {
                dialog.dispose()
                model.close()
            }
        }
    }

    @Test
    fun `deleting current filter updates combo box selection`() {
        assumeUiAvailable()

        (val comboBox, val secondFilter, val reloadRequester, val dialog, val controller, val model) = createDialogSetup()

        try {
            onEdt {
                comboBox.selectedItem = secondFilter
            }
            onEdt {}

            val tableReloadsBeforeDelete = reloadRequester.tableReloadRequests
            val zeitraumReloadsBeforeDelete = reloadRequester.zeitraumReloadRequests

            onEdt {
                triggerDeleteCurrentFilter(dialog)
            }
            onEdt {}

            assertEquals("Filter 1", controller.currentFilter().name)
            assertEquals(controller.currentFilter(), comboBox.selectedItem)
            assertFalse(controller.availableFilters().any { it == secondFilter })
            assertEquals(tableReloadsBeforeDelete + 1, reloadRequester.tableReloadRequests)
            assertEquals(zeitraumReloadsBeforeDelete, reloadRequester.zeitraumReloadRequests)
        } finally {
            onEdt {
                dialog.dispose()
                model.close()
            }
        }
    }

    @Test
    fun `renaming current filter updates selected combo box entry`() {
        assumeUiAvailable()

        (val controller, val comboBox, val dialog, val model) = createDialogSetup()

        try {
            val renameResult = controller.renameCurrentFilter("Renamed Filter 1")
            onEdt {}

            assertEquals(FilmFilterController.RenameFilterResult.Renamed, renameResult)
            assertEquals("Renamed Filter 1", controller.currentFilter().name)
            assertEquals("Renamed Filter 1", (comboBox.selectedItem as FilterDTO).name)
        } finally {
            onEdt {
                dialog.dispose()
                model.close()
            }
        }
    }

    @Test
    fun `rename current filter action updates selected combo box entry`() {
        assumeUiAvailable()

        val setup = createDialogSetup()

        try {
            onEdt {
                triggerRenameCurrentFilter(setup, "Renamed Via Action")
            }
            onEdt {}

            assertEquals("Renamed Via Action", setup.controller.currentFilter().name)
            assertEquals("Renamed Via Action", (setup.comboBox.selectedItem as FilterDTO).name)
        } finally {
            onEdt {
                setup.dialog.dispose()
                setup.model.close()
            }
        }
    }

    @Test
    fun `reset current filter action resets selected filter state and keeps selection`() {
        assumeUiAvailable()

        (val comboBox, val secondFilter, val controller, val reloadRequester, val dialog, val model) = createDialogSetup()

        try {
            onEdt {
                comboBox.selectedItem = secondFilter
            }
            onEdt {}

            assertEquals(true, controller.state().showNewOnly)
            val tableReloadsBeforeReset = reloadRequester.tableReloadRequests
            val zeitraumReloadsBeforeReset = reloadRequester.zeitraumReloadRequests

            onEdt {
                triggerResetCurrentFilter(dialog)
            }
            onEdt {}

            assertEquals(secondFilter, controller.currentFilter())
            assertEquals(secondFilter, comboBox.selectedItem)
            assertEquals(false, controller.state().showNewOnly)
            assertEquals(tableReloadsBeforeReset + 1, reloadRequester.tableReloadRequests)
            assertEquals(zeitraumReloadsBeforeReset, reloadRequester.zeitraumReloadRequests)
        } finally {
            onEdt {
                dialog.dispose()
                model.close()
            }
        }
    }

    @Test
    fun `reset current filter action restores saved values after a live checkbox edit`() {
        assumeUiAvailable()

        (val controller, val dialog, val reloadRequester, val model) = createDialogSetup()

        try {
            assertEquals(false, controller.state().showNewOnly)

            onEdt {
                showNewOnlyCheckBox(dialog).doClick()
            }
            onEdt {}

            assertEquals(true, controller.state().showNewOnly)
            val tableReloadsBeforeReset = reloadRequester.tableReloadRequests
            val zeitraumReloadsBeforeReset = reloadRequester.zeitraumReloadRequests

            onEdt {
                triggerResetCurrentFilter(dialog)
            }
            onEdt {}

            assertEquals("Filter 1", controller.currentFilter().name)
            assertEquals(false, controller.state().showNewOnly)
            assertEquals(tableReloadsBeforeReset + 1, reloadRequester.tableReloadRequests)
            assertEquals(zeitraumReloadsBeforeReset, reloadRequester.zeitraumReloadRequests)
        } finally {
            onEdt {
                dialog.dispose()
                model.close()
            }
        }
    }

    @Test
    fun `locked dialog applies checkbox change without persisting it to selected filter`() {
        assumeUiAvailable()

        (val controller, val dialog, val comboBox, val secondFilter, val model) = createDialogSetup()

        try {
            assertFalse(controller.state().showNewOnly)

            onEdt {
                lockCurrentFilterCheckBox(dialog).doClick()
                showNewOnlyCheckBox(dialog).doClick()
            }
            onEdt {}

            assertTrue(controller.areCurrentFilterChangesLocked())
            assertTrue(controller.state().showNewOnly)

            onEdt {
                comboBox.selectedItem = secondFilter
            }
            onEdt {}
            onEdt {
                comboBox.selectedItem = controller.availableFilters().first()
            }
            onEdt {}

            assertFalse(controller.state().showNewOnly)
        } finally {
            onEdt {
                dialog.dispose()
                model.close()
            }
        }
    }

    @Test
    fun `lock checkbox follows persisted state of selected filter`() {
        assumeUiAvailable()

        (val dialog, val controller, val comboBox, val secondFilter, val model) = createDialogSetup()

        try {
            onEdt {
                lockCurrentFilterCheckBox(dialog).doClick()
            }
            onEdt {}

            assertTrue(controller.areCurrentFilterChangesLocked())

            onEdt {
                comboBox.selectedItem = secondFilter
            }
            onEdt {}

            assertFalse(controller.areCurrentFilterChangesLocked())
            assertFalse(lockCurrentFilterCheckBox(dialog).isSelected)

            onEdt {
                comboBox.selectedItem = controller.availableFilters().first()
            }
            onEdt {}

            assertTrue(controller.areCurrentFilterChangesLocked())
            assertTrue(lockCurrentFilterCheckBox(dialog).isSelected)
        } finally {
            onEdt {
                dialog.dispose()
                model.close()
            }
        }
    }
}
