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

package mediathek.gui.tabs.tab_downloads

import mediathek.controller.starter.DownloadStartInfo
import javax.swing.JLabel
import javax.swing.SwingUtilities

/**
 * Status-bar label rendering one value of a [DownloadStartInfo].
 *
 * The download counters used to be seven separate classes whose listener boilerplate was identical;
 * they differed only in their tooltip and in one formatting expression.
 */
internal class DownloadsInfoLabel(
    startInfoProperty: DownloadStartInfoProperty,
    tooltip: String,
    private val format: (DownloadStartInfo) -> String,
) : JLabel() {
    init {
        toolTipText = tooltip
        startInfoProperty.addStartInfoChangeListener { event ->
            SwingUtilities.invokeLater {
                text = format(event.newValue as DownloadStartInfo)
            }
        }
    }
}

/**
 * The counters shown in the download status bar, in display order.
 *
 * Each formatter keeps the exact wording and the "no values yet" behaviour of the class it replaced.
 */
internal object DownloadsInfoLabels {
    fun total(startInfoProperty: DownloadStartInfoProperty): DownloadsInfoLabel =
        DownloadsInfoLabel(startInfoProperty, "Gesamtzahl aller Downloads") { info ->
            val downloads = info.totalDownloadListEntries
            val deferred = downloads - info.totalStarts
            buildString {
                append("Gesamtdownloads: ")
                append(downloads)
                if (deferred >= 1) {
                    append(" (")
                    append(deferred)
                    append(" zurückgestellt)")
                }
            }
        }

    fun abos(startInfoProperty: DownloadStartInfoProperty): DownloadsInfoLabel =
        DownloadsInfoLabel(startInfoProperty, "Anzahl der Abos in der Liste") { info ->
            if (info.aboCount == 1) "1 Abo" else "${info.aboCount} Abos"
        }

    fun manual(startInfoProperty: DownloadStartInfoProperty): DownloadsInfoLabel =
        DownloadsInfoLabel(startInfoProperty, "Anzahl der manuellen Downloads in der Downloadliste") { info ->
            if (info.downloadCount == 1) "1 Download" else "${info.downloadCount} Downloads"
        }

    fun active(startInfoProperty: DownloadStartInfoProperty): DownloadsInfoLabel =
        DownloadsInfoLabel(startInfoProperty, "Anzahl der aktiven Downloads") { info ->
            if (info.hasValues()) {
                if (info.running == 1) "1 läuft" else "${info.running} laufen"
            } else {
                "0 laufen"
            }
        }

    fun waiting(startInfoProperty: DownloadStartInfoProperty): DownloadsInfoLabel =
        DownloadsInfoLabel(startInfoProperty, "Anzahl der wartenden Downloads") { info ->
            if (info.hasValues()) {
                if (info.initialized == 1) "1 wartet" else "${info.initialized} warten"
            } else {
                ""
            }
        }

    fun finished(startInfoProperty: DownloadStartInfoProperty): DownloadsInfoLabel =
        DownloadsInfoLabel(startInfoProperty, "Anzahl der abgeschlossenen Downloads") { info ->
            if (info.hasValues()) {
                if (info.finished == 1) "1 fertig" else "${info.finished} fertig"
            } else {
                "0 fertig"
            }
        }

    fun failed(startInfoProperty: DownloadStartInfoProperty): DownloadsInfoLabel =
        DownloadsInfoLabel(startInfoProperty, "Anzahl der fehlerhaften Downloads") { info ->
            if (info.hasValues()) "${info.error} fehlerhaft" else "0 fehlerhaft"
        }
}
