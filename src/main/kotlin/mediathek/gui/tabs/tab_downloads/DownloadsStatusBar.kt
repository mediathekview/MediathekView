package mediathek.gui.tabs.tab_downloads

import org.jdesktop.swingx.JXStatusBar

class DownloadsStatusBar(startInfoProperty: DownloadStartInfoProperty) : JXStatusBar() {
    init {
        add(DownloadsInfoLabels.total(startInfoProperty))
        add(DownloadsInfoLabels.abos(startInfoProperty))
        add(DownloadsInfoLabels.manual(startInfoProperty))
        add(DownloadsInfoLabels.active(startInfoProperty))
        add(DownloadsInfoLabels.waiting(startInfoProperty))
        add(DownloadsInfoLabels.finished(startInfoProperty))
        add(DownloadsInfoLabels.failed(startInfoProperty))
    }
}
