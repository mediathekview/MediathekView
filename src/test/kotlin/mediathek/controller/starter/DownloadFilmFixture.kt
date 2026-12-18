package mediathek.controller.starter

import java.nio.file.Files
import java.nio.file.Path
import mediathek.config.Daten
import mediathek.controller.history.FilmSeenHistoryController
import mediathek.daten.DatenDownload
import mediathek.daten.DatenFilm
import mediathek.daten.DownloadType
import mediathek.gui.tabs.tab_film.table.withSelectedFilm
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.io.TempDir

internal abstract class DownloadFilmFixture {
    @TempDir
    lateinit var dir: Path

    protected fun publishMovie(item: DatenDownload): PublishedDownload {
        val movie = Files.write(Path.of(item.targetPathFileName), ByteArray(400000)).toFile()
        return PublishedDownload(movie, checkNotNull(movie.state()))
    }

    protected fun withQueuedFilm(
        type: DownloadType = DownloadType.DIRECT,
        test: suspend (DatenDownload, Daten) -> Unit,
    ) = withDownloadFilm { selected ->
        val data = Daten()
        val history = FilmSeenHistoryController.writer
        try {
            val item = DatenDownload().apply {
                this.film = selected
                art = type
                targetPath = dir.toString()
                targetPathFileName = dir.resolve("existing.avi").toString()
                downloadUrl = selected.urlNormalQuality
            }
            data.downloads.addDownload(item)
            DownloadStartActions.start(item)
            assertTrue(history.flush())
            assertTrue(selected.isSeenInHistory)
            test(item, data)
        } finally {
            data.downloads.shutdown()
            data.downloads.requestStopForShutdown()
        }
    }

    protected fun loadSubscriptionHistory(data: Daten) {
        data.abos.launchHistoryDataLoading()
        data.abos.waitForHistoryDataLoadingToComplete()
    }

    protected fun withDownloadFilm(test: suspend (DatenFilm) -> Unit) = withSelectedFilm { film ->
        try {
            test(film)
        } finally {
            val writer = FilmSeenHistoryController.writer
            writer.mark(listOf(film), false)
            assertTrue(writer.flush())
        }
    }
}
