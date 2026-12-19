package mediathek.controller.starter

import java.nio.channels.FileChannel
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardOpenOption
import java.time.LocalDateTime
import mediathek.config.CommandLineOptions
import mediathek.controller.DownloadStorage
import mediathek.controller.history.AboHistoryController
import mediathek.controller.history.FilmSeenHistoryController
import mediathek.daten.DownloadSource
import mediathek.daten.DownloadType
import mediathek.gui.dialog.DialogContinueDownload.DownloadResult
import mediathek.tool.FileSpecifier
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.CsvSource
import org.junit.jupiter.params.provider.ValueSource
import org.mockito.Mockito
import picocli.CommandLine

internal class CustomProgramOutputTest : DownloadFilmFixture() {
    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun unrelatedFileCreatedDuringExternalProcessIsPreserved(retry: Boolean) =
        withQueuedFilm(DownloadType.PROGRAM) { item, _ ->
            val file = Path.of(item.targetPathFileName)
            item.programInvocationArray = "custom<>${item.targetPathFileName}"
            item.isRestart = retry
            val run = checkNotNull(item.runtime.runState)
            run.startTime = LocalDateTime.now()
            val process = Mockito.mock(Process::class.java)
            Mockito.`when`(process.exitValue()).thenAnswer {
                if (!Files.exists(file)) Files.writeString(file, "unrelated", StandardOpenOption.CREATE_NEW)
                1
            }
            Mockito.mockConstruction(RuntimeExec::class.java) { runtime, _ ->
                Mockito.`when`(runtime.exec(true)).thenReturn(process)
            }.use {
                ExternalProgramDownload({ error("Unexpected subscription") }, item, {}).runSynchronously()
            }
            assertTrue(run.isError)
            assertEquals("unrelated", Files.readString(file))
        }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun staleExternalDialogCannotChangeTargetOrOverwrite(replace: Boolean) =
        withQueuedFilm(DownloadType.PROGRAM) { item, data ->
            val original = Files.writeString(Path.of(item.targetPathFileName), "original")
            val worker = ExternalProgramDownload({ error("Unexpected subscription") }, item, {})
            if (replace) {
                data.downloads.cancelCaptured(listOf(DownloadRunSelection(item, checkNotNull(item.runtime.runState))))
                DownloadStartActions.start(item)
            } else {
                checkNotNull(item.runtime.runState).requestStop()
            }
            val current = item.runtime.runState
            val invocation = item.programInvocation
            assertTrue(worker.applyDialogChoice(DownloadResult.RESTART_WITH_NEW_NAME, FileSpecifier(dir.toString(), "new.avi")))
            assertTrue(worker.applyDialogChoice(DownloadResult.CONTINUE, null))
            assertSame(current, item.runtime.runState)
            assertEquals(original.toString(), item.targetPathFileName)
            assertEquals(invocation, item.programInvocation)
            assertEquals("original", Files.readString(original))
        }

    @ParameterizedTest
    @ValueSource(strings = ["subtitle", "foreign", "replaced", "cancelled", "detached"])
    fun externalPublicationRequiresCurrentRunAndOwnedOutput(scenario: String) =
        withQueuedFilm(DownloadType.PROGRAM) { item, _ ->
            val cli = CommandLine(CommandLineOptions)
            val target = dir.resolve(if (scenario == "subtitle") "old.srt" else "film.mp4")
            item.targetPathFileName = target.toString()
            item.quelle = DownloadSource.ABO
            item.aboName = "Test"
            item.subtitleUrl = "https://example.invalid/sub.vtt"
            item.programInvocationArray = when (scenario) {
                "subtitle" -> "ffmpeg<>-i<>${item.subtitleUrl}<>-c:s<>srt<>$target"
                "foreign" -> "custom<>$target"
                else -> "ffmpeg<>-i<>${item.downloadUrl}<>-c<>copy<>-bsf:a<>aac_adtstoasc<>$target"
            }
            if (scenario != "foreign") Files.writeString(target, "original")
            val run = checkNotNull(item.runtime.runState)
            run.startTime = LocalDateTime.now()
            val process = Mockito.mock(Process::class.java)
            val bytes = ByteArray(400000) { 17 }
            val history = Mockito.mock(AboHistoryController::class.java)
            Mockito.`when`(process.exitValue()).thenReturn(0)
            try {
                cli.parseArgs("--download-quit")
                Mockito.mockConstruction(RuntimeExec::class.java) { runtime, context ->
                    Mockito.`when`(runtime.exec(true)).thenAnswer {
                        if (scenario == "subtitle") return@thenAnswer null
                        if (scenario == "foreign") Files.write(target, bytes)
                        else {
                            val args = context.arguments()[4] as List<*>
                            Files.write(Path.of(args.last() as String), bytes)
                            when (scenario) {
                                "replaced" -> Files.writeString(target, "another owner")
                                "cancelled" -> run.requestStop()
                                "detached" -> item.runtime.install(DownloadRunState())
                            }
                        }
                        process
                    }
                }.use {
                    ExternalProgramDownload({ history }, item, {}).runSynchronously()
                    assertEquals(1, it.constructed().size)
                }
                assertFalse(run.isFinished)
                Mockito.verifyNoInteractions(history)
                when (scenario) {
                    "foreign" -> assertArrayEquals(bytes, Files.readAllBytes(target))
                    "replaced" -> assertEquals("another owner", Files.readString(target))
                    else -> assertEquals("original", Files.readString(target))
                }
                assertTrue(FilmSeenHistoryController.writer.flush())
                if (scenario != "cancelled") assertFalse(checkNotNull(item.film).isSeenInHistory)
            } finally {
                cli.parseArgs()
            }
        }

    @ParameterizedTest
    @ValueSource(strings = ["untouched", "continued", "replaced", "lateWriter"])
    fun onlySuccessfulAttemptCanContributeCompanions(mode: String) = withQueuedFilm(DownloadType.PROGRAM) { item, _ ->
        val target = Path.of(item.targetPathFileName)
        val companion = dir.resolve("existing.vtt")
        var inherited: FileChannel? = null
        val posix = Files.getFileStore(dir).supportsFileAttributeView("posix")
        val permissions = java.nio.file.attribute.PosixFilePermissions.fromString("rw-r--r--")
        item.programInvocationArray = "custom<>$target"
        item.isRestart = true
        val run = checkNotNull(item.runtime.runState)
        run.startTime = LocalDateTime.now()
        Mockito.mockConstruction(RuntimeExec::class.java) { runtime, context ->
            val output = Path.of((context.arguments()[4] as List<*>).last() as String)
            val subtitle = output.resolveSibling(companion.fileName)
            val first = context.count == 1
            val process = Mockito.mock(Process::class.java)
            Mockito.`when`(process.exitValue()).thenReturn(if (first) 1 else 0)
            Mockito.`when`(runtime.exec(true)).thenAnswer {
                if (first) {
                    Files.writeString(output, "broken")
                    Files.writeString(subtitle, "first")
                    if (posix) {
                        Files.setPosixFilePermissions(output, permissions)
                        Files.setPosixFilePermissions(subtitle, permissions)
                    }
                    if (mode == "lateWriter") inherited = FileChannel.open(subtitle, StandardOpenOption.APPEND)
                } else {
                    Files.write(output, ByteArray(400000))
                    when (mode) {
                        "lateWriter" -> checkNotNull(inherited).use { it.write(java.nio.ByteBuffer.wrap(byteArrayOf(1))) }
                        "continued" -> Files.writeString(subtitle, " plus second", StandardOpenOption.APPEND)
                        "replaced" -> Files.writeString(subtitle, "new subtitle")
                    }
                }
                process
            }
        }.use {
            ExternalProgramDownload({ error("Unexpected subscription") }, item, {}).runSynchronously()
            assertEquals(2, it.constructed().size)
        }
        assertTrue(run.isFinished)
        if (posix) {
            assertEquals(permissions, Files.getPosixFilePermissions(target))
            if (mode == "continued") assertEquals(permissions, Files.getPosixFilePermissions(companion))
        }
        when (mode) {
            "untouched", "lateWriter" -> assertFalse(Files.exists(companion))
            "continued" -> assertEquals("first plus second", Files.readString(companion))
            else -> assertEquals("new subtitle", Files.readString(companion))
        }
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertTrue(checkNotNull(item.film).isSeenInHistory)
    }

    @ParameterizedTest
    @CsvSource("false,dot,false", "false,dot,true", "true,dot,false", "true,dot,true",
        "true,star,false", "true,star,true", "true,cover,false", "true,cover,true",
        "true,named,false", "true,named,true", "false,named,false", "false,cover,true",
        "true,attached,false", "true,attached,true",
        "true,attachedPath,false", "true,attachedPath,true", "false,attachedPath,true",
        "true,attachedDot,false", "true,attachedDot,true")
    fun mixedMovieAndCustomCompanionSurviveStorage(restore: Boolean, mode: String, fail: Boolean) =
        withQueuedFilm(DownloadType.PROGRAM) { original, _ ->
            val movie = dir.resolve("mixed movie.avi")
            val suffix = if (mode == "cover") "-cover.jpg" else ".nfo"
            val companion = Path.of("$movie$suffix")
            if (fail) Files.writeString(companion, "independent")
            original.targetFileName = movie.fileName.toString()
            original.targetPathFileName = movie.toString()
            val switches = when (mode) {
                "star" -> "--save %f ** %a/./%b.nfo"
                "cover" -> "--save %f %a/%b **-cover.jpg"
                "named" -> "--save %f ** side=**.nfo"
                "attached" -> "--save %f -o** side=**.nfo"
                "attachedPath" -> "--save %f ** -o%a/%b.nfo"
                "attachedDot" -> "--save %f -o%a/%b -s%a/./%b.nfo"
                else -> "--save %f %a/%b **.nfo"
            }
            val program = mediathek.daten.DatenProg("save", "custom", switches)
            (val commandArray, val outputTemplate) = DownloadProgramInvocationBuilder.build(
                DownloadType.PROGRAM, program,
                DownloadInvocationRequest(original.downloadUrl, "", original.targetPath, original.targetFileName,
                    movie.toString(), "", ""),
            )
            original.programInvocationArray = commandArray
            if (mode == "star") {
                original.pSet = mediathek.daten.DatenPset("custom").apply { addProg(program) }
                original.programName = program.name
                assertTrue(original.outputTemplate.isEmpty())
            } else original.outputTemplate = outputTemplate
            val film = checkNotNull(original.film)
            val item = if (restore) {
                val path = dir.resolve("downloads.json")
                DownloadStorage.write(path, listOf(original))
                checkNotNull(original.runtime.runState).markError()
                DownloadStorage.read(path).single().also {
                    assertEquals(outputTemplate, it.outputTemplate)
                    it.film = film
                    DownloadStartActions.start(it)
                }
            } else original
            val run = checkNotNull(item.runtime.runState)
            run.startTime = LocalDateTime.now()
            Mockito.mockConstruction(RuntimeExec::class.java) { runtime, context ->
                val args = context.arguments()[4] as List<*>
                val primary = args[3] as String
                if (mode == "attached" || mode == "attachedDot") assertTrue(primary.startsWith("-o"))
                val output = Path.of(primary.removePrefix("-o"))
                val prefix = when (mode) {
                    "named", "attached" -> "side="
                    "attachedPath" -> "-o"
                    "attachedDot" -> "-s"
                    else -> ""
                }
                assertEquals("$prefix$output$suffix", args[4])
                val extra = Path.of((args[4] as String).removePrefix(prefix))
                assertNotEquals(movie, output)
                val process = Mockito.mock(Process::class.java)
                Mockito.`when`(process.exitValue()).thenReturn(if (fail) 1 else 0)
                Mockito.`when`(runtime.exec(true)).thenAnswer {
                    Files.write(output, ByteArray(400000))
                    Files.writeString(extra, "new")
                    assertFalse(Files.exists(movie))
                    process
                }
            }.use {
                ExternalProgramDownload({ error("Unexpected subscription") }, item, {}).runSynchronously()
                assertEquals(1, it.constructed().size)
            }
            assertEquals(!fail, run.isFinished)
            assertEquals(!fail, Files.exists(movie))
            assertEquals(if (fail) "independent" else "new", Files.readString(companion))
            assertEquals(commandArray, item.programInvocationArray)
            assertTrue(FilmSeenHistoryController.writer.flush())
            assertEquals(!fail, film.isSeenInHistory)
            FilmSeenHistoryController().use { assertEquals(!fail, it.hasBeenSeen(film)) }
        }

    @ParameterizedTest
    @ValueSource(strings = ["mixed", "named", "restored", "failed", "dot", "relative", "alias", "config",
        "case", "unicode", "url", "missing", "nfo", "nfoFailure", "starNfo"])
    fun mixedCompanionArgumentsStayPrivate(mode: String) = withQueuedFilm(DownloadType.PROGRAM) { item, _ ->
        val target = dir.resolve(if (mode == "unicode") "café.avi" else if (mode in setOf("case", "url")) "video.avi" else "my video.avi")
        val extension = if ("nfo" in mode.lowercase()) "nfo" else "vtt"
        val companion = Path.of("$target.$extension")
        val failed = mode in setOf("failed", "case", "unicode", "nfoFailure")
        if (failed) Files.writeString(companion, "original")
        val aliasName = if (mode == "unicode") "cafe\u0301.avi" else "VIDEO.avi"
        val aliasPath = dir.resolve("$aliasName.vtt")
        val url = "https://example.invalid/path/" + target.fileName + ".vtt"
        item.subtitleUrl = url
        item.targetFileName = target.fileName.toString()
        item.targetPathFileName = target.toString()
        val named = if (mode == "named") "--subtitle=" else ""
        val outputArg = when (mode) {
            "case", "unicode" -> "%a/$aliasName.vtt"
            "url" -> "%u"
            "missing" -> "%a/missing/%b.vtt"
            "nfo", "nfoFailure" -> "%a/./%b.nfo"
            "starNfo" -> "**.nfo"
            "dot" -> "%a/./%b.vtt"
            "relative" -> {
                if (dir.root != Path.of("").toAbsolutePath().root) return@withQueuedFilm
                Path.of("").toAbsolutePath().relativize(dir).toString() + "/%b.vtt"
            }
            "alias" -> {
                val alias = dir.resolve("alias")
                org.junit.jupiter.api.Assumptions.assumeTrue(runCatching { Files.createSymbolicLink(alias, dir) }.isSuccess)
                "%a/alias/%b.vtt"
            }
            else -> "${named}%a/%b.vtt"
        }
        val program = mediathek.daten.DatenProg("save", "custom",
            "--url %f ** $outputArg %a/preset.txt --config=%a/%b.json -i %a/%b.srt")
        (val commandArray, val outputTemplate) = DownloadProgramInvocationBuilder.build(
            DownloadType.PROGRAM, program,
            DownloadInvocationRequest(item.downloadUrl, "", item.targetPath, item.targetFileName, target.toString(), "", url),
        )
        item.programInvocationArray = commandArray
        if (mode != "restored" && mode != "config") item.outputTemplate = outputTemplate
        val run = checkNotNull(item.runtime.runState)
        run.startTime = LocalDateTime.now()
        Mockito.mockConstruction(RuntimeExec::class.java) { runtime, context ->
            val args = context.arguments()[4] as List<*>
            val output = Path.of(args[3] as String)
            val value = (args[4] as String).removePrefix(named)
            val subtitle = when (mode) {
                "url" -> { assertEquals(url, value); null }
                "missing" -> { assertEquals("$dir/missing/" + target.fileName + ".vtt", value); null }
                else -> {
                    val distinct = mode in setOf("case", "unicode") && !Files.exists(aliasPath)
                    val expected = if (distinct) aliasPath else Path.of("$output.$extension")
                    assertEquals(expected, Path.of(value))
                    expected
                }
            }
            assertNotEquals(target, output)
            assertEquals("$dir/preset.txt", args[5])
            assertEquals("--config=$dir/${target.fileName}.json", args[6])
            assertEquals("$dir/${target.fileName}.srt", args[8])
            val process = Mockito.mock(Process::class.java)
            Mockito.`when`(process.exitValue()).thenReturn(if (failed) 1 else 0)
            Mockito.`when`(runtime.exec(true)).thenAnswer {
                subtitle?.let { Files.writeString(it, "new") }
                Files.write(output, ByteArray(400000))
                process
            }
        }.use {
            ExternalProgramDownload({ error("Unexpected subscription") }, item, {}).runSynchronously()
            assertEquals(1, it.constructed().size)
        }
        assertEquals(!failed, run.isFinished)
        if (mode in setOf("url", "missing")) assertFalse(Files.exists(companion))
        else assertEquals(if (failed) "original" else "new", Files.readString(companion))
        assertEquals(commandArray, item.programInvocationArray)
    }

    @ParameterizedTest
    @ValueSource(strings = ["split", "restored", "named", "companion", "existing", "reserved", "preset", "splitPreset"])
    fun customPsetStagesOnlyOutputAndProtectsCompanions(mode: String) = withQueuedFilm(DownloadType.PROGRAM) { item, _ ->
        val target = dir.resolve("my video.avi")
        item.targetFileName = target.fileName.toString()
        item.targetPathFileName = target.toString()
        val split = mode in setOf("split", "named", "restored", "splitPreset")
        val switches = when (mode) {
            "named" -> "--url %f --dir=%a --name=%b"
            "preset" -> "--url %f ** %a/preset.txt"
            "splitPreset" -> "--url %f %a %b --config=%a/preset.txt"
            "split", "restored" -> "--url %f %a %b"
            else -> "--url %f **"
        }
        val program = mediathek.daten.DatenProg("save", "custom", switches)
        (val commandArray, val outputTemplate) = DownloadProgramInvocationBuilder.build(
            DownloadType.PROGRAM, program,
            DownloadInvocationRequest(item.downloadUrl, "", item.targetPath, item.targetFileName, target.toString(), "", ""),
        )
        item.programInvocationArray = commandArray
        if (mode != "restored" && mode != "config") item.outputTemplate = outputTemplate
        val companion = dir.resolve("my video.avi.vtt")
        val owner = DownloadReservation(companion.toFile(), DownloadRunState())
        if (mode == "reserved") assertTrue(owner.acquire())
        if (mode == "existing") Files.writeString(companion, "original")
        val run = checkNotNull(item.runtime.runState)
        run.startTime = LocalDateTime.now()
        try {
            Mockito.mockConstruction(RuntimeExec::class.java) { runtime, context ->
                val args = (context.arguments()[4] as List<*>).map { it as String }
                assertEquals(listOf("custom", "--url", item.downloadUrl), args.take(3))
                val output = if (split) Path.of(args[3].removePrefix("--dir="), args[4].removePrefix("--name="))
                    else Path.of(args[3])
                if (mode == "preset") assertEquals("$dir/preset.txt", args.last())
                if (mode == "splitPreset") assertEquals("--config=$dir/preset.txt", args.last())
                assertNotEquals(target.parent, output.parent)
                assertEquals(target.fileName, output.fileName)
                val process = Mockito.mock(Process::class.java)
                Mockito.`when`(runtime.exec(true)).thenAnswer {
                    Files.write(output, ByteArray(400000))
                    Files.writeString(output.resolveSibling(companion.fileName), "subtitle")
                    process
                }
            }.use {
                ExternalProgramDownload({ error("Unexpected subscription") }, item, {}).runSynchronously()
                assertEquals(1, it.constructed().size)
            }
            assertTrue(run.isFinished)
            assertEquals(400000L, Files.size(target))
            assertEquals(commandArray, item.programInvocationArray)
            when (mode) {
                "reserved" -> assertFalse(Files.exists(companion))
                "existing" -> assertEquals("original", Files.readString(companion))
                else -> {
                    assertEquals("subtitle", Files.readString(companion))
                    assertEquals(2L, Files.list(dir).use { it.count() })
                }
            }
            assertTrue(FilmSeenHistoryController.writer.flush())
            assertTrue(checkNotNull(item.film).isSeenInHistory)
        } finally {
            owner.releaseAfter(null)
        }
    }

    @ParameterizedTest
    @ValueSource(booleans = [false, true])
    fun customDownloaderRemainsTheDownloadCommandOnly(metadata: Boolean) = withQueuedFilm(DownloadType.PROGRAM) { item, _ ->
        val custom = Files.createFile(dir.resolve("custom-downloader.exe"))
        val ffmpeg = Files.createFile(dir.resolve("ffmpeg.exe"))
        for (path in listOf(custom, ffmpeg)) assertTrue(path.toFile().setExecutable(true))
        val target = dir.resolve("custom.mp4")
        item.targetPathFileName = target.toString()
        item.pSet = mediathek.daten.DatenPset("custom").apply {
            addProg(mediathek.daten.DatenProg("save", custom.toString(), "--save %f **"))
        }
        item.programName = "save"
        val command = "$custom<>--save<>${item.downloadUrl}<>$target"
        item.programInvocationArray = command
        item.isMp4Metadata = metadata
        // Keep this test independent of installed programs. The resolver is
        // exercised below, and an empty tag set requires no actual remux.
        item.title = ""
        assertTrue(Mp4Metadata.defaultFor(item).isEmpty())
        val run = checkNotNull(item.runtime.runState)
        run.startTime = LocalDateTime.now()
        assertNull(FfmpegExecutableResolver.resolve(item, custom.toString()) { custom })
        assertEquals(ffmpeg, FfmpegExecutableResolver.resolve(item, ffmpeg.toString()) { null })
        assertEquals(ffmpeg, FfmpegExecutableResolver.resolve(item, "") { ffmpeg })
        Mockito.mockConstruction(RuntimeExec::class.java) { runtime, context ->
            val args = context.arguments()[4] as List<*>
            assertEquals(listOf(custom.toString(), "--save", item.downloadUrl), args.dropLast(1))
            val process = Mockito.mock(Process::class.java)
            Mockito.`when`(runtime.exec(true)).thenAnswer {
                Files.write(Path.of(args.last() as String), ByteArray(400000))
                process
            }
        }.use {
            ExternalProgramDownload({ error("Unexpected subscription") }, item, {}).runSynchronously()
            assertEquals(1, it.constructed().size)
        }
        assertTrue(run.isFinished)
        assertEquals(command, item.programInvocationArray)
        assertEquals(400000L, Files.size(target))
        assertTrue(FilmSeenHistoryController.writer.flush())
        assertTrue(checkNotNull(item.film).isSeenInHistory)
    }

    @Test
    fun rejectedExternalReservationCannotReplaceInfoFile() = withQueuedFilm(DownloadType.PROGRAM) { item, _ ->
        item.targetFileName = "existing.avi"
        item.programInvocationArray = "custom<>${item.targetPathFileName}"
        item.isInfoFile = true
        val info = Files.writeString(dir.resolve("existing.txt"), "original")
        val owner = DownloadReservation(Path.of(item.targetPathFileName).toFile(), DownloadRunState())
        val cli = CommandLine(CommandLineOptions)
        val run = checkNotNull(item.runtime.runState)
        run.startTime = LocalDateTime.now()
        try {
            cli.parseArgs("--download-quit")
            assertTrue(owner.acquire())
            ExternalProgramDownload({ error("Unexpected subscription") }, item, {}).runSynchronously()
            assertTrue(run.isError)
            assertNull(run.process)
            assertEquals("original", Files.readString(info))
        } finally {
            owner.releaseAfter(null)
            cli.parseArgs()
        }
    }
}
