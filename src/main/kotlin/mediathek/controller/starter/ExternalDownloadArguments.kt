package mediathek.controller.starter

import mediathek.daten.DatenDownload
import mediathek.daten.DownloadType
import mediathek.tool.ProcessCommandUtils
import java.io.File
import java.io.IOException
import java.nio.file.Files
import java.nio.file.Path

/** One worker's command and companion paths, retained across its retries. */
internal class ExternalDownloadArguments(private val datenDownload: DatenDownload) {
    private val explicitCompanions = mutableSetOf<Path>()

    fun isCompanion(source: Path, prefix: String): Boolean {
        val name = source.fileName.toString()
        return source in explicitCompanions ||
            name.startsWith(prefix) && name.substringAfterLast('.').lowercase() in COMPANION_EXTENSIONS
    }

    fun isSubtitleOnlyInvocation(file: File): Boolean {
        val subtitleUrl = datenDownload.subtitleUrl
        if (datenDownload.art != DownloadType.PROGRAM || datenDownload.isDownloadManager ||
            subtitleUrl.isBlank() || subtitleUrl == datenDownload.downloadUrl ||
            file.extension.lowercase() !in SUBTITLE_EXTENSIONS
        ) return false

        // Inspect the executed command so restored downloads and manual edits follow the same rule.
        val args = invocationArguments()
        if (args.size < 4 || !ProcessCommandUtils.isFfmpeg(args.first()) ||
            args.last().removeSurrounding("\"") != datenDownload.targetPathFileName
        ) return false
        val inputIndex = args.indices.singleOrNull { args[it] == "-i" } ?: return false
        return args.getOrNull(inputIndex + 1) == subtitleUrl
    }

    fun invocationArguments() = datenDownload.programInvocationArray.split(RuntimeExec.TRENNER_PROG_ARRAY)
        .takeIf { it.size > 1 } ?: ProcessCommandUtils.tokenizeCommand(datenDownload.programInvocation).asList()

    fun writesFreshOutput(args: List<String>): Boolean {
        val program = args.firstOrNull() ?: return false
        if (ProcessCommandUtils.isFfmpeg(program)) return true
        return File(program).name.lowercase().removeSuffix(".exe") == "curl" &&
            args.none { it.startsWith("-C") || it.startsWith("--continue-at") || it == "--config" || it.startsWith("-K") }
    }

    private fun isInput(args: List<String>, index: Int): Boolean {
        val argument = args[index]
        val option = if (argument.startsWith("-") && '=' in argument) argument.substringBefore('=')
            else args[index - 1]
        return option in INPUT_OPTIONS
    }

    // Mixed templates can use ** for the movie and %a/%b.vtt for a
    // companion. Match the expanded path, including in restored commands.
    // Other %a paths may be inputs (for example a preset).
    private fun stageCompanionArgument(
        argument: String,
        file: File,
        output: Path,
        derived: Boolean,
        matchesBasename: (String) -> Boolean,
    ): String? {
        val value = if ((derived || argument.startsWith("-")) && '=' in argument &&
            '/' !in argument.substringBefore('=') && '\\' !in argument.substringBefore('=')
        ) argument.substringAfter('=') else argument
        val path = value.removeSurrounding("\"")
        if ("://" in path) return null
        val candidate = try {
            Path.of(path).toAbsolutePath()
        } catch (_: java.nio.file.InvalidPathException) {
            return null
        }
        val name = candidate.fileName?.toString() ?: return null
        if (!derived && name.substringAfterLast('.').lowercase() !in COMPANION_EXTENSIONS) return null
        val boundary = if (name.startsWith(file.name + ".") ||
            derived && name.startsWith(file.name) && name.length > file.name.length
        ) file.name.length else {
            name.indices.firstOrNull { i ->
                i > 0 && name[i] == '.' && matchesBasename(name.substring(0, i))
            } ?: return null
        }
        val parent = file.toPath().toAbsolutePath().parent
        if (candidate.parent != parent) {
            try {
                if (!Files.isSameFile(candidate.parent, parent)) return null
            } catch (_: java.nio.file.NoSuchFileException) {
                return null
            }
        }
        val staged = Path.of("$output" + name.substring(boundary))
        if (derived) explicitCompanions.add(staged)
        return argument.replace(path, staged.toString())
    }

    fun stage(
        args: List<String>,
        file: File,
        output: Path,
        matchesBasename: (String) -> Boolean,
    ): List<String> {
        val template = datenDownload.outputTemplate.ifEmpty {
            datenDownload.pSet?.listeProg?.firstOrNull { it.name == datenDownload.programName }
                ?.programmAufrufArray?.split(RuntimeExec.TRENNER_PROG_ARRAY).orEmpty()
        }
        val target = file.path
        val directory = datenDownload.targetPath
        fun expand(token: String) = token.replace("**", target).expandOutputPath(directory, file.name)

        val staged = args.toMutableList()
        var movieFound = false
        for (i in 1 until args.size) {
            if (isInput(args, i)) continue
            val token = template.getOrNull(i)?.takeIf { template.size == args.size }
            if (token in INPUT_PLACEHOLDERS) continue
            // A saved command can predate the current PSet. Only trust a placeholder
            // when its expansion reproduces this exact argument.
            val derived = token?.takeIf {
                ("**" in it || "%b" in it) && "://" !in args[i] && expand(it) == args[i]
            }
            if (derived != null) {
                // Match the output span inside the validated template, not the
                // option syntax around it. -o%a/%b and -o** are equivalent.
                val normalized = derived.replace(OUTPUT_PATH_PLACEHOLDER, "**")
                if ("**" in normalized) {
                    val suffix = expand(normalized.substringAfterLast("**")).removeSuffix("\"")
                    if (suffix.isEmpty() || suffix == "}" || suffix == "\"}") {
                        movieFound = true
                    } else if ('/' !in suffix && '\\' !in suffix) {
                        explicitCompanions.add(Path.of("$output$suffix"))
                    }
                    staged[i] = normalized.split("**").joinToString(output.toString(), transform = ::expand)
                    continue
                }
            }
            stageCompanionArgument(args[i], file, output, derived != null, matchesBasename)?.let {
                staged[i] = it
            }
        }
        if (movieFound) return staged
        fun argument(value: String): Int? = args.indices.singleOrNull { i ->
            i > 0 && !isInput(args, i) && (args[i].removeSurrounding("\"") == value ||
                args[i].endsWith("=$value") || args[i].endsWith("=\"$value\"") ||
                args[i].contains("dst=$value}") || args[i].contains("dst=\"$value\"}"))
        }
        val full = argument(target)
        val split = if (full == null && directory.isNotBlank() && argument(file.name) != null) argument(directory) else null
        return staged.apply {
            when {
                full != null -> this[full] = this[full].replace(target, output.toString())
                split != null -> this[split] = this[split].replace(directory, output.parent.toString())
                else -> throw IOException("Cannot identify external download output: $target")
            }
        }
    }

    private companion object {
        val INPUT_PLACEHOLDERS = setOf("%u", "%f", "%F", "%w")
        val SUBTITLE_EXTENSIONS = setOf("srt", "vtt", "ass", "ssa", "ttml")

        val OUTPUT_PATH_PLACEHOLDER = Regex("""%a(?:[/\\](?:\.[/\\])*)?%b""")
        val INPUT_OPTIONS = setOf("-i", "-K", "--config", "--config-file", "--input", "--input-file",
            "--preset", "--preset-file", "--subtitle-input", "--input-subtitle", "--sub-file")
        val COMPANION_EXTENSIONS = SUBTITLE_EXTENSIONS + setOf("sub", "lrc", "json", "txt", "xml", "jpg", "jpeg", "png", "webp")
    }
}
