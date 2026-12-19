/*
 * MediathekView
 * Copyright (C) 2008 W. Xaver
 * W.Xaver[at]googlemail.com
 * http://zdfmediathk.sourceforge.net/
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program. If not, see <http://www.gnu.org/licenses/>.
 */

package mediathek.config

import mediathek.tool.dns.IPvPreferenceMode
import picocli.CommandLine
import java.nio.file.InvalidPathException
import java.nio.file.Path

@CommandLine.Command(name = "MediathekView")
object CommandLineOptions {
    private const val DOWNLOAD_QUIT = "--download-quit"
    private const val DOWNLOAD_QUIT_SHORT = "-dq"

    @field:CommandLine.Parameters(
        index = "0",
        paramLabel = "<Pfad zum Verzeichnis>",
        description = ["Pfad zum Einstellungsverzeichnis für portablen Betrieb"],
        arity = "0..1",
        converter = [PortableDirectoryConverter::class],
    )
    var baseFilePath: String? = null
        private set

    @field:CommandLine.Option(
        names = ["-dpm", "--dns-preference-mode"],
        description = [$$"Bevorzugtes IP-Protokoll für DNS festlegen: ${COMPLETION-CANDIDATES}"],
        converter = [IPvPreferenceModeConverter::class],
        completionCandidates = IPvPreferenceModeCandidates::class,
    )
    var dnsIpPreferenceMode: IPvPreferenceMode = IPvPreferenceMode.IPV4_ONLY
        internal set

    @field:CommandLine.Option(
        names = ["-d", "--debug"],
        hidden = true,
        description = ["Debug-Modus aktivieren (FÜR ENTWICKLER)"],
    )
    var isDebugModeEnabled: Boolean = false
        private set

    @field:CommandLine.Option(
        names = ["-dfd", "--disable-flatlaf-decorations"],
        description = ["Deaktiviert unter Linux Window Manager Dekorationen"],
    )
    var isFlatLafDecorationsDisabled: Boolean = false
        private set

    @field:CommandLine.Option(
        names = ["-n", "--num-cpus"],
        hidden = true,
        description = ["Anzahl der genutzten CPU-Kerne festlegen (0 = unverändert, FÜR ENTWICKLER)"],
        converter = [NonNegativeIntConverter::class],
    )
    var numCpus: Int = 0
        private set

    @field:CommandLine.Option(
        names = ["-e", "--enhanced-logging"],
        description = ["Erweiterten Log-Modus aktivieren"],
    )
    var isEnhancedLoggingEnabled: Boolean = false
        private set

    @field:CommandLine.Option(
        names = ["-s", "--swing-thread-checker"],
        description = ["Swing EDT Thread Repaint Manager installieren (FÜR ENTWICKLER)"],
        hidden = true,
    )
    var isThreadCheckingRepaintManagerInstalled: Boolean = false
        private set

    @field:CommandLine.Option(
        names = ["-t", "--debug-http-traffic"],
        hidden = true,
        description = ["Logging für HTTP Traffic aktivieren (FÜR ENTWICKLER)"],
    )
    var isHttpTrafficDebuggingEnabled: Boolean = false
        private set

    @field:CommandLine.Option(
        names = ["-m", "--maximized"],
        description = ["Programmfenster beim Start maximieren"],
    )
    var isStartMaximized: Boolean = false
        private set

    @field:CommandLine.Option(
        names = ["-h", "--help"],
        usageHelp = true,
        description = ["Hilfe anzeigen"],
    )
    private var helpRequested = false

    @field:CommandLine.Option(
        names = ["-f", "--disable-file-logging"],
        description = ["Speichern der Logausgabe in Datei deaktivieren"],
    )
    var isFileLoggingDisabled: Boolean = false
        private set

    @field:CommandLine.Option(
        names = ["-nj", "--no-jvm-param-checks"],
        description = ["JVM Parameter-Prüfung deaktivieren"],
    )
    var isJvmParameterChecksDisabled: Boolean = false
        private set

    @field:CommandLine.Option(
        names = ["-ns", "--no-splash"],
        description = ["Splash-Screen nicht anzeigen"],
    )
    var isSplashScreenDisabled: Boolean = false
        private set

    @field:CommandLine.Option(
        names = [DOWNLOAD_QUIT_SHORT, DOWNLOAD_QUIT],
        description = ["Filmliste aktualisieren, Abo-Downloads starten und danach beenden"],
    )
    var isDownloadAndQuit: Boolean = false
        private set

    // Parsing can fail before picocli reaches the download flag.
    internal fun downloadAndQuitRequested(arguments: List<String>): Boolean =
        isDownloadAndQuit || arguments.asSequence().takeWhile { it != "--" }.any { argument ->
            val name = argument.substringBefore('=')
            (name == DOWNLOAD_QUIT || name == DOWNLOAD_QUIT_SHORT) &&
                argument.substringAfter('=', "true").equals("true", ignoreCase = true)
        }
}

class PortableDirectoryConverter : CommandLine.ITypeConverter<String> {
    override fun convert(value: String): String {
        if (value.isBlank()) {
            throw CommandLine.TypeConversionException("Der Pfad zum Einstellungsverzeichnis darf nicht leer sein.")
        }
        try {
            val _ = Path.of(value)
        } catch (_: InvalidPathException) {
            throw CommandLine.TypeConversionException("Ungültiger Pfad zum Einstellungsverzeichnis.")
        }
        return value
    }
}

class IPvPreferenceModeConverter : CommandLine.ITypeConverter<IPvPreferenceMode> {
    override fun convert(value: String): IPvPreferenceMode =
        IPvPreferenceMode.entries.find { it.code.equals(value, ignoreCase = true) }
            ?: IPvPreferenceMode.entries.find { it.name.equals(value, ignoreCase = true) }
            ?: throw CommandLine.TypeConversionException(
                "Ungültiger Wert '$value' für --dns-preference-mode. Erlaubt: " +
                    IPvPreferenceMode.entries.joinToString { it.code }
            )
}

class IPvPreferenceModeCandidates : Iterable<String> {
    override fun iterator(): Iterator<String> = IPvPreferenceMode.entries.map { it.code }.iterator()
}

class NonNegativeIntConverter : CommandLine.ITypeConverter<Int> {
    override fun convert(value: String): Int {
        val parsed = value.toIntOrNull()
            ?: throw CommandLine.TypeConversionException("'$value' ist keine gültige ganze Zahl.")
        if (parsed < 0) {
            throw CommandLine.TypeConversionException("Die Anzahl der CPU-Kerne darf nicht negativ sein.")
        }
        return parsed
    }
}
