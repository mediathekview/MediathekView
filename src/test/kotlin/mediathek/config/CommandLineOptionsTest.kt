package mediathek.config

import mediathek.tool.dns.IPvPreferenceMode
import org.junit.jupiter.api.AfterEach
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.io.TempDir
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.CsvSource
import org.junit.jupiter.params.provider.EnumSource
import org.junit.jupiter.params.provider.ValueSource
import picocli.CommandLine
import java.nio.file.Files
import java.nio.file.Path
import kotlin.test.*

internal class CommandLineOptionsTest {
    private val cli = CommandLine(CommandLineOptions)

    @AfterEach
    fun restoreOptions() {
        // Reusing the parser restores the singleton's initial field values.
        val _ = cli.parseArgs()
    }

    @Test
    fun emptyParseRestoresDefaultsAfterShortOptionsAndPortablePath() {
        assertDefaults()
        val directory = "relative path/settings"
        val result = cli.parseArgs("-dq", "-dpm", "ip_v6", "-n", "4", directory)
        assertTrue(result.hasMatchedPositional(0))
        assertTrue(CommandLineOptions.isDownloadAndQuit)
        assertEquals(IPvPreferenceMode.IPV6_FIRST, CommandLineOptions.dnsIpPreferenceMode)
        assertEquals(4, CommandLineOptions.numCpus)
        assertEquals(directory, CommandLineOptions.baseFilePath)

        assertFalse(cli.parseArgs().hasMatchedPositional(0))
        assertDefaults()
    }

    private fun assertDefaults() {
        assertNull(CommandLineOptions.baseFilePath)
        assertEquals(IPvPreferenceMode.IPV4_ONLY, CommandLineOptions.dnsIpPreferenceMode)
        assertEquals(0, CommandLineOptions.numCpus)
        assertFalse(CommandLineOptions.isDownloadAndQuit)
        assertFalse(CommandLineOptions.isDebugModeEnabled)
        assertFalse(CommandLineOptions.isEnhancedLoggingEnabled)
        assertFalse(CommandLineOptions.isFlatLafDecorationsDisabled)
        assertFalse(CommandLineOptions.isThreadCheckingRepaintManagerInstalled)
        assertFalse(CommandLineOptions.isHttpTrafficDebuggingEnabled)
        assertFalse(CommandLineOptions.isStartMaximized)
        assertFalse(CommandLineOptions.isFileLoggingDisabled)
        assertFalse(CommandLineOptions.isJvmParameterChecksDisabled)
        assertFalse(CommandLineOptions.isSplashScreenDisabled)
    }

    @Test
    fun shortFlagsMatchTheirLongOptions() {
        val result = cli.parseArgs("-d", "-dfd", "-e", "-s", "-t", "-m", "-f", "-nj", "-ns", "-dq", "-h")
        for (name in listOf(
            "--debug", "--disable-flatlaf-decorations", "--enhanced-logging", "--swing-thread-checker",
            "--debug-http-traffic", "--maximized", "--disable-file-logging", "--no-jvm-param-checks",
            "--no-splash", "--download-quit", "--help",
        )) {
            assertTrue(result.hasMatchedOption(name), name)
        }
        assertTrue(result.isUsageHelpRequested)
        assertFalse(cli.parseArgs().isUsageHelpRequested)
        assertDefaults()
    }

    @Test
    fun failedParseRecognizesDownloadModeInArgumentFile(@TempDir directory: Path) {
        val file = Files.writeString(directory.resolve("arguments"), "--num-cpus=-1 -dq")
        assertFailsWith<CommandLine.ParameterException> { cli.parseArgs("@$file") }
        assertTrue(CommandLineOptions.downloadAndQuitRequested(cli.parseResult.expandedArgs()))
    }

    @ParameterizedTest
    @CsvSource(
        "--download-quit, true",
        "-dq, true",
        "--download-quit=TRUE, true",
        "--download-quit=false, false",
        "-dq=false, false",
        "--download-quit-extra, false",
    )
    fun detectsDownloadModeAfterInvalidOption(argument: String, expected: Boolean) {
        assertFailsWith<CommandLine.ParameterException> { cli.parseArgs("--num-cpus=-1", argument) }
        assertEquals(expected, CommandLineOptions.downloadAndQuitRequested(cli.parseResult.expandedArgs()))
    }

    @Test
    fun positionalDirectoryNamedLikeAnOptionDoesNotEnableDownloadMode() {
        assertFailsWith<CommandLine.ParameterException> { cli.parseArgs("--num-cpus=-1", "--", "--download-quit") }
        assertFalse(CommandLineOptions.downloadAndQuitRequested(cli.parseResult.expandedArgs()))
    }

    @Test
    fun newParserUsesCurrentSingletonValuesAsItsInitialState() {
        val _ = cli.parseArgs("--download-quit")
        val nested = CommandLine(CommandLineOptions)
        val _ = nested.parseArgs()
        assertTrue(CommandLineOptions.isDownloadAndQuit)
        val _ = cli.parseArgs()
        assertFalse(CommandLineOptions.isDownloadAndQuit)
    }

    @ParameterizedTest
    @ValueSource(strings = ["", "   ", "invalid\u0000path"])
    fun rejectsInvalidPortablePathsDuringParsing(path: String) {
        val error = assertFailsWith<CommandLine.ParameterException> { cli.parseArgs(path) }
        assertTrue(error.message.orEmpty().contains("Einstellungsverzeichnis"), error.message)
        assertNull(CommandLineOptions.baseFilePath)
    }

    @Test
    fun dnsCompletionOffersAllStoredCodes() {
        val option = cli.commandSpec.findOption("--dns-preference-mode")
        assertEquals(IPvPreferenceMode.entries.map { it.code }, option.completionCandidates().toList())
    }

    @ParameterizedTest
    @EnumSource(IPvPreferenceMode::class)
    fun acceptsDnsCodesAndEnumNamesIgnoringCase(mode: IPvPreferenceMode) {
        for (value in listOf(mode.code, mode.code.uppercase(), mode.name, mode.name.lowercase())) {
            val result = cli.parseArgs("--dns-preference-mode", value)
            assertTrue(result.hasMatchedOption("dpm"))
            assertEquals(mode, CommandLineOptions.dnsIpPreferenceMode, value)
        }
    }

    @Test
    fun rejectsUnknownDnsMode() {
        assertFailsWith<CommandLine.ParameterException> {
            cli.parseArgs("-dpm", "unknown")
        }
    }

    @ParameterizedTest
    @ValueSource(ints = [0, 4, Int.MAX_VALUE])
    fun acceptsNonNegativeCpuCounts(count: Int) {
        val _ = cli.parseArgs("--num-cpus", count.toString())
        assertEquals(count, CommandLineOptions.numCpus)
    }

    @ParameterizedTest
    @ValueSource(strings = ["-1", "abc", "2147483648"])
    fun rejectsInvalidCpuCounts(value: String) {
        assertFailsWith<CommandLine.ParameterException> {
            cli.parseArgs("--num-cpus", value)
        }
    }

    @Test
    fun helpListsDnsCodesAndHidesCpuOption() {
        val usage = cli.getUsageMessage(CommandLine.Help.Ansi.OFF).replace(Regex("\\s+"), " ")
        assertTrue(usage.contains(IPvPreferenceMode.entries.joinToString { it.code }))
        assertFalse(usage.contains("--num-cpus"))
    }
}
