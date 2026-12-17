package mediathek

import org.junit.jupiter.api.Assumptions.assumeFalse
import org.junit.jupiter.api.io.TempDir
import org.junit.jupiter.params.ParameterizedTest
import org.junit.jupiter.params.provider.CsvSource
import java.awt.GraphicsEnvironment
import java.nio.file.Path
import java.util.concurrent.TimeUnit
import kotlin.io.path.readLines
import kotlin.test.assertEquals
import kotlin.test.assertTrue

internal class HeadlessCommandLineTest {
    @ParameterizedTest
    @CsvSource(
        "'   ', Invalid value for positional parameter",
        "--num-cpus=-1, Invalid value for option",
        "--downlod-quit, Unknown option",
    )
    fun reportsErrorAndUsageOnce(argument: String, error: String, @TempDir directory: Path) {
        assertConsoleError(directory, true, error, argument)
    }

    @ParameterizedTest
    @CsvSource(
        "--download-quit, '   ', Invalid value for positional parameter",
        "'   ', -dq, Invalid value for positional parameter",
        "--num-cpus=-1, --download-quit=true, Invalid value for option",
        "-dq, --downlod-quit, Unknown option",
    )
    fun unattendedErrorsExitWithoutADialogOnDesktop(first: String, second: String, error: String, @TempDir directory: Path) {
        assumeFalse(GraphicsEnvironment.isHeadless())
        assertConsoleError(directory, false, error, first, second)
    }

    private fun assertConsoleError(directory: Path, headless: Boolean, error: String, vararg arguments: String) {
        val stderr = directory.resolve("stderr.txt")
        val process = ProcessBuilder(
            ProcessHandle.current().info().command().orElseThrow(),
            "-Djava.awt.headless=$headless", "-Duser.home=$directory", "-Dpicocli.ansi=false",
            "-cp", System.getProperty("java.class.path"), Main::class.java.name, *arguments,
        ).redirectOutput(ProcessBuilder.Redirect.DISCARD).redirectError(stderr.toFile()).start()
        try {
            assertTrue(process.waitFor(20, TimeUnit.SECONDS), "CLI startup timed out")
            val lines = stderr.readLines()
            val output = lines.joinToString("\n")
            assertEquals(2, process.exitValue(), output)
            assertEquals(1, lines.count { it.startsWith(error) }, output)
            assertEquals(1, lines.count { it.startsWith("Usage: MediathekView") }, output)
            if ("--downlod-quit" in arguments) {
                assertEquals(1, lines.count { it.startsWith("Possible solutions: --download-quit") }, output)
            }
        } finally {
            if (process.isAlive) {
                val _ = process.destroyForcibly()
                val _ = process.waitFor(5, TimeUnit.SECONDS)
            }
        }
    }
}
