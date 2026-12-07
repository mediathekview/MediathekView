package mediathek.daten

import mediathek.gui.dialogEinstellungen.pset.ProgramColumn
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test

class DatenProgTest {
    @Test
    fun newProgramStartsWithBothFlagsDisabled() {
        val program = DatenProg()

        assertFalse(program.isRestart)
        assertFalse(program.isDownloadManager)
    }

    @Test
    fun copyCreatesIndependentProgram() {
        val prog = DatenProg("Name", "/bin/echo", "%f", isRestart = true)

        prog.targetFileName = "%t.mp4"
        prog.prefix = "https"
        prog.suffix = ".mp4"
        val copy = prog.copy()
        copy.name = "Other"

        assertEquals("Name", prog.name)
        assertEquals("Other", copy.name)
        assertNotSame(prog, copy)
        assertEquals("/bin/echo", copy.programPath)
        assertEquals("%f", copy.switches)
        assertEquals("%t.mp4", copy.targetFileName)
        assertEquals("https", copy.prefix)
        assertEquals(".mp4", copy.suffix)
        assertTrue(copy.isRestart)
        assertFalse(copy.isDownloadManager)
    }

    @Test
    fun makeProgramInvocationArrayMatchesLegacySeparatorFormat() {
        val prog = DatenProg("Name", "/bin/echo", "%f --flag")

        assertEquals("/bin/echo<>%f<>--flag", prog.programmAufrufArray)
        assertEquals("/bin/echo %f --flag", DatenProg.makeProgAufrufArray(prog.programmAufrufArray))
    }
}
