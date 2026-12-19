package mediathek.windows

import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.condition.EnabledOnOs
import org.junit.jupiter.api.condition.OS

@EnabledOnOs(OS.WINDOWS)
internal class WindowsVersionHelperTest : WindowsVersionHelper() {
    @Test
    fun versionThresholdsAreMonotonic() {
        // Even a process without a modern Windows compatibility manifest should meet this baseline.
        assertTrue(isWindowsVersionOrGreater(6, 1, 0))
        val atLeastTen = IsWindows10OrGreater()
        val atLeastEleven = IsWindows11OrGreater()
        val atLeastTenServicePackOne = isWindowsVersionOrGreater(10, 0, 1)
        val atLeastTenPointOne = isWindowsVersionOrGreater(10, 1, 0)
        if (atLeastEleven) assertTrue(atLeastTenPointOne)
        if (atLeastTenPointOne || atLeastTenServicePackOne) assertTrue(atLeastTen)
        assertFalse(isWindowsVersionOrGreater(100, 0, 0))
    }
}
