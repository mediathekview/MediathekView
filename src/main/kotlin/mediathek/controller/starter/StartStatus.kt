package mediathek.controller.starter

enum class StartStatus {
    INITIALIZED,
    RUNNING,
    FINISHED,
    ERROR,
    ;

    fun isBefore(other: StartStatus): Boolean = other.isAfter(this)

    fun isAfter(other: StartStatus): Boolean = compareTo(other) > 0

    fun isAtLeast(other: StartStatus): Boolean = compareTo(other) >= 0
}
