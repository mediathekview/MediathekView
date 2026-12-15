package mediathek.daten.blacklist

enum class BlacklistTags(val index: Int, val xmlName: String) {
    SENDER(0, "black-sender"),
    THEMA(1, "black-thema"),
    TITEL(2, "black-titel"),
    THEMA_TITEL(3, "black-thema-titel");

    companion object {
        fun fromXmlTag(tag: String): BlacklistTags? = entries.firstOrNull { it.xmlName == tag }
    }
}
