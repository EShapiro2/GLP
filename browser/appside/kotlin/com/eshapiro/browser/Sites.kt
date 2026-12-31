package com.eshapiro.browser

/**
 * The App's side: the App holds the sites, and answers for each page by them.  The
 * Browser's own build does not have this file.
 */
class Sites(names: Collection<String>) : Gate {
    val names: List<String> = names.mapNotNull(Site::of).toSortedSet().toList()
    private val set = this.names.toHashSet()

    operator fun contains(site: String?) = site != null && site in set

    /** Whether [address], as the web view writes it, is a page of one of the sites. */
    override fun allows(address: String) = address.startsWith("https://") && hostOf(address) in this

    /** The rule of each page: its frames and its forms are of these sites too. */
    fun rule(): String {
        val pages = names.joinToString(" ") { "https://$it:*" }
        val frames = "$pages data: blob:".trim()
        return "frame-src $frames; object-src $frames; form-action ${pages.ifEmpty { "'none'" }}"
    }

    companion object {
        val none = Sites(emptyList())

        /**
         * The domain in [url], or null.  The web view gives an address in one form:
         * small letters in the scheme and the domain, and no backslash.  An address
         * in another form has no domain here, so it is not opened.
         */
        fun hostOf(url: String): String? {
            val at = url.indexOf("://")
            if (at < 0 || url.substring(0, at).let { it != "https" && it != "http" }) return null
            val rest = url.substring(at + 3)
            val authority = rest.substring(0, rest.indexOfAny(charArrayOf('/', '?', '#')).let { if (it < 0) rest.length else it })
            val host = authority.substringBefore(':')
            val port = authority.substring(host.length)
            if (port.isNotEmpty() && !Regex(":[0-9]*").matches(port)) return null
            return Site.of(host)?.takeIf { it == host.removeSuffix(".") }
        }
    }
}
