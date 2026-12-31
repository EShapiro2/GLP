package com.eshapiro.browser

import java.net.IDN

/**
 * A site is a web domain with its pages.  Its name is the domain, in small
 * letters, with no dot at the end; a subdomain is another site.
 */
object Site {
    private val label = Regex("[a-z0-9_]([a-z0-9_-]*[a-z0-9_])?")

    /** The name of the site that [text] names, or null if it names none. */
    fun of(text: String): String? {
        val name = try {
            IDN.toASCII(text.trim().removeSuffix("."), IDN.ALLOW_UNASSIGNED).lowercase()
        } catch (_: IllegalArgumentException) {
            return null
        }
        val labels = name.split('.')
        if (name.length > 253 || labels.size < 2) return null
        if (labels.any { it.length > 63 || !label.matches(it) }) return null
        // The numbers of a machine, as 10.0.0.1, are no domain.
        if (labels.last().none { it in 'a'..'z' }) return null
        return name
    }
}
