package com.eshapiro.browser

import android.app.Activity
import android.content.ActivityNotFoundException
import android.content.Intent
import android.content.pm.PackageManager
import android.graphics.Bitmap
import android.os.Binder
import android.os.Parcel

/**
 * The App's half of the link: it holds the sites, opens the Browser over [activity],
 * answers for each page, and closes the Browser when a site it showed is gone.
 * [activity] passes its onActivityResult to [onActivityResult].
 */
class Opener(private val activity: Activity, private val request: Int = 0x6277, private val ended: (Ended) -> Unit) {
    /** How the Browser ended: at the way back, at the sign for help, or with a request for a page. */
    sealed class Ended {
        object Back : Ended()
        object Help : Ended()

        /** The person asks for [site], by a page at [address]. */
        data class Request(val site: String, val address: String) : Ended()
    }

    @Volatile
    private var sites = Sites.none
    private val lock = Any()

    /** The sites of which a page was allowed since the Browser opened; null when it is not open. */
    private var asked: MutableSet<String>? = null

    /** The sites are [names] now. */
    fun take(names: Collection<String>) {
        val now = Sites(names)
        val close = synchronized(lock) {
            sites = now
            asked?.any { it !in now } == true
        }
        if (close) close()
    }

    /** Whether the phone has the Browser, signed with the App's own key. */
    fun installed() = activity.packageManager.checkSignatures(activity.packageName, Link.PACKAGE) ==
        PackageManager.SIGNATURE_MATCH

    /**
     * Opens the page at [address], and gives whether it did: the page is of one of the
     * sites, and the Browser is there.  [help] and [ask] are the words of the Browser's
     * two buttons, null for a button that is not there.
     */
    fun open(address: String, name: String, icon: Bitmap?, help: String?, ask: String?, strict: Boolean = true): Boolean {
        synchronized(lock) {
            if (asked != null || !sites.allows(address)) return false
            if (!installed()) return false
            asked = mutableSetOf(Sites.hostOf(address)!!)
        }
        val intent = Intent().setClassName(Link.PACKAGE, Link.ACTIVITY)
            .putExtra(Link.ADDRESS, address).putExtra(Link.STRICT, strict)
            .putExtra(Link.NAME, name).putExtra(Link.ICON, icon)
            .putExtra(Link.HELP_SIGN, help).putExtra(Link.ASK_WORD, ask)
        intent.putExtras(android.os.Bundle().apply { putBinder(Link.APP, Answers()) })
        try {
            activity.startActivityForResult(intent, request)
        } catch (_: ActivityNotFoundException) {
            synchronized(lock) { asked = null }
            return false
        }
        return true
    }

    /** Takes the Browser off the screen. */
    fun close() = activity.finishActivity(request)

    /** Whether the result was the Browser's. */
    fun onActivityResult(code: Int, result: Int, data: Intent?): Boolean {
        if (code != request) return false
        synchronized(lock) { asked = null }
        val address = data?.getStringExtra(Link.ADDRESS)
        val site = address?.let(Sites::hostOf)
        ended(
            when {
                result == Link.HELP -> Ended.Help
                result == Link.REQUEST && site != null -> Ended.Request(site, address)
                else -> Ended.Back
            },
        )
        return true
    }

    private inner class Answers : Binder() {
        override fun onTransact(code: Int, data: Parcel, reply: Parcel?, flags: Int): Boolean {
            if (code != Link.ASK) return super.onTransact(code, data, reply, flags)
            val address = data.readString() ?: ""
            val yes = synchronized(lock) {
                val open = asked
                (open != null && sites.allows(address)).also { if (it) open!!.add(Sites.hostOf(address)!!) }
            }
            reply?.writeInt(if (yes) 1 else 0)
            return true
        }
    }
}
