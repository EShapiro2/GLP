package com.eshapiro.browser

import android.app.Activity
import android.content.ActivityNotFoundException
import android.content.Intent
import android.content.pm.PackageManager
import android.graphics.Bitmap
import android.net.Uri
import android.os.Binder
import android.os.Handler
import android.os.Looper
import android.os.Parcel
import android.os.ParcelFileDescriptor
import java.io.IOException
import java.util.concurrent.atomic.AtomicBoolean
import kotlin.concurrent.thread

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

    /**
     * The website of the friend [name].  [read] fetches from the friend the page under a
     * path, HTML, and gives it to its second argument, or null for no page.  It is called
     * on the main thread.
     */
    class Website(val name: String, val read: (path: String, give: (String?) -> Unit) -> Unit)

    private var website: Website? = null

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
        return start(address, null, name, icon, help, ask, strict)
    }

    /** Opens the page under [path] of [website], and gives whether it did: the Browser is there. */
    fun open(website: Website, path: String, name: String, icon: Bitmap?, help: String?, ask: String?, strict: Boolean = true): Boolean {
        synchronized(lock) {
            if (asked != null || !installed()) return false
            asked = mutableSetOf()
        }
        return start(Link.WEBSITE + Uri.encode(path, "/"), website, name, icon, help, ask, strict)
    }

    private fun start(address: String, website: Website?, name: String, icon: Bitmap?, help: String?, ask: String?, strict: Boolean): Boolean {
        this.website = website
        val intent = Intent().setClassName(Link.PACKAGE, Link.ACTIVITY)
            .putExtra(Link.ADDRESS, address).putExtra(Link.STRICT, strict).putExtra(Link.FRIEND, website?.name)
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
        website = null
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

    /** A pipe that will have the page under [path], as [Link.GIVE] says. */
    private fun page(path: String): ParcelFileDescriptor {
        val (from, to) = ParcelFileDescriptor.createPipe()
        val given = AtomicBoolean()
        fun give(page: String?) {
            if (!given.compareAndSet(false, true)) return
            thread {
                try {
                    ParcelFileDescriptor.AutoCloseOutputStream(to).use {
                        it.write(if (page == null) 0 else 1)
                        if (page != null) it.write(page.toByteArray())
                    }
                } catch (_: IOException) {
                    // The Browser has ended.
                }
            }
        }
        val main = Handler(Looper.getMainLooper())
        main.post { website?.read?.invoke(path, ::give) ?: give(null) }
        // A friend may be out of reach.
        main.postDelayed({ give(null) }, 60_000)
        return from
    }

    private inner class Answers : Binder() {
        override fun onTransact(code: Int, data: Parcel, reply: Parcel?, flags: Int): Boolean {
            if (code == Link.GIVE) {
                reply?.writeFileDescriptor(page(data.readString() ?: "").fileDescriptor)
                return true
            }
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
