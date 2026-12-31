package com.eshapiro.browser

import android.app.Activity
import android.content.Intent
import android.graphics.Bitmap
import android.graphics.drawable.BitmapDrawable
import android.os.Bundle
import android.os.IBinder
import android.os.Parcel
import android.os.ParcelFileDescriptor
import android.os.RemoteException
import java.io.IOException

/**
 * The Browser as the App opens it, over its own screen and in its task.  It asks the
 * App for each page, and ends when the App ends.
 */
class BrowserActivity : Activity() {
    private var screen: Screen? = null
    private var app: IBinder? = null
    private val died = IBinder.DeathRecipient { runOnUiThread { finish() } }

    override fun onCreate(state: Bundle?) {
        super.onCreate(state)
        val app = intent.extras?.getBinder(Link.APP)
        val first = intent.getStringExtra(Link.ADDRESS)
        // A phone that ended the Browser may start it again, with no App to ask.
        if (app == null || first == null) return finish()
        try {
            app.linkToDeath(died, 0)
        } catch (_: RemoteException) {
            return finish()
        }
        this.app = app
        @Suppress("DEPRECATION")
        val icon = intent.getParcelableExtra<Bitmap>(Link.ICON)
        val look = Look(
            intent.getStringExtra(Link.NAME) ?: "",
            icon?.let { BitmapDrawable(resources, it) },
            intent.getStringExtra(Link.HELP_SIGN),
            intent.getStringExtra(Link.ASK_WORD),
        )
        val gate = object : Gate {
            override val friend = intent.getStringExtra(Link.FRIEND)
            override fun allows(address: String) = ask(app, address)
            override fun page(path: String) = page(app, path)
        }
        screen = Screen(this, gate, look, ::end).also {
            it.page?.strict = intent.getBooleanExtra(Link.STRICT, true)
            setContentView(it)
            it.open(first)
        }
    }

    private fun ask(app: IBinder, address: String): Boolean {
        val question = Parcel.obtain()
        val answer = Parcel.obtain()
        return try {
            question.writeString(address)
            app.transact(Link.ASK, question, answer, 0) && answer.readInt() == 1
        } catch (_: RemoteException) {
            false
        } finally {
            question.recycle()
            answer.recycle()
        }
    }

    private fun page(app: IBinder, path: String): ByteArray? {
        val question = Parcel.obtain()
        val answer = Parcel.obtain()
        return try {
            question.writeString(path)
            if (!app.transact(Link.GIVE, question, answer, 0)) return null
            val pipe = answer.readFileDescriptor() ?: return null
            ParcelFileDescriptor.AutoCloseInputStream(pipe).use { if (it.read() == 1) it.readBytes() else null }
        } catch (_: RemoteException) {
            null
        } catch (_: IOException) {
            null
        } finally {
            question.recycle()
            answer.recycle()
        }
    }

    private fun end(how: End) {
        when (how) {
            End.Back -> setResult(Link.BACK)
            End.Help -> setResult(Link.HELP)
            is End.Ask -> setResult(Link.REQUEST, Intent().putExtra(Link.ADDRESS, how.address))
        }
        finish()
    }

    @Deprecated("The way back is the Browser's own")
    override fun onBackPressed() = screen?.goBack() ?: finish()

    override fun onPause() {
        screen?.page?.onPause()
        super.onPause()
    }

    override fun onResume() {
        super.onResume()
        screen?.page?.onResume()
    }

    override fun onDestroy() {
        app?.unlinkToDeath(died, 0)
        screen?.close()
        super.onDestroy()
    }
}
