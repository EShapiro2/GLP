package com.eshapiro.browser

import android.app.Service
import android.content.Intent
import android.os.Binder
import android.os.Parcel
import android.os.Process

/** An App in a process of its own, which allows each page, and ends at [END]. */
class OtherApp : Service() {
    override fun onBind(intent: Intent) = object : Binder() {
        override fun onTransact(code: Int, data: Parcel, reply: Parcel?, flags: Int): Boolean {
            if (code == END) Process.killProcess(Process.myPid())
            if (code == Link.ASK) reply?.writeInt(1)
            return code == Link.ASK || super.onTransact(code, data, reply, flags)
        }
    }

    companion object {
        const val END = 2
    }
}
