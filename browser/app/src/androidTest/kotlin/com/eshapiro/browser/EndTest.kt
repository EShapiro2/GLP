package com.eshapiro.browser

import android.content.ComponentName
import android.content.Context
import android.content.Intent
import android.content.ServiceConnection
import android.os.Bundle
import android.os.IBinder
import android.os.Parcel
import android.os.SystemClock
import androidx.lifecycle.Lifecycle
import androidx.test.core.app.ActivityScenario
import androidx.test.ext.junit.runners.AndroidJUnit4
import androidx.test.platform.app.InstrumentationRegistry
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test
import org.junit.runner.RunWith
import java.util.concurrent.CompletableFuture
import java.util.concurrent.TimeUnit

/** The Browser ends with the App, and shows nothing with no App. */
@RunWith(AndroidJUnit4::class)
class EndTest {
    private val context = InstrumentationRegistry.getInstrumentation().targetContext

    private fun wait(until: () -> Boolean): Boolean {
        val end = SystemClock.uptimeMillis() + 10_000
        while (!until() && SystemClock.uptimeMillis() < end) SystemClock.sleep(100)
        return until()
    }

    @Test fun theBrowserEndsWithTheApp() {
        Web.start()
        Web.clear()
        val app = CompletableFuture<IBinder>()
        val link = object : ServiceConnection {
            override fun onServiceConnected(name: ComponentName, binder: IBinder) { app.complete(binder) }
            override fun onServiceDisconnected(name: ComponentName) = Unit
        }
        context.bindService(Intent(context, OtherApp::class.java), link, Context.BIND_AUTO_CREATE)
        val binder = app.get(20, TimeUnit.SECONDS)
        val intent = Intent(context, BrowserActivity::class.java).putExtra(Link.ADDRESS, "https://hers.test/")
            .putExtras(Bundle().apply { putBinder(Link.APP, binder) })
        ActivityScenario.launch<BrowserActivity>(intent).use {
            assertTrue("the page came", wait { Web.at("hers.test").isNotEmpty() })
            assertEquals(Lifecycle.State.RESUMED, it.state)
            // So that the phone does not start the App again.
            context.unbindService(link)
            val none = Parcel.obtain()
            binder.transact(OtherApp.END, none, null, IBinder.FLAG_ONEWAY)
            none.recycle()
            assertTrue("the Browser ended", wait { it.state == Lifecycle.State.DESTROYED })
        }
    }

    @Test fun withNoAppThereIsNoPage() {
        Web.start()
        Web.clear()
        val intent = Intent(context, BrowserActivity::class.java).putExtra(Link.ADDRESS, "https://hers.test/")
        ActivityScenario.launch<BrowserActivity>(intent).use {
            assertTrue(wait { it.state == Lifecycle.State.DESTROYED })
        }
        assertEquals(emptyList<String>(), Web.requests.toList())
    }
}
