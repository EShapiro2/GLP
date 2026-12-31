package com.eshapiro.browser

import android.os.SystemClock
import android.webkit.CookieManager
import android.webkit.WebViewClient
import androidx.test.core.app.ActivityScenario
import androidx.test.ext.junit.runners.AndroidJUnit4
import org.junit.After
import org.junit.Assert.assertEquals
import org.junit.Assert.assertNotNull
import org.junit.Assert.assertNull
import org.junit.Before
import org.junit.Test
import org.junit.runner.RunWith
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit

/**
 * What a page may store.  Each try is made first in a plain web view, where the
 * page keeps it, so that the try is a real one.
 */
@RunWith(AndroidJUnit4::class)
class StoreTest {
    private val write = "<script>localStorage.setItem('a','kept');document.cookie='b=kept;max-age=99999;path=/';" +
        "let r=indexedDB.open('d',1);r.onupgradeneeded=()=>r.result.createObjectStore('s').put('kept','c');" +
        "r.onsuccess=()=>{r.result.close();document.title='done'}</script>"
    private val read = "<script>let l=localStorage.getItem('a')+' '+(document.cookie||'null')+' ';" +
        "let r=indexedDB.open('d',1);r.onupgradeneeded=()=>r.result.createObjectStore('s');" +
        "r.onsuccess=()=>{let g=r.result.transaction('s').objectStore('s').get('c');" +
        "g.onsuccess=()=>{r.result.close();document.title='has '+l+g.result}}</script>"

    @Before fun start() {
        Web.start()
        Web.clear()
        Web.pages["hers.test/write"] = Web.html(write)
        Web.pages["hers.test/read"] = Web.html(read)
        for (n in 1..2) Web.pages["other.test/$n.gif"] = Web.dot().setHeader("Set-Cookie", "t=1; SameSite=None; Secure; Path=/")
        Web.pages["hers.test/"] = Web.html("<script>let a=new Image(),b=new Image();b.onload=()=>{document.title='done'};" +
            "a.onload=()=>{b.src='https://other.test/2.gif'};a.src='https://other.test/1.gif'</script>")
    }

    @After fun end() = Web.clear()

    /** Opens the page, waits for its title, closes it, and gives the title. */
    private fun visit(path: String, guards: Boolean, erase: Boolean = guards): String {
        var title = ""
        ActivityScenario.launch(TestActivity::class.java).use {
            it.onActivity { a ->
                a.give(Sites(listOf("hers.test")))
                a.keep = !guards
                if (!guards) {
                    a.page.strict = false
                    a.page.webViewClient = WebViewClient()
                    CookieManager.getInstance().setAcceptThirdPartyCookies(a.page, true)
                }
                if (erase) a.page.open("https://hers.test$path") else a.page.loadUrl("https://hers.test$path")
            }
            val end = SystemClock.uptimeMillis() + 20_000
            while (SystemClock.uptimeMillis() < end && !title.startsWith("done") && !title.startsWith("has")) {
                SystemClock.sleep(100)
                it.onActivity { a -> title = a.page.title ?: "" }
            }
        }
        SystemClock.sleep(1_500)
        return title
    }

    @Test fun whatAPageStoredIsErased() {
        assertEquals("done", visit("/write", guards = false))
        assertEquals("a plain web view keeps it", "has kept b=kept kept", visit("/read", guards = false))
        assertEquals("before the first page", "has null null undefined", visit("/read", guards = true))
        assertEquals("done", visit("/write", guards = true))
        assertEquals("when the view closes", "has null null undefined", visit("/read", guards = false))
    }

    @Test fun anotherSiteHasNoCookies() {
        clearCookies()
        assertEquals("done", visit("/", guards = false))
        assertNotNull("a plain web view sends the cookie back", Web.cookies["other.test/2.gif"])
        clearCookies()
        Web.cookies.clear()
        assertEquals("done", visit("/", guards = true))
        assertNull(Web.cookies["other.test/2.gif"])
    }

    private fun clearCookies() {
        val done = CountDownLatch(1)
        androidx.test.platform.app.InstrumentationRegistry.getInstrumentation().runOnMainSync {
            CookieManager.getInstance().removeAllCookies { done.countDown() }
        }
        done.await(10, TimeUnit.SECONDS)
    }
}
