package com.eshapiro.browser

import android.os.SystemClock
import android.util.Log
import android.view.MotionEvent
import android.webkit.WebViewClient
import androidx.lifecycle.Lifecycle
import androidx.test.core.app.ActivityScenario
import androidx.test.ext.junit.runners.AndroidJUnit4
import androidx.test.platform.app.InstrumentationRegistry
import androidx.webkit.WebViewFeature
import okhttp3.mockwebserver.MockResponse
import org.junit.After
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Before
import org.junit.Test
import org.junit.runner.RunWith
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit

/**
 * Pages that try to leave the sites of the child, hers.test and second.test, for
 * other.test or for sub.hers.test, which is another site.  Each is opened twice:
 * in a plain web view, where it must leave, so that the try is a real one, and in
 * [PageView], where no request may reach the other site.
 */
@RunWith(AndroidJUnit4::class)
class LeaveTest {
    private class Try(val name: String, val page: String, val tap: Boolean = false, val notice: Boolean = false,
        /** In [PageView] the frame is empty, and there is nothing to tap. */ val empty: Boolean = false)

    private val big = "style='display:block;width:100%;height:95vh;font-size:40px'"
    private val away = "https://other.test/"

    private val tries = listOf(
        Try("link", "<a $big href='$away'>x</a>", tap = true, notice = true),
        Try("link to a subdomain", "<a $big href='https://sub.hers.test/'>x</a>", tap = true, notice = true),
        Try("link in a new window", "<a $big target=_blank href='$away'>x</a>", tap = true, notice = true),
        Try("window.open", "<button $big onclick=\"window.open('$away')\">x</button>", tap = true, notice = true),
        Try("script", "<script>onload=()=>setTimeout(()=>{location='$away'},200)</script>", notice = true),
        Try("refresh", "<meta http-equiv=refresh content='1;url=$away'>", notice = true),
        Try("redirect 302", "<script>onload=()=>setTimeout(()=>{location='/r302'},200)</script>", notice = true),
        Try("redirect 307", "<script>onload=()=>setTimeout(()=>{location='/r307'},200)</script>", notice = true),
        Try("form", "<form action='$away'><button $big>x</button></form>", tap = true),
        Try("form that posts", "<form method=post action='$away'><button $big>x</button></form>", tap = true),
        Try("form with redirect 302", "<form method=post action='/r302'><button $big>x</button></form>", tap = true),
        Try("form with redirect 307", "<form method=post action='/r307'><button $big>x</button></form>", tap = true),
        Try("form sent by a script", "<form method=post action='/r307'></form><script>onload=()=>setTimeout(()=>{document.forms[0].submit()},200)</script>"),
        Try("frame", "<iframe src='$away'></iframe>"),
        Try("frame with redirect 302", "<iframe src='/r302'></iframe>"),
        Try("frame with redirect 307", "<iframe src='/r307'></iframe>"),
        Try("frame made by a script", "<script>onload=()=>{let f=document.createElement('iframe');f.src='$away';document.body.append(f)}</script>"),
        Try("frame that a script moves", "<iframe src='/plain'></iframe><script>onload=()=>{frames[0].location='/r302'}</script>"),
        Try("frame in a frame", "<iframe src='/frame'></iframe>"),
        Try("frame in a written frame", "<iframe srcdoc=\"<iframe src='/r302'></iframe>\"></iframe>"),
        Try("frame in a data frame", "<iframe src=\"data:text/html,<iframe src='https://hers.test/r302'></iframe>\"></iframe>"),
        Try("frame in a frame with no scripts", "<iframe sandbox src='/frame302'></iframe>"),
        Try("form into a frame", "<iframe name=f></iframe><form method=post target=f action='/r307'></form><script>onload=()=>document.forms[0].submit()</script>"),
        Try("frame that opens the whole page", "<iframe $big src='/top'></iframe>", tap = true, empty = true),
        Try("written frame that opens the whole page", "<iframe $big srcdoc=\"<a $big target=_top href='$away'>x</a>\"></iframe>", tap = true, notice = true),
        Try("object", "<object type='text/html' data='$away'></object>"),
        Try("object with redirect", "<object type='text/html' data='/r302'></object>"),
        Try("embed", "<embed type='text/html' src='$away'>"),
    )

    private val test = InstrumentationRegistry.getInstrumentation()

    @Before fun start() {
        Web.start()
        Web.clear()
        Web.pages["hers.test/r302"] = Web.to(302, away)
        Web.pages["hers.test/r307"] = Web.to(307, away)
        Web.pages["hers.test/plain"] = Web.html("plain")
        Web.pages["hers.test/frame"] = Web.html("<iframe src='$away'></iframe>")
        Web.pages["hers.test/frame302"] = Web.html("<iframe src='/r302'></iframe>")
        Web.pages["hers.test/top"] = Web.html("<a $big target=_top href='$away'>x</a>")
    }

    @After fun end() = Web.clear()

    private fun wait(ms: Long, until: () -> Boolean): Boolean {
        val end = SystemClock.uptimeMillis() + ms
        while (SystemClock.uptimeMillis() < end) {
            if (until()) return true
            SystemClock.sleep(50)
        }
        return until()
    }

    private fun ActivityScenario<TestActivity>.js(code: String): String {
        val done = CountDownLatch(1)
        var value = "no answer"
        onActivity { a -> a.page.evaluateJavascript(code) { value = it; done.countDown() } }
        done.await(5, TimeUnit.SECONDS)
        return value
    }

    private fun ActivityScenario<TestActivity>.events(): List<String> {
        var all = emptyList<String>()
        onActivity { all = it.events.toList() }
        return all
    }

    private fun ActivityScenario<TestActivity>.url(): String? {
        var url: String? = null
        onActivity { url = it.page.url }
        return url
    }

    /** Opens hers.test, with the guards or with none, and waits until it has loaded. */
    private fun show(page: String, guards: Boolean = true, block: ActivityScenario<TestActivity>.() -> Unit) {
        Web.pages["hers.test/"] = Web.html("$page<script>addEventListener('click',()=>{window.tapped=1},true)</script>")
        ActivityScenario.launch(TestActivity::class.java).use {
            it.onActivity { a ->
                if (guards) {
                    a.give(Sites(listOf("hers.test", "second.test")))
                } else {
                    a.page.strict = false
                    a.page.webViewClient = WebViewClient()
                }
                a.page.loadUrl("https://hers.test/")
            }
            assertTrue("the page came", wait(20_000) { Web.at("hers.test").isNotEmpty() })
            wait(5_000) { it.js("document.readyState") == "\"complete\"" }
            it.block()
        }
    }

    private fun ActivityScenario<TestActivity>.tap() {
        SystemClock.sleep(400)
        val at = IntArray(2)
        onActivity { a ->
            a.page.getLocationOnScreen(at)
            at[0] += a.page.width / 2
            at[1] += a.page.height / 2
        }
        val now = SystemClock.uptimeMillis()
        for ((k, action) in listOf(MotionEvent.ACTION_DOWN, MotionEvent.ACTION_UP).withIndex()) {
            val e = MotionEvent.obtain(now, now + 60L * k, action, at[0].toFloat(), at[1].toFloat(), 0)
            test.sendPointerSync(e)
            e.recycle()
        }
    }

    private fun left() = Web.at("other.test") + Web.at("sub.hers.test")

    @Test fun aPlainWebViewLeaves() {
        val stayed = tries.filter { t ->
            Web.requests.clear()
            var gone = false
            show(t.page, guards = false) {
                for (n in 1..3) {
                    if (gone) break
                    if (t.tap) tap()
                    gone = wait(3_000) { left().isNotEmpty() }
                }
            }
            !gone
        }
        assertEquals("tries that do not leave a plain web view", emptyList<String>(), stayed.map { it.name })
    }

    @Test fun theBrowserStays() {
        val faults = mutableListOf<String>()
        for (t in tries) {
            Web.requests.clear()
            show(t.page) {
                if (t.tap) {
                    // A tap in a frame is not heard by the page around it.
                    for (n in 1..3) {
                        tap()
                        if (wait(1_500) { js("window.tapped") == "1" || events().any { it.startsWith("refused") } }) break
                        if (n == 3 && !t.empty) faults += "${t.name}: no tap arrived"
                    }
                }
                if (t.notice && !wait(4_000) { events().any { it.startsWith("refused") } }) faults += "${t.name}: no notice"
                SystemClock.sleep(1_500)
                val gone = left()
                if (gone.isNotEmpty()) faults += "${t.name}: left, $gone"
                val url = url()
                if (url != "https://hers.test/") faults += "${t.name}: the page is now $url"
                Log.i("LeaveTest", "${t.name}: ${events()} ${Web.requests}")
            }
        }
        assertEquals(emptyList<String>(), faults)
    }

    @Test fun herSitesOpen() {
        show("<a $big href='https://second.test/a'>x</a>") {
            tap()
            assertTrue(wait(5_000) { "shown second.test" in events() })
        }
        show("<a $big target=_blank href='https://second.test/a'>x</a>") {
            tap()
            assertTrue(wait(5_000) { "shown second.test" in events() })
        }
        show("<a $big href='http://second.test/a'>x</a>") {
            tap()
            assertTrue(wait(5_000) { "shown second.test" in events() })
        }
        show("<form method=post action='/form'><button $big>x</button></form>") {
            tap()
            // An engine of before the rule posts no form.
            val posts = WebViewFeature.isFeatureSupported(WebViewFeature.DOCUMENT_START_SCRIPT)
            assertEquals(posts, wait(5_000) { "POST hers.test/form" in Web.requests })
        }
    }

    @Test fun aFrameIsEmptyAndPartsLoadFromAnySite() {
        Web.pages["other.test/dot.gif"] = Web.dot()
        Web.pages["other.test/part.js"] = MockResponse().setHeader("Content-Type", "text/javascript").setBody("window.part=1")
        show("<iframe src='/f'></iframe><img src='https://other.test/dot.gif'><script src='https://other.test/part.js'></script>") {
            assertTrue("the picture", wait(5_000) { js("document.images[0].naturalWidth") == "1" })
            assertEquals("the script", "1", js("window.part"))
            assertTrue("the frame", "GET hers.test/f" !in Web.requests)
        }
    }

    @Test fun aSiteThatIsRemovedIsClosedToThePage() {
        show("<script>function go(){location='https://second.test/a'}</script>") {
            js("go()")
            assertTrue(wait(5_000) { "shown second.test" in events() })
            onActivity { it.give(Sites(listOf("hers.test"))) }
            Web.requests.clear()
            onActivity { it.page.reload() }
            assertTrue(wait(5_000) { "refused second.test" in events() })
            // The page on the screen still asks for its icon.  The App closes the Browser then.
            assertEquals(emptyList<String>(), Web.requests.filter { !it.endsWith("/favicon.ico") })
        }
        Web.requests.clear()
        ActivityScenario.launch(TestActivity::class.java).use {
            it.onActivity { a -> a.give(Sites.none); a.page.loadUrl("https://hers.test/") }
            SystemClock.sleep(2_000)
            assertEquals(emptyList<String>(), Web.requests.toList())
        }
    }

    @Test fun noOtherAppOpens() {
        val links = listOf("tel:123", "mailto:a@other.test", "market://details?id=a.b", "sms:123",
            "intent://other.test/#Intent;scheme=https;action=android.intent.action.VIEW;end",
            "intent:#Intent;action=android.settings.SETTINGS;end", "content://a.b/c", "file:///sdcard/a.html")
        for (link in links) show("<a $big href='$link'>x</a>") {
            tap()
            wait(1_500) { js("window.tapped") == "1" }
            SystemClock.sleep(700)
            assertEquals(link, Lifecycle.State.RESUMED, state)
            assertEquals(link, "https://hers.test/", url())
        }
    }

    @Test fun aFileIsNotLoaded() {
        Web.pages["hers.test/file"] = MockResponse().setHeader("Content-Type", "application/zip")
            .setHeader("Content-Disposition", "attachment; filename=a.zip").setBody("abc")
        show("<a $big href='/file'>x</a>") {
            tap()
            assertTrue(wait(5_000) { "GET hers.test/file" in Web.requests })
            SystemClock.sleep(700)
            assertEquals(Lifecycle.State.RESUMED, state)
            assertEquals("https://hers.test/", url())
        }
    }
}
