package com.eshapiro.browser

import android.os.SystemClock
import androidx.test.core.app.ActivityScenario
import androidx.test.ext.junit.runners.AndroidJUnit4
import androidx.test.platform.app.InstrumentationRegistry
import androidx.test.uiautomator.UiDevice
import org.junit.After
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Before
import org.junit.Test
import org.junit.runner.RunWith

/** A page of a friend's website, which tries to tell the web that somebody reads it. */
@RunWith(AndroidJUnit4::class)
class FriendTest {
    private val tries = mapOf(
        "img" to "<img src='https://other.test/img'>",
        "style" to "<link rel=stylesheet href='https://other.test/style'>",
        "import" to "<style>@import 'https://other.test/import';</style>",
        "frame" to "<iframe src='https://other.test/frame'></iframe>",
        "object" to "<object data='https://other.test/object' type='text/html'></object>",
        "video" to "<video src='https://other.test/video' preload=auto></video>",
        "script" to "<script>fetch('https://other.test/script',{mode:'no-cors'})</script>",
        "handler" to "<img src='data:,' onerror=\"new Image().src='https://other.test/handler'\">",
        "move" to "<script>location='https://other.test/move'</script>",
        "refresh" to "<meta http-equiv=refresh content='0;url=https://other.test/refresh'>",
        "preconnect" to "<link rel=preconnect href='https://other.test'>",
        "prefetch" to "<link rel=prefetch href='https://other.test/prefetch'>",
        "preload" to "<link rel=preload as=image href='https://other.test/preload'>",
    )

    @Before fun start() {
        Web.start()
        Web.clear()
    }

    @After fun end() = Web.clear()

    /** Whether the page of [name] reaches the web, as a page of a site or as a friend's. */
    private fun reaches(name: String, friends: Boolean): Boolean {
        Web.clear()
        val page = "<!DOCTYPE html><html><head></head><body>${tries[name]}</body></html>"
        if (!friends) Web.pages["hers.test/"] = Web.html(tries[name]!!)
        ActivityScenario.launch(TestActivity::class.java).use {
            it.onActivity { a ->
                a.give(Sites(listOf("hers.test", "other.test")))
                a.page.strict = false
                a.friend = "Ali"
                a.pages[""] = page
                a.page.open(if (friends) Link.WEBSITE else "https://hers.test/")
            }
            SystemClock.sleep(3_000)
        }
        return "other.test" in Web.connects || Web.at("other.test").isNotEmpty()
    }

    @Test fun aFriendsPageTellsTheWebNothing() {
        val work = tries.keys.filter { reaches(it, false) }
        android.util.Log.i("LeaveTest", "friend: a page of a site reaches the web by $work")
        assertTrue("the tries are tries: $work", work.containsAll(listOf("img", "style", "frame", "script", "move", "refresh")))
        assertEquals(emptyList<String>(), tries.keys.filter { reaches(it, true) })
    }

    @Test fun aPressLeadsToTheWeb() {
        ActivityScenario.launch(TestActivity::class.java).use {
            it.onActivity { a ->
                a.give(Sites(listOf("hers.test")))
                a.friend = "Ali"
                a.pages[""] = "<!DOCTYPE html><meta name=viewport content='width=device-width'>" +
                    "<a style='display:block;height:90vh' href='https://hers.test/a'>fox</a>"
                a.page.open(Link.WEBSITE)
            }
            SystemClock.sleep(3_000)
            val phone = UiDevice.getInstance(InstrumentationRegistry.getInstrumentation())
            phone.click(phone.displayWidth / 2, phone.displayHeight / 2)
            val end = SystemClock.uptimeMillis() + 10_000
            while ("GET hers.test/a" !in Web.requests && SystemClock.uptimeMillis() < end) SystemClock.sleep(100)
            assertTrue("${Web.requests}", "GET hers.test/a" in Web.requests)
        }
    }

    @Test fun withNoFriendTheAddressIsRefused() {
        ActivityScenario.launch(TestActivity::class.java).use {
            it.onActivity { a ->
                a.give(Sites(listOf("hers.test")))
                a.pages[""] = "x"
                a.page.open(Link.WEBSITE)
            }
            SystemClock.sleep(2_000)
            it.onActivity { a -> assertEquals(listOf("refused friend.invalid"), a.events.distinct()) }
        }
    }
}
