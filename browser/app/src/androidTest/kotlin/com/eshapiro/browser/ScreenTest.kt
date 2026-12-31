package com.eshapiro.browser

import android.content.Intent
import android.graphics.Bitmap
import android.os.SystemClock
import android.view.MotionEvent
import android.view.View
import android.view.ViewGroup
import android.widget.Button
import android.widget.ImageButton
import android.widget.TextView
import androidx.test.core.app.ActivityScenario
import androidx.test.ext.junit.runners.AndroidJUnit4
import androidx.test.platform.app.InstrumentationRegistry
import org.junit.After
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Before
import org.junit.Test
import org.junit.runner.RunWith
import java.io.File

/** The Browser's screen: its buttons, what a screen reader reads, and large letters. */
@RunWith(AndroidJUnit4::class)
class ScreenTest {
    private val test = InstrumentationRegistry.getInstrumentation()

    @Before fun start() {
        Web.start()
        Web.clear()
        Web.pages["hers.test/"] = Web.html("<h1>The red fox</h1><p>The fox hunts at night.</p>" +
            "<a style='display:block;height:80vh' href='/b'>What does it eat?</a>" +
            "<script>function go(a){location=a}</script>")
    }

    @After fun end() = Web.clear()

    private fun show(letters: Float = 1f, block: ActivityScenario<ScreenActivity>.() -> Unit) {
        val intent = Intent(test.targetContext, ScreenActivity::class.java).putExtra(ScreenActivity.LETTERS, letters)
        ActivityScenario.launch<ScreenActivity>(intent).use {
            assertTrue("the page came", it.wait { page?.progress == 100 && page?.url == "https://hers.test/" })
            it.block()
        }
    }

    private fun ActivityScenario<ScreenActivity>.wait(ms: Long = 20_000, until: Screen.() -> Boolean): Boolean {
        val end = SystemClock.uptimeMillis() + ms
        var is1 = false
        while (!is1 && SystemClock.uptimeMillis() < end) {
            SystemClock.sleep(100)
            onActivity { is1 = it.screen.until() }
        }
        return is1
    }

    private fun View.all(): List<View> =
        if (this is ViewGroup && this !is PageView) (0 until childCount).flatMap { getChildAt(it).all() } else listOf(this)

    private fun Screen.seen() = all().filter { it.isShown }

    /** What a screen reader reads of each view, in the order of the screen. */
    private fun Screen.words() = seen().filter { it !is PageView }
        .map { (it.contentDescription ?: (it as? TextView)?.text ?: "").toString() }

    private fun ActivityScenario<ScreenActivity>.press(word: String) = onActivity { a ->
        a.screen.seen().last { (it as? Button)?.text == word || it is ImageButton && it.contentDescription == word }.performClick()
    }

    private fun ActivityScenario<ScreenActivity>.go(address: String) = onActivity {
        it.screen.page!!.evaluateJavascript("go('$address')", null)
    }

    private fun ActivityScenario<ScreenActivity>.ends(): List<End> {
        var all = emptyList<End>()
        onActivity { all = it.ends.toList() }
        return all
    }

    private fun picture(name: String) {
        test.waitForIdleSync()
        SystemClock.sleep(700)
        // Gradle fetches this directory from the phone.
        val dir = InstrumentationRegistry.getArguments().getString("additionalTestOutputDir")?.let(::File)
            ?: test.targetContext.getExternalFilesDir(null)!!
        dir.mkdirs()
        val file = File(dir, "$name.jpg")
        test.uiAutomation.takeScreenshot()?.let { b ->
            val small = Bitmap.createScaledBitmap(b, 360, 360 * b.height / b.width, true)
            file.outputStream().use { small.compress(Bitmap.CompressFormat.JPEG, 80, it) }
        }
    }

    @Test fun thePageAndTheBar() = show {
        assertTrue(wait { words() == listOf("Childhood", "hers.test", "🆘") })
        picture("page")
        press("🆘")
        press("Childhood")
        assertEquals(listOf(End.Help, End.Back), ends())
    }

    @Test fun aPageThatIsNotAllowed() = show {
        go("https://videos.test/a?b=1")
        assertTrue(wait { words() == listOf("Childhood", "hers.test", "🆘", "🌐🚫", "videos.test", "Allow", "◀") })
        picture("refused")
        assertEquals("a page ends nothing", emptyList<End>(), ends())
        press("Allow")
        assertEquals(listOf<End>(End.Ask("https://videos.test/a?b=1")), ends())
        press("◀")
        assertTrue("the page is there again", wait { words() == listOf("Childhood", "hers.test", "🆘") && page!!.isShown })
        assertEquals(1, ends().size)
        assertEquals(emptyList<String>(), Web.at("videos.test"))
    }

    /** A finger on the middle of the page.  The engine keeps no way back from a page that a script left. */
    private fun ActivityScenario<ScreenActivity>.tap() {
        SystemClock.sleep(400)
        val at = IntArray(2)
        onActivity { a ->
            val page = a.screen.page!!
            page.getLocationOnScreen(at)
            at[0] += page.width / 2
            at[1] += page.height / 2
        }
        val now = SystemClock.uptimeMillis()
        for ((k, action) in listOf(MotionEvent.ACTION_DOWN, MotionEvent.ACTION_UP).withIndex()) {
            val e = MotionEvent.obtain(now, now + 60L * k, action, at[0].toFloat(), at[1].toFloat(), 0)
            test.sendPointerSync(e)
            e.recycle()
        }
    }

    @Test fun theWayBackInThePage() = show {
        tap()
        assertTrue("the second page", wait { page?.url == "https://hers.test/b" })
        assertTrue("the way back", wait { "◀" in words() })
        picture("back")
        press("◀")
        assertTrue("the first page", wait { page?.url == "https://hers.test/" && "◀" !in words() })
        assertEquals(emptyList<End>(), ends())
        onActivity { it.screen.goBack() }
        assertEquals(listOf<End>(End.Back), ends())
    }

    @Test fun largeLetters() = show(2f) {
        picture("page-large")
        go("https://videos.test/")
        assertTrue(wait { "Allow" in words() })
        picture("refused-large")
        onActivity { a ->
            val place = IntArray(2)
            for (v in a.screen.seen().filter { it is Button || it is ImageButton }) {
                v.getLocationInWindow(place)
                val name = (v as? Button)?.text ?: v.contentDescription
                assertTrue("$name is on the screen", place[1] + v.height <= a.screen.rootView.height && place[0] + v.width <= a.screen.rootView.width)
                assertTrue("$name is large enough for a finger", minOf(v.width, v.height) >= 48 * a.resources.displayMetrics.density)
                (v as? Button)?.layout?.let { assertTrue("$name is cut", it.height <= v.height && it.lineCount == 1) }
            }
        }
    }
}
