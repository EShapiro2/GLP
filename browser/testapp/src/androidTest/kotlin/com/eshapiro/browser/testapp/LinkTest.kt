package com.eshapiro.browser.testapp

import android.content.ComponentName
import android.content.pm.PackageManager
import android.content.pm.PermissionInfo
import android.graphics.Bitmap
import android.graphics.Color
import android.os.Handler
import android.os.Looper
import android.os.SystemClock
import androidx.test.core.app.ActivityScenario
import androidx.test.ext.junit.runners.AndroidJUnit4
import androidx.test.platform.app.InstrumentationRegistry
import androidx.test.uiautomator.By
import androidx.test.uiautomator.BySelector
import androidx.test.uiautomator.UiDevice
import androidx.test.uiautomator.Until
import com.eshapiro.browser.Link
import com.eshapiro.browser.Opener
import com.eshapiro.browser.Opener.Ended
import com.eshapiro.browser.Web
import org.junit.AfterClass
import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNotNull
import org.junit.Assert.assertTrue
import org.junit.Before
import org.junit.Test
import org.junit.runner.RunWith
import java.io.File
import java.util.concurrent.CopyOnWriteArrayList

/** The App opens the Browser, another app on the phone, answers it, hears how it ended, and closes it. */
@RunWith(AndroidJUnit4::class)
class LinkTest {
    private val phone = UiDevice.getInstance(InstrumentationRegistry.getInstrumentation())
    private val context = InstrumentationRegistry.getInstrumentation().targetContext
    private val browser: BySelector = By.pkg(Link.PACKAGE)

    @Before fun start() {
        // The Browser is another process, so its requests come by the phone's proxy.
        Web.start { phone.executeShellCommand("settings put global http_proxy 127.0.0.1:$it") }
        Web.clear()
        Web.pages["hers.test/"] = Web.html("<a style='display:block;height:90vh;font-size:30px' href='https://second.test/a'>fox</a>")
        Web.pages["second.test/a"] = Web.html("<a style='display:block;height:90vh;font-size:30px' href='https://other.test/b'>owl</a>")
    }

    companion object {
        @JvmStatic @AfterClass fun end() {
            UiDevice.getInstance(InstrumentationRegistry.getInstrumentation()).executeShellCommand("settings put global http_proxy :0")
        }
    }

    private fun wait(ms: Long = 20_000, until: () -> Boolean): Boolean {
        val end = SystemClock.uptimeMillis() + ms
        while (!until() && SystemClock.uptimeMillis() < end) SystemClock.sleep(100)
        return until()
    }

    private fun ActivityScenario<AppActivity>.ends(): List<Ended> {
        var all = emptyList<Ended>()
        onActivity { all = it.ends.toList() }
        return all
    }

    private fun ActivityScenario<AppActivity>.open(address: String): Boolean {
        var opened = false
        onActivity {
            val icon = Bitmap.createBitmap(96, 96, Bitmap.Config.ARGB_8888).apply { eraseColor(Color.parseColor("#7552C4")) }
            opened = it.opener.open(address, "Childhood", icon, "🆘", "Allow")
        }
        return opened
    }

    /** Opens hers.test with two sites, and waits until it is on the screen. */
    private fun show(block: ActivityScenario<AppActivity>.() -> Unit) = ActivityScenario.launch(AppActivity::class.java).use {
        it.onActivity { a -> a.opener.take(listOf("hers.test", "second.test")) }
        assertTrue("the App opened the Browser", it.open("https://hers.test/"))
        assertTrue("the page came", wait { "GET hers.test/" in Web.requests })
        assertNotNull("the Browser is on the screen", phone.wait(Until.findObject(By.pkg(Link.PACKAGE).text("hers.test")), 20_000))
        SystemClock.sleep(1_000)
        it.block()
    }

    private fun press(what: BySelector) = phone.wait(Until.findObject(what.pkg(Link.PACKAGE)), 10_000)!!.click()

    private fun tapPage() = phone.click(phone.displayWidth / 2, phone.displayHeight / 2)

    private fun gone() = phone.wait(Until.gone(browser), 10_000)

    private fun picture(name: String) {
        val dir = InstrumentationRegistry.getArguments().getString("additionalTestOutputDir")?.let(::File) ?: return
        dir.mkdirs()
        InstrumentationRegistry.getInstrumentation().uiAutomation.takeScreenshot()?.let { b ->
            val small = Bitmap.createScaledBitmap(b, 360, 360 * b.height / b.width, true)
            File(dir, "$name.jpg").outputStream().use { small.compress(Bitmap.CompressFormat.JPEG, 80, it) }
        }
    }

    @Test fun herSitesOpenAndARequestComesBack() = show {
        picture("link-page")
        tapPage()
        assertTrue("the second site", wait { "GET second.test/a" in Web.requests })
        assertNotNull(phone.wait(Until.findObject(By.pkg(Link.PACKAGE).text("second.test")), 10_000))
        SystemClock.sleep(1_000)
        tapPage()
        press(By.text("Allow"))
        assertTrue(gone())
        assertTrue(wait { ends() == listOf<Ended>(Ended.Request("other.test", "https://other.test/b")) })
        assertEquals("no page of another site", emptyList<String>(), Web.at("other.test"))
        assertTrue("it opens again", open("https://second.test/a"))
        assertTrue(phone.wait(Until.hasObject(browser), 10_000))
        press(By.desc("Childhood"))
        assertTrue(wait { ends().size == 2 && ends()[1] == Ended.Back })
    }

    @Test fun theSignForHelp() = show {
        press(By.text("🆘"))
        assertTrue(gone())
        assertTrue(wait { ends() == listOf<Ended>(Ended.Help) })
    }

    @Test fun theWayBackOfThePhone() = show {
        phone.pressBack()
        assertTrue(gone())
        assertTrue(wait { ends() == listOf<Ended>(Ended.Back) })
    }

    @Test fun aSiteThatIsRemovedIsClosed() = show {
        // Another site goes, and the page stays.
        onActivity { it.opener.take(listOf("hers.test")) }
        assertFalse(phone.wait(Until.gone(browser), 2_000))
        onActivity { it.opener.take(emptyList()) }
        assertTrue("the App closed the Browser", gone())
        assertTrue(wait { ends() == listOf<Ended>(Ended.Back) })
        assertFalse("it opens no more", open("https://hers.test/"))
    }

    @Test fun aFriendsWebsite() = ActivityScenario.launch(AppActivity::class.java).use {
        val asked = CopyOnWriteArrayList<String>()
        val links = { to: String -> "<a style='display:block;height:90vh;font-size:30px' href='$to'>fox</a>" }
        // More than one parcel holds, and later than the question.
        val site = Opener.Website("Ali") { path, give ->
            asked += path
            val page = when (path) {
                "" -> links("on/a b") + "<!--" + "x".repeat(2_000_000) + "-->"
                "on/a b" -> links("https://other.test/b")
                else -> null
            }
            Handler(Looper.getMainLooper()).postDelayed({ give(page) }, 300)
        }
        val open = { path: String ->
            var opened = false
            it.onActivity { a -> opened = a.opener.open(site, path, "Childhood", null, null, "Allow") }
            opened
        }
        assertTrue(open(""))
        assertNotNull("the bar has the friend's name", phone.wait(Until.findObject(By.pkg(Link.PACKAGE).text("Ali")), 20_000))
        assertNotNull("the page", phone.wait(Until.findObject(By.pkg(Link.PACKAGE).textContains("fox")), 20_000))
        SystemClock.sleep(1_000)
        picture("link-friend")
        tapPage()
        assertTrue("another page of the friend: $asked", wait { asked.toList() == listOf("", "on/a b") })
        SystemClock.sleep(2_000)
        tapPage()
        press(By.text("Allow"))
        assertTrue(gone())
        assertTrue(wait { it.ends() == listOf<Ended>(Ended.Request("other.test", "https://other.test/b")) })
        assertTrue(open("none"))
        assertNotNull("no such page", phone.wait(Until.findObject(By.pkg(Link.PACKAGE).text("🌐💤")), 20_000))
        assertEquals("nothing came from the web", emptyList<String>(), Web.requests.filter { r -> ".test/" in r })
    }

    @Test fun onlyAnAppOfTheKeyOpensTheBrowser() {
        val packages = context.packageManager
        val door = packages.getActivityInfo(ComponentName(Link.PACKAGE, Link.ACTIVITY), 0)
        assertEquals(Link.PERMISSION, door.permission)
        @Suppress("DEPRECATION")
        val level = packages.getPermissionInfo(Link.PERMISSION, 0).protectionLevel and PermissionInfo.PROTECTION_MASK_BASE
        assertEquals(PermissionInfo.PROTECTION_SIGNATURE, level)
        assertEquals(PackageManager.PERMISSION_GRANTED, packages.checkPermission(Link.PERMISSION, context.packageName))
        assertEquals(PackageManager.PERMISSION_DENIED, packages.checkPermission(Link.PERMISSION, "com.android.shell"))
        val doors = packages.queryIntentActivities(android.content.Intent(android.content.Intent.ACTION_MAIN)
            .addCategory(android.content.Intent.CATEGORY_LAUNCHER).setPackage(Link.PACKAGE), 0)
        assertEquals("no icon among the phone's apps", 0, doors.size)
    }
}
