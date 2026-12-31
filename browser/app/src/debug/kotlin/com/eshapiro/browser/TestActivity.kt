package com.eshapiro.browser

import android.app.Activity
import android.os.Bundle
import java.util.concurrent.CopyOnWriteArrayList

/** Shows one [PageView], for which the test is the App, and notes what it reports. */
class TestActivity : Activity(), PageView.Events {
    lateinit var page: PageView
        private set
    @Volatile
    private var sites = Sites.none

    /** Whether the page ends as a plain web view does, with nothing erased. */
    var keep = false
    val events = CopyOnWriteArrayList<String>()

    override fun onCreate(state: Bundle?) {
        super.onCreate(state)
        page = PageView(this, { sites.allows(it) }, this)
        setContentView(page)
    }

    fun give(now: Sites) {
        sites = now
    }

    override fun onDestroy() {
        if (keep) page.destroy() else page.close()
        super.onDestroy()
    }

    override fun shown(address: String) { events += "shown ${Sites.hostOf(address)}" }
    override fun refused(address: String) { events += "refused ${Sites.hostOf(address)}" }
    override fun failed(address: String?) { events += "failed $address" }
    override fun lost(address: String) { events += "lost ${Sites.hostOf(address)}" }
}
