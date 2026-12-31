package com.eshapiro.browser

import android.app.Activity
import android.os.Bundle
import android.view.ContextThemeWrapper
import java.util.concurrent.CopyOnWriteArrayList

/** Shows the Browser's [Screen], for which the test is the App, in letters [LETTERS] times as large. */
class ScreenActivity : Activity() {
    lateinit var screen: Screen
        private set
    val ends = CopyOnWriteArrayList<End>()

    override fun onCreate(state: Bundle?) {
        super.onCreate(state)
        val large = ContextThemeWrapper(this, android.R.style.Theme_Material_Light_NoActionBar)
        large.applyOverrideConfiguration(
            android.content.res.Configuration().apply { fontScale = intent.getFloatExtra(LETTERS, 1f) },
        )
        val sites = Sites(listOf("hers.test"))
        val look = Look("Childhood", getDrawable(android.R.drawable.ic_menu_myplaces), "🆘", "Allow")
        screen = Screen(large, { sites.allows(it) }, look) { ends += it }
        setContentView(screen)
        screen.open("https://hers.test/")
    }

    override fun onDestroy() {
        screen.close()
        super.onDestroy()
    }

    companion object {
        const val LETTERS = "letters"
    }
}
