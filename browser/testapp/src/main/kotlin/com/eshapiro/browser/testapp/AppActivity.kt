package com.eshapiro.browser.testapp

import android.app.Activity
import android.content.Intent
import android.os.Bundle
import android.widget.TextView
import com.eshapiro.browser.Opener
import java.util.concurrent.CopyOnWriteArrayList

/** The App of the tests: one page with one word, the [Opener], and how the Browser ended. */
class AppActivity : Activity() {
    lateinit var opener: Opener
        private set
    val ends = CopyOnWriteArrayList<Opener.Ended>()

    override fun onCreate(state: Bundle?) {
        super.onCreate(state)
        opener = Opener(this) { ends += it }
        setContentView(TextView(this).apply { text = "the App"; setPadding(50, 300, 50, 50) })
    }

    @Deprecated("The App's own activity has this one too")
    override fun onActivityResult(request: Int, result: Int, data: Intent?) {
        if (!opener.onActivityResult(request, result, data)) super.onActivityResult(request, result, data)
    }
}
