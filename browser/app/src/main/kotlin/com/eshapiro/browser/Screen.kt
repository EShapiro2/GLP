package com.eshapiro.browser

import android.annotation.SuppressLint
import android.content.Context
import android.graphics.Color
import android.graphics.Typeface
import android.graphics.drawable.Drawable
import android.graphics.drawable.GradientDrawable
import android.net.Uri
import android.text.TextUtils
import android.view.Gravity
import android.view.View
import android.view.ViewGroup.LayoutParams.MATCH_PARENT
import android.view.ViewGroup.LayoutParams.WRAP_CONTENT
import android.widget.Button
import android.widget.FrameLayout
import android.widget.ImageButton
import android.widget.LinearLayout
import android.widget.TextView

/** What the App gives the Browser to show.  The Browser has no word of its own. */
class Look(
    /** The App's name and icon, on the button back to the App. */
    val name: CharSequence,
    val icon: Drawable?,
    /** The sign of the button that ends the Browser with [End.Help]; null for no button. */
    val help: String?,
    /** The word of the button that ends the Browser with [End.Ask]; null for no button. */
    val ask: String?,
)

/** How the Browser ends.  The App goes on from it. */
sealed class End {
    object Back : End()
    object Help : End()

    /** The person asks the App for the page at [address], which it did not allow. */
    data class Ask(val address: String) : End()
}

/**
 * The Browser's one screen: a bar with the App's button, the site, the way back
 * and [Look.help]; and under it the page, or the notice of a page that is not there.
 * Only a press of the person ends it, never a page.
 */
@SuppressLint("ViewConstructor")
class Screen(context: Context, private val gate: Gate, private val look: Look, private val end: (End) -> Unit) :
    LinearLayout(context), PageView.Events {
    private class Notice(val sign: String, val address: String?)

    var page: PageView? = PageView(context, gate, this)
        private set
    private var first = ""

    /** The address of the page on the screen; before the first page, null. */
    private var shown: String? = null
    private var notice: Notice? = null

    private val site = text(18f).apply {
        typeface = Typeface.DEFAULT_BOLD
        isSingleLine = true
        // The end of a domain says whose it is.
        ellipsize = TextUtils.TruncateAt.START
    }
    private val back = button("◀", 30f, PURPLE) { goBack() }
    private val sheet = LinearLayout(context).apply {
        orientation = VERTICAL
        gravity = Gravity.CENTER
        setBackgroundColor(Color.WHITE)
        setPadding(dp(20), dp(20), dp(20), dp(20))
    }

    init {
        orientation = VERTICAL
        fitsSystemWindows = true
        val app = ImageButton(context).apply {
            setImageDrawable(look.icon)
            scaleType = android.widget.ImageView.ScaleType.FIT_CENTER
            background = null
            setPadding(dp(6), dp(6), dp(6), dp(6))
            contentDescription = look.name
            setOnClickListener { end(End.Back) }
        }
        val bar = LinearLayout(context).apply {
            gravity = Gravity.CENTER_VERTICAL
            setBackgroundColor(TINT)
            addView(app, LayoutParams(dp(56), dp(56)))
            addView(site, LayoutParams(0, WRAP_CONTENT, 1f))
            addView(back, LayoutParams(WRAP_CONTENT, WRAP_CONTENT))
            look.help?.let { addView(button(it, 26f, INK) { end(End.Help) }, LayoutParams(WRAP_CONTENT, WRAP_CONTENT)) }
        }
        addView(bar, LayoutParams(MATCH_PARENT, WRAP_CONTENT))
        val body = FrameLayout(context)
        body.addView(page, FrameLayout.LayoutParams(MATCH_PARENT, MATCH_PARENT))
        body.addView(sheet, FrameLayout.LayoutParams(MATCH_PARENT, MATCH_PARENT))
        addView(body, LayoutParams(MATCH_PARENT, 0, 1f))
        draw()
    }

    fun open(address: String) {
        first = address
        page?.open(address)
        draw()
    }

    /** Closes the page, and erases what it stored. */
    fun close() {
        val old = page ?: return
        page = null
        shown = null
        (old.parent as? FrameLayout)?.removeView(old)
        old.close()
    }

    /** From a notice to the page, then back in the page, then to the App. */
    fun goBack() {
        val open = page
        when {
            open == null || shown == null -> end(End.Back)
            notice != null -> notice = null
            open.canGoBack() -> open.goBack()
            else -> end(End.Back)
        }
        draw()
    }

    override fun shown(address: String) {
        shown = address
        draw()
    }

    override fun refused(address: String) {
        notice = Notice(REFUSED, address)
        draw()
    }

    override fun failed(address: String?) {
        close()
        notice = Notice(FAILED, address ?: first)
        draw()
    }

    override fun lost(address: String) {
        close()
        refused(address)
    }

    // The look.

    private fun draw() {
        site.text = host(shown ?: first)
        back.visibility = if (shown != null && notice == null && page?.canGoBack() == true) VISIBLE else INVISIBLE
        page?.visibility = if (notice == null) VISIBLE else INVISIBLE
        sheet.visibility = if (notice != null) VISIBLE else GONE
        sheet.removeAllViews()
        val now = notice ?: return
        sheet.addView(text(64f, now.sign))
        sheet.addView(text(22f, host(now.address)).apply { setPadding(0, dp(16), 0, dp(32)) })
        val ask = look.ask
        if (now.sign == REFUSED && ask != null) {
            sheet.addView(wide(ask, true) { end(End.Ask(now.address!!)) }, wideParams())
        }
        sheet.addView(wide("◀", false) { goBack() }, wideParams())
    }

    /** The site of [address], or the friend whose page it is. */
    private fun host(address: String?) = when {
        address == null -> ""
        gate.friend != null && address.startsWith(Link.WEBSITE) -> gate.friend!!
        else -> Uri.parse(address).host ?: ""
    }

    private fun dp(n: Int) = (n * resources.displayMetrics.density).toInt()

    private fun text(size: Float, words: String = "") = TextView(context).apply {
        textSize = size
        setTextColor(INK)
        gravity = Gravity.CENTER
        text = words
    }

    private fun button(words: String, size: Float, color: Int, press: () -> Unit) = Button(context).apply {
        text = words
        textSize = size
        setTextColor(color)
        isAllCaps = false
        background = null
        minWidth = dp(52)
        minimumWidth = dp(52)
        minHeight = dp(56)
        setPadding(dp(4), 0, dp(4), 0)
        setOnClickListener { press() }
    }

    private fun wide(words: String, full: Boolean, press: () -> Unit) =
        button(words, 20f, if (full) Color.WHITE else PURPLE, press).apply {
            if (words == "◀") textSize = 28f
            background = GradientDrawable().apply {
                cornerRadius = dp(28).toFloat()
                setColor(if (full) PURPLE else Color.WHITE)
                setStroke(dp(2), PURPLE)
            }
        }

    private fun wideParams() = LayoutParams(MATCH_PARENT, WRAP_CONTENT).apply { topMargin = dp(12) }

    companion object {
        const val REFUSED = "🌐🚫"
        const val FAILED = "🌐💤"
        private val INK = Color.parseColor("#231A38")
        private val PURPLE = Color.parseColor("#7552C4")
        private val TINT = Color.parseColor("#F1ECFB")
    }
}
