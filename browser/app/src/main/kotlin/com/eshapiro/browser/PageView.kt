package com.eshapiro.browser

import android.annotation.SuppressLint
import android.content.Context
import android.graphics.Bitmap
import android.net.Uri
import android.os.Build
import android.view.View
import android.view.textclassifier.TextClassifier
import android.webkit.CookieManager
import android.webkit.GeolocationPermissions
import android.webkit.PermissionRequest
import android.webkit.RenderProcessGoneDetail
import android.webkit.WebChromeClient
import android.webkit.WebResourceError
import android.webkit.WebResourceRequest
import android.webkit.WebResourceResponse
import android.webkit.WebSettings
import android.webkit.WebStorage
import android.webkit.WebView
import android.webkit.WebViewClient
import androidx.webkit.ScriptHandler
import androidx.webkit.WebStorageCompat
import androidx.webkit.WebViewCompat
import androidx.webkit.WebViewFeature
import java.io.ByteArrayInputStream

/** The App, which decides each page.  The Browser knows no reason for its answer. */
fun interface Gate {
    /** Whether the page at [address] of the web may open.  Any thread may ask. */
    fun allows(address: String): Boolean

    /** The name of the friend whose website is shown too, or null. */
    val friend: String? get() = null

    /** The page under [path] of the friend's website, as HTML in UTF-8, or null for no page. */
    fun page(path: String): ByteArray? = null
}

/**
 * The phone's web view, which asks [gate] for each page before it opens: a link,
 * a redirect, a form, a new window and a frame each open a page.  A part that is
 * no page, as a picture or a script, loads from any site, which gets and sets no
 * cookie.  What the pages stored is erased when the view closes, and again before
 * the first page of the next view, since the phone may end the Browser at any time.
 *
 * The App gives the pages of a friend's website.  Such a page runs no script, loads
 * nothing from the web, and leads to the web only at a press of the person, so nobody
 * on the web learns who reads it.
 */
@SuppressLint("SetJavaScriptEnabled", "ViewConstructor")
class PageView(context: Context, private val gate: Gate, private val events: Events) : WebView(context) {
    interface Events {
        /** The page at [address] is on the screen. */
        fun shown(address: String)

        /** The page at [address] was not allowed, and is not opened. */
        fun refused(address: String)

        /** The page at [address] did not load, or the engine ended. */
        fun failed(address: String?)

        /** The page at [address] was not allowed, and took the view: close it. */
        fun lost(address: String)
    }

    private var script: ScriptHandler? = null

    /**
     * Whether a frame shows no page of the web, and a form goes to the page's own
     * site.  The engine reports a redirect inside a frame, and one of a posted form,
     * to no app, so the App cannot be asked.  The App of a child sets it.
     */
    @Volatile
    var strict = true
        set(value) {
            field = value
            script?.remove()
            script = if (value && holdsRule) {
                WebViewCompat.addDocumentStartJavaScript(this, RULE, setOf("*"))
            } else {
                null
            }
        }

    /**
     * Whether the engine takes [RULE].  If not, a strict page posts no form at all,
     * since the engine reports to nobody where a posted form is redirected.
     */
    private val holdsRule = WebViewFeature.isFeatureSupported(WebViewFeature.DOCUMENT_START_SCRIPT)

    init {
        settings.apply {
            javaScriptEnabled = true
            domStorageEnabled = true
            allowFileAccess = false
            allowContentAccess = false
            javaScriptCanOpenWindowsAutomatically = false
            mixedContentMode = WebSettings.MIXED_CONTENT_NEVER_ALLOW
            builtInZoomControls = true
            displayZoomControls = false
            useWideViewPort = true
            loadWithOverviewMode = true
            // The menu on selected text leads to no other app.
            setDisabledActionModeMenuItems(WebSettings.MENU_ITEM_SHARE or
                WebSettings.MENU_ITEM_WEB_SEARCH or WebSettings.MENU_ITEM_PROCESS_TEXT)
        }
        if (Build.VERSION.SDK_INT >= 26) {
            setTextClassifier(TextClassifier.NO_OP)
            setImportantForAutofill(View.IMPORTANT_FOR_AUTOFILL_NO_EXCLUDE_DESCENDANTS)
        }
        strict = true
        CookieManager.getInstance().setAcceptThirdPartyCookies(this, false)
        webViewClient = Client()
        webChromeClient = Chrome()
        // With no download listener, a file that is no page is not loaded.
    }

    private var closed = false

    /** Whether the page on the screen is of the friend's website. */
    private var friends = false

    /** Opens the first page, at [address], when nothing is left of the pages before it. */
    fun open(address: String) = erase { if (!closed) loadUrl(address) }

    /** Ends the view, and erases what its pages stored. */
    fun close() {
        if (closed) return
        closed = true
        stopLoading()
        clearCache(true)
        destroy()
        erase {}
    }

    private fun erase(done: () -> Unit) {
        val store = WebStorage.getInstance()
        if (WebViewFeature.isFeatureSupported(WebViewFeature.DELETE_BROWSING_DATA)) {
            WebStorageCompat.deleteBrowsingData(store) { done() }
        } else {
            store.deleteAllData()
            CookieManager.getInstance().removeAllCookies { done() }
        }
    }

    private fun isFriends(address: String) = gate.friend != null && address.startsWith(Link.WEBSITE)

    private fun may(address: String) = isFriends(address) ||
        (address.startsWith("https://") || address.startsWith("http://")) && gate.allows(address)

    private inner class Client : WebViewClient() {
        // Each link, script and redirect that opens a page in the whole view, but
        // not one of a form that posts.
        override fun shouldOverrideUrlLoading(view: WebView, request: WebResourceRequest): Boolean {
            val url = request.url.toString()
            // A friend's page opens a page of the web only at a press.
            if (friends && !isFriends(url) && !request.hasGesture()) return true
            if (may(url)) return false
            if (request.isForMainFrame) {
                val secure = "https://" + url.removePrefix("http://")
                if (url.startsWith("http://") && may(secure)) loadUrl(secure) else events.refused(url)
            }
            return true
        }

        // Each request, on a thread of the engine, but not a redirect.  One for a page
        // asks for text/html.  The answer 204 leaves the page that is there.
        override fun shouldInterceptRequest(view: WebView, request: WebResourceRequest): WebResourceResponse? {
            val main = request.isForMainFrame
            val accept = request.requestHeaders.entries.firstOrNull { it.key.equals("Accept", true) }?.value
            if (!main && accept?.contains("text/html") != true) return null
            val url = request.url.toString()
            if (main && isFriends(url)) return friendsPage(url)
            val posts = main && strict && !holdsRule && request.method != "GET"
            if ((main || !strict) && !posts && may(url)) return null
            if (main && !posts) post { events.refused(url) }
            return nothing()
        }

        private fun friendsPage(url: String): WebResourceResponse {
            val path = Uri.decode(url.removePrefix(Link.WEBSITE).substringBefore('#'))
            val page = gate.page(path) ?: return nothing().also { post { events.failed(url) } }
            return WebResourceResponse("text/html", "utf-8", 200, "OK", FRIENDS_RULE, ByteArrayInputStream(page))
        }

        private fun nothing() = WebResourceResponse(
            "text/html", "utf-8", 204, "No Content", emptyMap(), ByteArrayInputStream(ByteArray(0)),
        )

        // The address of the page that takes the view, whatever led to it.
        override fun onPageStarted(view: WebView, url: String, favicon: Bitmap?) = check(url)
        override fun doUpdateVisitedHistory(view: WebView, url: String, isReload: Boolean) = check(url)

        private fun check(url: String) {
            if (url == "about:blank") return
            friends = isFriends(url)
            if (may(url)) {
                events.shown(url)
            } else {
                stopLoading()
                events.lost(url)
            }
        }

        override fun onReceivedError(view: WebView, request: WebResourceRequest, error: WebResourceError) {
            if (request.isForMainFrame) events.failed(request.url.toString())
        }

        override fun onRenderProcessGone(view: WebView, detail: RenderProcessGoneDetail): Boolean {
            events.failed(url)
            return true
        }
    }

    private class Chrome : WebChromeClient() {
        override fun onPermissionRequest(request: PermissionRequest) = request.deny()
        override fun onGeolocationPermissionsShowPrompt(origin: String, callback: GeolocationPermissions.Callback) =
            callback.invoke(origin, false, false)
        // With no onCreateWindow, a new window opens in this view, by the same guards.
        // With no onShowFileChooser, a page gets no file of the phone.
    }

    companion object {
        /** What the engine holds a friend's page to: no script, no part from the web, no refresh. */
        private val FRIENDS_RULE = mapOf(
            "Content-Security-Policy" to "sandbox; default-src 'none'; style-src 'unsafe-inline'; img-src data:",
            "X-DNS-Prefetch-Control" to "off",
            "Referrer-Policy" to "no-referrer",
            "Cache-Control" to "no-store",
        )

        /** Puts the rule in a page, as a Content Security Policy, before the page loads. */
        private const val RULE = """(function () {
  var html = 'http://www.w3.org/1999/xhtml', root = document.documentElement;
  if (!root) return;
  var head = document.createElementNS(html, 'head'), meta = document.createElementNS(html, 'meta');
  meta.setAttribute('http-equiv', 'Content-Security-Policy');
  meta.setAttribute('content', "frame-src data: blob:; object-src data: blob:; form-action 'self'");
  head.appendChild(meta);
  root.insertBefore(head, root.firstChild);
  root.removeChild(head);
})();"""
    }
}
