package com.eshapiro.browser

import androidx.test.platform.app.InstrumentationRegistry
import androidx.webkit.ProxyConfig
import androidx.webkit.ProxyController
import okhttp3.mockwebserver.Dispatcher
import okhttp3.mockwebserver.MockResponse
import okhttp3.mockwebserver.MockWebServer
import okhttp3.mockwebserver.RecordedRequest
import okhttp3.mockwebserver.SocketPolicy
import okio.Buffer
import java.security.KeyStore
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.CopyOnWriteArrayList
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import javax.net.ssl.KeyManagerFactory
import javax.net.ssl.SSLContext

/** The web of the tests: a proxy inside the test, to which the web view sends each request of each site. */
object Web {
    /** What a site has at an address, as "hers.test/a". */
    val pages = ConcurrentHashMap<String, MockResponse>()

    /** Each request that came, as "GET hers.test/a". */
    val requests = CopyOnWriteArrayList<String>()

    /** The cookies that came with the last request of an address, as "hers.test/a". */
    val cookies = ConcurrentHashMap<String, String>()

    /** Each site to which the web view made a connection, with a request or without. */
    val connects = CopyOnWriteArrayList<String>()

    private val server = MockWebServer()
    private var started = false

    fun html(body: String) = MockResponse().setHeader("Content-Type", "text/html; charset=utf-8")
        .setHeader("Cache-Control", "no-store")
        .setBody("<!DOCTYPE html><html><head><meta name=viewport content='width=device-width'></head><body>$body</body></html>")

    fun dot() = MockResponse().setHeader("Content-Type", "image/gif").setHeader("Cache-Control", "no-store")
        .setBody(Buffer().write(android.util.Base64.decode("R0lGODlhAQABAIAAAAAAAP///yH5BAEAAAAALAAAAAABAAEAAAIBRAA7", 0)))

    fun to(code: Int, url: String) = MockResponse().setResponseCode(code).setHeader("Location", url)
        .setHeader("Cache-Control", "no-store")

    @Synchronized
    fun start(use: (port: Int) -> Unit = ::useHere) {
        if (started) return
        started = true
        val test = InstrumentationRegistry.getInstrumentation()
        val keys = KeyStore.getInstance("PKCS12")
        test.context.assets.open("server.p12").use { keys.load(it, "test".toCharArray()) }
        val factory = KeyManagerFactory.getInstance(KeyManagerFactory.getDefaultAlgorithm())
        factory.init(keys, "test".toCharArray())
        val tls = SSLContext.getInstance("TLS")
        tls.init(factory.keyManagers, null, null)
        server.dispatcher = object : Dispatcher() {
            override fun peek() = MockResponse().setSocketPolicy(SocketPolicy.UPGRADE_TO_SSL_AT_END)
            override fun dispatch(request: RecordedRequest): MockResponse {
                if (request.method == "CONNECT") {
                    connects += request.path!!.substringBefore(':')
                    return peek().clearHeaders()
                }
                val at = request.getHeader("Host")!!.substringBefore(':') + request.path
                requests += "${request.method} $at"
                request.getHeader("Cookie")?.let { cookies[at] = it }
                return pages[at] ?: html("<p>$at</p>")
            }
        }
        server.protocolNegotiationEnabled = false
        server.useHttps(tls.socketFactory, true)
        server.start()
        use(server.port)
    }

    /** Sends to [port] the requests of the web views of the test's own process. */
    private fun useHere(port: Int) {
        val ready = CountDownLatch(1)
        InstrumentationRegistry.getInstrumentation().runOnMainSync {
            ProxyController.getInstance().setProxyOverride(
                ProxyConfig.Builder().addProxyRule("127.0.0.1:$port").build(), { it.run() }, { ready.countDown() },
            )
        }
        check(ready.await(20, TimeUnit.SECONDS)) { "the proxy is not set" }
    }

    fun clear() {
        pages.clear()
        requests.clear()
        cookies.clear()
        connects.clear()
    }

    /** The requests that came to [site]. */
    fun at(site: String) = requests.filter { it.substringAfter(' ').startsWith("$site/") }
}
