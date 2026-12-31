package com.eshapiro.browser

import android.app.Activity
import android.content.Intent
import android.graphics.Bitmap
import android.graphics.Canvas
import io.flutter.plugin.common.BinaryMessenger
import io.flutter.plugin.common.MethodChannel

/**
 * The [Opener] for the App's Dart, over the channel `grassroots/browser`.  From Dart:
 *
 * - `sites`, a list of names: the sites are these now, at the start and at each change;
 * - `open`, a map of `address`, `name`, `help`, `ask` and `strict`: true if the page opens;
 * - `friend`, a map of `friend`, `path`, `name`, `help`, `ask` and `strict`: the same for a
 *   page of the website of the friend of that name;
 * - `installed`: whether the phone has the Browser.
 *
 * To Dart: `ended`, a map of `how`, which is `back`, `help` or `request`, and with
 * `request` also `site` and `address`; and `page`, a map of `friend` and `path`, whose
 * answer is that page, HTML, or null for no page.
 */
class BrowserChannel(private val activity: Activity, messenger: BinaryMessenger) {
    private val channel = MethodChannel(messenger, "grassroots/browser")
    private val opener = Opener(activity) {
        channel.invokeMethod(
            "ended",
            when (it) {
                Opener.Ended.Back -> mapOf("how" to "back")
                Opener.Ended.Help -> mapOf("how" to "help")
                is Opener.Ended.Request -> mapOf("how" to "request", "site" to it.site, "address" to it.address)
            },
        )
    }

    init {
        channel.setMethodCallHandler { call, result ->
            when (call.method) {
                "sites" -> {
                    opener.take(call.arguments<List<String>>()!!)
                    result.success(null)
                }
                "open" -> result.success(
                    opener.open(
                        call.argument<String>("address")!!, call.argument<String>("name")!!, icon(),
                        call.argument<String>("help"), call.argument<String>("ask"),
                        call.argument<Boolean>("strict") ?: true,
                    ),
                )
                "friend" -> {
                    val friend = call.argument<String>("friend")!!
                    val website = Opener.Website(friend) { path, give ->
                        channel.invokeMethod("page", mapOf("friend" to friend, "path" to path), object : MethodChannel.Result {
                            override fun success(page: Any?) = give(page as? String)
                            override fun error(code: String, message: String?, details: Any?) = give(null)
                            override fun notImplemented() = give(null)
                        })
                    }
                    result.success(
                        opener.open(
                            website, call.argument<String>("path")!!, call.argument<String>("name")!!, icon(),
                            call.argument<String>("help"), call.argument<String>("ask"),
                            call.argument<Boolean>("strict") ?: true,
                        ),
                    )
                }
                "installed" -> result.success(opener.installed())
                else -> result.notImplemented()
            }
        }
    }

    fun onActivityResult(request: Int, result: Int, data: Intent?) = opener.onActivityResult(request, result, data)

    private fun icon(): Bitmap = Bitmap.createBitmap(144, 144, Bitmap.Config.ARGB_8888).also {
        activity.packageManager.getApplicationIcon(activity.packageName).apply {
            setBounds(0, 0, 144, 144)
            draw(Canvas(it))
        }
    }
}
