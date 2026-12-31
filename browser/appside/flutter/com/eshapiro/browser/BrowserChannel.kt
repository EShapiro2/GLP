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
 * - `installed`: whether the phone has the Browser.
 *
 * To Dart: `ended`, a map of `how`, which is `back`, `help` or `request`, and with
 * `request` also `site` and `address`.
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
