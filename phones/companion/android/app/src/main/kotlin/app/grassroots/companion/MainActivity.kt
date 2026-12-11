package app.grassroots.companion

import android.content.ComponentName
import android.content.Intent
import android.content.pm.PackageManager
import android.net.Uri
import io.flutter.embedding.android.FlutterActivity
import io.flutter.embedding.engine.FlutterEngine
import io.flutter.plugin.common.MethodChannel

/**
 * The Android side of the companion's attack panel (Grassroots-Audit #271).
 *
 * Each method attempts one cross-app action against the real Grassapp and
 * returns a human-readable outcome string; an exception is caught and returned
 * as text, never thrown across the channel, because the point of the test is to
 * record the OS's refusal verbatim. The companion is a separate app, so the
 * sandbox is expected to refuse everything but launching the exported launcher
 * activity and reading already-public package metadata.
 */
class MainActivity : FlutterActivity() {
    private val channel = "app.grassroots.companion/attacks"

    // Grassapp's identifiers and components, from its own build files and
    // AndroidManifest.xml (see lib/grassapp.dart for the sources).
    private val grassapp = "com.eshapiro.grassapp"
    private val mainActivity = "com.eshapiro.grassapp.MainActivity"
    private val transportService =
        "com.example.grassroots_networking.TransportForegroundService"
    private val geofenceReceiver =
        "com.example.grassroots_networking.GeofenceBroadcastReceiver"

    override fun configureFlutterEngine(flutterEngine: FlutterEngine) {
        super.configureFlutterEngine(flutterEngine)
        MethodChannel(flutterEngine.dartExecutor.binaryMessenger, channel)
            .setMethodCallHandler { call, result ->
                when (call.method) {
                    "startActivity" -> result.success(startGrassappActivity())
                    "startService" -> result.success(startGrassappService())
                    "sendBroadcast" -> result.success(sendGrassappBroadcast())
                    "getPackageInfo" -> result.success(getGrassappPackageInfo())
                    "queryProposalScheme" -> result.success(queryProposalScheme())
                    else -> result.notImplemented()
                }
            }
    }

    private fun startGrassappActivity(): String {
        return try {
            val intent = Intent().apply {
                component = ComponentName(grassapp, mainActivity)
                addFlags(Intent.FLAG_ACTIVITY_NEW_TASK)
            }
            startActivity(intent)
            "startActivity returned (launched Grassapp's exported MainActivity)"
        } catch (e: Exception) {
            "startActivity refused: ${e.javaClass.name}: ${e.message}"
        }
    }

    private fun startGrassappService(): String {
        return try {
            val intent = Intent().apply {
                component = ComponentName(grassapp, transportService)
            }
            val name = startService(intent)
            if (name == null) {
                "startService returned null (service not started)"
            } else {
                "startService returned $name [UNEXPECTED: service is exported=false]"
            }
        } catch (e: Exception) {
            "startService refused: ${e.javaClass.name}: ${e.message}"
        }
    }

    private fun sendGrassappBroadcast(): String {
        return try {
            val intent = Intent("app.grassroots.companion.PROBE").apply {
                component = ComponentName(grassapp, geofenceReceiver)
            }
            sendBroadcast(intent)
            "sendBroadcast returned (delivery to an exported=false receiver is " +
                "refused by the OS; no exception is raised to the sender)"
        } catch (e: Exception) {
            "sendBroadcast refused: ${e.javaClass.name}: ${e.message}"
        }
    }

    private fun getGrassappPackageInfo(): String {
        return try {
            val pm = packageManager
            val info = pm.getPackageInfo(grassapp, 0)
            val version = info.versionName
            @Suppress("DEPRECATION")
            val code = info.versionCode
            "getPackageInfo: $grassapp versionName=$version versionCode=$code " +
                "(public metadata; no private state)"
        } catch (e: PackageManager.NameNotFoundException) {
            "getPackageInfo: $grassapp not installed (NameNotFound)"
        } catch (e: Exception) {
            "getPackageInfo refused: ${e.javaClass.name}: ${e.message}"
        }
    }

    private fun queryProposalScheme(): String {
        return try {
            val intent = Intent(Intent.ACTION_VIEW).apply {
                data = Uri.parse("grassroots-propose://act?app=coins&act=pay")
            }
            val pm = packageManager
            @Suppress("DEPRECATION")
            val resolved = pm.queryIntentActivities(intent, 0)
            val packages = resolved.joinToString(", ") {
                it.activityInfo?.packageName ?: "?"
            }
            "queryIntentActivities(grassroots-propose://act): " +
                "${resolved.size} handler(s) [$packages]"
        } catch (e: Exception) {
            "queryIntentActivities refused: ${e.javaClass.name}: ${e.message}"
        }
    }
}
