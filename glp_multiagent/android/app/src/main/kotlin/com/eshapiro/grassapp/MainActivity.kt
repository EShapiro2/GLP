package com.eshapiro.grassapp

import android.content.Intent
import com.eshapiro.browser.BrowserChannel
import io.flutter.embedding.android.FlutterActivity
import io.flutter.embedding.engine.FlutterEngine
import io.flutter.plugin.common.MethodChannel
import android.content.pm.PackageManager
import android.os.Build
import java.security.MessageDigest
import com.example.grassroots_networking.PlaceGeofencePlugin
import com.example.grassroots_networking.PlatformAttestationPlugin
import com.example.grassroots_networking.TransportForegroundService

/**
 * The Grassroots App's activity on Android: the networking layer's platform
 * plugins, compiled from networking/android (app/build.gradle.kts), registered
 * as the layer's own demo app registers them.
 */
class MainActivity : FlutterActivity() {
    /**
     * The place predicates' platform half (spec §System Predicates). Held here
     * because it owns the geofences standing with the platform; releasing it
     * releases them.
     */
    private var placeGeofence: PlaceGeofencePlugin? = null

    /**
     * The attestation exchange's producer (spec §Session Establishment): the
     * keystore's attested key over the identity key, and the per-session
     * signature.
     */
    private var platformAttestation: PlatformAttestationPlugin? = null

    /** The App's half of the link with the Browser (browser/README.md). */
    private var browser: BrowserChannel? = null

    override fun configureFlutterEngine(flutterEngine: FlutterEngine) {
        super.configureFlutterEngine(flutterEngine)
        MethodChannel(
            flutterEngine.dartExecutor.binaryMessenger,
            "grassroots/foreground_service",
        ).setMethodCallHandler { call, result ->
            when (call.method) {
                "start" -> {
                    TransportForegroundService.start(this)
                    result.success(null)
                }
                "stop" -> {
                    TransportForegroundService.stop(this)
                    result.success(null)
                }
                else -> result.notImplemented()
            }
        }

        // The app installed, as the attestation names it to a peer, which
        // self_app/2 assigns (lib/app_identity.dart, the iOS Runner's
        // AppDelegate.swift likewise): on Android the developer is the
        // lowercase hexadecimal of the signing certificate's digest, the name
        // the package and the version the version code (GNA, Implementation
        // Notes).  Null where the platform names none: before Android 9,
        // which gives neither the signing certificates nor a long version
        // code, more than one signer, or a version code that is no Int.
        // Without it self_app/2 assigned none on Android, and the channel to
        // a person known closed at its version step (channels.glp).
        MethodChannel(
            flutterEngine.dartExecutor.binaryMessenger,
            "grassroots/app_identity",
        ).setMethodCallHandler { call, result ->
            if (call.method != "identity") {
                result.notImplemented()
                return@setMethodCallHandler
            }
            if (Build.VERSION.SDK_INT < Build.VERSION_CODES.P) {
                result.success(null)
                return@setMethodCallHandler
            }
            val info = packageManager.getPackageInfo(packageName, PackageManager.GET_SIGNING_CERTIFICATES)
            val signers = info.signingInfo?.apkContentsSigners
            val version = info.longVersionCode
            if (signers == null || signers.size != 1 || version > Int.MAX_VALUE) {
                result.success(null)
                return@setMethodCallHandler
            }
            val digest = MessageDigest.getInstance("SHA-256").digest(signers[0].toByteArray())
            result.success(mapOf(
                "developer" to digest.joinToString("") { "%02x".format(it) },
                "name" to packageName,
                "version" to version.toInt(),
            ))
        }

        browser = BrowserChannel(this, flutterEngine.dartExecutor.binaryMessenger)

        placeGeofence = PlaceGeofencePlugin.attach(
            this,
            flutterEngine.dartExecutor.binaryMessenger,
        )

        platformAttestation = PlatformAttestationPlugin.attach(
            this,
            flutterEngine.dartExecutor.binaryMessenger,
        )
    }

    override fun onActivityResult(requestCode: Int, resultCode: Int, data: Intent?) {
        if (browser?.onActivityResult(requestCode, resultCode, data) == true) return
        super.onActivityResult(requestCode, resultCode, data)
    }

    // Where the person has not allowed location all the time, crossings are
    // observable only while the application holds the foreground, so the plugin
    // is told, and it tells the layer.
    override fun onResume() {
        super.onResume()
        placeGeofence?.onActivityForeground(true)
    }

    override fun onPause() {
        placeGeofence?.onActivityForeground(false)
        super.onPause()
    }

    override fun onRequestPermissionsResult(
        requestCode: Int,
        permissions: Array<out String>,
        grantResults: IntArray,
    ) {
        super.onRequestPermissionsResult(requestCode, permissions, grantResults)
        placeGeofence?.onPermissionsChanged()
    }

    override fun onDestroy() {
        // Nothing is left registered with the platform once the layer is done
        // with it, and the activity going away is one way of being done.
        placeGeofence?.detach()
        placeGeofence = null
        platformAttestation?.detach()
        platformAttestation = null
        super.onDestroy()
    }
}
