package com.example.grassroots_networking

import android.Manifest
import android.app.Activity
import android.app.AlertDialog
import android.app.PendingIntent
import android.content.BroadcastReceiver
import android.content.Context
import android.content.Intent
import android.content.IntentFilter
import android.content.pm.PackageManager
import android.location.Location
import android.location.LocationManager
import android.os.Build
import android.util.Log
import androidx.core.app.ActivityCompat
import androidx.core.content.ContextCompat
import androidx.core.location.LocationManagerCompat
import com.google.android.gms.location.Geofence
import com.google.android.gms.location.GeofencingClient
import com.google.android.gms.location.GeofencingEvent
import com.google.android.gms.location.GeofencingRequest
import com.google.android.gms.location.LocationServices
import com.google.android.gms.location.Priority
import io.flutter.plugin.common.BinaryMessenger
import io.flutter.plugin.common.EventChannel
import io.flutter.plugin.common.MethodCall
import io.flutter.plugin.common.MethodChannel

/**
 * The Android half of the place predicates (spec §System Predicates).
 *
 * GLP supplies a name and a radius; the layer registers a circular geofence
 * about the centre the runtime gives --- the one kept from the place's first
 * declaration, at a restart --- or about the device's current location where
 * it gives none, answers with the centre it registered, which the runtime
 * keeps (spec §Geofencing, GNA a1cb804), and reports the crossings the
 * platform observes. The crossing channel carries a registration identifier
 * and `entered`/`exited`, and nothing else; the centre reaches the runtime and
 * no program.
 *
 * Crossings are reported in the background too where the person allows
 * location all the time (Dan, 2026-12-24; foreground-only before), which is
 * asked for once, after a place is declared.  Where it is withheld, the
 * transitions are those delivered while the application holds the foreground.
 * DWELL is not used: the layer reports crossings, and loitering is none.
 * Reporting stopping when the application leaves the foreground without that
 * permission, or when the permission is withdrawn, is what the observability
 * stream is for.
 */
class PlaceGeofencePlugin(
    private val activity: Activity,
    messenger: BinaryMessenger,
) {
    private val context: Context = activity.applicationContext

    private val geofencing: GeofencingClient =
        LocationServices.getGeofencingClient(context)
    private val locationClient =
        LocationServices.getFusedLocationProviderClient(context)

    private val methodChannel =
        MethodChannel(messenger, "grassroots/places")
    private val crossingChannel =
        EventChannel(messenger, "grassroots/places/crossings")
    private val observabilityChannel =
        EventChannel(messenger, "grassroots/places/observability")

    private var crossingSink: EventChannel.EventSink? = null
    private var observabilitySink: EventChannel.EventSink? = null

    /**
     * The geofences of the registrations standing.  Where location is allowed
     * all the time they stay with the platform in the background, and it goes
     * on watching.  Where it is not, they are with the platform only while the
     * application holds the foreground: Play Services keeps a geofence across
     * the background, and as it resumes watching it reports a device that is
     * inside as having entered, though it crossed nothing.  So they are taken
     * off when the application leaves the foreground and registered afresh,
     * with no initial trigger, when it returns.
     */
    private val standing = mutableMapOf<String, Geofence>()

    /** Whether the platform watches the geofences standing. */
    private var isWatching = isLocationOn()

    /** Counts the times watching stopped or was taken up again, so that the answer to a
     * registration made before one is told from the present one's. */
    private var watchEpoch = 0

    /** Whether the application currently holds the foreground. */
    private var isActive = true

    /** A registration waiting on the runtime permission prompt; `centre` is
     * the one the runtime gave, null for the device's location. */
    private data class Pending(
        val registrationId: String,
        val radiusMetres: Double,
        val centre: Pair<Double, Double>?,
        val result: MethodChannel.Result,
    )

    /** Registrations waiting on the runtime permission prompt. */
    private val pending = mutableListOf<Pending>()
    private var awaitingPermission = false

    private val crossingReceiver = object : BroadcastReceiver() {
        override fun onReceive(receiverContext: Context?, intent: Intent?) {
            handleCrossingIntent(intent ?: return)
        }
    }

    /** The device's location was switched off or on. */
    private val locationSwitchReceiver = object : BroadcastReceiver() {
        override fun onReceive(receiverContext: Context?, intent: Intent?) {
            onLocationSwitched()
        }
    }

    private val geofencePendingIntent: PendingIntent by lazy {
        val intent = Intent(context, GeofenceBroadcastReceiver::class.java)
        PendingIntent.getBroadcast(
            context,
            0,
            intent,
            PendingIntent.FLAG_UPDATE_CURRENT or PendingIntent.FLAG_MUTABLE,
        )
    }

    init {
        methodChannel.setMethodCallHandler(::handle)

        crossingChannel.setStreamHandler(object : EventChannel.StreamHandler {
            override fun onListen(arguments: Any?, events: EventChannel.EventSink?) {
                crossingSink = events
            }

            override fun onCancel(arguments: Any?) {
                crossingSink = null
            }
        })

        observabilityChannel.setStreamHandler(object : EventChannel.StreamHandler {
            override fun onListen(arguments: Any?, events: EventChannel.EventSink?) {
                observabilitySink = events
                // The current state at once: a fresh stream must not be read
                // as "nothing has happened yet" when the truth is that
                // nothing is being watched.
                events?.success(isObservable())
            }

            override fun onCancel(arguments: Any?) {
                observabilitySink = null
            }
        })

        // Geofences registered under this PendingIntent outlive the process:
        // Play Services holds them, and a process killed without onDestroy
        // leaves them standing. A fresh start holds no declarations, so
        // anything still registered is residue and goes.
        geofencing.removeGeofences(geofencePendingIntent)

        val filter = IntentFilter(GeofenceBroadcastReceiver.ACTION_CROSSING)
        if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.TIRAMISU) {
            context.registerReceiver(
                crossingReceiver, filter, Context.RECEIVER_NOT_EXPORTED
            )
        } else {
            @Suppress("UnspecifiedRegisterReceiverFlag")
            context.registerReceiver(crossingReceiver, filter)
        }
        // A broadcast of the system's own, which no other application may send.
        context.registerReceiver(
            locationSwitchReceiver, IntentFilter(LocationManager.MODE_CHANGED_ACTION)
        )
    }

    // ===== Method channel =====

    private fun handle(call: MethodCall, result: MethodChannel.Result) {
        when (call.method) {
            "register" -> {
                val registrationId = call.argument<String>("registrationId")
                val radius = call.argument<Double>("radiusMetres")
                if (registrationId == null || radius == null) {
                    result.error(
                        "bad-arguments",
                        "register needs registrationId and radiusMetres",
                        null,
                    )
                    return
                }
                val latitude = call.argument<Double>("latitude")
                val longitude = call.argument<Double>("longitude")
                val centre =
                    if (latitude != null && longitude != null) Pair(latitude, longitude)
                    else null
                register(registrationId, radius, centre, result)
            }

            "unregister" -> {
                val registrationId = call.argument<String>("registrationId")
                if (registrationId == null) {
                    result.error(
                        "bad-arguments", "unregister needs registrationId", null
                    )
                    return
                }
                unregister(registrationId)
                result.success(null)
            }

            "dispose" -> {
                releaseEverything()
                result.success(null)
            }

            else -> result.notImplemented()
        }
    }

    /**
     * Register a geofence of [radiusMetres] about [centre], the one the
     * runtime gave, or about the device's current location where it gave
     * none; answer with the centre registered, and with null where the
     * platform refuses.
     */
    private fun register(
        registrationId: String,
        radiusMetres: Double,
        centre: Pair<Double, Double>?,
        result: MethodChannel.Result,
    ) {
        if (!radiusMetres.isFinite() || radiusMetres <= 0) {
            result.success(null)
            return
        }
        if (!hasLocationPermission()) {
            if (permissionRefused) {
                Log.i(TAG, "Location permission withheld; refusing $registrationId")
                result.success(null)
                return
            }
            // Hold the registration until the user has answered, as iOS does:
            // refusing a first declaration merely because nobody had asked yet
            // would make the seam unusable.
            pending.add(Pending(registrationId, radiusMetres, centre, result))
            requestPermissionIfNeeded()
            return
        }
        if (standing.size >= GEOFENCE_LIMIT) {
            Log.i(TAG, "Android registers at most $GEOFENCE_LIMIT geofences; " +
                "refusing $registrationId")
            result.success(null)
            return
        }

        if (centre != null) {
            // The centre is the runtime's: no fix is needed to register.
            addGeofence(registrationId, radiusMetres, centre.first, centre.second, result)
            return
        }

        // A geofence about the device's current location needs a fix before
        // it can be registered; without one the platform refuses, which is
        // what the layer above is told.
        currentLocation { fix ->
            if (fix == null) {
                Log.i(TAG, "No location fix; refusing $registrationId")
                result.success(null)
                return@currentLocation
            }
            addGeofence(registrationId, radiusMetres, fix.latitude, fix.longitude, result)
        }
    }

    private fun addGeofence(
        registrationId: String,
        radiusMetres: Double,
        latitude: Double,
        longitude: Double,
        result: MethodChannel.Result,
    ) {
        val geofence = Geofence.Builder()
            .setRequestId(registrationId)
            .setCircularRegion(latitude, longitude, radiusMetres.toFloat())
            .setExpirationDuration(Geofence.NEVER_EXPIRE)
            .setTransitionTypes(
                Geofence.GEOFENCE_TRANSITION_ENTER or
                    Geofence.GEOFENCE_TRANSITION_EXIT
            )
            .build()

        try {
            geofencing.addGeofences(requestFor(listOf(geofence)), geofencePendingIntent)
                .addOnSuccessListener {
                    standing[registrationId] = geofence
                    // Registered as the application left the foreground: it
                    // waits, as the others do, for the return.
                    if (!mayWatch()) geofencing.removeGeofences(listOf(registrationId))
                    result.success(mapOf("latitude" to latitude, "longitude" to longitude))
                    askForBackgroundLocation()
                }
                .addOnFailureListener { error ->
                    Log.w(TAG, "Platform refused $registrationId: ${error.message}")
                    result.success(null)
                }
        } catch (e: SecurityException) {
            Log.w(TAG, "Location permission withdrawn mid-registration: ${e.message}")
            result.success(null)
        }
    }

    private fun requestFor(geofences: List<Geofence>): GeofencingRequest =
        GeofencingRequest.Builder()
            // No initial trigger: being already inside at registration is not
            // a crossing, whether the geofence is centred where the device is
            // or about the centre the runtime kept; a crossing that occurred
            // while the application was not running was unobservable, and is
            // lost (spec §Geofencing).
            .setInitialTrigger(0)
            .addGeofences(geofences)
            .build()

    private fun unregister(registrationId: String) {
        if (standing.remove(registrationId) == null) return
        geofencing.removeGeofences(listOf(registrationId))
    }

    /**
     * Release every registration. Platforms bound how many geofences an
     * application may register, so nothing is left registered once the layer
     * is done with it.
     */
    fun releaseEverything() {
        if (standing.isNotEmpty()) {
            geofencing.removeGeofences(standing.keys.toList())
            standing.clear()
        }
        // Anything registered under this process's PendingIntent that we have
        // lost track of goes too.
        geofencing.removeGeofences(geofencePendingIntent)
    }

    /** Release the plugin itself, with everything standing. */
    fun detach() {
        releaseEverything()
        for (entry in pending) entry.result.success(null)
        pending.clear()
        methodChannel.setMethodCallHandler(null)
        crossingChannel.setStreamHandler(null)
        observabilityChannel.setStreamHandler(null)
        for (receiver in listOf(crossingReceiver, locationSwitchReceiver)) {
            try {
                context.unregisterReceiver(receiver)
            } catch (e: IllegalArgumentException) {
                // Never registered, or already gone.
            }
        }
    }

    // ===== Location =====

    private fun currentLocation(then: (Location?) -> Unit) {
        try {
            locationClient
                .getCurrentLocation(Priority.PRIORITY_BALANCED_POWER_ACCURACY, null)
                .addOnSuccessListener { fix ->
                    if (fix != null) {
                        then(fix)
                    } else {
                        // A current-location request can come back empty; the
                        // last known fix is the only other honest answer.
                        locationClient.lastLocation
                            .addOnSuccessListener { last -> then(last) }
                            .addOnFailureListener { then(null) }
                    }
                }
                .addOnFailureListener { error ->
                    Log.w(TAG, "Location request failed: ${error.message}")
                    then(null)
                }
        } catch (e: SecurityException) {
            Log.w(TAG, "Location permission withheld: ${e.message}")
            then(null)
        }
    }

    /**
     * Whether the user has answered the permission prompt with a refusal. Set
     * when a request comes back without a grant, so the next declaration is
     * refused outright rather than prompting again.
     */
    private var permissionRefused = false

    private fun requestPermissionIfNeeded() {
        if (awaitingPermission) return
        awaitingPermission = true
        ActivityCompat.requestPermissions(
            activity,
            arrayOf(
                Manifest.permission.ACCESS_FINE_LOCATION,
                Manifest.permission.ACCESS_COARSE_LOCATION,
            ),
            LOCATION_PERMISSION_REQUEST,
        )
    }

    /** The platform takes a geofence only from an application that may read
     * the precise location; the approximate one does not suffice. */
    private fun hasLocationPermission(): Boolean =
        ContextCompat.checkSelfPermission(
            context, Manifest.permission.ACCESS_FINE_LOCATION
        ) == PackageManager.PERMISSION_GRANTED

    /** Whether the person allows location all the time.  Before Android 10
     * the one location permission covers the background. */
    private fun hasBackgroundPermission(): Boolean =
        hasLocationPermission() && (
            Build.VERSION.SDK_INT < Build.VERSION_CODES.Q ||
                ContextCompat.checkSelfPermission(
                    context, Manifest.permission.ACCESS_BACKGROUND_LOCATION
                ) == PackageManager.PERMISSION_GRANTED
            )

    /**
     * Ask the person, once, to allow location all the time.  Android takes the
     * request only after location in use has been granted, and from Android 11
     * answers it on the application's page of the settings, so a dialog says
     * first what it is for.  A place stands whatever the answer; the person
     * can change it in the settings, and is not asked at every restart.
     */
    private fun askForBackgroundLocation() {
        if (Build.VERSION.SDK_INT < Build.VERSION_CODES.Q) return
        if (hasBackgroundPermission() || !isActive || activity.isFinishing) return
        val asked = context.getSharedPreferences(PREFERENCES, Context.MODE_PRIVATE)
        if (asked.getBoolean(ASKED_BACKGROUND, false)) return
        asked.edit().putBoolean(ASKED_BACKGROUND, true).apply()

        val option =
            if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.R)
                context.packageManager.backgroundPermissionOptionLabel
            else "Allow all the time"
        AlertDialog.Builder(activity)
            .setTitle("Notice places in the background?")
            .setMessage(
                "This app uses your location to notice when you enter or leave " +
                    "a place you declared, also while it runs in the " +
                    "background. To allow it, choose \u201c$option\u201d on the next " +
                    "screen. Otherwise it notices only while the app is open."
            )
            .setPositiveButton("Continue") { _, _ ->
                ActivityCompat.requestPermissions(
                    activity,
                    arrayOf(Manifest.permission.ACCESS_BACKGROUND_LOCATION),
                    BACKGROUND_PERMISSION_REQUEST,
                )
            }
            .setNegativeButton("Not now", null)
            .show()
    }

    // ===== Observability =====

    /** Whether the platform goes on watching as things stand: in the
     * foreground, or in the background where location is allowed there. */
    private fun mayWatch(): Boolean = isActive || hasBackgroundPermission()

    /**
     * Whether the platform is reporting crossings at all: it needs the
     * permission, the foreground or the permission for the background, and the
     * geofences standing registered with it.
     */
    private fun isObservable(): Boolean =
        hasLocationPermission() && mayWatch() && isWatching

    private fun emitObservability() {
        observabilitySink?.success(isObservable())
    }

    /** The hosting activity resumed or paused. */
    fun onActivityForeground(active: Boolean) {
        if (isActive == active) return
        isActive = active
        // Watched throughout the background, or going into it still watched:
        // nothing stopped, so nothing is registered again and nothing is told.
        if (isWatching && hasBackgroundPermission()) return
        watchEpoch++
        if (active) resumeWatching() else stopWatching()
    }

    private fun isLocationOn(): Boolean = LocationManagerCompat.isLocationEnabled(
        context.getSystemService(Context.LOCATION_SERVICE) as LocationManager
    )

    /**
     * The platform drops every geofence when the device's location is switched
     * off, and does not take them up again when it is switched on, so the
     * switch stops the watching and starts it as the foreground does.
     */
    private fun onLocationSwitched() {
        val on = isLocationOn()
        if (on == isWatching) return
        watchEpoch++
        if (!on) stopWatching() else if (mayWatch()) resumeWatching()
    }

    private fun stopWatching() {
        isWatching = false
        emitObservability()
        if (standing.isNotEmpty()) {
            geofencing.removeGeofences(standing.keys.toList())
        }
    }

    /**
     * Register the geofences standing with the platform again, about their own
     * centres, and tell that crossings are observable once it has them.  Where
     * it refuses, or location is off, nothing is watched and nothing is told
     * until the next return to the foreground or the switch.
     */
    private fun resumeWatching() {
        if (!isLocationOn()) return
        val epoch = watchEpoch
        fun watching() {
            if (epoch != watchEpoch) return
            isWatching = true
            emitObservability()
        }
        if (standing.isEmpty()) {
            watching()
            return
        }
        try {
            geofencing
                .addGeofences(requestFor(standing.values.toList()), geofencePendingIntent)
                .addOnSuccessListener { watching() }
                .addOnFailureListener { error ->
                    Log.w(TAG, "Platform refused the geofences on return: ${error.message}")
                }
        } catch (e: SecurityException) {
            Log.w(TAG, "Location permission withdrawn: ${e.message}")
        }
    }

    /**
     * A runtime permission result arrived. Registrations held for it are
     * answered — carried through where the permission was granted, refused
     * where it was not.  The result of a request that was not this plugin's,
     * the Bluetooth permissions' at the first start, answers none of them.
     */
    fun onPermissionsChanged() {
        emitObservability()
        if (!awaitingPermission) return
        awaitingPermission = false

        val waiting = pending.toList()
        pending.clear()
        if (hasLocationPermission()) {
            for (entry in waiting) {
                register(entry.registrationId, entry.radiusMetres, entry.centre, entry.result)
            }
        } else {
            permissionRefused = true
            for (entry in waiting) entry.result.success(null)
        }
    }

    // ===== Crossings =====

    private fun handleCrossingIntent(intent: Intent) {
        if (!isObservable()) return
        val ids = intent.getStringArrayListExtra(
            GeofenceBroadcastReceiver.EXTRA_REGISTRATION_IDS
        ) ?: return
        val crossing = intent.getStringExtra(
            GeofenceBroadcastReceiver.EXTRA_CROSSING
        ) ?: return

        for (registrationId in ids) {
            // A crossing of a registration this plugin no longer holds is
            // dropped here as well as above: the platform's report can race
            // the removal.
            if (registrationId !in standing) continue
            crossingSink?.success(
                mapOf(
                    "registrationId" to registrationId,
                    "crossing" to crossing,
                )
            )
        }
    }

    companion object {
        private const val TAG = "place"

        /** Android registers at most 100 geofences per application. */
        private const val GEOFENCE_LIMIT = 100

        private const val LOCATION_PERMISSION_REQUEST = 0x91ace
        private const val BACKGROUND_PERMISSION_REQUEST = 0x91acf

        /** Whether the person has been asked for location all the time. */
        private const val PREFERENCES = "grassroots.places"
        private const val ASKED_BACKGROUND = "asked_background_location"

        fun attach(activity: Activity, messenger: BinaryMessenger) =
            PlaceGeofencePlugin(activity, messenger)
    }
}

/**
 * Receives the platform's geofence transitions and forwards them to the
 * plugin as a local broadcast.
 *
 * A separate manifest-declared receiver because that is what a geofence
 * PendingIntent targets; it holds no state of its own, and translates a
 * platform transition into the two the layer knows.
 */
class GeofenceBroadcastReceiver : BroadcastReceiver() {
    override fun onReceive(context: Context, intent: Intent) {
        val event = GeofencingEvent.fromIntent(intent) ?: return
        if (event.hasError()) {
            Log.w(TAG, "Geofencing event error code ${event.errorCode}")
            return
        }

        val crossing = when (event.geofenceTransition) {
            Geofence.GEOFENCE_TRANSITION_ENTER -> "entered"
            Geofence.GEOFENCE_TRANSITION_EXIT -> "exited"
            else -> return
        }

        val ids = ArrayList(
            event.triggeringGeofences.orEmpty().map { it.requestId }
        )
        if (ids.isEmpty()) return

        context.sendBroadcast(
            Intent(ACTION_CROSSING)
                .setPackage(context.packageName)
                .putStringArrayListExtra(EXTRA_REGISTRATION_IDS, ids)
                .putExtra(EXTRA_CROSSING, crossing)
        )
    }

    companion object {
        private const val TAG = "place"

        const val ACTION_CROSSING =
            "com.example.grassroots_networking.PLACE_CROSSING"
        const val EXTRA_REGISTRATION_IDS = "registrationIds"
        const val EXTRA_CROSSING = "crossing"
    }
}
