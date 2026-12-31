plugins {
    id("com.android.application")
    id("kotlin-android")
    // The Flutter Gradle Plugin must be applied after the Android and Kotlin Gradle plugins.
    id("dev.flutter.flutter-gradle-plugin")
}

android {
    namespace = "com.eshapiro.grassapp"
    compileSdk = flutter.compileSdkVersion
    ndkVersion = flutter.ndkVersion

    compileOptions {
        isCoreLibraryDesugaringEnabled = true
        sourceCompatibility = JavaVersion.VERSION_17
        targetCompatibility = JavaVersion.VERSION_17
    }

    kotlinOptions {
        jvmTarget = JavaVersion.VERSION_17.toString()
    }

    defaultConfig {
        // The Grassroots App's id, the bundle id of its iOS build (ios/Runner.xcodeproj, GLP_BUNDLE_ID).
        // A Grassroots Sphere App has an id and a name of its own, so that it stands beside the Grassroots App
        // (phones/tools/build-sphere.sh): the Gradle properties glpAppId and glpAppName, which
        // ORG_GRADLE_PROJECT_glpAppId and ORG_GRADLE_PROJECT_glpAppName give.
        applicationId = (project.findProperty("glpAppId") as String?) ?: "com.eshapiro.grassapp"
        manifestPlaceholders["glpAppName"] = (project.findProperty("glpAppName") as String?) ?: "GrassApp"
        // You can update the following values to match your application needs.
        // For more information, see: https://flutter.dev/to/review-gradle-config.
        minSdk = flutter.minSdkVersion
        targetSdk = flutter.targetSdkVersion
        versionCode = flutter.versionCode
        versionName = flutter.versionName
        multiDexEnabled = true
    }

    // The networking layer's platform plugins, compiled from networking/android
    // where they are kept, as the iOS build compiles
    // networking/ios/Runner/PlatformAttestationPlugin.swift: attestation, the
    // place geofences and the transport's foreground service.  The layer's demo
    // activity, in its own package, is compiled too and not used: the manifest
    // names this app's own, com.eshapiro.grassapp.MainActivity.
    sourceSets["main"].java.srcDir("../../../networking/android/app/src/main/kotlin")
    // The App's half of the link with the Browser (browser/README.md).
    for (d in listOf("link", "appside")) {
        sourceSets["main"].java.srcDir("../../../browser/$d/kotlin")
    }
    sourceSets["main"].java.srcDir("../../../browser/appside/flutter")
    // A Sphere App's permissions (src/sphere/AndroidManifest.xml).
    if (project.hasProperty("glpAppId")) {
        sourceSets["profile"].manifest.srcFile("src/sphere/AndroidManifest.xml")
    }

    // The key of the Sphere Apps' test files, by its keystore
    // (.github/workflows/sphere-app.yml); without it the debug key of the
    // machine, which Gradle looks for in a place that differs from one machine
    // to another.
    (project.findProperty("glpKeystore") as String?)?.let {
        signingConfigs.getByName("debug") {
            storeFile = file(it)
            storeType = "PKCS12"
        }
    }

    buildTypes {
        release {
            // TODO: Add your own signing config for the release build.
            // Signing with the debug keys for now, so `flutter run --release` works.
            signingConfig = signingConfigs.getByName("debug")
        }
    }
}

flutter {
    source = "../.."
}

dependencies {
    coreLibraryDesugaring("com.android.tools:desugar_jdk_libs:2.1.4")

    // Geofencing for the place predicates (spec §System Predicates):
    // GeofencingClient, its PendingIntent, and the fused location provider a
    // registration's centre comes from. Play Services is where Android's
    // geofencing lives; there is no platform API for it outside it.
    implementation("com.google.android.gms:play-services-location:21.3.0")

    // androidx.core, for the runtime permission check the plugin makes before
    // it asks the platform for anything.
    implementation("androidx.core:core-ktx:1.13.1")
}
