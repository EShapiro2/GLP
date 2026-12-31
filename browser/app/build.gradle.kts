plugins {
    id("com.android.application")
    id("org.jetbrains.kotlin.android")
}

android {
    namespace = "com.eshapiro.browser"
    compileSdk = 36

    defaultConfig {
        applicationId = "com.eshapiro.browser"
        minSdk = 24
        targetSdk = 36
        versionCode = ((project.findProperty("buildNumber") as String?) ?: "1").toInt()
        versionName = "0.$versionCode"
        testInstrumentationRunner = "androidx.test.runner.AndroidJUnitRunner"
    }
    compileOptions {
        sourceCompatibility = JavaVersion.VERSION_17
        targetCompatibility = JavaVersion.VERSION_17
    }
    sourceSets["main"].java.srcDir("../link/kotlin")
    sourceSets["androidTest"].java.srcDir("../webtest/kotlin")
    sourceSets["androidTest"].assets.srcDir("../webtest/assets")
    // The tests are the App: they hold the sites.  The Browser's own build has no list.
    sourceSets["debug"].java.srcDir("../appside/kotlin")
    // The build for a phone.  The debug build trusts the authority of the tests, so nobody else gets it.
    // Its key is the App's: the keystore that glpKeystore names, or the debug key of the
    // machine that builds both (glp_multiagent/android/app/build.gradle.kts).
    (project.findProperty("glpKeystore") as String?)?.let {
        signingConfigs.getByName("debug") {
            storeFile = file(it)
            storeType = "PKCS12"
        }
    }
    buildTypes { release { signingConfig = signingConfigs.getByName("debug") } }
    packaging { resources.excludes += "META-INF/*" }
}

kotlin { compilerOptions { jvmTarget = org.jetbrains.kotlin.gradle.dsl.JvmTarget.JVM_17 } }

dependencies {
    implementation("androidx.webkit:webkit:1.14.0")
    debugImplementation("androidx.lifecycle:lifecycle-common:2.8.7")
    testImplementation("junit:junit:4.13.2")
    androidTestImplementation("androidx.test:core:1.6.1")
    androidTestImplementation("androidx.test:runner:1.6.2")
    androidTestImplementation("androidx.test.ext:junit:1.2.1")
    androidTestImplementation("androidx.test.uiautomator:uiautomator:2.3.0")
    androidTestImplementation("com.squareup.okhttp3:mockwebserver:4.12.0")
}
