plugins {
    id("com.android.application")
    id("org.jetbrains.kotlin.android")
}

// An app that opens the Browser as the App does, for the tests of the link.
android {
    namespace = "com.eshapiro.browser.testapp"
    compileSdk = 36

    defaultConfig {
        applicationId = "com.eshapiro.browser.testapp"
        minSdk = 24
        targetSdk = 36
        testInstrumentationRunner = "androidx.test.runner.AndroidJUnitRunner"
    }
    compileOptions {
        sourceCompatibility = JavaVersion.VERSION_17
        targetCompatibility = JavaVersion.VERSION_17
    }
    sourceSets["main"].java.srcDirs("../link/kotlin", "../appside/kotlin")
    sourceSets["androidTest"].java.srcDir("../webtest/kotlin")
    sourceSets["androidTest"].assets.srcDir("../webtest/assets")
    packaging { resources.excludes += "META-INF/*" }
}

kotlin { compilerOptions { jvmTarget = org.jetbrains.kotlin.gradle.dsl.JvmTarget.JVM_17 } }

dependencies {
    androidTestImplementation("androidx.test:core:1.6.1")
    androidTestImplementation("androidx.test:runner:1.6.2")
    androidTestImplementation("androidx.test.ext:junit:1.2.1")
    androidTestImplementation("androidx.test.uiautomator:uiautomator:2.3.0")
    androidTestImplementation("androidx.webkit:webkit:1.14.0")
    androidTestImplementation("com.squareup.okhttp3:mockwebserver:4.12.0")
}
