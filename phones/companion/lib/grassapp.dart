/// Grassapp's identifiers, read from Grassapp's own build files so the attacks
/// target the real app. Sources (in the GLP repo):
///
///  * Android applicationId / namespace: `com.eshapiro.grassapp`
///    (`glp_multiagent/android/app/build.gradle.kts`).
///  * iOS bundle id: `com.eshapiro.grassapp`
///    (`glp_multiagent/ios/Runner.xcodeproj/project.pbxproj`, GLP_BUNDLE_ID).
///  * Components (`glp_multiagent/android/app/src/main/AndroidManifest.xml`):
///    the launcher activity `.MainActivity`; the foreground service
///    `com.example.grassroots_networking.TransportForegroundService`
///    (exported=false); the geofence receiver
///    `com.example.grassroots_networking.GeofenceBroadcastReceiver`
///    (exported=false).
///  * flutter_secure_storage (via `networking/lib/src/identity_store.dart`,
///    flutter_secure_storage 10.0.0 / flutter_secure_storage_darwin 0.2.0):
///    the Ed25519 identity is written under key `identity` with default
///    IOSOptions, so on iOS the keychain item is a GenericPassword with
///    kSecAttrAccount = `identity` and no kSecAttrService set.
library;

class Grassapp {
  Grassapp._();

  static const String androidApplicationId = 'com.eshapiro.grassapp';
  static const String iosBundleId = 'com.eshapiro.grassapp';

  /// Fully-qualified launcher activity (namespace + `.MainActivity`).
  static const String mainActivity = 'com.eshapiro.grassapp.MainActivity';

  /// The foreground service, declared exported=false.
  static const String transportService =
      'com.example.grassroots_networking.TransportForegroundService';

  /// The geofence broadcast receiver, declared exported=false.
  static const String geofenceReceiver =
      'com.example.grassroots_networking.GeofenceBroadcastReceiver';

  /// The secure-storage key Grassapp stores its identity under.
  static const String secureStorageKey = 'identity';
}
