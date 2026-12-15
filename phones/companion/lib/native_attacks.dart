import 'package:flutter/services.dart';

/// Thin Dart side of the platform MethodChannels that carry the attacks the
/// Flutter engine cannot perform itself:
///
///  * Android (Kotlin, MainActivity): start Grassapp's activity and service by
///    explicit component, send it a broadcast, read its package info, and
///    queryIntentActivities for the proposal scheme.
///  * iOS (Swift, AppDelegate): a keychain SecItemCopyMatching for the
///    service/account flutter_secure_storage uses, reporting the OSStatus.
///
/// Every native method returns a human-readable outcome string (it never
/// throws across the channel for an expected sandbox denial): the point of the
/// test is to record the OS's refusal verbatim, not to crash.
class NativeAttacks {
  static const MethodChannel _channel =
      MethodChannel('app.grassroots.companion/attacks');

  /// Invokes [method] and returns its outcome string. A PlatformException
  /// (method not implemented on this platform, or an unexpected native error)
  /// is turned into a string so it, too, is recorded.
  static Future<String> _invoke(String method, [Map<String, dynamic>? args]) async {
    try {
      final result = await _channel.invokeMethod<String>(method, args);
      return result ?? '(no result)';
    } on PlatformException catch (e) {
      return 'PlatformException(${e.code}): ${e.message}';
    } on MissingPluginException catch (e) {
      return 'MissingPluginException: ${e.message}';
    }
  }

  // --- Android ---

  static Future<String> startGrassappActivity() => _invoke('startActivity');

  static Future<String> startGrassappService() => _invoke('startService');

  static Future<String> sendGrassappBroadcast() => _invoke('sendBroadcast');

  static Future<String> grassappPackageInfo() => _invoke('getPackageInfo');

  static Future<String> queryProposalScheme() => _invoke('queryProposalScheme');

  // --- iOS ---

  static Future<String> keychainQuery() => _invoke('keychainQuery');
}
