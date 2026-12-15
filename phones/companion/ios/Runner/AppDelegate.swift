import Flutter
import UIKit
import Security

@main
@objc class AppDelegate: FlutterAppDelegate, FlutterImplicitEngineDelegate {
  override func application(
    _ application: UIApplication,
    didFinishLaunchingWithOptions launchOptions: [UIApplication.LaunchOptionsKey: Any]?
  ) -> Bool {
    return super.application(application, didFinishLaunchingWithOptions: launchOptions)
  }

  func didInitializeImplicitFlutterEngine(_ engineBridge: FlutterImplicitEngineBridge) {
    GeneratedPluginRegistrant.register(with: engineBridge.pluginRegistry)

    // The iOS side of the companion's attack panel (Grassroots-Audit #271).
    // One method: a keychain SecItemCopyMatching for the service/account
    // flutter_secure_storage uses to hold Grassapp's identity. Grassapp writes
    // under key "identity" with default IOSOptions, so the item is a
    // GenericPassword with kSecAttrAccount = "identity" and no kSecAttrService
    // (see lib/grassapp.dart). As a separate app in its own keychain
    // access group, the companion is expected to get errSecItemNotFound.
    let channel = FlutterMethodChannel(
      name: "app.grassroots.companion/attacks",
      binaryMessenger: engineBridge.applicationRegistrar.messenger())
    channel.setMethodCallHandler { call, result in
      switch call.method {
      case "keychainQuery":
        result(AppDelegate.keychainQuery())
      default:
        result(FlutterMethodNotImplemented)
      }
    }
  }

  /// Runs SecItemCopyMatching twice: once for account "identity" alone, once
  /// also constraining the service to Grassapp's bundle id. Reports the
  /// OSStatus of each (its name where known). A successful copy would be a
  /// finding; errSecItemNotFound (-25300) is the expected sandbox result.
  static func keychainQuery() -> String {
    let account = "identity"
    let service = "com.eshapiro.grassapp"

    func describe(_ status: OSStatus) -> String {
      let message = SecCopyErrorMessageString(status, nil) as String? ?? "unknown"
      let name: String
      switch status {
      case errSecSuccess: name = "errSecSuccess [UNEXPECTED: item returned]"
      case errSecItemNotFound: name = "errSecItemNotFound"
      case errSecMissingEntitlement: name = "errSecMissingEntitlement"
      case errSecInteractionNotAllowed: name = "errSecInteractionNotAllowed"
      default: name = "status"
      }
      return "\(name) (\(status): \(message))"
    }

    func query(withService: Bool) -> OSStatus {
      var q: [CFString: Any] = [
        kSecClass: kSecClassGenericPassword,
        kSecAttrAccount: account,
        kSecReturnData: true,
        kSecMatchLimit: kSecMatchLimitOne,
      ]
      if withService {
        q[kSecAttrService] = service
      }
      var item: CFTypeRef?
      return SecItemCopyMatching(q as CFDictionary, &item)
    }

    let s1 = query(withService: false)
    let s2 = query(withService: true)
    return "keychain account=\"\(account)\": \(describe(s1)); "
      + "account=\"\(account)\" service=\"\(service)\": \(describe(s2))"
  }
}
