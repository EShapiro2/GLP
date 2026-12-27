import CryptoKit
import DeviceCheck
import Flutter
import Foundation

/// The iOS producer of the attestation exchange (spec §Session Establishment).
///
/// GNA §2.6: "Once, the layer asks the platform to generate an attestation
/// key in its secure element and to attest it over a challenge naming the
/// agent's identity public key pk ... For each session, the layer asks the
/// platform to sign with that key the digest H("glp attest" | pk | v | h),
/// where v is the application's version number".  The version number is the
/// bundle version, `CFBundleVersion`; App Attest names no version, and an
/// updated application signs its new version number with the attestation it
/// has (GNA §2.6).
///
/// On iOS the attestation key is an App Attest key: generated in the Secure
/// Enclave, attested once by Apple over a clientDataHash of SHA-256(pk), and
/// never leaving the enclave. It signs nothing but assertions, so the
/// per-session signature is an assertion with the session's digest as its
/// clientDataHash. Verification is the core's (`app_attest.dart`); this file
/// produces and nothing else.
///
/// Every peer refuses the attestation once the certificate that issued Apple's
/// has expired, so before then the Dart side asks for a new key (`renew`) and,
/// having read its certificates, says whether it takes the place of the one in
/// use (`settleRenewal`).
///
/// The channel is `grassroots/attestation`; its five methods are documented
/// on the Dart side, `native_platform_attestation.dart`.
///
/// What is kept, per identity key: the key identifier and the attestation
/// object, of the key in use and of one that is to follow it. Neither is secret — the identifier is a hash of the public key and
/// the attestation is sent to every peer — and both live in the application's
/// defaults, which go with the application when it is deleted, as App Attest
/// keys do.
///
/// Where this device provides no attestation — the simulator, a device
/// without App Attest, a build whose App ID cannot be named — `attest`
/// answers null, which the peer reports as unattested.
class PlatformAttestationPlugin: NSObject {
  private let channel: FlutterMethodChannel

  /// Where the key identifiers and attestations are kept.
  private static let storeKey = "grassroots.appAttest"

  /// Attestation requests waiting on one already in flight, by identity key:
  /// concurrent sessions at startup share one key generation.
  private var waiting: [String: [FlutterResult]] = [:]

  /// Renewal requests waiting on one already in flight, likewise.
  private var renewing: [String: [FlutterResult]] = [:]

  /// How long no further key is made after one that was not adopted. Apple
  /// counts a device's keys over 30 days as a sign of fraud.
  private static let renewalPause: TimeInterval = 30 * 24 * 60 * 60

  init(messenger: FlutterBinaryMessenger) {
    channel = FlutterMethodChannel(
      name: "grassroots/attestation", binaryMessenger: messenger)
    super.init()
    channel.setMethodCallHandler { [weak self] call, result in
      self?.handle(call, result: result)
    }
  }

  // MARK: - Method channel

  private func handle(_ call: FlutterMethodCall, result: @escaping FlutterResult) {
    if call.method == "version" {
      result(Self.applicationVersion)
      return
    }
    guard let args = call.arguments as? [String: Any],
      let pk = (args["identityPublicKey"] as? FlutterStandardTypedData)?.data
    else {
      result(
        FlutterError(
          code: "badArguments", message: "identityPublicKey is required",
          details: nil))
      return
    }
    switch call.method {
    case "attest":
      attest(identityKey: pk, result: result)
    case "renew":
      renew(identityKey: pk, result: result)
    case "settleRenewal":
      guard let adopt = args["adopt"] as? Bool else {
        result(
          FlutterError(
            code: "badArguments", message: "adopt is required", details: nil))
        return
      }
      settleRenewal(identityKey: pk, adopt: adopt)
      result(nil)
    case "sign":
      guard let digest = (args["digest"] as? FlutterStandardTypedData)?.data else {
        result(
          FlutterError(
            code: "badArguments", message: "digest is required", details: nil))
        return
      }
      sign(identityKey: pk, digest: digest, result: result)
    default:
      result(FlutterMethodNotImplemented)
    }
  }

  // MARK: - The application identifier

  /// `<teamID>.<bundleID>`: the App ID the key is attested under, whose
  /// SHA-256 App Attest carries as the rpIdHash. The prefix is the build's
  /// `AppIdentifierPrefix`, which Info.plist carries as
  /// `GrassrootsAppIdentifierPrefix`; a build signed with no team has none,
  /// and cannot name its App ID.
  private var appId: String? {
    guard
      let prefix = Bundle.main.object(
        forInfoDictionaryKey: "GrassrootsAppIdentifierPrefix") as? String,
      prefix.hasSuffix("."), prefix.count > 1, !prefix.contains("$"),
      let bundleId = Bundle.main.bundleIdentifier
    else { return nil }
    return prefix + bundleId
  }

  // MARK: - The version number

  /// The application's version number, which it signs in each session's
  /// digest: the bundle version, `CFBundleVersion`, where it is a whole
  /// number; nil otherwise, and then the agent offers no attestation.
  private static var applicationVersion: Int? {
    guard
      let text = Bundle.main.object(forInfoDictionaryKey: "CFBundleVersion") as? String,
      let version = Int(text), version >= 0
    else { return nil }
    return version
  }

  // MARK: - Attest

  private func attest(identityKey pk: Data, result: @escaping FlutterResult) {
    guard #available(iOS 14.0, *) else {
      result(nil)
      return
    }
    let service = DCAppAttestService.shared
    guard service.isSupported else {
      // The simulator, or a device without App Attest.
      result(nil)
      return
    }
    guard let appId = appId else {
      NSLog("[attest] This build cannot name its App ID; it offers no attestation")
      result(nil)
      return
    }

    let id = Self.hex(pk)
    promote(id)
    if let attestation = entry(id)?.attestation {
      result(Self.reply(appId: appId, attestation: attestation))
      return
    }
    if waiting[id] != nil {
      waiting[id]!.append(result)
      return
    }
    waiting[id] = [result]

    let finish: (Any?) -> Void = { [weak self] value in
      DispatchQueue.main.async {
        let results = self?.waiting.removeValue(forKey: id) ?? []
        for r in results { r(value) }
      }
    }

    // Apple attests over a hash of the client data; the client data is the
    // identity key, so the attestation names it.
    let clientDataHash = Data(SHA256.hash(data: pk))
    let attestKey: (String) -> Void = { [weak self] keyId in
      service.attestKey(keyId, clientDataHash: clientDataHash) { attestation, error in
        DispatchQueue.main.async {
          guard let self = self else { return }
          if let attestation = attestation {
            self.store(id, keyId: keyId, attestation: attestation)
            finish(Self.reply(appId: appId, attestation: attestation))
          } else {
            if Self.isInvalidKey(error) { self.forget(id) }
            finish(Self.flutterError("attestKey", error))
          }
        }
      }
    }

    if let keyId = entry(id)?.keyId {
      // Generated before and not yet attested — Apple's server was not
      // reachable then. Apple's guidance is to retry with the same key.
      attestKey(keyId)
      return
    }
    service.generateKey { [weak self] keyId, error in
      guard let keyId = keyId else {
        finish(Self.flutterError("generateKey", error))
        return
      }
      DispatchQueue.main.async {
        self?.store(id, keyId: keyId, attestation: nil)
        attestKey(keyId)
      }
    }
  }

  // MARK: - Renew

  /// Attest a new key over the same identity key, beside the one in use.
  private func renew(identityKey pk: Data, result: @escaping FlutterResult) {
    let id = Self.hex(pk)
    guard #available(iOS 14.0, *), DCAppAttestService.shared.isSupported,
      let appId = appId, entry(id)?.attestation != nil
    else {
      result(nil)
      return
    }
    if let attestation = successor(id)?.attestation {
      // Attested before, and the app ended before it was settled.
      result(Self.reply(appId: appId, attestation: attestation))
      return
    }
    if let dropped = record(id)?["renewalDropped"] as? Date,
      abs(dropped.timeIntervalSinceNow) < Self.renewalPause
    {
      result(nil)
      return
    }
    if renewing[id] != nil {
      renewing[id]!.append(result)
      return
    }
    renewing[id] = [result]

    let finish: (Any?) -> Void = { [weak self] value in
      DispatchQueue.main.async {
        let results = self?.renewing.removeValue(forKey: id) ?? []
        for r in results { r(value) }
      }
    }
    let service = DCAppAttestService.shared
    let clientDataHash = Data(SHA256.hash(data: pk))
    let attestKey: (String) -> Void = { [weak self] keyId in
      service.attestKey(keyId, clientDataHash: clientDataHash) { attestation, error in
        DispatchQueue.main.async {
          guard let self = self else { return }
          if let attestation = attestation {
            self.update(id) { $0["nextAttestation"] = attestation }
            finish(Self.reply(appId: appId, attestation: attestation))
          } else {
            if Self.isInvalidKey(error) { self.dropSuccessor(id) }
            finish(Self.flutterError("attestKey", error))
          }
        }
      }
    }
    if let keyId = successor(id)?.keyId {
      attestKey(keyId)
      return
    }
    service.generateKey { [weak self] keyId, error in
      guard let keyId = keyId else {
        finish(Self.flutterError("generateKey", error))
        return
      }
      DispatchQueue.main.async {
        self?.update(id) { $0["nextKeyId"] = keyId }
        attestKey(keyId)
      }
    }
  }

  /// The new key follows the one in use at the next `attest`, or is dropped.
  private func settleRenewal(identityKey pk: Data, adopt: Bool) {
    let id = Self.hex(pk)
    if adopt {
      update(id) { $0["nextAdopted"] = true }
    } else {
      dropSuccessor(id)
      update(id) { $0["renewalDropped"] = Date() }
    }
  }

  /// Put an adopted new key in the place of the one in use. Only `attest`
  /// does, since a session signs with the key of the attestation it sends.
  private func promote(_ id: String) {
    guard record(id)?["nextAdopted"] as? Bool == true,
      let next = successor(id), let attestation = next.attestation
    else { return }
    store(id, keyId: next.keyId, attestation: attestation)
  }

  // MARK: - Sign

  private func sign(identityKey pk: Data, digest: Data, result: @escaping FlutterResult) {
    guard #available(iOS 14.0, *) else {
      result(nil)
      return
    }
    let id = Self.hex(pk)
    guard let entry = entry(id), entry.attestation != nil else {
      // No attested key for this identity: the same condition as `attest`
      // answering null.
      result(nil)
      return
    }
    // The digest is already SHA-256, and stands as the clientDataHash: the
    // Secure Enclave signs SHA-256(authenticatorData | digest).
    DCAppAttestService.shared.generateAssertion(entry.keyId, clientDataHash: digest) {
      [weak self] assertion, error in
      DispatchQueue.main.async {
        if let assertion = assertion {
          result(FlutterStandardTypedData(bytes: assertion))
        } else {
          if Self.isInvalidKey(error) { self?.forget(id) }
          result(Self.flutterError("generateAssertion", error))
        }
      }
    }
  }

  // MARK: - What is kept

  private struct Entry {
    let keyId: String
    let attestation: Data?
  }

  private func record(_ id: String) -> [String: Any]? {
    UserDefaults.standard.dictionary(forKey: Self.storeKey)?[id] as? [String: Any]
  }

  /// The key in use.
  private func entry(_ id: String) -> Entry? {
    guard let record = record(id), let keyId = record["keyId"] as? String
    else { return nil }
    return Entry(keyId: keyId, attestation: record["attestation"] as? Data)
  }

  /// The key that is to follow it.
  private func successor(_ id: String) -> Entry? {
    guard let record = record(id), let keyId = record["nextKeyId"] as? String
    else { return nil }
    return Entry(keyId: keyId, attestation: record["nextAttestation"] as? Data)
  }

  /// Change the record of [id]; one that was forgotten meanwhile stays so.
  private func update(_ id: String, _ change: (inout [String: Any]) -> Void) {
    guard var all = UserDefaults.standard.dictionary(forKey: Self.storeKey),
      var record = all[id] as? [String: Any]
    else { return }
    change(&record)
    all[id] = record
    UserDefaults.standard.set(all, forKey: Self.storeKey)
  }

  private func dropSuccessor(_ id: String) {
    update(id) {
      $0["nextKeyId"] = nil
      $0["nextAttestation"] = nil
      $0["nextAdopted"] = nil
    }
  }

  private func store(_ id: String, keyId: String, attestation: Data?) {
    var all = UserDefaults.standard.dictionary(forKey: Self.storeKey) ?? [:]
    var record: [String: Any] = ["keyId": keyId]
    if let attestation = attestation { record["attestation"] = attestation }
    all[id] = record
    UserDefaults.standard.set(all, forKey: Self.storeKey)
  }

  /// A key the system no longer honours — after a restore, or a reinstall
  /// the defaults survived — is forgotten, so the next request generates a
  /// fresh one.
  private func forget(_ id: String) {
    var all = UserDefaults.standard.dictionary(forKey: Self.storeKey) ?? [:]
    all.removeValue(forKey: id)
    UserDefaults.standard.set(all, forKey: Self.storeKey)
  }

  // MARK: - Helpers

  private static func reply(appId: String, attestation: Data) -> [String: Any] {
    [
      "platform": "ios",
      "appId": appId,
      "attestationObject": FlutterStandardTypedData(bytes: attestation),
    ]
  }

  private static func isInvalidKey(_ error: Error?) -> Bool {
    guard #available(iOS 14.0, *), let error = error as? DCError else { return false }
    return error.code == .invalidKey
  }

  private static func flutterError(_ step: String, _ error: Error?) -> FlutterError {
    FlutterError(
      code: "attestationFailed",
      message: "\(step) failed: \(error?.localizedDescription ?? "no result")",
      details: nil)
  }

  private static func hex(_ data: Data) -> String {
    data.map { String(format: "%02x", $0) }.joined()
  }
}
