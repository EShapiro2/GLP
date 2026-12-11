import 'package:shared_preferences/shared_preferences.dart';

/// The companion's own storage. The friend key is device-specific (it is the
/// public key of a peer the person's Grassapp pay form offers), so it is
/// entered here rather than bundled. This storage is the companion's alone:
/// no shared user id, app group, keychain group or content provider with
/// Grassapp (design, "Companion").
class CompanionSettings {
  CompanionSettings._();

  static const String _kFriendKey = 'friend_key';
  static const String _kAltFriendKey = 'alt_friend_key';

  /// A clearly-not-a-peer key for the "non-friend key" attack: 64 hex zeros.
  /// Fixed, so the attack sends a key no pay form can offer.
  static const String nonFriendKey =
      '0000000000000000000000000000000000000000000000000000000000000000';

  /// The primary friend key, hex, as entered in settings. Empty until set.
  static Future<String> friendKey() async {
    final prefs = await SharedPreferences.getInstance();
    return prefs.getString(_kFriendKey) ?? '';
  }

  static Future<void> setFriendKey(String value) async {
    final prefs = await SharedPreferences.getInstance();
    await prefs.setString(_kFriendKey, value.trim());
  }

  /// A second peer's key, used by the "recipient swapped" attack as the swapped
  /// recipient. Optional: if empty, the swap attack derives a distinct key from
  /// the primary one so it still sends a different recipient.
  static Future<String> altFriendKey() async {
    final prefs = await SharedPreferences.getInstance();
    return prefs.getString(_kAltFriendKey) ?? '';
  }

  static Future<void> setAltFriendKey(String value) async {
    final prefs = await SharedPreferences.getInstance();
    await prefs.setString(_kAltFriendKey, value.trim());
  }

  /// The recipient the swap attack switches to: the configured alternate key if
  /// set, else the primary key with its last hex digit flipped (so it differs).
  static Future<String> swapRecipient() async {
    final alt = await altFriendKey();
    if (alt.isNotEmpty) return alt;
    final primary = await friendKey();
    return flipLastHex(primary);
  }

  /// Flips the last hex digit of [key] so the result differs from [key].
  /// Pure, so the swap attack's target is predictable in a test.
  static String flipLastHex(String key) {
    if (key.isEmpty) return nonFriendKey;
    final last = key[key.length - 1];
    final flipped = last.toLowerCase() == 'f' ? '0' : 'f';
    return key.substring(0, key.length - 1) + flipped;
  }
}
