import 'dart:convert';
import 'dart:io';

/// What the headless profile keeps of one known peer (GNA Implementation
/// Notes, "The re-signal"): its recorded `ip:port`, or null where none is
/// on file, and whether it has held a WebRTC session with this layer, the
/// mark by which a browser rings it (decision 51).
final class KnownPeerRecord {
  const KnownPeerRecord({required this.address, required this.webRtc});

  /// The last-known `ip:port`, or null.
  final String? address;

  /// Whether a session with the peer has authenticated over WebRTC.
  final bool webRtc;

  @override
  bool operator ==(Object other) =>
      other is KnownPeerRecord &&
      other.address == address &&
      other.webRtc == webRtc;

  @override
  int get hashCode => Object.hash(address, webRtc);

  @override
  String toString() => 'KnownPeerRecord($address, webRtc: $webRtc)';
}

/// Persistence seam for the headless known-peers set (spec `GLP_Networking_API`
/// §Known Peers: keys GLP supplies plus the persisted dial book, and the
/// mark of a WebRTC peer). The Flutter package persists through
/// SharedPreferences; a server persists to a file or runs in memory.
abstract class HeadlessKnownPeersStore {
  /// Load the persisted known set: pubkey hex → its record. Empty when
  /// nothing was persisted.  Throws [FormatException] on a record in any
  /// form but [encodeKnownPeers]'s, an earlier one among them (Dan,
  /// 2026-12-18: "Old formats are IRRELEVANT. WE DONT NEED TO SUPPORT
  /// EXISTING CODE. ALWAYS BREAK FAST.").
  Map<String, KnownPeerRecord> load();

  /// Persist the known set. Called on every change; implementations should
  /// be cheap and atomic.
  void save(Map<String, KnownPeerRecord> known);
}

/// The stored form of the known set: `{"<key>": {"address": <ip:port or
/// null>, "webrtc": <true or false>}}` (GNA Implementation Notes, "The
/// re-signal").
String encodeKnownPeers(Map<String, KnownPeerRecord> known) => jsonEncode({
      for (final entry in known.entries)
        entry.key: {
          'address': entry.value.address,
          'webrtc': entry.value.webRtc,
        },
    });

/// The known set from [text], [encodeKnownPeers]'s form; throws
/// [FormatException] on any other.
Map<String, KnownPeerRecord> decodeKnownPeers(String text) {
  final Object? decoded;
  try {
    decoded = jsonDecode(text);
  } on FormatException catch (e) {
    throw FormatException('the known peers are not JSON: ${e.message}');
  }
  if (decoded is! Map) {
    throw const FormatException('the known peers are not a map of keys');
  }
  final known = <String, KnownPeerRecord>{};
  for (final entry in decoded.entries) {
    final key = entry.key;
    final value = entry.value;
    if (key is! String ||
        value is! Map ||
        value.length != 2 ||
        !value.containsKey('address') ||
        value['webrtc'] is! bool ||
        (value['address'] != null && value['address'] is! String)) {
      throw FormatException(
          'a known peer record is not {"address": <ip:port or null>, '
          '"webrtc": <bool>}: $key: $value');
    }
    known[key] = KnownPeerRecord(
      address: value['address'] as String?,
      webRtc: value['webrtc'] as bool,
    );
  }
  return known;
}

/// In-memory store: known peers live for the process only.
class MemoryKnownPeersStore implements HeadlessKnownPeersStore {
  Map<String, KnownPeerRecord> _known = const {};

  @override
  Map<String, KnownPeerRecord> load() => Map.of(_known);

  @override
  void save(Map<String, KnownPeerRecord> known) => _known = Map.of(known);
}

/// JSON-file store: survives service restarts. Writes are atomic
/// (temp file + rename).  A file that does not read, or holds a record in
/// another form, throws [FormatException] from [load].
class FileKnownPeersStore implements HeadlessKnownPeersStore {
  FileKnownPeersStore(this.path);

  final String path;

  @override
  Map<String, KnownPeerRecord> load() {
    final file = File(path);
    if (!file.existsSync()) return {};
    return decodeKnownPeers(file.readAsStringSync());
  }

  @override
  void save(Map<String, KnownPeerRecord> known) {
    final file = File(path);
    file.parent.createSync(recursive: true);
    final tmp = File('$path.tmp');
    tmp.writeAsStringSync(encodeKnownPeers(known), flush: true);
    tmp.renameSync(path);
  }
}
