/// The browser's network (plan 5, Task 3): the real networking layer, the
/// browser profile of plan 4 ([BrowserGrassrootsNetwork]), a WebSocket to each
/// rendezvous server and a WebRTC connection to each peer, behind the runtime's
/// network interface, as `PhoneNetwork` puts the Flutter profile there on a
/// phone.  It stands at the path of Nimrod Talmon's stub (549153f09), which is
/// not taken, nor his relay: no server carries a message between two peers
/// (design, Anti-goals).
///
/// What the layer keeps outlives the page in the browser's storage, each
/// person's apart (`?as=`, [WebKept.scope]): the identity's seed and the known
/// peers in [WebKept], the outbound queue in [WebBlobs].  `?new` forgets them
/// with the rest ([WebKept.clear], [WebStateStore.forget]).
library;

import 'dart:convert';
import 'dart:math';
import 'dart:typed_data';

import 'package:cryptography/cryptography.dart';
import 'package:glp_runtime/multiagent/glp_network.dart' as glp;
import 'package:grassroots_networking_core/browser.dart';
import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:grassroots_networking_glue/headless_glp_network.dart';
import 'package:sodium_libs/sodium_libs_sumo.dart';

import 'web_files.dart';

/// The layer, the runtime's network over it, and the agent's key, which is
/// the layer's.
class WebNetwork {
  final BrowserGrassrootsNetwork layer;
  final glp.GlpNetwork network;
  final glp.PubKey key;

  const WebNetwork._(this.layer, this.network, this.key);

  Future<void> dispose() => layer.dispose();
}

/// The layer for this page's person, started: libsodium from `sodium.js`
/// ([SodiumSumoInit.init] on the web), the identity from the kept seed
/// ([keptSeed]), the known peers and the queue from the browser's storage.
/// The operating system's programs declare the rendezvous servers
/// (`services.json`), as on a phone.
Future<WebNetwork> openWebNetwork() async {
  final sodium = await SodiumSumoInit.init();
  final identity = await GrassrootsIdentity.create(
      keyPair: await Ed25519().newKeyPairFromSeed(keptSeed()));
  final layer = BrowserGrassrootsNetwork(
    identity: identity,
    sodium: sodium,
    outboundQueueStore: BlobOutboundQueueStore(),
    knownPeersStore: KeptKnownPeersStore(),
  );
  final network = HeadlessGlpNetwork(layer);
  await layer.start();
  return WebNetwork._(
      layer, network, glp.PubKey.fromList(identity.publicKey));
}

/// The 32-byte Ed25519 seed of this page's person, kept in [WebKept] as
/// `seed`: made from [Random.secure] at the first start and kept, so that the
/// person comes back under the same key after a reload.  The layer's identity
/// and the agent's key are both made from it, one key, as on a phone.
Uint8List keptSeed() {
  final kept = WebKept.bytes(seedName);
  if (kept != null && kept.length == 32) return kept;
  final random = Random.secure();
  final seed = Uint8List.fromList(List.generate(32, (_) => random.nextInt(256)));
  if (!WebKept.setBytes(seedName, seed)) {
    debugPrint('[web] the browser refused to keep the seed: this person has '
        'a new key at the next start');
  }
  return seed;
}

/// The names under which the layer's things are kept.
const seedName = 'seed';
const knownPeersName = 'known_peers';
const queueName = 'queue';

/// The known-peer set in [WebKept], as `known_peers`, in the form
/// [FileKnownPeersStore] writes ([encodeKnownPeers]): pubkey hex to its
/// last-known `ip:port`, or null, and whether a WebRTC session with it has
/// authenticated, the mark by which the browser rings it once its path is
/// lost (GNA Implementation Notes, "The re-signal"; decision 51).  A kept
/// set in any other form, an earlier one among them, throws
/// [FormatException], and the layer does not start (Dan, 2026-12-18: "Old
/// formats are IRRELEVANT. WE DONT NEED TO SUPPORT EXISTING CODE. ALWAYS
/// BREAK FAST.").  Synchronous, as the interface is, since the browser's
/// storage is.
class KeptKnownPeersStore implements HeadlessKnownPeersStore {
  @override
  Map<String, KnownPeerRecord> load() {
    final text = WebKept.get(knownPeersName);
    if (text == null) return {};
    return decodeKnownPeers(text);
  }

  @override
  void save(Map<String, KnownPeerRecord> known) {
    if (!WebKept.set(knownPeersName, encodeKnownPeers(known))) {
      debugPrint('[web] the browser refused to keep the known peers');
    }
  }
}

/// The outbound queue in [WebBlobs], under this person's name for it, JSON as
/// [FileOutboundQueueStore] writes it, `{"owner", "messages", "delivered"}`,
/// and, as it does, the queue of the agent that first wrote it: loading or
/// saving another agent's throws [StateError], since a message replayed
/// under another identity would be one that agent never sent.
class BlobOutboundQueueStore implements OutboundQueueStore {
  /// The blob's name: this person's, under the prefix [WebKept] keeps their
  /// things under, so that `?new` ([WebStateStore.forget]) forgets it.
  static String get blobName =>
      '${WebKept.scope.isEmpty ? 'grassroots.' : 'grassroots.${WebKept.scope}.'}'
      '$queueName';

  @override
  Future<List<OutboundQueueEntry>> load(String ownerHex) async =>
      (await _read(ownerHex))?.messages ?? [];

  @override
  Future<void> save(String ownerHex, List<OutboundQueueEntry> entries) =>
      _serially(() async => _write(ownerHex,
          messages: entries,
          delivered: (await _read(ownerHex))?.delivered ?? const []));

  @override
  Future<List<DeliveredQueueEntry>> loadDelivered(String ownerHex) async =>
      (await _read(ownerHex))?.delivered ?? [];

  @override
  Future<void> saveDelivered(
          String ownerHex, List<DeliveredQueueEntry> entries) =>
      _serially(() async => _write(ownerHex,
          messages: (await _read(ownerHex))?.messages ?? const [],
          delivered: entries));

  /// The last write: each save reads the blob and writes it whole, across
  /// the database's awaits, so the saves run one after another, and a save
  /// of the messages never writes back the delivered messages a save before
  /// it replaced, nor the reverse (the file store's reads and writes are
  /// synchronous, and need no such order).
  Future<void> _last = Future.value();

  Future<void> _serially(Future<void> Function() write) {
    final next = _last.then((_) => write());
    _last = next.catchError((Object _) {});
    return next;
  }

  Future<
      ({
        List<OutboundQueueEntry> messages,
        List<DeliveredQueueEntry> delivered
      })?> _read(String ownerHex) async {
    final bytes = await WebBlobs.get(blobName);
    if (bytes == null) return null;
    final decoded = jsonDecode(utf8.decode(bytes));
    if (decoded is! Map) {
      throw FormatException('$blobName: a kept queue is not a JSON object');
    }
    final owner = decoded['owner'];
    final messages = decoded['messages'];
    final delivered = decoded['delivered'];
    if (owner is! String || messages is! List || delivered is! List) {
      throw FormatException('$blobName: a kept queue needs an owner, its '
          'messages and its delivered messages');
    }
    if (owner != ownerHex) {
      throw StateError('$blobName holds the queue of ${owner.substring(0, 8)}…, '
          'not of ${ownerHex.substring(0, 8)}…');
    }
    return (
      messages: [for (final item in messages) OutboundQueueEntry.fromJson(item)],
      delivered: [
        for (final item in delivered) DeliveredQueueEntry.fromJson(item)
      ],
    );
  }

  Future<void> _write(
    String ownerHex, {
    required List<OutboundQueueEntry> messages,
    required List<DeliveredQueueEntry> delivered,
  }) =>
      WebBlobs.put(
          blobName,
          Uint8List.fromList(utf8.encode(jsonEncode({
            'owner': ownerHex,
            'messages': [for (final entry in messages) entry.toJson()],
            'delivered': [for (final entry in delivered) entry.toJson()],
          }))));
}

/// The agent's store and then the layer, [openNetwork] ([openWebNetwork] on a page; main_web.dart): the store
/// first, so that a page refused for the state it keeps ([WebStateStore.open], a state in the form before
/// 2026-12-19 among others) starts no layer, which would connect to its servers, heartbeat, and ring and answer its
/// peers while the page says it could not start (the final review, M2, 2026-12-19; device run 7: "refused page
/// connects to the server before refusing").  Was, in main_web.dart: `openWebNetwork()` and then
/// `WebStateStore.open()`.
Future<(WebStateStore, N)> openStoreThenNetwork<N>(Future<N> Function() openNetwork) async {
  final store = await WebStateStore.open();
  final net = await openNetwork();
  return (store, net);
}
