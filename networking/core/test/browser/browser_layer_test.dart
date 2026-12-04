@TestOn('browser')
@Tags(['browser'])
library;

import 'dart:async';
import 'dart:convert';
import 'dart:typed_data';

import 'package:async/async.dart';
import 'package:cryptography/cryptography.dart';
import 'package:grassroots_networking_core/browser.dart';
import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:test/test.dart';

import 'browser_sodium.dart';

/// End to end in a browser (plan 4, Task 4): the browser profile holds its
/// session with a rendezvous server over a WebSocket, then, from swapped
/// cards, a WebRTC connection to a phone-like layer with the Noise session
/// inside it, and a message goes each way.  The rendezvous server and the
/// phone-like layer run on the VM beside the page
/// (`hybrid/rendezvous_and_phone.dart`), and the test carries the cards
/// between the two, as `rv_agent.glp` does: nothing in the layer relays.
///
/// Every wait is on the event it tests, with no clock (networking/CLAUDE.md,
/// rule 4).

String _hex(Uint8List bytes) =>
    bytes.map((b) => b.toRadixString(16).padLeft(2, '0')).join();

Uint8List _bytes(String hex) => Uint8List.fromList([
      for (var i = 0; i < hex.length; i += 2)
        int.parse(hex.substring(i, i + 2), radix: 16),
    ]);

void main() {
  test(
      'a browser layer meets a phone-like layer: WebSocket session with the '
      'server, cards swapped, WebRTC with Noise inside, a message each way',
      () async {
    final sodium = await browserSodium();
    final vm = spawnHybridUri('hybrid/rendezvous_and_phone.dart');
    // The VM's messages, one queue per key: the channel under the layer is
    // unordered, so 'received' may come before 'connected', and a message
    // of one key must not be lost while another is awaited (review of
    // plan 4).
    final byKey = <String, StreamController<Map<String, Object?>>>{};
    StreamController<Map<String, Object?>> queueOf(String key) =>
        byKey.putIfAbsent(key, StreamController.new);
    vm.stream.listen((message) {
      final m = (message as Map).cast<String, Object?>();
      for (final key in m.keys) {
        queueOf(key).add(m);
      }
    });
    final queues = <String, StreamQueue<Map<String, Object?>>>{};
    Future<Map<String, Object?>> next(String key) =>
        queues.putIfAbsent(key, () => StreamQueue(queueOf(key).stream)).next;
    // The phone's next new message is [text]; delivery is at least once
    // (GNA, "Fair message delivery"), so a message it had already may come
    // again before it, and nothing else may.
    final phoneHas = <String>{};
    Future<void> phoneReceives(String text) async {
      while (true) {
        final got =
            utf8.decode(_bytes((await next('received'))['received']! as String));
        if (got == text) {
          phoneHas.add(got);
          return;
        }
        expect(phoneHas, contains(got));
      }
    }

    final started = await next('server');
    final server = _bytes(started['server']! as String);
    final phone = _bytes(started['phone']! as String);

    final browser = BrowserGrassrootsNetwork(
      identity: await GrassrootsIdentity.create(
        keyPair: await Ed25519()
            .newKeyPairFromSeed(Uint8List.fromList(List.filled(32, 0x53))),
      ),
      sodium: sodium,
      outboundQueueStore: MemoryOutboundQueueStore(),
      rendezvousUrl: (_) => Uri.parse(started['webSocket']! as String),
    );
    addTearDown(browser.dispose);
    final connected = <String, Completer<Underlay>>{};
    Completer<Underlay> connectedTo(Uint8List pk) =>
        connected.putIfAbsent(_hex(pk), Completer.new);
    browser.onPeerConnected = (pk, underlay, application) {
      final done = connectedTo(pk);
      if (!done.isCompleted) done.complete(underlay);
    };
    final fromPhone = Completer<Uint8List>();
    browser.onMessageReceived = (sender, payload, id, senderId, underlay) {
      if (_hex(sender) == _hex(phone) && !fromPhone.isCompleted) {
        fromPhone.complete(payload);
      }
    };

    expect(await browser.start(), isTrue);
    browser.wan
        .putRendezvousServer(server, started['serverAddress']! as String);
    expect(await connectedTo(server).future, Underlay.wan);

    // Review Focus 5: a message to a peer the browser has no path to yet is
    // queued, not thrown, and delivered once the connection opens.
    browser.putKnownPeer(phone);
    final early = Uint8List.fromList(utf8.encode('before the cards'));
    expect(await browser.send(phone, early), isNotNull);

    vm.sink.add({'browser': _hex(browser.getIdentity())});
    final phoneCard = (await next('phoneCard'))['phoneCard']! as String;
    final browserCard = await browser.wan.webRtcCard(phone);
    vm.sink.add({'browserCard': browserCard});
    await browser.wan.punchWebRtc(phone, phoneCard);

    // The WAN's: the phone's host candidate here is at the container's
    // documentation-range address (192.0.2.0/24), which is no local address
    // (isLocalNetworkAddress); on a home network, at a private address, it
    // would be the LAN's, as browser_lan_test.dart shows between browsers.
    expect(await connectedTo(phone).future, Underlay.wan);
    expect((await next('connected'))['connected'], 'wan');
    await phoneReceives('before the cards');

    final late = Uint8List.fromList(utf8.encode('after the cards'));
    expect(await browser.send(phone, late), isNotNull);
    await phoneReceives('after the cards');

    vm.sink
        .add({'send': _hex(Uint8List.fromList(utf8.encode('to the browser')))});
    expect(utf8.decode(await fromPhone.future), 'to the browser');
  }, timeout: Timeout.none);
}
