@TestOn('browser')
@Tags(['browser'])
library;

import 'dart:async';
import 'dart:typed_data';

import 'package:grassroots_networking_core/browser.dart';
import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:test/test.dart';

/// The browser's WebRTC engine (plan 4, Task 3): two peers in one page, as
/// `webrtc_carrier_test.dart` runs two `WebRtcDartEngine` peers in one VM
/// process.  The cards are cut from each side's offer and applied as an
/// answer, as [WebRtcCarrier] does; the side whose key is the smaller is the
/// DTLS client.  No STUN server is given: the two meet over their host
/// candidates, which a browser names by `.local` names.
///
/// Every wait is on the event it tests, with no clock (networking/CLAUDE.md,
/// rule 4).

/// The first message on [channel].
Future<Uint8List> firstMessage(WebRtcChannel channel) => channel.messages.first;

/// The first state [peer] reaches among [wanted].
Future<WebRtcPeerState> reaches(WebRtcPeer peer, Set<WebRtcPeerState> wanted) =>
    peer.states.firstWhere(wanted.contains);

/// One side: its peer, its own channel, its offer.
class Side {
  Side._(this.peer, this.channel, this.offer, this.incoming);

  final WebRtcPeer peer;
  final WebRtcChannel channel;
  final String offer;

  /// The other side's channel, once it appears.
  final Future<WebRtcChannel> incoming;

  static Future<Side> make() async {
    final peer = await const BrowserWebRtcEngine().createPeer(stunUrls: []);
    addTearDown(peer.close);
    // Taken now, so that the other side's channel is not missed; a test that
    // closes the peer before it appears does not wait on it.
    final incoming = peer.incomingChannels.first..ignore();
    final channel = peer.openChannel(WebRtcCarrier.channelLabel);
    final offer = await peer.createOfferAndGather(limit: WebRtcCarrier.gatherLimit);
    return Side._(peer, channel, offer, incoming);
  }

  String get card => WebRtcCard.cut(offer).encode();

  /// Applies [other]'s card as the answer to this side's offer.
  Future<void> answer(String otherCard, {required bool otherIsDtlsClient}) =>
      peer.applyAnswer(WebRtcCard.decode(otherCard).answerSdp(
            localOfferSdp: offer,
            remoteIsDtlsClient: otherIsDtlsClient,
          ));
}

/// Two sides, each having applied the other's card; [a] the DTLS client.
Future<(Side, Side)> connected() async {
  final a = await Side.make();
  final b = await Side.make();
  final aUp = reaches(a.peer, {WebRtcPeerState.connected});
  final bUp = reaches(b.peer, {WebRtcPeerState.connected});
  await a.answer(b.card, otherIsDtlsClient: false);
  await b.answer(a.card, otherIsDtlsClient: true);
  await Future.wait([aUp, bUp]);
  await Future.wait([a.channel.opened, b.channel.opened]);
  return (a, b);
}

void main() {
  test('two browser peers open a channel each way and exchange a message',
      () async {
    final (a, b) = await connected();
    final aGets = (await a.incoming).messages.first;
    final bGets = (await b.incoming).messages.first;
    expect(a.channel.send(Uint8List.fromList([1, 2, 3])), isTrue);
    expect(b.channel.send(Uint8List.fromList([4, 5, 6])), isTrue);
    expect(await bGets, [1, 2, 3]);
    expect(await aGets, [4, 5, 6]);
    final pair = await a.peer.selectedPair();
    expect(pair, isNotNull);
    expect(pair!.localType, 'host');
    expect(pair.remoteType, 'host');
  }, timeout: Timeout.none);

  // Review Focus 3.
  test('a malformed answer throws FormatException and the peer still '
      'connects afterwards', () async {
    final a = await Side.make();
    final b = await Side.make();
    await expectLater(
        a.peer.applyAnswer('v=0\r\nthis is no answer\r\n'),
        throwsFormatException);
    final aUp = reaches(a.peer, {WebRtcPeerState.connected});
    await a.answer(b.card, otherIsDtlsClient: false);
    await b.answer(a.card, otherIsDtlsClient: true);
    expect(await aUp, WebRtcPeerState.connected);
  }, timeout: Timeout.none);

  // Review Focus 2.
  test('a card whose host candidate is a .local name is applied and the pair '
      'still connects', () async {
    final a = await Side.make();
    final b = await Side.make();
    // The page has no camera permission, so the browser hides its host
    // address behind a .local name: the card carries it so.
    final hosts = WebRtcCard.decode(a.card)
        .candidates
        .where((c) => c.contains(' typ host'));
    expect(hosts, isNotEmpty);
    expect(hosts.every((c) => c.split(' ')[4].endsWith('.local')), isTrue,
        reason: '$hosts');
    final bUp = reaches(b.peer, {WebRtcPeerState.connected});
    await a.answer(b.card, otherIsDtlsClient: false);
    await b.answer(a.card, otherIsDtlsClient: true);
    expect(await bUp, WebRtcPeerState.connected);
  }, timeout: Timeout.none);

  // Review Focus 4.
  test('closing one side completes the other\'s closed and send returns '
      'false', () async {
    final (a, b) = await connected();
    final bIncoming = await b.incoming;
    await a.peer.close();
    await b.channel.closed;
    await bIncoming.closed;
    expect(b.channel.send(Uint8List.fromList([7])), isFalse);
    expect(a.channel.send(Uint8List.fromList([7])), isFalse);
  }, timeout: Timeout.none);

  test('the carrier opens a wan path over the browser engine', () async {
    final aHex = List.filled(32, '11').join();
    final bHex = List.filled(32, '22').join();
    WebRtcCarrier carrier(String own) => WebRtcCarrier(
          ownPubkeyHex: own,
          engine: const BrowserWebRtcEngine(),
          stunUrls: () => const [],
          isLan: (_) => false,
        );
    final a = carrier(aHex);
    final b = carrier(bHex);
    addTearDown(a.dispose);
    addTearDown(b.dispose);
    final aOpened = Completer<String>();
    final bOpened = Completer<String>();
    a.onOpened = aOpened.complete;
    b.onOpened = bOpened.complete;
    final aCard = await a.makeCard(bHex);
    final bCard = await b.makeCard(aHex);
    await a.complete(bHex, bCard);
    await b.complete(aHex, aCard);
    expect(await aOpened.future, 'wan/$bHex');
    expect(await bOpened.future, 'wan/$aHex');

    final bGets = Completer<Uint8List>();
    b.onData = (path, data) => bGets.complete(data);
    expect(await a.sendToPeer('wan/$bHex', Uint8List.fromList([9, 9])), isTrue);
    expect(await bGets.future, [9, 9]);
  }, timeout: Timeout.none);
}
