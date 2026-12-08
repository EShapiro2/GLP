import 'dart:async';

import 'package:flutter_test/flutter_test.dart';
import 'package:flutter_webrtc/flutter_webrtc.dart';

import 'package:grassroots_networking/src/transport/flutter_webrtc_engine.dart';
import 'package:grassroots_networking_core/src/transport/webrtc_engine.dart';

/// [FlutterWebRtcEngine] over a fake RTCPeerConnection: `flutter test` has
/// no platform WebRTC, so what is tested here is the engine's own handling of
/// what the connection reports and of how it fails.  Every wait is on the
/// call it tests (networking/CLAUDE.md, rule 4).
void main() {
  Future<(WebRtcPeer, _FakeConnection)> peerOver(
      _FakeConnection connection) async {
    final engine = FlutterWebRtcEngine.over((_) async => connection);
    return (await engine.createPeer(stunUrls: const []), connection);
  }

  StatsReport report(String id, String type, Map<String, Object> values) =>
      StatsReport(id, type, 0, values);

  test(
      'the selected pair is the nominated, succeeded candidate-pair, by its '
      'candidates\' types', () async {
    final (peer, _) = await peerOver(_FakeConnection()
      ..stats = () async => [
            report('p0', 'candidate-pair', {
              'state': 'in-progress',
              'nominated': true,
              'localCandidateId': 'l1',
              'remoteCandidateId': 'r1',
            }),
            report('p1', 'candidate-pair', {
              'state': 'succeeded',
              'nominated': true,
              'localCandidateId': 'l0',
              'remoteCandidateId': 'r0',
            }),
            report('l0', 'local-candidate', {'candidateType': 'host'}),
            report('r0', 'remote-candidate', {'candidateType': 'srflx'}),
            report('l1', 'local-candidate', {'candidateType': 'relay'}),
            report('r1', 'remote-candidate', {'candidateType': 'relay'}),
          ]);

    final pair = await peer.selectedPair();
    expect((pair?.localType, pair?.remoteType), ('host', 'srflx'));
  }, timeout: Timeout.none);

  test(
      "the selected pair carries the remote candidate's address, by "
      '`address` or `ip`, and none where neither is reported', () async {
    Future<String?> remoteAddressOf(Map<String, Object> remote) async {
      final (peer, _) = await peerOver(_FakeConnection()
        ..stats = () async => [
              report('p', 'candidate-pair', {
                'state': 'succeeded',
                'selected': true,
                'localCandidateId': 'l',
                'remoteCandidateId': 'r',
              }),
              report('l', 'local-candidate',
                  {'candidateType': 'host', 'address': '192.168.1.2'}),
              report('r', 'remote-candidate',
                  {'candidateType': 'host', ...remote}),
            ]);
      return (await peer.selectedPair())!.remoteAddress;
    }

    expect(await remoteAddressOf({'address': '192.168.1.7'}), '192.168.1.7');
    expect(await remoteAddressOf({'ip': 'fe80::7'}), 'fe80::7');
    expect(await remoteAddressOf({}), isNull);
  }, timeout: Timeout.none);

  test(
      'an answer the platform rejects is a FormatException keeping its text',
      () async {
    final (peer, _) = await peerOver(_FakeConnection()
      ..remoteDescription = () => Future.error(
          'Unable to RTCPeerConnection::setRemoteDescription: bad answer'));

    await expectLater(
        peer.applyAnswer('v=0\r\n'),
        throwsA(isA<FormatException>().having((e) => e.message, 'message',
            contains('setRemoteDescription: bad answer'))));
  }, timeout: Timeout.none);

  test('a platform failure to make the connection is a StateError keeping '
      'its text', () async {
    final engine = FlutterWebRtcEngine.over(
        (_) => Future.error('Unable to createPeerConnection: no factory'));

    await expectLater(
        engine.createPeer(stunUrls: const []),
        throwsA(isA<StateError>().having(
            (e) => e.message, 'message', contains('no factory'))));
  }, timeout: Timeout.none);

  test('a getStats failure is no selected pair, and raises nothing',
      () async {
    final (peer, _) = await peerOver(_FakeConnection()
      ..stats = () => Future.error(
          'Unable to RTCPeerConnection::getStats: no such connection'));

    expect(await peer.selectedPair(), isNull);
  }, timeout: Timeout.none);

  test(
      'close releases the channels and disposes the connection, which closes '
      'it; it is not closed apart', () async {
    final channel = _FakeDataChannel();
    final (peer, connection) =
        await peerOver(_FakeConnection()..channel = () async => channel);
    final own = peer.openChannel('gna');
    await connection.channelMade.future;

    await peer.close();
    await own.closed;
    expect(connection.disposes, 1);
    expect(connection.closes, 0);
    expect(channel.listened, isFalse,
        reason: 'the channel\'s subscriptions are cancelled');
  }, timeout: Timeout.none);

  test(
      'a channel whose making failed: the offer fails, and closing it and '
      'the peer raises nothing and disposes the connection', () async {
    final (peer, connection) = await peerOver(_FakeConnection()
      ..channel = () => Future.error(
          'Unable to RTCPeerConnection::createDataChannel: refused'));
    final own = peer.openChannel('gna');

    await expectLater(
        peer.createOfferAndGather(limit: const Duration(seconds: 4)),
        throwsA(isA<StateError>().having((e) => e.message, 'message',
            'Unable to RTCPeerConnection::createDataChannel: refused')));
    own.close();
    await own.closed;
    await peer.close();
    expect(connection.disposes, 1);
  }, timeout: Timeout.none);

  test(
      'the offer asks for the data channel alone, not for audio or video, '
      'so the card holds the candidates of one m-line', () async {
    final (peer, connection) = await peerOver(_FakeConnection()
      ..channel = (() async => _FakeDataChannel())
      ..gathering = RTCIceGatheringState.RTCIceGatheringStateComplete);
    peer.openChannel('gna');

    await peer.createOfferAndGather(limit: const Duration(seconds: 4));
    expect(connection.offerConstraints, dataOnly);
    expect(connection.offerConstraints?['mandatory'],
        {'OfferToReceiveAudio': false, 'OfferToReceiveVideo': false});
    await peer.close();
  }, timeout: Timeout.none);

  test('a failing dispose still completes the close', () async {
    final (peer, connection) = await peerOver(_FakeConnection()
      ..onDispose = () => Future.error('Unable to dispose'));

    await peer.close();
    expect(connection.disposes, 1);
  }, timeout: Timeout.none);
}

class _FakeConnection extends Fake implements RTCPeerConnection {
  Future<List<StatsReport>> Function() stats = () async => [];
  Future<RTCDataChannel> Function() channel =
      () => Future.error('no channel in this test');
  Future<void> Function() onDispose = () async {};
  Future<void> Function() remoteDescription = () async {};
  RTCIceGatheringState? gathering;

  /// The constraints [createOffer] was called with.
  Map<String, dynamic>? offerConstraints;

  final Completer<void> channelMade = Completer();
  int disposes = 0;
  int closes = 0;

  @override
  Function(RTCDataChannel channel)? onDataChannel;
  @override
  Function(RTCIceCandidate candidate)? onIceCandidate;
  @override
  Function(RTCIceGatheringState state)? onIceGatheringState;
  @override
  Function(RTCPeerConnectionState state)? onConnectionState;

  @override
  Future<List<StatsReport>> getStats([MediaStreamTrack? track]) => stats();

  @override
  Future<RTCDataChannel> createDataChannel(
      String label, RTCDataChannelInit dataChannelDict) {
    final made = channel();
    made.then((_) => channelMade.complete(), onError: (Object _) {});
    return made;
  }

  @override
  Future<void> setRemoteDescription(RTCSessionDescription description) =>
      remoteDescription();

  @override
  Future<RTCSessionDescription> createOffer(
      [Map<String, dynamic>? constraints]) async {
    offerConstraints = constraints;
    return RTCSessionDescription('v=0\r\n', 'offer');
  }

  @override
  Future<void> setLocalDescription(RTCSessionDescription description) async {}

  @override
  Future<RTCSessionDescription?> getLocalDescription() async =>
      RTCSessionDescription('v=0\r\n', 'offer');

  @override
  RTCIceGatheringState? get iceGatheringState => gathering;

  @override
  Future<void> dispose() {
    disposes++;
    return onDispose();
  }

  @override
  Future<void> close() async => closes++;
}

class _FakeDataChannel extends Fake implements RTCDataChannel {
  final StreamController<RTCDataChannelMessage> _messages =
      StreamController.broadcast(sync: true);
  final StreamController<RTCDataChannelState> _states =
      StreamController.broadcast(sync: true);

  /// Whether anything still listens to the channel.
  bool get listened => _messages.hasListener || _states.hasListener;

  @override
  Stream<RTCDataChannelMessage> get messageStream => _messages.stream;

  @override
  Stream<RTCDataChannelState> get stateChangeStream => _states.stream;

  @override
  RTCDataChannelState? get state =>
      RTCDataChannelState.RTCDataChannelConnecting;
}
