import 'dart:async';
import 'dart:typed_data';

import 'package:test/test.dart';

import 'package:grassroots_networking_core/src/models/packet.dart';
import 'package:grassroots_networking_core/src/protocol/fragment_handler.dart';
import 'package:grassroots_networking_core/src/protocol/message_transport.dart';

/// The outcome of each transmission of a fragment, retransmissions included,
/// which the delivery scores are fed with (GNA, decision 45): acknowledged,
/// or unanswered when its retransmission is due.
void main() {
  final peer = 'cc' * 32;
  const id = '00000000-0000-4000-8000-000000000001';
  final payload = Uint8List.fromList([1, 2, 3]);

  test('a fragment lost once is told unanswered, then acknowledged, as the '
      'packet that was sent', () async {
    final sent = <GrassrootsPacket>[];
    final outcomes = <(String, GrassrootsPacket)>[];
    late MessageTransportSender sender;
    sender = MessageTransportSender(
      maxChunk: 100,
      initialBackoff: const Duration(milliseconds: 1),
      maxAttempts: 100000,
      sendPacket: (peerHex, packet) async {
        sent.add(packet);
        final fragment = FragmentHandler.decodeFragment(packet.payload);
        if (sent.length == 2) {
          Timer.run(() => sender.handleFragmentAck(
              peerHex, fragment.messageId, fragment.index));
        }
        return true;
      },
      onFragmentAcknowledged: (packet) => outcomes.add(('acked', packet)),
      onFragmentUnanswered: (packet) => outcomes.add(('unanswered', packet)),
    );
    addTearDown(sender.dispose);

    expect(await sender.sendMessage(peer, id, payload), isTrue);
    expect(outcomes.first.$1, 'unanswered');
    expect(outcomes.last.$1, 'acked');
    expect(outcomes.where((o) => o.$1 == 'acked'), hasLength(1));
    for (final (_, packet) in outcomes) {
      expect(identical(packet, sent.first), isTrue);
    }
  }, timeout: Timeout.none);

  test('every transmission of an exhausted fragment is told unanswered before '
      'the exhaustion is', () async {
    final events = <String>[];
    final sender = MessageTransportSender.gatt(
      sendPacket: (peerHex, packet) async => true,
      onAttemptsExhausted: (_) => events.add('exhausted'),
      onFragmentUnanswered: (_) => events.add('unanswered'),
    );
    addTearDown(sender.dispose);
    expect(await sender.sendMessage(peer, id, payload), isFalse);
    expect(events, ['unanswered', 'unanswered', 'unanswered', 'exhausted']);
  }, timeout: Timeout.none);

  test('an acknowledgment of nothing in flight is no outcome', () async {
    final outcomes = <GrassrootsPacket>[];
    final sent = Completer<void>();
    final sender = MessageTransportSender(
      maxChunk: 100,
      initialBackoff: const Duration(seconds: 60),
      maxBackoff: const Duration(seconds: 60),
      sendPacket: (peerHex, packet) async {
        sent.complete();
        return true;
      },
      onFragmentAcknowledged: outcomes.add,
      onFragmentUnanswered: outcomes.add,
    );
    addTearDown(sender.dispose);
    final done = sender.sendMessage(peer, id, payload);
    await sent.future;
    sender.handleFragmentAck(peer, id, 7);
    expect(outcomes, isEmpty);
    sender.handleFragmentAck(peer, id, 0);
    sender.handleFragmentAck(peer, id, 0);
    expect(await done, isTrue);
    expect(outcomes, hasLength(1));
  }, timeout: Timeout.none);
}
