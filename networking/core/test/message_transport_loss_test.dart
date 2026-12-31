import 'dart:async';
import 'dart:typed_data';

import 'package:test/test.dart';

import 'package:grassroots_networking_core/src/models/packet.dart';
import 'package:grassroots_networking_core/src/protocol/fragment_handler.dart';
import 'package:grassroots_networking_core/src/protocol/message_transport.dart';

/// Spec §Message Transport / §Networking Assumptions (Unordered delivery):
/// "No order is kept or promised across messages; a lost fragment delays
/// only its own message." This drives the sender with two concurrent large
/// messages to one peer and loses a fragment of the first.
///
/// ONE fragment of A is lost — index 0, dropped until the clean message has
/// completed — and the assertion is that B completes anyway. There is no
/// clock in it: A cannot finish, because the fragment it is missing is never
/// acknowledged until after the assertion, and B either completes or the test
/// times out. An earlier version healed A after three attempts and asserted
/// that B won the resulting race; under load A sometimes won, and a test that
/// fails once in nine is worse than no test.
///
/// Losing one fragment rather than all of them is deliberate, and it is what
/// the specification says: "a LOST FRAGMENT delays only its own message". A
/// message whose every fragment is stalled is a different claim, and a weaker
/// one holds for it — see the note on window occupancy below.
void main() {
  final peer = 'aa' * 32;
  const maxChunk = 100;

  test('a lost fragment does not delay another message to the same peer',
      () async {
    // A fake carrier: it "receives" every fragment sent and acks it — except
    // fragment [lossyIndex] of [lossyMessageId], which is dropped until
    // [healed], so that message can never complete while the other flows.
    late MessageTransportSender sender;
    String? lossyMessageId;
    const lossyIndex = 0;
    var healed = false;
    final dropCounts = <String, int>{};

    // Deliver an ack back to the sender for a fragment that "arrived".
    void ackFragment(String messageId, int index) {
      // Hop off the send stack so the sender's in-flight bookkeeping for
      // this fragment is in place before its ack lands.
      Timer(const Duration(milliseconds: 5), () {
        sender.handleFragmentAck(peer, messageId, index);
      });
    }

    sender = MessageTransportSender(
      maxChunk: maxChunk,
      windowPerPeer: 4,
      initialBackoff: const Duration(milliseconds: 20),
      maxBackoff: const Duration(milliseconds: 40),
      // Generous: A is retransmitted for as long as B takes, and how long
      // that is depends on the machine. Exhausting the attempt limit is a
      // different behaviour and not what this test is about.
      maxAttempts: 100000,
      sendPacket: (peerHex, packet) async {
        expect(peerHex, peer);
        final fragment = FragmentHandler.decodeFragment(packet.payload);
        final id = fragment.messageId;
        if (id == lossyMessageId && fragment.index == lossyIndex && !healed) {
          dropCounts.update('$id:${fragment.index}', (n) => n + 1,
              ifAbsent: () => 1);
          return true; // "sent", but lost
        }
        ackFragment(id, fragment.index);
        return true;
      },
    );
    addTearDown(sender.dispose);

    // Two ~2 KB messages: ~21 fragments each at 100-byte chunks. Both are
    // larger than the 4-fragment per-peer window, so the window is contended
    // and round-robin across the two messages is what lets B through.
    //
    // The lost fragment holds one of the four slots for the whole test, and
    // B completes on the other three. That is the bound worth knowing: the
    // window is released on acknowledgment, so an unacknowledged fragment
    // occupies its slot, and a message with EVERY fragment stalled would take
    // the whole window and starve the other. What keeps that from mattering
    // in the layer is the attempt limit — 3 in the coordinator — which fails
    // such a message and releases its slots, not the round-robin.
    Uint8List body(int seed) =>
        Uint8List.fromList(List.generate(2000, (i) => (i * seed) % 256));

    const idA = '00000000-0000-4000-8000-00000000000a'; // stalled
    const idB = '00000000-0000-4000-8000-00000000000b'; // clean
    lossyMessageId = idA;

    var aCompleted = false;
    final aDone = Completer<void>();
    final bDone = Completer<void>();

    unawaited(sender.sendMessage(peer, idA, body(3)).then((ok) {
      expect(ok, isTrue, reason: 'message A must still eventually complete');
      aCompleted = true;
      aDone.complete();
    }));
    unawaited(sender.sendMessage(peer, idB, body(5)).then((ok) {
      expect(ok, isTrue);
      bDone.complete();
    }));

    // B runs to completion while A's fragment is still being dropped. If a
    // lost fragment could delay a message it does not belong to, this would
    // never complete, and the suite's watchdog would end it — that is the
    // whole assertion, and it has no clock in it.
    await bDone.future;

    // A cannot have completed: the fragment it is missing has never been
    // acknowledged. Asserted before healing, so it is a fact and not a race.
    expect(aCompleted, isFalse);
    expect(dropCounts.keys, ['$idA:$lossyIndex'],
        reason: 'exactly one fragment was lost, and it was A\'s');
    expect(dropCounts.values.single, greaterThan(1),
        reason: 'the lost fragment must actually have been retransmitted');

    // Heal the carrier: A now completes, which is the other half of "delays
    // only its own message" — delayed, not failed.
    healed = true;
    await aDone.future;
    expect(aCompleted, isTrue);
  }, timeout: Timeout.none);

  test(
      'a message settles once every fragment is acknowledged, and not '
      'before: there is no whole-message acknowledgment (GNA, 2026-11-08)',
      () async {
    const id = '00000000-0000-4000-8000-00000000000c';
    const last = 4; // 500 bytes in fragments of 100
    late MessageTransportSender sender;
    final lastSent = Completer<void>();
    sender = MessageTransportSender(
      maxChunk: maxChunk,
      windowPerPeer: 4,
      initialBackoff: const Duration(seconds: 30), // never fires in the test
      // The receiver acknowledges every fragment but the last, which waits
      // for its save.
      sendPacket: (peerHex, packet) async {
        final index = FragmentHandler.decodeFragment(packet.payload).index;
        if (index == last) {
          lastSent.complete();
        } else {
          Timer.run(() => sender.handleFragmentAck(peer, id, index));
        }
        return true;
      },
    );
    addTearDown(sender.dispose);

    var settled = false;
    final done = sender
        .sendMessage(peer, id, Uint8List.fromList(List.filled(500, 1)))
        .then((ok) {
      settled = true;
      return ok;
    });
    // The last fragment goes out only once acknowledgments of the others have
    // freed the window.
    await lastSent.future;
    expect(settled, isFalse);
    expect(sender.hasOutstanding(peer), isTrue,
        reason: 'a fragment is unacknowledged, so the message is not settled');

    sender.handleFragmentAck(peer, id, last);
    expect(await done, isTrue);
    expect(sender.hasOutstanding(peer), isFalse);
  }, timeout: Timeout.none);

  test(
      'an acknowledgment of a fragment not yet sent, stale from an earlier '
      'attempt at the message, marks nothing done: the fragment is still '
      'sent, and the message settles only on its own acknowledgment',
      () async {
    const id = '00000000-0000-4000-8000-00000000000e';
    late MessageTransportSender sender;
    final sent = <int>[];
    final lastSent = Completer<void>();
    sender = MessageTransportSender(
      maxChunk: maxChunk,
      windowPerPeer: 1, // one fragment in flight: the others wait unsent
      initialBackoff: const Duration(seconds: 30), // never fires in the test
      sendPacket: (peerHex, packet) async {
        final index = FragmentHandler.decodeFragment(packet.payload).index;
        sent.add(index);
        if (index == 2) {
          lastSent.complete();
        } else {
          Timer.run(() => sender.handleFragmentAck(peer, id, index));
        }
        return true;
      },
    );
    addTearDown(sender.dispose);

    var settled = false;
    final done = sender
        .sendMessage(peer, id, Uint8List.fromList(List.filled(300, 1)))
        .then((ok) {
      settled = true;
      return ok;
    });
    // Fragment 0 is in flight, 1 and 2 unsent: an acknowledgment of 2 from
    // an earlier attempt arrives.
    expect(sent, [0]);
    sender.handleFragmentAck(peer, id, 2);

    await lastSent.future;
    expect(sent, [0, 1, 2], reason: 'fragment 2 is sent all the same');
    expect(settled, isFalse);
    expect(sender.hasOutstanding(peer), isTrue);

    sender.handleFragmentAck(peer, id, 2);
    expect(await done, isTrue);
  }, timeout: Timeout.none);

  test(
      'an attestation goes through while the messages sent before it hold the '
      'whole window: the peer takes none of them before it has the '
      'attestation', () async {
    const idMessage = '00000000-0000-4000-8000-00000000000f';
    const idAttestation = '00000000-0000-4000-8000-000000000010';
    late MessageTransportSender sender;
    final attested = <int>{};
    final inFlight = <String>{};
    var mostInFlight = 0;
    const attestationFragments = 6; // 600 bytes in fragments of 100
    sender = MessageTransportSender(
      maxChunk: maxChunk,
      windowPerPeer: 4,
      initialBackoff: const Duration(seconds: 30), // never fires in the test
      sendPacket: (peerHex, packet) async {
        final fragment =
            FragmentHandler.decodeFragment(packet.payload, type: packet.type);
        if (packet.type == PacketType.attestationFragment) {
          inFlight.add('a${fragment.index}');
        } else if (attested.length < attestationFragments) {
          return true; // dropped by the peer, unacknowledged
        }
        mostInFlight =
            inFlight.length > mostInFlight ? inFlight.length : mostInFlight;
        Timer.run(() {
          if (packet.type == PacketType.attestationFragment) {
            inFlight.remove('a${fragment.index}');
            attested.add(fragment.index);
          }
          sender.handleFragmentAck(peer, fragment.messageId, fragment.index);
        });
        return true;
      },
    );
    addTearDown(sender.dispose);

    final message = sender.sendMessage(
        peer, idMessage, Uint8List.fromList(List.filled(1000, 1)));
    final attestation = sender.sendMessage(
        peer, idAttestation, Uint8List.fromList(List.filled(600, 2)),
        fragmentType: PacketType.attestationFragment);

    // No retransmission can save it: were it to wait for a slot, neither
    // would complete, and the suite's watchdog would end the test.
    expect(attested, isEmpty);
    expect(inFlight, isNotEmpty,
        reason: 'the attestation is on its way at once');
    expect(await attestation, isTrue);
    expect(mostInFlight, 4, reason: 'the window bounds it as any message');
    expect(await message, isTrue,
        reason: 'the message it went ahead of is sent anew after it');
  }, timeout: Timeout.none);

  test('abandonPeer fails outstanding messages so fair delivery re-queues',
      () async {
    late MessageTransportSender sender;
    sender = MessageTransportSender(
      maxChunk: maxChunk,
      initialBackoff: const Duration(seconds: 30),
      sendPacket: (peerHex, packet) async => true,
    );
    addTearDown(sender.dispose);
    const id = '00000000-0000-4000-8000-00000000000d';
    final done =
        sender.sendMessage(peer, id, Uint8List.fromList(List.filled(500, 1)));
    sender.abandonPeer(peer);
    expect(await done, isFalse);
  }, timeout: Timeout.none);

  group('backoff schedule', () {
    // The exponential backoff used to be `initialBackoff * (1 << (attempts -
    // 1))`. At attempts 63 the shift is large enough that the Duration
    // multiplication wraps to ZERO, so every retransmit timer fired
    // immediately: a hot loop flooding the carrier, and invisible as anything
    // but a spinning CPU. The attempt limits in use (3 in the coordinator, 8
    // by default) never reached it, so raising either would have found it.
    final sender = MessageTransportSender(
      maxChunk: maxChunk,
      initialBackoff: const Duration(milliseconds: 20),
      maxBackoff: const Duration(milliseconds: 40),
      sendPacket: (peerHex, packet) async => true,
    );

    test('doubles from the initial delay and clamps at the maximum', () {
      expect(sender.backoffForAttempt(1), const Duration(milliseconds: 20));
      expect(sender.backoffForAttempt(2), const Duration(milliseconds: 40));
      expect(sender.backoffForAttempt(3), const Duration(milliseconds: 40));
    });

    test('never collapses to zero, at any attempt count', () {
      for (final attempts in [1, 2, 3, 10, 62, 63, 64, 65, 100, 100000]) {
        final delay = sender.backoffForAttempt(attempts);
        expect(delay, greaterThan(Duration.zero),
            reason: 'attempt $attempts backed off by nothing at all');
        expect(delay, lessThanOrEqualTo(const Duration(milliseconds: 40)),
            reason: 'attempt $attempts exceeded maxBackoff');
      }
    });
  });
}
