import 'dart:async';
import 'dart:typed_data';

import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';

/// The packet a client sends its rendezvous server from its socket of the
/// other IP family than its session's: the session it belongs to, and an
/// ANNOUNCE sealed under it.
void main() {
  final hash = Uint8List.fromList(List.generate(32, (i) => i));
  final sealed = GrassrootsPacket(
      type: PacketType.secureAnnounce, payload: Uint8List.fromList([9, 8, 7]));

  test('it is one packet of its own type, and reads back', () {
    final bytes =
        OtherFamilyAnnounce(handshakeHash: hash, sealed: sealed).serialize();
    expect(bytes[0], 0x16);
    final read = OtherFamilyAnnounce.tryParse(bytes)!;
    expect(read.handshakeHash, hash);
    expect(read.sealed.type, PacketType.secureAnnounce);
    expect(read.sealed.payload, sealed.payload);
  });

  test('what is no such packet reads as none', () {
    final bytes =
        OtherFamilyAnnounce(handshakeHash: hash, sealed: sealed).serialize();
    expect(OtherFamilyAnnounce.tryParse(bytes.sublist(0, bytes.length - 1)),
        isNull);
    expect(OtherFamilyAnnounce.tryParse(sealed.serialize()), isNull);
    expect(OtherFamilyAnnounce.tryParse(Uint8List(0)), isNull);
    final short = GrassrootsPacket(
        type: PacketType.otherFamilyAnnounce, payload: hash.sublist(1));
    expect(OtherFamilyAnnounce.tryParse(short.serialize()), isNull);
  });

  group('the first announces to a server', () {
    final server = Uint8List.fromList([1, 2, 3]);

    /// Runs [body] with its timers held, each fired when the test says.
    Future<void> withTimers(
        Future<void> Function(List<_HeldTimer> timers) body) {
      final timers = <_HeldTimer>[];
      return runZoned(() => body(timers),
          zoneSpecification: ZoneSpecification(
            createTimer: (self, parent, zone, after, fire) {
              final timer = _HeldTimer(after, fire);
              timers.add(timer);
              return timer;
            },
          ));
    }

    test('are sent four times where none is answered', () async {
      await withTimers((timers) async {
        var sent = 0;
        final retries = OtherFamilyAnnounceRetries((_) async {
          sent++;
          return true;
        });
        retries.start(server);
        for (var i = 0; i < 3; i++) {
          expect(sent, i + 1);
          expect(retries.isPending(server), isTrue);
          timers[i].fireNow();
        }
        expect(sent, 4);
        expect(retries.isPending(server), isFalse);
        expect([for (final timer in timers) timer.after.inMilliseconds],
            [800, 1200, 2400]);
      });
    });

    test('end once it answers, or with the layer', () async {
      await withTimers((timers) async {
        final retries = OtherFamilyAnnounceRetries((_) async => true);
        retries.start(server);
        retries.stop(server);
        expect(retries.isPending(server), isFalse);
        expect(timers.single.isActive, isFalse);
        retries.start(server);
        retries.stopAll();
        expect(retries.isPending(server), isFalse);
        expect(timers.last.isActive, isFalse);
      });
    });

    test('end where there is none to send', () async {
      await withTimers((timers) async {
        final sending = Completer<bool>();
        final retries = OtherFamilyAnnounceRetries((_) => sending.future);
        retries.start(server);
        expect(retries.isPending(server), isTrue);
        sending.complete(false);
        await sending.future;
        await null;
        expect(retries.isPending(server), isFalse);
        expect(timers.single.isActive, isFalse);
      });
    });

    test('start afresh with a session made anew', () async {
      await withTimers((timers) async {
        final retries = OtherFamilyAnnounceRetries((_) async => true);
        retries.start(server);
        retries.start(server);
        expect(timers, hasLength(2));
        expect(timers.first.isActive, isFalse);
        expect(timers.last.isActive, isTrue);
      });
    });
  });
}

/// A timer that fires when the test says.
class _HeldTimer implements Timer {
  _HeldTimer(this.after, this._fire);

  final Duration after;
  final void Function() _fire;

  void fireNow() {
    isActive = false;
    _fire();
  }

  @override
  bool isActive = true;

  @override
  void cancel() => isActive = false;

  @override
  int get tick => 0;
}
