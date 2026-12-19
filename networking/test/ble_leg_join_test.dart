import 'package:flutter_test/flutter_test.dart';
import 'package:grassroots_networking/grassroots_networking.dart';

/// What a GATT leg dialled to a recognized presence runs: it joins the pair's
/// PAN session only while that session is live, and otherwise runs IK as a
/// first leg does (GNA Implementation Notes, "Dual-role BLE", decision 50: "A
/// leg opened to a peer with which a PAN session is live carries that
/// session"; §2.5, Heartbeat: "A peer silent for two consecutive intervals is
/// stale on that underlay"; Grassroots-Audit #271, finding 2: both legs
/// rejoined by ANNOUNCE a session eight hours old).
void main() {
  const interval = Duration(seconds: 10);
  const staleThreshold = Duration(seconds: 20); // two heartbeat intervals
  final now = DateTime(2026, 12, 18, 12);

  RecognizedLegContact contact({
    required bool held,
    required DateTime? lastSeen,
    bool fellBack = false,
  }) =>
      recognizedLegContact(
        panSessionHeld: held,
        panSessionLastSeen: lastSeen,
        joinFellBack: fellBack,
        staleThreshold: staleThreshold,
        now: now,
      );

  test(
      'a stale PAN session, held but silent for eight hours, is not joined: '
      'the new leg runs IK', () {
    expect(
      contact(held: true, lastSeen: now.subtract(const Duration(hours: 8))),
      RecognizedLegContact.ikHandshake,
    );
  }, timeout: Timeout.none);

  test(
      'a PAN session held with no authenticated traffic on record, its legs '
      'gone and its staleness clock cleared, is not joined: the new leg runs '
      'IK', () {
    expect(
      contact(held: true, lastSeen: null),
      RecognizedLegContact.ikHandshake,
    );
  }, timeout: Timeout.none);

  test(
      'a PAN session silent just past two heartbeat intervals is stale and '
      'not joined', () {
    expect(
      contact(
        held: true,
        lastSeen: now.subtract(staleThreshold + const Duration(milliseconds: 1)),
      ),
      RecognizedLegContact.ikHandshake,
    );
  }, timeout: Timeout.none);

  test(
      'a live PAN session, heard within the heartbeat interval, is joined by '
      'the new leg, which runs no handshake (decision 50)', () {
    expect(
      contact(held: true, lastSeen: now.subtract(interval ~/ 2)),
      RecognizedLegContact.joinPanSession,
    );
    expect(
      contact(held: true, lastSeen: now.subtract(staleThreshold)),
      RecognizedLegContact.joinPanSession,
    );
  }, timeout: Timeout.none);

  test(
      'with no PAN session, or after a join fell back, the leg runs IK, '
      'however recent the traffic', () {
    expect(
      contact(held: false, lastSeen: now),
      RecognizedLegContact.ikHandshake,
    );
    expect(
      contact(held: true, lastSeen: now, fellBack: true),
      RecognizedLegContact.ikHandshake,
    );
  }, timeout: Timeout.none);

  MappedLegContact mapped({required DateTime? lastSeen}) => mappedLegContact(
        panSessionLastSeen: lastSeen,
        staleThreshold: staleThreshold,
        now: now,
      );

  test(
      'a leg already the peer\'s, under a live PAN session, carries the '
      'in-session ANNOUNCE (the heartbeat)', () {
    expect(
      mapped(lastSeen: now.subtract(interval)),
      MappedLegContact.announceInSession,
    );
  }, timeout: Timeout.none);

  test(
      'a leg already the peer\'s, under a PAN session held but silent past '
      'two heartbeat intervals or with no traffic on record, runs IK rather '
      'than announce into the stale session', () {
    expect(
      mapped(lastSeen: now.subtract(const Duration(hours: 8))),
      MappedLegContact.ikHandshake,
    );
    expect(
      mapped(
        lastSeen: now.subtract(staleThreshold + const Duration(milliseconds: 1)),
      ),
      MappedLegContact.ikHandshake,
    );
    expect(mapped(lastSeen: null), MappedLegContact.ikHandshake);
  }, timeout: Timeout.none);
}
