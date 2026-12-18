@TestOn('browser')
library;

import 'dart:math';
import 'dart:typed_data';

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/web/web_files.dart';
import 'package:glp_multiagent/web/web_network.dart';
import 'package:grassroots_networking_core/grassroots_networking_core.dart';

/// The browser's network keeps the layer's things in the browser's storage
/// (plan 5, Task 3): the seed, the known peers and the queue, each person's
/// apart, and `?new` forgets them (Review Focus 3).  Each test runs as a
/// person of its own (`?as=`), so that the tests do not share what is kept.
void main() {
  final random = Random();
  setUp(() {
    WebKept.scope = 'test${random.nextInt(1 << 30)}';
  });
  tearDown(() async {
    WebKept.clear();
    await WebStateStore.forget();
  });

  const a = 'aa00000000000000000000000000000000000000000000000000000000000000';
  const b = 'bb00000000000000000000000000000000000000000000000000000000000000';

  OutboundQueueEntry entry(String id) => OutboundQueueEntry(
      messageId: id,
      recipientHex: b,
      payload: Uint8List.fromList([1, 2, 3]));

  test('the seed is made once and kept', () {
    final first = keptSeed();
    expect(first, hasLength(32));
    expect(keptSeed(), first);
    expect(WebKept.bytes(seedName), first);
  });

  test('two people in one browser are kept apart', () {
    final alice = keptSeed();
    WebKept.scope = '${WebKept.scope}bob';
    final bob = keptSeed();
    expect(bob, isNot(alice));
    WebKept.clear();
  });

  test('known peers survive a new store over the same WebKept', () {
    const records = {
      a: KnownPeerRecord(address: '1.2.3.4:5', webRtc: false),
      b: KnownPeerRecord(address: null, webRtc: true),
    };
    KeptKnownPeersStore().save(records);
    expect(KeptKnownPeersStore().load(), records);
  });

  test('known peers kept in the earlier form are refused, loudly', () {
    WebKept.set(knownPeersName, '{"$a": "1.2.3.4:5"}');
    expect(() => KeptKnownPeersStore().load(), throwsFormatException);
  });

  test('the queue survives a new store, and its two parts are kept apart',
      () async {
    final store = BlobOutboundQueueStore();
    await Future.wait([
      store.save(a, [entry('m1'), entry('m2')]),
      store.saveDelivered(a, []),
    ]);
    final again = BlobOutboundQueueStore();
    expect([for (final e in await again.load(a)) e.messageId], ['m1', 'm2']);
    expect(await again.loadDelivered(a), isEmpty);
  });

  test('the queue store refuses another owner\'s queue', () async {
    await BlobOutboundQueueStore().save(a, [entry('m1')]);
    await expectLater(BlobOutboundQueueStore().load(b), throwsStateError);
    await expectLater(
        BlobOutboundQueueStore().save(b, [entry('m2')]), throwsStateError);
  });

  test('?new forgets the seed, the known peers and the queue', () async {
    keptSeed();
    KeptKnownPeersStore()
        .save({a: const KnownPeerRecord(address: null, webRtc: false)});
    await BlobOutboundQueueStore().save(a, [entry('m1')]);

    // What main_web.dart does for `?new`.
    WebKept.clear();
    await WebStateStore.forget();

    expect(WebKept.bytes(seedName), isNull);
    expect(KeptKnownPeersStore().load(), isEmpty);
    expect(await BlobOutboundQueueStore().load(a), isEmpty);
  });

  // Since Task 10c (2026-12-18): `?new` on a browser profile that held
  // another person failed, "grassroots.queue holds the queue of …", since
  // main_web.dart forgot the database's queue only after the layer, opened
  // under the new seed, had loaded it.  [startOver] forgets everything kept
  // before the layer opens.
  test('?new before the layer opens lets the next person keep her queue',
      () async {
    keptSeed();
    await BlobOutboundQueueStore().save(a, [entry('m1')]);

    await startOver();

    expect(WebKept.bytes(seedName), isNull);
    expect(await BlobOutboundQueueStore().load(b), isEmpty);
    await BlobOutboundQueueStore().save(b, [entry('m2')]);
    expect([for (final e in await BlobOutboundQueueStore().load(b)) e.messageId],
        ['m2']);
  });
}
