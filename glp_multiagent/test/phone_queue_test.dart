/// The phone's store of the layer's queue (lib/phone_queue.dart): the queue of
/// the older store is moved once, and the file has it from then on.
library;

import 'dart:io';
import 'dart:typed_data';

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/phone_queue.dart';
import 'package:grassroots_networking/grassroots_networking.dart';
// ignore: depend_on_referenced_packages
import 'package:shared_preferences/shared_preferences.dart';

void main() {
  final owner = 'ab' * 32;
  late Directory dir;
  setUp(() {
    SharedPreferences.setMockInitialValues({});
    dir = Directory.systemTemp.createTempSync('queue');
  });
  tearDown(() => dir.deleteSync(recursive: true));

  OutboundQueueEntry entry(String id) => OutboundQueueEntry(
      recipientHex: 'cd' * 32, messageId: id, payload: Uint8List(3));

  test('the older queue is moved once, and the file has it from then on',
      () async {
    const old = SharedPreferencesOutboundQueueStore();
    await old.save(owner, [entry('m1'), entry('m2')]);
    final path = '${dir.path}/queue/$owner.json';
    final store = await movedQueue(path, owner);
    expect([for (final e in await store.load(owner)) e.messageId], ['m1', 'm2']);
    expect(await old.load(owner), isEmpty);
    await store.save(owner, [entry('m2')]);
    // What the older store gets after that is not read.
    await old.save(owner, [entry('m0')]);
    final again = await movedQueue(path, owner);
    expect([for (final e in await again.load(owner)) e.messageId], ['m2']);
  });
}
