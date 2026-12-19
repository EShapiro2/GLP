@TestOn('browser')
library;

import 'dart:js_interop';
import 'dart:math';
import 'dart:typed_data';

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/web/web_files.dart';
import 'package:glp_multiagent/web/web_network.dart';

@JS('eval')
external JSAny? _eval(JSString code);

/// The database finishes no write begun as the page goes: a reload, or a tab
/// closed, ends the page in the task that announced it (`pagehide`,
/// `visibilitychange`), and every write the page asked of the browser's
/// database then is lost (Task 10h; device run 6, R2, 2026-12-19).  Modelled
/// by aborting each database write as it is begun.
void _writesToTheDatabaseLost() => _eval('''
  window.__t10hPut = IDBObjectStore.prototype.put;
  IDBObjectStore.prototype.put = function (v, k) {
    const r = window.__t10hPut.call(this, v, k);
    this.transaction.abort();
    return r;
  };'''
    .toJS);

void _writesToTheDatabaseKept() => _eval('''
  if (window.__t10hPut) IDBObjectStore.prototype.put = window.__t10hPut;'''
    .toJS);

/// The browser's storage refuses the agent's state, as when it is full.
void _storageRefusesTheState() => _eval('''
  window.__t10hSet = Storage.prototype.setItem;
  Storage.prototype.setItem = function (k, v) {
    if (k.endsWith('.state')) throw new DOMException('full', 'QuotaExceededError');
    return window.__t10hSet.call(this, k, v);
  };'''
    .toJS);

void _storageTakesTheState() => _eval('''
  if (window.__t10hSet) Storage.prototype.setItem = window.__t10hSet;'''
    .toJS);

/// The page's memory goes with the page: the files laid out in it are gone at
/// the next start.
void _pageGone() {
  final d = memoryFiles.directory('/state');
  if (d.existsSync()) d.deleteSync(recursive: true);
}

/// The agent's store in a browser keeps what [WebStateStore.save] was given
/// by the time the save completes, as every store does ("Completes once the
/// state is kept; completes with an error where it is not, and then the
/// state saved before it stands", [AgentStateStore.save]): the save is made
/// when the page is hidden or left (IGLP d70ec2e, Implementation Notes,
/// "Persistence"), and the page may end in that very task.
void main() {
  final random = Random();
  setUpAll(useMemoryFiles);
  setUp(() {
    WebKept.scope = 'test${random.nextInt(1 << 30)}';
    _pageGone();
  });
  tearDown(() async {
    _writesToTheDatabaseKept();
    _storageTakesTheState();
    WebKept.clear();
    await WebStateStore.forget();
  });

  test('a state saved as the page goes is there at the next start', () async {
    final state = Uint8List.fromList(List.generate(4096, (i) => i * 7 % 256));
    final store = await WebStateStore.open();
    _writesToTheDatabaseLost();
    await store.save(state);
    // The page ends here: every write it began to the database, now or in a
    // later task, is lost (the next start only reads).
    _pageGone();
    final next = await WebStateStore.open();
    expect(await next.load(), state);
  }, timeout: Timeout.none);

  test('a state the storage refuses is not taken for kept, and the state saved before it stands', () async {
    final before = Uint8List.fromList([1, 2, 3]);
    final after = Uint8List.fromList([4, 5, 6, 7]);
    final store = await WebStateStore.open();
    await store.save(before);
    _storageRefusesTheState();
    await expectLater(store.save(after), throwsA(anything));
    _storageTakesTheState();
    _pageGone();
    final next = await WebStateStore.open();
    expect(await next.load(), before);
  }, timeout: Timeout.none);

  // Fix round 1 (review Important 1): a state kept in the database, the form
  // before Task 10h, is no state this store reads, and is never taken for
  // none: the store refuses to open, loudly, naming the remedy, `?new`.
  test('a state kept in the old form, in the database, is refused loudly, not taken for none', () async {
    await WebBlobs.put('grassroots.${WebKept.scope}.state', Uint8List.fromList([1, 2, 3]));
    await expectLater(WebStateStore.open(), throwsA(isA<StateError>()));
  }, timeout: Timeout.none);

  // The final review, M2 (2026-12-19): the page opens the agent's store
  // before its layer (main_web.dart), so that a page refused for a state kept
  // in the old form starts no layer, which would connect to its server,
  // heartbeat, and ring and answer its peers while the page says it could not
  // start.
  test('a store refused for the old form opens no network', () async {
    await WebBlobs.put('grassroots.${WebKept.scope}.state', Uint8List.fromList([1, 2, 3]));
    var opened = false;
    await expectLater(openStoreThenNetwork(() async {
      opened = true;
      return 'network';
    }), throwsA(isA<StateError>()));
    expect(opened, isFalse, reason: 'no layer is started for a refused page');
  }, timeout: Timeout.none);

  test('a store that opens is followed by the network', () async {
    final (store, net) = await openStoreThenNetwork(() async => 'network');
    expect(await store.load(), isNull);
    expect(net, 'network');
  }, timeout: Timeout.none);

  test('start over forgets the state', () async {
    final store = await WebStateStore.open();
    await store.save(Uint8List.fromList([9, 9]));
    await startOver();
    _pageGone();
    final next = await WebStateStore.open();
    expect(await next.load(), isNull);
  }, timeout: Timeout.none);
}
