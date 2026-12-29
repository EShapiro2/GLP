/// The app and a saved identity it refuses: "The app tells its person that it
/// refuses the saved identity, and on the person's yes deletes it and makes a
/// new one" (GNA 94afbef, Implementation Notes; lib/saved_identity.dart).
///
/// The platform's secure store and the app's own directory are answered on
/// their method channels, the first with a map in memory and the second with a
/// fresh temporary directory.
library;

import 'dart:convert';
import 'dart:io';

import 'package:flutter/material.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/saved_identity.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';

const _pathProvider = MethodChannel('plugins.flutter.io/path_provider');
const _secureStorage =
    MethodChannel('plugins.it_nomads.com/flutter_secure_storage');

void main() {
  TestWidgetsFlutterBinding.ensureInitialized();

  late Directory support;
  late Map<String, String> secure;

  /// The secure store's failure on each read, where the test sets one.
  PlatformException? storeFails;

  setUp(() {
    support = Directory.systemTemp.createTempSync('saved_identity_');
    secure = {};
    storeFails = null;
    final messenger =
        TestDefaultBinaryMessengerBinding.instance.defaultBinaryMessenger;
    messenger.setMockMethodCallHandler(
        _pathProvider,
        (call) async => call.method == 'getApplicationSupportDirectory'
            ? support.path
            : null);
    messenger.setMockMethodCallHandler(_secureStorage, (call) async {
      final args = call.arguments as Map;
      final key = args['key'] as String;
      switch (call.method) {
        case 'read':
          final fault = storeFails;
          if (fault != null) throw fault;
          return secure[key];
        case 'write':
          secure[key] = args['value'] as String;
        case 'delete':
          secure.remove(key);
        default:
          throw MissingPluginException(call.method);
      }
      return null;
    });
  });

  tearDown(() {
    final messenger =
        TestDefaultBinaryMessengerBinding.instance.defaultBinaryMessenger;
    messenger.setMockMethodCallHandler(_pathProvider, null);
    messenger.setMockMethodCallHandler(_secureStorage, null);
    support.deleteSync(recursive: true);
  });

  Future<bool> notAsked() async => fail('the person is asked');

  /// The states the app and the tester's build keep, with their marks.
  Future<void> saveStates() async {
    for (final name in ['person', 'person-tester']) {
      final store =
          FileAgentStateStore('${agentsDirectory(support).path}/$name.state');
      await store.save(Uint8List.fromList(utf8.encode(name)));
      await store.saveRunning(true);
    }
  }

  Map<String, dynamic> pair(List<int> public, List<int> private) =>
      {'publicKey': public, 'privateKey': private};

  final refused = {
    'text that is no JSON': 'no identity',
    'JSON that is no map': '[1, 2]',
    'a map of another entry': jsonEncode(
        {...pair(List.filled(32, 1), List.filled(64, 2)), 'nickname': 'Ann'}),
    'a map that lacks an entry': jsonEncode({'publicKey': List.filled(32, 1)}),
    'the file form': jsonEncode({'seed': '00' * 32}),
    'an entry that is no list': jsonEncode({'publicKey': 'a', 'privateKey': 'b'}),
    'a private key shorter than its seed':
        jsonEncode(pair(List.filled(32, 1), List.filled(8, 2))),
  };

  test('at the first start the app makes an identity and keeps it, and asks '
      'the person nothing', () async {
    final made = await keptIdentity('person', askNew: notAsked);
    final kept = await keptIdentity('person', askNew: notAsked);
    expect(kept.publicKey, made.publicKey);
    expect(kept.privateKey, made.privateKey);
  });

  test('a saved identity the app takes leaves the states where they are',
      () async {
    await keptIdentity('person', askNew: notAsked);
    await saveStates();
    await keptIdentity('person', askNew: notAsked);
    expect(support.listSync().map((e) => e.path),
        [agentsDirectory(support).path]);
  });

  refused.forEach((what, saved) {
    test('refused, $what: on yes the app deletes it and makes a new one, '
        'which it keeps', () async {
      secure['identity'] = saved;
      var asked = 0;
      final made = await keptIdentity('person', askNew: () async {
        asked++;
        expect(secure['identity'], saved, reason: 'deleted before the yes');
        return true;
      });
      expect(asked, 1);
      expect(secure['identity'], isNot(saved));
      final kept = await keptIdentity('person', askNew: notAsked);
      expect(kept.publicKey, made.publicKey);
    });

    test('refused, $what: on no the app changes nothing and does not start',
        () async {
      secure['identity'] = saved;
      await saveStates();
      await expectLater(keptIdentity('person', askNew: () async => false),
          throwsA(isA<SavedIdentityRefused>()));
      expect(secure, {'identity': saved});
      expect(support.listSync().map((e) => e.path),
          [agentsDirectory(support).path]);
    });
  });

  test('on yes the agent of the new identity has no state, and the states of '
      'the old are set aside whole, each time in a directory of its own',
      () async {
    for (final n in [1, 2]) {
      secure['identity'] = 'no identity';
      await saveStates();
      await keptIdentity('person', askNew: () async => true);
      final store =
          FileAgentStateStore('${agentsDirectory(support).path}/person.state');
      expect(await store.load(), isNull);
      expect(await store.loadRunning(), isFalse);
      final aside = '${agentsDirectory(support).path}-refused-$n';
      for (final name in ['person', 'person-tester']) {
        final old = FileAgentStateStore('$aside/$name.state');
        expect(utf8.decode((await old.load())!), name);
        expect(await old.loadRunning(), isTrue);
      }
    }
  });

  test('a secure store that fails to answer has refused nothing: its failure '
      'is thrown, the person is asked nothing, and nothing changes', () async {
    await keptIdentity('person', askNew: notAsked);
    final before = {...secure};
    storeFails = PlatformException(code: 'locked');
    await expectLater(keptIdentity('person', askNew: notAsked),
        throwsA(isA<PlatformException>()));
    expect(secure, before);
  });

  test('the refusal shows nothing of what is saved', () async {
    secure['identity'] = 'private bytes';
    try {
      await keptIdentity('person', askNew: () async => false);
      fail('the app starts');
    } on SavedIdentityRefused catch (e) {
      expect('$e', 'The app refuses the saved identity, and has not started.');
    }
  });

  for (final (label, answer) in [('Yes', true), ('No', false)]) {
    testWidgets('the app tells its person that it refuses the saved identity, '
        'and the person answers $label', (tester) async {
      late BuildContext context;
      await tester.pumpWidget(MaterialApp(
          home: Builder(builder: (c) {
        context = c;
        return const SizedBox();
      })));
      final answered = askNewIdentity(context);
      await tester.pumpAndSettle();
      expect(find.textContaining('refuses the identity saved'), findsOneWidget);
      // A tap beside the question does not answer it.
      await tester.tapAt(const Offset(5, 5));
      await tester.pumpAndSettle();
      await tester.tap(find.text(label));
      await tester.pumpAndSettle();
      expect(await answered, answer);
      expect(find.byType(AlertDialog), findsNothing);
    });
  }
}
