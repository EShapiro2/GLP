/// An agent started from a compiled program its host gives it (IGLP,
/// Implementation Notes, "Boot": "A host may give an agent, at its start, the
/// compiled program it runs in place of the program's source: a module value,
/// which the loader verifies as it verifies a module the agent adopts, and
/// whose certificate's key the host accepts; the agent runs it and compiles
/// nothing"): a new agent at its first start, given the program its host
/// compiled under the host's key ([StoredProgram.compile]); and the same agent
/// at a restart, given the program its store keeps (Persistence, "A restart
/// resumes from the state the store holds").
@Timeout.none
library;

import 'dart:convert';
import 'dart:io';
import 'dart:typed_data';

import 'package:test/test.dart';
import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/glp_network.dart' show Application, PubKey;
import 'package:glp_runtime/multiagent/identity.dart' show PersonIdentity;
import 'package:glp_runtime/multiagent/stored_program.dart';
import 'package:glp_runtime/multiagent/simulation_network.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:glp_runtime/wire/artefact.dart' show Artefact;

/// An agent that renders to its person itself: it calls send_to_user/1, an
/// OS-privileged predicate, and its compilation is refused a certificate.
const String _privileged = r'''
exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetMsg(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(_, Out?), ch(_, [])) :- Out = [], send_to_user([hello]).
''';

/// The agent tells its person `went` when its person says `go`, on the
/// person channel.
const String _echo = r'''
exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetMsg(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(In, Out?), ch(_, [])) :- echo(In?, Out).

procedure echo(Stream(Constant)?, Stream(Constant)).
echo([go | In], [went | Out?]) :- echo(In?, Out).
echo([], []).
''';

/// The program of [_echo] that also renders to its person itself, as the
/// program of an app does.
final String _own = _echo.replaceFirst(
    ':- echo(In?, Out).', ':- echo(In?, Out), send_to_user([hello]).');

/// The bytes [program] of a compiled program with the module's name changed, in
/// the header of its artefact.
Uint8List _broken(Uint8List program) {
  int find(List<int> what, List<int> within) {
    var at = 0;
    while (!what.indexed.every((e) => within[at + e.$1] == e.$2)) {
      at++;
    }
    return at;
  }

  final module = StoredProgram.fromBytes(program).module!;
  final artefact = (module.artefact as Artefact).toBytes();
  final broken = Uint8List.fromList(program);
  broken[find(artefact, program) + find(utf8.encode(module.name), artefact)] ^=
      1;
  return broken;
}

void main() {
  late String root;
  late Directory dir;
  late String echo;
  final out = <String, List<String>>{};

  setUpAll(() {
    dir = Directory('../programs/tests').createTempSync('glp_agent_compiled_');
    echo = '${dir.path}/echo.glp';
    File(echo).writeAsStringSync(_echo);
    File('${dir.path}/privileged.glp').writeAsStringSync(_privileged);
    File('${dir.path}/own_app/self.glp')
      ..createSync(recursive: true)
      ..writeAsStringSync(_own);
    File('${dir.path}/own_app/data.txt').writeAsStringSync('data');
    File('${dir.path}/gone.glp')
        .writeAsStringSync(_echo.replaceAll('went', 'gone'));
    root = File('../programs/self.glp').absolute.path;
  });
  tearDownAll(() => dir.deleteSync(recursive: true));
  setUp(out.clear);

  AgentRuntime host(String id, String program, AgentStateStore store,
      ({PubKey pub, Uint8List priv}) kp,
      {StoredProgram? compiled, bool own = false, Application? installed}) {
    final agent = AgentRuntime(
      agentId: id,
      program: program,
      rootSelfGlpPath: root,
      keyPair: kp,
      stateStore: store,
      compiled: compiled,
      compiledIsHostsOwn: own,
      installedApp: installed,
    );
    agent.onOutput = out.putIfAbsent(id, () => []).add;
    agent.onSendMadMessage = (to, payload) async {};
    return agent;
  }

  test('the same agent restarted is given the program its store keeps, '
      'resumes from its saved state and compiles nothing', () async {
    final kp = generateKeyPair();
    final store = MemoryAgentStateStore();
    final a1 = host('a', echo, store, kp);
    await a1.initialize();
    await a1.injectUserInput(ConstTerm('go'));
    expect(await a1.save(), isTrue);
    a1.dispose();
    final from = out['a']!.length;

    final kept = StoredProgram.fromBytes((await store.loadProgram())!);
    final a2 = host('a', '${dir.path}/no_such_source.glp', store, kp,
        compiled: kept);
    await a2.initialize();
    final after = out['a']!.sublist(from).join('\n');
    expect(after, contains('Restored the agent\'s saved state'));
    expect(a2.updateRefusal, isNull);
    a2.dispose();
  });

  test('a new agent given the program its host compiled under the host\'s '
      'key runs it at its first start and compiles nothing', () async {
    final host_ = PersonIdentity.generate();
    final given = StoredProgram.compile(echo,
        rootSelfGlpPath: root, host: host_);
    expect((given.module!.artefact as dynamic).certificate.compilerKey,
        host_.pub, reason: 'the certificate is under the host\'s key');
    // Through the bytes the host keeps on disc, and with no source.
    final bytes = given.toBytes();
    final a = host('a', '${dir.path}/no_such_source.glp',
        MemoryAgentStateStore(), generateKeyPair(),
        compiled: StoredProgram.fromBytes(bytes));
    await a.initialize();
    await a.injectUserInput(ConstTerm('go'));
    expect(out['a']!.join('\n'), contains('< went'));
    a.dispose();
  });

  test('self_app/2: R is the app the host names at this start, never the app '
      'saved with a compiled program, at a first start and at a restart',
      () async {
    // IGLP a19eb54, madglp-spec.tex, Seam Predicates: "self_app assigns R
    // app(D, N, V) for the app whose program the agent runs, which is the app
    // the layer attests to the agent's peers, and I the same for the app
    // installed on the device, the two differing after an update the runtime
    // refused"; at a restart under the new version R is I, the app the host
    // names at this start, and nothing saved is read for it (GLP T20,
    // 2026-12-10 12:46 UTC).  Until then R was the app saved with the program
    // the host gave, none where it was saved with none (EShapiro2/GLP#238).
    Application app(int v) =>
        Application(developer: 'TEAM', name: 'app.grassroots', version: v);
    final kp = generateKeyPair();
    final store = MemoryAgentStateStore();
    // A first start, given a program compiled with no app.
    final given = StoredProgram.compile(echo,
        rootSelfGlpPath: root, host: PersonIdentity.generate());
    expect(given.app, isNull);
    final a1 = host('a', '${dir.path}/no_such_source.glp', store, kp,
        compiled: StoredProgram.fromBytes(given.toBytes()),
        installed: app(7));
    await a1.initialize();
    expect(a1.runningApp, app(7));
    expect(a1.runtime!.selfApps!.installed, app(7));
    expect(await a1.save(), isTrue);
    a1.dispose();

    // A restart under the same program, given the program its store keeps,
    // saved with app 7, while the host names app 8.
    final kept = StoredProgram.fromBytes((await store.loadProgram())!);
    final a2 = host('a', '${dir.path}/no_such_source.glp', store, kp,
        compiled: kept, installed: app(8));
    await a2.initialize();
    expect(a2.updateRefusal, isNull);
    expect(a2.runningApp, app(8));
    a2.dispose();
  });

  test('four agents of four keys are given the same bytes', () async {
    final bytes =
        StoredProgram.compile(echo, rootSelfGlpPath: root,
                host: PersonIdentity.generate())
            .toBytes();
    for (final id in ['p1', 'p2', 'p3', 'p4']) {
      final a = host(id, '${dir.path}/no_such_source.glp',
          MemoryAgentStateStore(), generateKeyPair(),
          compiled: StoredProgram.fromBytes(bytes));
      await a.initialize();
      await a.injectUserInput(ConstTerm('go'));
      expect(out[id]!.join('\n'), contains('< went'));
      a.dispose();
    }
  });

  test('an agent given a directory program its host compiled starts it',
      () async {
    final bytes = StoredProgram.compile('../programs/apps/gkk',
            rootSelfGlpPath: root, host: PersonIdentity.generate())
        .toBytes();
    final a = host('a', '${dir.path}/no_such_source', MemoryAgentStateStore(),
        generateKeyPair(),
        compiled: StoredProgram.fromBytes(bytes));
    await a.initialize();
    expect(out['a']!.join('\n'), contains('[GOAL] Started agent'));
    a.dispose();
  });

  test('a compiled program whose code is not its module\'s is not run',
      () async {
    final given = StoredProgram.compile(echo,
        rootSelfGlpPath: root, host: PersonIdentity.generate());
    // The module of the echo program, with the code of another program.
    final other = StoredProgram.compile('${dir.path}/gone.glp',
        rootSelfGlpPath: root, host: PersonIdentity.generate());
    final a = host('a', '${dir.path}/no_such_source.glp',
        MemoryAgentStateStore(), generateKeyPair(),
        compiled: StoredProgram.compiled(other.code, given.module));
    await expectLater(a.initialize(), throwsArgumentError);
    a.dispose();
  });

  test('a program refused a certificate cannot be compiled to be given', () {
    expect(
        () => StoredProgram.compile('${dir.path}/privileged.glp',
            rootSelfGlpPath: root, host: PersonIdentity.generate()),
        throwsA(isA<StateError>().having((e) => e.message, 'message',
            contains('cannot be given compiled'))));
  });

  group('the host\'s own program, which calls an OS-privileged predicate and '
      'so has no certificate', () {
    late Uint8List bytes;
    setUpAll(() => bytes = StoredProgram.compile('${dir.path}/own_app',
            rootSelfGlpPath: root,
            host: PersonIdentity.generate(),
            hostsOwn: true)
        .toBytes());

    test('is run at a first start and at a restart, and nothing is compiled',
        () async {
      final kp = generateKeyPair();
      final store = MemoryAgentStateStore();
      final a1 = host('a', '${dir.path}/no_such_source.glp', store, kp,
          compiled: StoredProgram.fromBytes(bytes), own: true);
      await a1.initialize();
      await a1.injectUserInput(ConstTerm('go'));
      expect(out['a']!.join('\n'), contains('< went'));
      expect(await a1.save(), isTrue);
      a1.dispose();
      // The store keeps the program as it was given, the files of its
      // directory with it, though that directory is not on this device.
      final given = StoredProgram.fromBytes(bytes);
      final kept = StoredProgram.fromBytes((await store.loadProgram())!);
      expect(kept.identity, given.identity);
      expect(kept.files.keys, unorderedEquals(['self.glp', 'data.txt']));
      final from = out['a']!.length;
      final a2 = host('a', '${dir.path}/no_such_source.glp', store, kp,
          compiled: StoredProgram.fromBytes(bytes), own: true);
      await a2.initialize();
      expect(out['a']!.sublist(from).join('\n'),
          contains('Restored the agent\'s saved state'));
      expect(a2.updateRefusal, isNull);
      a2.dispose();
    });

    group('at a restart, by the bytes the store keeps', () {
      final checked = contains('was checked before the store took it');
      final log = <String>[];
      late AgentStateStore store;
      late ({PubKey pub, Uint8List priv}) kp;
      setUp(() async {
        log.clear();
        kp = generateKeyPair();
        store = MemoryAgentStateStore();
        final a1 = host('a', '${dir.path}/no_such_source.glp', store, kp,
            compiled: StoredProgram.fromBytes(bytes), own: true)
          ..onLog = (_, line) => log.add(line);
        await a1.initialize();
        expect(log.join('\n'), isNot(checked));
        expect(await a1.save(), isTrue);
        a1.dispose();
        log.clear();
      });
      AgentRuntime again(Uint8List program, {bool own = true}) =>
          host('a', '${dir.path}/no_such_source.glp', store, kp,
              compiled: StoredProgram.fromBytes(program), own: own)
            ..onLog = (_, line) => log.add(line);

      test('the same bytes are not checked again', () async {
        final a2 = again(bytes);
        await a2.initialize();
        expect(log.join('\n'), checked);
        expect(a2.firstStart, isFalse);
        expect(out['a']!.join('\n'),
            contains('Restored the agent\'s saved state'));
        a2.dispose();
      });

      test('they are refused where the host no longer says that the program '
          'is its own', () async {
        final a2 = again(bytes, own: false);
        await expectLater(
            a2.initialize(),
            throwsA(isA<ArgumentError>().having((e) => '${e.message}',
                'message', contains('it carries no certificate'))));
        a2.dispose();
      });

      test('other bytes are checked, and refused where the body is not the one '
          'its identity names', () async {
        final a2 = again(_broken(bytes));
        await expectLater(
            a2.initialize(),
            throwsA(isA<ArgumentError>().having((e) => '${e.message}',
                'message', contains('does not hash to the compiled identity'))));
        expect(log.join('\n'), isNot(checked));
        a2.dispose();
      });

      test('the program is checked where the store\'s is damaged', () async {
        await store.saveProgram(_broken(bytes));
        final a2 = again(bytes);
        await a2.initialize();
        expect(log.join('\n'), isNot(checked));
        a2.dispose();
      });
    });

    test('is refused where the host does not say that it is its own',
        () async {
      final a = host('a', '${dir.path}/no_such_source.glp',
          MemoryAgentStateStore(), generateKeyPair(),
          compiled: StoredProgram.fromBytes(bytes));
      await expectLater(
          a.initialize(),
          throwsA(isA<ArgumentError>().having((e) => '${e.message}', 'message',
              contains('it carries no certificate'))));
      a.dispose();
    });

    test('is refused where its body is not the one its identity names',
        () async {
      final a = host('a', '${dir.path}/no_such_source.glp',
          MemoryAgentStateStore(), generateKeyPair(),
          compiled: StoredProgram.fromBytes(_broken(bytes)), own: true);
      await expectLater(
          a.initialize(),
          throwsA(isA<ArgumentError>().having((e) => '${e.message}', 'message',
              contains('does not hash to the compiled identity'))));
      a.dispose();
    });
  });
}
