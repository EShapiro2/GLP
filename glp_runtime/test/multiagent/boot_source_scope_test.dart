/// The scope a boot source is checked in.
///
/// IGLP, Implementation Notes, "The scope a boot source is checked in"
/// (8aafd09): "A boot source is loaded on top of a program already in the
/// engine, so it is checked in the scope the engine holds when it is handed
/// over: the linked program's entry points and the boot file's ancestor chain
/// of self.glp declarations, the root among them. ... A call to a procedure
/// the program does not export is refused by the check, which names the call,
/// and does not fail at run time."
///
/// Until 2026-09-18 the multi-isolate loaders handed a boot source to
/// `loadSource` under a synthetic name, which has no ancestor chain, so the
/// check saw the bare root scope and refused what the engine held.  The
/// loaders now pass the engine's scope ([GlpEngine.scope],
/// [GlpEngine.scopeFor]); these tests hold that a boot source calling what the
/// engine holds loads, and that one calling nothing that exists is still
/// refused.  Until 2026-10-04 that scope was the goal-check environment,
/// wider than the paper's: the program's whole self.glp chain and every
/// module's declarations, so a boot source calling a procedure the program
/// does not export, or naming a type no export carries, passed the check;
/// the group on programs/tests/boot_scope/ holds the refusal.
/// `declare/1` is the root self.glp's (GLP-Spec appendix-guards) and `enableMadGLP` loads nothing, so the procedure the
/// engine holds and the bare root scope does not is the loaded program's
/// export, `double/2` of programs/tests/cert_ok.  AgentRuntime co-loads no boot
/// source since 2026-10-02: it runs one program, and a module file given as
/// that program is checked in the same scope, which its two tests below hold.
@Timeout.none
library;

import 'dart:io';
import 'package:test/test.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/boot_loader.dart';
import 'package:glp_runtime/multiagent/isolate_manager.dart';

import 'boot_program.dart';

/// A boot source whose one body atom is the seam predicate `declare/1`, the
/// root self.glp's.
const _callsDeclare = '''
procedure(X) agent_init(Constant?, Stream(NetIn(X))?).
agent_init(_, _) :- declare(trust(pan, open)).
''';

/// A boot source whose one body atom is `send_to_net/1`, which no program
/// calls: it sends by the network output stream of agent/2 (TGLP modules.tex,
/// "Type-Compatible Attestation Between Agents").
const _callsSendToNet = '''
procedure(X) agent_init(Constant?, Stream(NetIn(X))?).
agent_init(_, _) :- send_to_net([]).
''';

/// A boot source calling `double/2`, the export of programs/tests/cert_ok:
/// held by an engine that has loaded that program, declared in no self.glp
/// chain of the boot source and not in the root scope.
const _callsProgram = '''
procedure(X) agent_init(Constant?, Stream(NetIn(X))?).
agent_init(_, _) :- double(1, _).
''';

/// The program [_callsProgram] calls.
const _certOk = '../programs/tests/cert_ok';

/// A boot source calling a procedure that exists nowhere.
const _callsNothing = '''
procedure(X) agent_init(Constant?, Stream(NetIn(X))?).
agent_init(_, _) :- no_such_procedure(1).
''';

/// A source calling `shared_double/2`, declared only in
/// programs/tests/module_self_procs/self.glp --- a directory's own chain.
const _callsChainProcedure = '''
procedure(X) agent_init(Constant?, Stream(NetIn(X))?).
agent_init(_, _) :- shared_double(1, _).
''';

/// The agent/2 an AgentRuntime starts its agent from, every agent's initial
/// goal (GLP-Spec maglp.tex, Definition "Multiagent GLP"; IGLP,
/// Implementation Notes, "Boot": "a deployed agent is spawned by its
/// application with the same initial goal"), calling the source's
/// agent_init/2.
const _agentClause = '''
exported procedure(X) agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetIn(X)), Stream(NetMsg(X)))?).
agent(ch(_, []), ch(N, [])) :- agent_init(alice, N?).
''';

/// A boot whose person, the boot source on the multi-isolate path, calls
/// [call] (TGLP 6ce148a, "Entry and the absence of a boot module": a boot
/// file carries its clause and the persons it names, and nothing else).
String _bootCalling(String call) => '''
procedure boot.
boot :- agent(ch(_?, _), ch(_?, _))@alice, say(alice, ch(_?, _))@alice.
exported procedure say(Constant?, Channel(Stream(Constant), Stream(Constant))?).
say(P, ch(_, [P?])) :- $call.
''';

/// The agents' program under [_bootCalling], every agent's initial goal.
const _quietAgent = '''
exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetIn(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(_, []), ch(_, [])).
''';

String get _rootSelf => File('../programs/self.glp').absolute.path;

/// [source] written as the module file [name].glp in [dir]: the one program an
/// AgentRuntime runs (TGLP, def:program).
String _moduleFile(Directory dir, String name, String source) {
  final path = '${dir.path}/$name.glp';
  File(path).writeAsStringSync(source);
  return path;
}

/// A file under a directory whose self.glp the engine's scope does not carry.
String get _chainFile =>
    File('../programs/tests/module_self_procs/worker.glp').absolute.path;

/// The program of programs/tests/boot_scope/ and its boot sources, which sit
/// outside it.
const _bootScopeProgram = '../programs/tests/boot_scope/program';
String _bootScopeBoot(String name) =>
    File('../programs/tests/boot_scope/boots/$name.glp').absolute.path;

void main() {
  group('the scope is the program\'s entry points and the boot file\'s chain',
      () {
    /// An engine holding the boot_scope program, and the boot source [name]
    /// as its boot clause leaves it, with its path.
    (GlpEngine, String, String) handOver(String name) {
      final engine = GlpEngine(rootSelfGlpPath: _rootSelf);
      engine.enableMadGLP(agentId: 'alice');
      expect(engine.loadProgram(_bootScopeProgram), isTrue);
      final path = _bootScopeBoot(name);
      return (engine, BootLoader().load(File(path).readAsStringSync()).source,
          path);
    }

    test('it holds the entry point and the types its signature carries, and '
        'nothing else of the program', () {
      final (engine, _, path) = handOver('boot_ok');
      for (final scope in [engine.scope, engine.scopeFor(path)]) {
        expect(scope.procedures.keys, contains('serve/2'));
        expect(scope.procedures.keys, isNot(contains('helper/2')));
        expect(scope.procedures.keys, isNot(contains('total/3')));
        expect(scope.types.keys, contains('Req'));
        expect(scope.types.keys, isNot(contains('Secret')));
        // The root's, from the boot file's chain.
        expect(scope.procedures.keys, contains('send_to_user/1'));
      }
    });

    test('a boot source calling the entry point and naming its type loads',
        () {
      final (engine, source, path) = handOver('boot_ok');
      expect(
          engine.loadSource(source,
              filename: 'program', scope: engine.scopeFor(path)),
          isTrue);
    });

    test('a call to a procedure the program does not export is refused by the '
        'check, naming the call', () {
      final (engine, source, path) = handOver('boot_unexported');
      expect(
        () => engine.loadSource(source,
            filename: 'program', scope: engine.scopeFor(path)),
        throwsA(predicate((e) {
          final s = e.toString();
          return s.contains('Type checking failed') &&
              s.contains('helper/2');
        }, 'the check names the call to helper/2')),
      );
      expect(engine.loadedPrograms.containsKey('program'), isFalse);
    });

    test('a type no entry point carries is undefined in it', () {
      final (engine, source, path) = handOver('boot_unexported_type');
      expect(
        () => engine.loadSource(source,
            filename: 'program', scope: engine.scopeFor(path)),
        throwsA(predicate((e) => e.toString().contains('Secret'),
            'names the undefined type Secret')),
      );
      expect(engine.loadedPrograms.containsKey('program'), isFalse);
    });

    group('the multi-isolate loader', () {
      late IsolateManager manager;
      setUp(() => manager = IsolateManager());
      tearDown(() async => manager.shutdown());

      Future<void> boot(String name) {
        final path = _bootScopeBoot(name);
        final config = BootLoader().load(File(path).readAsStringSync());
        config.programDir = _bootScopeProgram;
        config.rootSelfGlpPath = _rootSelf;
        config.bootPath = path;
        return manager.boot(config);
      }

      test('boots and runs the boot source calling the entry point', () async {
        await boot('boot_ok');
        manager.start();
        await manager.settle();
        expect(manager.faults, isEmpty);
        expect(manager.outputOf('alice'), contains('total(3)'));
      }, timeout: Timeout.none);

      test('refuses the one calling an unexported procedure before it runs',
          () async {
        await expectLater(
          boot('boot_unexported'),
          throwsA(predicate((e) {
            final s = e.toString();
            return s.contains('failed to initialize') &&
                s.contains('helper/2');
          }, 'the agent reports the refused call, so boot fails fast')),
        );
      }, timeout: Timeout.none);
    });
  });

  group('the scope a boot source is checked in (engine)', () {
    test('a source calling the loaded program loads in the engine\'s scope',
        () {
      final engine = GlpEngine(rootSelfGlpPath: _rootSelf);
      engine.enableMadGLP(agentId: 'alice');
      expect(engine.loadProgram(_certOk), isTrue);

      expect(
          engine.loadSource(_callsProgram,
              filename: 'program', scope: engine.scope),
          isTrue);
    });

    test('the same source under a synthetic name alone is what was refused',
        () {
      final engine = GlpEngine(rootSelfGlpPath: _rootSelf);
      engine.enableMadGLP(agentId: 'alice');
      expect(engine.loadProgram(_certOk), isTrue);

      expect(
        () => engine.loadSource(_callsProgram, filename: 'program'),
        throwsA(predicate((e) {
          final s = e.toString();
          return s.contains('Type checking failed') &&
              s.contains('double/2');
        }, 'the bare chain scope does not carry the program\'s export')),
      );
    });

    test('a source calling declare/1 loads in either scope: it is the root\'s',
        () {
      final engine = GlpEngine(rootSelfGlpPath: _rootSelf);
      engine.enableMadGLP(agentId: 'alice');

      expect(
          engine.loadSource(_callsDeclare,
              filename: 'program', scope: engine.scope),
          isTrue);
      expect(engine.loadSource(_callsDeclare, filename: 'program'), isTrue);
    });

    test('a source calling send_to_net/1 is refused in either scope', () {
      final engine = GlpEngine(rootSelfGlpPath: _rootSelf);
      engine.enableMadGLP(agentId: 'alice');
      final refused = throwsA(predicate(
          (e) => '$e'.contains('send_to_net/1') &&
              '$e'.contains('output stream of its network channel'),
          'names the predicate and the stream'));

      expect(
          () => engine.loadSource(_callsSendToNet,
              filename: 'program', scope: engine.scope),
          refused);
      expect(() => engine.loadSource(_callsSendToNet, filename: 'program'),
          refused);
    });

    test('a source calling nothing that exists is refused in the engine\'s scope',
        () {
      final engine = GlpEngine(rootSelfGlpPath: _rootSelf);
      engine.enableMadGLP(agentId: 'alice');

      expect(
        () => engine.loadSource(_callsNothing,
            filename: 'program', scope: engine.scope),
        throwsA(predicate((e) {
          final s = e.toString();
          return s.contains('Type checking failed') &&
              s.contains('no_such_procedure/1');
        }, 'names the undefined procedure')),
      );
      expect(engine.loadedPrograms.containsKey('program'), isFalse);
    });

    test('scopeFor layers the boot file\'s own ancestor chain on the scope',
        () {
      final engine = GlpEngine(rootSelfGlpPath: _rootSelf);
      engine.enableMadGLP(agentId: 'alice');

      // Without the chain the procedure is undefined.
      expect(
        () => engine.loadSource(_callsChainProcedure,
            filename: 'source_0', scope: engine.scope),
        throwsA(predicate(
            (e) => e.toString().contains('shared_double/2'),
            'shared_double/2 undefined')),
      );
      // With the boot file's chain, module_self_procs/self.glp declares it.
      expect(
          engine.loadSource(_callsChainProcedure,
              filename: 'source_0', scope: engine.scopeFor(_chainFile)),
          isTrue);
    });
  });

  group('the multi-isolate loaders hand the boot source that scope', () {
    late IsolateManager manager;
    late Directory dir;

    // The program lies under the root, programs/ (TGLP modules.tex, "Scope
    // construction": "A program lies at or below the root"): its scope then
    // holds the root self.glp, and declare/1 with it, in the check of the
    // linked program as in the module's.  Until
    // 2026-10-03 it was written to the system's temporary directory, outside the
    // root, and the single-file path checked the module alone.
    setUpAll(() =>
        dir = Directory('../programs/tests').createTempSync('glp_boot_scope_'));
    tearDownAll(() => dir.deleteSync(recursive: true));
    setUp(() => manager = IsolateManager());
    tearDown(() async => manager.shutdown());

    test('IsolateManager boots an agent whose person calls declare/1',
        () async {
      final config =
          bootWithProgram(_bootCalling('declare(trust(pan, open))'), _quietAgent);

      await manager.boot(config);
      manager.start();
      await manager.settle();
    }, timeout: Timeout.none);

    test('IsolateManager refuses a person calling send_to_net/1', () async {
      final config =
          bootWithProgram(_bootCalling('send_to_net([])'), _quietAgent);

      await expectLater(
        manager.boot(config),
        throwsA(predicate(
            (e) => '$e'.contains('send_to_net/1 is called by the runtime'),
            'the boot is refused')),
      );
    }, timeout: Timeout.none);

    test('IsolateManager still refuses a person calling nothing that exists',
        () async {
      final config =
          bootWithProgram(_bootCalling('no_such_procedure(1)'), _quietAgent);

      await expectLater(
        manager.boot(config),
        throwsA(predicate((e) {
          final s = e.toString();
          return s.contains('failed to initialize') &&
              s.contains('no_such_procedure/1');
        }, 'the agent reports the undefined procedure, so boot fails fast')),
      );
    }, timeout: Timeout.none);

    test('AgentRuntime initialises an agent whose program calls declare/1',
        () async {
      final agent = AgentRuntime(
        agentId: 'alice',
        program: _moduleFile(
            dir, 'calls_declare', _agentClause + _callsDeclare),
        rootSelfGlpPath: _rootSelf,
      );
      await agent.initialize();
      expect(agent.initialized, isTrue);
    });

    test('AgentRuntime still refuses a program calling nothing that exists',
        () async {
      final agent = AgentRuntime(
        agentId: 'alice',
        program:
            _moduleFile(dir, 'calls_nothing', _agentClause + _callsNothing),
        rootSelfGlpPath: _rootSelf,
      );
      await expectLater(
        agent.initialize(),
        throwsA(predicate(
            (e) => e.toString().contains('no_such_procedure/1'),
            'names the undefined procedure')),
      );
    });
  });
}
