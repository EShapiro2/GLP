/// The load path refuses what does not typecheck.
///
/// The object typechecked is the object compiled, and no diagnostic on a load
/// path is a warning: a program that does not check does not run. Until
/// 2026-09-18 `GlpEngine.loadSource` printed `[TYPE WARNING] Type errors found`
/// and carried on whenever `strictTypes` was off, and both multi-isolate loaders
/// — `multiagent/isolate_manager.dart` and `multiagent/agent_runtime.dart` — set
/// it off, so every agent isolate ran its program unchecked. The flag is gone;
/// these tests hold the refusal on that path.
@Timeout.none
library;

import 'dart:io';
import 'package:test/test.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/multiagent/isolate_manager.dart';

import 'boot_program.dart';

/// A module whose one body atom passes an atom where the callee declares
/// Integer.  On the multi-isolate path it is the agents' program, a program
/// directory (TGLP 6ce148a, "Entry and the absence of a boot module").
const _illTyped = '''
procedure(X) agent_init(Constant?, Stream(NetMsg(X))?).
agent_init(_, _) :- takes_integer(hello).

procedure takes_integer(Integer?).
takes_integer(_).
''';

/// The same module with that body atom corrected.
const _wellTyped = '''
procedure(X) agent_init(Constant?, Stream(NetMsg(X))?).
agent_init(_, _) :- takes_integer(7).

procedure takes_integer(Integer?).
takes_integer(_).
''';

/// The boot clause the multi-isolate path spawns one agent from, and the
/// person scripted at it, all a boot file carries.
const _bootClause = '''
procedure boot.
boot :- agent(ch(_?, _), ch(_?, _))@alice, say(alice, ch(_?, _))@alice.
exported procedure say(Constant?, Channel(Stream(Constant), Stream(Constant))?).
say(P, ch(_, [P?])).
''';

/// The agent's entry, beside the module of [_illTyped] or [_wellTyped] in the
/// program directory.
const _entry = '''
exported procedure(X) agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetMsg(X)), Stream(NetMsg(X)))?).
agent(ch(In, []), ch(N, [])) :- start(In?, N?).
procedure(X) start(Stream(Constant)?, Stream(NetMsg(X))?).
start([alice | _], N) :- agent_init(alice, N?).
start(_, _) :- otherwise | true.

''';

String get _rootSelf => File('../programs/self.glp').absolute.path;

void main() {
  group('loadSource refuses a module that does not typecheck', () {
    test('the load throws and names the errors', () {
      final engine = GlpEngine(rootSelfGlpPath: _rootSelf);

      expect(
        () => engine.loadSource(_illTyped, filename: 'refused'),
        throwsA(predicate((e) {
          final s = e.toString();
          return s.contains('Type checking failed') &&
              s.contains('takes_integer');
        }, 'names the type error')),
      );
    });

    test('a refused load leaves no compiled program behind', () {
      final engine = GlpEngine(rootSelfGlpPath: _rootSelf);

      try {
        engine.loadSource(_illTyped, filename: 'refused');
      } catch (_) {
        // expected — the assertion is on what the engine holds afterwards
      }
      expect(engine.loadedPrograms.containsKey('refused'), isFalse);
    });

    test('the corrected module loads', () {
      final engine = GlpEngine(rootSelfGlpPath: _rootSelf);

      expect(engine.loadSource(_wellTyped, filename: 'accepted'), isTrue);
    });
  });

  group('the multi-isolate path refuses it too', () {
    late IsolateManager manager;

    setUp(() => manager = IsolateManager());
    tearDown(() async => manager.shutdown());

    test('boot fails on an agent program that does not typecheck', () async {
      final config = bootWithProgram(_bootClause, _entry + _illTyped);

      await expectLater(
        manager.boot(config),
        throwsA(predicate((e) {
          final s = e.toString();
          return s.contains('failed to initialize') &&
              s.contains('Type checking failed');
        }, 'the agent reports the type-check failure, so boot fails fast')),
      );
    }, timeout: Timeout.none);

    test('boot succeeds on the corrected program', () async {
      final config = bootWithProgram(_bootClause, _entry + _wellTyped);

      await manager.boot(config);
      manager.start();
      await manager.settle();
    }, timeout: Timeout.none);
  });
}
