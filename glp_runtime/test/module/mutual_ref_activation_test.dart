/// The type identity of a declaration with MutualRef(X) depends on X: "The
/// print of MutualRef(X) has its reserved label and a transition to the state
/// of X" (TGLP 10f9cf6, appendix-implementation-notes.tex, "Primitive types").
/// So a host whose stream is of integers runs a module that appends integers
/// to it, and refuses one that appends reals (programs/tests/mutual_ref_run).
library;

import 'dart:io';

import 'package:test/test.dart';
import 'package:glp_runtime/analysis/type_checker/type_checker.dart';
import 'package:glp_runtime/analysis/type_checker/type_identity.dart';
import 'package:glp_runtime/compiler/lexer.dart';
import 'package:glp_runtime/compiler/parser.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/runtime/module_hierarchy.dart' show rootScope;
import 'package:glp_runtime/runtime/scheduler.dart' show ExecutionStatus;
import 'package:glp_runtime/runtime/terms.dart';
import 'package:glp_runtime/wire/artefact.dart';

const _root = '../programs/self.glp';
const _dir = '../programs/tests/mutual_ref_run';

void main() {
  test('two declarations have one identity only if X is one type', () {
    String identity(String source) {
      final module = Parser(Lexer(source).tokenize()).parseModule();
      final env = buildModuleTypeEnvironment(module,
          ancestorScope: rootScope(File(_root).absolute.path));
      return typeIdentityHex(env.getProcedure('put', 1)!, env);
    }

    String put(String type, [String defs = '']) =>
        identity('${defs}procedure put(MutualRef($type)?).\nput(_).\n');

    expect(put('Integer'), isNot(put('Real')));
    expect(put('Stream(Integer)'), isNot(put('Stream(Real)')));
    expect(put('A', 'A ::= f(Integer).\n'), put('B', 'B ::= f(Integer).\n'));
    expect(identity('procedure put(MutualRef(Integer)).\nput(R) :- get(R).\n'
            'procedure get(MutualRef(Integer)).\nget(R) :- get(R).\n'),
        isNot(put('Integer')));
  });

  group('run/3 under the identity of put(MutualRef(Integer)?)', () {
    final written = <File>[];
    late GlpEngine host;
    setUpAll(() {
      for (final g in ['guest_integer', 'guest_real']) {
        final m = (GlpEngine(rootSelfGlpPath: _root)
              ..loadProgram(File('$_dir/$g').absolute.path))
            .appModule!;
        written.add(File('$_dir/host/$g.glpm')
          ..writeAsBytesSync((m.artefact as Artefact).toBytes()));
      }
      host = GlpEngine(rootSelfGlpPath: _root)
        ..loadProgram(File('$_dir/host').absolute.path);
    });
    tearDownAll(() {
      for (final f in written) {
        f.deleteSync();
      }
    });

    /// The elements of the list [t].
    List<String> shown(Term t) {
      final heap = host.runtime.heap;
      final out = <String>[];
      var c = heap.dereference(t);
      while (c is StructTerm && c.functor == '.') {
        out.add('${(heap.dereference(c.args[0]) as ConstTerm).value}');
        c = heap.dereference(c.args[1]);
      }
      expect(c is ConstTerm && c.value == nil, isTrue, reason: '$c');
      return out;
    }

    test('the module that appends integers runs', () async {
      final r = await host.runGoal("activate('guest_integer.glpm', Out)");
      expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
      expect(shown(r.bindings['Out']!), ['7']);
    });

    test('the module that appends reals is refused', () async {
      final r = await host.runGoal("activate('guest_real.glpm', Out)");
      expect(r.status, ExecutionStatus.failed);
      final out = r.bindings['Out'];
      expect(out == null || host.runtime.heap.dereference(out) is VarRef, isTrue,
          reason: 'the stream of integers gets no element');
    });
  });
}
