// glp_runtime/test/analysis/mutual_ref_test.dart
//
// `MutualRef(T)` is a primitive type, the mutual references to the tail of a
// stream of T.
// Spec: TGLP (Moded-Types) cd66dd7, sections/typed-glp.tex, "Type
// Declarations", and sections/well-typing.tex, the consistency table; the
// GLP paper 55d68af, sections/appendix-guards.tex, has the guard, the three
// kernels and the three wrappers with their types.  Until 2026-12-31 the type
// was MutualRef, with no T, and a stream of integers could get a string.
//
// Until 2026-09-23 the whole family was declared with wildcards, and
// `'_allocate_mutual_reference'(_, _)` was the one root `_`-declaration that
// condition 3(b) reached: its produced `_` met the `Stream(X)` a head handed
// out, and `_` is top and below nothing, so `mwm/2` and the seven p99
// directories under it were refused.

import 'dart:io';

import 'package:test/test.dart';
import 'package:glp_runtime/analysis/type_checker/program_dfa.dart';
import 'package:glp_runtime/analysis/type_checker/subtyping.dart';
import 'package:glp_runtime/analysis/type_checker/type_checker.dart';
import 'package:glp_runtime/compiler/lexer.dart';
import 'package:glp_runtime/compiler/parser.dart';
import 'package:glp_runtime/compiler/program_linker.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/runtime/module_hierarchy.dart' show rootScope;
import 'package:glp_runtime/runtime/terms.dart' as rt;

void main() {
  final rootSelfGlp = File('../programs/self.glp');
  final rootSource = rootSelfGlp.readAsStringSync();
  final rootSelfPath = rootSelfGlp.absolute.path;
  // The scope a module directly under the root is checked in, passed in.
  final scope = rootScope(rootSelfPath);

  group('MutualRef is a primitive type', () {
    test('it is outside Constant, and its reader alone is repeated', () {
      final env = buildModuleTypeEnvironment(
          Parser(Lexer('procedure hold(MutualRef(Integer)?).\nhold(_).\n')
                  .tokenize())
              .parseModule(),
          ancestorScope: scope);
      final dfa = buildProgramDFA(env);
      const ref = 'MutualRef<Integer>';
      expect(dfa.getState(ref).isMutualRefType, isTrue);
      expect(dfa.getState('$ref?').isMutualRefType, isTrue);
      expect(isSubtype(dfa.getState(ref), dfa.getState('Constant'), dfa),
          isFalse);

      // "A reader of type MutualRef(T) may occur more than once"; a reader of
      // a constant type occurs once unless a guard implies it ground (TGLP
      // typed-constant-readers.tex).
      expect(licensesRepeatedReader(dfa.getState('$ref?')), isTrue);
      for (final t in const ['Integer?', 'Module?', 'Constant?', '_?']) {
        expect(licensesRepeatedReader(dfa.getState(t)), isFalse, reason: t);
      }
    });

    // Each program of programs/tests/mutual_ref: ok.glp loads and runs, and
    // each other is refused, for the reason its first comment has.
    test('the stream of a MutualRef(T) gets elements of T, and T is one type',
        () async {
      const dir = '../programs/tests/mutual_ref';
      final engine = GlpEngine(rootSelfGlpPath: rootSelfPath);
      expect(engine.loadFile(File('$dir/ok.glp').absolute.path), isTrue);
      final r = await engine.runGoal('both(S)');
      expect(r.succeeded, isTrue, reason: '${r.error}');
      for (final name in const [
        'bad_element',
        'bad_subtype',
        'bad_supertype',
        'bad_bare',
        'bad_term',
        'bad_ground',
      ]) {
        expect(
            () => GlpEngine(rootSelfGlpPath: rootSelfPath)
                .loadFile(File('$dir/$name.glp').absolute.path),
            throwsA(anything),
            reason: name);
      }
    });

    test("p99/self.glp's mwm/2 type-checks, and the seven p99 directories with it",
        () {
      // checkedLinkedProgram checks each module for its types and then for
      // SRSW and its guards, reached or not (TGLP modules.tex, Compilation,
      // second step), and then the linked program.  btrees, graphs and misc
      // were refused for SRSW until 2026-12-29 (GLP 9d1673b7c).
      for (final name in const [
        'arithmetic',
        'lists',
        'codes',
        'mtrees',
        'btrees',
        'graphs',
        'misc',
      ]) {
        final dir = Directory('../programs/p99/$name').absolute.path;
        final modules = discoverProgram(dir, rootSelfGlpPath: rootSelfPath);
        expect(() => checkedLinkedProgram(modules, rootDir: dir), returnsNormally,
            reason: 'p99/$name');
      }
    });

    test('the two single-file mwm programs load', () {
      for (final path in const [
        '../programs/book/streams/producers_consumers/mwm.glp',
        '../programs/tests/test_p99_probe.glp',
      ]) {
        final engine = GlpEngine(rootSelfGlpPath: rootSelfPath);
        expect(engine.loadFile(File(path).absolute.path), isTrue, reason: path);
      }
    });

    test('a term that is not a mutual reference is refused at a MutualRef position',
        () {
      // Row 9 admits a mutual reference term and nothing else; a mutual
      // reference is produced by the runtime and never written as a literal, so
      // every literal at the position is refused.
      final result = checkSource('''
procedure hold(MutualRef(Integer)?).
hold(3).
''', ancestorScope: scope);
      expect(result.errors, isNotEmpty);
      expect(
          result.errors
              .any((e) => e.message.contains('requires a mutual reference term')),
          isTrue,
          reason: result.errors.map((e) => e.message).join('\n'));
    });

    test('is_mutual_ref narrows a union by the meet, as module/1 does', () {
      // `Held ::= String ; MutualRef(Integer).` is the `Content ::= String ; Module.`
      // case: the guard tests the alternative its clause is for, and it is the
      // MEET --- `MutualRef?` --- that condition 3(b) compares against the body.
      // Asking `Held <: MutualRef` instead refuses the clause.
      final result = checkSource('''
Held ::= String ; MutualRef(Integer).

procedure take_ref(MutualRef(Integer)?, MutualRef(Integer)).
take_ref(R, R?).

procedure use_held(Held?, MutualRef(Integer)).
use_held(H, R?) :- is_mutual_ref(H?) | take_ref(H?, R).
''', ancestorScope: scope);
      expect(result.errors.map((e) => e.message).toList(), isEmpty);
    });
  });

  // TGLP typed-glp.tex (350eb7d): "A reader of type MutualRef may also occur
  // more than once: the writer a mutual reference holds is the runtime's, no
  // program can reach it, and every write through it is a kernel's, so no
  // occurrence of the reader gives a program a second writer."  The licence is
  // the occurrence's TYPE, and is the reader's alone.  `is_mutual_ref/1` is
  // "Ground: no" in the catalogue (GLP-Spec appendix-guards.tex) and marks
  // nothing; until 2026-10-01 it marked its argument grounded, which licensed a
  // repeated writer too.
  group('a reader of MutualRef may occur more than once', () {
    String refusal(String source) {
      try {
        GlpEngine(rootSelfGlpPath: rootSelfPath).loadSource(source);
      } catch (e) {
        return e.toString();
      }
      return '';
    }

    test('a reader declared MutualRef? read twice in the body loads, no guard',
        () {
      expect(refusal('''
procedure take(MutualRef(Integer)?).
take(_).
procedure twice(MutualRef(Integer)?).
twice(R) :- take(R?), take(R?).
'''), isEmpty);
    });

    test('the same clause at `Term?` is refused: the licence is the type', () {
      expect(refusal('''
procedure take(Term?).
take(_).
procedure twice(Term?).
twice(R) :- take(R?), take(R?).
'''), contains('Reader variable "R?" occurs 2 times'));
    });

    test('is_mutual_ref narrows a union to MutualRef?, and the type licenses it',
        () {
      // A guard atom that tests a head occurrence narrows it to the meet, and
      // the occurrence has that type in the body (TGLP typed-glp.tex, "Type
      // checking of guards"); the meet of `RefOrInteger?` and `MutualRef?` is
      // `MutualRef?`.  Until 2026-12-29 the type here was `_?`, which a program
      // no longer writes (TGLP typed-glp.tex, "Type Declarations").
      // This is the shape of p99/self.glp's mm_start/2 and mm_subs/4.  The
      // source names no kernel and declares no -mode(system): a source with
      // no file behind it may not (GLP's round six, item 4), and it did until
      // 2026-10-04 for nothing it called.
      expect(refusal('''
RefOrInteger ::= MutualRef(Integer) ; Integer.
procedure take(MutualRef(Integer)?).
take(_).
procedure twice(RefOrInteger?).
twice(R) :- is_mutual_ref(R?) | take(R?), take(R?).
twice(N) :- integer(N?) | true.
'''), isEmpty);
    });

    test('no repeated WRITER, under is_mutual_ref or under ground/1', () {
      // The type licence is the reader's alone, and so is that of a
      // groundness-implying guard (GLP-Spec glp.tex, Definition "SRSW of a
      // Guarded Clause").
      expect(refusal('''
procedure sink_w(MutualRef(Integer)).
sink_w(X?) :- allocate_mutual_reference(X, S), drain(S?).
procedure drain(Stream(Integer)?).
drain(_).
procedure two(MutualRef(Integer)?).
two(R) :- is_mutual_ref(R?) | sink_w(R).
'''), contains(
          'Writer variable "R" occurs 2 times; a writer occurs at most once'));
      expect(refusal('''
procedure sink_w(Term).
sink_w(X?) :- X = done.
procedure two(Term?).
two(R) :- ground(R?) | sink_w(R).
'''), contains('Writer variable "R" occurs 2 times'));
      expect(refusal('''
procedure two(MutualRef(Integer)?, MutualRef(Integer)?).
two(R, R) :- is_mutual_ref(R?) | true.
'''), contains('Writer variable "R" occurs 2 times in the head'));
      expect(refusal('''
procedure two(Term?, Term?).
two(R, R) :- ground(R?) | true.
'''), contains('Writer variable "R" occurs 2 times in the head'));
    });

    test("the root's mwm/2 runs, its Ref declared MutualRef?", () async {
      final engine = GlpEngine(rootSelfGlpPath: rootSelfPath);
      for (final decl in const [
        'procedure(X) mwm_main(MwmInput(X)?, MutualRef(X)?).',
        'procedure(X) mwm1(MwmInput(X)?, MutualRef(X)?, Done?, Done).',
        'procedure(X) mwm_copy(Stream(X)?, MutualRef(X)?, Done?, Done).',
        'procedure(X) close_when_done(Done?, MutualRef(X)?).',
      ]) {
        expect(rootSource, contains(decl));
      }
      final r = await engine.runGoal('mwm([merge([1,2,3]), merge([a,b])], Out)');
      expect(r.succeeded, isTrue, reason: '${r.error}');
      // Each input stream's order is kept and the two are interleaved.
      final heap = engine.runtime.heap;
      final out = <Object?>[];
      var cur = heap.dereference(r.bindings['Out']!);
      while (cur is rt.StructTerm && cur.functor == '.') {
        final x = heap.dereference(cur.args[0]);
        out.add(x is rt.ConstTerm ? x.value : x);
        cur = heap.dereference(cur.args[1]);
      }
      expect(out.whereType<int>(), [1, 2, 3]);
      expect(out.whereType<String>(), ['a', 'b']);
    });
  });
}
