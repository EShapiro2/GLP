/// A program writes no wildcard in its types.
///
/// TGLP (typed-glp.tex, "Type Declarations"): "A program declares every
/// procedure it defines, and writes no `_` or `_?` in a declaration or in a type
/// definition; the two wildcards stand only in a system builtin of `self.glp`
/// and in a catalogue signature of the GLP paper that takes any term, where the
/// runtime accepts any term."
///
/// Until 2026-12-29 the checker took a wildcard in a program, and the last test
/// here has a well-typed program that gave a string at an Integer.
library;

import 'dart:io';

import 'package:glp_runtime/analysis/type_checker/type_checker.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/runtime/module_hierarchy.dart' show rootScope;
import 'package:glp_runtime/runtime/scheduler.dart' show ExecutionStatus;
import 'package:test/test.dart';

final _root = File('../programs/self.glp').absolute.path;

List<String> _errors(String source) =>
    checkSource(source, ancestorScope: rootScope(_root))
        .errors
        .map((e) => e.message)
        .toList();

Matcher _refusesAt(String what) => contains(predicate<String>(
    (m) =>
        m.startsWith('Wildcard in the $what: ') &&
        m.contains('a program writes no _ or _?'),
    'refuses the wildcard in the $what'));

void main() {
  group('refused, with the name of the type or the procedure', () {
    test('at an input of a declaration', () {
      expect(_errors('procedure p(_?).\np(_).\n'),
          _refusesAt('declaration of p/1'));
    });

    test('at an output of a declaration', () {
      expect(_errors('procedure p(_).\np(a).\n'),
          _refusesAt('declaration of p/1'));
    });

    test('in an exported declaration, as an argument of a type', () {
      expect(_errors('exported procedure p(Stream(_)?).\np(_).\n'),
          _refusesAt('declaration of p/1'));
    });

    test('in an imported declaration', () {
      expect(
          _errors('imported procedure m#q(Constant?, _).\n'
              'procedure p(Constant?).\np(_).\n'),
          _refusesAt('declaration of m#q/2'));
    });

    test('in a type definition: an argument, a list cell and an alternative',
        () {
      expect(_errors('T ::= f(_).\nprocedure p(T?).\np(_).\n'),
          _refusesAt('definition of type T'));
      expect(_errors('T ::= [] ; [_|T].\nprocedure p(T?).\np(_).\n'),
          _refusesAt('definition of type T'));
      expect(_errors('T ::= none ; _.\nprocedure p(T?).\np(_).\n'), isNotEmpty);
    });

    test('in a parameterised declaration and a parameterised type', () {
      expect(_errors('procedure(X) p(X?, _?).\np(_, _).\n'),
          _refusesAt('declaration of p/2'));
      expect(
          _errors('T(X) ::= f(X, _).\nprocedure(X) p(T(X)?).\np(_).\n'),
          _refusesAt('definition of type T'));
    });
  });

  group('accepted', () {
    test('an anonymous variable of a clause is no wildcard', () {
      expect(_errors('procedure p(Term?, Stream(Term)?).\np(_, [_|_]).\np(_, []).\n'),
          isEmpty);
    });

    test('a program calls a builtin and a catalogue signature that take any '
        'term', () {
      expect(
          _errors('procedure p(Term?, String).\n'
              'p(X, S?) :- ground(X?) | term_to_string(X?, S).\n'),
          isEmpty);
    });

    test('the root self.glp loads: its builtins, its catalogue signatures and '
        "the helper of =../2 have the wildcard", () async {
      final engine = GlpEngine(rootSelfGlpPath: _root);
      final r = await engine.runGoal('X =.. [f, a]');
      expect(r.status, ExecutionStatus.succeeded, reason: '${r.error}');
    });
  });

  group('a program in files', () {
    test("a file in the root's own directory loads beside the root self.glp",
        () {
      final f = File('../programs/wildcard_fixture_$pid.glp')
        ..writeAsStringSync('exported procedure p(Integer?).\np(_).\n');
      addTearDown(f.deleteSync);
      expect(GlpEngine(rootSelfGlpPath: _root).loadFile(f.absolute.path), isTrue);
    });

    test('a module of a program directory is refused, named with its file', () {
      final d = Directory('../programs/tests/wildcard_fixture_$pid')
        ..createSync();
      addTearDown(() => d.deleteSync(recursive: true));
      File('${d.path}/self.glp').writeAsStringSync(
          'imported procedure m#q(Integer?).\n'
          'exported procedure p(Integer?).\np(X) :- m # q(X?).\n');
      File('${d.path}/m.glp').writeAsStringSync(
          'exported procedure q(Integer?).\nq(X) :- r(X?).\n'
          'procedure r(_?).\nr(_).\n');
      expect(
          () => GlpEngine(rootSelfGlpPath: _root).loadProgram(d.absolute.path),
          throwsA(predicate((e) =>
              '$e'.contains('m.glp:3: Wildcard in the declaration of r/1'))));
    });

    // The compilation of asker.vglp writes the types it forms, Question among
    // them, into the module that imports the compiled procedures, in the place
    // of the module's own definitions of those names.
    void asker(Directory d) {
      File('${d.path}/asker.vglp').writeAsStringSync('''
Peer  ::= Constant.
YesNo ::= yes ; no.
Card  ::= card(Peer, YesNo?).

exported procedure (Card)*ask(Peer?, Stream(YesNo)).
(card(P?, A))*ask(P, [A?]) :- ground(P?) | true.
''');
      File('${d.path}/self.glp').writeAsStringSync('''
Peer     ::= Constant.
YesNo    ::= yes ; no.
Card     ::= card(Peer, YesNo?).
Question ::= card_w(Card).
Ask(Q)   ::= ask(Constant, Q).

imported procedure asker#ask(Peer?, Stream(YesNo), Stream(Ask(Question))).

exported procedure p(Stream(Ask(Question))).
p(Asks?) :- asker # ask(bob, As, Asks), read(As?).

procedure read(Stream(YesNo)?).
read(As) :- ground(As?) | true.
''');
    }

    test('a definition that gives way to the compiled one is refused too', () {
      final d = Directory('../programs/tests/wildcard_fixture_$pid')
        ..createSync();
      addTearDown(() => d.deleteSync(recursive: true));
      final e = GlpEngine(rootSelfGlpPath: _root);
      asker(d);
      expect(e.loadProgram(d.absolute.path), isTrue);
      final self = File('${d.path}/self.glp');
      self.writeAsStringSync(self
          .readAsStringSync()
          .replaceFirst('card_w(Card)', 'card_w(_)'));
      expect(
          () => GlpEngine(rootSelfGlpPath: _root).loadProgram(d.absolute.path),
          throwsA(predicate((e) => '$e'
              .contains('self.glp:4: Wildcard in the definition of type '
                  'Question'))));
    });
  });

  // `f(Integer?)` was below `_`, so the term f(Z) went to q/1, and q's clause
  // gave Z, an Integer, the value foo.
  group('the program that broke soundness', () {
    String program(String any) => '''
F ::= f(Integer?).
procedure c(F?, $any).
c(X, X?).
procedure q($any?).
q(f(foo)).
q(_) :- otherwise | true.
exported procedure main(Integer).
main(Z?) :- c(f(Z), W), q(W?).
''';

    test('with the wildcard', () {
      expect(_errors(program('_')), _refusesAt('declaration of c/2'));
      expect(_errors(program('_')), _refusesAt('declaration of q/1'));
    });

    test('with Term, since F is not below it', () {
      expect(_errors(program('Term')),
          contains(contains('Variable pair (X, X?) not dual across clause')));
    });
  });
}
