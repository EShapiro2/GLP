import 'package:test/test.dart';
import 'package:glp_runtime/compiler/compiler.dart';

void main() {
  test('SRSW violation: repeated variable should be rejected', () {
    print('\nTesting SRSW violation: same(f(X, X))');

    final compiler = GlpCompiler();

    expect(() => compiler.compile('same(f(X, X)).'), throwsException);
    print('✅ Correctly rejected repeated variable');
  });

  test('Anonymous variable _ in head argument compiles without SRSW error', () {
    print('\nTesting anonymous variable in head argument');

    final compiler = GlpCompiler();

    // _ as a writer argument with no reader should compile without SRSW error
    final source = '''
procedure foo(Term?, Term).
foo(X, _) :- ground(X?) | true.
''';

    final program = compiler.compile(source);
    expect(program, isNotNull);
    expect(program.ops.length, greaterThan(0));
    print('✅ Anonymous variable _ compiles correctly');
    print('   Generated ${program.ops.length} instructions');
  });

  test('Anonymous variable _ passes SRSW where named variable would fail', () {
    print('\nTesting _ vs named variable in head');

    final compiler = GlpCompiler();

    // This should FAIL - Result has no reader
    final badSource = '''
procedure foo(Term?, Term).
foo(X, Result) :- ground(X?) | true.
''';

    expect(() => compiler.compile(badSource), throwsException,
        reason: 'Result with no reader should fail SRSW');
    print('✅ Named variable correctly rejected (no reader)');

    // This should PASS - _ has no SRSW requirements
    final goodSource = '''
procedure foo(Term?, Term).
foo(X, _) :- ground(X?) | true.
''';

    final program = compiler.compile(goodSource);
    expect(program, isNotNull);
    print('✅ _ correctly accepted (anonymous)');
  });

  test('SRSW rejects guard-only readers without groundness', () {
    print('\nTesting SRSW rejects guard-only readers without groundness');

    final compiler = GlpCompiler();

    // This should FAIL - X only appears in guard that doesn't imply groundness
    // (known/1 checks if bound, but doesn't guarantee ground for SRSW purposes)
    // Actually, let's use a custom guard that doesn't mark ground
    // The simplest case: otherwise doesn't ground anything
    final badSource = '''
foo(X) :- otherwise | bar.
''';

    expect(() => compiler.compile(badSource), throwsException,
        reason: 'otherwise does not ground X, so X has no reader');
    print('✅ Guard-only readers without groundness correctly rejected');
  });

  // ===========================================================================
  // Readers of constant types (TGLP typed-constant-readers.tex, 076f1e7): "The
  // language does not have this extension now: a reader of constant type occurs
  // once, as any reader does, unless a guard implies it ground."  Until
  // 2026-12-30 the first clause of each of the three tests below loaded.
  // ===========================================================================

  void refusedTwice(String v, String source) => expect(
      () => GlpCompiler().compile(source),
      throwsA(predicate(
          (e) => '$e'.contains('Reader variable "$v?" occurs 2 times without '
              'a groundness-implying guard'),
          'the reader twice refused')));

  test('a reader twice at a union of constants needs a guard', () {
    refusedTwice('C', '''
Colour ::= red ; green ; blue.
procedure paint(Colour?, Colour, Colour).
paint(C, C?, C?).
''');
    expect(GlpCompiler().compile('''
Colour ::= red ; green ; blue.
procedure paint(Colour?, Colour, Colour).
paint(C, C?, C?) :- constant(C?) | true.
'''), isNotNull);
  });

  test('a reader twice at a nested Integer position needs a guard', () {
    refusedTwice('X', '''
Pair ::= p(Integer, Integer).
procedure dup(Pair?, Integer, Integer).
dup(p(X, _), X?, X?).
''');
    expect(GlpCompiler().compile('''
Pair ::= p(Integer, Integer).
procedure dup(Pair?, Integer, Integer).
dup(p(X, _), X?, X?) :- integer(X?) | true.
'''), isNotNull);
  });

  test('a body variable read twice needs a procedure whose guard tests it', () {
    refusedTwice('N', '''
procedure src(Integer).
src(1).

procedure use(Integer?, Integer?, Integer).
use(_, _, 0).

procedure go(Integer).
go(R?) :- src(N), use(N?, N?, R).
''');
    expect(GlpCompiler().compile('''
procedure src(Integer).
src(1).

procedure use(Integer?, Integer?, Integer).
use(_, _, 0).

procedure go(Integer).
go(R?) :- src(N), twice(N?, R).

procedure twice(Integer?, Integer).
twice(N, R?) :- integer(N?) | use(N?, N?, R).
'''), isNotNull);
  });

  test('a reader twice at a type carrying a functor is refused', () {
    expect(
        () => GlpCompiler().compile('''
Stream ::= [] ; [Term|Stream].
procedure share(Stream?, Stream, Stream).
share(S, S?, S?).
'''),
        throwsException);
  });

  test('a reader twice at a stream of a constant element is refused', () {
    // `IntStream ::= [] ; [Integer|IntStream].` ends every path at `[]` or at
    // `Integer`, and until 2026-09-23 this loaded.  A producer binds a functor
    // before its arguments, so a cons cell is a value carrying a writer in its
    // tail.
    expect(
        () => GlpCompiler().compile('''
IntStream ::= [] ; [Integer|IntStream].
procedure share(IntStream?, IntStream?, IntStream?).
share(_, _, _).
procedure split(IntStream?).
split(S) :- share(S?, S?, S?).
'''),
        throwsException);
  });

  // ===========================================================================
  // TGLP glp.tex, Remark "Guards and SRSW": only a guard whose SUCCESS implies
  // that X? is ground licenses several occurrences of X and X?.
  // ===========================================================================

  test('ground/1 licenses a reader twice in the body', () {
    final program = GlpCompiler().compile('''
procedure pair(Term?, Term?, Term).
pair(_, _, done).
procedure k(Term?, Term).
k(X, Y?) :- ground(X?) | pair(X?, X?, Y).
''');
    expect(program, isNotNull);
  });

  // ===========================================================================
  // Guards the catalogue gives "Ground: no" (GLP-Spec appendix-guards.tex):
  // `compound(f(X?))`, `list([X?])` and `unknown(X?)` succeed with X? unbound,
  // so none implies groundness and none licenses several occurrences of X?
  // (TGLP glp.tex, Remark "Guards and SRSW").  Until 2026-09-29 the analyzer
  // marked all three grounded, and each refused clause below loaded.
  // ===========================================================================

  for (final g in ['compound', 'list', 'unknown']) {
    test('$g/1 licenses no reader twice in the body', () {
      expect(
          () => GlpCompiler().compile('''
procedure pair(Term?, Term?, Term).
pair(_, _, done).
procedure k(Term?, Term).
k(X, Y?) :- $g(X?) | pair(X?, X?, Y).
'''),
          throwsA(predicate((e) => e.toString().contains('SRSW'),
              'an SRSW violation')));
    });
  }

  test('integer/1, "Ground: yes", still licenses a reader twice', () {
    final program = GlpCompiler().compile('''
procedure pair(Term?, Term?, Term).
pair(_, _, done).
procedure k(Term?, Term).
k(X, Y?) :- integer(X?) | pair(X?, X?, Y).
''');
    expect(program, isNotNull);
  });

  // ===========================================================================
  // real/1, "Ground: yes" (GLP-Spec appendix-guards.tex, 12be29b; GLP #3
  // Cowork, 2026-10-02 22:19 UTC).  No engine is built in this file, so the
  // root scope is empty and the guard's declaration types nothing: the
  // analyzer's mark alone licenses X? twice.  Its runtime cases are
  // test/engine/real_guard_test.dart.
  // ===========================================================================

  test('real/1, "Ground: yes", licenses a reader twice', () {
    final program = GlpCompiler().compile('''
procedure pair(Term?, Term?, Term).
pair(_, _, done).
procedure k(Term?, Term).
k(X, Y?) :- real(X?) | pair(X?, X?, Y).
''');
    expect(program, isNotNull);
  });

  test('real/1, "Ground: yes", licenses a writer twice', () {
    // "If the success of a guard implies that X? is bound to a ground term,
    // then both X and X? may occur multiple times in the clause" (GLP-Spec
    // glp.tex, Remark "Guards and SRSW", 831f315); in a typed program a writer
    // does so only in the head (TGLP well-typing.tex, Definition "Well-Typed
    // Clause", condition 4).
    final program = GlpCompiler().compile('''
procedure w(Term?, Term?).
w(X, X) :- real(X?) | true.
''');
    expect(program, isNotNull);
  });

  test('without a groundness-implying guard the writer twice is refused', () {
    expect(
        () => GlpCompiler().compile('''
procedure w(Term?, Term).
w(X, Y?) :- known(X?) | Y = s(X).
'''),
        throwsA(predicate(
            (e) => '$e'.contains('Writer variable "X" occurs 2 times without '
                'a groundness-implying guard'),
            'the writer twice refused')));
  });
}
