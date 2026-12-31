/// Tests for the body kernel `'_string_to_term'`/2, behind string_to_term/2:
/// T is the ground term the reader reads from the string S; and for
/// [termOfText], by which the guard term_text and the kernel both read
/// (GLP-Spec appendix-guards, "Text").
library;

import 'package:glp_runtime/runtime/body_kernels.dart';
import 'package:glp_runtime/runtime/runtime.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:test/test.dart';

/// Runs [name]/2 on [input] in [rt]; the result and the term assigned, null
/// where it aborted.
(BodyKernelResult, Term?) _run(GlpRuntime rt, String name, Term input) {
  final kernel = rt.bodyKernels.lookup(name, 2);
  expect(kernel, isNotNull, reason: "'$name'/2 should be registered");
  final (w, _) = rt.heap.allocateVariable();
  final r = kernel!(rt, [input, VarRef(w)]);
  if (r != BodyKernelResult.success) return (r, null);
  return (r, rt.heap.getValue(w));
}

/// The text term_to_string gives of [t].
String _text(GlpRuntime rt, Term t) {
  final (_, s) = _run(rt, '_term_to_string', t);
  return (s as ConstTerm).value as String;
}

/// The term '_string_to_term' assigns of the text [s].
Term _read(GlpRuntime rt, Object? s) {
  final (r, t) = _run(rt, '_string_to_term', ConstTerm(s));
  expect(r, BodyKernelResult.success);
  return t!;
}

/// Whether [s] is the text of no ground term: the guard term_text fails on it,
/// and '_string_to_term' aborts.
void _expectNoTerm(GlpRuntime rt, Object? s) {
  expect(termOfText(s), isNull, reason: '$s');
  final (r, _) = _run(rt, '_string_to_term', ConstTerm(s));
  expect(r, isNot(BodyKernelResult.success), reason: '$s');
}

void main() {
  group("'_string_to_term'/2", () {
    test('reads back what term_to_string prints: a position of nested lists',
        () {
      final rt = GlpRuntime();
      Term l(List<Term> xs) => xs.reversed
          .fold<Term>(ConstTerm(nil), (t, h) => StructTerm('.', [h, t]));
      final pos = StructTerm('pos', [
        l([l([ConstTerm(1), ConstTerm(2)]), l([ConstTerm(3)])]),
        ConstTerm('w'),
        StructTerm('castle', [ConstTerm('k'), ConstTerm('q')]),
        ConstTerm(-7),
        ConstTerm(2.5),
      ]);
      final s = _text(rt, pos);
      expect(_text(rt, _read(rt, s)), s);
    });

    test('a list with a tail, the empty list, and the constant none', () {
      final rt = GlpRuntime();
      expect(_text(rt, _read(rt, '[a, b | c]')), '[a, b | c]');
      expect((_read(rt, nil) as ConstTerm).value, nil);
      expect((_read(rt, 'none') as ConstTerm).value, 'none');
    });

    test('no term for a text with a variable', () {
      _expectNoTerm(GlpRuntime(), 'f(X)');
    });

    test('no term for a text that is not one term', () {
      final rt = GlpRuntime();
      for (final s in [
        '', 'pos([1,', 'a), w(b', 'f(', 'a) :- b, w(c', 'a.', 'a b', 'a, b',
        // The text was read inside "w(" and ").", which it may end itself
        // (audit pull request 368, 2026-12-31).
        'a). %', 'f(2)). %', 'a)', 'a). w(b', '% a', "'a", 'a :- b',
        // A comment that does not end (audit pull request 368, 2026-12-31).
        'a /*', 'a /* b', '/* a', 'a /*/', 'a /* b *',
      ]) {
        _expectNoTerm(rt, s);
      }
    });

    test('a constant alone is read back as it was', () {
      final rt = GlpRuntime();
      for (final v in <Object>[
        42, -7, 2.5, -2.5, 1e21, 1e-7, 'a', 'G', '+', '|', 'procedure',
        "it's", 'a). %', 'Flood on Main Street', '',
      ]) {
        final t = _read(rt, _text(rt, ConstTerm(v)));
        expect((t as ConstTerm).value, v);
      }
    });

    test('a comment or a space around the term is no part of it', () {
      final rt = GlpRuntime();
      for (final s in ['f(2)', ' f(2) ', 'f(2) % two', '% two\nf(2)', 'f(2) /* two */', '/**/ f(2)', 'f(/* two\n */ 2)'
      ]) {
        expect(_text(rt, _read(rt, s)), 'f(2)', reason: s);
      }
    });

    test('no term for a number, which is no string', () {
      _expectNoTerm(GlpRuntime(), 3);
    });
  });
}
