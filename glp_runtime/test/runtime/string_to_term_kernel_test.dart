/// Tests for the body kernel `'_string_to_term'`/2, behind string_to_term/2:
/// R is term(T) if the string S is the text of one ground term T, and otherwise
/// none (GLP-Spec appendix-guards, "Text").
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

/// The T of the term(T) that '_string_to_term' assigns of the text [s].
Term _read(GlpRuntime rt, Object? s) {
  final (r, t) = _run(rt, '_string_to_term', ConstTerm(s));
  expect(r, BodyKernelResult.success);
  expect((t as StructTerm).functor, 'term');
  return t.args.single;
}

/// Whether '_string_to_term' assigns none of the text [s].
void _expectNone(GlpRuntime rt, String s) {
  final (r, t) = _run(rt, '_string_to_term', ConstTerm(s));
  expect(r, BodyKernelResult.success, reason: s);
  expect((t as ConstTerm).value, 'none', reason: s);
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

    test('none for a text with a variable', () {
      _expectNone(GlpRuntime(), 'f(X)');
    });

    test('none for a text that is not one term', () {
      final rt = GlpRuntime();
      for (final s in ['', 'pos([1,', 'a), w(b', 'f(', 'a) :- b, w(c']) {
        _expectNone(rt, s);
      }
    });

    test('aborts on a number', () {
      final (r, _) = _run(GlpRuntime(), '_string_to_term', ConstTerm(3));
      expect(r, isNot(BodyKernelResult.success));
    });
  });
}
