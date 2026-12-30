/// Tests for the body kernel `'_string_to_characters'`/2, behind
/// string_to_characters/2: Cs is the list of the characters of the string S in
/// their order, each a string of one character, and `'_string_concat'`/2 of Cs
/// gives the characters of S again.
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

/// The elements of the list [t], each a constant.
List<Object?> _elements(Term? t) {
  final out = <Object?>[];
  while (t is StructTerm) {
    expect(t.functor, '.');
    out.add((t.args[0] as ConstTerm).value);
    t = t.args[1];
  }
  expect((t as ConstTerm).value, nil);
  return out;
}

List<Object?> _characters(Object? s) {
  final (r, cs) =
      _run(GlpRuntime(), '_string_to_characters', ConstTerm(s));
  expect(r, BodyKernelResult.success);
  return _elements(cs);
}

void main() {
  group("'_string_to_characters'/2", () {
    test('each character is a string, a digit included', () {
      expect(_characters("A b7'\n"), ['A', ' ', 'b', '7', "'", '\n']);
    });

    test('the empty string has none, and the empty list has [ and ]', () {
      expect(_characters(''), isEmpty);
      expect(_characters(nil), ['[', ']']);
    });

    test('a character outside the first 65,536 is one character', () {
      expect(_characters('é∧😀x'), ['é', '∧', '😀', 'x']);
    });

    test('string_concat gives the string again, for a long string too', () {
      final rt = GlpRuntime();
      for (final s in ['', 'Alice', 'é∧😀', 'ab c\n' * 40000]) {
        final (_, cs) = _run(rt, '_string_to_characters', ConstTerm(s));
        final (r, back) = _run(rt, '_string_concat', cs!);
        expect(r, BodyKernelResult.success);
        expect((back as ConstTerm).value, s);
      }
    });

    test('aborts on a number and on a structure', () {
      for (final t in [
        ConstTerm(3),
        ConstTerm(2.5),
        StructTerm('f', [ConstTerm('a')])
      ]) {
        final (r, _) = _run(GlpRuntime(), '_string_to_characters', t);
        expect(r, isNot(BodyKernelResult.success), reason: '$t');
      }
    });
  });
}
