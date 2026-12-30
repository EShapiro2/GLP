// Which variables the success of a guard makes ground.

import 'ast.dart';

/// The type-checking guards whose success implies the argument is ground.
const _typeCheckOps = [
  'number',
  'integer',
  'real',
  'string',
  'term_text',
  'constant',
];

/// The comparison guards, which ground both operands.
const _comparisonOps = ['<', '>', '=<', '>=', '=:=', '=\\=', '@<'];

/// The variable occurrences in [guard]'s arguments that are ground where the
/// guard succeeds (GLP-Spec glp.tex, Definition "Ground-Guarded Writer":
/// "the success of G implies"): those of `ground`, of the type tests, of
/// `module`, of the comparisons and of `=?=`, whose arguments are then ground
/// (GLP-Spec appendix-guards.tex, the column Ground), and so is every variable
/// that occurs in them.
///
/// `compound` and `list` are "Ground: no" --- `compound(f(X?))` and
/// `list([X?])` succeed with X? unbound --- and mark nothing (GLP,
/// 2026-09-28).  `atom` and `tuple` are not in the catalogue and are not
/// guards: removed from the runtime on 2026-10-01 (GLP, approved by Udi).
/// `real` is "Ground: yes" since GLP-Spec 12be29b (GLP #3 Cowork, 2026-10-02
/// 22:19 UTC).
///
/// `is_mutual_ref` marks nothing: the catalogue gives it "Ground: no".  A
/// repeated `Ref?` is licensed by the occurrence's TYPE --- "A reader of type
/// MutualRef may also occur more than once" (TGLP typed-glp.tex, 350eb7d) ---
/// where the guard's own occurrence has the `MutualRef?` it narrows `Ref?` to
/// (the analyzer).  Until 2026-10-01 it marked its argument grounded, which
/// licensed a repeated WRITER as well, and the root self.glp's mwm_main/2 and
/// mwm1/4 read Ref? twice on that mark alone (GLP, 2026-10-01).
///
/// `unknown` marks nothing: "Ground: no" --- it succeeds on an unbound
/// variable --- so it licenses no repeated occurrence (TGLP glp.tex, Remark
/// "Guards and SRSW"; GLP, 2026-09-28).  Until 2026-09-29 it marked its
/// argument grounded.
///
/// `wait` and `wait_until` mark nothing: the catalogue's time-guard table has
/// no Ground column.  A repeated `D?` of type Number needs a guard that implies
/// it ground, as `number(D?)`.  Until 2026-10-02 each marked its argument
/// grounded.
///
/// `=?=` "succeeds if both arguments are ground and equal", Ground "yes
/// (both)" (GLP-Spec bbff21d).  `=?\=` marks nothing, Ground "no": it "succeeds
/// if no readers substitution makes them ground and equal", f(a, Z?) =?\=
/// f(b, W?) with Z? and W? unbound among its successes.  Until 2026-10-02 it
/// marked both, so neq_pair(X, Y, pair(X?, X?, Y?, Y?)) :- X? =?\= Y? | true
/// loaded, and its call neq_pair(f(a, Z?), f(b, W?), P) bound P to a term
/// holding one unbound variable twice (Integration #4 Code, 2026-10-02 10:52
/// UTC).
///
/// Until 2026-12-30 `ground(f(X?))` marked nothing, only `ground(X?)`.
///
/// A defined guard grounds the arguments whose positions are ground in its unit
/// clause, given in [definedGuards] by "name/arity": it succeeds where its
/// arguments match the unit clause's, so `is_on(X?)`, with `is_on(on).`,
/// succeeds only where X? is `on` (GLP-Spec glp.tex: "i is in gr(g/n) iff the
/// success of g(T1,...,Tn) implies that Ti is ground").  Until 2026-12-30 it
/// marked nothing.
Iterable<VarTerm> groundedBy(
    Guard guard, Map<String, List<Term>> definedGuards) {
  final args = guard.args;
  final unit = definedGuards['${guard.predicate}/${args.length}'];
  if (unit != null) {
    return [
      for (var i = 0; i < args.length; i++)
        if (_isGround(unit[i])) ...variablesOf(args[i])
    ];
  }
  final grounds = switch (guard.predicate) {
    'ground' || 'module' => args.length == 1,
    '=?=' => args.length == 2,
    final p =>
      _typeCheckOps.contains(p) && args.length == 1 ||
          _comparisonOps.contains(p) && args.length == 2,
  };
  return grounds ? args.expand(variablesOf) : const [];
}

/// Whether no variable occurs in [term], an anonymous one included.
bool _isGround(Term term) {
  Term? t = term;
  while (t is ListTerm) {
    if (t.head != null && !_isGround(t.head!)) return false;
    t = t.tail;
  }
  return switch (t) {
    VarTerm() || UnderscoreTerm() => false,
    StructTerm(:final args) => args.every(_isGround),
    _ => true,
  };
}

/// The variable occurrences in [term], in order, the anonymous ones left out.
///
/// A list is walked along its spine in a loop and its elements by recursive
/// calls, so the depth used is the nesting of the term's elements and not the
/// length of a list (TGLP well-typing.tex, Definition "Well-Typed Clause",
/// puts no bound on a term's size).
List<VarTerm> variablesOf(Term term) {
  final out = <VarTerm>[];
  void walk(Term t0) {
    Term? t = t0;
    while (t is ListTerm) {
      if (t.head != null) walk(t.head!);
      t = t.tail;
    }
    if (t is VarTerm) {
      if (t.name != '_') out.add(t);
    } else if (t is StructTerm) {
      t.args.forEach(walk);
    }
  }

  walk(term);
  return out;
}
