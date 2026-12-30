// GLP Partial Evaluator
//
// A source-to-source transformation: defined guards (unit clauses called in
// guard position) are unfolded to the term matching of their arguments with the
// unit clause's (GLP-Spec appendix-guards.tex, "Defined guard predicates").

import 'ast.dart';
import 'error.dart';
import 'guard_groundness.dart';
import '../analysis/type_checker/root_scope.dart' show builtinProcedures;
import '../analysis/type_checker/type_ast.dart' show TypeEnvironment;

// ============================================================================
// THE SCOPE'S UNIT CLAUSES
// ============================================================================

/// The defined guards of [clauses] --- the clauses of a scope's procedures by
/// "name/arity" ([TypeEnvironment.scopeClauses]): each procedure of exactly one
/// clause, with no guard and no body, by the head arguments of that unit
/// clause (GLP-Spec appendix-guards.tex, "Defined guard predicates").  The
/// scope is passed in: until 2026-10-04 the root self.glp's were parsed from a
/// source the engine set once for the whole process.
Map<String, List<Term>> unitClausesOf(Map<String, List<Clause>> clauses) {
  final Map<String, List<Term>> unitClauses = {};
  for (final e in clauses.entries) {
    if (e.value.length != 1) continue;
    final clause = e.value.first;
    if (clause.guards != null && clause.guards!.isNotEmpty) continue;
    // A clause whose body is `true` is not a unit clause and defines no guard.
    if (clause.body != null && clause.body!.isNotEmpty) continue;
    unitClauses[e.key] = clause.head.args;
  }
  return unitClauses;
}

/// The defined guards [program]'s guards may call, by "name/arity", each with
/// the head arguments of its unit clause: [scope]'s and the program's own, the
/// program's shadowing the scope's.
Map<String, List<Term>> definedGuardsOf(Program program,
        {TypeEnvironment? scope}) =>
    {
      ...unitClausesOf(scope?.scopeClauses ?? const {}),
      ...PartialEvaluator()._collectUnitClauses(program),
    };

/// The guard predicates ("name/arity") [program]'s guards unfold as defined
/// guards ([definedGuardsOf]).  The type checker asks it of a clause as
/// written, to check a defined guard's arguments as a built-in guard's are
/// (TGLP typed-glp.tex, "Type checking of guards").
Set<String> definedGuardKeys(Program program, {TypeEnvironment? scope}) =>
    definedGuardsOf(program, scope: scope).keys.toSet();

// ============================================================================
// UNIFICATION RESULTS
// ============================================================================

/// Result of compile-time GLP unification for partial evaluation
sealed class UnifyResult {}

class UnifySuccess extends UnifyResult {
  final Map<String, Term> substitution;
  UnifySuccess(this.substitution);
}

class UnifyFail extends UnifyResult {
  final String reason;
  UnifyFail(this.reason);
}

class UnifySuspend extends UnifyResult {
  final Set<String> unboundReaders;
  UnifySuspend(this.unboundReaders);
}

/// The reader occurs again in the clause and no guard makes it ground, where
/// the unit clause's argument has a variable.
class UnifyNotGround extends UnifyResult {
  final String reader;
  UnifyNotGround(this.reader);
}

// ============================================================================
// PARTIAL EVALUATOR
// ============================================================================

/// Partial evaluator for GLP programs
class PartialEvaluator {
  int _varCounter = 0;

  /// The readers that occur more than once in the clause being transformed,
  /// and the variables its guards make ground.
  final Set<String> _repeatedReaders = {};
  final Set<String> _grounded = {};

  /// Transform all defined guards in a program.
  /// Call this before SRSW analysis.
  ///
  /// The defined guards are [scope]'s unit clauses and the program's own, the
  /// program's shadowing the scope's: the scope is the one the program is
  /// checked in, passed in ([TypeEnvironment.scopeClauses]); a linked program
  /// carries the root self.glp's among its own procedures and needs none.
  Program transformDefinedGuards(Program program, {TypeEnvironment? scope}) {
    final unitClauses = definedGuardsOf(program, scope: scope);
    final allProcedures = _collectAllProcedures(program);

    List<Procedure> transformedProcedures = [];

    for (final procedure in program.procedures) {
      List<Clause> transformedClauses = [];

      for (final clause in procedure.clauses) {
        final transformed = _transformClause(clause, unitClauses, allProcedures);
        transformedClauses.add(transformed);
      }

      transformedProcedures.add(Procedure(
        procedure.name,
        procedure.arity,
        transformedClauses,
        procedure.line,
        procedure.column,
      ));
    }

    return Program(transformedProcedures, program.line, program.column);
  }

  /// Collect all procedures from program.
  /// Returns set of "name/arity" for all defined procedures.
  Set<String> _collectAllProcedures(Program program) {
    final Set<String> procedures = {};
    for (final proc in program.procedures) {
      procedures.add('${proc.name}/${proc.arity}');
    }
    return procedures;
  }

  /// Collect unit clauses from program.
  /// Returns map from "name/arity" to list of head arguments.
  /// A unit clause has exactly one clause, no guards and no body: "a unit
  /// clause p(T1,...,Tn). defines a guard predicate" (GLP-Spec
  /// appendix-guards.tex, Defined guard predicates).  A clause whose body is
  /// `true` has a body, so it is not one and defines no guard; until
  /// 2026-10-02 it counted as one.
  Map<String, List<Term>> _collectUnitClauses(Program program) {
    final Map<String, List<Term>> unitClauses = {};

    for (final proc in program.procedures) {
      // Must have exactly one clause
      if (proc.clauses.length != 1) continue;

      final clause = proc.clauses.first;

      // Must have no guards
      if (clause.guards != null && clause.guards!.isNotEmpty) continue;

      // Must have no body
      if (clause.body != null && clause.body!.isNotEmpty) continue;

      // This is a unit clause
      final key = '${proc.name}/${proc.arity}';
      unitClauses[key] = clause.head.args;
    }

    return unitClauses;
  }

  /// Transform a clause by reducing defined guards.
  /// Returns transformed clause.
  /// Throws CompileError if:
  ///   - Guard cannot be reduced (suspend) or always fails
  ///   - Guard calls a non-unit-clause procedure (multiple clauses or has guards/body)
  Clause _transformClause(
    Clause clause,
    Map<String, List<Term>> unitClauses,
    Set<String> allProcedures,
  ) {
    if (clause.guards == null || clause.guards!.isEmpty) {
      return clause; // No guards, nothing to transform
    }

    var currentHead = clause.head;
    var currentGuards = List<Guard>.from(clause.guards!);
    var currentBody = clause.body != null ? List<Goal>.from(clause.body!) : null;
    bool changed = true;
    _grounded.clear();

    // Fixpoint iteration - keep processing until no more defined guards
    while (changed) {
      changed = false;
      List<Guard> remainingGuards = [];

      for (int i = 0; i < currentGuards.length; i++) {
        final guard = currentGuards[i];
        final key = '${guard.predicate}/${guard.args.length}';

        if (unitClauses.containsKey(key)) {
          // This is a defined guard - reduce it
          // Rename unit clause variables to fresh names
          final renamedArgs = _renameUnitClauseVars(unitClauses[key]!);
          _countReaders(currentHead, currentGuards, currentBody, unitClauses);

          // Unify guard arguments with unit clause arguments
          final result = _glpUnifyForPE(guard.args, renamedArgs);

          switch (result) {
            case UnifyFail(:final reason):
              throw CompileError(
                'Defined guard "${guard.predicate}(${guard.args.join(", ")})" can never succeed.\n'
                '  Unit clause: ${guard.predicate}(${unitClauses[key]!.join(", ")})\n'
                '  Reason: $reason\n'
                '  This clause is unreachable.',
                guard.line,
                guard.column,
                phase: 'analyzer'
              );

            case UnifySuspend(:final unboundReaders):
              throw CompileError(
                'Cannot reduce defined guard "${guard.predicate}(${guard.args.join(", ")})" at compile time.\n'
                '  Unit clause: ${guard.predicate}(${unitClauses[key]!.join(", ")})\n'
                '  Unbound readers: ${unboundReaders.map((r) => "$r?").join(", ")}\n'
                '  Defined guards must be fully reducible at compile time.',
                guard.line,
                guard.column,
                phase: 'analyzer'
              );

            case UnifyNotGround(:final reader):
              throw CompileError(
                '$reader? occurs in the defined guard "${guard.predicate}(${guard.args.join(", ")})" and again in the clause, and no guard makes it ground.\n'
                '  Unit clause: ${guard.predicate}(${unitClauses[key]!.join(", ")})\n'
                '  Add the guard ground($reader?) if it is to be ground.',
                guard.line,
                guard.column,
                phase: 'analyzer'
              );

            case UnifySuccess(:final substitution):
              // What a ground reader is matched with is ground.
              for (final name in _grounded.toList()) {
                final value = substitution['$name?'];
                if (value != null) {
                  _grounded.addAll(variablesOf(value).map((v) => v.name));
                }
              }

              // Apply substitution to head
              currentHead = _applySubstitutionToAtom(currentHead, substitution);

              // Apply substitution to remaining guards (not yet processed)
              final restGuards = currentGuards.sublist(i + 1)
                  .map((g) => _applySubstitutionToGuard(g, substitution))
                  .toList();

              // Apply to already-collected remaining guards
              remainingGuards = remainingGuards
                  .map((g) => _applySubstitutionToGuard(g, substitution))
                  .toList();

              // Apply substitution to body
              if (currentBody != null) {
                currentBody = currentBody
                    .map((g) => _applySubstitutionToGoal(g, substitution))
                    .toList();
              }

              // Update guards list and restart
              currentGuards = [...remainingGuards, ...restGuards];
              changed = true;
              break; // restart the while loop
          }

          if (changed) break; // restart outer loop
        } else {
          // Not a unit clause - check if it's a builtin or an error
          if (builtinProcedures.contains(key)) {
            // Builtin guard (like integer/1, ground/1) - keep it
            remainingGuards.add(guard);
          } else if (allProcedures.contains(key)) {
            // Procedure exists but is NOT a single unit clause
            // This is an error - can't call non-unit-clause procedures in guards
            throw CompileError(
              'Cannot call "${guard.predicate}/${guard.args.length}" in guard position.\n'
              '  Only builtin guards and single-unit-clause procedures can appear in guards.\n'
              '  The procedure "${guard.predicate}" has multiple clauses or non-unit clauses.',
              guard.line,
              guard.column,
              phase: 'partial_evaluator'
            );
          } else {
            // Unknown guard - could be undefined, let later phases handle it
            // For now, keep it (type checker will catch undefined procedures)
            remainingGuards.add(guard);
          }
        }
      }

      if (!changed) {
        // No more defined guards to reduce
        currentGuards = remainingGuards;
      }
    }

    return Clause(
      currentHead,
      guards: currentGuards.isEmpty ? null : currentGuards,
      body: currentBody,
      line: clause.line,
      column: clause.column,
    );
  }

  /// Set [_repeatedReaders] and add to [_grounded] for a clause of [head],
  /// [guards] and [body].
  void _countReaders(Atom head, List<Guard> guards, List<Goal>? body,
      Map<String, List<Term>> unitClauses) {
    _repeatedReaders.clear();
    final seen = <String>{};
    void count(Term t) {
      for (final v in variablesOf(t)) {
        if (v.isReader && !seen.add(v.name)) _repeatedReaders.add(v.name);
      }
    }

    head.args.forEach(count);
    for (final g in guards) {
      g.args.forEach(count);
      _grounded.addAll(groundedBy(g, unitClauses).map((v) => v.name));
    }
    for (final g in body ?? const <Goal>[]) {
      g.args.forEach(count);
    }
  }

  /// [term], an argument of the unit clause that the reader X? is matched with,
  /// with a name for each anonymous variable: X? occurs again in the clause,
  /// and there it has the value of the variable too.
  Term _named(Term term) => _mapVariables(
      term,
      (v) => v,
      (u) => VarTerm('PE${_varCounter++}', !_isWriterTerm(u), u.line, u.column));

  /// The value of X? where X is matched with [term]: the variables of [term]
  /// are assigned the parts of the value, so each occurs in it as a reader.
  Term _valueOf(Term term) => _mapVariables(
      term, (v) => VarTerm(v.name, true, v.line, v.column), (u) => u);

  /// [term] with [onVar] applied to each named variable and [onAnonymous] to
  /// each `_`.  A list is walked along its spine in a loop, as elsewhere here.
  Term _mapVariables(Term term, Term Function(VarTerm) onVar,
      Term Function(Term) onAnonymous) {
    if (term is ListTerm && !term.isNil) {
      final cells = <ListTerm>[];
      final heads = <Term?>[];
      Term? t = term;
      while (t is ListTerm && !t.isNil) {
        cells.add(t);
        heads.add(
            t.head != null ? _mapVariables(t.head!, onVar, onAnonymous) : null);
        t = t.tail;
      }
      Term? mapped =
          t != null ? _mapVariables(t, onVar, onAnonymous) : null;
      for (var i = cells.length - 1; i >= 0; i--) {
        mapped = ListTerm(heads[i], mapped, cells[i].line, cells[i].column);
      }
      return mapped!;
    }
    if (_isUnderscore(term)) return onAnonymous(term);
    if (term is VarTerm) return onVar(term);
    if (term is StructTerm) {
      return StructTerm(
          term.functor,
          [for (final a in term.args) _mapVariables(a, onVar, onAnonymous)],
          term.line,
          term.column);
    }
    return term;
  }

  /// Rename the variables of the unit clause's arguments apart, to fresh
  /// names of the one scheme, PE0, PE1, ...; an anonymous variable, any whose
  /// name begins with `_` (GLP paper, glp.tex:195), is left as it is.  This
  /// is the one partial evaluator, used by the type check and by compilation
  /// alike (GLP #11 Cowork, Code_inbox 2026-11-03 16:40 UTC, item 1; until
  /// 2026-11-05 the analyzer carried a second copy, which no code called, and
  /// this one renamed `_X`).
  List<Term> _renameUnitClauseVars(List<Term> args) {
    // First, collect all variable names in the unit clause
    final varNames = <String>{};
    for (final arg in args) {
      _collectVarNames(arg, varNames);
    }

    // Build renaming map (skip underscores)
    final Map<String, String> renaming = {};
    for (final name in varNames) {
      if (!name.startsWith('_')) {
        renaming[name] = 'PE${_varCounter++}';
      }
    }

    // Apply renaming to all args
    return args.map((arg) => _applyRenaming(arg, renaming)).toList();
  }

  /// Collect all variable names in a term
  ///
  /// A list is walked along its spine in a loop and its elements by recursive
  /// calls, so the depth used is the nesting of the term's elements and not the
  /// length of a list (TGLP well-typing.tex, Definition "Well-Typed Clause",
  /// puts no bound on a term's size).
  void _collectVarNames(Term term, Set<String> names) {
    Term? t = term;
    while (t is ListTerm) {
      if (t.head != null) _collectVarNames(t.head!, names);
      t = t.tail;
    }
    if (t is VarTerm) {
      names.add(t.name);
    } else if (t is StructTerm) {
      for (final arg in t.args) {
        _collectVarNames(arg, names);
      }
    }
  }

  /// Apply variable renaming to a term recursively
  ///
  /// A list is walked along its spine in a loop and its elements by recursive
  /// calls, so the depth used is the nesting of the term's elements and not the
  /// length of a list (TGLP well-typing.tex, Definition "Well-Typed Clause",
  /// puts no bound on a term's size).
  Term _applyRenaming(Term term, Map<String, String> renaming) {
    if (term is ListTerm) {
      final cells = <ListTerm>[];
      final heads = <Term?>[];
      Term? t = term;
      while (t is ListTerm) {
        cells.add(t);
        heads.add(t.head != null ? _applyRenaming(t.head!, renaming) : null);
        t = t.tail;
      }
      Term? renamed = t != null ? _applyRenaming(t, renaming) : null;
      for (var i = cells.length - 1; i >= 0; i--) {
        renamed = ListTerm(heads[i], renamed, cells[i].line, cells[i].column);
      }
      return renamed!;
    }
    if (term is VarTerm) {
      if (term.name == '_') {
        // Underscore stays as underscore
        return UnderscoreTerm(term.line, term.column);
      }
      if (renaming.containsKey(term.name)) {
        return VarTerm(renaming[term.name]!, term.isReader, term.line, term.column);
      }
      return term;
    } else if (term is StructTerm) {
      return StructTerm(
        term.functor,
        term.args.map((a) => _applyRenaming(a, renaming)).toList(),
        term.line,
        term.column,
      );
    } else if (term is UnderscoreTerm) {
      return term;
    } else {
      return term; // ConstTerm unchanged
    }
  }

  /// GLP unification for partial evaluation.
  /// callArgs: arguments from the guard call
  /// unitArgs: arguments from the unit clause (already renamed)
  UnifyResult _glpUnifyForPE(List<Term> callArgs, List<Term> unitArgs) {
    if (callArgs.length != unitArgs.length) {
      return UnifyFail('Arity mismatch: ${callArgs.length} vs ${unitArgs.length}');
    }

    Map<String, Term> substitution = {};
    Set<String> suspensionSet = {};

    // Phase 1: Collection - process each argument pair
    for (int i = 0; i < callArgs.length; i++) {
      final result = _unifyTerms(callArgs[i], unitArgs[i], substitution, suspensionSet);
      if (result != null) {
        return result; // Failure
      }
    }

    // Phase 2: Resolution - check if suspended readers are resolved
    Set<String> unresolvedReaders = {};
    for (final readerName in suspensionSet) {
      // Reader X? suspends if X is not in substitution domain
      if (!substitution.containsKey(readerName)) {
        unresolvedReaders.add(readerName);
      }
    }

    if (unresolvedReaders.isNotEmpty) {
      return UnifySuspend(unresolvedReaders);
    }

    // Resolve substitution chains
    final resolved = _resolveSubstitution(substitution);
    return UnifySuccess(resolved);
  }

  /// The unit clause's writer [key] is matched with [value].  A call writer
  /// that was matched with its reader before has the value too.
  void _substSet(Map<String, Term> subst, String key, Term value) {
    if (subst.containsKey(key)) {
      final old = subst[key]!;
      if (old is VarTerm && !old.isReader) {
        if (!subst.containsKey(old.name)) {
          subst[old.name] = value;
        }
      }
    }
    subst[key] = value;
  }

  /// Unify two terms, updating substitution and suspension set.
  /// Returns UnifyFail on structural mismatch, null on success.
  UnifyResult? _unifyTerms(
    Term callArg,
    Term unitArg,
    Map<String, Term> subst,
    Set<String> suspSet
  ) {
    // Two non-empty lists, matched along their spines in a loop and their
    // elements by recursive calls, as the list case below matches them: so
    // the depth used is the nesting of the terms' elements and not the length
    // of a list (TGLP well-typing.tex, Definition "Well-Typed Clause", puts no
    // bound on a term's size).
    while (callArg is ListTerm &&
        unitArg is ListTerm &&
        !callArg.isNil &&
        !unitArg.isNil) {
      if (callArg.head != null && unitArg.head != null) {
        final headResult = _unifyTerms(callArg.head!, unitArg.head!, subst, suspSet);
        if (headResult != null) return headResult;
      }
      if (callArg.tail == null || unitArg.tail == null) return null;
      callArg = callArg.tail!;
      unitArg = unitArg.tail!;
    }

    // Handle underscore on either side - always succeeds, no binding
    if (_isUnderscore(callArg) || _isUnderscore(unitArg)) {
      // Except a writer against a writer: `_` is a writer of its own (GLP-Spec
      // glp.tex, Remark "Anonymous Variables"), and a call writer against a
      // head writer fails (appendix-term-matching.tex, row "Writer X1", column
      // "Writer X2").  Until 2026-10-02 it was passed over.
      if (_isWriterTerm(callArg) && _isWriterTerm(unitArg)) {
        return UnifyFail('Writer $callArg cannot match the head writer $unitArg');
      }
      return null; // success, continue
    }

    // Case: call arg is writer (VarTerm, not reader)
    if (callArg is VarTerm && !callArg.isReader) {
      if (unitArg is VarTerm && !unitArg.isReader) {
        // Call writer vs head writer: FAIL.  GLP-Spec appendix-term-matching.tex,
        // Definition "Term Matching": row "Writer X1", column "Writer X2".
        // Until 2026-10-02 the unit writer was aliased to the call writer.
        return UnifyFail(
            'Writer ${callArg.name} cannot match the head writer ${unitArg.name}');
      } else if (unitArg is VarTerm && unitArg.isReader) {
        // Call writer vs head reader: the call writer is assigned the reader
        // (GLP-Spec appendix-term-matching.tex, row "Writer X1", column
        // "Reader X2?").  Where the unit clause's writer has been matched, the
        // call writer has what it was matched with; else it stands for it.
        // Until 2026-12-30 it stood for it in both cases, and what the unit
        // clause's writer was matched with was lost.
        final matched = subst[unitArg.name];
        if (matched != null) {
          subst[callArg.name] = matched;
        } else {
          subst[unitArg.name] = callArg;
        }
      } else {
        // Writer vs constant/structure: bind call writer to unit arg
        subst[callArg.name] = unitArg;
      }
      return null;
    }

    // Case: call arg is reader
    if (callArg is VarTerm && callArg.isReader) {
      final writerName = callArg.name; // X? refers to writer X

      if (unitArg is VarTerm && !unitArg.isReader) {
        // Reader vs Writer: alias unit writer to call writer
        _substSet(subst, unitArg.name,
            VarTerm(writerName, false, callArg.line, callArg.column));
      } else if (unitArg is VarTerm && unitArg.isReader) {
        // Goal reader vs head reader: FAIL.  GLP-Spec appendix-term-matching.tex,
        // Definition "Term Matching": row "Reader X1?", column "Reader X2?".
        // Until 2026-10-02 the two were aliased and the goal suspended.
        return UnifyFail(
            'Reader $writerName? cannot match the head reader ${unitArg.name}?');
      } else {
        // Reader vs constant/structure: the head's X is matched with the unit
        // argument in X?'s place, and any other occurrence of X? has the value
        // ([_valueOf]).  Where the argument has a variable, its value occurs
        // more than once then, so X? must be ground (GLP-Spec glp.tex, Remark
        // "Guards and SRSW").  Until 2026-12-30 the other occurrences were
        // given the unit argument itself, its writers a second time.
        suspSet.add(writerName);
        if (!_repeatedReaders.contains(writerName)) {
          subst[writerName] = unitArg;
          return null;
        }
        if (!_grounded.contains(writerName) && _hasVariable(unitArg)) {
          return UnifyNotGround(writerName);
        }
        final value = subst['$writerName?'];
        if (value != null) {
          // X? a second time in this guard: its value is matched again.
          return _unifyTerms(value, unitArg, subst, suspSet);
        }
        final named = _named(unitArg);
        subst[writerName] = named;
        subst['$writerName?'] = _valueOf(named);
      }
      return null;
    }

    // Case: call arg is constant
    if (callArg is ConstTerm) {
      if (unitArg is ConstTerm) {
        if (callArg.value == unitArg.value) {
          return null; // match
        } else {
          return UnifyFail('Constant mismatch: ${callArg.value} vs ${unitArg.value}');
        }
      } else if (unitArg is VarTerm && !unitArg.isReader) {
        // Constant vs Writer: bind unit writer to constant
        _substSet(subst, unitArg.name, callArg);
        return null;
      } else if (unitArg is VarTerm && unitArg.isReader) {
        // Constant vs head reader: FAIL (appendix-term-matching.tex, row "Term
        // f1/n1", column "Reader X2?"; a constant is f/0).  Until 2026-10-02 the
        // head reader was bound to the constant.
        return UnifyFail(
            'Constant ${callArg.value} cannot match the head reader ${unitArg.name}?');
      } else {
        return UnifyFail('Constant ${callArg.value} cannot match structure $unitArg');
      }
    }

    // Case: call arg is structure
    if (callArg is StructTerm) {
      if (unitArg is StructTerm) {
        if (callArg.functor != unitArg.functor || callArg.args.length != unitArg.args.length) {
          return UnifyFail('Functor mismatch: ${callArg.functor}/${callArg.args.length} vs ${unitArg.functor}/${unitArg.args.length}');
        }
        // Recurse on arguments
        for (int i = 0; i < callArg.args.length; i++) {
          final result = _unifyTerms(callArg.args[i], unitArg.args[i], subst, suspSet);
          if (result != null) return result;
        }
        return null;
      } else if (unitArg is VarTerm && !unitArg.isReader) {
        _substSet(subst, unitArg.name, callArg);
        return null;
      } else if (unitArg is VarTerm && unitArg.isReader) {
        // Structure vs head reader: FAIL (appendix-term-matching.tex, row "Term
        // f1/n1", column "Reader X2?").  Until 2026-10-02 the head reader was
        // bound to the structure.
        return UnifyFail(
            'Structure ${callArg.functor} cannot match the head reader ${unitArg.name}?');
      } else {
        return UnifyFail('Structure ${callArg.functor} cannot match $unitArg');
      }
    }

    // Case: call arg is list
    if (callArg is ListTerm) {
      if (unitArg is ListTerm) {
        // Both nil
        if (callArg.isNil && unitArg.isNil) {
          return null;
        }
        // One nil, one not
        if (callArg.isNil != unitArg.isNil) {
          return UnifyFail('List structure mismatch: nil vs non-nil');
        }
        // Both non-nil - recurse on head and tail (the loop at the top of
        // this function matches two non-empty lists before this case)
        if (callArg.head != null && unitArg.head != null) {
          final headResult = _unifyTerms(callArg.head!, unitArg.head!, subst, suspSet);
          if (headResult != null) return headResult;
        }
        if (callArg.tail != null && unitArg.tail != null) {
          final tailResult = _unifyTerms(callArg.tail!, unitArg.tail!, subst, suspSet);
          if (tailResult != null) return tailResult;
        }
        return null;
      } else if (unitArg is VarTerm && !unitArg.isReader) {
        _substSet(subst, unitArg.name, callArg);
        return null;
      } else if (unitArg is VarTerm && unitArg.isReader) {
        // List vs head reader: FAIL (appendix-term-matching.tex, row "Term
        // f1/n1", column "Reader X2?"; a list is '[]'/0 or '.'/2).  Until
        // 2026-10-02 the head reader was bound to the list.
        return UnifyFail('List cannot match the head reader ${unitArg.name}?');
      } else {
        return UnifyFail('List cannot match $unitArg');
      }
    }

    return UnifyFail('Unhandled case: ${callArg.runtimeType} vs ${unitArg.runtimeType}');
  }

  bool _hasVariable(Term term) {
    var found = false;
    _mapVariables(term, (v) {
      found = true;
      return v;
    }, (u) {
      found = true;
      return u;
    });
    return found;
  }

  bool _isUnderscore(Term term) {
    return term is UnderscoreTerm || (term is VarTerm && term.name == '_');
  }

  /// A writer occurrence, named or anonymous.
  bool _isWriterTerm(Term term) =>
      (term is UnderscoreTerm && !term.isReader) ||
      (term is VarTerm && !term.isReader);

  /// Resolve substitution chains.
  /// If σ = {X → Y, Y → f(Z)}, result is {X → f(Z), Y → f(Z)}
  Map<String, Term> _resolveSubstitution(Map<String, Term> subst) {
    Map<String, Term> resolved = {};
    for (final entry in subst.entries) {
      resolved[entry.key] = _resolveTerm(entry.value, subst, {});
    }
    return resolved;
  }

  /// Resolve a term by following variable chains
  ///
  /// A list is walked along its spine in a loop and its elements by recursive
  /// calls, each given a copy of [visited] as the recursion gave it, so the
  /// depth used is the nesting of the term's elements and not the length of a
  /// list (TGLP well-typing.tex, Definition "Well-Typed Clause", puts no bound
  /// on a term's size).
  Term _resolveTerm(Term term, Map<String, Term> subst, Set<String> visited) {
    if (term is ListTerm && !term.isNil) {
      final cells = <ListTerm>[];
      final heads = <Term?>[];
      Term? t = term;
      while (t is ListTerm && !t.isNil) {
        cells.add(t);
        heads.add(
            t.head != null ? _resolveTerm(t.head!, subst, {...visited}) : null);
        t = t.tail;
      }
      Term? resolved = t != null ? _resolveTerm(t, subst, {...visited}) : null;
      for (var i = cells.length - 1; i >= 0; i--) {
        resolved = ListTerm(heads[i], resolved, cells[i].line, cells[i].column);
      }
      return resolved!;
    }
    if (term is VarTerm) {
      if (visited.contains(term.name)) {
        // Cycle - return as is
        return term;
      }
      final value = term.isReader ? subst['${term.name}?'] : null;
      if (value != null) {
        visited.add(term.name);
        return _resolveTerm(value, subst, visited);
      }
      if (subst.containsKey(term.name)) {
        visited.add(term.name);
        final resolved = _resolveTerm(subst[term.name]!, subst, visited);
        // Preserve reader status if resolving to another variable
        if (term.isReader && resolved is VarTerm && !resolved.isReader) {
          return VarTerm(resolved.name, true, resolved.line, resolved.column);
        }
        return resolved;
      }
      return term;
    }
    if (term is StructTerm) {
      return StructTerm(
        term.functor,
        term.args.map((a) => _resolveTerm(a, subst, {...visited})).toList(),
        term.line,
        term.column,
      );
    }
    return term; // Constants, underscores, the empty list, etc.
  }

  /// Apply substitution to a term
  ///
  /// A list is walked along its spine in a loop and its elements by recursive
  /// calls, so the depth used is the nesting of the term's elements and not the
  /// length of a list (TGLP well-typing.tex, Definition "Well-Typed Clause",
  /// puts no bound on a term's size).
  Term _applySubstitution(Term term, Map<String, Term> subst) {
    if (term is ListTerm && !term.isNil) {
      final cells = <ListTerm>[];
      final heads = <Term?>[];
      Term? t = term;
      while (t is ListTerm && !t.isNil) {
        cells.add(t);
        heads.add(t.head != null ? _applySubstitution(t.head!, subst) : null);
        t = t.tail;
      }
      Term? applied = t != null ? _applySubstitution(t, subst) : null;
      for (var i = cells.length - 1; i >= 0; i--) {
        applied = ListTerm(heads[i], applied, cells[i].line, cells[i].column);
      }
      return applied!;
    }
    if (term is VarTerm) {
      if (term.name == '_') return term; // underscore unchanged
      final varName = term.name;
      final value = term.isReader ? subst['$varName?'] : null;
      if (value != null) return _applySubstitution(value, subst);
      if (subst.containsKey(varName)) {
        final replacement = subst[varName]!;
        // If original was reader and replacement is a writer var, make it reader
        if (term.isReader && replacement is VarTerm && !replacement.isReader) {
          return VarTerm(replacement.name, true, replacement.line, replacement.column);
        }
        return _applySubstitution(replacement, subst);
      }
      return term;
    }
    if (term is StructTerm) {
      return StructTerm(
        term.functor,
        term.args.map((a) => _applySubstitution(a, subst)).toList(),
        term.line,
        term.column,
      );
    }
    if (term is UnderscoreTerm) {
      return term;
    }
    return term; // ConstTerm unchanged
  }

  /// Apply substitution to an Atom (head)
  Atom _applySubstitutionToAtom(Atom atom, Map<String, Term> subst) {
    return Atom(
      atom.functor,
      atom.args.map((a) => _applySubstitution(a, subst)).toList(),
      atom.line,
      atom.column,
    );
  }

  /// Apply substitution to a Guard
  Guard _applySubstitutionToGuard(Guard guard, Map<String, Term> subst) {
    return Guard(
      guard.predicate,
      guard.args.map((a) => _applySubstitution(a, subst)).toList(),
      guard.line,
      guard.column,
    );
  }

  /// Apply substitution to a Goal, preserving RemoteGoal and SpawnGoal types.
  Goal _applySubstitutionToGoal(Goal goal, Map<String, Term> subst) {
    // Preserve RemoteGoal (M # proc(...)); its module is a name, which no
    // substitution touches.
    if (goal is RemoteGoal) {
      final newInnerGoal = _applySubstitutionToGoal(goal.goal, subst);
      return RemoteGoal(goal.module, newInnerGoal, goal.line, goal.column);
    }
    // Preserve SpawnGoal (Goal@Agent)
    if (goal is SpawnGoal) {
      final newInnerGoal = _applySubstitutionToGoal(goal.innerGoal, subst);
      return SpawnGoal(newInnerGoal, goal.agentId, goal.line, goal.column);
    }
    return Goal(
      goal.functor,
      goal.args.map((a) => _applySubstitution(a, subst)).toList(),
      goal.line,
      goal.column,
    );
  }
}
