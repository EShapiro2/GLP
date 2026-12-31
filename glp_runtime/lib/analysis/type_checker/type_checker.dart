// lib/analysis/type_checker/type_checker.dart
//
// Main type checker implementing GLP well-typed program checking.
// Specification: TGLP, the well-typed program (typed-glp.tex, Definition
// "Typed GLP Program"; well-typing.tex, Definition "Well-Typed Clause" and
// input coverage).
//
// A typed GLP program P = (Cs, D) is well-typed if:
// 1. Covariance: Every clause C ∈ Cs is well-typed by D
// 2. Contravariance: Every input path in every procedure type in D has
//    a clause C ∈ Cs that accepts it

import 'type_ast.dart';
import 'param_expansion.dart';
import 'program_dfa.dart';
import 'subtyping.dart' show isSubtype, withParametersNotBelowOpaque;
import 'mode.dart';
import 'type_environment_builder.dart';
import 'well_typed_clause.dart' as wtc;
import 'clause_validation.dart';
import 'root_scope.dart'
    show catalogueAnyTerm, isBuiltinProcedure, rootHelpersAnyTerm;
import '../../compiler/ast.dart' as ast;
import '../../compiler/lexer.dart';
import '../../compiler/parser.dart';
import '../../compiler/error.dart';
import '../../compiler/partial_evaluator.dart' show definedGuardKeys;

// =============================================================================
// Result Types
// =============================================================================

/// Result of type checking a program
class TypeCheckResult {
  final List<TypeError> errors;

  TypeCheckResult(this.errors);

  bool get isWellTyped => errors.isEmpty;

  @override
  String toString() {
    final sb = StringBuffer();
    if (errors.isNotEmpty) {
      sb.writeln('Type Errors:');
      for (final e in errors) {
        sb.writeln('  $e');
      }
    }
    if (isWellTyped) {
      sb.writeln('Program is well-typed.');
    }
    return sb.toString();
  }
}

/// A type error
class TypeError {
  final String message;
  final int line;
  final int column;
  final String? clauseText;

  TypeError(this.message, this.line, this.column, [this.clauseText]);

  @override
  String toString() {
    final loc = 'line $line, column $column';
    return '$message at $loc${clauseText != null ? '\n    in: $clauseText' : ''}';
  }
}

/// Error for uncovered input alternative
class CoverageError {
  final String procedure;
  final int argIndex;
  final String uncoveredLabel;
  final _LabelPath _path;

  CoverageError._(
      this.procedure, this.argIndex, this.uncoveredLabel, this._path);

  /// The path of the alternative, written out only when it is read: each
  /// path of a list in a head runs down its spine, so the paths of all the
  /// alternatives of a list are text quadratic in its length.
  String get path => _path.toString();

  @override
  String toString() =>
      '$procedure argument $argIndex: uncovered alternative "$uncoveredLabel" at path: $path';
}

/// The lines of the message of [errors], the uncovered alternatives of one
/// input argument in the order of the walk: the first in full and the number
/// of the others, as an ill-typed term's error prints its first inconsistent
/// path and the number of the rest (well_typed_clause.dart, termErrorLines;
/// GLP #9 Cowork, Code_inbox 2026-10-20 22:54 UTC, item 3: "the input-coverage
/// error prints the first uncovered path and the number of the rest, as the
/// ill-typed term's error does").  Every uncovered alternative printed with
/// its full path was text quadratic in a list's length: a clause of 2000,
/// 4000 and 8000 integers at an input printed 34, 136 and 545 MB (Code #12,
/// 2026-10-20 11:08 UTC).
String coverageErrorLines(List<CoverageError> errors) {
  final first = errors.first.toString();
  final rest = errors.length - 1;
  if (rest == 0) return first;
  return '$first\n  and $rest more uncovered '
      '${rest == 1 ? 'alternative' : 'alternatives'} of the argument';
}

/// A path of the input argument's type in the walk of
/// [TypeChecker._checkStateCoverage], as its last label and the path it
/// extends, the type's name at the root; written out when an error's message
/// is read, so that a step of the walk costs no copy of the path.
class _LabelPath {
  final _LabelPath? parent;
  final String label;

  _LabelPath(this.parent, this.label);

  @override
  String toString() {
    final labels = <String>[];
    for (_LabelPath? p = this; p != null; p = p.parent) {
      labels.add(p.label);
    }
    return labels.reversed.join(' → ');
  }
}

/// A structural path of the input argument (the argument indices taken from
/// it), as a node of a trie rooted at the argument, with the subterm at the
/// path in each clause's head, null where the clause has none there.  One
/// node per path, its children made once: a step of the walk descends one
/// argument of each clause's subterm, and a visited state is keyed by its
/// node, where a structural path written out at every step made the walk
/// quadratic in the length of a list in a head.
class _StructNode {
  final List<ast.Term?> terms;
  final Map<int, _StructNode> _children = {};

  _StructNode(this.terms);

  _StructNode child(int idx) => _children.putIfAbsent(
      idx, () => _StructNode([for (final t in terms) _argOf(t, idx)]));

  /// Argument [idx] (1-based) of [term]: of a structure its argument, of a
  /// non-empty list its head (1) or tail (2); null for a constant, a variable,
  /// the empty list or no term.
  static ast.Term? _argOf(ast.Term? term, int idx) {
    if (term is ast.StructTerm) {
      return idx < 1 || idx > term.args.length ? null : term.args[idx - 1];
    }
    if (term is ast.ListTerm && !term.isNil) {
      return idx == 1 ? term.head : (idx == 2 ? term.tail : null);
    }
    return null;
  }
}

/// A visit of a state, at its path and structural path, or an error, still to
/// come in [TypeChecker._checkStateCoverage].
class _CoverageItem {
  final CoverageError? error;
  final DFAState? state;
  final _LabelPath? path;
  final _StructNode? node;

  _CoverageItem.visit(DFAState this.state, _LabelPath this.path,
      _StructNode this.node)
      : error = null;

  _CoverageItem.error(CoverageError this.error)
      : state = null,
        path = null,
        node = null;
}

// =============================================================================
// Main Type Checker
// =============================================================================

/// The main type checker, implementing TGLP's well-typed program
class TypeChecker {
  final TypeEnvironment typeEnv;
  final ProgramDFA dfa;

  /// When non-null, call-site instantiations of parameterized procedures are
  /// recorded into it (for per-instantiation checking by the closure). A
  /// parameterized procedure has no well-typing of its own and is never given a
  /// verdict here under the wildcard `_` declaration — it is checked only per
  /// concrete instantiation (TGLP, programs and modules).
  final wtc.InstantiationCollector? collector;

  /// The defining clauses of a procedure, by "name/arity", or null where the
  /// procedure is defined outside the unit being checked.  Call-site
  /// instantiation reads them twice: the types they fix for a parameter are
  /// tried beside the types the sites of the call supply, and a binding is
  /// taken only where they are well-typed by the declaration it produces and
  /// accept its every input path (TGLP appendix-implementation-notes.tex, "The
  /// instantiation of a call"; def:instantiation; well_typed_clause.dart,
  /// _instantiateCalls).
  final wtc.CalleeClauses? callee;

  /// Whether the procedure of a "name/arity" key is parametrically well-typed
  /// (TGLP parameterized-types.tex, Definition "Parametrically Well-Typed"): a
  /// parameter of a call for which no type is supplied or fixed is left open
  /// where the callee is, the call checked with it open, and the call is
  /// refused where it is not (appendix-implementation-notes.tex, "The
  /// instantiation of a call", cc4a891; well_typed_clause.dart,
  /// [wtc.checkClause]).  Null takes every callee to be.
  final bool Function(String procKey)? isParametric;

  TypeChecker(this.typeEnv, {this.collector, this.callee, this.isParametric})
      : dfa = buildProgramDFA(typeEnv);

  /// Check a program (list of clauses) against declared types
  ///
  /// Implements the well-typed program (TGLP):
  /// 1. Covariance: Every clause is well-typed
  /// 2. Contravariance: Every input path is covered
  TypeCheckResult check(List<ast.Clause> clauses) {
    final errors = <TypeError>[];

    // =======================================================================
    // Phase 0: Validate clause terms (anonymous variable restrictions)
    // GLP-Spec Remark "Anonymous Variables" and TGLP "Anonymous variables":
    // an anonymous reader is not permitted in a clause, in the head or the
    // body, at any position.
    // =======================================================================
    for (final clause in clauses) {
      try {
        validateClauseHead(clause.head);
        // Validate guard arguments: a guard is a body goal here
        if (clause.guards != null) {
          for (final guard in clause.guards!) {
            for (final arg in guard.args) {
              validateClauseBody(arg);
            }
          }
        }
        // Validate body arguments
        if (clause.body != null) {
          for (final goal in clause.body!) {
            for (final arg in goal.args) {
              validateClauseBody(arg);
            }
          }
        }
      } on CompileError catch (e) {
        errors.add(TypeError(
          e.message,
          e.line,
          e.column,
          _clauseToString(clause),
        ));
      }
    }

    // If validation errors, return early
    if (errors.isNotEmpty) {
      return TypeCheckResult(errors);
    }

    // Group clauses by procedure (name/arity)
    final procedureClauses = <String, List<ast.Clause>>{};
    for (final clause in clauses) {
      final key = '${clause.head.functor}/${clause.head.arity}';
      procedureClauses.putIfAbsent(key, () => []).add(clause);
    }

    // Check each declared procedure
    for (final procDecl in typeEnv.procedures.values) {
      final key = procDecl.key;

      // An imported declaration types the cross-module call it names and
      // nothing else: "A cross-module call M # p(a1, ..., an) in module N is
      // well-typed if N contains a declaration imported procedure M#p(T1, ...,
      // Tn)" (TGLP modules.tex, "Cross-module type checking"), and it is
      // checked there, at the call (well_typed_clause.dart, _checkRemoteGoal).
      // It declares M#p, not p, so it never types this unit's own clauses for
      // p.  Until 2026-10-09 its key without the qualifier matched them, and an
      // import of other#q(Kind?) in a program's self.glp refused a module of
      // that program defining its own q(String?), x and y uncovered (Code #6,
      // 2026-10-07 09:34 UTC; GLP, 2026-10-09 18:38 UTC).  An imported
      // declaration with no qualifier is no form modules.tex has, and is left
      // as it was.
      if (procDecl.imported && procDecl.modulePath != null) continue;

      // A parameterized procedure is syntactic sugar with no well-typing of its
      // own: it is checked only per concrete instantiation (the closure below /
      // checkInstantiationsClosed), never under the wildcard `_` declaration —
      // which would accept a parameter-inspecting clause vacuously (unsound;
      // TGLP, programs and modules). Skip its wildcard verdict
      // here. Its call-site instantiations are collected when the monomorphic
      // callers' bodies are traversed below; calls inside its own (polymorphic)
      // body induce instantiations only once it is itself instantiated.
      if (typeEnv.paramProcDecls.containsKey(key)) {
        continue;
      }

      final procClauses = procedureClauses[key];

      // A declaration in scope with no clause here is defined elsewhere --- an
      // ancestor self.glp, an exposed module --- or is a codeless kernel.  A
      // declaration of the unit's own with no clause is the unit's error, and
      // [declaredWithoutClauses] reports it where the unit is known.
      if (procClauses == null || procClauses.isEmpty) continue;

      final procResult = _checkProcedure(procDecl, procClauses);
      errors.addAll(procResult.errors);
    }

    // A procedure with clauses and no declaration in scope is an error: "Every
    // procedure in Cs has exactly one type declaration in D" (TGLP typed-glp.tex,
    // Definition "Typed GLP Program", condition 1).  Until 2026-10-02 this was a
    // warning every loader discarded, and the procedure's clauses were never
    // checked.
    for (final entry in procedureClauses.entries) {
      if (!typeEnv.procedures.containsKey(entry.key) &&
          !typeEnv.paramProcDecls.containsKey(entry.key)) {
        final firstClause = entry.value.first;
        errors.add(TypeError(
          'Procedure ${entry.key} has no type declaration: every procedure of '
          'a typed GLP program has exactly one (TGLP Definition "Typed GLP '
          'Program", condition 1)',
          firstClause.line,
          firstClause.column,
          _clauseToString(firstClause),
        ));
      }
    }

    return TypeCheckResult(errors);
  }

  /// The guard meet errors of the DEFINED guards of [clauses], each clause
  /// taken as written, before the partial evaluator unfolds its defined guards
  /// ([wtc.definedGuardMeetErrors]): a defined guard's argument is checked as a
  /// built-in guard's is (TGLP typed-glp.tex, "Type checking of guards").
  /// [definedGuards] names the guard predicates the partial evaluator unfolds.
  /// A clause of a parameterized procedure is checked at each instantiation
  /// ([checkInstantiationsClosed]) and is passed by here unless
  /// [includeParameterized].
  List<TypeError> checkDefinedGuards(
      Iterable<ast.Clause> clauses, Set<String> definedGuards,
      {bool includeParameterized = false}) {
    final errors = <TypeError>[];
    for (final clause in clauses) {
      if (clause.guards == null || clause.guards!.isEmpty) continue;
      final key = '${clause.head.functor}/${clause.head.arity}';
      if (!includeParameterized && typeEnv.paramProcDecls.containsKey(key)) {
        continue;
      }
      if (!typeEnv.procedures.containsKey(key)) continue;
      // A guard atom this check cannot type (a type it cannot resolve) is the
      // clause check's to report: the unfolded clause is checked in full by
      // [check], and this check refuses only an empty meet.
      List<wtc.GuardMeetError> meetErrors;
      try {
        meetErrors =
            wtc.definedGuardMeetErrors(clause, definedGuards, dfa, typeEnv);
      } on Object {
        continue;
      }
      for (final e in meetErrors) {
        errors.add(TypeError(
            e.message, clause.line, clause.column, _clauseToString(clause)));
      }
    }
    return errors;
  }

  /// Check one procedure's clauses against a specific declaration, in this
  /// checker's environment. Used by the per-instantiation closure
  /// (checkInstantiationsClosed) to check a parameterized procedure's defining
  /// clauses against a concrete instantiation — the env is the instantiation's
  /// caller scope, with [decl] overriding the procedure entry.
  ///
  /// Covariance resolves the declaration through the environment, so the
  /// environment passed to the constructor must already bind this procedure to
  /// [decl]; contravariance uses [decl] directly.
  TypeCheckResult checkSingleProcedure(ProcDecl decl, List<ast.Clause> clauses,
      {Map<String, ProcDecl> activeInstantiations = const {}}) {
    return _checkProcedure(decl, clauses, activeInstantiations);
  }

  /// Check a single procedure against its declared type.
  ///
  /// [activeInstantiations] maps the key of each parameterized procedure being
  /// instantiated on the current derivation cycle to its monomorphic
  /// declaration. A body call to such a procedure is checked at that
  /// instantiation (monomorphic recursion), not re-inferred. Empty for the
  /// ordinary (monomorphic-clause) pass.
  TypeCheckResult _checkProcedure(ProcDecl decl, List<ast.Clause> clauses,
      [Map<String, ProcDecl> activeInstantiations = const {}]) {
    final errors = <TypeError>[];

    // =======================================================================
    // Condition 1: Covariance — check each clause is well-typed
    // =======================================================================
    for (final clause in clauses) {
      final clauseErrors =
          _checkClauseCovariance(clause, decl, activeInstantiations);
      errors.addAll(clauseErrors);
    }

    // =======================================================================
    // Condition 2: Contravariance — check input coverage
    // =======================================================================
    // Defined guards (receive/close/...) are unfolded into the clause head by
    // partial evaluation before type checking, so the (transformed) clauses are
    // the ones cond. 2 quantifies over: coverage runs on the guard-unfolded
    // heads. A channel consumer that unfolds only `receive` leaves ch([]) —
    // the closed read stream — uncovered, and must add a `close` clause.
    for (int argIndex = 1; argIndex <= decl.arity; argIndex++) {
      if (decl.isInputArg(argIndex - 1)) {
        final coverageErrors = _checkInputCoverage(clauses, decl, argIndex);
        errors.addAll(coverageErrors);
      }
    }

    return TypeCheckResult(errors);
  }

  // ===========================================================================
  // Covariance Checking (Condition 1)
  // ===========================================================================

  /// Check covariance for a single clause using well_typed_clause module
  List<TypeError> _checkClauseCovariance(ast.Clause clause, ProcDecl decl,
      [Map<String, ProcDecl> activeInstantiations = const {}]) {
    final errors = <TypeError>[];

    try {
      final result = wtc.checkClauseFromAst(clause, dfa, typeEnv,
          collector: collector,
          activeInstantiations: activeInstantiations,
          callee: callee,
          isParametric: isParametric);

      if (!result.isWellTyped) {
        // Convert ClauseErrors to TypeErrors
        for (final error in result.errors) {
          errors.add(TypeError(
            error.message,
            clause.line,
            clause.column,
            _clauseToString(clause),
          ));
        }
      }
    } on wtc.UndeclaredProcedureError catch (e) {
      errors.add(TypeError(
        'Undeclared procedure: ${e.functor}/${e.arity}',
        clause.line,
        clause.column,
        _clauseToString(clause),
      ));
    } catch (e) {
      // Catch other errors (type compilation failures, etc.)
      errors.add(TypeError(
        'Error checking clause: $e',
        clause.line,
        clause.column,
        _clauseToString(clause),
      ));
    }

    return errors;
  }

  // ===========================================================================
  // Contravariance Checking (Condition 2) - Structural Coverage
  // ===========================================================================

  /// Check that all input alternatives are covered by clause heads
  ///
  /// For input argument at position argIndex, we traverse the input type DFA
  /// and verify each transition (alternative) is covered by some clause.
  List<TypeError> _checkInputCoverage(
    List<ast.Clause> clauses,
    ProcDecl decl,
    int argIndex,
  ) {
    final errors = <TypeError>[];

    // Get the input type
    final argType = decl.argTypes[argIndex - 1];

    // Handle primitive/wildcard types (_ or _?)
    // Wildcard types are FINAL STATES requiring NO coverage checking.
    // The type _? means "accept any consumed term" - it does NOT mean
    // "clauses must cover all possible terms".
    if (argType is PrimitiveModeAlt) {
      return errors;  // No coverage check needed for wildcards
    }

    // Handle named type references
    final typeRef = argType as TypeRef;

    // For input arguments, we need the complement automaton (T?)
    // to check what values the argument can receive
    final inputTypeName = typeRef.isInput ? '${typeRef.name}?' : typeRef.name;

    // Get automaton for the input type
    Automaton inputAutomaton;
    try {
      inputAutomaton = dfa.getAutomaton(inputTypeName);
    } catch (e) {
      errors.add(TypeError(
        'Cannot get automaton for type $inputTypeName: $e',
        decl.line,
        decl.column,
      ));
      return errors;
    }

    // Track visited states to handle recursive types
    final visited = <(String, _StructNode)>{};

    // Check coverage starting from the start state, at the argument of each
    // clause's head
    final coverageErrors = _checkStateCoverage(
      inputAutomaton.startState,
      argIndex,
      _LabelPath(null, typeRef.name),
      visited,
      inputAutomaton,
      decl,
      _StructNode([
        for (final clause in clauses)
          argIndex <= clause.head.args.length
              ? clause.head.args[argIndex - 1]
              : null
      ]),
    );

    // One error for the argument: its first uncovered alternative and the
    // number of the others (coverageErrorLines).
    if (coverageErrors.isNotEmpty) {
      errors.add(TypeError(
        coverageErrorLines(coverageErrors),
        decl.line,
        decl.column,
      ));
    }

    return errors;
  }

  /// Check coverage at a DFA state and the states below it, at a path of the
  /// argument's type ([path]) and a structural path of the argument ([node],
  /// the argument indices taken from it and the subterm of each clause there)
  ///
  /// The states are visited with a stack of the visits and errors still to
  /// come, in the order of the recursive walk this replaces: each state's
  /// alternatives in turn, an accepted one checked in full before the next
  /// alternative, so [visited] grows and the errors are recorded in that order.
  /// A clause head whose input argument is a list descends a state for each
  /// cell, and a list of some 5000 elements overflowed the stack in the
  /// recursion: TGLP well-typing.tex, Definition "Well-Typed Clause", puts no
  /// bound on a term's size.  A step costs no copy of the paths and no walk
  /// from the argument's root (_LabelPath, _StructNode), so the walk is linear
  /// in the size of the heads.
  List<CoverageError> _checkStateCoverage(
    DFAState state,
    int argIndex,
    _LabelPath path,
    Set<(String, _StructNode)> visited,
    Automaton automaton,
    ProcDecl decl,
    _StructNode node,
  ) {
    final errors = <CoverageError>[];
    // The visits and errors still to come, the next at the end.
    final pending = <_CoverageItem>[
      _CoverageItem.visit(state, path, node),
    ];
    while (pending.isNotEmpty) {
      final item = pending.removeLast();
      final error = item.error;
      if (error != null) {
        errors.add(error);
        continue;
      }
      pending.addAll(_coverageStep(item.state!, argIndex, item.path!, visited,
              automaton, decl, item.node!)
          .reversed);
    }
    return errors;
  }

  /// One state of [_checkStateCoverage]: what comes of it, in order --- a
  /// visit of each alternative some clause accepts and an error for each that
  /// none does --- or nothing, where the state needs no coverage here.
  List<_CoverageItem> _coverageStep(
    DFAState state,
    int argIndex,
    _LabelPath path,
    Set<(String, _StructNode)> visited,
    Automaton automaton,
    ProcDecl decl,
    _StructNode node,
  ) {
    final items = <_CoverageItem>[];

    // Prevent infinite recursion on cyclic types. Key on (state, structural
    // path): a type may be reached at several structural positions (e.g. a
    // list head vs. a nested field), and coverage at a state depends on which
    // clause subterms sit at that path, so each (state, path) is a distinct
    // check.  A structural path is one node of the trie (_StructNode).
    // Termination holds because the structural path only grows by descending
    // into a constructor argument, and descent stops once clauses run out of
    // depth or a clause variable covers the position (finite clause terms
    // bound depth).
    if (!visited.add((state.name, node))) {
      return items;
    }

    // Leaf states (primitives) don't need structural coverage
    // They're covered by variables matching the appropriate mode
    // Primitive states are _ or _?
    if (state.baseName == '_') {
      return items;
    }

    // Final states also don't need further coverage
    if (state.isFinal) {
      return items;
    }

    // Check if any clause has a VARIABLE at this path position
    // If so, the variable covers ALL alternatives - no need to check further
    if (_anyClauseHasVariableAt(node)) {
      return items;  // Variable covers everything
    }

    // Enumerate this state's alternatives from the automaton that OWNS it.
    // The type DFA is modular: each named type has its own automaton holding
    // only its one-level transitions, and a nested type reference resolves to
    // the referenced type's start state, whose alternatives live in that
    // type's automaton (not the caller's). Re-resolving per state is what
    // lets coverage cross type-reference boundaries into nested unions.
    Automaton stateAutomaton;
    try {
      stateAutomaton = dfa.getAutomaton(state.name);
    } catch (_) {
      stateAutomaton = automaton;
    }

    // A state with `Term`'s transitions has an input path for every functor,
    // and no clause has a variable here or above: "A procedure declared with
    // Term? at a position has an input path for every functor there, so in a
    // well-typed program one of its clauses has a variable at that position
    // or above it" (TGLP well-typing.tex, after Definition "Well-Typed GLP
    // Program").  A produced `Term` is the clause's output and is not reached:
    // the walk does not pass a produce-mode edge.
    final any = stateAutomaton.anyFunctorTarget;
    if (any != null && any.isDual && state == stateAutomaton.startState) {
      const label = 'every term (a variable is needed here)';
      items.add(_CoverageItem.error(CoverageError._(
          decl.name, argIndex, label, _LabelPath(path, label))));
      return items;
    }

    // Get all transitions (alternatives) from this state
    final transitions = _getLabeledTransitionsFromState(state, stateAutomaton);

    for (final (transLabel, targetState) in transitions) {
      // Coverage is an input-only (contravariant) property: it ranges over the
      // consumed portion of D. A produce-mode (↑) edge marks a mode inversion —
      // the subtree below it is an output the clause *produces*, not an input it
      // must *accept* — so coverage does not descend past it (Prop Input
      // Coverage; input paths traverse the consumed arguments). Constant edges
      // carry no mode and terminate at a leaf, so they are kept.
      if (transLabel.mode == Mode.produce) {
        continue;
      }

      final label = transLabel.toString();
      final labelPath = _LabelPath(path, label);

      // Check if some clause accepts this transition at the current path
      if (_clauseAcceptsLabelAt(node, label)) {
        // Check the target state with extended path
        // Extract arg index from symbol like "f(2,1)" or "\(2,1)" or "[|](2,1)"
        final argIdxFromLabel = _extractArgIndex(label);
        final newNode =
            argIdxFromLabel != null ? node.child(argIdxFromLabel) : node;
        items.add(_CoverageItem.visit(targetState, labelPath, newNode));
      } else {
        // No clause covers this alternative
        items.add(_CoverageItem.error(
            CoverageError._(decl.name, argIndex, label, labelPath)));
      }
    }

    return items;
  }

  /// Check if any clause has a variable at the structural path [node]
  bool _anyClauseHasVariableAt(_StructNode node) {
    for (final termAtPath in node.terms) {
      if (termAtPath is ast.VarTerm || termAtPath is ast.UnderscoreTerm) {
        return true;  // Variable at this path covers all alternatives
      }
    }
    return false;
  }

  /// Check if any clause accepts the label at the structural path [node]
  bool _clauseAcceptsLabelAt(_StructNode node, String labelStr) {
    for (final termAtPath in node.terms) {
      if (termAtPath == null) continue;

      // Variable accepts anything
      if (termAtPath is ast.VarTerm || termAtPath is ast.UnderscoreTerm) {
        return true;
      }

      // Get labels from the term at this path
      final labels = wtc.getLabelsFromTerm(termAtPath);
      if (labels == null) {
        return true;  // null means wildcard
      }

      if (_labelsMatch(labels, labelStr)) {
        return true;
      }
    }
    return false;
  }

  /// Extract argument index from a path element symbol
  ///
  /// Symbols have format functor(arity,argIndex) optionally followed by a mode
  /// suffix ":↓"/":↑" — e.g. "f(2,1)", "\(2,1)", "[|](2,1)", "[|](2,1):↓".
  /// Type-internal transition labels carry the mode suffix (procedure labels do
  /// not), so the (arity,argIndex) group is not anchored to end-of-string.
  int? _extractArgIndex(String symbol) {
    // Match "(arity,argIndex)" allowing an optional trailing mode annotation.
    final match = RegExp(r'\((\d+),(\d+)\)(?::.*)?$').firstMatch(symbol);
    if (match != null) {
      return int.tryParse(match.group(2)!);
    }
    // For constants or other formats, no arg index
    return null;
  }

  /// Get all transitions from a state, keeping the TransitionLabel objects so
  /// callers can inspect the edge mode (coverage must not descend past a
  /// produce-mode mode inversion).
  List<(TransitionLabel, DFAState)> _getLabeledTransitionsFromState(
      DFAState state, Automaton automaton) {
    final result = <(TransitionLabel, DFAState)>[];

    for (final entry in automaton.transitions.entries) {
      final (fromState, label) = entry.key;
      if (fromState == state) {
        result.add((label, entry.value));
      }
    }

    return result;
  }

  /// Check if any of the accepted labels match the DFA transition label
  bool _labelsMatch(Set<String> acceptedLabels, String labelStr) {
    // Direct match
    if (acceptedLabels.contains(labelStr)) {
      return true;
    }

    // Handle list labels: [|](2,1) and [|](2,2) should match [|]
    if (labelStr.startsWith('[|](')) {
      if (acceptedLabels.contains('[|]')) {
        return true;
      }
    }

    // Handle nil: [] is both a label and constant
    if (labelStr == '[]') {
      return acceptedLabels.contains('[]');
    }

    // Handle DiffList labels: \(2,1) and \(2,2) should match \/2
    if (labelStr.startsWith(r'\(')) {
      // Extract arity from \(2,1) format -> 2
      final diffMatch = RegExp(r'\\\((\d+),').firstMatch(labelStr);
      if (diffMatch != null) {
        final arity = diffMatch.group(1)!;
        if (acceptedLabels.contains('\\/$arity')) {
          return true;
        }
      }
      // Also check raw \ or \\
      if (acceptedLabels.contains(r'\') || acceptedLabels.contains(r'\\')) {
        return true;
      }
    }

    // Handle functor labels: <functor>(<arity>,<argIndex>)[:mode] should match
    // <functor>/<arity>. The functor may be any symbol, including operator
    // functors like the tuple constructor "," (e.g. ",(2,1):↓" matches ",/2"),
    // so it is not restricted to word characters, and an optional trailing
    // mode annotation (":↓"/":↑") on type-internal labels is tolerated.
    final match =
        RegExp(r'^(.+)\((\d+),(\d+)\)(?::.*)?$').firstMatch(labelStr);
    if (match != null) {
      final functor = match.group(1)!;
      final arity = match.group(2)!;
      if (acceptedLabels.contains('$functor/$arity')) {
        return true;
      }
    }

    return false;
  }

  // ===========================================================================
  // Helper Functions
  // ===========================================================================

  /// Convert clause to string for error messages
  String _clauseToString(ast.Clause clause) {
    final head = '${clause.head.functor}(${clause.head.args.length} args)';
    if (clause.body == null || clause.body!.isEmpty) {
      return '$head.';
    }
    return '$head :- ${clause.body!.length} goals.';
  }
}

// =============================================================================
// Convenience functions for type checking
// =============================================================================

/// What [checkModule] is given to check, which decides where a wildcard may
/// stand in its declarations and type definitions ([wildcardsInTypes]).
enum CheckedUnit {
  /// A module of a program, or a source: no wildcard.
  module,

  /// The root `self.glp`: a wildcard in the declaration of a system builtin
  /// and in a catalogue signature that takes any term.
  root,

  /// A linked program: its modules, the root among them, were each checked
  /// before they were linked, and are not checked again for wildcards.
  linked,
}

/// Type-check a parsed Module
///
/// This is the primary entry point for type checking.
/// The module should be parsed using the main parser.
///
/// If transformedProcedures is provided, uses those instead of module.procedures.
/// This allows running partial evaluation (defined guard expansion) before type checking.
///
/// [ancestorScope] is the scope the module is checked in, passed in: the
/// language primitives, the root self.glp and the ancestor self.glp
/// definitions (module_hierarchy.dart assembles it); with none, the language
/// primitives alone.
/// If [collector] is provided (program mode), call-site instantiations of
/// parameterized procedures are recorded into it; the caller (program linker)
/// runs the cross-module instantiation closure itself. With no [collector]
/// (single-file/REPL), this function runs the closure over the module's own
/// clauses. A parameterized procedure is never checked under the wildcard `_`
/// declaration — only per concrete instantiation (TGLP, programs and
/// modules); one never instantiated is not type-checked.
///
/// [unit] is what [module] is, and decides where a wildcard may stand.
TypeCheckResult checkModule(ast.Module module, {CheckedUnit unit = CheckedUnit.module, List<ast.Procedure>? transformedProcedures, TypeEnvironment? ancestorScope, wtc.InstantiationCollector? collector, Set<String>? certifiedKeys, bool rejectUninstantiatedInspecting = true}) {
  // Boundary for Issue 19: a type referenced but not in scope (e.g. an agent
  // isolate loaded with an incomplete self.glp scope) makes buildProgramDFA
  // throw UnknownTypeError. Catch it here and surface it as a locatable type
  // diagnostic, so a missing-scope condition is a reported well-typing failure
  // rather than an unhandled error that kills the caller. (IGLP's isolate-side
  // catch is the backstop.)
  try {
    return _checkModuleImpl(module,
        unit: unit,
        transformedProcedures: transformedProcedures,
        ancestorScope: ancestorScope,
        collector: collector,
        certifiedKeys: certifiedKeys,
        rejectUninstantiatedInspecting: rejectUninstantiatedInspecting);
  } on UnknownTypeError catch (e) {
    return TypeCheckResult(
      [TypeError('Unresolved type: ${e.typeName}', e.line, e.column)],
    );
  }
}

/// The scope [module] is checked in: its own definitions on top of
/// [ancestorScope] (the language primitives alone where none is given, TGLP
/// Definition "Root, Scope", Π), the parameterised types
/// expanded.  The environment [checkModule] builds, and the one the compiler
/// asks the SRSW relaxations of a typed program from (analyzer.dart,
/// [Analyzer.analyze]) --- one build, so the types the checker decides by and
/// the types the relaxation decides by are the same types.
TypeEnvironment buildModuleTypeEnvironment(ast.Module module,
    {TypeEnvironment? ancestorScope}) {
  // Build base environment first so we know all type names for expansion.
  // This avoids mistaking root scope type names for type parameters.
  final baseEnv = ancestorScope ?? TypeEnvironment.empty();

  // Expand parameterized types to monomorphic equivalents before type checking.
  // Pass root scope/ancestor templates so downstream modules can expand references
  // to parameterized types defined in ancestor scopes.
  final expandedModule = expandParameterizedTypes(module,
      knownTypeNames: baseEnv.types.keys.toSet(),
      externalTemplates: baseEnv.typeTemplates);

  // Build type environment from expanded module (reuses baseEnv), carrying the
  // parameterized-type templates (root/ancestor + this module's own, which
  // expansion removed from the module) so the instantiation closure can
  // materialize types that arise only through one (e.g. Stream<Box<Msg>> from a
  // type-changing procedure). buildTypeEnvironment resolves their simple-alias
  // references, so a template expanded after this point cannot name an alias
  // the build erased.
  return buildTypeEnvironment(expandedModule,
      ancestorScope: baseEnv,
      typeTemplates: {
        for (final td in module.typeDefs)
          if (td.isParameterized) td.name: td,
      });
}

/// The declarations of [module]'s own that no clause of [clauses] defines,
/// each an error: "Every procedure declared in D is defined by at least one
/// clause in Cs" (TGLP typed-glp.tex, Definition "Typed GLP Program", condition
/// 2).  The exceptions are an `imported` declaration, which types a call to
/// another module's procedure, and a codeless kernel bound at load --- a body
/// kernel or builtin guard the runtime implements and the artefact names with
/// no code (IGLP code-format-fragment.tex, Symbol table, kind 1 codeless), the
/// set [isBuiltinProcedure] holds.  Until 2026-10-02 the condition was a
/// warning no loader read, raised for every declaration in scope.
List<TypeError> declaredWithoutClauses(
    ast.Module module, List<ast.Clause> clauses) {
  final defined = <String>{
    for (final c in clauses) '${c.head.functor}/${c.head.arity}'
  };
  return [
    for (final d in module.procDeclarations)
      if (!d.imported && !defined.contains(d.key) && !isBuiltinProcedure(d.key))
        TypeError(
          'Procedure ${d.key} is declared and has no clauses: every declared '
          'procedure is defined by at least one clause (TGLP Definition '
          '"Typed GLP Program", condition 2), and ${d.key} is no codeless '
          'kernel bound at load',
          d.line,
          d.column,
          d.key,
        ),
  ];
}

/// The procedures of [module]'s own that carry no declaration of the module's
/// own while a declaration of their name and arity is in the scope [typeEnv]
/// --- the root's or an enclosing self.glp's --- each an error.  A module is
/// "a sequence of type definitions and typed procedures", a typed procedure
/// being "a procedure declaration ... immediately followed by a procedure for
/// p/n" (TGLP modules.tex, Definition "Typed Procedure, Module"), so a
/// procedure the module defines --- a redefinition of a root operation among
/// them --- is a procedure of its own, renamed M:p at linking, and is declared
/// in the module: an enclosing scope's declaration of the same name declares
/// the enclosing scope's procedure, not this one.  A procedure with no
/// declaration in scope at all is refused by [TypeChecker.check] (TGLP
/// Definition "Typed GLP Program", condition 1).  Until 2026-10-03 such a
/// procedure was checked against the enclosing declaration, and the linker
/// gave its renamed copy the root's.
List<TypeError> definedWithoutOwnDeclaration(
    ast.Module module, TypeEnvironment typeEnv) {
  final own = <String>{
    for (final d in module.procDeclarations)
      if (!d.imported) d.key
  };
  return [
    for (final p in module.procedures)
      if (!own.contains('${p.name}/${p.arity}') &&
          (typeEnv.procedures.containsKey('${p.name}/${p.arity}') ||
              typeEnv.paramProcDecls.containsKey('${p.name}/${p.arity}')))
        TypeError(
          'Procedure ${p.name}/${p.arity} is defined in this module and '
          'declared only in an enclosing scope: a procedure a module defines '
          'is its own and is declared in it (TGLP modules.tex, Definition '
          '"Typed Procedure, Module"), an enclosing declaration of the same '
          'name declaring the enclosing procedure',
          p.clauses.isEmpty ? p.line : p.clauses.first.line,
          p.clauses.isEmpty ? p.column : p.clauses.first.column,
          '${p.name}/${p.arity}',
        ),
  ];
}

/// The wildcards in the declarations and the type definitions of [module],
/// each an error: "A program ... writes no _ or _? in a declaration or in a
/// type definition; the two wildcards stand only in a system builtin of
/// self.glp and in a catalogue signature of the GLP paper that takes any term,
/// where the runtime accepts any term" (TGLP typed-glp.tex, "Type
/// Declarations").  With a wildcard in a program's types a term that is not of
/// a type reaches a reader of the type: f(Integer?) is a subtype of _, and a
/// clause head q(f(foo)) at _? gives the Integer of f the value foo.
///
/// The module is read as written, before its parameterised types are expanded:
/// the expansion writes wildcards of its own (param_expansion.dart).  A type
/// argument is written in it too, so `Stream(_)` has a wildcard.  An imported
/// declaration is a declaration of the module's.
///
/// Until 2026-12-29 only test/check_typing.py, over the files of this
/// repository, looked for them, and the checker took them in any program.
List<TypeError> wildcardsInTypes(ast.Module module, CheckedUnit unit) {
  if (unit == CheckedUnit.linked) return const [];

  bool hasWildcard(TypeExpr e) => anyTypeExpr(
      e,
      (n) =>
          n is PrimitiveModeAlt ||
          (n is TypeRef && n.typeArgs.any(hasWildcard)));

  bool takesAnyTerm(String key) =>
      unit == CheckedUnit.root &&
      (isBuiltinProcedure(key) ||
          catalogueAnyTerm.contains(key) ||
          rootHelpersAnyTerm.contains(key));

  const rule = 'a program writes no _ or _? in a declaration or in a type '
      'definition (TGLP, "Type Declarations"); the type of any term is Term, '
      'and a procedure that takes terms of any type is parameterised by it';

  return [
    for (final d in module.typeDefs)
      if (d.alternatives.any(hasWildcard))
        TypeError('Wildcard in the definition of type ${d.name}: $rule',
            d.line, d.column, d.name),
    for (final d in module.procDeclarations)
      if (d.argTypes.any(hasWildcard) && !takesAnyTerm(d.key))
        TypeError(
            'Wildcard in the declaration of ${d.qualifiedKey}: $rule',
            d.line,
            d.column,
            d.qualifiedKey),
  ];
}

/// The faults of the network channel of an exported `agent/2` of [module], its
/// second argument, a channel ch(In, Out?).
///
/// 1. "The type of the output stream is a subtype of the type of the input
///    stream" (TGLP modules.tex, "Type-Compatible Attestation Between
///    Agents"): what an agent sends, an agent of the same program reads.
/// 2. "The type of the network input stream has the alternative
///    pending_link(GlobalName, Key)" (IGLP, Section "Held Links"), at each
///    element: by it the runtime reports a held link.
///
/// A parameterised declaration is read at its abstract instance.  An `agent/2`
/// whose second argument is no channel is no agent's program: the runtime's
/// initial goal is not well-typed by it.
List<TypeError> networkChannelErrors(
    ast.Module module, TypeEnvironment typeEnv) {
  const key = 'agent/2';
  final written = module.procDeclarations
      .where((d) => d.exported && !d.imported && d.key == key)
      .firstOrNull;
  if (written == null ||
      !typeEnv.types.containsKey('GlobalName') ||
      !typeEnv.types.containsKey('Key')) {
    return const [];
  }
  var env = typeEnv;
  var decl = typeEnv.procedures[key];
  final template = typeEnv.paramProcDecls[key];
  if (template != null) {
    final ai = buildAbstractInstance(
        template, template.typeParams, typeEnv.typeTemplates,
        knownMonoTypes: typeEnv.types.keys.toSet());
    env = TypeEnvironment({...typeEnv.types, ...ai.typeDefs},
        {...typeEnv.procedures, ai.decl.key: ai.decl},
        paramProcDecls: typeEnv.paramProcDecls,
        typeTemplates: typeEnv.typeTemplates);
    decl = ai.decl;
  }
  if (decl == null) return const [];

  final dfa = buildProgramDFA(env);
  DFAState? below(DFAState from, String symbol, int arity, int argIndex) =>
      dfa.automata[from.name]
          ?.transitionIgnoringMode(from, symbol, arity, argIndex);
  final channel = dfa.states[wtc.baseTypeName(decl.argTypes[1])];
  if (channel == null) return const [];
  final inTo = below(channel, 'ch', 2, 1), outTo = below(channel, 'ch', 2, 2);
  if (inTo == null || outTo == null) return const [];
  final input = dfa.states[inTo.baseName], output = dfa.states[outTo.baseName];
  if (input == null || output == null) return const [];

  TypeError fault(String what) =>
      TypeError(what, written.line, written.column, key);
  final errors = <TypeError>[];
  if (!isSubtype(output, input, dfa)) {
    errors.add(fault(
        'The network channel of agent/2 has the output stream '
        '${output.baseName}, which is no subtype of its input stream '
        '${input.baseName}: an agent reads on the input stream what the '
        'agents of its program write on their output streams (TGLP, '
        '"Type-Compatible Attestation Between Agents")'));
  }
  final reported = [dfa.getState('GlobalName'), dfa.getState('Key')];
  bool reads(DFAState element) {
    for (var i = 0; i < 2; i++) {
      final to = below(element, 'pending_link', 2, i + 1);
      if (to == null || to.isDual || !isSubtype(reported[i], to, dfa)) {
        return false;
      }
    }
    return true;
  }

  final seen = <DFAState>{};
  for (DFAState? at = input; at != null && seen.add(at);) {
    final element = below(at, '[|]', 2, 1);
    if (element == null) break;
    if (!element.isWildcard && !reads(element)) {
      errors.add(fault(
          'The input stream ${input.baseName} of the network channel of '
          'agent/2 has no alternative pending_link(GlobalName, Key) in '
          '${element.baseName}: by it the runtime reports a held link (IGLP, '
          '"Held Links").  The root type NetIn(X) has it: Stream(NetIn(X)) in '
          'place of Stream(NetMsg(X))'));
      break;
    }
    at = below(at, '[|]', 2, 2);
  }
  return errors;
}

TypeCheckResult _checkModuleImpl(ast.Module module, {required CheckedUnit unit, List<ast.Procedure>? transformedProcedures, TypeEnvironment? ancestorScope, wtc.InstantiationCollector? collector, Set<String>? certifiedKeys, bool rejectUninstantiatedInspecting = true}) {
  final typeEnv = buildModuleTypeEnvironment(module, ancestorScope: ancestorScope);

  // Extract clauses - from transformed procedures if provided, otherwise from module
  final clauses = <ast.Clause>[];
  final procedures = transformedProcedures ?? module.procedures;
  for (final proc in procedures) {
    clauses.addAll(proc.clauses);
  }
  final undefinedDeclarations = [
    ...wildcardsInTypes(module, unit),
    ...declaredWithoutClauses(module, clauses),
    ...definedWithoutOwnDeclaration(module, typeEnv),
    if (unit == CheckedUnit.module) ...networkChannelErrors(module, typeEnv),
  ];

  // Defining clauses for "name/arity" among this module's own clauses.
  final byKey = <String, List<ast.Clause>>{};
  for (final c in clauses) {
    byKey.putIfAbsent('${c.head.functor}/${c.head.arity}', () => []).add(c);
  }

  // Program mode: the caller (program linker) supplies a collector and runs the
  // cross-module instantiation closure itself.
  if (collector != null) {
    return _checkInProgram(module, typeEnv, clauses, byKey,
        undefinedDeclarations,
        transformedProcedures: transformedProcedures,
        collector: collector,
        certifiedKeys: certifiedKeys);
  }

  // Single-file / REPL mode: there is no program linker to run the closure, so
  // run a self-contained per-instantiation check over this module's own
  // clauses.
  return _checkStandalone(module, typeEnv, clauses, byKey,
      undefinedDeclarations,
      transformedProcedures: transformedProcedures,
      rejectUninstantiatedInspecting: rejectUninstantiatedInspecting);
}

/// [_checkModuleImpl] in program mode: the clauses checked once in [typeEnv],
/// with the call-site instantiations recorded into [collector] for the
/// caller's closure.  [byKey] is the module's own defining clauses by
/// "name/arity", and [undefinedDeclarations] the errors already found.
TypeCheckResult _checkInProgram(
  ast.Module module,
  TypeEnvironment typeEnv,
  List<ast.Clause> clauses,
  Map<String, List<ast.Clause>> byKey,
  List<TypeError> undefinedDeclarations, {
  required List<ast.Procedure>? transformedProcedures,
  required wtc.InstantiationCollector collector,
  required Set<String>? certifiedKeys,
}) {
  // Phase A (modular checking via abstract parameters), per module: certify
  // each parametric procedure that takes the abstract route, against this
  // module's own defining clauses. The certified keys accumulate into the
  // caller-supplied set so the program-level closure suppresses re-reporting.
  // Certified first: a call to a parameterised procedure for which no
  // instantiation is found is refused unless the callee is parametrically
  // well-typed (TGLP appendix-implementation-notes.tex, "The instantiation of
  // a call"), so the clause check below asks it.
  final cert = certifyParametricProcedures(typeEnv, (procKey) => byKey[procKey]);
  certifiedKeys?.addAll(cert.certifiedKeys);

  final checker = TypeChecker(typeEnv,
      collector: collector,
      callee: wtc.CalleeClauses((k) => byKey[k], verifyInstantiation),
      isParametric: _parametricIn(byKey, cert.certifiedKeys, typeEnv));
  final result = checker.check(clauses);
  final guardErrors = transformedProcedures == null
      ? const <TypeError>[]
      : checker.checkDefinedGuards(
          module.procedures.expand((p) => p.clauses),
          definedGuardKeys(
              ast.Program(module.procedures, module.line, module.column),
              scope: typeEnv));
  return TypeCheckResult(
    [
      ...undefinedDeclarations,
      ...result.errors,
      ...guardErrors,
    ],
  );
}

/// [_checkModuleImpl] with no program linker: the clauses checked in
/// [typeEnv], then each instantiation a call induces checked against the
/// callee's clauses, closed under calls.  A parameterized procedure's body
/// obligations are discharged at each concrete instantiation inferred from a
/// call site (closes the polymorphic-polarity soundness gap, known-issues
/// Issue 14); a procedure that is never instantiated has no well-typing and
/// is not checked.  [byKey] is the module's own defining clauses by
/// "name/arity", and [undefinedDeclarations] the errors already found.
TypeCheckResult _checkStandalone(
  ast.Module module,
  TypeEnvironment typeEnv,
  List<ast.Clause> clauses,
  Map<String, List<ast.Clause>> byKey,
  List<TypeError> undefinedDeclarations, {
  required List<ast.Procedure>? transformedProcedures,
  required bool rejectUninstantiatedInspecting,
}) {
  final localCollector = wtc.InstantiationCollector();

  // Phase A: modular checking via abstract parameters. Certify each parametric
  // procedure that takes the abstract route by checking it once against its
  // abstract instance; the certified keys are then suppressed in the closure.
  // See certifyParametricProcedures (TGLP, modular checking via abstract
  // parameters).  Certified before the clauses are checked: a call to
  // a parameterised procedure for which no instantiation is found is refused
  // unless the callee is parametrically well-typed (TGLP
  // appendix-implementation-notes.tex, "The instantiation of a call").
  final cert = certifyParametricProcedures(
    typeEnv,
    (procKey) => byKey[procKey],
  );
  final isParametric = _parametricIn(byKey, cert.certifiedKeys, typeEnv);

  final checker = TypeChecker(typeEnv,
      collector: localCollector,
      callee: wtc.CalleeClauses((k) => byKey[k], verifyInstantiation),
      isParametric: isParametric);
  final result = checker.check(clauses);

  final errors = <TypeError>[...undefinedDeclarations, ...result.errors];

  // The defined guards: the partial evaluator unfolded them before [check]
  // saw the clauses, so they are checked on the clauses as written, a defined
  // guard's argument as a built-in guard's is (TGLP typed-glp.tex, "Type
  // checking of guards"; GLP 2026-10-01 23:58 UTC item 5) --- a monomorphic
  // procedure's here, a parameterized one's at each instantiation below.
  final definedGuards = transformedProcedures == null
      ? const <String>{}
      : definedGuardKeys(
          ast.Program(module.procedures, module.line, module.column),
          scope: typeEnv);
  final writtenByKey = <String, List<ast.Clause>>{};
  if (transformedProcedures != null) {
    for (final proc in module.procedures) {
      for (final c in proc.clauses) {
        writtenByKey
            .putIfAbsent('${c.head.functor}/${c.head.arity}', () => [])
            .add(c);
      }
    }
    errors.addAll(checker.checkDefinedGuards(
        module.procedures.expand((p) => p.clauses), definedGuards));
  }

  // Phase 2: re-check each instantiation's defining clauses against the concrete
  // monomorphic declaration it produces, closed under calls (calls inside an
  // instantiated body induce further instantiations) to a fixpoint, rejecting
  // polymorphic recursion. A parametric procedure certified by Phase A is not
  // re-reported here (its abstract verdict already stands by lem:parametricity),
  // but its instantiations are still traversed for callee discovery. See
  // checkInstantiationsClosed.
  final instResults = checkInstantiationsClosed(
    localCollector,
    (procKey) => byKey[procKey],
    certifiedKeys: cert.certifiedKeys,
    opaqueOnlyKeys: cert.opaqueOnlyKeys,
    writtenClauses: (procKey) => writtenByKey[procKey],
    definedGuards: definedGuards,
    isParametric: isParametric,
  );
  for (final ir in instResults) {
    errors.addAll(ir.result.errors);
  }

  if (rejectUninstantiatedInspecting) {
    errors.addAll(_uninstantiatedErrors(typeEnv, cert, byKey, {
      for (final ir in instResults) ir.inst.procKey,
    }));
  }

  return TypeCheckResult(errors);
}

/// The errors for the parameterized procedures of [typeEnv] that [cert] did
/// not certify, that [byKey] defines, and that no call instantiated
/// ([instantiatedKeys]).
List<TypeError> _uninstantiatedErrors(
  TypeEnvironment typeEnv,
  ParametricCertification cert,
  Map<String, List<ast.Clause>> byKey,
  Set<String> instantiatedKeys,
) {
  final errors = <TypeError>[];
  // A parameterized procedure the abstract route did not certify inspects a
  // type parameter (a functor/constant at a parameter position), uses a
  // parameter as a type-definition alternative, or has an abstract instance
  // that is not well-typed; in each case it is not parametrically well-typed,
  // has no well-typing of its own, and acquires one only per instantiation.
  // With no instantiation there is nothing to certify, and the program is
  // rejected: "Where a program contains a parameterised procedure that no call
  // in it instantiates and that is not parametrically well-typed, compilation
  // rejects the program" (parameterized-types.tex sec:abstract-parameters).
  // One that IS instantiated has been checked at each instantiation by the
  // closure above, and stands or falls there. There is no wildcard
  // fallback — checking it under the wildcard `_` declaration is unsound. This
  // holds for a module loaded on its own and for the linked program, which is
  // the object checked (modules.tex §Compilation) and in which every call is
  // local. The one caller passing rejectUninstantiatedInspecting = false is step
  // 2 of linking, the per-module check (program_linker.dart,
  // checkModulesIndependently): a call in ANOTHER module of the program may
  // instantiate the procedure, so the module alone cannot decide and the linked
  // check decides. Until 2026-09-18 the linked check passed false too and a
  // warning stood here in place of the rejection, printed as a `[TYPE] ...
  // unchecked` line, so a program pronounced well-typed could carry clauses
  // nothing had checked.
  for (final entry in typeEnv.paramProcDecls.entries) {
    final key = entry.key;
    if (cert.certifiedKeys.contains(key)) continue; // abstract route — verdict already given
    final cls = byKey[key];
    if (cls == null || cls.isEmpty) continue; // defined outside this unit
    if (instantiatedKeys.contains(key)) continue; // checked per instantiation
    final decl = entry.value;
    final abstractErrors = cert.abstractInstanceErrors[key];
    if (abstractErrors != null) {
      errors.add(TypeError(
        'Parameterized procedure ${decl.name}/${decl.arity} is not '
        'parametrically well-typed --- its abstract instance is not '
        'well-typed: ${abstractErrors.first.message} --- and no call in the '
        'program instantiates it, so it has no well-typing: compilation '
        'rejects the program (parameterized-types.tex sec:abstract-parameters).',
        decl.line,
        decl.column,
        '${decl.name}/${decl.arity}',
      ));
      continue;
    }
    errors.add(TypeError(
      'Parameterized procedure ${decl.name}/${decl.arity} inspects a type '
      'parameter (or uses a parameter as a type-definition alternative) and no '
      'call in the program instantiates it, so it is not parametrically '
      'well-typed and has no well-typing: compilation rejects the program '
      '(parameterized-types.tex sec:abstract-parameters). Give the inspected '
      'argument a concrete element type, at the declaration or at a call.',
      decl.line,
      decl.column,
      '${decl.name}/${decl.arity}',
    ));
  }
  return errors;
}

// =============================================================================
// Per-instantiation checking, closed under calls (clause-template rule)
// =============================================================================

/// The two conditions TGLP def:instantiation places on the callee: the clauses
/// of the called procedure are well-typed by the expanded declaration, and every
/// input path of that declaration is accepted by some clause
/// (def:input-accepting-clause).  [checkSingleProcedure] is exactly those two —
/// covariance and contravariance — so a candidate is put to it and adopted only
/// if it comes back clean.  No collector and no callee are supplied: this
/// verifies the candidate, it does not pursue the instantiations the body
/// induces, which the closure does once the candidate is adopted.
///
/// A recursive call in the clauses is checked at the candidate itself, as the
/// closure checks it: "recursion is monomorphic: a call to a procedure already
/// being instantiated on the current cycle is checked at that instantiation
/// rather than inducing a new one" (TGLP parameterized-types.tex, after
/// Definition "Instantiation").  Until 2026-10-02 the recursive call was read
/// as a fresh call here and given an instantiation of its own.
bool verifyInstantiation(
    ProcDecl decl, TypeEnvironment env, List<ast.Clause> clauses) {
  try {
    return TypeChecker(env)
        .checkSingleProcedure(decl, clauses,
            activeInstantiations: {decl.key: decl})
        .errors
        .isEmpty;
  } on Object {
    return false;
  }
}

/// The check result for one parameterized-procedure instantiation.
class InstantiationCheckResult {
  final wtc.CollectedInstantiation inst;
  final TypeCheckResult result;
  InstantiationCheckResult(this.inst, this.result);
}

/// A queued instantiation plus the active set: the parameterized procedures
/// being instantiated on the derivation path to it (procKey → monomorphic
/// declaration), used to enforce monomorphic recursion.
class _Pending {
  final wtc.CollectedInstantiation inst;
  final Map<String, ProcDecl> active;
  _Pending(this.inst, this.active);
}

/// The outcome of Phase A (modular checking via abstract parameters): the set
/// of procedure keys that were certified (so the per-instantiation closure can
/// suppress re-reporting them — lem:parametricity carries the
/// abstract-instance verdict to every instantiation), and, for each procedure
/// that inspects no parameter but whose abstract instance is not well-typed,
/// the errors that instance gave.  Such a procedure is not parametrically
/// well-typed and is checked per instantiation; the errors are kept only to
/// say why, should no call in the program instantiate it.
class ParametricCertification {
  final Set<String> certifiedKeys;
  final Map<String, List<TypeError>> abstractInstanceErrors;

  /// The certified procedures whose abstract instance is well-typed only
  /// because a parameter's term stands at a position of type `Opaque`, every
  /// opaque type being below it.  The Parametricity Lemma certifies them at
  /// an instantiation "by opaque types, where a term of a parameter's type
  /// may stand at a position of type Opaque" (TGLP parameterized-types.tex,
  /// Lemma "Parametricity"), and at no other: a concrete type is not below
  /// `Opaque`.  So their instantiations are checked and reported as an
  /// uncertified procedure's are ([checkInstantiationsClosed]): at an opaque
  /// type the check is the abstract instance's own, and holds; at any other
  /// it is refused where a term of the type stands at `Opaque`.
  final Set<String> opaqueOnlyKeys;
  ParametricCertification(this.certifiedKeys,
      [this.abstractInstanceErrors = const {},
      this.opaqueOnlyKeys = const {}]);
}

/// Phase A — modular checking via abstract parameters (TGLP
/// parameterized-types.tex, sec:abstract-parameters / lem:parametricity).
///
/// For each parameterized procedure declared in [typeEnv], decide its route
/// structurally and, when it takes the abstract route, check it once against its
/// *abstract instance* (each type parameter replaced by a distinct zero-alternative
/// abstract type):
///
///  - inspects a parameter (a functor/constant at a parameter position) OR uses a
///    parameter as a type-definition top-level alternative → per-instantiation
///    route: not decided here; the closure checks each concrete instantiation.
///  - otherwise → abstract route: a FULL check (covariance + input coverage)
///    against the abstract instance, run by seeding it into the per-instantiation
///    closure so body-induced types are materialized and monomorphic recursion is
///    enforced. Only the seeded instantiation's verdict is read; the callee
///    instantiations it induces are filtered out (they belong to the program
///    closure / their own certification).  Where that verdict is clean the
///    procedure is parametrically well-typed (def:parametrically-well-typed) and
///    is certified, so the closure does not re-check it at each instantiation
///    (lem:parametricity).  Where it is not, the procedure is NOT certified and
///    nothing is reported here: the abstract instance is one way to certify, not
///    the only one, and a procedure that fails it "is checked per instantiation"
///    like one that inspects a parameter (TGLP parameterized-types.tex,
///    sec:abstract-parameters).  The program is rejected only where the
///    procedure is both uninstantiated and not parametrically well-typed, which
///    is the caller's to decide once the closure has run; the abstract
///    instance's errors are returned for that caller to say why.  Until
///    2026-09-27 a failed abstract instance was reported and the key certified
///    regardless ("Decision 1: the abstract route is a commitment"), so a
///    procedure well-typed at every instantiation its program makes ---
///    `handle_response/6` of `tests/agent_roundtrip` at `X = NetInMsg` --- was
///    refused.
///
/// [definingClauses] returns the defining clauses for a "name/arity", or null if
/// the procedure is defined outside the checked unit (then it is not certified
/// here).
///
/// A call in an abstract instance for which no instantiation is found is
/// refused unless its callee is parametrically well-typed (TGLP
/// appendix-implementation-notes.tex, "The instantiation of a call"), which is
/// what this decides for the procedures of the unit.  So each procedure taking
/// the abstract route is presumed parametrically well-typed while the abstract
/// instances are checked, and where one asked of that way is not certified,
/// they are checked again with it no longer presumed, until what is presumed
/// of every procedure asked of is what is certified.  Presuming fewer refuses
/// more, so the certified set only shrinks, and the rounds end.  A procedure
/// outside the unit is answered by [scopeProcedureIsParametric] in [typeEnv].
ParametricCertification certifyParametricProcedures(
  TypeEnvironment typeEnv,
  List<ast.Clause>? Function(String procKey) definingClauses,
) {
  final templates = typeEnv.typeTemplates;
  final knownMono = typeEnv.types.keys.toSet();

  // Structural routing: a parameter-inspecting clause or a parameter used as a
  // type-definition alternative routes to the per-instantiation closure; the
  // rest take the abstract route.
  final route = <String>[];
  for (final entry in typeEnv.paramProcDecls.entries) {
    final paramDecl = entry.value;
    final clauses = definingClauses(entry.key);
    if (clauses == null || clauses.isEmpty) {
      continue; // defined outside the checked unit (or never defined)
    }
    if (procInspectsParameter(clauses, paramDecl, paramDecl.typeParams, templates) ||
        paramUsedAsTypeAlternative(paramDecl, templates)) {
      continue;
    }
    route.add(entry.key);
  }

  var presumed = route.toSet();
  while (true) {
    final asked = <String>{};
    bool isParametric(String key) {
      final clauses = definingClauses(key);
      if (clauses == null || clauses.isEmpty) {
        return scopeProcedureIsParametric(typeEnv, key);
      }
      asked.add(key);
      return presumed.contains(key);
    }

    final cert = _certifyAbstractRoute(typeEnv, definingClauses, route,
        knownMono, isParametric);
    if (asked.every(
        (k) => !presumed.contains(k) || cert.certifiedKeys.contains(k))) {
      return cert;
    }
    presumed = cert.certifiedKeys;
  }
}

/// One round of [certifyParametricProcedures]: the abstract instance of each
/// procedure on [route] checked, a call for which no instantiation is found
/// asking [isParametric] of its callee.
ParametricCertification _certifyAbstractRoute(
  TypeEnvironment typeEnv,
  List<ast.Clause>? Function(String procKey) definingClauses,
  List<String> route,
  Set<String> knownMono,
  bool Function(String procKey) isParametric,
) {
  final certified = <String>{};
  final failed = <String, List<TypeError>>{};
  final opaqueOnly = <String>{};
  final templates = typeEnv.typeTemplates;
  // Whether `Opaque` occurs in the scope at all: where it does not, no
  // abstract instance can rest on it, and the probe below is not run.
  final mentionsOpaque = _mentionsOpaque(typeEnv);

  for (final key in route) {
    final paramDecl = typeEnv.paramProcDecls[key]!;

    // Abstract route: build the abstract instance and check it by seeding it
    // into the per-instantiation closure. The closure materializes any
    // body-induced types (e.g. a type-changing recursive call producing
    // Stream<Box<$abstract_X>>) across rounds and applies monomorphic-recursion
    // checking, so a duality clash that surfaces only against a materialized type
    // is caught — which a single-shot check would miss. We report ONLY the seeded
    // instantiation's own verdict; the callee instantiations it induces belong to
    // the program closure (and to their own certification), so they are filtered
    // out here.  A clean verdict certifies the procedure, and the main closure
    // never re-reports it (lem:parametricity carries the verdict to every
    // instantiation); any other leaves it to be checked per instantiation.
    final ai = buildAbstractInstance(paramDecl, paramDecl.typeParams, templates,
        knownMonoTypes: knownMono);
    final aiEnv = TypeEnvironment(
      {...typeEnv.types, ...ai.typeDefs},
      {...typeEnv.procedures, ai.decl.key: ai.decl},
      paramProcDecls: typeEnv.paramProcDecls,
      typeTemplates: typeEnv.typeTemplates,
    );
    final inst = wtc.CollectedInstantiation(key, ai.decl, aiEnv);
    final seed = wtc.InstantiationCollector();
    seed.record(inst);
    final seedSigKey = '${inst.procKey}#${inst.signature}';
    List<TypeError> seedErrorsOf(List<InstantiationCheckResult> results) => [
          for (final r in results)
            if ('${r.inst.procKey}#${r.inst.signature}' == seedSigKey)
              ...r.result.errors
        ];
    final results = checkInstantiationsClosed(seed, definingClauses,
        isParametric: isParametric);
    final seedErrors = seedErrorsOf(results);
    if (seedErrors.isEmpty) {
      certified.add(key);
      // Certified at opaque instantiations only, where the abstract instance
      // is well-typed only because a parameter's term stands at an `Opaque`
      // position ([ParametricCertification.opaqueOnlyKeys]): checked again
      // with no parameter below `Opaque`.
      if (mentionsOpaque) {
        final probe = wtc.InstantiationCollector()..record(inst);
        final without = withParametersNotBelowOpaque(() =>
            checkInstantiationsClosed(probe, definingClauses,
                isParametric: isParametric));
        if (seedErrorsOf(without).isNotEmpty) opaqueOnly.add(key);
      }
    } else {
      failed[key] = seedErrors;
    }
  }

  return ParametricCertification(certified, failed, opaqueOnly);
}

/// Whether `Opaque` occurs in a type definition or a procedure declaration of
/// [env].
bool _mentionsOpaque(TypeEnvironment env) {
  bool inExpr(TypeExpr e) => anyTypeExpr(
      e,
      (x) =>
          x is TypeRef &&
          (x.name == TypeRef.opaqueUnion || x.typeArgs.any(inExpr)));
  return env.types.values.any((t) => t.alternatives.any(inExpr)) ||
      env.typeTemplates.values.any((t) => t.alternatives.any(inExpr)) ||
      env.procedures.values.any((d) => d.argTypes.any(inExpr)) ||
      env.paramProcDecls.values.any((d) => d.argTypes.any(inExpr));
}

/// Whether the procedure of a "name/arity" key is parametrically well-typed,
/// for the clause checks of a unit whose defining clauses are [clausesByKey]
/// and whose certified procedures are [certified], checked in [scope]: one the
/// unit defines is parametrically well-typed if it is certified; one it does
/// not is answered by [scopeProcedureIsParametric].
bool Function(String procKey) _parametricIn(
        Map<String, List<ast.Clause>> clausesByKey,
        Set<String> certified,
        TypeEnvironment scope) =>
    (key) {
      final clauses = clausesByKey[key];
      if (clauses == null || clauses.isEmpty) {
        return scopeProcedureIsParametric(scope, key);
      }
      return certified.contains(key);
    };

/// Whether [procKey], a procedure of [scope]'s layers --- the root self.glp's
/// `merge/3`, `send/3`, `stream_append/3`, or an enclosing self.glp's --- is
/// parametrically well-typed (TGLP parameterized-types.tex, Definition
/// "Parametrically Well-Typed").
///
/// A unit's calls to a procedure of its scope reach clauses that are not the
/// unit's, so the unit's own certification cannot answer for them: the scope
/// carries the layer that defines it ([TypeEnvironment.scopeLayers]), and the
/// layer's parameterised procedures are certified here by their abstract
/// instances against its clauses, in the scope the layer was declared in,
/// once for every scope built over it ([ScopeLayer.certified]).  A key the
/// scope does not define with clauses --- a kernel, a procedure of another
/// module --- is not decided here and answers true: the call is then checked
/// with the callee's parameters open, as a call is where the checked unit
/// cannot see its callee's clauses, and the linked program, where every call
/// is local, decides.  Until 2026-10-04 the root self.glp's procedures were
/// certified once for the whole process, from the source the engine set, and
/// an enclosing self.glp's were not certified at all.
bool scopeProcedureIsParametric(TypeEnvironment scope, String procKey) {
  final layer = scope.scopeLayers[procKey];
  if (layer == null) return true;
  final clauses = layer.clauses[procKey];
  if (clauses == null || clauses.isEmpty) return true;
  if (!scope.paramProcDecls.containsKey(procKey)) return true;
  // Asked again while the layer is being certified: its procedures are their
  // own unit then, so this is a key outside it.
  if (layer.certifying) return true;
  var certified = layer.certified;
  if (certified == null) {
    layer.certifying = true;
    try {
      // The layer's scope with its aliases resolved, as a module's is when
      // it is checked ([buildTypeEnvironment]).
      final env = buildTypeEnvironment(
          ast.Module(line: 0, column: 0), ancestorScope: layer.env);
      certified =
          certifyParametricProcedures(env, (k) => layer.clauses[k])
              .certifiedKeys;
    } on Object {
      // A layer whose procedures cannot be certified decides nothing here.
      certified = const {};
    } finally {
      layer.certifying = false;
    }
    layer.certified = certified;
  }
  return certified.contains(procKey);
}

/// Close the parameterized-procedure instantiation set under calls and check
/// each instantiation's defining clauses.
///
/// TGLP, parameterised procedure declarations: the instantiations of a
/// program form the least set containing the instantiation
/// of every call in a monomorphic clause and closed under induction — a call in
/// an instantiated parameterized body induces a further instantiation. This
/// re-checks each instantiation WITH a fresh collector, so calls in its
/// instantiated body record their own instantiations, which are enqueued and
/// checked until the set is closed (a fixpoint).
///
/// Termination: the types reachable from a program are finite (enforced at the
/// type-parsing/expansion stage — a parameterised type referring to itself may
/// not have a parameter as a proper subterm of an argument; see
/// expandParameterizedTypes), so the instantiation set is finite. No growth
/// guard is needed here.
///
/// [seed] holds the base instantiations collected over the monomorphic clauses.
/// [definingClauses] returns the defining clauses for a "name/arity", or null if
/// the procedure is defined outside the checked unit (e.g. the root scope), in
/// which case it is not re-checked here. Returns the per-instantiation results
/// in dequeue order.
List<InstantiationCheckResult> checkInstantiationsClosed(
  wtc.InstantiationCollector seed,
  List<ast.Clause>? Function(String procKey) definingClauses, {
  Set<String> certifiedKeys = const {},
  Set<String> opaqueOnlyKeys = const {},
  List<ast.Clause>? Function(String procKey)? writtenClauses,
  Set<String> definedGuards = const {},
  bool Function(String procKey)? isParametric,
}) {
  // Types that arise only through the closure (e.g. Stream<Box<Msg>> from a
  // type-changing procedure) are not produced by the initial declaration-driven
  // expansion. They are materialized here and accumulated across rounds. A round
  // that discovers new such types re-runs the whole closure, so any
  // instantiation checked before the type existed is re-checked against the
  // complete DFA. Monomorphic recursion keeps the type set finite, so this
  // converges (a round adding no new type is the fixpoint).
  final extraTypes = <String, TypeDef>{};

  while (true) {
    final results = <InstantiationCheckResult>[];
    final processed = <String>{}; // "procKey#signature"
    final needed = <String>{}; // expanded type names referenced but not present
    Map<String, TypeDef>? templates;
    Set<String> knownTypes = const {}; // a representative env's type names
    final queue = <_Pending>[
      for (final inst in seed.all) _Pending(inst, const {}),
    ];

    void noteNeeded(ProcDecl decl, TypeEnvironment env) {
      for (final t in decl.argTypes) {
        final n = wtc.baseTypeName(t);
        if (n.contains('<') &&
            !env.types.containsKey(n) &&
            !extraTypes.containsKey(n)) {
          needed.add(n);
        }
      }
    }

    while (queue.isNotEmpty) {
      final pending = queue.removeAt(0);
      final inst = pending.inst;
      final sigKey = '${inst.procKey}#${inst.signature}';
      if (!processed.add(sigKey)) continue;

      templates ??= inst.env.typeTemplates;
      if (knownTypes.isEmpty) knownTypes = inst.env.types.keys.toSet();
      noteNeeded(inst.monoDecl, inst.env);

      final defining = definingClauses(inst.procKey);
      if (defining == null) continue; // defined outside the checked unit

      // Defer this instantiation if its own declaration references types not yet
      // materialized in this round (noted above). Checking it now would fault on
      // the missing automaton; it is re-induced and checked next round, once the
      // type has been materialized.
      final declTypesPresent = inst.monoDecl.argTypes.every((t) {
        final n = wtc.baseTypeName(t);
        return !n.contains('<') ||
            inst.env.types.containsKey(n) ||
            extraTypes.containsKey(n);
      });
      if (!declTypesPresent) continue;

      // Focused env augmented with types materialized so far this fixpoint.
      final focusedEnv = TypeEnvironment(
        {...inst.env.types, ...extraTypes},
        {...inst.env.procedures, inst.monoDecl.key: inst.monoDecl},
        paramProcDecls: inst.env.paramProcDecls,
        typeTemplates: inst.env.typeTemplates,
        base: inst.env,
      );

      // This instantiation is on the current cycle: a recursive (self or mutual)
      // call to it is checked at this instantiation, not re-inferred. Recursion
      // therefore records no new instantiation into [sub].
      final active = {...pending.active, inst.procKey: inst.monoDecl};
      final sub = wtc.InstantiationCollector();
      var res = TypeChecker(focusedEnv,
              collector: sub,
              callee:
                  wtc.CalleeClauses(definingClauses, verifyInstantiation),
              isParametric: isParametric)
          .checkSingleProcedure(inst.monoDecl, defining,
              activeInstantiations: active);
      // The defined guards of the clauses as written, at this instantiation
      // ([TypeChecker.checkDefinedGuards]).
      final written = writtenClauses?.call(inst.procKey);
      if (written != null &&
          definedGuards.isNotEmpty &&
          written.any((c) => c.guards != null && c.guards!.isNotEmpty)) {
        final guardErrors = TypeChecker(focusedEnv).checkDefinedGuards(
            written, definedGuards,
            includeParameterized: true);
        if (guardErrors.isNotEmpty) {
          res = TypeCheckResult([...res.errors, ...guardErrors]);
        }
      }
      // A parametric procedure certified by Phase A (abstract-instance check) is
      // well-typed at every instantiation by lem:parametricity, so its concrete
      // instantiation is not re-reported here; its body is still traversed so the
      // instantiations its calls induce are discovered and checked below.
      // Except where the instantiation binds a parameter to an input type: the
      // lemma's sigma replaces a parameter "by a type of the same mode", so it
      // certifies nothing there, and the clauses are checked at the binding as
      // Definition (Instantiation) requires (parameterized-types.tex).
      // And except a procedure certified at opaque instantiations only
      // ([ParametricCertification.opaqueOnlyKeys]): the lemma certifies it
      // where its parameters are opaque types, and its check is reported.
      if (!certifiedKeys.contains(inst.procKey) ||
          inst.bindsInputType ||
          opaqueOnlyKeys.contains(inst.procKey)) {
        results.add(InstantiationCheckResult(inst, res));
      }

      // A check adds to its focused environment the types it built for the
      // instantiations its calls name (well_typed_clause.dart
      // _buildDeclTypes).  They are monomorphic definitions the closure
      // discovered, like the ones materialized below, so they accumulate here
      // too: a later round rebuilds each focused environment from the
      // instantiation's own, which predates them, and a materialized type may
      // carry one as an argument, leaving the round a reference it cannot
      // resolve.
      for (final e in focusedEnv.types.entries) {
        if (!inst.env.types.containsKey(e.key) &&
            !extraTypes.containsKey(e.key)) {
          extraTypes[e.key] = e.value;
        }
      }

      // Enqueue the instantiations this body induces (recorded into [sub]),
      // noting any types they reference that still need materializing. They
      // carry the extended active set so mutual recursion is detected downstream.
      for (final next in sub.all) {
        noteNeeded(next.monoDecl, next.env);
        if (!processed.contains('${next.procKey}#${next.signature}')) {
          queue.add(_Pending(next, active));
        }
      }
    }

    if (needed.isEmpty || templates == null) return results;
    final have = {...knownTypes, ...extraTypes.keys};
    final newDefs = materializeInstantiations(needed, templates, have);
    if (newDefs.isEmpty) return results; // nothing further can be materialized
    extraTypes.addAll(newDefs);
    // loop: re-run the closure with the enlarged type set.
  }
}

/// Parse and type-check GLP source code
///
/// Convenience function that parses source and runs type checker, in
/// [ancestorScope] where one is given and against the language primitives
/// alone otherwise ([checkModule]).
TypeCheckResult checkSource(String source, {TypeEnvironment? ancestorScope}) {
  // Parse using main parser
  final lexer = Lexer(source);
  final tokens = lexer.tokenize();
  final parser = Parser(tokens);
  final module = parser.parseModule();

  // Type check the module
  return checkModule(module, ancestorScope: ancestorScope);
}
