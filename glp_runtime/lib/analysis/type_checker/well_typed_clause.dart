// lib/analysis/type_checker/well_typed_clause.dart
//
// Well-typed clause checking for GLP type system.
// Specification: TGLP (Moded-Types), sections/well-typing.tex Definition "Well-Typed Clause"
//
// A clause H :- G | B is well-typed if:
// 1. The moded head H is well-typed by the procedure's type
// 2. Each body atom is well-typed by its procedure's type
// 3. Variable pairs (X, X?) have:
//    - dual types if both occur in the head
//    - writer a subtype of the dual of the reader if both occur in the body
//    - head occurrence's dual a subtype of the body occurrence's dual if one
//      occurs in each (def:well-typed-clause-subtyping 3(b), relaxed from
//      equality in Moded-Types a5221fd)

import 'mode.dart';
import 'moded_term.dart';
import 'moded_head.dart';
import 'well_typed_term.dart';
import 'program_dfa.dart';
import 'subtyping.dart';
import 'meet.dart';
import 'type_ast.dart';
import 'root_scope.dart';
import 'param_expansion.dart';
import 'type_identity.dart' show bareInlinedParameters;
import '../../compiler/ast.dart' as ast;
import '../../compiler/glp_printer.dart' show constantSource;

// =============================================================================
// Per-instantiation collection (clause-template rule)
// =============================================================================

/// What call-site instantiation needs of the checker above it.
///
/// [of] gives the defining clauses of a procedure by "name/arity", or null where
/// it is defined outside the unit being checked.  [verify] answers whether a
/// candidate instantiation satisfies the two conditions TGLP def:instantiation
/// places on the callee: its clauses are well-typed by the expanded declaration,
/// and every input path of that declaration is accepted by some clause
/// (def:input-accepting-clause).
class CalleeClauses {
  final List<ast.Clause>? Function(String procKey) of;
  final bool Function(
          ProcDecl decl, TypeEnvironment env, List<ast.Clause> clauses) verify;
  const CalleeClauses(this.of, this.verify);
}

/// A concrete instantiation of a parameterized procedure, inferred at a call
/// site. Carries the monomorphic declaration the instantiation produces plus
/// the scope (env) in which it was inferred — that scope already holds the
/// concrete types, so the parameterized procedure's defining clauses can be
/// re-checked against this instantiation without any merged env.
/// See TGLP (Moded-Types), sections/parameterized-types.tex (Parameterised
/// Procedure Declarations).
class CollectedInstantiation {
  final String procKey;        // "name/arity" of the parameterized procedure
  final ProcDecl monoDecl;     // concrete declaration this instantiation produces
  final TypeEnvironment env;   // caller scope where inferred (holds concrete types)

  /// Whether the instantiation binds a parameter to an input type.  The
  /// abstract instance certifies a parametric procedure only for bindings of
  /// the parameter's own mode (Lemma "Parametricity": "sigma replaces the
  /// parameter by a type of the same mode"), so such an instantiation is
  /// checked on its own.
  final bool bindsInputType;

  CollectedInstantiation(this.procKey, this.monoDecl, this.env,
      {this.bindsInputType = false});

  /// Concrete-argument signature, for deduplication of identical instantiations.
  String get signature => monoDecl.argTypes.map(getFullTypeName).join(',');
}

/// Accumulates the distinct call-site instantiations of parameterized
/// procedures across a program's modules. Deduplicated by (procKey, signature)
/// so each distinct instantiation is checked once in Phase 2.
class InstantiationCollector {
  final Map<String, CollectedInstantiation> _byKeySig = {};

  void record(CollectedInstantiation inst) {
    _byKeySig.putIfAbsent('${inst.procKey}#${inst.signature}', () => inst);
  }

  Iterable<CollectedInstantiation> get all => _byKeySig.values;
}

// =============================================================================
// Result Types
// =============================================================================

/// Result of checking if a clause is well-typed
/// Includes modedHead and modedBodyAtoms for inspection/debugging
class ClauseCheckResult {
  /// Whether the clause is well-typed
  final bool isWellTyped;

  /// All variable type assignments from head and body
  final Map<String, VariableTypeInfo> variableTypes;

  /// List of errors found during checking
  final List<ClauseError> errors;

  /// The constructed moded head term (if available)
  final ModedTerm? modedHead;

  /// The constructed moded body atom terms
  final List<ModedTerm> modedBodyAtoms;

  ClauseCheckResult({
    required this.isWellTyped,
    required this.variableTypes,
    required this.errors,
    this.modedHead,
    this.modedBodyAtoms = const [],
  });

  factory ClauseCheckResult.failure(
    List<ClauseError> errors, [
    Map<String, VariableTypeInfo>? variableTypes,
    ModedTerm? modedHead,
    List<ModedTerm>? modedBodyAtoms,
  ]) {
    return ClauseCheckResult(
      isWellTyped: false,
      variableTypes: variableTypes ?? {},
      errors: errors,
      modedHead: modedHead,
      modedBodyAtoms: modedBodyAtoms ?? [],
    );
  }
}

/// Base class for clause checking errors
abstract class ClauseError {
  String get message;
}

/// The lines of the message of [errors], the errors of one ill-typed term:
/// its first inconsistent path in full, in the order the paths are walked
/// ([forEachCheckedPath]), and the number of the others, and each other error
/// in full (GLP #9 Cowork, 2026-10-20 09:22 UTC, item 3: "the error for an
/// ill-typed term prints the first failing path and the number of the rest").
/// Each path of a list runs down its spine, so printing every path printed
/// text quadratic in the list's length: a term of 100000 ill-typed elements
/// had some five billion steps in its paths (Code #11, 2026-10-19 17:32 UTC).
String termErrorLines(List<WellTypedError> errors) {
  final lines = <String>[];
  var paths = 0;
  var first = -1;
  for (final e in errors) {
    if (e is InconsistentPathError) {
      if (paths++ == 0) {
        first = lines.length;
        lines.add(e.message);
      }
    } else {
      lines.add(e.message);
    }
  }
  if (paths > 1) {
    final rest = paths - 1;
    lines.insert(first + 1,
        'and $rest more inconsistent ${rest == 1 ? 'path' : 'paths'} of the term');
  }
  return lines.join('\n  ');
}

/// Error in head checking
class HeadError extends ClauseError {
  final String procedureName;
  final List<WellTypedError> termErrors;

  HeadError(this.procedureName, this.termErrors);

  @override
  String get message =>
      'Head of $procedureName is not well-typed:\n  ${termErrorLines(termErrors)}';

  @override
  String toString() => message;
}

/// Error in body atom checking
class BodyAtomError extends ClauseError {
  final String procedureName;
  final int atomIndex;
  final List<WellTypedError> termErrors;

  BodyAtomError(this.procedureName, this.atomIndex, this.termErrors);

  @override
  String get message =>
      'Body atom $atomIndex ($procedureName) is not well-typed:\n  ${termErrorLines(termErrors)}';

  @override
  String toString() => message;
}

/// Error: variable pair not dual across clause
class ClauseDualityError extends ClauseError {
  final String baseName;
  final VariableTypeInfo? writerType;
  final VariableTypeInfo? readerType;
  final String writerLocation;
  final String readerLocation;
  final String? reason;

  ClauseDualityError(
    this.baseName,
    this.writerType,
    this.readerType,
    this.writerLocation,
    this.readerLocation, [
    this.reason,
  ]);

  @override
  String get message {
    final reasonStr = reason != null ? ': $reason' : '';
    return 'Variable pair ($baseName, $baseName?) not dual across clause$reasonStr: '
        'writer at $writerLocation=$writerType, reader at $readerLocation=$readerType';
  }

  @override
  String toString() => message;
}

/// Error: a guard atom tests a head occurrence at a type it cannot have.
///
/// TGLP typed-glp.tex, "Type checking of guards": the guard atom is well-typed
/// if the MEET of the occurrence's type and the type declared for the position
/// it occupies in the guard is non-empty.  An empty meet is a guard that can
/// never succeed --- no term is of both types --- and this is where it is named.
class GuardMeetError extends ClauseError {
  final String variableKey;
  final String guardFunctor;
  final DFAState occurrenceType;
  final DFAState guardType;

  GuardMeetError(this.variableKey, this.guardFunctor, this.occurrenceType,
      this.guardType);

  @override
  String get message =>
      'Guard $guardFunctor tests $variableKey at ${guardType.name}, which has no '
      'term in common with its type ${occurrenceType.name}: the meet is empty';

  @override
  String toString() => message;
}

/// Error: a goal of `run/3` whose clause does not have the `find_type` goal
/// that the goal it activates is checked by ([_activationErrors]).
///
/// TGLP modules.tex, "Dynamic Activation": "A goal run(Goal, Type?, Module) is
/// well-typed only if its clause has a goal find_type(P/N, Type) or
/// find_type(P/N, Hs, Type), P/N being the predicate of Goal, and Goal is
/// well-typed by the declaration of P/N in scope, or by its opaque instance at
/// Hs."
class ActivationError extends ClauseError {
  final int atomIndex;
  final String reason;

  ActivationError(this.atomIndex, this.reason);

  @override
  String get message => 'Body atom $atomIndex (run/3) is not well-typed: $reason';

  @override
  String toString() => message;
}

/// Error: undefined procedure
class UndefinedProcedureError extends ClauseError {
  final String procedureName;
  final int arity;

  UndefinedProcedureError(this.procedureName, this.arity);

  @override
  String get message =>
      'Undefined procedure: $procedureName/$arity';

  @override
  String toString() => message;
}

/// Error: arity mismatch
class ArityMismatchClauseError extends ClauseError {
  final String procedureName;
  final int expectedArity;
  final int actualArity;

  ArityMismatchClauseError(this.procedureName, this.expectedArity, this.actualArity);

  @override
  String get message =>
      'Arity mismatch for $procedureName: expected $expectedArity, got $actualArity';

  @override
  String toString() => message;
}

/// Exception thrown when a procedure is not declared (for use by type_checker.dart)
class UndeclaredProcedureError implements Exception {
  final String functor;
  final int arity;

  UndeclaredProcedureError(this.functor, this.arity);

  @override
  String toString() => 'UndeclaredProcedureError: $functor/$arity';
}

// =============================================================================
// Clause Representation
// =============================================================================

/// A parsed clause structure for type checking
class TypedClause {
  /// The head as an AST Goal
  final ast.Goal head;

  /// Body atoms as AST Goals
  final List<ast.Goal> bodyAtoms;

  /// Guard atoms as AST Goals: also the first [guardAtoms].length of
  /// [bodyAtoms], and a body atom at such an index is checked as a guard,
  /// which narrows the head occurrence it tests ([checkClause]).
  final List<ast.Goal> guardAtoms;

  TypedClause({
    required this.head,
    this.bodyAtoms = const [],
    this.guardAtoms = const [],
  });

  String get headFunctor => head.functor;
  int get headArity => head.arity;
}

// =============================================================================
// Public Functions
// =============================================================================

/// Check if a clause is well-typed in the given environment.
///
/// TGLP, Definition "Well-Typed Clause": a clause H :- G | B is well-typed if:
/// 1. modedHead(H, procType) is well-typed by the procedure's type
/// 2. For each body atom A, producedTerm(A, atomType) is well-typed
/// 3. All variable pairs (X, X?) across head and body are complementary
///
/// Returns constructed moded terms for inspection
///
/// [isParametric] says whether the procedure of a "name/arity" key is
/// parametrically well-typed (TGLP parameterized-types.tex, Definition
/// "Parametrically Well-Typed").  A call to a parameterised procedure for which
/// no instantiation is found is refused unless it is (TGLP
/// appendix-implementation-notes.tex, "The instantiation of a call").  Null
/// takes every callee to be, and checks every such call with the callee's
/// parameters open.
ClauseCheckResult checkClause(
  TypedClause clause,
  ProgramDFA dfa,
  TypeEnvironment env, {
  InstantiationCollector? collector,
  Map<String, ProcDecl> activeInstantiations = const {},
  CalleeClauses? callee,
  bool Function(String procKey)? isParametric,
}) {
  final errors = <ClauseError>[];
  final allVariableTypes = <String, VariableTypeInfo>{};
  final variableLocations = <String, String>{};
  ModedTerm? constructedModedHead;
  final constructedModedBodyAtoms = <ModedTerm>[];

  // The body side of each head/body variable pair of condition 3(b).
  //
  // The head's variable types below are read off the MODED head, whose step 2
  // (def:moded-head) has already replaced every head variable by its paired
  // variable.  A source head occurrence `X?` is therefore recorded here under
  // the key `X`, and a source head occurrence `X` under the key `X?` --- which
  // is the very key its body partner carries.  So a head/body pair of
  // def:well-typed-clause condition 3 is ONE key in this map, not two, and it
  // is the keys that collide, below, that are those pairs.
  //
  // EVERY body occurrence is kept, not the first.  Condition 3 is "for every
  // variable pair X and X? in C", and a reader that a guard implies
  // ground may occur more than once (Remark "Guards and SRSW"), so each of its body occurrences
  // is a pair with the head's and is compared with it.  Until 2026-09-27 only
  // the first was kept (putIfAbsent), and a second occurrence at a type the
  // head's is not within went unchecked.
  final headBodyPairs = <String, List<(VariableTypeInfo, String)>>{};

  // Every body occurrence of each key whose first occurrence is in the body,
  // for condition 3(a) on every body/body pair ([_checkBodyBodyPairs]).
  final bodyOccurrences = <String, List<(VariableTypeInfo, String)>>{};

  // A head occurrence a guard atom has NARROWED, by the key the head carries it
  // under.  "A guard atom that tests the type of a head occurrence narrows it
  // ... the occurrence has that meet as its type in the body, where condition 3
  // of Definition (Well-Typed Clause) is applied to it" (TGLP typed-glp.tex,
  // "Type checking of guards").  So it is this type, not the head's own, that
  // condition 3(b) compares against the body below.
  final narrowedByGuard = <String, VariableTypeInfo>{};

  // Look up procedure declaration for head
  final procDecl = env.getProcedure(clause.headFunctor, clause.headArity);
  if (procDecl == null) {
    return ClauseCheckResult.failure([
      UndefinedProcedureError(clause.headFunctor, clause.headArity),
    ]);
  }

  // Check arity match
  if (procDecl.arity != clause.headArity) {
    return ClauseCheckResult.failure([
      ArityMismatchClauseError(clause.headFunctor, procDecl.arity, clause.headArity),
    ]);
  }

  // The instantiation of each call to a parameterised procedure, read over the
  // whole clause before any goal is checked, the body goals in no order (TGLP
  // appendix-implementation-notes.tex, "The instantiation of a call";
  // [_instantiateCalls]), and in the same reading the `:=` goals whose writer is
  // an `Integer` (TGLP typed-glp.tex, "Type checking of :=").  It types the
  // head for itself, and Step 1 types it again, which numbers the clause's
  // anonymous variables from the start as before.
  final reading = _instantiateCalls(clause, procDecl, dfa, env,
      activeInstantiations: activeInstantiations,
      callee: callee,
      isParametric: isParametric);
  final plans = reading.plans;

  // Step 1: Check head well-typing
  final (headResult, modedHeadTerm) = _checkHeadWithTerm(clause, procDecl, dfa, env);
  constructedModedHead = modedHeadTerm;
  // The head's errors are added after the guards are read (below): a pair of
  // the head one of whose occurrences a guard narrows is checked at the
  // narrowed type, "A variable tested by a guard atom has the meet as its type
  // in the whole clause, its head included" (TGLP typed-glp.tex, "Type
  // checking of guards").
  final headErrorsAt = errors.length;
  for (final entry in headResult.variableTypes.entries) {
    allVariableTypes[entry.key] = entry.value;
    variableLocations[entry.key] = 'head';
  }

  // The calls to parameterised procedures no instantiation was inferred for,
  // with their goal index and the callee's template: asked of below, once the
  // clause is typed (Step 5).
  final uninstantiated = <(int, ast.Goal, ProcDecl)>[];

  // The goals `run/3` activates under a type identity `find_type/3` obtained
  // at h_1, ..., h_k, each read by its template's opaque instance at them, by
  // the index of its run/3 goal ([_opaqueActivations]).
  final activations = _opaqueActivations(clause, dfa, env);

  // Step 2: Check each body atom
  for (int i = 0; i < clause.bodyAtoms.length; i++) {
    final atom = clause.bodyAtoms[i];
    var (atomResult, modedAtomTerm) = _checkBodyAtomWithTerm(atom, i, dfa, env,
        callerVarTypes: allVariableTypes, collector: collector,
        activeInstantiations: activeInstantiations,
        callee: callee,
        plan: plans[i],
        assignmentType: reading.assignments[i],
        onUninstantiated: (call, template) =>
            uninstantiated.add((i, call, template)));

    if (modedAtomTerm != null) {
      constructedModedBodyAtoms.add(modedAtomTerm);
    }

    if (!atomResult.isWellTyped) {
      errors.add(BodyAtomError(atom.functor, i, atomResult.errors));
    }

    // The goal this run/3 goal activates, where it is one of [activations]:
    // checked by the template's opaque instance at h_1, ..., h_k, and its
    // occurrences typed by it and merged with the run/3 goal's own, each
    // marked [_activatedMark] so that the pair checks below take the one step
    // back at it ([_stepBack]).
    var activated = const <String>{};
    (atomResult, activated) =
        _readActivation(atom, i, activations[i], atomResult, dfa, env, errors);

    // Merge variable types with consistency checking: every occurrence, the
    // first of a key in this atom and its repeats ([WellTypedResult.repeats]).
    for (final entry in [
      ...atomResult.variableTypes.entries,
      for (final r in atomResult.repeats.entries)
        for (final info in r.value) MapEntry(r.key, info),
    ]) {
      final varKey = entry.key;
      final newInfo = entry.value;
      final mark = activated.contains(varKey) ? _activatedMark : '';

      if (allVariableTypes.containsKey(varKey)) {
        // A key the head already carries is this occurrence's partner in the
        // head, by the complementation above: keep the body side for condition
        // 3(b).  Until 2026-09-23 it was dropped here, on the comment that the
        // complementarity check below would catch it; that check pairs `X` with
        // `X?` and never sees a head/body pair, so condition 3(b) went
        // unchecked entirely and `held2(N?) :- self_key(N).` --- an `Integer`
        // handed out where the body produces a `Key` --- loaded.
        //
        // A key an EARLIER BODY ATOM carries is the same source form occurring
        // again in the body, which SRSW admits only under a relaxation (a
        // guard that implies the reader ground, or the type MutualRef(X)).  It is no pair with the earlier
        // occurrence, but it is one with the body occurrence of its partner,
        // so it is kept for condition 3(a) ([_checkBodyBodyPairs]).
        if (variableLocations[varKey] != 'head') {
          bodyOccurrences[varKey]?.add((newInfo, 'body atom $i$mark'));
        }
        if (variableLocations[varKey] == 'head') {
          if (i < clause.guardAtoms.length) {
            // A GUARD atom: it narrows the occurrence rather than being
            // measured against it.  S is the type the occurrence has so far ---
            // the head's, or what an earlier guard already narrowed it to --- and
            // T is the type declared for the position it occupies in this guard.
            final have = narrowedByGuard[varKey] ?? allVariableTypes[varKey]!;
            final met =
                meetOfTypes(have.typeState, newInfo.typeState, dfa, env);
            if (met == null) {
              errors.add(GuardMeetError(
                  varKey, atom.functor, have.typeState, newInfo.typeState));
            } else {
              narrowedByGuard[varKey] = VariableTypeInfo(
                typeState: met,
                mode: have.mode,
                isReader: have.isReader,
              );
            }
          } else {
            // The body goal is named, not just numbered: a 3(b) refusal is
            // almost always a DECLARATION at fault, and the reader has to know
            // which procedure's declaration to look at.
            headBodyPairs.putIfAbsent(varKey, () => []).add((
              newInfo,
              '${atom.functor}/${atom.arity} (body atom $i)$mark'
            ));
          }
        }
      } else {
        allVariableTypes[varKey] = newInfo;
        variableLocations[varKey] = 'body atom $i$mark';
        bodyOccurrences[varKey] = [(newInfo, 'body atom $i$mark')];
      }
    }
  }

  // The head's own errors, but for the pair of the head a guard narrowed an
  // occurrence of, which Step 3 checks at the narrowed type.
  bool narrowedPair(WellTypedError e) =>
      e is NonDualError &&
      (narrowedByGuard.containsKey(e.baseName) ||
          narrowedByGuard.containsKey('${e.baseName}?'));
  final headErrors = [
    for (final e in headResult.errors)
      if (!narrowedPair(e)) e
  ];
  if (headErrors.isNotEmpty) {
    errors.insert(headErrorsAt, HeadError(clause.headFunctor, headErrors));
  }

  // Step 3: Check variable pair duality across clause, a head occurrence at
  // the type a guard narrowed it to where one did.
  final dualityErrors = _checkClauseDuality(
    {...allVariableTypes, ...narrowedByGuard},
    variableLocations,
    dfa,
  );
  errors.addAll(dualityErrors);
  errors.addAll(_checkBodyBodyPairs(bodyOccurrences, dfa));

  // Step 4: condition 3(b) of def:well-typed-clause on the head/body pairs,
  // applied to the type a guard narrowed the head occurrence to where one did.
  errors.addAll(_checkHeadBodyPairs(
    {...allVariableTypes, ...narrowedByGuard},
    variableLocations,
    headBodyPairs,
    dfa,
  ));
  // And each further head occurrence of a key, typed by its own position, with
  // every body occurrence of its partner ([WellTypedResult.repeats]).
  for (final r in headResult.repeats.entries) {
    final pairs = headBodyPairs[r.key];
    if (pairs == null) continue;
    for (final info in r.value) {
      errors.addAll(_checkHeadBodyPairs(
          {r.key: info}, variableLocations, {r.key: pairs}, dfa));
    }
  }

  // Step 5: the calls to parameterised procedures whose bindings conflict, or
  // for which no instantiation is found ([_callPlanErrors]).  A head
  // occurrence (the type a guard narrowed it to, where one did) is a call
  // argument's partner under 3(b), a body occurrence of the other polarity
  // under 3(a).
  List<(VariableTypeInfo, bool)> partnersOf(String name, bool reader) {
    final own = reader ? '$name?' : name;
    final other = reader ? name : '$name?';
    final head = variableLocations[own] == 'head'
        ? (narrowedByGuard[own] ?? allVariableTypes[own])
        : null;
    return [
      if (head != null) (head, true),
      if (head != null)
        for (final info in headResult.repeats[own] ??
            const <VariableTypeInfo>[])
          (info, true),
      for (final (info, _) in bodyOccurrences[other] ??
          const <(VariableTypeInfo, String)>[])
        (info, false),
    ];
  }
  errors.addAll(
      _callPlanErrors(plans, uninstantiated, partnersOf, isParametric, env));

  return ClauseCheckResult(
    isWellTyped: errors.isEmpty,
    variableTypes: allVariableTypes,
    errors: errors,
    modedHead: constructedModedHead,
    modedBodyAtoms: constructedModedBodyAtoms,
  );
}

// =============================================================================
// The one step back from Opaque: a goal run/3 activates at an opaque instance
// =============================================================================

/// The suffix of the location of an occurrence in a goal that `run/3`
/// activates at an opaque instance ([_opaqueActivations]), which the pair
/// checks read for the one step back ([_stepBack]).
const String _activatedMark = ', in the goal run/3 activates';

/// The one step back from `Opaque` (TGLP modules.tex, "Opaque types": "The
/// type checker takes Opaque back to one opaque type in one place: in a goal
/// that run activates at an opaque instance at h_1, ..., h_k, a variable of
/// type T° may stand at a position typed T, for a type T whose opaque types
/// are labelled among h_1, ..., h_k"; GLP-Spec appendix-guards.tex, "Dynamic
/// activation": "At a position whose type has a parameter of the template in
/// it, Goal may hold a variable whose type has Opaque in its place").
///
/// Whether a pair whose one occurrence, of type [sub], must be within the
/// other's, [sup], at [supLocation], holds by it: the occurrence at [sup] is
/// in the goal run/3 activates, the opaque types of [sup] are labelled among
/// h_1, ..., h_k ([_labelledOpaquesOf]), and [sub] with each `Opaque` taken
/// back to the opaque type [sup] has at the same position is below [sup]
/// (subtyping.dart, [isSubtypeWithOpaqueAs]) --- of which [sub] = [sup]° is
/// the case the paper names.  Nowhere else: outside that goal `Opaque` is
/// below no opaque type (subtyping.dart, [isSubtype]), and it is a variable
/// that stands there, since a pair is of a variable's two occurrences.
bool _stepBack(
    DFAState sub, DFAState sup, String supLocation, ProgramDFA dfa) {
  if (!supLocation.endsWith(_activatedMark)) return false;
  final labelled = _labelledOpaquesOf(sup, dfa);
  if (labelled == null || labelled.isEmpty) return false;
  return isSubtypeWithOpaqueAs(sub, sup, labelled, dfa);
}

/// The opaque types labelled h ([DFAState.isRunOpaqueType]) that output type
/// [t] has at its positions, at either mode: "a type T whose opaque types are
/// labelled among h_1, ..., h_k" (TGLP modules.tex, "Opaque types"), each h
/// one of the labels a run/3 activation names.  Empty where [t] has no opaque
/// type, and null where it has one that is not labelled so.
Set<DFAState>? _labelledOpaquesOf(DFAState t, ProgramDFA dfa) {
  final found = <DFAState>{};
  var unlabelled = false;
  forEachReachableOutputState(t, dfa, (x) {
    if (x.isAbstractType) {
      if (!x.isRunOpaqueType) {
        unlabelled = true;
        return WalkStep.stop;
      }
      found.add(x);
      return WalkStep.skip;
    }
    return WalkStep.descend;
  });
  return unlabelled ? null : found;
}

/// A goal that `run/3` activates under a type identity `find_type/3`
/// obtained at h_1, ..., h_k, read by its template's opaque instance at them.
class _OpaqueActivation {
  /// The goal, the first argument of the run/3 goal.
  final ast.Goal goal;

  /// The template D: the caller's parameterised declaration `find_type/3`
  /// names; or the declaration `find_type/2` names, null where the scope
  /// being checked no longer holds it.
  final ProcDecl? template;

  /// h_1, ..., h_k as the clause writes them ([_activationLabels]), printed.
  final String label;

  /// D⟨h_1, ..., h_k⟩: the template with each parameter replaced by the
  /// opaque type labelled with its h ([runOpaqueTypeName]); the declaration
  /// itself for `find_type/2`, null as [template] is.
  final ProcDecl? decl;

  /// The environment D⟨h_1, ..., h_k⟩ is checked in: the clause's, with the
  /// opaque types and the types D⟨h_1, ..., h_k⟩ reaches.
  final TypeEnvironment env;

  _OpaqueActivation(this.goal, this.template, this.label, this.decl, this.env);
}

/// The goals of [clause] that `run/3` activates at an opaque instance, by the
/// index of their run/3 goal among the clause's body atoms.
///
/// "In a goal that run activates at an opaque instance at h_1, ..., h_k"
/// (TGLP modules.tex, "Opaque types"); the construct is the GLP language
/// paper's (GLP-Spec appendix-guards.tex, "Dynamic activation"): a host
/// activates a guest "by opaque_type(P/N, M, Hs), find_type(P/N, Hs, Type)
/// and run(Goal, Type, M)", `find_type(P/N, Hs, Type)` assigning Type "the
/// type identity of the opaque instance at Hs of the caller's parameterised
/// declaration of P/N, Hs a list of type identities, one per type parameter
/// of the declaration in declaration order".  So a goal is one of them where
/// the clause's body has `find_type(P/N, Hs, Type)`, P/N a ground reference
/// to a parameterised declaration of the clause's scope, of k type
/// parameters, Hs a list of k elements or a variable ([_activationLabels]),
/// and Type a writer, and `run(Goal, Type?, M)` with Goal a goal of P/N: Goal
/// is then authored for D⟨h_1, ..., h_k⟩, h_i being what Hs holds at i, and
/// is read by it, each parameter X_i an opaque type labelled by h_i as the
/// clause writes it --- two such being one exactly when the clause writes
/// them alike.  Any other goal of the root's `run/3` is refused
/// ([_activationRefusal]).
Map<int, _OpaqueActivation> _opaqueActivations(
    TypedClause clause, ProgramDFA dfa, TypeEnvironment env) {
  final atoms = clause.bodyAtoms;
  // The writer Type of each find_type/3 goal: its template and its h.
  final identities = <String, (ProcDecl, List<String>)>{};
  // And of each find_type/2 goal: the declaration of P/N in scope, which is
  // not parameterised.  "The condition is a requirement on the clause that
  // authors the goal: it must have Goal well-typed by the declaration of its
  // predicate in scope, with Type that declaration's identity, obtained via
  // find_type" (TGLP modules.tex, "Dynamic Activation").  Until 2026-11-12
  // such a goal was read at the `_?` of run/3's first argument, and nothing
  // was asked of it.
  final declared = <String, (String, int, ProcDecl?)>{};
  for (final g in atoms) {
    if (!namesRoot(g.functor, 'find_type') || g.arity != 2) continue;
    final ref = g.args[0];
    final type = g.args[1];
    if (ref is! ast.StructTerm || ref.functor != '/' || ref.args.length != 2) {
      continue;
    }
    final name = ref.args[0];
    final arity = ref.args[1];
    if (name is! ast.ConstTerm || name.value is! String) continue;
    if (arity is! ast.ConstTerm || arity.value is! int) continue;
    if (type is! ast.VarTerm || type.isReader) continue;
    if (env.paramProcDecls.containsKey('${name.value}/${arity.value}')) {
      continue;
    }
    declared[type.name] = (
      '${name.value}',
      arity.value as int,
      env.getProcedure(name.value as String, arity.value as int),
    );
  }
  for (final g in atoms) {
    if (!namesRoot(g.functor, 'find_type') || g.arity != 3) continue;
    final ref = g.args[0];
    final type = g.args[2];
    if (ref is! ast.StructTerm || ref.functor != '/' || ref.args.length != 2) {
      continue;
    }
    final name = ref.args[0];
    final arity = ref.args[1];
    if (name is! ast.ConstTerm || name.value is! String) continue;
    if (arity is! ast.ConstTerm || arity.value is! int) continue;
    if (type is! ast.VarTerm || type.isReader) continue;
    final template = env.paramProcDecls['${name.value}/${arity.value}'];
    if (template == null &&
        env.getProcedure(name.value as String, arity.value as int) == null) {
      // The scope being checked no longer holds the declaration: the linked
      // program retains the reachable procedures, and a template that only
      // find_type names is not among them.  The clause was checked by it in
      // its module; here the goal's occurrences are left untyped.
      declared[type.name] = ('${name.value}', arity.value as int, null);
      continue;
    }
    if (template == null || template.typeParams.isEmpty) continue;
    final labels = _activationLabels(g.args[1], template.typeParams.length);
    if (labels == null) continue;
    identities[type.name] = (template, labels);
  }
  if (identities.isEmpty && declared.isEmpty) return const {};

  final out = <int, _OpaqueActivation>{};
  for (var i = 0; i < atoms.length; i++) {
    final r = atoms[i];
    if (!namesRoot(r.functor, 'run') || r.arity != 3) continue;
    final type = r.args[1];
    if (type is! ast.VarTerm || !type.isReader) continue;
    final goal = switch (r.args[0]) {
      ast.StructTerm(:final functor, :final args) =>
        ast.Goal(functor, args, r.line, r.column),
      ast.ConstTerm(:final value) when value is String =>
        ast.Goal(value, const [], r.line, r.column),
      _ => null,
    };
    if (goal == null) continue;
    final own = declared[type.name];
    if (own != null) {
      final (ownName, ownArity, ownDecl) = own;
      final bareOwn = ownName.contains(':')
          ? ownName.substring(ownName.lastIndexOf(':') + 1)
          : ownName;
      if (goal.functor == bareOwn && goal.arity == ownArity) {
        // The linked program retains the reachable procedures (TGLP
        // modules.tex, Compilation, fifth step), and a declaration that only
        // find_type names is not among them: the clause was checked by it in
        // its module, and here the goal's occurrences are left untyped.
        out[i] = _OpaqueActivation(goal, ownDecl, 'its declaration', ownDecl,
            env);
      }
      continue;
    }
    final identity = identities[type.name];
    if (identity == null) continue;
    final (template, labels) = identity;
    // The template's name as its module carries it, and as the goal names
    // the entry it posts: bare.
    final bare = template.name.contains(':')
        ? template.name.substring(template.name.lastIndexOf(':') + 1)
        : template.name;
    if (goal.functor != bare || goal.arity != template.arity) continue;

    final inst = buildAbstractInstance(
        template, template.typeParams, env.typeTemplates,
        knownMonoTypes: env.types.keys.toSet(),
        names: {
          for (var k = 0; k < labels.length; k++)
            template.typeParams[k]: runOpaqueTypeName(labels[k])
        });
    final fresh = {
      for (final e in inst.typeDefs.entries)
        if (!env.types.containsKey(e.key)) e.key: e.value
    };
    final into = fresh.isEmpty ? env : _grownBy(env, dfa, fresh);
    out[i] = _OpaqueActivation(goal, template,
        labels.length == 1 ? labels.single : '[${labels.join(', ')}]',
        inst.decl, into);
  }
  return out;
}

/// Why body atom [atom] is not well-typed as a goal of the root's `run/3`,
/// [activation] being the goal it activates as [_opaqueActivations] reads it,
/// or null: "A goal run(Goal, Type?, Module) is well-typed only if its clause
/// has a goal find_type(P/N, Type) or find_type(P/N, Hs, Type), P/N being the
/// predicate of Goal, and Goal is well-typed by the declaration of P/N in
/// scope, or by its opaque instance at Hs" (TGLP modules.tex, "Dynamic
/// Activation").  Null where [atom] is no such goal, a program's own `run/3`
/// included: only the root's declaration has the wildcard.
///
/// A module writes the goal `run`, and a linked program names it `:run`
/// ([rootRenamed]).  A linked program keeps only the procedures its goals
/// reach, so there a declaration that only `find_type` names may be missing;
/// the clause was checked by it in its module.
String? _activationRefusal(
    ast.Goal atom, _OpaqueActivation? activation, TypeEnvironment env) {
  if (!namesRoot(atom.functor, 'run') || atom.arity != 3) return null;
  final declared = env.getProcedure(atom.functor, 3)?.argTypes.first;
  if (declared is! PrimitiveModeAlt) return null;
  if (activation == null) {
    return 'its clause has no goal find_type(P/N, Type) or '
        'find_type(P/N, Hs, Type) with P/N the predicate of the goal that it '
        'activates and Type its second argument';
  }
  if (activation.decl == null && atom.functor == 'run') {
    return '${activation.goal.functor}/${activation.goal.arity}, the predicate '
        'of the goal that it activates, is not declared in scope';
  }
  return null;
}

/// The reading [atomResult] of body atom [atom], the [i]-th, with that of the
/// goal it activates where it is a `run/3` goal, [activation], and the keys of
/// the occurrences in that goal; the errors are added to [errors].
///
/// The goal is checked by its declaration or by the template's opaque instance
/// at h_1, ..., h_k, and its occurrences typed by it, in place of the `_?` the
/// run/3 goal's first argument gives them (Definition "Type Assignment").  The
/// caller marks their locations [_activatedMark], so that the pair checks take
/// the one step back at them ([_stepBack]).
(WellTypedResult, Set<String>) _readActivation(
    ast.Goal atom,
    int i,
    _OpaqueActivation? activation,
    WellTypedResult atomResult,
    ProgramDFA dfa,
    TypeEnvironment env,
    List<ClauseError> errors) {
  final refused = _activationRefusal(atom, activation, env);
  if (refused != null) errors.add(ActivationError(i, refused));
  if (activation == null) return (atomResult, const {});
  final goalResult = _checkActivatedGoal(activation, dfa);
  if (!goalResult.isWellTyped) {
    errors.add(BodyAtomError(
        'run/3 activating ${activation.goal.functor}/'
        '${activation.goal.arity} at the opaque instance of '
        '${activation.template?.key} at ${activation.label}',
        i,
        goalResult.errors));
  }
  final activated = _activatedKeys(activation, goalResult);
  return (
    WellTypedResult(
      isWellTyped: atomResult.isWellTyped,
      variableTypes: {
        for (final e in atomResult.variableTypes.entries)
          if (!activated.contains(e.key)) e.key: e.value,
        ...goalResult.variableTypes,
      },
      errors: atomResult.errors,
      repeats: {
        for (final e in atomResult.repeats.entries)
          if (!activated.contains(e.key)) e.key: e.value,
        ...goalResult.repeats,
      },
    ),
    activated
  );
}

/// The labels h_1, ..., h_k of the [k] opaque types a `find_type(P/N, Hs,
/// Type)` goal's [hs] names, one per type parameter: each element as the
/// clause writes it --- a variable's name, or a constant's source --- where
/// [hs] is a list of k elements; the i-th element of the list a variable `H`
/// holds, `H[i]`, where it is a variable, or `H` itself where k is 1; null
/// otherwise.  Two labels are one exactly when the clause writes them alike.
List<String>? _activationLabels(ast.Term hs, int k) {
  String? one(ast.Term t) => switch (t) {
        ast.VarTerm(:final name) => name,
        ast.ConstTerm(:final value) when value != null =>
          constantSource(value),
        _ => null,
      };
  if (hs is ast.VarTerm) {
    return k == 1 ? [hs.name] : [for (var i = 1; i <= k; i++) '${hs.name}[$i]'];
  }
  final out = <String>[];
  ast.Term? t = hs;
  while (t is ast.ListTerm && !t.isNil) {
    final e = t.head == null ? null : one(t.head!);
    if (e == null) return null;
    out.add(e);
    t = t.tail;
  }
  if (t is! ast.ListTerm || out.length != k) return null;
  return out;
}

/// The keys of the variable occurrences of [activation]'s goal: those its
/// declaration types ([goalResult]), or, where the scope no longer holds the
/// declaration, every variable of the goal.
Set<String> _activatedKeys(
        _OpaqueActivation activation, WellTypedResult goalResult) =>
    activation.decl != null
        ? goalResult.variableTypes.keys.toSet()
        : {for (final a in activation.goal.args) ..._termVarKeys(a)};

/// The goal of [activation], checked by D⟨h_1, ..., h_k⟩ as a body goal is by its
/// declaration (Definition "Well-Typed Clause", condition 2).
WellTypedResult _checkActivatedGoal(
    _OpaqueActivation activation, ProgramDFA dfa) {
  final decl = activation.decl;
  if (decl == null) return WellTypedResult.success({});
  try {
    final moded = producedTerm(activation.goal, decl,
        typeEnv: activation.env);
    return _checkModedTermPerArg(moded, decl, dfa);
  } on ArityMismatchError catch (e) {
    return WellTypedResult.failureAt(e.message, e.message);
  }
}

/// The errors of a clause's or a goal's calls to parameterised procedures, by
/// the readings [_instantiateCalls] gave them ([plans]), [uninstantiated]
/// naming the calls checked with no declaration.
///
/// A call whose bindings conflict --- types supplied or fixed for every
/// parameter, and none serving --- is refused: "where types are supplied or
/// fixed and none serves, the bindings conflict and the call is refused"
/// (TGLP appendix-implementation-notes.tex, "The instantiation of a call",
/// cc4a891).  Where it was checked at the binding leaving the fewest sites
/// ill-typed, the check has named the sites that binding does not fit; this
/// names the conflict.
///
/// A call some parameter of which has no type supplied by a site or fixed by
/// the callee's clauses: "A parameter for which no type is supplied or fixed
/// is left open where the callee is parametrically well-typed (Section
/// sec:abstract-parameters), the call checked with it open ...; otherwise the
/// call is refused."  [_instantiateCalls] has read each such call: refused
/// where its callee is not parametrically well-typed; else checked with those
/// parameters open, the others at the types tried for them, and refused where
/// no map of the open ones can make it well-typed (TGLP
/// parameterized-types.tex, Definition "Instantiation"), its arguments
/// compared with the other occurrence of each variable, as [partnersOf] gives
/// them.  A call with no reading is asked so here.
List<ClauseError> _callPlanErrors(
  Map<int, _CallPlan> plans,
  List<(int, ast.Goal, ProcDecl)> uninstantiated,
  List<(VariableTypeInfo, bool)> Function(String name, bool reader) partnersOf,
  bool Function(String procKey)? isParametric,
  TypeEnvironment env,
) {
  final errors = <ClauseError>[];
  for (final e in plans.entries) {
    final plan = e.value;
    if (plan.conflict == null) continue;
    errors.add(BodyAtomError(plan.goal.functor, e.key, [
      ConflictingBindingsError(
          plan.goal, plan.template, plan.tried, plan.conflict!,
          calleeRead: plan.calleeRead)
    ]));
  }
  for (final (i, call, template) in uninstantiated) {
    final plan = plans[i];
    if (plan == null) {
      if (isParametric != null && !isParametric(template.key)) {
        errors.add(BodyAtomError(call.functor, i,
            [UninstantiatedCallError(call, template, template.typeParams)]));
        continue;
      }
      final reason = _noInstantiationReason(call, template, partnersOf, env);
      if (reason != null) {
        errors.add(BodyAtomError(
            call.functor, i, [NoInstantiationError(call, template, reason)]));
      }
      continue;
    }
    if (plan.refutation != null) {
      // No map of the parameters can make the call well-typed
      // ([_instantiateCalls]).
      errors.add(BodyAtomError(call.functor, i,
          [NoInstantiationError(call, template, plan.refutation!)]));
      continue;
    }
    if (plan.conflict != null) continue; // named above
    if (plan.refused) {
      errors.add(BodyAtomError(call.functor, i,
          [UninstantiatedCallError(call, template, plan.unsupplied)]));
    }
    // Otherwise left open, and well-typed so ([_instantiateCalls]).
  }
  return errors;
}

/// Convenience overload: Check if an ast.Clause is well-typed.
///
/// Throws [UndeclaredProcedureError] if the procedure is not declared.
///
/// Per spec: For type checking, H :- G | B is treated as H :- G, B (conjunction).
/// Guards are procedure calls with predefined type signatures.
ClauseCheckResult checkClauseFromAst(
  ast.Clause clause,
  ProgramDFA dfa,
  TypeEnvironment env, {
  InstantiationCollector? collector,
  Map<String, ProcDecl> activeInstantiations = const {},
  CalleeClauses? callee,
  bool Function(String procKey)? isParametric,
}) {
  // Convert ast.Clause to TypedClause
  // Note: ast.Clause.head is Atom, but Goal has same structure
  final head = ast.Goal(clause.head.functor, clause.head.args, clause.line, clause.column);

  // Convert guards to goals (guards are procedure calls for type checking).
  final guardGoals = <ast.Goal>[];
  if (clause.guards != null) {
    for (final guard in clause.guards!) {
      // Convert Guard to Goal - same structure
      guardGoals.add(ast.Goal(guard.predicate, guard.args, guard.line, guard.column));
    }
  }

  // Convert body goals (or empty list)
  final bodyGoals = clause.body ?? [];

  // Combine guards and body: H :- G | B is treated as H :- G, B
  final allBodyAtoms = [...guardGoals, ...bodyGoals];

  final typedClause = TypedClause(
    head: head,
    bodyAtoms: allBodyAtoms,
    guardAtoms: guardGoals,
  );

  // Check if procedure is declared
  if (!env.hasProcedure(typedClause.headFunctor, typedClause.headArity)) {
    throw UndeclaredProcedureError(typedClause.headFunctor, typedClause.headArity);
  }

  return checkClause(typedClause, dfa, env, collector: collector,
      activeInstantiations: activeInstantiations,
      callee: callee,
      isParametric: isParametric);
}

/// The guard meet errors of [clause]'s DEFINED guards, the clause taken as
/// written, before its defined guards are unfolded.
///
/// A defined guard is a guard atom: its argument is checked as a built-in
/// guard's is.  "Let S be the type of the occurrence and T the type declared
/// for the position it occupies in the guard.  The guard atom is well-typed if
/// the meet of S and T ... is non-empty" (TGLP typed-glp.tex, "Type checking of
/// guards").  The partial evaluator unfolds a defined guard into the clause
/// before the clause is checked (GLP-Spec appendix-guards.tex, "Defined guard
/// predicates"), so the atom is gone from the clause [checkClause] sees, and it
/// is asked of the clause as written here.  [definedGuards] names the guard
/// predicates (name/arity) the partial evaluator unfolds.  A guard over a type
/// with no term in common with the occurrence's can never succeed: until
/// 2026-10-02 `p(A) :- close(A?) | true.` with `A` at `Request?` was refused
/// only for the head the unfolding wrote, `p(ch([], []))`, and not against
/// `close(Channel(Closed, Closed)?)` (GLP 2026-10-01 23:58 UTC item 5).
List<GuardMeetError> definedGuardMeetErrors(ast.Clause clause,
    Set<String> definedGuards, ProgramDFA dfa, TypeEnvironment env) {
  final guards = [
    for (final g in clause.guards ?? const <ast.Guard>[])
      if (definedGuards.contains('${g.predicate}/${g.args.length}'))
        ast.Goal(g.predicate, g.args, g.line, g.column)
  ];
  if (guards.isEmpty) return const [];
  final procDecl =
      env.getProcedure(clause.head.functor, clause.head.args.length);
  if (procDecl == null) return const [];
  final head =
      ast.Goal(clause.head.functor, clause.head.args, clause.line, clause.column);
  final typed = TypedClause(head: head, bodyAtoms: guards, guardAtoms: guards);
  final (headResult, _) = _checkHeadWithTerm(typed, procDecl, dfa, env);

  // As [checkClause] meets a guard atom with the head occurrence it tests:
  // the occurrence's type so far --- the head's, or what an earlier guard
  // narrowed it to --- against the type the guard declares for its position.
  final narrowed = <String, VariableTypeInfo>{};
  final errors = <GuardMeetError>[];
  for (var i = 0; i < guards.length; i++) {
    final atom = guards[i];
    final (atomResult, _) = _checkBodyAtomWithTerm(atom, i, dfa, env,
        callerVarTypes: headResult.variableTypes);
    for (final entry in atomResult.variableTypes.entries) {
      final have = narrowed[entry.key] ?? headResult.variableTypes[entry.key];
      if (have == null) continue; // not an occurrence the head carries
      final met = meetOfTypes(have.typeState, entry.value.typeState, dfa, env);
      if (met == null) {
        errors.add(GuardMeetError(
            entry.key, atom.functor, have.typeState, entry.value.typeState));
      } else {
        narrowed[entry.key] = VariableTypeInfo(
            typeState: met, mode: have.mode, isReader: have.isReader);
      }
    }
  }
  return errors;
}

/// The base names of the variables of [clause] a reader of which may occur
/// more than once by the type of some occurrence ([licensesRepeatedReader]):
/// "A reader of type `MutualRef(X)` may occur more than once" (TGLP
/// `typed-constant-readers.tex`).
///
/// The question is asked of EVERY occurrence, and of the type the occurrence
/// has (Definition "Type Assignment": the state the automaton reaches by the
/// path from the root to that position), not of the top-level type name of a
/// head argument.  A head occurrence's type comes off the moded head
/// (Definition "Moded Head"), a body occurrence's off the produced moded term of
/// its unit goal, and a guard's off the guard atom, guards being type-checked as
/// a conjunction with the body: `is_mutual_ref(Ref?)`, declared
/// `procedure(X) is_mutual_ref(MutualRef(X)?)`, gives the occurrence it tests the
/// type `MutualRef(X)?` it narrows it to ("Type checking of guards").
///
/// The key is the BASE name --- the moded head carries `X` at the key `X?` and
/// `X?` at the key `X` (Definition "Moded Head", step 2), and SRSW counts a
/// variable and its pair together.
///
/// Errors are not collected: this is asked of clauses the checker has passed or
/// will reject on its own, and an occurrence whose path is inconsistent simply
/// yields no type and licenses nothing.  This is what the analyzer's SRSW check
/// asks.
Set<String> repeatableReaderVariables(
        ast.Clause clause, ProgramDFA dfa, TypeEnvironment env) =>
    _variablesTypedAtSomeOccurrence(clause, dfa, env, licensesRepeatedReader);

Set<String> _variablesTypedAtSomeOccurrence(ast.Clause clause, ProgramDFA dfa,
    TypeEnvironment env, bool Function(DFAState) qualifies) {
  final procDecl = env.getProcedure(clause.head.functor, clause.head.args.length);
  if (procDecl == null) return const {};

  final head = ast.Goal(
      clause.head.functor, clause.head.args, clause.line, clause.column);
  final guardGoals = [
    for (final g in clause.guards ?? const <ast.Guard>[])
      ast.Goal(g.predicate, g.args, g.line, g.column)
  ];
  final typedClause = TypedClause(
    head: head,
    bodyAtoms: [...guardGoals, ...(clause.body ?? const <ast.Goal>[])],
    guardAtoms: guardGoals,
  );

  final licensed = <String>{};
  void take(Map<String, VariableTypeInfo> types) {
    for (final entry in types.entries) {
      if (!qualifies(entry.value.typeState)) continue;
      final key = entry.key;
      licensed.add(key.endsWith('?') ? key.substring(0, key.length - 1) : key);
    }
  }

  final (headResult, _) = _checkHeadWithTerm(typedClause, procDecl, dfa, env);
  take(headResult.variableTypes);

  for (final atom in typedClause.bodyAtoms) {
    take(_bodyAtomVariableTypes(atom, dfa, env));
  }

  return licensed;
}

// =============================================================================
// The result type of `:=` (TGLP typed-glp.tex, "Type checking of :=")
// =============================================================================
//
// "The root declares the body kernel :=(Number, Exp?) ..., which assigns to its
// writer the value of an arithmetic expression.  A goal X := E is checked with
// the type of X taken as Integer where E is an integer expression --- an integer
// literal, a reader of type Integer, one of +, -, *, //, mod or abs over integer
// expressions, or integer, round, floor or ceil over any expression --- and as
// Number otherwise, / and the remaining functions of Exp yielding a Number
// whatever their operands" (TGLP 6858789, typed-constant-readers.tex, "Type
// checking of :=").  The declaration stays as it is; the goal is checked
// against it with its first argument an `Integer` where the rule says so.

/// Whether [atom] is an arithmetic assignment `X := E`.
bool _isAssignment(ast.Goal atom) =>
    namesRoot(atom.functor, ':=') && atom.arity == 2;

/// [atom] with every `Goal@Agent` taken off: the goal that is checked.
ast.Goal _unspawned(ast.Goal atom) {
  var goal = atom;
  while (goal is ast.SpawnGoal) {
    goal = goal.innerGoal;
  }
  return goal;
}

/// The operators and functions of `Exp` that keep an integer expression one:
/// "+, -, *, //, mod or abs over integer expressions" (TGLP 6858789).
const Set<String> _integerOperators = {'+', '-', '*', '//', 'mod'};
const Set<String> _integerUnary = {'abs'};

/// The functions of `Exp` whose value is an integer over any expression:
/// "integer, round, floor or ceil over any expression".
const Set<String> _integerConversions = {'integer', 'round', 'floor', 'ceil'};

/// The functions of `Exp` whose value is a real over any expression: "/,
/// real, sqrt, sin, cos, tan, asin, acos, atan, exp, ln or log over any
/// expression" (TGLP 1962166, "Type checking of :=").
const Set<String> _realFunctions = {
  '/', 'real', 'sqrt', 'sin', 'cos', 'tan', 'asin', 'acos', 'atan', 'exp',
  'ln', 'log',
};

/// The operators of `Exp` that yield a real where an operand is a real
/// expression: "+, -, * or pow with an operand a real expression".
const Set<String> _realIfOperand = {'+', '-', '*', 'pow'};

/// Whether [e] is a REAL EXPRESSION (TGLP 1962166, "Type checking of :=":
/// "a real literal, a reader of type Real, one of /, real, sqrt, sin, cos,
/// tan, asin, acos, atan, exp, ln or log over any expression, one of +, -, *
/// or pow with an operand a real expression, or abs over a real expression");
/// [realReader] answers for a reader by its variable's name.  "pow over
/// integers is a Number", so pow with no real operand is not.
bool isRealExpression(ast.Term e, bool Function(String name) realReader) {
  if (e is ast.ConstTerm) return e.value is double;
  if (e is ast.VarTerm) return e.isReader && realReader(e.name);
  if (e is ast.StructTerm) {
    if (_realFunctions.contains(e.functor) &&
        (e.args.length == 1 || (e.functor == '/' && e.args.length == 2))) {
      return true;
    }
    if (e.args.length == 2 && _realIfOperand.contains(e.functor)) {
      return isRealExpression(e.args[0], realReader) ||
          isRealExpression(e.args[1], realReader);
    }
    if (e.args.length == 1 && e.functor == 'abs') {
      return isRealExpression(e.args[0], realReader);
    }
  }
  return false;
}

/// Whether [e] is an INTEGER EXPRESSION (TGLP typed-glp.tex, "Type checking of
/// :="): an integer literal, a reader of type Integer --- [integerReader]
/// answers for one by its variable's name --- one of `+`, `-`, `*`, `//`, `mod`
/// or `abs` over integer expressions, or `integer`, `round`, `floor` or `ceil`
/// over any expression.  Anything else is not: a real literal, `/`,
/// the other functions, a writer, a term outside `Exp`.
bool isIntegerExpression(ast.Term e, bool Function(String name) integerReader) {
  if (e is ast.ConstTerm) return e.value is int;
  if (e is ast.VarTerm) return e.isReader && integerReader(e.name);
  if (e is ast.StructTerm) {
    if (e.args.length == 2 && _integerOperators.contains(e.functor)) {
      return isIntegerExpression(e.args[0], integerReader) &&
          isIntegerExpression(e.args[1], integerReader);
    }
    if (e.args.length == 1 && _integerUnary.contains(e.functor)) {
      return isIntegerExpression(e.args[0], integerReader);
    }
    if (e.args.length == 1 && _integerConversions.contains(e.functor)) {
      return true;
    }
  }
  return false;
}

/// Whether [state] is the type `Integer`: `Integer` itself, or a type the
/// checker finds structurally the same ([sameBaseType]), as `Count ::= Integer.`
/// is.  A wildcard and a procedure state are not.
bool _isIntegerState(DFAState state, ProgramDFA dfa) {
  if (state.isWildcard || state.isProcedure) return false;
  if (state.baseName == 'Integer') return true;
  return sameBaseType(state.baseName, 'Integer', dfa);
}

/// Whether [state] is the type `Real`, as [_isIntegerState] has `Integer`.
bool _isRealState(DFAState state, ProgramDFA dfa) {
  if (state.isWildcard || state.isProcedure) return false;
  if (state.baseName == 'Real') return true;
  return sameBaseType(state.baseName, 'Real', dfa);
}

/// The type the rule "Type checking of :=" gives the writer of a `:=` goal
/// beyond the root's `Number`: `Integer` on an integer expression, `Real` on
/// a real one.  And [term], for a goal `T =.. L` or `L ..= T` that the rule
/// "Type checking of =.. and ..=" checks at `Term` ([_typedUniv]).
enum AssignmentType { integer, real, term }

// =============================================================================
// The result type of `=..` and `..=` (TGLP typed-glp.tex, "Type checking of
// =.. and ..=")
// =============================================================================
//
// "The root declares =..(_, Stream(_)?), which composes a term from the list
// of its functor and its arguments, and ..=(Stream(_), _?), which decomposes
// a term into that list; a term so composed or decomposed may have variables
// of both modes, so the two are declared with wildcards.  A goal T =.. L is
// checked at =..(Term, Stream(Term)?) if L is a list of terms --- the empty
// list, a reader of a type that is a subtype of Stream(Term), or a list cell
// whose head is a term expression and whose tail is a list of terms --- and a
// goal L ..= T is checked at ..=(Stream(Term), Term?) if T is a term
// expression --- a constant, a reader of a type that is a subtype of Term, or
// a structure or a list cell over term expressions" (TGLP 48e99c2,
// typed-constant-readers.tex; Udi, 2026-11-11, to GLP #15).  The declarations
// stay as they are; the goal is checked against its own with the wildcards
// `Term` where the rule says so.

/// Whether [atom] is a composition `T =.. L`.
bool _isCompose(ast.Goal atom) =>
    namesRoot(atom.functor, '=..') && atom.arity == 2;

/// Whether [atom] is a decomposition `L ..= T`.
bool _isDecompose(ast.Goal atom) =>
    namesRoot(atom.functor, '..=') && atom.arity == 2;

/// Whether [atom] is a goal of `=..` or `..=`.
bool _isUniv(ast.Goal atom) => _isCompose(atom) || _isDecompose(atom);

/// Whether [e] is a TERM EXPRESSION ("Type checking of =.. and ..="): "a
/// constant, a reader of a type that is a subtype of Term, or a structure or
/// a list cell over term expressions"; [termReader] answers for a reader by
/// its variable's name.  A list is walked along its spine in a loop.
bool isTermExpression(ast.Term e, bool Function(String name) termReader) {
  ast.Term? t = e;
  while (t is ast.ListTerm && !t.isNil) {
    if (t.head == null || !isTermExpression(t.head!, termReader)) return false;
    t = t.tail;
  }
  if (t == null) return false;
  if (t is ast.ConstTerm) return true;
  if (t is ast.ListTerm) return true; // the empty list, a constant
  if (t is ast.VarTerm) return t.isReader && termReader(t.name);
  if (t is ast.StructTerm) {
    return t.args.every((a) => isTermExpression(a, termReader));
  }
  return false;
}

/// Whether [e] is a LIST OF TERMS ("Type checking of =.. and ..="): "the
/// empty list, a reader of a type that is a subtype of Stream(Term), or a
/// list cell whose head is a term expression and whose tail is a list of
/// terms"; [termReader] and [termListReader] answer for a reader by its
/// variable's name.
bool isListOfTerms(ast.Term e, bool Function(String name) termReader,
    bool Function(String name) termListReader) {
  ast.Term? t = e;
  while (t is ast.ListTerm && !t.isNil) {
    if (t.head == null || !isTermExpression(t.head!, termReader)) return false;
    t = t.tail;
  }
  if (t is ast.ListTerm) return true; // the empty list
  if (t is ast.VarTerm) return t.isReader && termListReader(t.name);
  return false;
}

/// [decl], the declaration of `=..` or `..=` in scope, with each wildcard
/// `Term` at its mode and each `Stream(_)` the `Stream(Term)` of the same
/// mode: `=..(Term, Stream(Term)?)` and `..=(Stream(Term), Term?)`.  A
/// declaration of another shape is left as it is: the rule types the root's
/// two.
ProcDecl _typedUniv(ProcDecl decl) {
  if (decl.arity != 2) return decl;
  const ofWildcard = '<_>';
  TypeExpr? retyped(TypeExpr t) {
    if (t is PrimitiveModeAlt) {
      return TypeRef(TypeRef.termType, t.line, t.column, isInput: t.isInput);
    }
    if (t is TypeRef && t.typeArgs.isEmpty && t.name.endsWith(ofWildcard)) {
      final template =
          t.name.substring(0, t.name.length - ofWildcard.length);
      return TypeRef('$template<${TypeRef.termType}>', t.line, t.column,
          isInput: t.isInput);
    }
    return null;
  }

  final first = retyped(decl.argTypes[0]);
  final second = retyped(decl.argTypes[1]);
  if (first == null || second == null) return decl;
  return ProcDecl(
    decl.name,
    [first, second],
    decl.line,
    decl.column,
    typeParams: decl.typeParams,
    isBuiltin: decl.isBuiltin,
    exported: decl.exported,
    imported: decl.imported,
    modulePath: decl.modulePath,
  );
}

/// The states of `Term` and of `Stream(Term)` by which the goals of `=..`
/// and `..=` among [atoms] at [indices] are read ([_assignmentTypes]): null
/// where there is no such goal, where the declaration in scope is not the
/// root's, or where a type of the name `Term` is defined in scope, the rule
/// then typing nothing.  `Stream(Term)` is built into [dfa] where no
/// declaration has named it yet ([_buildDeclTypes]).
(DFAState, DFAState)? _univStates(List<ast.Goal> atoms, List<int> indices,
    ProgramDFA dfa, TypeEnvironment env) {
  for (final i in indices) {
    final goal = _unspawned(atoms[i]);
    if (!_isUniv(goal)) continue;
    final decl = env.getProcedure(goal.functor, goal.arity);
    if (decl == null) continue;
    final typed = _typedUniv(decl);
    if (identical(typed, decl)) continue;
    _buildDeclTypes(typed, dfa, env);
    final term = dfa.states[TypeRef.termType];
    final list = dfa.states[baseTypeName(
        _isCompose(goal) ? typed.argTypes[1] : typed.argTypes[0])];
    if (term == null || list == null) continue;
    if (dfa.automata[term.name]?.anyFunctorTarget == null) continue;
    return (term, list);
  }
  return null;
}

/// What [_instantiateCalls] reads of a clause or a goal, each by body-atom
/// index: the instantiation of each call to a parameterised procedure, and the
/// `:=` goals whose writer is an `Integer` or a `Real` ("Type checking of
/// :=").
class _ClauseReading {
  final Map<int, _CallPlan> plans;
  final Map<int, AssignmentType> assignments;
  const _ClauseReading(this.plans, this.assignments);
}

/// The `:=` goals among [atoms], at the indices [assignments], whose writer is
/// an `Integer` by "Type checking of :=", given the occurrences of the clause
/// or goal typed so far, [typed], each by its key.  A variable is of type
/// Integer where an occurrence of it, or of its pair, has that type --- in the
/// head (the moded head's), in a guard, which narrows the head occurrence it
/// tests to that type ("Type checking of guards"), or in a body goal, a call to
/// a parameterised procedure at the binding taken for it --- or where it is the
/// writer of a `:=` goal whose expression is an integer expression.  The last
/// is read to a fixpoint, so that the goals of a body are read in no order:
/// `Y := X? + 1, X := N? * 2` types `Y` as the reverse order does.  A variable
/// that only the expressions of `:=` goals read has no type from them: their
/// positions are typed `Exp`.
///
/// The goals of `=..` and `..=` among them are read likewise, by "Type
/// checking of =.. and ..=", [univ] the states of `Term` and `Stream(Term)`
/// ([_univStates]): a variable is of a type that is a subtype of `Term`, or
/// of `Stream(Term)`, where an occurrence of it, or of its pair, has such a
/// type, or where it is the writer of a goal the rule checks at `Term`.
Map<int, AssignmentType> _assignmentTypes(List<ast.Goal> atoms,
    List<int> assignments, Iterable<(String, VariableTypeInfo)> typed,
    ProgramDFA dfa, [(DFAState, DFAState)? univ]) {
  final integers = <String>{};
  final reals = <String>{};
  final terms = <String>{};
  final termLists = <String>{};
  for (final (key, info) in typed) {
    final name = key.endsWith('?') ? key.substring(0, key.length - 1) : key;
    if (_isIntegerState(info.typeState, dfa)) integers.add(name);
    if (_isRealState(info.typeState, dfa)) reals.add(name);
    if (univ != null) {
      final state = info.typeState;
      final out = state.isDual ? dfa.states[state.baseName] : state;
      if (out != null && !out.isWildcard && !out.isProcedure) {
        if (isSubtype(out, univ.$1, dfa)) terms.add(name);
        if (isSubtype(out, univ.$2, dfa)) termLists.add(name);
      }
    }
  }
  bool composesTerm(ast.Goal goal) =>
      univ != null &&
      _isCompose(goal) &&
      isListOfTerms(goal.args[1], terms.contains, termLists.contains);
  bool decomposesTerm(ast.Goal goal) =>
      univ != null &&
      _isDecompose(goal) &&
      isTermExpression(goal.args[1], terms.contains);
  for (var grew = true; grew;) {
    grew = false;
    for (final i in assignments) {
      final assignment = _unspawned(atoms[i]);
      final result = assignment.args[0];
      if (result is! ast.VarTerm || result.isReader) continue;
      if (_isUniv(assignment)) {
        if (composesTerm(assignment) && terms.add(result.name)) grew = true;
        if (decomposesTerm(assignment)) {
          if (termLists.add(result.name)) grew = true;
          if (terms.add(result.name)) grew = true;
        }
        continue;
      }
      if (!integers.contains(result.name) &&
          isIntegerExpression(assignment.args[1], integers.contains)) {
        integers.add(result.name);
        grew = true;
      }
      if (!reals.contains(result.name) &&
          isRealExpression(assignment.args[1], reals.contains)) {
        reals.add(result.name);
        grew = true;
      }
    }
  }
  return {
    for (final i in assignments)
      if (_isUniv(_unspawned(atoms[i])))
        if (composesTerm(_unspawned(atoms[i])) ||
            decomposesTerm(_unspawned(atoms[i])))
          i: AssignmentType.term
        else
          ...const <int, AssignmentType>{}
      else if (isIntegerExpression(
          _unspawned(atoms[i]).args[1], integers.contains))
        i: AssignmentType.integer
      else if (isRealExpression(_unspawned(atoms[i]).args[1], reals.contains))
        i: AssignmentType.real
  };
}

/// [decl], the declaration of `:=` in scope, with its first argument an
/// `Integer` or a `Real`, as [type] says, where the root declares it
/// `Number`.  A declaration of another shape is left as it is: the rule
/// types the root's kernel.
ProcDecl _typedAssignment(ProcDecl decl, AssignmentType type) {
  if (decl.arity != 2) return decl;
  final result = decl.argTypes[0];
  if (result is! TypeRef || !namesRoot(result.name, 'Number') || result.isInput) {
    return decl;
  }
  if (type == AssignmentType.term) return decl;
  final name = type == AssignmentType.integer ? 'Integer' : 'Real';
  return ProcDecl(
    decl.name,
    [TypeRef(name, result.line, result.column), decl.argTypes[1]],
    decl.line,
    decl.column,
    typeParams: decl.typeParams,
    isBuiltin: decl.isBuiltin,
    exported: decl.exported,
    imported: decl.imported,
    modulePath: decl.modulePath,
  );
}

/// The types [atom]'s variable occurrences have, as a body unit goal: the
/// produced moded term of the goal, checked per argument against the declaration
/// in scope (Definition "Well-Typed Clause" condition 2).
///
/// The declaration in scope is the MONOMORPHIC one, which for a parameterised
/// procedure is its wildcard instantiation (param_expansion.dart, step 5): every
/// position the type parameter does not reach keeps its declared type, and every
/// position it does reach becomes `_`, which admits more than ground terms and so
/// licenses nothing.  That is what this is for --- call-site instantiation is the
/// closure's, and a call to a parameterised procedure contributes no variable
/// type at all in the pass that runs before it (the inferred instantiation names
/// types this DFA has not materialised), so asking the closure here would answer
/// nothing where the wildcard declaration answers `Integer` for
/// `measure(Stream(X)?, Integer, Stream(X))`'s second argument.
Map<String, VariableTypeInfo> _bodyAtomVariableTypes(
    ast.Goal atom, ProgramDFA dfa, TypeEnvironment env) {
  if (atom is ast.SpawnGoal) {
    return _bodyAtomVariableTypes(atom.innerGoal, dfa, env);
  }
  // A remote goal and a builtin goal contribute no type here; nothing is
  // relaxed on them.
  if (atom is ast.RemoteGoal) return const {};
  if (isBuiltinGoal(atom.functor)) return const {};

  final procDecl = env.getProcedure(atom.functor, atom.arity);
  if (procDecl == null || procDecl.arity != atom.arity) return const {};
  try {
    final term = producedTerm(atom, procDecl, typeEnv: env);
    return _checkModedTermPerArg(term, procDecl, dfa).variableTypes;
  } on ArityMismatchError {
    return const {};
  } on UnknownTypeError {
    return const {};
  } on StateError {
    return const {};
  }
}

/// Check if a goal is well-typed in the given environment.
///
/// Specification: TGLP `sections/glp-semantics.tex` (Well-Typed Outcomes):
/// "A goal G0 is well-typed by D if it is well-typed as a body." Being
/// well-typed as a body is Definition~\ref{def:well-typed-clause}
/// (`sections/well-typing.tex`) restricted to its body part:
///   - condition 2: for each unit goal A in the goal, the produced moded term A'
///     is well-typed by D; and
///   - condition 3: every variable pair X / X? in the goal has dual types
///     (relaxed to subtyping for body-body pairs per
///     Definition~\ref{def:well-typed-clause-subtyping}).
/// There is no head, so condition 1 (head well-typing) does not apply, and every
/// variable pair is body-body — so [_checkClauseDuality] applies the body-body
/// rule to all of them.
///
/// Its calls to parameterised procedures are read over the whole goal, the
/// goals in no order, as a clause's are: TGLP appendix-implementation-notes.tex,
/// "The instantiation of a call" (cc4a891), "the checker reads the sites of a
/// call over the whole clause, the body goals in no order, and a posted goal,
/// checked as a body (Section~\ref{sec:runtime-boundary}), the same way"
/// ([_instantiateCalls]).  [callee] gives the callee's clauses, whose fixed
/// types are tried and which a binding is to make well-typed, and
/// [isParametric] whether a callee is parametrically well-typed, as for a
/// clause ([checkClause]).  Until 2026-10-02 a goal's calls were instantiated
/// in order, each from the occurrences typed before it.
///
/// [goalAtoms] is the conjunction of unit goals (guards included, since a guard
/// is a body goal for type-checking, as in [checkClauseFromAst]). Returns a
/// [ClauseCheckResult] whose [ClauseCheckResult.errors] name the offending unit
/// goal or variable pair; [ClauseCheckResult.modedHead] is null (a goal has no
/// head).
ClauseCheckResult checkGoal(
  List<ast.Goal> goalAtoms,
  ProgramDFA dfa,
  TypeEnvironment env, {
  InstantiationCollector? collector,
  Map<String, ProcDecl> activeInstantiations = const {},
  CalleeClauses? callee,
  bool Function(String procKey)? isParametric,
}) {
  final errors = <ClauseError>[];
  final allVariableTypes = <String, VariableTypeInfo>{};
  final variableLocations = <String, String>{};
  final constructedModedBodyAtoms = <ModedTerm>[];
  final bodyOccurrences = <String, List<(VariableTypeInfo, String)>>{};
  final uninstantiated = <(int, ast.Goal, ProcDecl)>[];

  // The instantiation of each call, and the `:=` goals whose writer is an
  // `Integer`, read over the whole goal, as for a clause ([checkClause]): a goal
  // is a body with no head.
  final reading = _instantiateCalls(
      TypedClause(
          head: ast.Goal("'_goal_'", const [], 0, 0), bodyAtoms: goalAtoms),
      null,
      dfa,
      env,
      activeInstantiations: activeInstantiations,
      callee: callee,
      isParametric: isParametric);
  final plans = reading.plans;

  // The goals `run/3` activates, as for a clause ([checkClause]).
  final activations = _opaqueActivations(
      TypedClause(
          head: ast.Goal("'_goal_'", const [], 0, 0), bodyAtoms: goalAtoms),
      dfa,
      env);

  // Condition 2: each unit goal's produced moded term is well-typed by D.
  for (int i = 0; i < goalAtoms.length; i++) {
    final atom = goalAtoms[i];
    var (atomResult, modedAtomTerm) = _checkBodyAtomWithTerm(atom, i, dfa, env,
        callerVarTypes: allVariableTypes, collector: collector,
        activeInstantiations: activeInstantiations,
        callee: callee,
        plan: plans[i],
        assignmentType: reading.assignments[i],
        onUninstantiated: (call, template) =>
            uninstantiated.add((i, call, template)));

    if (modedAtomTerm != null) {
      constructedModedBodyAtoms.add(modedAtomTerm);
    }

    if (!atomResult.isWellTyped) {
      errors.add(BodyAtomError(atom.functor, i, atomResult.errors));
    }

    final Set<String> activated;
    (atomResult, activated) =
        _readActivation(atom, i, activations[i], atomResult, dfa, env, errors);

    for (final entry in atomResult.variableTypes.entries) {
      final at = 'body atom $i'
          '${activated.contains(entry.key) ? _activatedMark : ''}';
      allVariableTypes.putIfAbsent(entry.key, () => entry.value);
      variableLocations.putIfAbsent(entry.key, () => at);
      bodyOccurrences
          .putIfAbsent(entry.key, () => [])
          .add((entry.value, at));
    }
  }

  // Condition 3: variable-pair duality. A goal is a body, so every pair is
  // body-body; _checkClauseDuality applies the body-body rule to all pairs.
  final dualityErrors = _checkClauseDuality(
    allVariableTypes,
    variableLocations,
    dfa,
  );
  errors.addAll(dualityErrors);
  errors.addAll(_checkBodyBodyPairs(bodyOccurrences, dfa));

  // The calls whose bindings conflict, or for which no instantiation is found,
  // as in [checkClause]: a goal is a body, so each argument's partners are the
  // occurrences of the other polarity (condition 3(a)).
  List<(VariableTypeInfo, bool)> partnersOf(String name, bool reader) => [
        for (final (info, _) in bodyOccurrences[reader ? name : '$name?'] ??
            const <(VariableTypeInfo, String)>[])
          (info, false),
      ];
  errors.addAll(
      _callPlanErrors(plans, uninstantiated, partnersOf, isParametric, env));

  return ClauseCheckResult(
    isWellTyped: errors.isEmpty,
    variableTypes: allVariableTypes,
    errors: errors,
    modedHead: null,
    modedBodyAtoms: constructedModedBodyAtoms,
  );
}

/// Get the set of labels (functor/arity or constant) that a clause accepts
/// at a given argument position (1-indexed).
///
/// Returns null if the argument is a variable (wildcard - accepts everything).
/// Returns a set of strings like "[]", "[|]", "s/1", "0", "'0'" etc., a
/// constant spelled as its transition label is ([constantLabel]): `[]` the
/// empty list and `'[]'` the string, `0` the integer and `'0'` the string.
Set<String>? getAcceptedLabels(
  ast.Clause clause,
  int argIndex,
  TypeEnvironment env,
) {
  // argIndex is 1-indexed
  if (argIndex < 1 || argIndex > clause.head.args.length) {
    return {}; // Out of bounds - accepts nothing
  }

  final arg = clause.head.args[argIndex - 1];
  return getLabelsFromTerm(arg);
}

/// Extract labels from a term (public for coverage checking)
Set<String>? getLabelsFromTerm(ast.Term term) {
  if (term is ast.VarTerm || term is ast.UnderscoreTerm) {
    // Variable - wildcard, accepts anything
    return null;
  }

  if (term is ast.ConstTerm) {
    // Constant - accepts only this value, of its kind.  Until 2026-10-10 its
    // text, so a head's '[]' covered the empty list.
    final value = term.value;
    return {value == null ? 'null' : constantLabel(value)};
  }

  if (term is ast.ListTerm) {
    if (term.isNil) {
      return {'[]'};
    } else {
      // Non-empty list [H|T]
      return {'[|]'};
    }
  }

  if (term is ast.StructTerm) {
    // Structure - accepts functor/arity
    return {'${term.functor}/${term.arity}'};
  }

  // Unknown term type - conservative: empty set
  return {};
}

// =============================================================================
// Helper Functions
// =============================================================================

/// Get the full type name including ? if input mode.
String getFullTypeName(TypeExpr typeExpr) {
  if (typeExpr is PrimitiveModeAlt) {
    return typeExpr.isInput ? '_?' : '_';
  }
  if (typeExpr is TypeRef) {
    return typeExpr.isInput ? '${typeExpr.name}?' : typeExpr.name;
  }
  throw ArgumentError('Unknown type expression: $typeExpr');
}

/// The full type name of [typeExpr] without its input mark
/// ([withoutInputMark]): the name of the automaton pair it is checked by.
String baseTypeName(TypeExpr typeExpr) =>
    withoutInputMark(getFullTypeName(typeExpr));

// =============================================================================
// Internal Functions
// =============================================================================

/// Check head well-typing, each argument against its declared type's automaton, and return the constructed moded term
/// Returns both result and moded term
(WellTypedResult, ModedTerm?) _checkHeadWithTerm(
  TypedClause clause,
  ProcDecl procDecl,
  ProgramDFA dfa,
  TypeEnvironment env,
) {
  try {
    // Build moded head term (pass env for embedded mode handling in structures)
    final modedHeadTerm = modedHead(clause.head, procDecl, typeEnv: env);

    // Check each argument against its declared type's automaton
    final result =
        _checkModedTermPerArg(modedHeadTerm, procDecl, dfa, head: true);
    return (result, modedHeadTerm);
  } on ArityMismatchError catch (e) {
    return (WellTypedResult.failureAt(e.message, e.message), null);
  }
}

/// Check body atom well-typing and return the constructed moded term
/// Returns both result and moded term
///
/// [onUninstantiated] is told of a call to a parameterised procedure for which
/// no instantiation is inferred, with the callee's template; the caller asks of
/// it, once the clause is typed, whether any instantiation can exist
/// ([_noInstantiationReason]).
///
/// [plan] is the instantiation [_instantiateCalls] read for the call over the
/// whole clause, which a clause check gives for every call to a parameterised
/// procedure; with none --- a goal ([checkGoal]), a guard as written
/// ([definedGuardMeetErrors]) --- the instantiation is inferred from
/// [callerVarTypes], the occurrences typed before the call.
///
/// [assignmentType] is set for a `:=` goal whose writer is an `Integer` or a
/// `Real` by "Type checking of :=", as [_instantiateCalls] read the clause:
/// the goal is checked against the declaration of `:=` with its first
/// argument that type ([_typedAssignment]).
(WellTypedResult, ModedTerm?) _checkBodyAtomWithTerm(
  ast.Goal atom,
  int atomIndex,
  ProgramDFA dfa,
  TypeEnvironment env, {
  Map<String, VariableTypeInfo>? callerVarTypes,
  InstantiationCollector? collector,
  Map<String, ProcDecl> activeInstantiations = const {},
  CalleeClauses? callee,
  _CallPlan? plan,
  AssignmentType? assignmentType,
  void Function(ast.Goal call, ProcDecl template)? onUninstantiated,
}) {
  // Handle SpawnGoal (Goal@Agent) - type-check the inner goal
  if (atom is ast.SpawnGoal) {
    // Recursively type-check the inner goal
    return _checkBodyAtomWithTerm(atom.innerGoal, atomIndex, dfa, env,
        callerVarTypes: callerVarTypes, collector: collector,
        activeInstantiations: activeInstantiations,
        callee: callee,
        plan: plan,
        assignmentType: assignmentType,
        onUninstantiated: onUninstantiated);
  }

  // Handle RemoteGoal (M # proc(...)) - type-check against imported declaration
  if (atom is ast.RemoteGoal) {
    return _checkRemoteGoal(atom, atomIndex, dfa, env,
        callerVarTypes: callerVarTypes, plan: plan);
  }

  // Skip builtin goals (true, otherwise)
  if (isBuiltinGoal(atom.functor)) {
    return (WellTypedResult.success({}), null);
  }

  // Look up procedure declaration
  var procDecl = env.getProcedure(atom.functor, atom.arity);
  if (procDecl == null) {
    return (
      WellTypedResult.failureAt('${atom.functor}/${atom.arity}',
          'Undefined procedure: ${atom.functor}/${atom.arity}'),
      null
    );
  }

  // The writer of `X := E` is an `Integer` where E is an integer expression,
  // a `Real` where E is a real expression, and a `Number` otherwise, as the
  // root declares it (TGLP 1962166, "Type checking of :=").
  if (assignmentType != null && _isAssignment(atom)) {
    procDecl = _typedAssignment(procDecl, assignmentType);
  }

  // The environment the call's arguments are checked in: [env], unless the
  // call's instantiation needs types [env] cannot be given (see
  // [_buildDeclTypes]).
  var checkEnv = env;

  // A goal T =.. L whose L is a list of terms, and a goal L ..= T whose T is
  // a term expression, are checked at =..(Term, Stream(Term)?) and at
  // ..=(Stream(Term), Term?) (TGLP 48e99c2, "Type checking of =.. and ..=").
  if (assignmentType == AssignmentType.term && _isUniv(atom)) {
    procDecl = _typedUniv(procDecl);
    checkEnv = _buildDeclTypes(procDecl, dfa, env);
  }

  // Call-site instantiation for parameterized procedures.
  // If a parameterized template exists, try to infer type param bindings
  // from the caller's variable types and create a concrete proc decl.
  final paramTemplate = env.paramProcDecls[procDecl.key];
  if (paramTemplate != null) {
    // A call for which no instantiation is found: the modes the template
    // fixes are checked, and the caller is told, so that it can ask, once
    // the clause is typed, whether any instantiation can exist.
    (WellTypedResult, ModedTerm?) uninstantiated() {
      onUninstantiated?.call(atom, paramTemplate);
      return (_checkArgumentModes(atom, paramTemplate, env), null);
    }

    final enclosing = activeInstantiations[procDecl.key];
    if (enclosing != null) {
      // Recursive call: the callee is already being instantiated on the current
      // cycle. Recursion is monomorphic (TGLP, parameterised procedure
      // declarations) — the call is checked at the enclosing instantiation, never
      // inducing a new one. Falling through with procDecl = enclosing checks the
      // call's arguments against that instantiation; a call that would require a
      // different instantiation fails the per-argument / duality check, which is
      // exactly the rejection of polymorphic recursion. Nothing is recorded, so
      // recursion induces no instantiation.
      procDecl = enclosing;
    } else if (plan != null) {
      // The instantiation read over the whole clause ([_instantiateCalls]).
      final decl = plan.decl;
      if (decl == null) {
        // Some parameter is supplied no type by any site of the call, so no
        // instantiation is found.  The modes the template fixes are checked
        // here; the clause check refuses the call unless its callee is
        // parametrically well-typed, and checks it with the callee's
        // parameters open where it is ([checkClause], Step 5).
        return uninstantiated();
      }
      // Clause-template rule: the instantiation is recorded, so that the
      // callee's defining clauses are checked by it (Phase 2 / instantiation
      // closure), and the call's own arguments are checked by the declaration
      // it produces, its types built first (TGLP def:instantiation; see the
      // inference below).  A call whose bindings conflict is refused
      // ([checkClause], Step 5) and is checked at the nearest binding, so that
      // the clause check names the sites that binding does not fit and the
      // closure the callee's clauses that are not well-typed by it.
      collector?.record(CollectedInstantiation(decl.key, decl, env,
          bindsInputType: plan.bindsInputType));
      procDecl = decl;
      checkEnv = _buildDeclTypes(decl, dfa, env);
    } else if (callerVarTypes != null && callerVarTypes.isNotEmpty) {
      final inferred =
          _inferConcreteDecl(paramTemplate, atom, callerVarTypes, dfa, env);
      if (inferred != null) {
        final (inferredDecl, bindsInputType) = inferred;
        // Clause-template rule: record this instantiation so the parameterized
        // procedure's defining clauses are re-checked against it (Phase 2 /
        // instantiation closure). Then fall through to type the call site's own
        // arguments against the inferred concrete declaration: the call site is
        // itself a clause that must be well-typed (its variable-pair duality is
        // checked against the concrete element type), and typing the arguments
        // is also what lets closure infer instantiations through a parameterized
        // call's output (the output variable receives its concrete type here).
        collector?.record(CollectedInstantiation(
            inferredDecl.key, inferredDecl, env,
            bindsInputType: bindsInputType));
        procDecl = inferredDecl;
        // The inferred instantiation may name types that arise only through the
        // closure (e.g. Stream<Box<Msg>> from a type-changing procedure, or
        // Stream<NetInMsg> where the caller's stream is a named list) and are
        // not yet built.  They are built here, before the call's arguments are
        // checked: TGLP def:instantiation makes the CALLER's clause part of what
        // the instantiation must make well-typed ("C and the clauses of q are
        // well-typed when q's declaration is replaced by its expansion under
        // theta"), so the call is checked by that expansion and not by the
        // modes alone.  Until 2026-09-27 the modes alone were checked here and
        // the calling clause was never checked again once the closure had built
        // the types, so typed_social_agent.glp's agent/4 handed handle_response/6
        // a Constant where it takes a Key, unrefused.
        checkEnv = _buildDeclTypes(inferredDecl, dfa, env);
      } else {
        // No instantiation inferred from the occurrences typed so far (a
        // defined guard as written; a clause's and a goal's calls have a
        // [plan]).  The MODES the template fixes are checked here, and the
        // call goes to [onUninstantiated], so that a check that asks it can
        // ask, once every occurrence is typed, whether any map could make the
        // call well-typed ([_noInstantiationReason]): TGLP
        // parameterized-types.tex, Definition "Instantiation", refuses a call
        // only where no map of the parameters makes it well-typed.
        return uninstantiated();
      }
    } else {
      // No caller variable types available — can't infer type params.  As
      // above: the modes are checked here, and the clause check asks whether
      // any map can make the call well-typed.
      return uninstantiated();
    }
  }

  // Build produced term (no variable flip for body atoms)
  try {
    final modedAtomTerm = producedTerm(atom, procDecl, typeEnv: checkEnv);

    // Check each argument against its declared type's automaton
    final result = _checkModedTermPerArg(modedAtomTerm, procDecl, dfa);
    return (result, modedAtomTerm);
  } on ArityMismatchError catch (e) {
    return (WellTypedResult.failureAt(e.message, e.message), null);
  }
}

/// Build, in [env] and [dfa], the monomorphic types [decl] names that neither
/// holds yet: the expansions (TGLP parameterized-types.tex sec:param-expansion)
/// of the template instantiations an inferred instantiation of a call names,
/// nested ones included, so that the call is checked by the declaration the
/// instantiation produces (def:instantiation).  Returns the environment to
/// check the call in: [env] itself, grown by the new definitions, or --- where
/// [env]'s map of types cannot grow --- an environment extending it by them.
/// A name no template builds is left unbuilt, and the argument check names it.
TypeEnvironment _buildDeclTypes(
    ProcDecl decl, ProgramDFA dfa, TypeEnvironment env) {
  final needed = <String>{};
  for (final t in decl.argTypes) {
    final n = baseTypeName(t);
    if (n.contains('<') && !dfa.automata.containsKey(n)) needed.add(n);
  }
  if (needed.isEmpty) return env;
  final built = materializeInstantiations(
      needed, env.typeTemplates, {...env.types.keys});
  if (built.isEmpty) return env;
  return _grownBy(env, dfa, built);
}

/// [env] grown by the type definitions [added], with their automata added to
/// [dfa]: [env] itself, its map of types grown, or --- where that map cannot
/// grow --- an environment extending it by them.
TypeEnvironment _grownBy(
    TypeEnvironment env, ProgramDFA dfa, Map<String, TypeDef> added) {
  var into = env;
  try {
    env.types.addAll(added);
  } on UnsupportedError {
    into = TypeEnvironment(
      {...env.types, ...added},
      env.procedures,
      paramProcDecls: env.paramProcDecls,
      typeTemplates: env.typeTemplates,
      typeOrigins: env.typeOrigins,
    );
  }
  addTypesToProgramDFA(dfa, added.values, into.types);
  return into;
}

/// Condition 2 of `def:well-typed-clause` (`sections/well-typing.tex`) restricted
/// to what a call to a parameterised procedure decides without its instantiation.
///
/// The mode of each TOP-LEVEL argument of a parameterised declaration is fixed by
/// the template — `merge(Stream(X)?, Stream(X)?, Stream(X))` consumes at 1 and 2
/// and produces at 3 whatever `X` turns out to be — so an argument that is itself
/// a variable must be a reader at 1 and 2 and a writer at 3, whether or not the
/// element type is known. That is the mode-correspondence half of consistency
/// (`def:consistent-paths` rows 2 and 3, the same test `checkLeafConsistency`
/// case 1 applies); the element-type half genuinely needs the instantiation and
/// stays with the closure.
///
/// 🔴 **Only the top level.** A mode NESTED inside an argument is not fixed by the
/// template: it complements at each embedded `?` of the element type's definition
/// (`def:moded-head` step 1), and the element type is precisely what inference
/// could not supply. Checking nested positions here propagates the argument's own
/// mode into them and rejects correct writer-forwarding — the hollow message of
/// `sections/typed-glp.tex`, and `NetColdCall ::= intro(Constant, Response?)` in
/// `programs/social/graph/self.glp`, where the writer at slot 2 is right because
/// the type says `?` there. Measured 2026-08-02: a first cut of this function
/// that walked every path reported 29 such rejections across `social/graph`,
/// `cssn` and `social_graph_simulated_ui`, every one of them false.
///
/// This runs at the two points where the full per-argument check cannot: when
/// call-site inference binds no parameter, and when no caller variable types are
/// available.  (It ran at a third until 2026-09-27, where the inferred
/// instantiation named types not yet built; they are built there now, and the
/// call is checked by the instantiation --- [_buildDeclTypes].)  Until 2026-08-02
/// every such point returned success, so a call to the
/// root scope's `merge`, `send`, `receive` or `new_channel` with a writer and a
/// reader transposed was passed in silence — the error class
/// `sections/introduction.tex` gives as the paper's motivating example, and the
/// one the same call to a monomorphic procedure has always been rejected for.
///
/// 🔴 **Not at a bare parameter.** An argument whose declared type is a
/// parameter itself, `X` or `X?`, has the mode of the type the instantiation
/// binds there, and Definition (Instantiation) (`parameterized-types.tex`) maps
/// a parameter to any type of the program, an input type included
/// (`typed-glp.tex`, "Type Declarations": `Stream?` is a type), complementation
/// being an involution, $(T?)? = T$ (`appendix-type-automaton.tex`, Definition
/// "Dual Type Automaton").  So `procedure(X) p(Constant?, X)` takes a writer at 2 where
/// `X` is bound to an output type and a reader where it is bound to an input
/// type, and neither is fixed by the template: the mode there is decided with
/// the binding, in [_inferConcreteDecl], or by the atoms that type the variable.
WellTypedResult _checkArgumentModes(
    ast.Goal atom, ProcDecl decl, TypeEnvironment env) {
  final ModedTerm modedTerm;
  try {
    modedTerm = producedTerm(atom, decl, typeEnv: env);
  } on ArityMismatchError catch (e) {
    return WellTypedResult.failureAt(e.message, e.message);
  }
  if (modedTerm is! ModedCompound) return WellTypedResult.success({});

  final errors = <WellTypedError>[];
  for (int i = 0; i < decl.arity && i < modedTerm.args.length; i++) {
    final arg = modedTerm.args[i];
    if (arg is! ModedVariable) continue; // nested modes are the closure's
    if (isBareParameter(decl.argTypes[i], decl.typeParams)) continue;
    final wanted = arg.isReader ? Mode.consume : Mode.produce;
    if (arg.mode == wanted) continue;
    final expected = arg.isReader ? '↓ (consume)' : '↑ (produce)';
    final actual = arg.mode == Mode.consume ? '↓ (consume)' : '↑ (produce)';
    errors.add(InconsistentPathError(
        ModedPath([
          PathStep(
              symbol: arg.isReader ? '${arg.name}?' : arg.name,
              argIndex: i + 1,
              mode: arg.mode)
        ]),
        'Variable mode mismatch: ${arg.isReader ? "reader" : "writer"} '
        'requires $expected, got $actual'));
  }

  return errors.isEmpty
      ? WellTypedResult.success({})
      : WellTypedResult.failure(errors);
}

/// Check a remote goal (M # proc(...)) against the imported procedure declaration.
///
/// Type checking is local (TGLP modules.tex, cross-module type checking): we
/// look up the imported declaration in the local TypeEnvironment, not the
/// remote module.
///
/// An imported declaration that names type parameters is checked as a local
/// call to a parameterised procedure is, and never at its wildcard copy.  TGLP
/// `modules.tex`, "Cross-module type checking": "Where the imported declaration
/// names type parameters, as an exported one may, the call instantiates them as
/// a local call does (Definition (Instantiation)): a parameter the importing
/// module holds open stays open across the module boundary and is fixed at the
/// call, the clauses of the called procedure being those of the linked
/// program."  So the call's instantiation is inferred from [callerVarTypes] ---
/// where the caller holds a parameter open, as in the abstract instance of a
/// forwarding clause, the call is fixed at that abstract type --- and the call
/// is checked by the expansion under it.  The callee's clauses are not this
/// module's, so none are consulted and no instantiation is recorded: the
/// linked program, where the call is local, checks them.  The types the
/// instantiation names are built first where this DFA lacks them
/// ([_buildDeclTypes]).  Where the caller's arguments do not fix the
/// instantiation, only the modes the template fixes are checked here and the
/// rest is the linked program's, where the call is local and is refused if no
/// instantiation can make it well-typed ([_noInstantiationReason]).
///
/// In a clause the instantiation is the one [_instantiateCalls] read over the
/// whole clause, [plan]; with none --- a goal --- it is inferred from
/// [callerVarTypes].
(WellTypedResult, ModedTerm?) _checkRemoteGoal(
  ast.RemoteGoal remote,
  int atomIndex,
  ProgramDFA dfa,
  TypeEnvironment env, {
  Map<String, VariableTypeInfo>? callerVarTypes,
  _CallPlan? plan,
}) {
  // Flatten nested RemoteGoals to extract full module path and actual goal.
  // Example: ui#actors # render(X?) parses as RemoteGoal(ui, RemoteGoal(actors, render(X?)))
  // We need: modulePath = "ui#actors", innerGoal = render(X?)
  final pathParts = <String>[];
  ast.Goal innerGoal = remote;
  while (innerGoal is ast.RemoteGoal) {
    final rg = innerGoal;
    pathParts.add(rg.staticModuleName);
    innerGoal = rg.goal;
  }
  final modulePath = pathParts.join('#');
  final goalFunctor = innerGoal.functor;
  final goalArity = innerGoal.arity;

  // Look up: 'modulePath#goalFunctor/arity'
  final qualifiedKey = '$modulePath#$goalFunctor/$goalArity';

  // A parameterised import: instantiate at the call, never the wildcard copy
  // env.procedures holds for it (param_expansion.dart, step 5).
  final paramTemplate = env.paramProcDecls[qualifiedKey];
  if (paramTemplate != null) {
    final ProcDecl? inferred = plan != null
        ? plan.decl
        : (callerVarTypes != null && callerVarTypes.isNotEmpty)
            ? _inferConcreteDecl(
                    paramTemplate, innerGoal, callerVarTypes, dfa, env)
                ?.$1
            : null;
    if (inferred != null) {
      // No instantiation is recorded here, so whether it binds an input type
      // is the linked program's to act on, where the call is local.
      // The types the instantiation names are built before the call is
      // checked by it, as for a local call (_checkBodyAtomWithTerm).
      final checkEnv = _buildDeclTypes(inferred, dfa, env);
      try {
        final modedAtomTerm =
            producedTerm(innerGoal, inferred, typeEnv: checkEnv);
        return (
          _checkModedTermPerArg(modedAtomTerm, inferred, dfa),
          modedAtomTerm
        );
      } on ArityMismatchError catch (e) {
        return (WellTypedResult.failureAt(e.message, e.message), null);
      }
    }
    return (_checkArgumentModes(innerGoal, paramTemplate, env), null);
  }

  final procDecl = env.procedures[qualifiedKey];

  if (procDecl == null) {
    return (
      WellTypedResult.failureAt(
          qualifiedKey,
          'No imported declaration for $modulePath#$goalFunctor/$goalArity — '
          'add "imported procedure $modulePath#$goalFunctor(...)" to this module'),
      null
    );
  }

  // Type-check the inner goal's arguments against the imported declaration
  try {
    final modedAtomTerm = producedTerm(innerGoal, procDecl, typeEnv: env);
    final result = _checkModedTermPerArg(modedAtomTerm, procDecl, dfa);
    return (result, modedAtomTerm);
  } on ArityMismatchError catch (e) {
    return (WellTypedResult.failureAt(e.message, e.message), null);
  }
}

/// Check moded term per argument against declared type automata
///
/// Each argument is checked against its declared type's automaton directly.
///
/// [open] names the open types standing for the parameters a call is checked
/// with open ([_noInstantiationReason]): a path reaching one is consistent
/// ([forEachCheckedPath]), and two occurrences one of which is typed by
/// one are not compared, a map being free to bind the parameter as they need.
///
/// [head] says that [modedTerm] is a moded head, whose pairs are compared by
/// clause (a)'s head rule ([_headPairWithReason]); a body goal's are compared
/// for duality.
WellTypedResult _checkModedTermPerArg(
  ModedTerm modedTerm,
  ProcDecl decl,
  ProgramDFA dfa, {
  Set<String> open = const {},
  bool head = false,
}) {
  final errors = <WellTypedError>[];
  final variableTypes = <String, VariableTypeInfo>{};
  final repeats = <String, List<VariableTypeInfo>>{};

  // modedTerm should be a ModedCompound with args
  if (modedTerm is! ModedCompound) {
    return WellTypedResult.failureAt(
        'not-compound', 'Expected compound term for procedure');
  }

  // Check each argument
  for (int i = 0; i < decl.arity; i++) {
    final argType = decl.argTypes[i];

    // Get the automaton for the declared type directly
    // Type? → use T? automaton; Type → use T automaton
    final argTypeName = getFullTypeName(argType);

    Automaton argAutomaton;
    try {
      argAutomaton = dfa.getAutomaton(argTypeName);
    } on StateError {
      errors.add(InconsistentPathError(
        ModedPath([PathStep(symbol: argTypeName, argIndex: i + 1, mode: Mode.produce)]),
        'Unknown type: $argTypeName',
      ));
      continue;
    }

    // Check the paths of this argument against automaton
    final argTerm = modedTerm.args[i];

    forEachCheckedPath(argTerm, argAutomaton, dfa, open: open,
        (leaf, result, path) {
      if (!result.isConsistent) {
        errors.add(InconsistentPathError(path(), result.reason ?? 'Unknown'));
      } else if (result.variableAssignment != null) {
        final varKey = leaf.symbol;
        if (variableTypes.containsKey(varKey)) {
          // The same variable again: typed by its own position (TGLP
          // well-typing.tex, Definition "Type Assignment"), and paired as
          // every occurrence is, under condition 3 of Definition "Well-Typed
          // Clause with Subtyping" ([WellTypedResult.repeats]).  TGLP has no
          // rule that every occurrence of one variable has one type (GLP,
          // 2026-10-14 08:34 UTC): until 2026-10-14 a second occurrence at
          // another type was refused here (InconsistentVariableError), and
          // the root's send_to_net/1, reading Q? at `_?` inside msg(Q?, T?)
          // and at Key?, with it.
          repeats.putIfAbsent(varKey, () => []).add(result.variableAssignment!);
        } else {
          variableTypes[varKey] = result.variableAssignment!;
        }
      }
    });
  }

  // Definition (Well-Typed Clause), condition 4.
  errors.addAll(_secondInversions(modedTerm, head));

  // Check duality within this term, every occurrence of a writer against
  // every occurrence of its reader.
  errors.addAll(_checkTermDuality(variableTypes, dfa, open, head));
  for (final e in repeats.entries) {
    final key = e.key;
    final reader = key.endsWith('?');
    final base = reader ? key.substring(0, key.length - 1) : key;
    final partnerKey = reader ? base : '$base?';
    final partners = [
      if (variableTypes[partnerKey] != null) variableTypes[partnerKey]!,
      // A pair of two repeats is compared once, from the reader's side.
      if (reader) ...?repeats[partnerKey],
    ];
    for (final info in e.value) {
      for (final p in partners) {
        errors.addAll(
            _checkTermDuality({key: info, partnerKey: p}, dfa, open, head));
      }
    }
  }

  return WellTypedResult(
    isWellTyped: errors.isEmpty,
    variableTypes: variableTypes,
    errors: errors,
    repeats: repeats,
  );
}

/// Condition 4 of TGLP's Definition "Well-Typed Clause": on every path of the
/// moded head, and of every moded body goal, that ends at a functor or a
/// constant, mode inversions occur at most once, counted from the root.  The
/// root of a moded head is consumed and that of a moded body goal is produced.
/// So below its first mode inversion a clause writes variables only where the
/// mode is again the root's, and gives no value where the other party gives it.
///
/// An error for each path of [atom] whose second mode inversion is at a
/// functor or a constant.  The time is linear in the size of [atom].
List<WellTypedError> _secondInversions(ModedCompound atom, bool head) {
  final errors = <WellTypedError>[];
  final root = head ? Mode.consume : Mode.produce;
  final stack = <(ModedTerm, bool, PathLink)>[];
  void push(ModedCompound t, bool inverted, PathLink link) {
    for (var i = t.args.length - 1; i >= 0; i--) {
      if (t.args[i] is ModedVariable) continue;
      stack.add(
          (t.args[i], inverted, PathLink(pathStepOf(t.args[i], i + 1), link)));
    }
  }

  push(atom, false, PathLink(pathStepOf(atom, 0), null));
  while (stack.isNotEmpty) {
    final (t, above, link) = stack.removeLast();
    if (above && t.mode == root) {
      errors.add(InconsistentPathError(ModedPath.ending(link),
          'a second mode inversion at ${link.step.symbol}: only a variable is written there (Definition "Well-Typed Clause", condition 4)'));
      continue;
    }
    if (t is ModedCompound) push(t, above || t.mode != root, link);
  }
  return errors;
}

/// Check duality within a term (same logic as well_typed_term.dart).  A pair
/// one occurrence of which is typed by an open type of [open] is not compared
/// ([_checkModedTermPerArg]).  Where [head], the term is a moded head and each
/// pair is compared by clause (a)'s head rule ([_headPairWithReason]).
List<NonDualError> _checkTermDuality(
    Map<String, VariableTypeInfo> variableTypes, ProgramDFA dfa,
    [Set<String> open = const {}, bool head = false]) {
  final errors = <NonDualError>[];

  // Group by base name (X and X? share base "X")
  final baseNames = <String, Map<String, VariableTypeInfo>>{};

  for (final entry in variableTypes.entries) {
    final varKey = entry.key;
    final info = entry.value;

    final baseName = varKey.endsWith('?')
        ? varKey.substring(0, varKey.length - 1)
        : varKey;

    baseNames.putIfAbsent(baseName, () => {});
    baseNames[baseName]![varKey] = info;
  }

  // Check each base name
  for (final entry in baseNames.entries) {
    final baseName = entry.key;
    final variants = entry.value;

    final writerKey = baseName;
    final readerKey = '$baseName?';

    if (variants.containsKey(writerKey) && variants.containsKey(readerKey)) {
      final writerInfo = variants[writerKey]!;
      final readerInfo = variants[readerKey]!;
      if (open.contains(writerInfo.typeState.baseName) ||
          open.contains(readerInfo.typeState.baseName)) {
        continue;
      }

      if (head) {
        final (holds, reason) =
            _headPairWithReason(writerInfo, readerInfo, dfa);
        if (!holds) {
          errors.add(NonDualError(baseName, writerInfo, readerInfo, reason));
        }
      } else if (!_areDualTypes(writerInfo, readerInfo, dfa)) {
        errors.add(NonDualError(baseName, writerInfo, readerInfo));
      }
    }
  }

  return errors;
}

/// Normalize location to 'head' or 'body'
String _normalizeLocation(String location) {
  if (location == 'head') return 'head';
  if (location.startsWith('body')) return 'body';
  return location; // unknown stays as-is
}

/// Check variable pair type consistency across the entire clause: condition
/// 3 of TGLP Definition "Well-Typed Clause with Subtyping" on the first
/// occurrence of each key.
/// - Both in the head: clause (a)'s head rule, the type the one occurrence
///   receives within the type the other hands out ([_headPairWithReason])
/// - Both in the body: the writer's type a subtype of the reader's
///   ([_bodyBodyPairError])
/// - One in the head and one in the body: a DIRECTED subtyping check, the
///   dual of the head occurrence's type a subtype of the dual of the body
///   occurrence's (3(b))
List<ClauseDualityError> _checkClauseDuality(
  Map<String, VariableTypeInfo> variableTypes,
  Map<String, String> variableLocations,
  ProgramDFA dfa,
) {
  final errors = <ClauseDualityError>[];

  // Group by base name (X and X? share base "X")
  final baseNames = <String, Map<String, VariableTypeInfo>>{};
  final baseLocations = <String, Map<String, String>>{};

  for (final entry in variableTypes.entries) {
    final varKey = entry.key;
    final info = entry.value;
    final location = variableLocations[varKey] ?? 'unknown';

    final baseName = varKey.endsWith('?')
        ? varKey.substring(0, varKey.length - 1)
        : varKey;

    baseNames.putIfAbsent(baseName, () => {});
    baseNames[baseName]![varKey] = info;

    baseLocations.putIfAbsent(baseName, () => {});
    baseLocations[baseName]![varKey] = location;
  }

  // Check each base name
  for (final entry in baseNames.entries) {
    final baseName = entry.key;
    final variants = entry.value;
    final locations = baseLocations[baseName]!;

    final writerKey = baseName;
    final readerKey = '$baseName?';

    if (variants.containsKey(writerKey) && variants.containsKey(readerKey)) {
      final writerInfo = variants[writerKey]!;
      final readerInfo = variants[readerKey]!;
      final writerLoc = locations[writerKey] ?? 'unknown';
      final readerLoc = locations[readerKey] ?? 'unknown';
      
      // Normalize locations to 'head' or 'body'
      final writerNormLoc = _normalizeLocation(writerLoc);
      final readerNormLoc = _normalizeLocation(readerLoc);
      
      // Apply location-dependent rule (condition 3)
      if (writerNormLoc == readerNormLoc) {
        if (writerNormLoc == 'head') {
          // Both in head: clause (a)'s head rule ([_headPairWithReason]).
          final (isCompat, reason) =
              _headPairWithReason(writerInfo, readerInfo, dfa);
          if (!isCompat) {
            errors.add(ClauseDualityError(
              baseName,
              writerInfo,
              readerInfo,
              writerLoc,
              readerLoc,
              'Variables both in the head: $reason',
            ));
          }
        } else {
          final e = _bodyBodyPairError(
              baseName, writerInfo, readerInfo, writerLoc, readerLoc, dfa);
          if (e != null) errors.add(e);
        }
      } else {
        // One in head, one in body: a DIRECTED subtyping check, not equality.
        //
        // TGLP def:well-typed-clause-subtyping 3(b), as relaxed in Moded-Types
        // a5221fd: "if one occurs in the head and the other in the body, the
        // dual of the type of the head occurrence is a subtype of the dual of
        // the type of the body occurrence."  The prose above it says what the
        // check means: the two occurrences carry the SAME mode, and what the
        // head occurrence receives must be within what the body occurrence
        // accepts.  Taking the dual of each puts both in output polarity, which
        // is where <: is defined; sec:subtyping extends <: to input types by
        // complementation (A? <: B? if B <: A), which is what makes the
        // comparison well-formed at consumed positions.
        //
        // Equality was the base definition's condition 3(b) and is strictly
        // stronger, so nothing that passed before fails here.
        final headInfo = writerNormLoc == 'head' ? writerInfo : readerInfo;
        final bodyInfo = writerNormLoc == 'head' ? readerInfo : writerInfo;
        final headOutput = dfa.getState(headInfo.typeState.baseName);
        final bodyOutput = dfa.getState(bodyInfo.typeState.baseName);
        final bodyLoc = writerNormLoc == 'head' ? readerLoc : writerLoc;
        if (!isSubtype(headOutput, bodyOutput, dfa) &&
            !_stepBack(headOutput, bodyOutput, bodyLoc, dfa)) {
          errors.add(ClauseDualityError(
            baseName,
            writerInfo,
            readerInfo,
            writerLoc,
            readerLoc,
            'Variables across head/body: the head occurrence receives '
            '${headOutput.name}, which is not within what the body occurrence '
            'accepts (${bodyOutput.name})',
          ));
        }
      }
    }
  }

  return errors;
}

/// Condition 3(a) on one body/body pair: both in body, so subtyping S <: T
/// (Definition "Well-Typed Clause with Subtyping").  Writer X has output type
/// S; reader X? has dual type T?.
/// Need S <: T, both output types.  Null when the pair is well-typed.
ClauseDualityError? _bodyBodyPairError(
  String baseName,
  VariableTypeInfo writerInfo,
  VariableTypeInfo readerInfo,
  String writerLoc,
  String readerLoc,
  ProgramDFA dfa,
) {
  final writerOutputState = writerInfo.typeState; // S (output, not dual)
  final readerDualState = readerInfo.typeState;   // T? (dual)
  final readerOutputState = dfa.getState(readerDualState.baseName); // T (output)
  if (isSubtype(writerOutputState, readerOutputState, dfa)) return null;
  if (_stepBack(writerOutputState, readerOutputState, readerLoc, dfa)) {
    return null;
  }
  return ClauseDualityError(
    baseName,
    writerInfo,
    readerInfo,
    writerLoc,
    readerLoc,
    'Body variable pair: writer type ${writerOutputState.name} is not a subtype of ${readerOutputState.name}',
  );
}

/// Condition 3(a) on EVERY body/body pair, where [_checkClauseDuality] sees
/// the first body occurrence of each key only.
///
/// TGLP def:well-typed-clause condition 3 is "for every variable pair X and X?
/// in C", and a reader of type MutualRef(X) may occur in the body more than once
/// (TGLP typed-constant-readers.tex), so each body occurrence of X? is a pair with
/// the body occurrence of X and is compared with it.  [bodyOccurrences] holds,
/// for each key whose first occurrence is in the body, every body occurrence in
/// order, with the body atom it sits in; the pair of the two first occurrences
/// is [_checkClauseDuality]'s and is skipped here.  Until 2026-09-29 the later
/// occurrences were dropped (putIfAbsent), and a second `X?` at a type `X` is
/// not within went unchecked.
List<ClauseDualityError> _checkBodyBodyPairs(
  Map<String, List<(VariableTypeInfo, String)>> bodyOccurrences,
  ProgramDFA dfa,
) {
  final errors = <ClauseDualityError>[];
  for (final entry in bodyOccurrences.entries) {
    final writerKey = entry.key;
    if (writerKey.endsWith('?')) continue;
    final readers = bodyOccurrences['$writerKey?'];
    if (readers == null) continue;
    final writers = entry.value;
    for (var w = 0; w < writers.length; w++) {
      for (var r = 0; r < readers.length; r++) {
        if (w == 0 && r == 0) continue;
        final (writerInfo, writerLoc) = writers[w];
        final (readerInfo, readerLoc) = readers[r];
        final e = _bodyBodyPairError(
            writerKey, writerInfo, readerInfo, writerLoc, readerLoc, dfa);
        if (e != null) errors.add(e);
      }
    }
  }
  return errors;
}

/// Condition 3(b) of def:well-typed-clause-subtyping on the head/body pairs:
/// "if one occurs in the head and the other in the body, the dual of the type of
/// the head occurrence is a subtype of the dual of the type of the body
/// occurrence."  Equality --- condition 3(b) of the base def:well-typed-clause,
/// "they have the same type" --- is strictly stronger, so nothing that reading
/// admits is refused here.
///
/// The two occurrences carry the same mode (sec:subtyping), so both types are
/// output or both are input, and dualising turns the one case into the other:
///
/// * At a CONSUMED position the types are `T?` and `U?`, their duals `T` and
///   `U`, and the condition is `T <: U` --- what the head occurrence receives is
///   within what the body occurrence accepts.
/// * At a PRODUCED position the types are `T` and `U`, their duals `T?` and
///   `U?`, and `A? <: B?` is `B <: A` (sec:subtyping, "Subtyping extends to
///   input types by complementation"), so the condition is `U <: T` --- what the
///   body occurrence produces is within what the head occurrence hands out.
///
/// [headTypes] / [headLocations] are the clause's variable types, in which the
/// head's entries hold the key; [bodyOccurrences] holds, for each key, the body
/// side of EVERY pair it is in --- each body occurrence with the body goal it
/// sits in --- collected in [checkClause] where the body key met the head's.
/// Each is compared with the head's: condition 3 is "for every variable pair",
/// and a reader that a guard implies ground may occur in the body more than
/// once (Remark "Guards and SRSW").
List<ClauseDualityError> _checkHeadBodyPairs(
  Map<String, VariableTypeInfo> headTypes,
  Map<String, String> headLocations,
  Map<String, List<(VariableTypeInfo, String)>> bodyOccurrences,
  ProgramDFA dfa,
) {
  final errors = <ClauseDualityError>[];

  for (final entry in bodyOccurrences.entries) {
    for (final (bodyInfo, bodyLocation) in entry.value) {
      errors.addAll(_checkHeadBodyPair(
          entry.key, headTypes[entry.key], headLocations, bodyInfo,
          bodyLocation, dfa));
    }
  }

  return errors;
}

/// Condition 3(b) on one head/body pair: the head's occurrence of [varKey]
/// against one body occurrence, [bodyInfo] at [bodyLocation].
List<ClauseDualityError> _checkHeadBodyPair(
  String varKey,
  VariableTypeInfo? headInfo,
  Map<String, String> headLocations,
  VariableTypeInfo bodyInfo,
  String bodyLocation,
  ProgramDFA dfa,
) {
  if (headInfo == null) return const [];

  // A base name with no state of its own has no type to compare; the type
  // error, if there is one, is the term check's to report.
  final headBase = dfa.states[headInfo.typeState.baseName];
  final bodyBase = dfa.states[bodyInfo.typeState.baseName];
  if (headBase == null || bodyBase == null) return const [];
  if (headBase.isDual || bodyBase.isDual) return const [];

  // Consumed: T <: U.  Produced: U <: T.
  final consumed = headInfo.typeState.isDual;
  final (sub, sup) = consumed ? (headBase, bodyBase) : (bodyBase, headBase);
  if (isSubtype(sub, sup, dfa)) return const [];
  if (consumed && _stepBack(sub, sup, bodyLocation, dfa)) return const [];

  final baseName =
      varKey.endsWith('?') ? varKey.substring(0, varKey.length - 1) : varKey;
  return [
    ClauseDualityError(
      baseName,
      headInfo,
      bodyInfo,
      headLocations[varKey] ?? 'head',
      bodyLocation,
      consumed
          ? 'Variables across head/body: the head occurrence receives '
              '${headBase.name}, which is not within what the body occurrence '
              'accepts (${bodyBase.name})'
          : 'Variables across head/body: the body occurrence produces '
              '${bodyBase.name}, which is not within what the head occurrence '
              'hands out (${headBase.name})',
    )
  ];
}

/// Check if writer and reader types are dual: uses DFAState.baseName and isDual
bool _areDualTypes(VariableTypeInfo writerInfo, VariableTypeInfo readerInfo, ProgramDFA dfa) {
  final (isCompat, _) = _areDualTypesWithReason(writerInfo, readerInfo, dfa);
  return isCompat;
}

/// Clause (a) of Definition "Well-Typed Clause with Subtyping" on a pair both
/// of whose occurrences are in the head: "if both occur in the head, the dual
/// of the type of X is a subtype of the type of X?" (TGLP well-typing.tex,
/// b927b41) --- the input's type within the output's.  Until 2026-10-15 the
/// pair had to be exactly dual, and a head could not place an Ask taken from
/// its input into an output stream of a union containing Ask (GLP, 2026-10-15
/// 11:00 UTC, item 2).
///
/// [writerInfo] and [readerInfo] are the moded head's occurrences, keyed as it
/// keys them, each variable complemented (Definition "Moded Head", step 2):
/// one stands at an input type A? --- the occurrence that receives a term ---
/// and the other at an output type B --- the occurrence that hands it out ---
/// whichever of the two keys each is.  Taking the paper's X at A?, its dual A
/// is to be a subtype of B; taking it at B, B? is to be a subtype of A?, which
/// complementation (Section "Subtyping": A? <: B? if B <: A) makes the same
/// A <: B.  Exact duality, the same base at opposite polarities, is the case
/// A = B.
(bool, String?) _headPairWithReason(VariableTypeInfo writerInfo,
    VariableTypeInfo readerInfo, ProgramDFA dfa) {
  if (writerInfo.mode != Mode.produce) {
    return (false, 'Writer must have produce mode');
  }
  if (readerInfo.mode != Mode.consume) {
    return (false, 'Reader must have consume mode');
  }
  final w = writerInfo.typeState;
  final r = readerInfo.typeState;
  if (w.isDual == r.isDual) {
    return (false, 'One must be dual, other not: ${w.name} vs ${r.name}');
  }
  final received = w.isDual ? w : r;
  final handed = w.isDual ? r : w;
  final a = dfa.getState(received.baseName);
  final b = dfa.getState(handed.baseName);
  if (isSubtype(a, b, dfa)) return (true, null);
  return (
    false,
    '${w.name} vs ${r.name}: the occurrence that receives ${a.name} hands '
        'it out at ${b.name}, and ${a.name} is not a subtype of ${b.name} '
        '(TGLP well-typing.tex, Definition "Well-Typed Clause with '
        'Subtyping", clause (a))'
  );
}

/// Check duality with reason for failure
/// TGLP, Definition "Well-Typed Clause": head-head and body-body pairs must
/// have dual types.
/// Dual types have the same baseName and opposite isDual flag.
/// Example: Stream is dual to Stream?, _ is dual to _?
/// Note: Stream is NOT dual to _ (different base names)
(bool, String?) _areDualTypesWithReason(VariableTypeInfo writerInfo, VariableTypeInfo readerInfo, ProgramDFA dfa) {
  // Mode check: writer must produce, reader must consume
  if (writerInfo.mode != Mode.produce) {
    return (false, 'Writer must have produce mode');
  }
  if (readerInfo.mode != Mode.consume) {
    return (false, 'Reader must have consume mode');
  }

  // States must be duals: the same base type (up to structural identity,
  // TGLP modules.tex, "Structural type compatibility"), opposite isDual.  Applies to all types including
  // wildcards: _ is dual to _?, Stream is dual to Stream?.
  if (!sameBaseType(writerInfo.typeState.baseName, readerInfo.typeState.baseName, dfa)) {
    return (false, 'Types must have same base: ${writerInfo.typeState.name} vs ${readerInfo.typeState.name}');
  }

  // One must be dual, the other not
  if (writerInfo.typeState.isDual == readerInfo.typeState.isDual) {
    return (false, 'One must be dual, other not: ${writerInfo.typeState.name} vs ${readerInfo.typeState.name}');
  }

  return (true, null);
}

// =============================================================================
// Call-site instantiation for parameterized procedures
// =============================================================================

/// Error: a call to a parameterised procedure has no instantiation.
///
/// TGLP `parameterized-types.tex`, Definition "Instantiation": a map of the
/// callee's parameters to types of the program is an instantiation of the call
/// if the calling clause and the callee's clauses are well-typed when the
/// callee's declaration is replaced by its expansion under the map.  The error
/// names the call and the callee, the declaration no map instantiates, and
/// [reason], the argument no expansion of it admits ([_noInstantiationReason]).
class NoInstantiationError extends WellTypedError {
  final ast.Goal call;
  final ProcDecl callee;
  final String reason;

  NoInstantiationError(this.call, this.callee, this.reason);

  @override
  String get message {
    final params = callee.typeParams.join(', ');
    final s = callee.typeParams.length == 1 ? '' : 's';
    return 'No instantiation of ${callee.key} for the call $call: $reason, so '
        'no map of its parameter$s $params to types of the program makes the '
        'call well-typed by procedure($params) '
        '${callee.name}(${callee.argTypes.join(', ')}) (TGLP '
        'parameterized-types.tex, Definition "Instantiation")';
  }

  @override
  String toString() => message;
}

/// The name of the open type standing for a parameter of [template] while
/// [_noInstantiationReason] asks whether any map of the parameters can make a
/// call well-typed: distinct from the probes of [_probeOf] and
/// [_calleeFixedTypes], whose environment a callee's clause may be checked in.
const String _openParamPrefix = r'$open_';

/// Why no instantiation of [template]'s parameters can make [call] well-typed,
/// or null where one may: the call checked with the callee's parameters open.
///
/// TGLP appendix-implementation-notes.tex, "The instantiation of a call"
/// (cc4a891): "A parameter for which no type is supplied or fixed is left open
/// where the callee is parametrically well-typed
/// (Section~\ref{sec:abstract-parameters}), the call checked with it open and
/// every argument typed at its position".  [bound] binds some parameters to
/// types --- those a call's sites supply or its callee's clauses fix
/// ([_instantiateCalls]) --- and only the rest are left open; empty, every
/// parameter is open.
///
/// Definition "Instantiation" (parameterized-types.tex): a map $\theta$ is an
/// instantiation of the call if the calling clause is well-typed (among other
/// conditions) when the callee's declaration is replaced by its expansion
/// under $\theta$.  So the call is asked the two conditions of Definition
/// "Well-Typed Clause with Subtyping" that bear on it, each with the open
/// parameters open: a comparison that reaches one holds, since a map could
/// bind it to whatever stands there.
///
/// * Condition 2: the produced moded term of the call is typed at every
///   position, a constant or a constructed argument as a variable is: `foo`
///   where `Integer?` is read has no well-typing under any map, and neither
///   has `[a]` where `OpenStream(X)?`'s cons is to be read and `[]` stands.  A
///   position an open parameter reaches holds whatever stands there
///   ([forEachCheckedPath]'s `open`).
/// * Condition 3: each variable occurrence the typing types --- a top-level
///   argument or one inside a constructed term --- is related to its other
///   occurrences in the clause.  [partnersOf] gives, for a variable and the
///   polarity it has in the call, those occurrences: a head occurrence (true),
///   whose pair is 3(b) --- the head's type within the call's where the head
///   occurrence is consumed, the call's within the head's where it is
///   produced --- and the body occurrences of the other polarity (false),
///   whose pair is 3(a), the writer's type within the reader's.
///
/// A relation that fails fails under every map, and the call has no
/// instantiation.  That one map makes every relation hold at once is not
/// asked, so this refuses no call that has an instantiation and may pass one
/// that has none.  Until 2026-10-02 only the variables that are top-level
/// arguments were compared, so `procedure(X) p(Integer?, Stream(X))` took
/// `p(foo, _)`, `foo` at `Integer?` (GLP #3 Cowork, 2026-10-02 15:46 UTC).
///
/// A declaration reaching a template that has a parameter as an alternative
/// is not asked: an open parameter there would hide alternatives a map adds,
/// so the open relation would no longer be weaker than every expansion's.
String? _noInstantiationReason(
  ast.Goal call,
  ProcDecl template,
  List<(VariableTypeInfo, bool)> Function(String name, bool reader) partnersOf,
  TypeEnvironment env, {
  Map<String, String> bound = const {},
}) {
  if (paramUsedAsTypeAlternative(template, env.typeTemplates)) return null;
  final openOf = {
    for (final tp in template.typeParams)
      if (!bound.containsKey(tp)) tp: '$_openParamPrefix$tp'
  };
  final openNames = openOf.values.toSet();
  final built = _declInAbstractTypes(
      template, {...bound, ...openOf}, const {}, openNames, env);
  if (built == null) return null; // a type the declaration names is not in scope
  final (openDecl, openEnv, openDfa) = built;

  // Condition 2, every argument typed at its position.
  final ModedTerm moded;
  final WellTypedResult typed;
  try {
    moded = producedTerm(call, openDecl, typeEnv: openEnv);
    typed = _checkModedTermPerArg(moded, openDecl, openDfa, open: openNames);
  } on ArityMismatchError {
    return null; // the arity check's to report
  } on UnknownTypeError {
    return null;
  } on StateError {
    return null;
  }
  if (!typed.isWellTyped) {
    // The first argument a path of which is consistent under no map.
    if (moded is ModedCompound) {
      for (var i = 0; i < openDecl.arity && i < moded.args.length; i++) {
        final Automaton automaton;
        try {
          automaton = openDfa.getAutomaton(getFullTypeName(openDecl.argTypes[i]));
        } on StateError {
          continue;
        }
        // The first path, in the order of [paths], that is inconsistent.
        PathCheckResult? first;
        forEachCheckedPath(moded.args[i], automaton, openDfa, open: openNames,
            (_, r, _) {
          if (first == null && !r.isConsistent) first = r;
        });
        if (first != null) {
          return 'argument ${i + 1}, ${call.args[i]}, has no well-typing at '
              'any expansion of ${template.argTypes[i]}: ${first!.reason}';
        }
      }
    }
    return typed.errors.first.message;
  }

  // Condition 3, each typed occurrence against its pairs in the clause, in
  // the order the arguments stand.
  final asked = <String>{};
  for (var i = 0; i < template.arity && i < call.args.length; i++) {
    final arg = call.args[i];
    for (final key in _termVarKeys(arg)) {
      if (!asked.add(key)) continue;
      final own = typed.variableTypes[key];
      if (own == null || openNames.contains(own.typeState.baseName)) continue;
      final atCall = openDfa.states[own.typeState.baseName];
      if (atCall == null) continue;
      final reader = key.endsWith('?');
      final name = reader ? key.substring(0, key.length - 1) : key;
      for (final (partner, inHead) in partnersOf(name, reader)) {
        final other = openDfa.states[partner.typeState.baseName];
        if (other == null) continue;
        // 3(b): a consumed head occurrence within the call's, the call's
        // within a produced one.  3(a): the writer's within the reader's.
        final otherWithin = inHead ? partner.typeState.isDual : reader;
        final (sub, sup) = otherWithin ? (other, atCall) : (atCall, other);
        if (isSubtype(sub, sup, openDfa, open: openNames)) continue;
        final shown = template.argTypes[i];
        final at = arg is ast.VarTerm
            ? 'argument ${i + 1}, $arg,'
            : 'argument ${i + 1}, $arg, at $key';
        return otherWithin
            ? '$at holds ${other.name}, which no expansion of $shown accepts'
            : '$at is to hold ${other.name}, and no expansion of $shown is '
                'within it';
      }
    }
  }
  return null;
}


// =============================================================================
// The instantiation of a call, read over the whole clause
// =============================================================================
//
// TGLP appendix-implementation-notes.tex, "The instantiation of a call"
// (cc4a891):
//
//   "Definition~\ref{def:instantiation} asks that an instantiation exist and
//    orders nothing; the checker reads the sites of a call over the whole
//    clause, the body goals in no order, and a posted goal, checked as a body
//    (Section~\ref{sec:runtime-boundary}), the same way.  For each parameter
//    it tries the types the sites supply and the types the callee's clauses
//    fix for it---a head occurrence of the parameter paired by condition~3
//    with a body occurrence of a concrete type---and takes one under which the
//    clause and the callee's clauses are well-typed with subtyping; where
//    types are supplied or fixed and none serves, the bindings conflict and
//    the call is refused.  A parameter for which no type is supplied or fixed
//    is left open where the callee is parametrically well-typed
//    (Section~\ref{sec:abstract-parameters}), the call checked with it open
//    and every argument typed at its position; otherwise the call is
//    refused."
//
// A SITE of a call is an occurrence of a variable in it at a position a
// parameter of the callee reaches.  The type it SUPPLIES for a parameter is the
// type its partner in the clause --- the other occurrence condition 3 of
// Definition "Well-Typed Clause with Subtyping" pairs it with --- has at the
// parameter's position: the head's occurrence of the same key under 3(b) (the
// type a guard narrowed it to, where one did), or a body occurrence of the
// other polarity under 3(a), whose dual stands at the call's polarity.  A
// variable inside a term that stands at a parameter itself is a site whose
// type the binding decides, and supplies nothing: it names no type.  A site is
// WELL-TYPED WITH SUBTYPING under a binding when its pair satisfies that
// condition 3.

/// The checker's reading of one call to a parameterised procedure in a clause
/// ([_instantiateCalls]).
class _CallPlan {
  /// The call itself, the inner goal of a spawn or a remote goal, and the
  /// callee's template, for the diagnostics.
  final ast.Goal goal;
  final ProcDecl template;

  /// The declaration the call is checked by: the expansion under the
  /// instantiation found, or --- where types are supplied or fixed for every
  /// parameter and none of the bindings they give serves --- the expansion
  /// under the binding leaving the fewest sites ill-typed, at which the clause
  /// check names the sites it does not fit.  Null where some parameter has no
  /// type supplied or fixed for it.
  final ProcDecl? decl;

  /// Whether [decl] binds a parameter to an input type
  /// ([CollectedInstantiation.bindsInputType]).
  final bool bindsInputType;

  /// Where types were supplied or fixed for every parameter and none of the
  /// bindings serves: why the nearest, [decl], does not.  The bindings
  /// conflict and the call is refused ([ConflictingBindingsError]).  Null
  /// otherwise.
  final String? conflict;

  /// The types tried for each parameter: those the sites of the call supply,
  /// then those the callee's clauses fix for it ([_addCalleeFixed]).
  final Map<String, List<String>> tried;

  /// Whether the callee's clauses were read: they are where they are the
  /// unit's own.
  final bool calleeRead;

  /// The parameters for which no type is supplied by a site of the call or
  /// fixed by the callee's clauses, where [decl] is null; empty where types
  /// were tried and none gives a declaration this scope can build.
  final List<String> unsupplied;

  /// Where no binding tried serves and no map of the parameters can make the
  /// call well-typed either: the argument no expansion admits
  /// ([_noInstantiationReason]), by which the call is refused; [decl] is then
  /// null.
  final String? refutation;

  /// Where some parameter has no type supplied or fixed for it and the callee
  /// is not parametrically well-typed: the call is refused
  /// ([UninstantiatedCallError]); [decl] is then null.
  final bool refused;

  const _CallPlan(this.goal, this.template, this.decl, this.bindsInputType,
      {this.conflict,
      this.tried = const {},
      this.calleeRead = false,
      this.unsupplied = const [],
      this.refutation,
      this.refused = false});
}

/// Error: a call to a parameterised procedure for which no instantiation is
/// found, and whose callee is not parametrically well-typed.
///
/// TGLP appendix-implementation-notes.tex, "The instantiation of a call" (TGLP
/// cc4a891): "For each parameter it tries the types the sites supply and the
/// types the callee's clauses fix for it ... A parameter for which no type is
/// supplied or fixed is left open where the callee is parametrically
/// well-typed ...; otherwise the call is refused."
class UninstantiatedCallError extends WellTypedError {
  final ast.Goal call;
  final ProcDecl callee;
  final List<String> unsupplied;

  UninstantiatedCallError(this.call, this.callee, this.unsupplied);

  @override
  String get message {
    final what = unsupplied.isEmpty
        ? 'no type tried gives a declaration this scope can build'
        : 'no site of the call supplies a type for ${unsupplied.join(', ')} '
            'and the clauses of ${callee.key} fix none';
    return 'No instantiation of ${callee.key} is found for the call $call: '
        '$what; ${callee.key} is not parametrically well-typed, so the call '
        'is refused (TGLP appendix-implementation-notes.tex, "The '
        'instantiation of a call"; parameterized-types.tex, Definition '
        '"Instantiation")';
  }

  @override
  String toString() => message;
}

/// Error: types were supplied or fixed for every parameter of a call and none
/// of the bindings they give serves.
///
/// TGLP appendix-implementation-notes.tex, "The instantiation of a call"
/// (cc4a891): the checker "takes one under which the clause and the callee's
/// clauses are well-typed with subtyping; where types are supplied or fixed
/// and none serves, the bindings conflict and the call is refused."
class ConflictingBindingsError extends WellTypedError {
  final ast.Goal call;
  final ProcDecl callee;
  final Map<String, List<String>> tried;
  final String reason;

  /// Whether the callee's clauses were read for the types they fix: they are
  /// where they are the unit's own.
  final bool calleeRead;

  ConflictingBindingsError(this.call, this.callee, this.tried, this.reason,
      {this.calleeRead = true});

  @override
  String get message {
    // A parameter with no type tried is left open, as [reason] says.
    final shown = [
      for (final e in tried.entries)
        if (e.value.isNotEmpty) '${e.key}: ${e.value.join(', ')}'
    ].join('; ');
    final whence = calleeRead
        ? 'the types the sites supply and the clauses of ${callee.key} fix'
        : 'the types the sites supply';
    return 'The bindings tried for the call $call conflict: $whence ($shown) '
        'give no binding under which the clause and the callee\'s clauses are '
        'well-typed with subtyping --- $reason --- so the call is refused '
        '(TGLP appendix-implementation-notes.tex, "The instantiation of a '
        'call"; parameterized-types.tex, Definition "Instantiation")';
  }

  @override
  String toString() => message;
}

/// A call to a parameterised procedure: the goal itself --- the inner goal of
/// a spawn or a remote goal --- the callee's template, and whether the call is
/// a remote goal, whose callee's clauses are another module's.
class _ParamCall {
  final ast.Goal goal;
  final ProcDecl template;
  final bool remote;
  _ParamCall(this.goal, this.template, this.remote);
}

/// [atom] as a call to a parameterised procedure the clause is to instantiate,
/// or null: not a call to one, or a recursive call, which is checked at the
/// enclosing instantiation ([activeInstantiations]) and induces none.
_ParamCall? _parametricCall(ast.Goal atom, TypeEnvironment env,
    Map<String, ProcDecl> activeInstantiations) {
  var goal = atom;
  while (goal is ast.SpawnGoal) {
    goal = goal.innerGoal;
  }
  if (goal is ast.RemoteGoal) {
    final parts = <String>[];
    ast.Goal inner = goal;
    while (inner is ast.RemoteGoal) {
      parts.add(inner.staticModuleName);
      inner = inner.goal;
    }
    final template = env.paramProcDecls[
        '${parts.join('#')}#${inner.functor}/${inner.arity}'];
    if (template == null || template.arity != inner.arity) return null;
    return _ParamCall(inner, template, true);
  }
  if (isBuiltinGoal(goal.functor)) return null;
  final decl = env.getProcedure(goal.functor, goal.arity);
  if (decl == null) return null;
  final template = env.paramProcDecls[decl.key];
  if (template == null ||
      template.arity != goal.arity ||
      activeInstantiations.containsKey(decl.key)) {
    return null;
  }
  return _ParamCall(goal, template, false);
}

/// A parameterised declaration with each parameter an abstract type standing
/// for it ([_paramProbePrefix]), in a DFA holding those types and the template
/// instantiations they name: the automaton a call's sites are read in.
class _Probe {
  final ProcDecl decl;
  final ProgramDFA dfa;

  /// The abstract type standing for each parameter, to the parameter.
  final Map<String, String> paramOf;

  /// The type definitions [dfa] is built from.
  final Map<String, TypeDef> types;

  _Probe(this.decl, this.dfa, this.paramOf, this.types);

  final Map<String, Set<(String, bool)>> _inlined = {};

  /// The parameters the type of [state] inlines as bare alternatives
  /// (`Opt(X) ::= none ; X`), each with the mode it is viewed at there (true:
  /// consumed): a parameter that is no state of its own there, but adds its
  /// instance's transitions to [state].  Found by the expansion the check of
  /// an import binds such a parameter by ([bareInlinedParameters]).
  Set<(String, bool)> inlinedAt(DFAState state) =>
      _inlined[state.name] ??= {
        for (final (abstract, dual) in bareInlinedParameters(
            types, paramOf.keys.toSet(), state.baseName,
            dual: state.isDual))
          (paramOf[abstract]!, dual)
      };
}

/// The probes built in an environment, by template: a probe names only the
/// template's own types, which an environment's growth does not change.
final Expando<Map<String, _Probe?>> _probes = Expando('callProbes');

_Probe? _probeOf(ProcDecl template, TypeEnvironment env) {
  final cache = _probes[env] ??= <String, _Probe?>{};
  final key = '${template.modulePath}|${template.name}/${template.arity}|'
      '${template.typeParams.join(',')}|${template.argTypes.join(',')}';
  if (cache.containsKey(key)) return cache[key];
  final probeOf = {
    for (final tp in template.typeParams) tp: '$_paramProbePrefix$tp'
  };
  final paramOf = {for (final e in probeOf.entries) e.value: e.key};
  final decl = ProcDecl(
    template.name,
    [for (final t in template.argTypes) _substituteTypeParams(t, probeOf)],
    template.line,
    template.column,
    exported: template.exported,
    imported: template.imported,
    modulePath: template.modulePath,
  );
  final probeTypes = <String, TypeDef>{
    for (final n in paramOf.keys) n: TypeDef(n, const [], 0, 0)
  };
  final needed = <String>{};
  for (final t in decl.argTypes) {
    final n = baseTypeName(t);
    if (n.contains('<') && !env.types.containsKey(n)) needed.add(n);
  }
  _Probe? probe;
  try {
    if (needed.isNotEmpty) {
      probeTypes.addAll(materializeInstantiations(
          needed, env.typeTemplates, {...env.types.keys, ...paramOf.keys}));
    }
    final types = {...env.types, ...probeTypes};
    probe = _Probe(
        decl,
        buildProgramDFA(TypeEnvironment(
          types,
          env.procedures,
          paramProcDecls: env.paramProcDecls,
          typeTemplates: env.typeTemplates,
          typeOrigins: env.typeOrigins,
          base: env,
        )),
        paramOf,
        types);
  } on UnknownTypeError {
    probe = null; // a type the declaration names is not in scope
  }
  cache[key] = probe;
  return probe;
}

/// Whether some parameter of [probe] is reached from [state], as a state of
/// its own or inlined as a bare alternative ([_Probe.inlinedAt]).
bool _reachesParam(DFAState state, _Probe probe) {
  final seen = <String>{};
  bool walk(DFAState s) {
    if (probe.paramOf.containsKey(s.baseName)) return true;
    if (!seen.add(s.name)) return false;
    if (probe.inlinedAt(s).isNotEmpty) return true;
    final automaton = probe.dfa.automata[s.name];
    if (automaton == null) return false;
    for (final e in automaton.transitions.entries) {
      if (e.key.$1 == s && walk(e.value)) return true;
    }
    return false;
  }

  return walk(state);
}

/// The variable keys of [term]: `X` for a writer, `X?` for a reader.
///
/// A list is walked along its spine in a loop and its elements by recursive
/// calls, in the order the recursion took them, so the depth used is the
/// nesting of the term's elements and not the length of a list (TGLP
/// well-typing.tex, Definition "Well-Typed Clause", puts no bound on a term's
/// size).
Iterable<String> _termVarKeys(ast.Term term) sync* {
  ast.Term? t = term;
  while (t is ast.ListTerm) {
    if (t.head != null) yield* _termVarKeys(t.head!);
    t = t.tail;
  }
  if (t is ast.VarTerm) {
    yield '${t.name}${t.isReader ? '?' : ''}';
  } else if (t is ast.StructTerm) {
    for (final a in t.args) {
      yield* _termVarKeys(a);
    }
  }
}

/// The sites of [goal], in the order they stand in it: each variable
/// occurrence at a position a parameter reaches, by its key, with the probe
/// state of that position --- null for a variable inside a term that stands at
/// a parameter itself, which supplies nothing.
///
/// A list is walked along its spine in a loop and its elements by recursive
/// calls ([_termVarKeys]).
Map<String, DFAState?> _sitesOf(ast.Goal goal, _Probe probe) {
  final out = <String, DFAState?>{};
  void walk(ast.Term term, DFAState state) {
    while (true) {
      if (!_reachesParam(state, probe)) return;
      if (term is ast.VarTerm) {
        out.putIfAbsent('${term.name}${term.isReader ? '?' : ''}', () => state);
        return;
      }
      if (probe.paramOf.containsKey(state.baseName)) {
        for (final k in _termVarKeys(term)) {
          out.putIfAbsent(k, () => null);
        }
        return;
      }
      final automaton = probe.dfa.automata[state.name];
      if (automaton == null) return;
      // A term the type's own transitions do not take, where the type inlines
      // a parameter as a bare alternative, stands within that parameter's
      // instance: its variables supply nothing, as at the parameter itself.
      if (probe.inlinedAt(state).isNotEmpty &&
          !_takenByOwnTransitions(term, automaton, state)) {
        for (final k in _termVarKeys(term)) {
          out.putIfAbsent(k, () => null);
        }
        return;
      }
      if (term is ast.StructTerm) {
        for (var i = 0; i < term.args.length; i++) {
          final next = automaton.transitionIgnoringMode(
              state, term.functor, term.args.length, i + 1);
          if (next != null) walk(term.args[i], next);
        }
      } else if (term is ast.ListTerm && !term.isNil) {
        final h = automaton.transitionIgnoringMode(state, '[|]', 2, 1);
        final t = automaton.transitionIgnoringMode(state, '[|]', 2, 2);
        if (h != null && term.head != null) walk(term.head!, h);
        if (t != null && term.tail != null) {
          // The rest of the list, a step further along its spine.
          term = term.tail!;
          state = t;
          continue;
        }
      }
      return;
    }
  }

  for (var i = 0; i < probe.decl.arity && i < goal.args.length; i++) {
    final start = probe.dfa.states[getFullTypeName(probe.decl.argTypes[i])];
    if (start != null) walk(goal.args[i], start);
  }
  return out;
}

/// Whether [term], not a variable, starts with a transition of [state]'s own
/// in [automaton].
bool _takenByOwnTransitions(ast.Term term, Automaton automaton, DFAState state) {
  if (term is ast.StructTerm) {
    return automaton.transitionIgnoringMode(
            state, term.functor, term.args.length, 1) !=
        null;
  }
  if (term is ast.ListTerm && !term.isNil) {
    return automaton.transitionIgnoringMode(state, '[|]', 2, 1) != null;
  }
  return false;
}

/// The types the partner type [actual] supplies for the parameters of [probe]
/// at a site whose probe state is [state]: walking the two automata together,
/// label by label, [actual] in the clause's [dfa], each parameter reached is
/// given the type [actual] has there, as an input type where the two stand at
/// opposite polarities.  The wildcard names no type of the program, and is not
/// supplied: binding a parameter to it is the unsound reading
/// (parameterized-types.tex, sec:programs-and-modules).
///
/// A parameter the type of [state] inlines as a bare alternative
/// ([_Probe.inlinedAt]) is no state of its own: it is given [actual], the
/// partner's type at the place it is inlined, as the check of an import binds
/// it (TGLP appendix-implementation-notes.tex, "The instantiation of a call":
/// "A parameter that occurs only as a bare alternative of a type is bound as
/// the check of an import binds it"; "An import against its export": "bound
/// to the transitions the import's states share at every place it is
/// inlined").  Each place a site reaches supplies its own, and the binding
/// that serves is taken among them ([_instantiateCalls]).
void _supplied(DFAState state, DFAState actual, _Probe probe, ProgramDFA dfa,
    void Function(String param, String type) emit,
    [Set<String>? seen]) {
  final visited = seen ?? <String>{};
  if (!visited.add('${state.name}|${actual.name}')) return;
  // Nor is a type built from a parameter's abstract type, which no type of
  // the program is: `Opt<$param_X>`, the type of a callee's own head
  // occurrence where [_calleeFixedTypes] reads its clauses.
  final suppliesNothing = actual.isWildcard ||
      actual.isAnonymousFinal ||
      probe.paramOf.containsKey(actual.baseName) ||
      actual.baseName.contains(_paramProbePrefix) ||
      actual.baseName.contains(_openParamPrefix);
  final param = probe.paramOf[state.baseName];
  if (param != null) {
    if (suppliesNothing) return;
    emit(param,
        state.isDual != actual.isDual ? '${actual.baseName}?' : actual.baseName);
    return;
  }
  if (!_reachesParam(state, probe)) return;
  if (!suppliesNothing) {
    for (final (inlined, dual) in probe.inlinedAt(state)) {
      emit(inlined,
          dual != actual.isDual ? '${actual.baseName}?' : actual.baseName);
    }
  }
  final declared = probe.dfa.automata[state.name];
  final given = dfa.automata[actual.name];
  if (declared == null || given == null) return;
  for (final e in declared.transitions.entries) {
    final (from, label) = e.key;
    if (from != state) continue;
    final next = given.transition(actual, label);
    if (next != null) _supplied(e.value, next, probe, dfa, emit, visited);
  }
}

/// Every binding of [params] to the types [supply] holds for each, in order:
/// the first parameter's first type first.
Iterable<Map<String, String>> _bindingsOf(
    List<String> params, Map<String, List<String>> supply) sync* {
  if (params.isEmpty) {
    yield const {};
    return;
  }
  final rest = params.sublist(1);
  for (final type in supply[params.first]!) {
    for (final more in _bindingsOf(rest, supply)) {
      yield {params.first: type, ...more};
    }
  }
}

/// How a site's partner stands to it: the head's occurrence of the same key
/// (condition 3(b)), the head's occurrence of the other key, or a body
/// occurrence of the other key (condition 3(a)).
enum _Partner { headSame, headOther, body }

String _otherKey(String key) =>
    key.endsWith('?') ? key.substring(0, key.length - 1) : '$key?';

/// Whether the pair of the call's occurrence [key], typed [own], with
/// [partner] satisfies condition 3 of Definition "Well-Typed Clause with
/// Subtyping", as the clause check asks it ([_checkHeadBodyPair],
/// [_checkClauseDuality], [_bodyBodyPairError]).
bool _pairHolds(String key, VariableTypeInfo own, VariableTypeInfo partner,
    _Partner kind, ProgramDFA dfa) {
  try {
    switch (kind) {
      case _Partner.headSame:
        return _checkHeadBodyPair(key, partner, const {}, own, 'body', dfa)
            .isEmpty;
      case _Partner.headOther:
        final other = _otherKey(key);
        return _checkClauseDuality(
                {key: own, other: partner}, {key: 'body', other: 'head'}, dfa)
            .isEmpty;
      case _Partner.body:
        final base = key.endsWith('?') ? key.substring(0, key.length - 1) : key;
        final error = key.endsWith('?')
            ? _bodyBodyPairError(base, partner, own, 'body', 'body', dfa)
            : _bodyBodyPairError(base, own, partner, 'body', 'body', dfa);
        return error == null;
    }
  } on StateError {
    return false;
  }
}

/// A binding of a call's parameters, with what it gives the call: the
/// binding itself, the declaration it produces, the call's variable types by
/// that declaration, how many of its sites are not well-typed with subtyping
/// and the first of them, whether the call's goal is well-typed (condition 2)
/// and the first error where it is not, and, once asked, whether the callee's
/// clauses are ([_instantiateCalls]).
class _Binding {
  final Map<String, String> binding;
  final ProcDecl decl;
  final TypeEnvironment checkEnv;
  final bool bindsInputType;
  final Map<String, VariableTypeInfo> types;
  final int failingSites;
  final String? firstFailingSite;
  final bool goalHolds;
  final String? goalError;
  _Binding(this.binding, this.decl, this.checkEnv, this.bindsInputType,
      this.types, this.failingSites, this.firstFailingSite, this.goalHolds,
      this.goalError);

  bool get sitesHold => failingSites == 0;

  /// Why this binding does not serve, for [ConflictingBindingsError].
  String get reason {
    final under = [
      for (final e in binding.entries) '${e.key} = ${e.value}'
    ].join(', ');
    if (failingSites > 0) {
      return 'under $under the occurrence $firstFailingSite is not '
          'well-typed with subtyping with its pair in the clause';
    }
    if (!goalHolds) return 'under $under the call is not well-typed: $goalError';
    return 'under $under the clauses of ${decl.key} are not well-typed by '
        '${decl.name}(${decl.argTypes.map(getFullTypeName).join(', ')}) or do '
        'not accept its every input path';
  }
}

/// What one round of [_instantiateCalls] reads for a call: the binding taken
/// (the clause and the callee's clauses well-typed under it), the binding
/// under which the fewest sites are not --- the first such in the order the
/// types are tried ---, whether every site's partner is typed, the
/// parameters for which no type is supplied or fixed, and the types tried.
class _Reading {
  final _Binding? taken;
  final _Binding? nearest;
  final bool complete;
  final List<String> unsupplied;
  final Map<String, List<String>> tried;

  /// The bindings that serve, in the order tried: the first alone, [taken],
  /// unless every one was asked for (the search of [_instantiateCalls]).
  final List<_Binding> serving;
  _Reading(this.taken, this.nearest, this.complete, this.unsupplied,
      this.tried, {this.serving = const []});
}

/// The instantiation of each call to a parameterised procedure in [clause],
/// read over the whole clause, by body-atom index (TGLP
/// appendix-implementation-notes.tex, "The instantiation of a call", cc4a891).
/// A posted goal is read the same way, as a body with no head ([checkGoal],
/// [procDecl] null): "the checker reads the sites of a call over the whole
/// clause, the body goals in no order, and a posted goal, checked as a body
/// (Section~\ref{sec:runtime-boundary}), the same way."
///
/// The occurrences the rest of the clause types are read first, as the clause
/// check types them: the moded head, a guard's narrowing of a head occurrence,
/// and every body goal that is not such a call.  Then in rounds, each call
/// read against the same occurrences, so that no goal's place in the body
/// decides anything.  For each parameter the types tried are those the sites
/// of the call supply and those the callee's clauses fix for it
/// ([_addCalleeFixed]), and the binding taken is the first, in the order the
/// types are tried, under which the clause and the callee's clauses are
/// well-typed with subtyping: every site well-typed with its pair, the call's
/// goal well-typed (condition 2), and --- where the callee's clauses are this
/// unit's --- the callee's clauses well-typed by the declaration the binding
/// produces and accepting its every input path ([CalleeClauses.verify],
/// Definition "Instantiation").  A call whose every site's partner is typed
/// and which a binding serves takes it first; failing any, a call some of
/// whose sites' partners are still untyped --- they stand in another such call
/// --- takes one serving its typed sites.  The variable types the binding
/// gives the call are then typed occurrences for the rounds after.
///
/// Where types are supplied or fixed for every parameter and none of the
/// bindings serves, the bindings conflict and the call is refused: by the
/// argument no expansion admits, where no map of the parameters can make the
/// call well-typed ([_noInstantiationReason]); else at the binding leaving the
/// fewest sites ill-typed (the first such, in the order the types are tried),
/// which the clause check checks the call by, naming the sites it does not
/// fit, and [ConflictingBindingsError] names why it does not serve.  A call
/// some parameter of which has no type supplied or fixed for it gets no
/// declaration, and [checkClause] refuses it unless its callee is
/// parametrically well-typed.
///
/// The `:=` goals are read in the same reading, since the type of a `:=` goal's
/// writer is decided by the whole clause: "A goal X := E is checked with the
/// type of X taken as Integer where E is an integer expression --- an integer
/// literal, a reader of type Integer, ... --- and as Number otherwise" (TGLP
/// typed-glp.tex, "Type checking of :=", dbb09f4 as 2e39edb restates it), and a
/// reader's type is that of the variable's other occurrences, wherever they
/// stand, a call's among them once its binding is taken.  So each `:=` goal is
/// typed, before the first round and again after each, by the occurrences typed
/// so far ([_integerAssignments]): its writer an `Integer` where its expression
/// is an integer expression, and the occurrences it gives are read by the
/// rounds as any goal's are.  The decision only grows, a reader typed
/// `Integer` staying so, and the `:=` goals decided `Integer` at the end are
/// the reading's [_ClauseReading.integerAssignments], which [checkClause] and
/// [checkGoal] check them by.  Until 2026-10-02 the `:=` goals were skipped,
/// and a writer the rule types `Integer` was read by no call's planning.
_ClauseReading _instantiateCalls(
  TypedClause clause,
  ProcDecl? procDecl,
  ProgramDFA dfa,
  TypeEnvironment env, {
  Map<String, ProcDecl> activeInstantiations = const {},
  CalleeClauses? callee,
  bool Function(String procKey)? isParametric,
}) {
  return _CallInstantiation(clause, procDecl, dfa, env,
          activeInstantiations: activeInstantiations,
          callee: callee,
          isParametric: isParametric)
      .run();
}

/// The reading of a clause's calls ([_instantiateCalls]): the clause and
/// its scope, the state of the reading over the rounds, and each closure of
/// the reading a method.
class _CallInstantiation {
  final TypedClause clause;
  final ProcDecl? procDecl;
  final ProgramDFA dfa;
  final TypeEnvironment env;
  final Map<String, ProcDecl> activeInstantiations;
  final CalleeClauses? callee;
  final bool Function(String procKey)? isParametric;

  /// The calls to parameterised procedures, and the `:=` goals, by body-atom
  /// index.
  final calls = <int, _ParamCall>{};
  final assignments = <int>[];

  // The occurrences the rest of the clause types.  A body occurrence of a key
  // the head carries is the head's pair (3(b)), and a guard's narrows the
  // head's (TGLP typed-glp.tex, "Type checking of guards"), as in
  // [checkClause]; every other body occurrence is kept with its atom.  A
  // posted goal is a body and has no head: [procDecl] is then null.
  late final Map<String, VariableTypeInfo> head;
  final narrowed = <String, VariableTypeInfo>{};
  var body = <String, List<(VariableTypeInfo, int)>>{};

  // The `:=` goals, typed by the occurrences typed so far, and typed again
  // where a later reading decides one's writer an `Integer` or a `Real`: its
  // earlier occurrences are dropped first, so that each body occurrence is
  // read once.
  var assignmentTypes = <int, AssignmentType>{};
  var assignmentTyped = <int>{};

  /// The probe, the sites and the variable keys of each call ([_probeOf],
  /// [_sitesOf], [_termVarKeys]).
  late final Map<int, _Probe?> probes;
  late final Map<int, Map<String, DFAState?>> sites;
  late final Map<int, Set<String>> keys;

  // The occurrences typed before the rounds, restored before each run.
  late final Map<String, List<(VariableTypeInfo, int)>> bodyBefore;
  late final Map<int, AssignmentType> assignmentsBefore;
  late final Set<int> typedBefore;

  _CallInstantiation(this.clause, this.procDecl, this.dfa, this.env,
      {this.activeInstantiations = const {},
      this.callee,
      this.isParametric});

  /// The reading: the occurrences the rest of the clause types first, then
  /// the rounds ([rounds]).
  _ClauseReading run() {
    final procDecl = this.procDecl;
    final isParametric = this.isParametric;
    for (var i = 0; i < clause.bodyAtoms.length; i++) {
      final call =
          _parametricCall(clause.bodyAtoms[i], env, activeInstantiations);
      if (call != null) calls[i] = call;
      if (_isAssignment(_unspawned(clause.bodyAtoms[i])) ||
          _isUniv(_unspawned(clause.bodyAtoms[i]))) {
        assignments.add(i);
      }
    }
    if (calls.isEmpty && assignments.isEmpty) {
      return const _ClauseReading({}, {});
    }

    head = procDecl == null
        ? <String, VariableTypeInfo>{}
        : _checkHeadWithTerm(clause, procDecl, dfa, env).$1.variableTypes;

    // A goal that run/3 activates is read by its declaration and not by the
    // `_?` of run/3's first argument ([_opaqueActivations], [checkClause]):
    // the occurrences of its variables are left out of this reading, as they
    // were while a variable below a wildcard was given no type.
    final activations = _opaqueActivations(clause, dfa, env);
    for (var i = 0; i < clause.bodyAtoms.length; i++) {
      if (calls.containsKey(i) || assignments.contains(i)) continue;
      final (result, _) = _checkBodyAtomWithTerm(clause.bodyAtoms[i], i, dfa, env,
          activeInstantiations: activeInstantiations);
      final activation = activations[i];
      if (activation == null) {
        take(i, result.variableTypes);
        continue;
      }
      final activated =
          _activatedKeys(activation, _checkActivatedGoal(activation, dfa));
      take(i, {
        for (final e in result.variableTypes.entries)
          if (!activated.contains(e.key)) e.key: e.value
      });
    }

    typeAssignments();
    if (calls.isEmpty) return _ClauseReading(const {}, assignmentTypes);

    probes = <int, _Probe?>{
      for (final e in calls.entries) e.key: _probeOf(e.value.template, env)
    };
    sites = <int, Map<String, DFAState?>>{
      for (final e in calls.entries)
        e.key: probes[e.key] == null
            ? const <String, DFAState?>{}
            : _sitesOf(e.value.goal, probes[e.key]!)
    };
    keys = <int, Set<String>>{
      for (final e in calls.entries)
        e.key: {for (final a in e.value.goal.args) ..._termVarKeys(a)}
    };

    bodyBefore = {
      for (final e in body.entries) e.key: [...e.value]
    };
    assignmentsBefore = {...assignmentTypes};
    typedBefore = {...assignmentTyped};

    var outcome = rounds(null);
    if (!outcome.served) {
      var found = false;
      var choices = <int>[];
      // A bound on the runs searched; a clause's calls are few.
      for (var budget = 0; budget < 256; budget++) {
        restore();
        final s = rounds(choices);
        if (s.served) {
          outcome = s;
          found = true;
          break;
        }
        final full = [
          for (var k = 0; k < s.options.length; k++)
            k < choices.length ? choices[k] : 0
        ];
        var k = full.length - 1;
        while (k >= 0 && full[k] + 1 >= s.options[k]) {
          k--;
        }
        if (k < 0) break;
        choices = [...full.sublist(0, k), full[k] + 1];
      }
      if (!found) {
        // No choice serves: the first run's reading, and its refusals, stand.
        restore();
        outcome = rounds(null);
      }
    }
    final plans = outcome.plans;
    final pending = outcome.pending;
    final last = outcome.last;
    // The calls some parameter of which has no type supplied or fixed for it,
    // read against every occurrence the rounds typed: "A parameter for which no
    // type is supplied or fixed is left open where the callee is parametrically
    // well-typed (Section sec:abstract-parameters), the call checked with it
    // open ...; otherwise the call is refused" (cc4a891).  The other parameters
    // take the types tried for them, the first binding under which the call,
    // checked with the rest open, is well-typed; none serving, the bindings
    // conflict and the call is refused.  A remote goal's callee is another
    // module's: the linked program, where the call is local, decides it.
    for (final i in pending) {
      final call = calls[i]!;
      final params = call.template.typeParams;
      final tried = last[i]?.tried ?? {for (final tp in params) tp: <String>[]};
      final open = [
        for (final tp in params)
          if (tried[tp]?.isEmpty ?? true) tp
      ];
      if (isParametric != null && !isParametric(call.template.key)) {
        plans[i] = _CallPlan(call.goal, call.template, null, false,
            unsupplied: open, tried: tried, refused: true);
        continue;
      }
      if (call.remote) {
        plans[i] = _CallPlan(call.goal, call.template, null, false,
            unsupplied: open, tried: tried);
        continue;
      }
      final boundParams = [
        for (final tp in params)
          if (!open.contains(tp)) tp
      ];
      Map<String, String>? openUnder;
      String? firstReason;
      for (final binding in _bindingsOf(boundParams, tried)) {
        final reason = _noInstantiationReason(
            call.goal, call.template, openPartnersOf(i), env,
            bound: binding);
        if (reason == null) {
          openUnder = binding;
          break;
        }
        final under = [
          for (final e in binding.entries) '${e.key} = ${e.value}'
        ].join(', ');
        firstReason ??= binding.isEmpty
            ? reason
            : 'under $under with ${open.join(', ')} open, $reason';
      }
      if (openUnder != null) {
        plans[i] = _CallPlan(call.goal, call.template, null, false,
            unsupplied: open, tried: tried);
      } else if (boundParams.isEmpty) {
        plans[i] = _CallPlan(call.goal, call.template, null, false,
            unsupplied: open, tried: tried, refutation: firstReason);
      } else {
        plans[i] = _CallPlan(call.goal, call.template, null, false,
            unsupplied: open,
            tried: tried,
            conflict: firstReason,
            calleeRead: definingOf(call) != null);
      }
    }
    return _ClauseReading(plans, assignmentTypes);
  }

  void take(int i, Map<String, VariableTypeInfo> types) {
    for (final e in types.entries) {
      if (!head.containsKey(e.key)) {
        body.putIfAbsent(e.key, () => []).add((e.value, i));
      } else if (i < clause.guardAtoms.length) {
        final have = narrowed[e.key] ?? head[e.key]!;
        final met = meetOfTypes(have.typeState, e.value.typeState, dfa, env);
        if (met != null) {
          narrowed[e.key] = VariableTypeInfo(
              typeState: met, mode: have.mode, isReader: have.isReader);
        }
      }
    }
  }

  void typeAssignments() {
    final decided = _assignmentTypes(clause.bodyAtoms, assignments, [
      for (final e in head.entries) (e.key, e.value),
      for (final e in narrowed.entries) (e.key, e.value),
      for (final e in body.entries)
        for (final (info, _) in e.value) (e.key, info),
    ], dfa, _univStates(clause.bodyAtoms, assignments, dfa, env));
    for (final i in assignments) {
      final type = decided[i];
      if (assignmentTyped.contains(i) && type == assignmentTypes[i]) continue;
      if (type != null) assignmentTypes[i] = type;
      for (final occurrences in body.values) {
        occurrences.removeWhere((o) => o.$2 == i);
      }
      final (result, _) = _checkBodyAtomWithTerm(clause.bodyAtoms[i], i, dfa,
          env,
          activeInstantiations: activeInstantiations,
          assignmentType: type);
      take(i, result.variableTypes);
      assignmentTyped.add(i);
    }
  }

  // The partners of the call at [i]'s occurrence [key], typed.
  List<(VariableTypeInfo, _Partner)> partnersOf(int i, String key) {
    final own = head[key];
    if (own != null) return [(narrowed[key] ?? own, _Partner.headSame)];
    final other = _otherKey(key);
    return [
      if (head[other] != null) (head[other]!, _Partner.headOther),
      for (final (info, j) in body[other] ?? const <(VariableTypeInfo, int)>[])
        if (j != i) (info, _Partner.body),
    ];
  }

  // The callee's defining clauses, where they are this unit's: a remote
  // goal's are another module's, and the linked program, where the call is
  // local, asks them.
  List<ast.Clause>? definingOf(_ParamCall call) {
    final callee = this.callee;
    if (call.remote || callee == null) return null;
    final defining = callee.of(call.template.key);
    return (defining == null || defining.isEmpty) ? null : defining;
  }

  _Binding? bind(_ParamCall call, int i, Map<String, String> binding) {
    final decl = _concreteDecl(call.template, binding, const {});
    bool built() => decl.argTypes
        .every((t) => dfa.automata.containsKey(baseTypeName(t)));
    final checkEnv = _buildDeclTypes(decl, dfa, env);
    if (!built()) return null;
    final WellTypedResult result;
    try {
      result = _checkModedTermPerArg(
          producedTerm(call.goal, decl, typeEnv: checkEnv), decl, dfa);
    } on ArityMismatchError {
      return null;
    } on UnknownTypeError {
      return null;
    } on StateError {
      return null;
    }
    var failing = 0;
    String? firstFailing;
    for (final key in sites[i]!.keys) {
      final own = result.variableTypes[key];
      if (own == null) continue; // untyped by this binding: the goal's to say
      for (final (partner, kind) in partnersOf(i, key)) {
        // A guard atom narrows the head occurrence it tests, so it holds where
        // the two types have a meet, is_mutual_ref(R?) on an occurrence of a
        // union among whose alternatives is MutualRef(X) (TGLP typed-glp.tex,
        // "Type checking of guards").
        final holds = i < clause.guardAtoms.length && kind == _Partner.headSame
            ? meetOfTypes(partner.typeState, own.typeState, dfa, env) != null
            : _pairHolds(key, own, partner, kind, dfa);
        if (!holds) {
          failing++;
          firstFailing ??= key;
          break;
        }
      }
    }
    return _Binding(
        binding,
        decl,
        checkEnv,
        binding.values.any((t) => t.endsWith('?')),
        result.variableTypes,
        failing,
        firstFailing,
        result.isWellTyped,
        result.errors.isEmpty ? null : result.errors.first.message);
  }

  // Whether the callee's clauses [defining] are well-typed by the declaration
  // [b] produces and accept its every input path (Definition "Instantiation"),
  // asked once per declaration in this environment, in the environment the
  // call was checked in, which holds the types the declaration names.
  bool calleeHolds(_Binding b, List<ast.Clause> defining) {
    final byClauses = _verifiedCache[env] ??=
        Map<Object, Map<String, bool>>.identity();
    final verdicts = byClauses.putIfAbsent(defining, () => {});
    final key = '${b.decl.key}|${b.decl.argTypes.map(getFullTypeName).join(',')}';
    final at = b.checkEnv;
    return verdicts[key] ??= callee!.verify(
        b.decl,
        TypeEnvironment(
          {...at.types},
          {...at.procedures, b.decl.key: b.decl},
          paramProcDecls: at.paramProcDecls,
          typeTemplates: at.typeTemplates,
          typeOrigins: at.typeOrigins,
        ),
        defining);
  }

  // [all]: every binding that serves is collected in the reading's
  // [_Reading.serving], not only the first.
  _Reading read(int i, Set<int> pending, {bool all = false}) {
    final call = calls[i]!;
    final probe = probes[i];
    final params = call.template.typeParams;
    // A site's partner in another call still to be read is not typed yet.
    var complete = true;
    for (final key in sites[i]!.keys) {
      if (head.containsKey(key)) continue;
      final other = _otherKey(key);
      if (pending.any((j) => j != i && keys[j]!.contains(other))) {
        complete = false;
        break;
      }
    }
    // The types the sites supply, per parameter, in the order the sites
    // stand in the call: a site's head partner first, then its body partners,
    // whose supplies are ordered by name, so that no goal's place decides.
    final tried = {for (final tp in params) tp: <String>[]};
    void add(String param, String type) {
      final have = tried[param];
      if (have == null) return;
      if (have.any((t) => t == type || _sameBinding(t, type, dfa))) return;
      have.add(type);
    }

    // A parameter an imported declaration fixes is tried at that type alone
    // ([crossModuleBinding]); the others are read as below.
    final fixedByImport = crossModuleBinding[call.goal] ?? const {};
    for (final e in fixedByImport.entries) {
      add(e.key, e.value);
    }
    void addUnfixed(String param, String type) {
      if (fixedByImport.containsKey(param)) return;
      add(param, type);
    }

    if (probe != null) {
      for (final site in sites[i]!.entries) {
        final state = site.value;
        if (state == null) continue;
        final fromBody = <(String, String)>[];
        for (final (partner, kind) in partnersOf(i, site.key)) {
          final actual = kind == _Partner.headSame
              ? partner.typeState
              : partner.typeState.dual;
          if (kind == _Partner.body) {
            _supplied(state, actual, probe, dfa, (p, t) => fromBody.add((p, t)));
          } else {
            _supplied(state, actual, probe, dfa, addUnfixed);
          }
        }
        fromBody.sort((a, b) => '${a.$1} ${a.$2}'.compareTo('${b.$1} ${b.$2}'));
        for (final (p, t) in fromBody) {
          addUnfixed(p, t);
        }
      }
    }
    // Then the types the callee's clauses fix for each parameter no import
    // fixes.
    final defining = definingOf(call);
    if (defining != null) {
      _addCalleeFixed(call.template, tried, defining, dfa, env,
          fixed: fixedByImport.keys.toSet());
    }
    final unsupplied = [
      for (final tp in params)
        if (tried[tp]!.isEmpty) tp
    ];
    if (unsupplied.isNotEmpty) {
      return _Reading(null, null, complete, unsupplied, tried);
    }

    _Binding? nearest;
    _Binding? taken;
    final serving = <_Binding>[];
    for (final binding in _bindingsOf(params, tried)) {
      final b = bind(call, i, binding);
      if (b == null) continue;
      if (nearest == null || b.failingSites < nearest.failingSites) {
        nearest = b;
      }
      if (!b.sitesHold || !b.goalHolds) continue;
      if (defining != null && !calleeHolds(b, defining)) continue;
      taken ??= b;
      serving.add(b);
      if (!all) break;
    }
    return _Reading(taken, nearest, complete, const [], tried,
        serving: serving);
  }

  // The partners of the call at [i]'s argument variable [name], of the
  // polarity [reader], as [_noInstantiationReason] asks them: the head's
  // occurrence of the same key (true), and the body occurrences of the other
  // polarity (false).
  List<(VariableTypeInfo, bool)> Function(String, bool) openPartnersOf(
          int i) =>
      (name, reader) {
        final own = reader ? '$name?' : name;
        final other = reader ? name : '$name?';
        final h = head[own];
        return [
          if (h != null) (narrowed[own] ?? h, true),
          for (final (info, j)
              in body[other] ?? const <(VariableTypeInfo, int)>[])
            if (j != i) (info, false),
        ];
      };

  // One run of the rounds.  With [choices] null, each round decides every call
  // a binding serves --- those whose every site's partner is typed first,
  // failing any those some of whose sites' partners stand in another call
  // still to be read, each at the first binding serving its typed sites.
  //
  // That first binding may be the wrong one: a call whose output feeds another
  // call still to be read sees only the types its typed sites supply, and the
  // first of those that serves them commits the parameter before the other
  // call can supply the type that would make the clause well-typed.
  // `merge(As?, Is?, Es1), merge(Es1?, Ds?, Es)` with Es at Event(Q, T) took
  // X = Draw(T) for the second merge, Ds? supplying it first and it serving
  // Ds? and Es, and then the first merge, Es1 at Draw(T), had no binding (GLP,
  // 2026-10-15 11:00 UTC, item 1).  Definition "Instantiation" asks only that
  // some theta make the clause and the callees' clauses well-typed with
  // subtyping, and the checker "tries the types the sites supply and the types
  // the callee's clauses fix" (TGLP appendix-implementation-notes.tex, "The
  // instantiation of a call").  So where that run leaves a call refused, the
  // rounds are run again ([choices] given), searching the choices: where no
  // call with every site's partner typed has a binding that serves, one call
  // is decided at one serving binding --- each call and each of its serving
  // bindings an option, [choices] naming the option taken at each such point
  // in turn, the first where it names none --- and the reading taken is the
  // first run in which no call is refused.  The run reports the number of
  // options at each point, for the next choice.
  ({
    Map<int, _CallPlan> plans,
    Set<int> pending,
    Map<int, _Reading> last,
    bool served,
    List<int> options
  }) rounds(List<int>? choices) {
    final plans = <int, _CallPlan>{};
    final pending = calls.keys.toSet();
    var last = <int, _Reading>{};
    var served = true;
    final options = <int>[];
    while (pending.isNotEmpty) {
      final search = choices != null;
      final readings = {
        for (final i in pending) i: read(i, pending, all: search)
      };
      last = readings;
      List<int> where(bool Function(_Reading r) test) => [
            for (final e in readings.entries)
              if (test(e.value)) e.key
          ];
      var decided = where((r) => r.taken != null && r.complete);
      _Binding? chosen;
      if (decided.isEmpty && search) {
        final opts = [
          for (final i in (readings.keys.toList()..sort()))
            for (final b in readings[i]!.serving) (i, b)
        ];
        if (opts.isNotEmpty) {
          final k = options.length;
          final c = k < choices.length ? choices[k] : 0;
          options.add(opts.length);
          decided = [opts[c].$1];
          chosen = opts[c].$2;
        }
      }
      if (decided.isEmpty) decided = where((r) => r.taken != null);
      if (decided.isEmpty) {
        decided = where((r) => r.nearest != null && r.complete);
      }
      if (decided.isEmpty) decided = where((r) => r.nearest != null);
      if (decided.isEmpty) break;
      for (final i in decided) {
        final r = readings[i]!;
        final call = calls[i]!;
        if (r.taken == null && !call.remote) {
          // No binding tried serves.  Where no map of the parameters can make
          // the call well-typed either, the call is refused by the argument no
          // expansion admits, as a call with no instantiation is ([checkClause],
          // Step 5).
          final refutation = _noInstantiationReason(
              call.goal, call.template, openPartnersOf(i), env);
          if (refutation != null) {
            plans[i] = _CallPlan(call.goal, call.template, null, false,
                refutation: refutation, tried: r.tried);
            pending.remove(i);
            served = false;
            continue;
          }
        }
        if (r.taken == null) served = false;
        final b = chosen ?? r.taken ?? r.nearest!;
        plans[i] = _CallPlan(call.goal, call.template, b.decl, b.bindsInputType,
            conflict: r.taken == null ? b.reason : null,
            tried: r.tried,
            calleeRead: definingOf(call) != null);
        take(i, b.types);
        pending.remove(i);
      }
      // The occurrences this round typed may make a `:=` goal's expression an
      // integer expression.
      typeAssignments();
  }
  return (
    plans: plans,
    pending: pending,
    last: last,
    served: served,
    options: options
  );
  }

  void restore() {
    body = {for (final e in bodyBefore.entries) e.key: [...e.value]};
    assignmentTypes = {...assignmentsBefore};
    assignmentTyped = {...typedBefore};
  }

}

/// Add to [tried], after the types the sites of a call supply, the types the
/// callee's clauses [clauses] fix for each parameter of [template].
///
/// TGLP appendix-implementation-notes.tex, "The instantiation of a call"
/// (cc4a891): "For each parameter it tries the types the sites supply and the
/// types the callee's clauses fix for it---a head occurrence of the parameter
/// paired by condition 3 with a body occurrence of a concrete type---".  A
/// type a clause fixes for one parameter may rest on the binding of another
/// --- `send_user(M?, Stream(Ent)?, Stream(Ent))`'s first clause fixes `M`
/// only once `Ent` is bound, the type the message stands at being inside
/// `Ent`'s alternatives --- so the types are read under each binding of the
/// other parameters to the types tried for them so far, a parameter with none
/// standing unbound, until no reading adds one ([_calleeFixedTypes]).
void _addCalleeFixed(ProcDecl template, Map<String, List<String>> tried,
    List<ast.Clause> clauses, ProgramDFA dfa, TypeEnvironment env,
    {Set<String> fixed = const {}}) {
  final params = template.typeParams;
  final byClauses = _fixedCache[env] ??=
      Map<Object, Map<String, Map<String, List<String>>>>.identity();
  final cache = byClauses.putIfAbsent(clauses, () => {});
  Map<String, List<String>> fixedUnder(Map<String, String> bound) {
    final key = '${template.key}|${template.argTypes.join(',')}|'
        '${[for (final p in params) bound[p] ?? '-'].join(',')}';
    return cache[key] ??= _calleeFixedTypes(template, bound, clauses, env);
  }

  // The types are finitely many --- each is a type the callee's clauses
  // carry --- so the readings end; the bound guards against a binding that
  // keeps renaming one.
  var changed = true;
  for (var round = 0; changed && round < 8; round++) {
    changed = false;
    for (final p in params) {
      // A parameter an imported declaration fixes takes no other type
      // ([crossModuleBinding]).
      if (fixed.contains(p)) continue;
      final others = [
        for (final q in params)
          if (q != p) q
      ];
      for (final bound in _partialBindingsOf(others, tried)) {
        for (final t in fixedUnder(bound)[p] ?? const <String>[]) {
          final have = tried[p]!;
          if (have.any((x) => x == t || _sameBinding(x, t, dfa))) continue;
          have.add(t);
          changed = true;
        }
      }
    }
  }
}

/// Whether a callee's clauses are well-typed by a declaration and accept its
/// every input path ([CalleeClauses.verify]), by the environment, the clauses
/// and the declaration.
final Expando<Map<Object, Map<String, bool>>> _verifiedCache =
    Expando('calleeVerified');

/// The types [_calleeFixedTypes] read, by the environment, the callee's
/// clauses and the binding they were read under.
final Expando<Map<Object, Map<String, Map<String, List<String>>>>>
    _fixedCache = Expando('calleeFixed');

/// Every binding of [params] to the types [tried] holds for each, in order, a
/// parameter with none left unbound.
Iterable<Map<String, String>> _partialBindingsOf(
    List<String> params, Map<String, List<String>> tried) sync* {
  if (params.isEmpty) {
    yield const {};
    return;
  }
  final rest = params.sublist(1);
  final types = tried[params.first] ?? const <String>[];
  if (types.isEmpty) {
    yield* _partialBindingsOf(rest, tried);
    return;
  }
  for (final type in types) {
    for (final more in _partialBindingsOf(rest, tried)) {
      yield {params.first: type, ...more};
    }
  }
}

/// The types the clauses of [template]'s procedure fix for each parameter
/// [bound] does not bind, the parameters it does bind standing at their
/// types.
///
/// "A head occurrence of the parameter paired by condition 3 with a body
/// occurrence of a concrete type" (TGLP appendix-implementation-notes.tex,
/// cc4a891): each unbound parameter stands as an abstract type
/// (def:abstract-type), the clause's head is typed by the declaration so
/// formed (Definition "Moded Head") and each body goal by the declaration in
/// scope (condition 2, [_bodyAtomVariableTypes]; a recursive call by the same
/// declaration, recursion being monomorphic), and an occurrence in the head
/// whose type reaches a parameter is read against its pair in the clause
/// where that pair's type is concrete there: the type the pair has at the
/// parameter's position is the type fixed for it, walking the two automata
/// together as a site's supply is read ([_supplied]).  A body pair (condition
/// 3(b)) is to have the head occurrence's type, a head pair (condition 3(a))
/// its dual.  The head pair is read too: `send_user(Msg, [user_output([Msg?|
/// Out1?])|Rest], ...)` relates `Msg`, at `M?`, to `Msg?`, at the element of
/// the stream `user_output` carries, in its head and not its body, and the
/// rule's sentence names what Currencies' and GSG's calls with a constructed
/// message are to be loaded by (GLP #3 Cowork, 2026-10-02 15:46 UTC, item 1).
/// Guards narrow and are not pairs; a body pair of two body occurrences is
/// not a head occurrence of the parameter.
///
/// Each unbound parameter is read at its output type and again at its input
/// type: an input type is a type (typed-glp.tex, "Type Declarations"), and an
/// occurrence at a position whose mode is not its own is given no type
/// (def:consistent-paths rows 2 and 3), so a clause that reads a parameter at
/// its input type fixes it only so.
Map<String, List<String>> _calleeFixedTypes(ProcDecl template,
    Map<String, String> bound, List<ast.Clause> clauses, TypeEnvironment env) {
  final unbound = [
    for (final p in template.typeParams)
      if (!bound.containsKey(p)) p
  ];
  final out = {for (final p in unbound) p: <String>[]};
  if (unbound.isEmpty) return out;
  final probeOf = {for (final p in unbound) p: '$_paramProbePrefix$p'};
  final paramOf = {for (final e in probeOf.entries) e.value: e.key};

  for (final flip in const [false, true]) {
    final built = _declInAbstractTypes(template, {...bound, ...probeOf},
        {for (final p in unbound) p: flip}, paramOf.keys.toSet(), env);
    if (built == null) continue;
    final (decl, probeEnv, probeDfa) = built;
    final probe = _Probe(decl, probeDfa, paramOf, probeEnv.types);
    void emit(String param, String type) {
      // [_supplied] reads the polarity off a probe standing at the
      // parameter's own polarity; at its input type, the other.
      final t = flip
          ? (type.endsWith('?') ? type.substring(0, type.length - 1) : '$type?')
          : type;
      final have = out[param];
      if (have == null || have.contains(t)) return;
      have.add(t);
    }

    for (final clause in clauses) {
      final head =
          ast.Goal(clause.head.functor, clause.head.args, clause.line, clause.column);
      final Map<String, VariableTypeInfo> headTypes;
      try {
        final (result, _) =
            _checkHeadWithTerm(TypedClause(head: head), decl, probeDfa, probeEnv);
        headTypes = result.variableTypes;
      } on Object {
        continue; // a head this declaration cannot type fixes nothing
      }
      final bodyTypes = <String, List<VariableTypeInfo>>{};
      for (final goal in clause.body ?? const <ast.Goal>[]) {
        final Map<String, VariableTypeInfo> types;
        try {
          types = _bodyAtomVariableTypes(goal, probeDfa, probeEnv);
        } on Object {
          continue;
        }
        for (final e in types.entries) {
          bodyTypes.putIfAbsent(e.key, () => []).add(e.value);
        }
      }
      for (final e in headTypes.entries) {
        final at = e.value.typeState;
        if (!_reachesParam(at, probe)) continue;
        final pair = headTypes[_otherKey(e.key)];
        if (pair != null && !paramOf.containsKey(pair.typeState.baseName)) {
          _supplied(at, pair.typeState.dual, probe, probeDfa, emit);
        }
        for (final b in bodyTypes[e.key] ?? const <VariableTypeInfo>[]) {
          if (paramOf.containsKey(b.typeState.baseName)) continue;
          _supplied(at, b.typeState, probe, probeDfa, emit);
        }
      }
    }
  }
  return out;
}

/// [template] with each parameter replaced as [subst] says --- a type of the
/// program, or one of [abstractNames], each an abstract type with no
/// alternatives (def:abstract-type) --- a parameter named in [input] with
/// `true` standing at the input type of its replacement; with the environment
/// and DFA holding the abstract types and the template instantiations the
/// declaration names.  Null where a type it names is not in scope.
(ProcDecl, TypeEnvironment, ProgramDFA)? _declInAbstractTypes(
    ProcDecl template,
    Map<String, String> subst,
    Map<String, bool> input,
    Set<String> abstractNames,
    TypeEnvironment env) {
  final decl = ProcDecl(
    template.name,
    [for (final t in template.argTypes) _substituteTypeParams(t, subst, input)],
    template.line,
    template.column,
    exported: template.exported,
    imported: template.imported,
    modulePath: template.modulePath,
  );
  final types = <String, TypeDef>{
    for (final n in abstractNames) n: TypeDef(n, const [], 0, 0)
  };
  final needed = <String>{};
  for (final t in decl.argTypes) {
    final n = baseTypeName(t);
    if (n.contains('<') && !env.types.containsKey(n)) needed.add(n);
  }
  try {
    if (needed.isNotEmpty) {
      types.addAll(materializeInstantiations(
          needed, env.typeTemplates, {...env.types.keys, ...abstractNames}));
    }
    final declEnv = TypeEnvironment(
      {...env.types, ...types},
      {...env.procedures, decl.key: decl},
      paramProcDecls: env.paramProcDecls,
      typeTemplates: env.typeTemplates,
      typeOrigins: env.typeOrigins,
      base: env,
    );
    return (decl, declEnv, buildProgramDFA(declEnv));
  } on UnknownTypeError {
    return null;
  }
}

/// Infer a concrete proc decl by matching a parameterized template against
/// the actual argument types at a call site.
///
/// Returns null if inference fails (e.g., no matching variable types found).
///
/// A clause's calls and a posted goal's are not instantiated here but by
/// [_instantiateCalls], which reads them over the whole clause or goal (TGLP
/// appendix-implementation-notes.tex, "The instantiation of a call").  This
/// inference, from the occurrences typed before the call, serves what that
/// paragraph does not speak of: a defined guard as written
/// ([definedGuardMeetErrors]), a guard atom and not a call.  Until 2026-10-02
/// it served a posted goal too, and read the parameters the occurrences left
/// unbound off the callee's clauses, by their same-part pairs and by the
/// constructors their heads match; [_calleeFixedTypes] is that reading now,
/// for every call.
///
/// The inferred map is an instantiation (TGLP `parameterized-types.tex`,
/// Definition "Instantiation"): it sends each parameter to a type of the
/// program, and an input type is a type (`typed-glp.tex`, "Type Declarations":
/// `Stream?` is the dual of `Stream`, an input type).  A parameter bound at a
/// bare occurrence, `X` or `X?` as an argument's whole type, takes its type
/// from the variable there, which fixes the base type and not its polarity: a
/// writer at `X` binds `X` to the output type `T`, a reader at `X` to the input
/// type `T?`, and at `X?` the other way about, complementation being an
/// involution, $(T?)? = T$ (`appendix-type-automaton.tex`, Definition "Dual Type
/// Automaton").  Both bindings are considered, and the one under which the call
/// is well-typed is taken; every other condition of the definition --- the
/// caller's clause, the callee's clauses, input coverage --- is checked of it
/// as of any instantiation.  A parameter bound only inside a template, as `X`
/// in `Stream(X)`, takes the type argument of the actual type as it stands, its
/// polarity included, and has no second binding to consider.
(ProcDecl, bool)? _inferConcreteDecl(
  ProcDecl paramTemplate,
  ast.Goal atom,
  Map<String, VariableTypeInfo> callerVarTypes,
  ProgramDFA dfa,
  TypeEnvironment env,
) {
  final bindings = <String, String>{}; // typeParam -> concreteTypeName
  // The parameters bound at a bare occurrence: base type known, polarity open.
  final bare = <String>{};

  // For each argument, try to infer type param bindings
  for (int i = 0; i < paramTemplate.arity && i < atom.args.length; i++) {
    final declaredType = paramTemplate.argTypes[i];
    final actualArg = atom.args[i];

    // Get the actual variable's type from callerVarTypes.
    // The type a call site imposes on a parameter is carried by whichever half
    // of the SRSW pair was already recorded from the head or a prior body atom.
    // A reader argument (S?) is fed by its paired writer (S) recorded earlier,
    // and vice versa, so resolve polarity-agnostically by base name: try the
    // same-polarity key, then the paired half. Both halves report the same
    // DFAState.baseName (the dual marker is stripped), so either yields the
    // base type needed to instantiate the type parameter; the polarity of a
    // bare parameter's binding is decided below. Without this the common case
    // --- a polymorphic parameter passed a reader --- failed inference and the
    // body's polarity obligation was never re-checked (Issue 14).
    //
    // Only an argument that is a VARIABLE gives an equation. A constructed term
    // constrains by containment, not by equation --- its type must be admitted
    // by whatever the parameter is bound to --- and the call site's own argument
    // check below is where that containment is tested. Reading the containment
    // as the equation binds the parameter to the term's own type, which is one
    // alternative of the union the callee's clauses require, and breaks duality
    // in the callee's head (TGLP e56c303, def:instantiation, which replaced the
    // sentence that said a constructed argument binds the parameter).
    String? actualTypeName;
    if (actualArg is ast.VarTerm) {
      final info =
          callerVarTypes[actualArg.name] ?? callerVarTypes['${actualArg.name}?'];
      if (info != null) {
        actualTypeName = info.typeState.baseName;
      }
    }
    if (actualTypeName == null) continue;

    // Match declared type against actual type to extract bindings
    _matchTypeForInference(declaredType, actualTypeName, paramTemplate.typeParams,
        bindings, env, bare: bare);
  }

  // The polarity of each bare-bound parameter, decided before the callee's
  // clauses are consulted: the candidate instantiations take each at its output
  // type and at its input type, and the call's own arguments decide between
  // them.  The variable a bare parameter was bound from sits at a position whose
  // mode is that of the binding, and a writer is consistent only with an output
  // type there and a reader only with an input one (`def:consistent-paths` rows
  // 2 and 3), so at most one candidate passes, and where none does the call is
  // ill-typed under every binding and is reported at the output one, as before.
  // A parameter no caller equation reaches is left out of the test (its
  // positions are skipped as bare parameters of [_checkArgumentModes]), since
  // the choice concerns only the parameters the call binds.
  //
  // Deciding first is what TGLP def:instantiation asks: "C and the clauses of q
  // are well-typed when q's declaration is replaced by its expansion under
  // theta".  The caller's clause C admits one polarity only, so the callee's
  // clauses are probed and verified below under that polarity, never under the
  // other, which C already rules out.
  final open = [
    for (final tp in paramTemplate.typeParams)
      if (bare.contains(tp)) tp
  ];
  var chosenInput = const <String, bool>{};
  if (open.isNotEmpty) {
    final unbound = [
      for (final tp in paramTemplate.typeParams)
        if (!bindings.containsKey(tp)) tp
    ];
    final passing = <Map<String, bool>>[];
    for (var mask = 0; mask < (1 << open.length); mask++) {
      final input = <String, bool>{
        for (var j = 0; j < open.length; j++) open[j]: (mask >> j) & 1 == 1,
      };
      final candidate =
          _concreteDecl(paramTemplate, bindings, input, open: unbound);
      if (_checkArgumentModes(atom, candidate, env).isWellTyped) {
        passing.add(input);
      }
    }
    if (passing.length == 1) chosenInput = passing.single;
  }

  // If no bindings found, this call's instantiation can't be inferred.
  if (bindings.isEmpty) return null;

  // Check all type params are bound
  for (final tp in paramTemplate.typeParams) {
    if (!bindings.containsKey(tp)) return null;
  }

  // A parameter bound to the wildcard `_`/`_?` is NOT a concrete instantiation
  // (it can arise when a concrete type carries a `_` field at the matched
  // position). Treat it as not inferable — like inference failure — so it
  // neither drives a call-site check against `_` nor is recorded for
  // per-instantiation checking. A parameterized procedure is checked only at
  // concrete instantiations (TGLP, programs and modules).
  for (final v in bindings.values) {
    if (v == '_' || v == '_?') return null;
  }

  final chosen = _concreteDecl(paramTemplate, bindings, chosenInput);
  final concreteArgTypes = chosen.argTypes;

  // A referenced type may legitimately not be in the DFA yet if it arises only
  // through the procedure-instantiation closure (e.g. Stream<Box<Msg>> from a
  // type-changing procedure). Such a type is materializable — a parameterized
  // name whose template is known — and the closure will materialize it. Bail
  // only when a referenced type is neither present nor materializable (it cannot
  // be a real type), in which case this is not a usable instantiation.
  for (final argType in concreteArgTypes) {
    final typeName = getFullTypeName(argType);
    if (dfa.automata.containsKey(typeName)) continue;
    final base = withoutInputMark(typeName);
    final lt = base.indexOf('<');
    final materializable =
        lt > 0 && env.typeTemplates.containsKey(base.substring(0, lt));
    if (!materializable) {
      return null; // not present and not materializable — unusable instantiation
    }
  }

  final bindsInputType = chosenInput.values.any((b) => b) ||
      bindings.values.any((v) => v.endsWith('?'));
  return (chosen, bindsInputType);
}

/// The declaration [paramTemplate] produces under [bindings], each parameter
/// named in [input] with `true` bound to the input type of its binding.  The
/// parameters [bindings] does not carry stay parameters, named in [open].
ProcDecl _concreteDecl(ProcDecl paramTemplate, Map<String, String> bindings,
    Map<String, bool> input, {List<String> open = const []}) {
  return ProcDecl(
      paramTemplate.name,
      [
        for (final argType in paramTemplate.argTypes)
          _substituteTypeParams(argType, bindings, input)
      ],
      paramTemplate.line,
      paramTemplate.column,
      typeParams: open,
      exported: paramTemplate.exported,
      imported: paramTemplate.imported,
      modulePath: paramTemplate.modulePath);
}

/// The binding an imported declaration fixes for a cross-module call of the
/// linked program, by the goal the linker resolved it to: "The imported
/// declaration must agree with the declaration M exports: their type automata
/// are equal ... once the exported declaration's type parameters, if any, are
/// instantiated" (TGLP modules.tex, "Cross-module type checking"), so a
/// monomorphic `imported procedure M#p(...)` of a parameterised export fixes
/// the export's parameters at the call, and the call is checked at that
/// instance, its sites and the callee's clauses read for no other.  Each
/// entry maps a parameter of the export to the renamed name of the type the
/// import gives it, `?` appended for an input type.  Set by the linker
/// (program_linker.dart, `_crossModuleBinding`); read by [_CallInstantiation]
/// where it gathers the types tried for each parameter.  Until 2026-11-10 the
/// linked check read the sites and the callee's clauses alone, and a call
/// `meta # run((merge(...), ...))` through `imported procedure
/// meta#run(Goal(prog#Procedure)?)` bound G to `Goal(_)` from run's clauses
/// (GLP #14 and Code #27, Code_inbox.md, 2026-11-10 14:06 UTC).
final Expando<Map<String, String>> crossModuleBinding =
    Expando<Map<String, String>>('crossModuleBinding');

/// The name of the abstract type standing for a parameter while a call's sites
/// are read ([_probeOf]) and while the callee's clauses are read for the types
/// they fix for it ([_calleeFixedTypes]).
const String _paramProbePrefix = r'$param_';

/// Whether two bindings of one parameter bind it to one type: the same polarity,
/// and base types with one automaton (type identity being structural).
bool _sameBinding(String a, String b, ProgramDFA dfa) {
  final aIn = a.endsWith('?'), bIn = b.endsWith('?');
  if (aIn != bIn) return false;
  final ab = aIn ? a.substring(0, a.length - 1) : a;
  final bb = bIn ? b.substring(0, b.length - 1) : b;
  return ab == bb || sameBaseType(ab, bb, dfa);
}

/// Match a declared type expression against an actual type name to infer
/// type parameter bindings.  A parameter bound at a bare occurrence is added
/// to [bare].
void _matchTypeForInference(
  TypeExpr declaredType,
  String actualTypeName,
  List<String> typeParams,
  Map<String, String> bindings,
  TypeEnvironment env, {
  Set<String>? bare,
}) {
  if (declaredType is TypeRef) {
    if (declaredType.typeArgs.isEmpty && typeParams.contains(declaredType.name)) {
      // Bare type parameter: X → actualTypeName, its polarity still open
      if (!bindings.containsKey(declaredType.name)) {
        bindings[declaredType.name] = actualTypeName;
        bare?.add(declaredType.name);
      }
      return;
    }

    if (declaredType.typeArgs.isNotEmpty) {
      // Parameterized type ref: Stream(X) vs Stream<AgentMsg>
      // Parse the actual type name to extract template and args
      var resolvedActual = actualTypeName;
      var ltIdx = resolvedActual.indexOf('<');
      if (ltIdx < 0) {
        // Actual is a named type.  "Type identity is structural, so two types
        // with the same automaton bind the parameter consistently whatever
        // their names or defining modules" (TGLP parameterized-types.tex, after
        // Definition "Instantiation"): a named type whose alternatives are the
        // declared template's under some arguments IS that template's instance
        // --- `T ::= [] ; [E | T]` is Stream<E>, and `IntroChannel ::=
        // ch(IntroStream, IntroStream?)` is Channel<IntroStream,IntroStream> ---
        // so it is read as its template form before matching.  Without this a
        // named type binds no parameter, the call records no instantiation, and
        // the parametric procedure is never checked at this type.  Until
        // 2026-10-02 only the list shape was read so, and a named channel type
        // fixed no parameter of a Channel(Stream(C), Stream(C)) declaration
        // (GLP 2026-10-01 23:58 UTC item 3).
        final structForm =
            _structuralFormOfNamedType(resolvedActual, declaredType.name, env);
        if (structForm == null) return; // not structurally parameterized
        resolvedActual = structForm;
        ltIdx = resolvedActual.indexOf('<');
        if (ltIdx < 0) return;
      }

      final actualTemplate = resolvedActual.substring(0, ltIdx);
      if (actualTemplate != declaredType.name) return; // template name mismatch

      // Extract actual type args from "Stream<AgentMsg>" format
      final argsStr = resolvedActual.substring(ltIdx + 1, resolvedActual.length - 1);
      final actualArgs = splitTopLevelArgs(argsStr);

      if (actualArgs.length != declaredType.typeArgs.length) return;

      for (int j = 0; j < actualArgs.length; j++) {
        final declArg = declaredType.typeArgs[j];
        if (declArg is TypeRef && declArg.typeArgs.isEmpty && typeParams.contains(declArg.name)) {
          // `X?` against the argument `T` binds `X` to `T?`, and against `T?`
          // to `T`: the involution again.  A parameter bound inside a template
          // takes the type argument as it stands, its polarity included, and is
          // not polarity-open (it is not added to [bare]).
          var actual = actualArgs[j];
          if (declArg.isInput) {
            actual = actual.endsWith('?')
                ? actual.substring(0, actual.length - 1)
                : '$actual?';
          }
          bindings.putIfAbsent(declArg.name, () => actual);
          continue;
        }
        // Recurse: a parameter may sit at any depth of a template's arguments.
        // `Channel(Stream(C), Stream(C))?` against `Channel<Stream<X>,Stream<X>>`
        // binds C only by descending into the argument, and until 2026-09-20
        // only a BARE argument bound, so C stayed free and the call had no
        // instantiation --- which is what left befriend_commit/7 and
        // intro_await_peer/3 uninstantiated in every program using them.
        _matchTypeForInference(
            declArg, actualArgs[j], typeParams, bindings, env);
      }
    }
  }
}

/// The named (non-parameterized) type [typeName] read as an instance of the
/// template [templateName]: `templateName<A1,...,Ak>`, the arguments under which
/// the template's alternatives are the named type's, or null where there are
/// none.  Type identity is structural (TGLP parameterized-types.tex, after
/// Definition "Instantiation"), and the expansion of `T(S1, ..., Sk)` is the
/// template's alternatives with each `Xi` replaced by `Si` (Section "Expansion",
/// "Expansion rule"), so a named type whose alternatives are those of
/// `T(S1, ..., Sk)` is that instance: `MsgStream ::= [] ; [Msg | MsgStream]` is
/// `Stream<Msg>`, `IntroChannel ::= ch(IntroStream, IntroStream?)` is
/// `Channel<IntroStream,IntroStream>`.
///
/// The alternatives are paired by their top-level functor, which identifies an
/// alternative ("alternatives are distinguished by their top-level functor",
/// TGLP typed-glp.tex), and matched position by position: a parameter takes the
/// type at its position, its polarity included --- `Out?` against `S?` binds
/// `Out` to `S`, against `S` to `S?`, complementation being an involution ---
/// and binds consistently or not at all; the template's reference to itself
/// stands for the named type; a reference to another template is read the same
/// way, recursively.  A template with a parameter as an alternative is not
/// matched (its alternatives are not determined by their functors).
String? _structuralFormOfNamedType(
    String typeName, String templateName, TypeEnvironment env,
    [Set<String>? visiting]) {
  final def = env.getType(typeName);
  if (def == null || def.typeParams.isNotEmpty) return null;
  final template = env.typeTemplates[templateName];
  if (template == null || template.typeParams.isEmpty) return null;
  if (template.alternatives.length != def.alternatives.length) return null;
  // A cycle through templates referring to one another reads nothing.
  final key = '$typeName@$templateName';
  final seen = visiting ?? <String>{};
  if (!seen.add(key)) return null;
  try {
    final byShape = <String, TypeExpr>{};
    for (final alt in def.alternatives) {
      final k = _alternativeShape(alt);
      if (k == null || byShape.containsKey(k)) return null;
      byShape[k] = alt;
    }
    final theta = <String, String>{};
    for (final talt in template.alternatives) {
      final k = _alternativeShape(talt, template.typeParams);
      if (k == null) return null;
      final nalt = byShape[k];
      if (nalt == null) return null;
      if (!_bindTemplateAlt(talt, nalt, typeName, template, theta, env, seen)) {
        return null;
      }
    }
    if (!template.typeParams.every(theta.containsKey)) return null;
    return '$templateName<${template.typeParams.map((p) => theta[p]).join(',')}>';
  } finally {
    seen.remove(key);
  }
}

/// The top-level functor that identifies alternative [alt], or null for an
/// alternative that is not identified by one: a parameter of [params], or a
/// reference to a template instance.
String? _alternativeShape(TypeExpr alt, [List<String> params = const []]) {
  if (alt is ConstantAlt) return 'const:${constantLabel(alt.value)}';
  if (alt is StructAlt) return 'struct:${alt.functor}/${alt.args.length}';
  if (alt is ListNilAlt) return 'nil';
  if (alt is ListConsAlt) return 'cons';
  if (alt is DiffListAlt) return 'difflist';
  if (alt is PrimitiveModeAlt) return alt.isInput ? 'any?' : 'any';
  if (alt is TypeRef) {
    if (alt.typeArgs.isNotEmpty || params.contains(alt.name)) return null;
    return 'ref:${alt.name}${alt.isInput ? '?' : ''}';
  }
  return null;
}

/// Match the template alternative (or position) [t] against the named type's
/// [n], extending [theta]; false on a mismatch.
bool _bindTemplateAlt(TypeExpr t, TypeExpr n, String typeName, TypeDef template,
    Map<String, String> theta, TypeEnvironment env, Set<String> visiting) {
  if (t is TypeRef) {
    if (n is! TypeRef || n.typeArgs.isNotEmpty) return false;
    final selfRef = t.name == template.name &&
        t.typeArgs.length == template.typeParams.length &&
        [
          for (var i = 0; i < t.typeArgs.length; i++)
            t.typeArgs[i] is TypeRef &&
                (t.typeArgs[i] as TypeRef).name == template.typeParams[i] &&
                (t.typeArgs[i] as TypeRef).typeArgs.isEmpty &&
                !(t.typeArgs[i] as TypeRef).isInput
        ].every((b) => b);
    if (selfRef && n.name == typeName) return t.isInput == n.isInput;
    return _bindTemplateRef(t, n.isInput ? '${n.name}?' : n.name,
        template.typeParams, theta, env, visiting);
  }
  if (t is PrimitiveModeAlt) return n is PrimitiveModeAlt && n.isInput == t.isInput;
  if (t is ConstantAlt) return n is ConstantAlt && sameConstant(n.value, t.value);
  if (t is ListNilAlt) return n is ListNilAlt;
  if (t is ListConsAlt) {
    return n is ListConsAlt &&
        _bindTemplateAlt(t.head, n.head, typeName, template, theta, env, visiting) &&
        _bindTemplateAlt(t.tail, n.tail, typeName, template, theta, env, visiting);
  }
  if (t is StructAlt) {
    if (n is! StructAlt || n.functor != t.functor || n.args.length != t.args.length) {
      return false;
    }
    for (var i = 0; i < t.args.length; i++) {
      if (!_bindTemplateAlt(t.args[i], n.args[i], typeName, template, theta, env, visiting)) {
        return false;
      }
    }
    return true;
  }
  if (t is DiffListAlt) {
    return n is DiffListAlt &&
        _bindTemplateAlt(t.content, n.content, typeName, template, theta, env, visiting) &&
        _bindTemplateAlt(t.hole, n.hole, typeName, template, theta, env, visiting);
  }
  return false;
}

/// Match the template reference [t] against the type named [actual] (a full
/// name, `?` marking an input type), extending [theta]: a parameter is bound to
/// it, a concrete type must be it, and a template instance `T(A1, ..., Ak)`
/// must be `T<...>`, by name or as a named type read as its template form
/// ([_structuralFormOfNamedType]), its arguments matched in turn.
bool _bindTemplateRef(TypeExpr t, String actual, List<String> params,
    Map<String, String> theta, TypeEnvironment env, Set<String> visiting) {
  if (t is! TypeRef) return false;
  final actualInput = actual.endsWith('?');
  final actualBase =
      actualInput ? actual.substring(0, actual.length - 1) : actual;
  if (t.typeArgs.isEmpty && params.contains(t.name)) {
    final value = t.isInput != actualInput ? '$actualBase?' : actualBase;
    final have = theta[t.name];
    if (have == null) {
      theta[t.name] = value;
      return true;
    }
    return have == value;
  }
  if (t.isInput != actualInput) return false;
  if (t.typeArgs.isEmpty) return t.name == actualBase;
  var form = actualBase;
  if (!form.startsWith('${t.name}<')) {
    if (form.contains('<')) return false;
    final named = _structuralFormOfNamedType(form, t.name, env, visiting);
    if (named == null) return false;
    form = named;
  }
  final args = splitTopLevelArgs(form.substring(t.name.length + 1, form.length - 1));
  if (args.length != t.typeArgs.length) return false;
  for (var i = 0; i < args.length; i++) {
    if (!_bindTemplateRef(t.typeArgs[i], args[i], params, theta, env, visiting)) {
      return false;
    }
  }
  return true;
}

/// Substitute type parameter names in a TypeExpr with concrete type names.
///
/// A parameter named in [input] with `true` is bound to the input type of its
/// binding, and a binding written with a trailing `?` is an input type too.
/// Either way it complements as any type does: `X?` under `X = T?` is `T`,
/// complementation being an involution, $(T?)? = T$ (TGLP
/// `appendix-type-automaton.tex`, Definition "Dual Type Automaton").
TypeExpr _substituteTypeParams(TypeExpr expr, Map<String, String> bindings,
    [Map<String, bool> input = const {}]) {
  if (expr is TypeRef) {
    if (expr.typeArgs.isEmpty && bindings.containsKey(expr.name)) {
      // Bare type param → concrete type, complemented where it occurs as X?
      var name = bindings[expr.name]!;
      var boundInput = input[expr.name] ?? false;
      if (name.endsWith('?')) {
        name = name.substring(0, name.length - 1);
        boundInput = !boundInput;
      }
      return TypeRef(name, expr.line, expr.column,
          isInput: expr.isInput != boundInput);
    }
    if (expr.typeArgs.isNotEmpty) {
      // Parameterized ref: substitute args and create expanded name
      final newArgs = expr.typeArgs
          .map((a) => _substituteTypeParams(a, bindings, input))
          .toList();
      // Check if all args are now concrete (no more type params).  The
      // wildcard is a concrete argument: the expansion names `Stream(_)`
      // `Stream<_>` (param_expansion.dart, expandedName).  Until 2026-10-02 it
      // was not taken for one, so no instantiation of a declaration carrying
      // `Stream(_)` beside a parameter could be built, and the call went
      // uninstantiated.
      final allConcrete = newArgs.every((a) =>
          (a is TypeRef &&
              a.typeArgs.isEmpty &&
              !bindings.containsKey(a.name)) ||
          a is PrimitiveModeAlt);
      if (allConcrete) {
        // Create expanded name: Stream<AgentMsg>, or Stream<Menu?> where the
        // argument is an input type, as the expansion names it
        // (param_expansion.dart, expandedName).
        return TypeRef(expandedName(expr.name, newArgs), expr.line, expr.column,
            isInput: expr.isInput);
      }
      return TypeRef(expr.name, expr.line, expr.column, isInput: expr.isInput, typeArgs: newArgs);
    }
    return expr;
  }
  if (expr is PrimitiveModeAlt) return expr;
  return expr;
}
