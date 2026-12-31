import 'dart:io';

import '../analysis/type_checker/root_scope.dart' show rootRenamed;
import 'ast.dart';
import 'error.dart';

/// Load-time enforcement of "Admission to the Primitive Layer"
/// (TGLP appendix-root-self.tex, app:system-mode):
///
///   Rule A — a module that declares `-mode(system)` must be the root self.glp
///            or a module under `programs/system/`; any other location is
///            rejected, and a source with no file behind it has none of the
///            two.
///   Rule B — a module not in system mode may neither define nor call a
///            procedure whose name is a quoted underscore-prefixed constant.
///            The restriction is on names in CALL POSITION only: a constant
///            with that prefix is unrestricted as data — as a message tag, or
///            as a member of a type union.
///
/// Rule B tests the prefix and the position, not a list of names. It was a list
/// until 2026-07-31, and the list is what let twenty-nine of the thirty-eight
/// registered kernels fall outside the rule. The prefix is a sound test on its
/// own because an unquoted name beginning with an underscore lexes as an
/// anonymous variable (GLP-Spec appendix-guards.tex, "Naming and admission of
/// body kernels"), so a functor that begins with one was necessarily written
/// quoted.
///
/// Nothing reserves a functor in data position. A construction ban there is
/// bypassable through `=..` anyway, and the forgery it would address is a
/// runtime check on kernels taking a global name, which is IGLP's
/// (GLP-Spec, 2026-07-31).
///
/// [filePath] is the on-disk path of the module, or null/synthetic for an
/// in-memory source.  Rule A admits a source with no file behind it nowhere:
/// it is neither the root self.glp nor a module under programs/system/ (GLP's
/// round six, item 4: a file-less source gets "no exemption").  Until
/// 2026-10-04 Rule A was skipped for it.
void enforcePrimitiveLayer(
    String? filePath, Module module, String? rootSelfGlpPath) {
  if (module.compileMode == CompileMode.system) {
    _checkModeAdmission(filePath, module, rootSelfGlpPath);
  } else {
    _checkNoReservedNames(module);
  }
}

void _checkModeAdmission(
    String? filePath, Module module, String? rootSelfGlpPath) {
  // Without the root self.glp path there is no root and no programs/system/
  // to decide the location by, so Rule A is not enforced.
  if (rootSelfGlpPath == null) return;

  // A source with no file behind it is a module at the root, linked with the
  // root self.glp (GLP #3 Cowork, 2026-10-03 21:18 UTC, "16:11"): it is not
  // the root self.glp and lies under no programs/system/, so -mode(system) is
  // not admitted for it (TGLP appendix-root-self.tex, app:system-mode: the
  // compiler "rejects a module outside the root self.glp and programs/system/
  // that declares -mode(system)").  The engine embeds no system source since
  // 2026-10-04, its send_to_net/1 being the root self.glp's; until then, and
  // for every in-memory source until 2026-10-04, Rule A was skipped here.
  if (filePath == null || !File(filePath).existsSync()) {
    throw CompileError(
      "-mode(system) is confined to the primitive layer: only the root self.glp "
      "and modules under programs/system/ may declare it, and a source with no "
      "file behind it is neither — it is an application module at the root. "
      "Remove the directive and reach runtime functionality by calling the root "
      "self.glp's system predicates, or load the module from a file under "
      "programs/system/.",
      module.line,
      module.column,
      phase: 'loader',
    );
  }

  final f = File(filePath).absolute.path;
  final root = File(rootSelfGlpPath).absolute.path;
  if (f == root) return; // the root self.glp

  final systemDir = File('${File(rootSelfGlpPath).parent.path}'
          '${Platform.pathSeparator}system')
      .absolute
      .path;
  if (f.startsWith('$systemDir${Platform.pathSeparator}')) return; // programs/system/**

  throw CompileError(
    "-mode(system) is confined to the primitive layer: only the root self.glp "
    "and modules under programs/system/ may declare it. '$filePath' is an "
    "application module — remove the directive and reach runtime functionality "
    "by calling a programs/system/ export.",
    module.line,
    module.column,
    phase: 'loader',
  );
}

/// Rule B: no definition and no call, anywhere in the module, of a procedure
/// whose name is a quoted underscore-prefixed constant.
///
/// The positions checked are exactly the ones the rule names. A procedure
/// declaration and a clause head are definition position; a guard predicate and
/// a body goal are call position. Term arguments are data and are not checked —
/// that is the whole of the 2026-07-31 narrowing.
///
/// The declaration is checked as well as the head because `builtinProcedures`
/// now lists every kernel, so the parser admits a clause-less declaration of one
/// in any module; without this a user module could declare `'_add'/3` and never
/// be caught.
void _checkNoReservedNames(Module module) {
  for (final decl in module.procDeclarations) {
    _checkName(decl.name, decl.line, decl.column, 'declares');
  }
  for (final proc in module.procedures) {
    for (final clause in proc.clauses) {
      _checkName(clause.head.functor, clause.head.line, clause.head.column,
          'defines');
      for (final g in clause.guards ?? const <Guard>[]) {
        _checkName(g.predicate, g.line, g.column, 'calls');
      }
      for (final goal in clause.body ?? const <Goal>[]) {
        _checkGoal(goal);
      }
    }
  }
}

/// A goal's called name, through the wrappers that hide it ([calledGoals]):
/// `RemoteGoal`'s own functor is `#` and `SpawnGoal`'s is `@`, so checking the
/// wrapper alone would miss `m # '_add'(...)` and `'_add'(...)@a`.
void _checkGoal(Goal goal) {
  for (final g in calledGoals(goal)) {
    _checkName(g.functor, g.line, g.column, 'calls');
  }
}

/// True if [name] is admitted only to the primitive layer. An unquoted name
/// beginning with an underscore is an anonymous variable, so a procedure name
/// that begins with one was written as a quoted constant.
bool _isPrimitiveLayerName(String name) => name.startsWith('_');

void _checkName(String name, int line, int column, String what) {
  if (!_isPrimitiveLayerName(name)) return;
  throw CompileError(
    "'$name' is a primitive-layer procedure name: a module that does not "
    "declare -mode(system) neither defines nor calls a procedure whose name is "
    "a quoted underscore-prefixed constant, and this module $what one. Call a "
    "programs/system/ export instead, or move the code into the primitive layer "
    "and declare -mode(system) (permitted only in the root self.glp and "
    "programs/system/). The prefix is unrestricted as data — as a message tag, "
    "or as a member of a type union.",
    line,
    column,
    phase: 'loader',
  );
}

/// The root's predicates that send a term to an agent.  The runtime posts
/// `send_to_net/1` on the network output stream of `agent/2`, and spawns
/// `global_send/3` for a link; no program calls them.
const Set<String> networkOutputPredicates = {'send_to_net/1', 'global_send/3'};

/// What to say of a goal of [sig], one of [networkOutputPredicates].
String networkOutputRefusal(String sig) =>
    '$sig is called by the runtime: a program sends a message to agent Q by '
    'writing msg(Q, T) on the output stream of its network channel, the '
    'second argument of agent/2 (TGLP, "Type-Compatible Attestation Between '
    'Agents")';

/// Refuses body goal [goal] of a clause of [module], resolved in the module's
/// scope, where it calls one of [networkOutputPredicates]: "A program sends a
/// cold call only by writing msg(Q, T) on the output stream of this channel:
/// it has no goal of send_to_net or global_send" (TGLP modules.tex,
/// "Type-Compatible Attestation Between Agents").  A procedure of the
/// program's own with such a name resolves to its module and is another
/// procedure.  A module in system mode is of the primitive layer.
void enforceNetworkOutput(Module module, Goal goal) {
  if (module.compileMode == CompileMode.system) return;
  for (final g in calledGoals(goal)) {
    for (final sig in networkOutputPredicates) {
      if ('${g.functor}/${g.arity}' != rootRenamed(sig)) continue;
      throw CompileError(networkOutputRefusal(sig), g.line, g.column,
          phase: 'loader');
    }
  }
}
