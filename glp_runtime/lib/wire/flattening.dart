/// Deterministic flattening + source identity h(M).
///
/// Normative source: the IGLP paper appendix `app:code-format`, §cf-flattening.
/// The flattened source of a project — the preimage of h(M) — is the canonical
/// print of the linked, pruned program: discovered, type-checked, renamed,
/// resolved, and pruned to the procedures reachable from the root's exported
/// entry points (the DCE step), then printed canonically. h(M) = SHA-256 of the
/// print bytes.
///
/// Canonical print: UTF-8, LF line ends, no comments, one declaration or clause
/// per line. Order: (i) the reachable type definitions, lexicographically by
/// name; (ii) the exported procedure declarations, lexicographically by name
/// then arity; (iii) the procedures, lexicographically by renamed name then
/// arity — within a procedure, clauses keep source order (semantic). Procedure
/// order is not semantic and is fixed by sorting.
///
/// The root `self.glp` is a module of every program, the first link of its
/// chain (TGLP modules.tex, Compilation, first step), so its procedures that the
/// entry points reach and its type definitions are printed with the program's
/// own, the procedures under the names the renaming gave them; until
/// 2026-10-04 they were left out as ambient. The type definitions printed are
/// those the reachable procedures' declarations reference, and those that
/// these reference in turn, from self.glp files outside the program's tree
/// among them (IGLP 9c605b3, "Deterministic Flattening"; [reachableTypeDefs]);
/// until 2026-11-07 every type definition of the program was printed.
library;

import 'dart:convert';
import 'dart:typed_data';
import 'package:crypto/crypto.dart' as crypto;
import 'package:glp_runtime/compiler/ast.dart';
import 'package:glp_runtime/compiler/glp_printer.dart';
import 'package:glp_runtime/compiler/program_linker.dart';
import 'package:glp_runtime/analysis/type_checker/type_ast.dart';

/// The canonical print of a linked, pruned program.
String canonicalPrint({
  required Program program,
  required List<ProcDecl> procDeclarations,
  required List<TypeDef> typeDefs,
}) {
  final lines = <String>[];

  // (i) Type definitions, lexicographically by name, then by the number of
  // parameters, a type being named by the two ([typeKey]).
  final tds = [...typeDefs]..sort((a, b) {
      final c = a.name.compareTo(b.name);
      return c != 0 ? c : a.typeParams.length.compareTo(b.typeParams.length);
    });
  for (final td in tds) {
    lines.add(_printTypeDef(td));
  }

  // (ii) Exported procedure declarations, lexicographically by name then arity.
  final exported = procDeclarations.where((d) => d.exported).toList()
    ..sort((a, b) {
      final c = a.name.compareTo(b.name);
      return c != 0 ? c : a.arity.compareTo(b.arity);
    });
  for (final d in exported) {
    lines.add(_printProcDecl(d));
  }

  // (iii) Procedures, lexicographically by renamed name then arity; clauses in
  // source order.
  final printer = GlpPrinter();
  final procs = [...program.procedures]
    ..sort((a, b) {
      final c = a.name.compareTo(b.name);
      return c != 0 ? c : a.arity.compareTo(b.arity);
    });
  for (final p in procs) {
    for (final clause in p.clauses) {
      lines.add(printer.printClause(clause));
    }
  }

  // LF line ends, one declaration/clause per line, trailing newline.
  return '${lines.join('\n')}\n';
}

/// SHA-256 of the canonical print bytes — the source identity h(M).
Uint8List hashOfPrint(String canonical) => hashOfBytes(utf8.encode(canonical));

/// SHA-256 of [bytes], a canonical print already in UTF-8.
Uint8List hashOfBytes(List<int> bytes) =>
    Uint8List.fromList(crypto.sha256.convert(bytes).bytes);

/// Flatten a project on disk: discover, type-check, link, prune (DCE), print
/// canonically, and hash. Returns the canonical print and h(M).
({String print, Uint8List hM}) flattenProject(
  String projectDir, {
  required String rootSelfGlpPath,
}) {
  // The root self.glp at [rootSelfGlpPath] is a module of the program and the
  // first layer of every module's scope (program_linker.dart, rootModuleOf;
  // module_hierarchy.dart, buildAncestorScope): nothing is installed for the
  // process.
  final modules =
      discoverProgram(projectDir, rootSelfGlpPath: rootSelfGlpPath);
  // checkedLinkedProgram type-checks and applies the five linking steps,
  // including step-5 DCE, so program.procedures is the reachable set.
  final linked = checkedLinkedProgram(modules, rootDir: projectDir);
  // The type definitions the reachable procedures' declarations reference,
  // and those these reference in turn, the root self.glp's among them, each
  // name the one the entry module's scope resolves where that is one reached
  // ([programTypeDefs], [reachableTypeDefs]).
  final typeDefs = reachableTypeDefs(
      modules, linked, programTypeDefs(modules, rootDir: projectDir));
  final print = canonicalPrint(
    program: linked.program,
    procDeclarations: linked.procDeclarations,
    typeDefs: typeDefs.values.toList(),
  );
  return (print: print, hM: hashOfPrint(print));
}

String _printTypeDef(TypeDef td) {
  final params =
      td.typeParams.isNotEmpty ? '(${td.typeParams.join(', ')})' : '';
  final alts = td.alternatives.map((a) => a.toString()).join(' ; ');
  return '${td.name}$params ::= $alts.';
}

String _printProcDecl(ProcDecl d) {
  final args = d.argTypes.map((t) => t.toString()).join(', ');
  final prefix = d.exported ? 'exported ' : '';
  return '${prefix}procedure${_printTypeParams(d)} ${d.name}($args).';
}

/// A declaration's type-parameter list, as the source writes it after the
/// keyword (parameterized-types.tex, "Parameterised Procedure Declarations"),
/// and empty where it names none.
///
/// The print must denote the declaration it printed: `Parser.parseInterface`
/// reads this text back, and a parameter dropped from it returns an undefined
/// type name, which a declaration naming no parameters is refused for
/// (parameterized-types.tex, "Declaration parameters"). No identity turns on
/// it — the identity is the hash of the automaton, and a parameterised
/// declaration carries none at all (Implementation Notes, "The tables").
String _printTypeParams(ProcDecl d) =>
    d.typeParams.isNotEmpty ? '(${d.typeParams.join(', ')})' : '';

/// The declaration text an artefact's interface table carries for one export
/// (§5, interface table: "per export a string name, clen arity, and string
/// declaration text").
///
/// Printed as an `exported procedure` whatever the declaration's own visibility
/// flag says: every entry of the interface table is an export. The linker keeps
/// a single-module program's own declarations bare and unflagged, so the flag is
/// not a reliable witness of what the table already asserts.
String exportDeclarationText(ProcDecl d) {
  final args = d.argTypes.map((t) => t.toString()).join(', ');
  return 'exported procedure${_printTypeParams(d)} ${d.name}($args).';
}

/// The declaration text an artefact's interface table carries for an export
/// that is a guest's entry, declared as the instance of [template], a
/// parameterised declaration D of an ancestor scope: the entry's own
/// declaration ([exportDeclarationText]) followed by D's, unexported.
///
/// TGLP modules.tex, Dynamic Activation, "Opaque types": "A guest M whose
/// entry is the template D's instance at its type T records in its exports,
/// for its entry, the type identity of D⟨ι(T)⟩, and with it ι(T)."  The loader
/// derives the exported table from the interface text rather than taking it
/// shipped (Implementation Notes, "Deriving the exported table when the
/// artefact is read"), so the text carries D, from which the record is
/// derived with the rest ([interfaceTypeIdentityTables]).  An export with no
/// template carries its declaration alone, as before.
String entryTemplateDeclarationText(ProcDecl entry, ProcDecl template) {
  final args = template.argTypes.map((t) => t.toString()).join(', ');
  return '${exportDeclarationText(entry)}\n'
      'procedure${_printTypeParams(template)} ${template.name}($args).';
}

/// The type-definition string an artefact's interface table carries: the type
/// definitions reachable from [exportDecls], in canonical print, one per line,
/// lexicographically by type name (§5, interface table; §6 order (i)).
///
/// Reachability is the transitive closure over the exported declarations'
/// argument types: a type named in an export, every type named in that type's
/// alternatives, and so on, each type taken by its name and its number of
/// parameters ([typeKey]), the key of [typeDefs]. A name with no definition in [typeDefs] contributes
/// nothing: the primitive types (`Integer`, `Real`, `String`, `Module`,
/// `MutualRef`), which are the language's and built into every runtime, and a
/// parameterized definition's own parameters.  The root `self.glp`'s types
/// (`Stream`, `Channel`, …) are the program's, the root being a module of it,
/// and are carried where an export reaches them; until 2026-10-04 they were
/// left out as ambient.
String interfaceTypeDefsText({
  required Iterable<ProcDecl> exportDecls,
  required Map<String, TypeDef> typeDefs,
}) {
  final pending = <String>[];
  for (final d in exportDecls) {
    for (final t in d.argTypes) {
      _collectTypeNames(t, pending);
    }
  }

  final reached = <String, TypeDef>{};
  while (pending.isNotEmpty) {
    final key = pending.removeLast();
    if (reached.containsKey(key)) continue;
    final td = typeDefs[key];
    if (td == null) continue; // a primitive type or a parameter
    reached[key] = td;
    for (final alt in td.alternatives) {
      _collectTypeNames(alt, pending);
    }
  }

  if (reached.isEmpty) return '';
  final tds = reached.values.toList()
    ..sort((a, b) {
      final c = a.name.compareTo(b.name);
      return c != 0 ? c : a.typeParams.length.compareTo(b.typeParams.length);
    });
  return '${tds.map(_printTypeDef).join('\n')}\n';
}

/// Append every named type referenced anywhere in [expr] to [out], by its name
/// and its number of arguments ([typeKey]).
void _collectTypeNames(TypeExpr expr, List<String> out) {
  if (expr is TypeRef) {
    out.add(typeKey(expr.name, expr.typeArgs.length));
    for (final a in expr.typeArgs) {
      _collectTypeNames(a, out);
    }
  } else if (expr is StructAlt) {
    for (final a in expr.args) {
      _collectTypeNames(a, out);
    }
  } else if (expr is ListConsAlt) {
    _collectTypeNames(expr.head, out);
    _collectTypeNames(expr.tail, out);
  } else if (expr is DiffListAlt) {
    _collectTypeNames(expr.content, out);
    _collectTypeNames(expr.hole, out);
  }
  // ConstantAlt, ListNilAlt and PrimitiveModeAlt name no type.
}
