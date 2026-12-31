// lib/analysis/type_checker/type_ast.dart
//
// AST nodes for GLP type declarations following Yardeni-Shapiro.
// Types are first-class syntactic elements parsed alongside clauses.

import '../../compiler/ast.dart' as ast show Clause;
import 'moded_term.dart' show sameConstant;

/// Base class for type expressions
abstract class TypeExpr {
  final int line;
  final int column;

  TypeExpr(this.line, this.column);
}

/// Extension to extract common properties from TypeExpr subclasses
/// that can appear in procedure argument positions (TypeRef or PrimitiveModeAlt)
extension ProcArgTypeExpr on TypeExpr {
  /// Whether this type expression represents an input (consume) mode.
  /// - TypeRef with isInput=true (T?) → true
  /// - PrimitiveModeAlt with isInput=true (_?) → true
  /// - Otherwise → false
  bool get isInputMode {
    if (this is TypeRef) return (this as TypeRef).isInput;
    if (this is PrimitiveModeAlt) return (this as PrimitiveModeAlt).isInput;
    return false;
  }
}

/// Reference to a named type: Nat, List, Number, String, Any
/// Optionally with input mode annotation (Type?)
/// Optionally with type arguments for parameterized types: Stream(Integer)
class TypeRef extends TypeExpr {
  final String name;
  final bool isInput;  // true if Type?, false if Type
  final List<TypeExpr> typeArgs;  // e.g., [TypeRef('Integer')] for Stream(Integer), [] for simple refs

  TypeRef(this.name, int line, int column, {this.isInput = false, this.typeArgs = const []})
      : super(line, column);

  bool get isParameterized => typeArgs.isNotEmpty;

  /// The dual of this reference: the same type with its mode inverted (TGLP,
  /// the dual of a type).  Returns a new TypeRef with inverted mode
  TypeRef dual() => TypeRef(name, line, column, isInput: !isInput, typeArgs: typeArgs);

  @override
  String toString() {
    final argsStr = typeArgs.isNotEmpty ? '(${typeArgs.join(', ')})' : '';
    return isInput ? '$name$argsStr?' : '$name$argsStr';
  }

  /// The primitive types (not defined via ::=, implemented by the runtime).
  /// TGLP sec:type-declarations: "The primitive types are Integer, Real, String,
  /// Module and, for each type X, MutualRef(X), an opaque handle on the tail of
  /// a Stream(X), through which mwm/2 appends in constant time."
  /// `MutualRef(X)` has a parameter, so it is in [primitiveTypeTemplates] and
  /// not here.  Number, Constant and Exp are NOT here — they are unions defined
  /// in the root self.glp.
  ///
  /// `Opaque` is among them as a name every scope knows and none defines: the
  /// union of all opaque types, "built into the type checker: a program can
  /// only pass a term of it on" (GLP-Spec appendix-guards.tex, "Predefined
  /// types"; TGLP parameterized-types.tex, Definition "Opaque Type").  It is
  /// no primitive of the runtime --- no term is of it but a term of an opaque
  /// type --- and [DFAState.isPrimitiveType] does not count it.
  ///
  /// `Term` is among them likewise: the built-in type of every produced term,
  /// `Term?` of every consumed one (TGLP typed-glp.tex, "Type Declarations";
  /// [termType]).  No primitive of the runtime either, and
  /// [DFAState.isPrimitiveType] does not count it.
  static const builtins = {
    'Integer', 'Real', 'String', 'Module', opaqueUnion, termType,
  };

  /// The built-in type `Term` (TGLP typed-glp.tex, "Type Declarations"): "the
  /// type of every produced term: it is defined as by a rule Term ::= Integer
  /// ; Real ; String ; Module ; f(Term, ..., Term), with an alternative for
  /// every functor f of every arity n >= 1.  Its dual Term? is the type of
  /// every consumed term."
  static const termType = 'Term';

  /// The built-in type `Opaque`, the union of all opaque types (TGLP
  /// parameterized-types.tex, Definition "Opaque Type": "a state with no
  /// outgoing transitions, distinct from the wildcard and from every opaque
  /// type, matched by itself and by every opaque type, and by nothing else").
  static const opaqueUnion = 'Opaque';

  /// The primitive types whose terms are constants (TGLP
  /// typed-constant-readers.tex, the constant types).  `MutualRef(X)` is a
  /// primitive and is not one of these.
  static const constantPrimitives = {'Integer', 'Real', 'String', 'Module'};

  @override
  bool operator ==(Object other) =>
      other is TypeRef && other.name == name && other.isInput == isInput &&
      listEquals(other.typeArgs, typeArgs);

  @override
  int get hashCode => Object.hash(name, isInput, Object.hashAll(typeArgs));
}

/// The name of the primitive type `MutualRef(X)` (TGLP sec:type-declarations).
const String mutualRefTypeName = 'MutualRef';

/// The functor of the one transition pair of a `MutualRef(X)` state
/// ([primitiveTypeTemplates]).  No term has it at a position of the type:
/// "a mutual reference term" is the runtime's (well_typed_term.dart).
const String mutualRefFunctor = r'$mutual_ref';

/// The primitive types that have a parameter: `MutualRef(X)`, for each type X
/// (TGLP sec:type-declarations).  The checker has it as the type
/// `MutualRef(X) ::= $mutual_ref(X, X?)`, so an instance is expanded, named,
/// printed and compared as any instance is, and X at both modes gives the
/// subtyping of the paper: `MutualRef(S)` is a subtype of `MutualRef(T)` only
/// if S and T are one type.  A primitive cannot be redefined, so these win over
/// a definition of the same name in a scope.
final Map<String, TypeDef> primitiveTypeTemplates = Map.unmodifiable({
  mutualRefTypeName: TypeDef(
      mutualRefTypeName,
      [
        StructAlt(mutualRefFunctor,
            [TypeRef('X', 0, 0), TypeRef('X', 0, 0, isInput: true)], 0, 0)
      ],
      0,
      0,
      typeParams: const ['X']),
});

/// The type name [name] as a program writes it: `MutualRef(Stream(Msg))` for
/// the expanded name `MutualRef<Stream<Msg>>`.
String typeNameAsWritten(String name) =>
    name.replaceAll('<', '(').replaceAll('>', ')').replaceAll(',', ', ');

/// Whether [a] and [b] have the same elements in the same order, by `==`.
bool listEquals<T>(List<T> a, List<T> b) {
  if (a.length != b.length) return false;
  for (int i = 0; i < a.length; i++) {
    if (a[i] != b[i]) return false;
  }
  return true;
}

/// [expr] rebuilt with [leaf] applied to each node that is not a structure, a
/// list cell or a difference list: a type reference, a wildcard, a constant
/// or the empty list.  A structure, a list cell and a difference list are
/// rebuilt at their own positions over their rewritten arguments; a type
/// reference is handed to [leaf] with its type arguments as they are, so a
/// walker that descends into them does so itself.
TypeExpr mapTypeExpr(TypeExpr expr, TypeExpr Function(TypeExpr) leaf) {
  if (expr is StructAlt) {
    return StructAlt(
        expr.functor,
        [for (final a in expr.args) mapTypeExpr(a, leaf)],
        expr.line,
        expr.column);
  }
  if (expr is ListConsAlt) {
    return ListConsAlt(mapTypeExpr(expr.head, leaf),
        mapTypeExpr(expr.tail, leaf), expr.line, expr.column);
  }
  if (expr is DiffListAlt) {
    return DiffListAlt(mapTypeExpr(expr.content, leaf),
        mapTypeExpr(expr.hole, leaf), expr.line, expr.column);
  }
  return leaf(expr);
}

/// Whether [pred] holds of some node of [expr] that is not a structure, a
/// list cell or a difference list, those being walked into their arguments
/// in order; a type reference is handed to [pred] with its type arguments as
/// they are ([mapTypeExpr]).
bool anyTypeExpr(TypeExpr expr, bool Function(TypeExpr) pred) {
  if (expr is StructAlt) return expr.args.any((a) => anyTypeExpr(a, pred));
  if (expr is ListConsAlt) {
    return anyTypeExpr(expr.head, pred) || anyTypeExpr(expr.tail, pred);
  }
  if (expr is DiffListAlt) {
    return anyTypeExpr(expr.content, pred) || anyTypeExpr(expr.hole, pred);
  }
  return pred(expr);
}

/// A constant alternative in a type: 0, [], foo
class ConstantAlt extends TypeExpr {
  final Object value;  // String (atom), int, or double
  
  ConstantAlt(this.value, int line, int column) : super(line, column);
  
  @override
  String toString() => value.toString();
}

/// A structure alternative: s(Nat), tree(Nat, Tree, Tree)
class StructAlt extends TypeExpr {
  final String functor;
  final List<TypeExpr> args;
  
  StructAlt(this.functor, this.args, int line, int column) : super(line, column);
  
  int get arity => args.length;
  
  @override
  String toString() => '$functor(${args.join(', ')})';
}

/// Empty list alternative: []
class ListNilAlt extends TypeExpr {
  ListNilAlt(int line, int column) : super(line, column);
  
  @override
  String toString() => '[]';
}

/// List cons alternative: [Head | Tail]
class ListConsAlt extends TypeExpr {
  final TypeExpr head;
  final TypeExpr tail;

  ListConsAlt(this.head, this.tail, int line, int column) : super(line, column);

  @override
  String toString() => '[$head | $tail]';
}

/// Primitive mode type alternative: _ (output) or _? (input)
/// Used in type definitions like: Any ::= _ ; _?.
class PrimitiveModeAlt extends TypeExpr {
  final bool isInput;  // false = _ (output), true = _? (input)

  PrimitiveModeAlt(this.isInput, int line, int column) : super(line, column);

  @override
  String toString() => isInput ? '_?' : '_';
}

/// Difference list alternative: List \ List?
/// Used for DiffList type: DiffList ::= List \ List?.
class DiffListAlt extends TypeExpr {
  final TypeExpr content;  // The content list
  final TypeExpr hole;     // The hole/tail

  DiffListAlt(this.content, this.hole, int line, int column) : super(line, column);

  @override
  String toString() => '$content \\ $hole';
}

/// A type definition: TypeName ::= alt1 ; alt2 ; ... .
/// Parameterized types have non-empty typeParams: Stream(X) ::= [] ; [X | Stream(X)].
class TypeDef {
  final String name;
  final List<String> typeParams;  // e.g., ['X'] for Stream(X), [] for monomorphic
  final List<TypeExpr> alternatives;
  final int line;
  final int column;

  TypeDef(this.name, this.alternatives, this.line, this.column, {this.typeParams = const []});

  bool get isParameterized => typeParams.isNotEmpty;

  /// This definition with [f] applied to each alternative, under [name]
  /// where one is given and its own name otherwise; its parameters and
  /// position kept.
  TypeDef mapAlternatives(TypeExpr Function(TypeExpr) f, {String? name}) =>
      TypeDef(name ?? this.name, [for (final alt in alternatives) f(alt)],
          line, column,
          typeParams: typeParams);

  @override
  String toString() => '$name ::= ${alternatives.join(' ; ')}.';
}

/// A procedure declaration: procedure name(Type1, Type2, ...).
///
/// Argument types can be:
/// - TypeRef: a named type reference (e.g., Nat, Stream?)
/// - PrimitiveModeAlt: a primitive type directly (e.g., _, _?)
///
/// Parameterized procedure declarations have non-empty typeParams:
///   procedure gethead(Stream(X)?, X).  → typeParams: ['X']
/// These are templates instantiated per call site by the type checker.
class ProcDecl {
  final String name;
  final List<TypeExpr> argTypes;  // TypeRef or PrimitiveModeAlt
  final List<String> typeParams;  // e.g., ['X'] for parameterized proc decls, [] for monomorphic
  final int line;
  final int column;
  final bool isBuiltin;  // True if implemented in Dart runtime (no GLP clauses)
  final bool exported;   // True if declared with 'exported procedure'
  final bool imported;   // True if declared with 'imported procedure'
  final String? modulePath;  // For imported procedures: module path (e.g., 'social' or 'ui#actors'), null for ancestor scope

  ProcDecl(this.name, this.argTypes, this.line, this.column, {this.typeParams = const [], this.isBuiltin = false, this.exported = false, this.imported = false, this.modulePath});

  bool get isParameterized => typeParams.isNotEmpty;

  int get arity => argTypes.length;

  String get key => '$name/$arity';

  /// Key for TypeEnvironment lookup, including module path for imported procedures.
  /// - Local/exported: 'factorial/2'
  /// - Imported with path: 'math#factorial/2'
  /// - Imported from ancestor (no path): 'factorial/2'
  String get qualifiedKey => '$qualifiedName/$arity';

  /// Get the mode for argument at index i (true = input mode)
  bool isInputArg(int i) {
    final arg = argTypes[i];
    if (arg is TypeRef) return arg.isInput;
    if (arg is PrimitiveModeAlt) return arg.isInput;
    return false;
  }

  /// This declaration with [f] applied to each argument type, everything
  /// else kept.
  ProcDecl mapArgTypes(TypeExpr Function(TypeExpr) f) => ProcDecl(
        name,
        [for (final t in argTypes) f(t)],
        line,
        column,
        typeParams: typeParams,
        isBuiltin: isBuiltin,
        exported: exported,
        imported: imported,
        modulePath: modulePath,
      );

  /// The visibility prefix for this declaration
  String get _visibilityPrefix {
    if (exported) return 'exported ';
    if (imported) return 'imported ';
    return '';
  }

  /// The full qualified name (with module path for imported procedures)
  String get qualifiedName {
    if (modulePath != null) return '$modulePath#$name';
    return name;
  }

  @override
  String toString() => '${_visibilityPrefix}procedure $qualifiedName(${argTypes.join(', ')}).';
}

/// The expansion instance [name], `T<A1,...,An>` (param_expansion.dart,
/// `expandedName`), with every argument [rename] renames replaced by its
/// value, nested instances through, an argument's input mark `?` kept: the
/// name the expansion of `T(A1',...,An')` gives the template at the renamed
/// arguments.  A name with no `<` is returned as it is.
String renameInstanceName(String name, Map<String, String> rename) {
  final lt = name.indexOf('<');
  if (lt < 0 || !name.endsWith('>')) return name;
  final body = name.substring(lt + 1, name.length - 1);
  final args = <String>[];
  var depth = 0, start = 0;
  for (var i = 0; i < body.length; i++) {
    final c = body[i];
    if (c == '<') {
      depth++;
    } else if (c == '>') {
      depth--;
    } else if (c == ',' && depth == 0) {
      args.add(body.substring(start, i).trim());
      start = i + 1;
    }
  }
  if (start < body.length) args.add(body.substring(start).trim());
  String one(String a) {
    final input = a != '_?' && a.endsWith('?');
    final bare = input ? a.substring(0, a.length - 1) : a;
    final renamed = bare.contains('<')
        ? renameInstanceName(bare, rename)
        : (rename[bare] ?? bare);
    return input ? '$renamed?' : renamed;
  }
  return '${name.substring(0, lt)}<${args.map(one).join(',')}>';
}

/// [expr] with every type name in [rename] replaced by its value, in the name
/// of a reference and in its type arguments, through every constructor. A
/// name in [typeParams] is a type parameter, names no type and is left alone.
TypeExpr renameTypeRefs(
        TypeExpr expr, Map<String, String> rename, Set<String> typeParams) =>
    mapTypeExpr(expr, (e) {
      if (e is TypeRef) {
        final args = [
          for (final a in e.typeArgs) renameTypeRefs(a, rename, typeParams)
        ];
        final name = typeParams.contains(e.name)
            ? e.name
            : (rename[e.name] ?? e.name);
        return TypeRef(name, e.line, e.column,
            isInput: e.isInput, typeArgs: args);
      }
      return e; // ConstantAlt, ListNilAlt, PrimitiveModeAlt: no type name
    });

/// Whether two type definitions are the same text: the same parameters and
/// the same alternatives in order, positions aside.
bool sameTypeDef(TypeDef a, TypeDef b) {
  if (a.typeParams.length != b.typeParams.length) return false;
  for (var i = 0; i < a.typeParams.length; i++) {
    if (a.typeParams[i] != b.typeParams[i]) return false;
  }
  if (a.alternatives.length != b.alternatives.length) return false;
  for (var i = 0; i < a.alternatives.length; i++) {
    if (!sameTypeExpr(a.alternatives[i], b.alternatives[i])) return false;
  }
  return true;
}

/// Whether two type expressions are the same text, positions aside.
bool sameTypeExpr(TypeExpr a, TypeExpr b) {
  if (a is TypeRef) {
    if (b is! TypeRef || a.name != b.name || a.isInput != b.isInput) {
      return false;
    }
    if (a.typeArgs.length != b.typeArgs.length) return false;
    for (var i = 0; i < a.typeArgs.length; i++) {
      if (!sameTypeExpr(a.typeArgs[i], b.typeArgs[i])) return false;
    }
    return true;
  }
  if (a is PrimitiveModeAlt) {
    return b is PrimitiveModeAlt && a.isInput == b.isInput;
  }
  // 1 and 1.0 are distinct constants, an Integer and a Real (GLP paper 3620eeb,
  // appendix-guards.tex; GLP #11 Cowork, Code_inbox 2026-11-03 16:40 UTC, item
  // 3), so they are compared as sameConstant compares them, not by ==.
  if (a is ConstantAlt) return b is ConstantAlt && sameConstant(a.value, b.value);
  if (a is ListNilAlt) return b is ListNilAlt;
  if (a is ListConsAlt) {
    return b is ListConsAlt &&
        sameTypeExpr(a.head, b.head) &&
        sameTypeExpr(a.tail, b.tail);
  }
  if (a is StructAlt) {
    if (b is! StructAlt || a.functor != b.functor) return false;
    if (a.args.length != b.args.length) return false;
    for (var i = 0; i < a.args.length; i++) {
      if (!sameTypeExpr(a.args[i], b.args[i])) return false;
    }
    return true;
  }
  if (a is DiffListAlt) {
    return b is DiffListAlt &&
        sameTypeExpr(a.content, b.content) &&
        sameTypeExpr(a.hole, b.hole);
  }
  return false;
}

/// A layer of a scope: one self.glp, or one module, merged into it
/// (module_hierarchy.dart, mergeModuleIntoScope), with the clauses of the
/// procedures it defines, by "name/arity".  [env] is the scope as it stands
/// with the layer merged, the scope its procedures were declared in, in which
/// their parametricity is decided once ([certified], type_checker.dart,
/// scopeProcedureIsParametric) for every scope built over the layer.
class ScopeLayer {
  final Map<String, List<ast.Clause>> clauses;
  late final TypeEnvironment env;

  /// The layer's parameterised procedures certified parametrically
  /// well-typed, decided the first time one is asked about.
  Set<String>? certified;

  /// Whether the layer is being certified now.
  bool certifying = false;

  ScopeLayer(this.clauses);
}

/// The type environment: all type definitions and procedure declarations in a module
class TypeEnvironment {
  final Map<String, TypeDef> types;
  final Map<String, ProcDecl> procedures;  // keyed by "name/arity"
  /// Parameterized procedure declaration templates, keyed by "name/arity".
  /// Used for call-site type parameter inference.
  final Map<String, ProcDecl> paramProcDecls;
  /// Parameterized type templates from root scope/ancestors.
  /// Passed to downstream expansions so they can expand references
  /// to templates defined in ancestor scopes.
  final Map<String, TypeDef> typeTemplates;
  /// The scope each type in [types] was defined in: the label its layer was
  /// merged under ([merge]'s `label`), and so the prefix it is kept under once
  /// a nearer scope defines its name ([shadowedBy]). A type with no entry came
  /// in unlabelled and is kept under `outer:`.
  final Map<String, String> typeOrigins;

  /// The layer of the scope that defines each procedure, by "name/arity" ---
  /// the root self.glp, each enclosing self.glp, each module merged in --- a
  /// later layer's shadowing an earlier one's of the same key (TGLP
  /// modules.tex, Definition "Root, Scope": the scope of M is
  /// `Π ⊔ d_1.self ⊔ ... ⊔ d_k.self`).  The layers are the scope's, carried
  /// with its types and declarations and passed in with them: the partial
  /// evaluator unfolds a defined guard of the scope by its unit clause
  /// (GLP-Spec appendix-guards.tex, "Defined guard predicates"), and a call to
  /// a parameterised procedure of the scope is left open only where that
  /// procedure is parametrically well-typed (TGLP
  /// appendix-implementation-notes.tex, "The instantiation of a call"), which
  /// its clauses decide in the scope its layer was declared in
  /// ([ScopeLayer]).  Until 2026-10-04 the root self.glp's clauses were read
  /// from a source the engine set once for the whole process.
  final Map<String, ScopeLayer> scopeLayers;

  /// The clauses of the procedures the scope's layers define, by "name/arity"
  /// ([scopeLayers]).
  Map<String, List<ast.Clause>> get scopeClauses => {
        for (final e in scopeLayers.entries)
          if (e.value.clauses[e.key] != null) e.key: e.value.clauses[e.key]!
      };

  /// The environment this one extends, where it was made as that one's
  /// types and declarations with a few more --- the probe of a call, the
  /// instantiation of a parameterised procedure, a declaration inferred in
  /// abstract types --- so that its program DFA is built as a layer over the
  /// base's, the added types and declarations alone built anew
  /// (program_dfa.dart, buildProgramDFA).  Null for an environment built
  /// from a module.
  final TypeEnvironment? base;

  TypeEnvironment(this.types, this.procedures, {
      Map<String, ProcDecl>? paramProcDecls,
      this.typeTemplates = const {},
      this.typeOrigins = const {},
      this.scopeLayers = const {},
      this.base,
  }) : paramProcDecls = paramProcDecls ?? {};

  /// This environment with maps of its own, its layers shared: a scope one
  /// check may add a type to (the meet of two types, meet.dart) without the
  /// other scopes built over the same layers seeing it.
  TypeEnvironment copy() => TypeEnvironment(
        Map.of(types),
        Map.of(procedures),
        paramProcDecls: Map.of(paramProcDecls),
        typeTemplates: Map.of(typeTemplates),
        typeOrigins: Map.of(typeOrigins),
        scopeLayers: scopeLayers,
      );

  factory TypeEnvironment.empty() => TypeEnvironment({}, {});

  /// The merge `E ⊔ E'` of TGLP Definition "Root, Scope", [other] being `E'`:
  /// its definitions shadow this environment's by name.
  ///
  /// A type name both define is two types --- "two same-named types defined
  /// in them are two types, which one flat namespace would otherwise make one,
  /// checking a module against a definition it cannot see" (TGLP
  /// "Compilation", third step) --- and a declaration's types are those of the
  /// scope it was declared in. So this environment's definition of the name is
  /// not dropped: it is kept under `<origin>:T`, every reference to it in this
  /// environment's types, declarations and templates is rewritten to that
  /// name ([shadowedBy]), and [other]'s definition takes the bare name.
  /// [label] is the scope [other]'s types are recorded as defined in.
  ///
  /// Until 2026-09-18 the merge was a flat overwrite, so the root `self.glp`'s
  /// `procedure authorise_link(GlobalName?, Answer?)` read a descendant's
  /// `Answer` wherever one was defined, and `social/graph/core/agent.glp`'s
  /// `authorise_link(L, authorise)` was rejected against
  /// `social/graph/self.glp`'s `Answer` (IGLP, 2026-09-18).
  TypeEnvironment merge(TypeEnvironment other, {String? label}) {
    final kept = shadowedBy(other);
    return TypeEnvironment(
      {...kept.types, ...other.types},
      {...kept.procedures, ...other.procedures},
      paramProcDecls: {...kept.paramProcDecls, ...other.paramProcDecls},
      typeTemplates: {...kept.typeTemplates, ...other.typeTemplates},
      typeOrigins: {...kept.typeOrigins, ...other.originsUnder(label)},
      scopeLayers: {...scopeLayers, ...other.scopeLayers},
    );
  }

  /// [typeOrigins] with every type of this environment that has no origin
  /// recorded under [label]; [typeOrigins] itself when [label] is null.
  Map<String, String> originsUnder(String? label) => label == null
      ? typeOrigins
      : {for (final t in types.keys) t: typeOrigins[t] ?? label};

  /// This environment as it survives beside [winner], whose definitions take
  /// the bare names: each type both define --- as different definitions; two
  /// equal definitions are one type, type identity being structural, and
  /// either serves --- is kept under `<origin>:T`, and every reference to it
  /// in this environment's types, declarations and templates is rewritten to
  /// that name. [ownLabel] is the origin of a type of this environment that
  /// has none recorded. This environment itself when nothing is shadowed.
  TypeEnvironment shadowedBy(TypeEnvironment winner, {String? ownLabel}) {
    final rename = <String, String>{};
    final taken = <String>{...types.keys, ...winner.types.keys};
    // Whether two definitions differ can turn on a rename made here --- an
    // expansion instance `Stream<Answer>` of two different `Answer`s reads
    // the same until its `Answer` is rewritten --- so the set is closed by
    // iteration.
    var grew = true;
    while (grew) {
      grew = false;
      for (final name in types.keys) {
        if (rename.containsKey(name)) continue;
        // An expansion instance is named by its arguments, `Stream<Peers>`
        // the template Stream at the type named Peers.  Once an argument's
        // name is kept under `<origin>:T`, the instance is the template at
        // that type, and the bare name, `Stream<Peers>`, denotes the
        // template at the winner's: so the instance is renamed with its
        // arguments, `Stream<<origin>:Peers>`, the name an expansion of
        // `Stream(<origin>:Peers)` gives it, whether or not the winner
        // defines the bare name.  Until 2026-11-07 it kept the bare name
        // where the winner did not define it, and a module's call of a
        // parameterised procedure at its own Peers was checked against the
        // enclosing scope's Peers through the enclosing scope's
        // `Stream<Peers>`, which [materializeInstantiations] found already
        // defined (TGLP modules.tex, Compilation, fourth step: "every type
        // reference is resolved ... to the renamed type of the nearest scope
        // defining it"; programs/tests/nearest_type).
        if (name.contains('<')) {
          final derived = renameInstanceName(name, rename);
          if (derived != name) {
            var fresh = derived;
            if (taken.contains(fresh) || rename.containsValue(fresh)) {
              final origin = typeOrigins[name] ?? ownLabel ?? 'outer';
              fresh = '$origin:$name';
              for (var k = 2;
                  taken.contains(fresh) || rename.containsValue(fresh);
                  k++) {
                fresh = '$origin$k:$name';
              }
            }
            rename[name] = fresh;
            grew = true;
            continue;
          }
        }
        final theirs = winner.types[name];
        if (theirs == null) continue;
        if (sameTypeDef(_renameTypeDef(types[name]!, rename), theirs)) continue;
        final origin = typeOrigins[name] ?? ownLabel ?? 'outer';
        var fresh = '$origin:$name';
        for (var k = 2;
            taken.contains(fresh) || rename.containsValue(fresh);
            k++) {
          fresh = '$origin$k:$name';
        }
        rename[name] = fresh;
        grew = true;
      }
    }
    if (rename.isEmpty) return this;
    return TypeEnvironment(
      {
        for (final e in types.entries)
          rename[e.key] ?? e.key: _renameTypeDef(e.value, rename)
      },
      {
        for (final e in procedures.entries)
          e.key: _renameProcDecl(e.value, rename)
      },
      paramProcDecls: {
        for (final e in paramProcDecls.entries)
          e.key: _renameProcDecl(e.value, rename)
      },
      typeTemplates: {
        for (final e in typeTemplates.entries)
          e.key: _renameTypeDef(e.value, rename)
      },
      typeOrigins: {
        for (final e in typeOrigins.entries) rename[e.key] ?? e.key: e.value
      },
      scopeLayers: scopeLayers,
    );
  }

  static TypeDef _renameTypeDef(TypeDef td, Map<String, String> rename) {
    if (rename.isEmpty) return td;
    final params = td.typeParams.toSet();
    return td.mapAlternatives((alt) => renameTypeRefs(alt, rename, params),
        name: rename[td.name] ?? td.name);
  }

  static ProcDecl _renameProcDecl(ProcDecl d, Map<String, String> rename) {
    if (rename.isEmpty) return d;
    final params = d.typeParams.toSet();
    return d.mapArgTypes((t) => renameTypeRefs(t, rename, params));
  }
  
  /// Look up a type definition
  TypeDef? getType(String name) => types[name];
  
  /// Look up a procedure declaration
  ProcDecl? getProcedure(String name, int arity) => procedures['$name/$arity'];
  
  /// Check if a type name is defined (including built-ins)
  bool hasType(String name) => types.containsKey(name) || TypeRef.builtins.contains(name);

  /// Check if a procedure is defined
  bool hasProcedure(String name, int arity) => procedures.containsKey('$name/$arity');

  /// Add a type definition to the environment
  void addType(TypeDef typeDef) {
    types[typeDef.name] = typeDef;
  }

  /// Add a procedure declaration to the environment
  void addProcedure(ProcDecl procDecl) {
    procedures[procDecl.qualifiedKey] = procDecl;
  }

  @override
  String toString() {
    final sb = StringBuffer();
    for (final t in types.values) {
      sb.writeln(t);
    }
    for (final p in procedures.values) {
      sb.writeln(p);
    }
    return sb.toString();
  }
}
