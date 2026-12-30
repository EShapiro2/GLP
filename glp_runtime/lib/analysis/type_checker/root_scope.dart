// lib/analysis/type_checker/root_scope.dart
//
// Predefined type and procedure definitions for GLP.
// These are prepended to every module before parsing.
// A module may redefine any of them: the root self.glp is shadowable like any
// other scope (TGLP appendix-root-self.tex).
//
// Specification: TGLP appendix-root-self.tex (the root scope).  All type
// definitions, procedure declarations and unit clauses live in
// programs/self.glp and are loaded via the scope chain.

/// Names of the primitive types and the root self.glp's basic types.  A union
/// of them is a type definition and not a union alias, and a union alias keeps
/// a reference to one as it stands (type_environment_builder.dart,
/// _isUnionAlias and _resolveAliases).  Until 2026-10-02 they were also names a
/// module checked with no ancestor scope could not redefine; the root is
/// shadowable like any other scope (TGLP appendix-root-self.tex).
const Set<String> predefinedTypeNames = {
  'Integer',  // Primitive builtin
  'Real',     // Primitive builtin
  'String',   // Primitive builtin
  'Module',   // Primitive builtin
  'MutualRef', // Primitive builtin
  'Opaque',   // The union of all opaque types, built into the type checker
  'Number',   // Root self.glp union: Integer ; Real
  'Constant', // Root self.glp union: Number ; String ; Module
  'Exp',      // Root self.glp union: arithmetic expressions
  'Stream',   // Fundamental collection type
  'OpenStream', // Non-empty stream
};

/// Built-in goals that don't need type checking
/// - true, otherwise: 0-arity control, with no argument to check
/// Note: # (remote module call) is handled as RemoteGoal before the builtin check
///
/// `:=` is not one of them.  A goal `X := E` is checked against the root's
/// declaration `:=(Number, Exp?)`, its writer taken as an `Integer` where `E` is
/// an integer expression (TGLP typed-glp.tex, "Type checking of :=";
/// well_typed_clause.dart, [isIntegerExpression]).  Until 2026-10-02 it was
/// skipped here and no `:=` goal was type-checked at all.
const Set<String> builtinGoals = {
  'true',
  'otherwise',
};

/// True builtins: procedures implemented in Dart runtime with NO GLP clauses,
/// unlike the root self.glp's procedures defined by clauses (new_channel, send).
/// Keyed by "name/arity" for precise matching.
const Set<String> builtinProcedures = {
  // This set is what the runtime implements, in Dart, and nothing else. It does
  // not admit a GLP-implemented name: that would make one set mean two things —
  // what the runtime implements, and what may be declared without clauses — and
  // a set meaning two things checks neither (GLP-Spec, 2026-08-02).
  // send_to_net/1 was briefly here and is not; it is defined by clauses in root
  // programs/self.glp, over the '_send' kernel (GLP-Spec appendix-guards,
  // "Output to the network").

  // Type guards
  'integer/1',
  'number/1',
  'real/1',
  'string/1',
  'term_text/1',
  'constant/1',
  'compound/1',
  'list/1',
  'module/1',
  // Groundness/validation guards
  'ground/1',
  'known/1',
  'unknown/1',
  'no_readers/1',
  'widowed_writer/1',
  'widowed_reader/1',
  // Time guards
  'wait/1',
  'wait_until/1',
  'when_idle/0',
  // Arithmetic comparison guards
  '</2',
  '>/2',
  '=</2',
  '>=/2',
  '=:=/2',
  '=\\=/2',
  // The standard order of constants (GLP-Spec appendix-guards.tex, 2bfb42b)
  '@</2',
  // Structural equality guard
  '=?=/2',
  // Ground inequality guard, the negation of =?= (GLP-Spec 9064202)
  '=?\\=/2',
  // Univ operations
  '=../2',
  '..=/2',
  // MWM (Mutual Write Merge) guard
  'is_mutual_ref/1',

  // ---------------------------------------------------------------------------
  // Body kernels
  // ---------------------------------------------------------------------------
  // Every kernel registered by `runtime/body_kernels.dart` and
  // `engine_v2/module_kernels.dart`, each with its clause-less declaration in
  // `programs/self.glp` (Udi, 2026-07-29). Kernels are runtime-implemented like
  // every other predicate here, and the body-atom type checker demands a
  // declaration for every body atom; without these a `programs/system/` module
  // that names a kernel fails to load with `Undefined procedure`.
  //
  // The signatures are GLP-Spec's `appendix-guards.tex` body-kernel table, which
  // is the authority. Its Network group's seam kernels are `'_peer_address'` and `'_punch_udp'`, registered by `9d5e0dd9` and listed here as of 2026-08-03, `'_declare'` and `'_remove'` since 2026-11-03 (GLP-Spec 1ce0263, IGLP 3b736bb), which replace `'_place_declare'`, `'_place_remove'`, `'_trust_declare'`, `'_peer_declare'` and `'_address_declare'`, and `'_peer_app'` since 2026-11-07 (GLP-Spec 5fab8ac, IGLP 4a334c2), and `'_retire'` behind retire/1 (IGLP 75e7baa, Definition "Retire an Agent"). Until a kernel is listed, root `programs/self.glp` cannot declare it at all: parser.dart admits a clause-less root declaration only for a name in this set, so declaring it there takes every load in the tree with it. The declarations are GLP-Spec's and follow these entries.
  //
  // Arithmetic
  '_add/3',
  '_sub/3',
  '_mul/3',
  '_div/3',
  '_idiv/3',
  '_mod/3',
  // Math
  '_abs/2',
  '_sqrt/2',
  '_sin/2',
  '_cos/2',
  '_tan/2',
  '_exp/2',
  '_ln/2',
  '_log10/2',
  '_pow/3',
  '_asin/2',
  '_acos/2',
  '_atan/2',
  // Conversion
  '_integer/2',
  '_real/2',
  '_round/2',
  '_floor/2',
  '_ceil/2',
  // Structure
  '_list_to_tuple/2',
  '_tuple_to_list/2',
  // Text
  '_string_concat/2',
  '_term_to_string/2',
  '_hash/2',
  '_string_to_term/2',
  '_string_to_characters/2',
  // Time and random
  '_now/1',
  '_set_clock/1',
  '_random/4',
  '_split_random_seed/3',
  // Simulated time
  '_start_clock/1',
  '_rated/2',
  '_step_clock/2',
  // MWM (Mutual Write Merge)
  '_allocate_mutual_reference/2',
  '_stream_append/3',
  '_close_mutual_reference/1',
  // madGLP network
  '_send/3',
  '_authorise_link/2',
  // Networking seam (Definition Seam Predicates)
  '_peer_address/2',
  '_peer_app/2',
  '_self_app/2',
  '_punch_udp/1',
  '_declare/1',
  '_remove/1',
  '_retire/1',
  // Signature
  '_self_key/1',
  '_sign/3',
  '_signature/2',
  // Modules as values
  '_self_module/1',
  '_decompose_module/4',
  '_run/2',
  '_run/3',
  '_find_type/2',
  '_find_type/3',
  '_opaque_type/3',
  '_load_file/2',
  // I/O
  '_output/1',
};

/// The procedures of the root self.glp, defined by clauses there, whose
/// catalogue signature has a wildcard: "the two wildcards stand only in a system
/// builtin of self.glp and in a catalogue signature of the GLP paper that takes
/// any term, where the runtime accepts any term" (TGLP typed-glp.tex, "Type
/// Declarations"; the signatures are GLP-Spec appendix-guards.tex's).  A
/// predicate that enters the catalogue with a wildcard is added here, and
/// nothing else is ([wildcardsInTypes], type_checker.dart).
const Set<String> catalogueAnyTerm = {
  '=../2',
  '..=/2',
  'term_to_string/2',
  'sign/3',
  'signature/2',
  'run/2',
  'run/3',
  'find_type/2',
  'find_type/3',
  'opaque_type/3',
};

/// The helper of a predicate of [catalogueAnyTerm], defined by clauses in the
/// root self.glp under a kernel's name, which no application module can call.
/// It has the terms of its caller, `=..`, so its declaration has the wildcard
/// of its caller's signature.  TGLP's sentence names the system builtins and the
/// catalogue signatures; the proposal that it names such a helper too is GLP
/// T24's, of 2026-12-29.
const Set<String> rootHelpersAnyTerm = {'_univ_compose/4'};

/// The name a procedure or type of the root self.glp carries in a linked
/// program: renamed under the empty path, the root's path from the root (TGLP
/// modules.tex, Compilation, third step: every procedure p/n and every type T
/// of every .glp file, the root self.glp included, "is renamed to M:p/n and
/// M:T, where M is the module's path from the root").
String rootRenamed(String name) => ':$name';

/// Whether [name] is the root self.glp's [base] --- as a module writes it, or
/// renamed under the empty path in a linked program ([rootRenamed]).
bool namesRoot(String name, String base) =>
    name == base || name == rootRenamed(base);

/// Check if a type name is predefined: a primitive type, or one of the root
/// self.glp's basic types as a module writes it or as a linked program names
/// it ([namesRoot]).
bool isPredefinedType(String name) =>
    predefinedTypeNames.contains(name) ||
    (name.startsWith(':') && predefinedTypeNames.contains(name.substring(1)));

/// Check if a goal name is a builtin that doesn't need type checking
bool isBuiltinGoal(String name) => builtinGoals.contains(name);

/// Check if a procedure (name/arity) is a true builtin (implemented in Dart, no GLP clauses)
bool isBuiltinProcedure(String nameArity) => builtinProcedures.contains(nameArity);
