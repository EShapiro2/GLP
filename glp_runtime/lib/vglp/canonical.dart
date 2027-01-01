// glp_runtime/lib/vglp/canonical.dart
//
// The canonical compilation of a vGLP program written in the paper's syntax.
// Spec: vGLP at c994328 --- sections/vglp.tex, Definition "Guarded Clause,
// Volitional Procedure, Interactive Type, Interactive Term, Ordinary Clause,
// Procedure, vGLP Program"; sections/elicitation.tex, Definition "Canonical
// Compilation" and the paragraph before it.  (_) and the handle are out of the
// language (Udi, 2026-10-03; vGLP c994328, c2e8b57, as vGLP #5 Cowork reports
// it, 2026-10-03 08:16 UTC).
//
// The syntax:
//
//     procedure (T)*p(T1, ..., Tn).
//     (A)*p(S1, ..., Sn) :- G | B.
//
// Two languages have this syntax.  In the vGLP of IVMAT, Section 7, and of
// vGLP, Section 2, T is an ANSWER TYPE, a type with no recursion, no
// parameters and no reader, and a question is reduced once it has an answer:
// such a program is compiled as IVMAT, Appendix B, "The questions in GLP",
// has it (below, "The questions of an answer type").  What follows here is
// the vGLP of c994328, whose T is an interactive type.  A program is of one
// of the two.
//
// T is the interactive type, in writer or reader mode as an argument type is;
// A, the interactive term, "is a term of type T, possibly a variable but not
// the anonymous variable": `_`, `_?`, `_Name` and `_Name?` are refused in
// either mode, an anonymous variable being any variable whose name begins
// with `_` (GLP-Spec, Remark "Anonymous Variables").  The clause "is the
// guarded clause p(S1, ..., Sn, A) :- G | B, of arity n+1" (Definition
// "Guarded Clause, ..."), so the front end reads it as exactly that: a token
// rewrite puts A after the last argument, and T after the last argument type,
// and the ordinary GLP parser reads the result.
//
// The compilation, by the Definition:
//
//   - a procedure REACHES A QUESTION if it is volitional or a clause of it
//     calls a procedure that does, the least fixpoint over the program's
//     calls; each such procedure has one more argument, last, its ASK STREAM;
//   - in a clause of such a procedure, each body call of a procedure that
//     reaches a question is given a fresh writer as its ask stream and the
//     head carries D?, D the clause's ask stream: one such call is given D
//     itself, more are merged into D by merge goals, and with none the head
//     carries [] in place of D?;
//   - every ordinary clause so extended, each call q(S1, ..., Sn) of a
//     volitional procedure q in its body replaced by q_a(S1, ..., Sn);
//   - for each volitional procedure q of interactive type T, its clauses as
//     guarded clauses of arity n+1, extended and with their calls replaced
//     likewise: a compiled clause of arity n+2, its ask stream and nothing
//     else added;
//   - the asking clause
//         q_a(S1, ..., Sn, [ask(T, t(X)) | D?]) :- q(S1', ..., Sn', X?, D).
//     S'_l the reader of S_l at an input position and the writer at an output
//     position, the head carrying the pair's other end; X and X? exchanged
//     where T is in writer mode; t the functor of T in Question (below);
//   - typed: the types of the source; the questions, Question ::= t1(T1) ;
//     ... ; tk(Tk), one functor per moded interactive type, each type as
//     written in its mode; the ask stream's element, Ask ::= ask(Constant,
//     Question), one ask/2 over the union of those functors (vGLP #4 Cowork,
//     2026-10-02 08:26 UTC, Q1: TGLP refuses two alternatives of one functor,
//     "Two alternatives with the same functor are not allowed", typed-glp.tex,
//     so the asks of two types cannot each be an alternative of their own);
//     each procedure that reaches a question declared with Stream(Ask) added,
//     the asking clause with the source declaration's argument types and it,
//     and q with the argument of T in its mode and it;
//   - "A vGLP program is organised in modules as a GLP program is ... A
//     procedure that reaches a question is exported, imported and shared as
//     any procedure is, with its ask stream added, so the questions of a
//     program are those of all its modules.  The compilation forms the type
//     of the asks, the construct processes and the dispatcher for the linked
//     program" (vGLP at a89a751, sections/parts/canonical-compilation.tex;
//     vGLP's task of 2026-10-15 18:28 UTC, which lifts the one-module rule
//     of 2026-10-13 00:43 UTC): an import of a volitional procedure of
//     another module, `imported procedure (T)*N#p(T1, ..., Tn)`, is the
//     import of its asking clause, `imported procedure N#p(T1, ..., Tn,
//     Stream(Ask))`; an import of an ordinary procedure of another module
//     that reaches a question, where N's source tells it ([ReachingReader]),
//     has its ask stream added; and a call of either, or of a procedure of
//     the source's scope that reaches a question (a self.vglp's,
//     [CanonicalContext.scopeReaching]), is given a fresh ask stream, merged
//     as a call within the module is.  Where the loader compiles the source
//     as a module of a linked program, the questions, the construct
//     processes and the dispatcher are those of the program
//     ([CanonicalContext.interactive]), so that every module's asks are of
//     one type;
//   - the dispatcher and the construct processes (Part 2): the dispatcher's
//     generic source, programs/vglp/dispatcher.glp, its names made fresh
//     against the program's (dispatcher.dart), and the clause of construct/4
//     of each interactive type with the clauses it calls, typed at the type
//     (constructs.dart).  Without the generic source the compilation emits
//     neither, which only a test of the first half asks for.
//
// The initial goal and the dispatcher on its ask stream and the person channel
// are spawned by whatever spawns the initial goal --- the bridge for the app, a
// play or the REPL in a test (vGLP #4 Cowork, 2026-10-02 08:26 UTC, item 5):
// the compiled program exports dispatch/3 for it.
//
// THE NAMES.  The asking clause takes the source name, q_a = q, so a call of
// q in a body is already the call of its asking clause; the (n+2)-ary
// procedure takes `q1`, made fresh against every name the program uses, and
// the two types the compilation adds take `Ask` and `Question`, made fresh
// against the program's types.
//
// THE ASK.  T is the constant naming the moded interactive type as written,
// 'Menu' or 'Menu?'; t is the type as written, each name with its first
// letter lowercased, the names joined by `_`, then `_r` in reader mode and
// `_w` in writer mode: menu_r, menu_w (questionFunctorStem); two moded types
// giving the same t are told apart by `_2`, `_3`, ... in the order of their
// declarations.
//
// WIDGET DECLARATIONS, T =::= W (Definition "Widget Declaration, Default
// Widget"; W an atom, vGLP 2026-10-01 23:55 UTC, E, Q3), are read from the
// source text before it is lexed, GLP's lexer having no token =::= (vGLP #4
// Cowork, 2026-10-02 08:26 UTC, item 7).  A declaration in the source holds
// in its module; those of its scope, read from the self.vglp beside each
// self.glp of its ancestor chain, the root's included, are given by the
// caller, and the source's own override them (vGLP #5 Cowork, 2026-10-03
// 08:16 UTC, item 7: "Widget declarations are scoped as type declarations
// are: a declaration at the root holds for every program, one in a module
// holds in that module, and a local declaration overrides a global one").
// A declared widget is drawn as named(W, D), D the default widget of its
// type, from which W reads the type's constructors (vGLP 92e6d3b, Sections
// 6.2 and 6.3; constructs.dart, _widget).

import '../compiler/ast.dart';
import '../compiler/error.dart';
import '../compiler/glp_printer.dart';
import '../compiler/lexer.dart';
import '../compiler/parser.dart';
import '../compiler/token.dart';
import '../analysis/type_checker/moded_term.dart' show sameConstant;
import '../analysis/type_checker/type_ast.dart'
    show
        ConstantAlt,
        DiffListAlt,
        ListConsAlt,
        ListNilAlt,
        PrimitiveModeAlt,
        ProcArgTypeExpr,
        ProcDecl,
        StructAlt,
        TypeDef,
        TypeEnvironment,
        TypeExpr,
        TypeRef;
import 'constructs.dart';
import 'dispatcher.dart';
import 'terms.dart';
import 'mediator.dart' show printTypeDef, typeSource;
import 'type_walk.dart';

/// The functor of the ask a goal of a volitional procedure sends on its ask
/// stream, ask(T, t(X)) (vGLP, Definition "Canonical Compilation").
const askFunctor = 'ask';

/// The goal that merges two ask streams into one (vGLP, Definition "Canonical
/// Compilation": "merge goals merge them"), the root's merge/3.
const mergeGoal = 'merge';

/// One volitional procedure of the source, and the names the compilation
/// gives it.
class VolitionalProcedure {
  /// The source name, which the asking clause keeps.
  final String name;

  /// The source arity n.
  final int arity;

  /// The interactive type T, in its mode.
  final TypeExpr interactiveType;

  /// Whether T is in reader mode: the person writes the variable, and the
  /// asked goal receives its reader.
  final bool readerMode;

  /// The name of the (n+2)-ary procedure, the clauses of q with the
  /// interactive variable and the ask stream.
  final String guardedName;

  /// The type parameters of the procedure's declaration.
  final List<String> typeParams;

  /// The functor of T in Question, set once every interactive type of the
  /// program is known.
  late final String functor;

  final int line, column;

  /// Where T is an answer type ([_isAnswerType]), its question, the term
  /// q(T1, ..., Tk, T?) of its inputs and its answer; null where T is an
  /// interactive type.
  final StructAlt? question;

  /// Where T is an answer type, the name q2 of the procedure that has the
  /// clauses of q.
  final String? answeredName;

  VolitionalProcedure(this.name, this.arity, this.interactiveType,
      this.readerMode, this.guardedName, this.typeParams, this.line,
      this.column, {this.question, this.answeredName});

  /// The type of what the procedure sends on its stream: its question, or its
  /// interactive type.
  TypeExpr get sentType => question ?? interactiveType;

  /// The name of the asking clause.
  String get askingName => name;

  /// The constant naming the moded interactive type as written.
  String get typeConstant => interactiveType.toString();
}

/// The procedures of another module N that reach a question, as an importer
/// reads them from N's source ([reachingSignatures]): by every signature an
/// import may name one by, each to its source signature p/n; null where N is
/// no vGLP module the compilation reads --- a GLP module, none of whose
/// procedures reaches a question.  [module] is the qualifier as the
/// declaration writes it, N or N1#...#Nk.
typedef ReachingReader = Map<String, String>? Function(String module);

/// A moded interactive type as a declaration gives it: the type, its mode,
/// the type parameters of its procedure's declaration and where it is
/// declared; and, where the compilation of a module of a linked program gives
/// them ([CanonicalContext]), the type its functor is named by as its
/// declaring source writes it ([named], the type itself where none other is
/// given), the stem of its functor ([functor]) and the widget declarations in
/// scope where it is declared ([widgets]).
class DeclaredInteractive {
  final TypeExpr type;
  final bool readerMode;
  final List<String> params;
  final int line, column;
  final TypeExpr named;
  final String? functor;
  final Map<String, String>? widgets;

  /// The volitional procedure that declares it and its question, as they are
  /// where the type is an answer type ([_questionOf]).
  final StructAlt? question;

  DeclaredInteractive(
      this.type, this.readerMode, this.params, this.line, this.column,
      {TypeExpr? named, this.functor, this.widgets, this.question})
      : named = named ?? type;

  /// Whether the type is an answer type, [resolve] the scope that it is
  /// declared in.
  bool isAnswerType(TypeDef? Function(String name) resolve) =>
      question != null && _isAnswerType(type, params, resolve, line, column);
}

/// An interactive type of the linked program, as the program's order gives
/// it: the moded type as its declaration writes it, its mode, the type
/// parameters of its procedure's declaration, where it is declared, and
/// [resolve], which reads a type name in the scope of the source that
/// declares it, so that a module of the program whose scope does not define
/// a name the type references carries a copy of its definition.
class ProgramInteractive {
  final TypeExpr type;
  final bool readerMode;
  final List<String> params;
  final int line, column;
  final TypeDef? Function(String name) resolve;

  /// The source that declares it, by its path.
  final String? source;

  /// The stem of its functor, t before any coincidence count, each name in
  /// it formed in the scope of the source that declares it, a name two
  /// modules of the program define prefixed (vGLP ed75782, sections/parts/
  /// canonical-compilation.tex; [VglpProgram]).  Null where the program
  /// does not give it: then the stem of the type as written.
  final String? functor;

  /// The widget declarations in scope where the volitional procedure asking
  /// it is declared, by moded type: "The widget of a question's type is the
  /// one named by the widget declaration in scope where the volitional
  /// procedure asking the question is declared" (vGLP ed75782, Definition
  /// "Default Widget").  Null where the program does not give them: then
  /// those of the source compiled.
  final Map<String, String>? widgets;

  /// Whether the volitional procedure has an answer type, and [type] is its
  /// question, the term q(T1, ..., Tk, T?).
  final bool answered;

  ProgramInteractive(this.type, this.readerMode, this.params, this.line,
      this.column, this.resolve,
      {this.source, this.functor, this.widgets, this.answered = false});
}

/// What the compilation of one source takes from the linked program it is a
/// module of (vGLP, sections/parts/canonical-compilation.tex: "The
/// compilation forms the type of the asks, the construct processes and the
/// dispatcher for the linked program").
class CanonicalContext {
  /// The interactive types of the linked program, every module's, in the
  /// program's order: the questions of the source's compiled module, its
  /// construct processes and its dispatcher are formed over these, so that
  /// the asks of every module are of one type.
  final List<ProgramInteractive> interactive;

  /// The procedures of the source's scope --- those of the self.vglp of each
  /// directory above it --- that reach a question, by the signature p/n a
  /// call names them by, each with its record where it is volitional and
  /// null where it is ordinary.
  final Map<String, VolitionalCall?> scopeReaching;

  /// Whether the type name is defined in the source's scope, its own types
  /// apart.
  final bool Function(String name) resolvable;

  /// Type and procedure names the compilation's own must be fresh against:
  /// those of the self.glp whose layer a self.vglp's compiled text joins.
  final Set<String> reservedTypes;
  final Set<String> reservedProcedures;

  /// Whether the source is a self.vglp: its compiled text joins its
  /// directory's self.glp, and carries neither the dispatcher nor the
  /// construct processes, which are each module's; its widget declarations
  /// are its scope's ([scopeWidgetDeclarations]).
  final bool layer;

  /// The source compiled, by its path, and the definition a type name
  /// denotes in its scope ([resolveSelf]).
  final String? self;
  final TypeDef? Function(String name)? resolveSelf;

  /// The module whose definition a type name denotes in the scope of a
  /// source of the program, as a key, or null where no module of the
  /// program's chains defines it ([VglpProgram.definerOf]): a question's
  /// type whose name the source's scope gives another definition is copied
  /// into it under a fresh name.
  final String? Function(String source, String name)? definerOf;

  CanonicalContext(
      {required this.interactive,
      this.scopeReaching = const {},
      required this.resolvable,
      this.reservedTypes = const {},
      this.reservedProcedures = const {},
      this.layer = false,
      this.self,
      this.resolveSelf,
      this.definerOf});
}

/// The canonical compilation of one source: the GLP module's text, the module
/// it parses to, the volitional procedures it compiled, the procedures that
/// reach a question by their source signature p/n, the names of the two
/// types it adds, the functor of each moded interactive type in Question, and
/// --- where the dispatcher's generic source was given --- the names of the
/// dispatcher's entry point and of the construct processes, and the widget of
/// each interactive type.
class CanonicalProgram {
  final String source;
  final Module module;
  final List<VolitionalProcedure> volitional;
  final Set<String> reaching;
  final String askType;
  final String questionType;

  /// The functor of each moded interactive type in Question, by the type as
  /// written: 'Request?' request_r.
  final Map<String, String> functors;

  /// dispatch/3, the compiled program's entry point to the dispatcher, as
  /// emitted; null without the generic source.
  final String? dispatchName;

  /// construct/4, as emitted; null without the generic source.  The
  /// dispatch/3 the compiled program exports takes [dispatchName].
  final String? constructName;

  /// The widget term of each interactive type, by the type as written.
  final Map<String, String> widgets;

  CanonicalProgram(this.source, this.module, this.volitional, this.reaching,
      this.askType,
      {required this.questionType,
      required this.functors,
      this.dispatchName,
      this.constructName,
      this.widgets = const {}});
}

/// The functor the compilation gives a moded interactive type in Question
/// (vGLP #4 Cowork, 2026-10-02 08:26 UTC, Q1): the type as written, each name
/// with its first letter lowercased, the names joined by `_` in prefix order,
/// then `_r` in reader mode and `_w` in writer mode --- `Request?` gives
/// request_r, `Card` card_w, `Stream(String)?` stream_string_r.  The caller
/// makes two that coincide distinct.
String questionFunctorStem(TypeExpr t, bool readerMode) =>
    questionFunctorStemBy(t, readerMode,
        (name) => '${name[0].toLowerCase()}${name.substring(1)}');

/// The same, each name in [t] formed by [name]: "the name of T in
/// lowercase, the names of its type arguments, so formed, appended" (vGLP
/// ed75782, sections/parts/canonical-compilation.tex), a name two modules of
/// the program define prefixed ([VglpProgram]).
String questionFunctorStemBy(
        TypeExpr t, bool readerMode, String Function(String name) name) =>
    '${_functorStem(t, name)}_${readerMode ? 'r' : 'w'}';

String _functorStem(TypeExpr t, String Function(String name) name) {
  if (t is TypeRef) {
    return [name(t.name), for (final a in t.typeArgs) _functorStem(a, name)]
        .join('_');
  }
  return 'any';
}

/// Whether [tokens] are a vGLP program in the paper's syntax: some declaration
/// `procedure (T)*p(...)` or some clause `(A)*p(...)`.  A source with neither
/// is in the old syntax, or has no volitional procedure, and keeps the old
/// compilation, kept pending vGLP's ruling on its retirement.
///
/// The test reads the tokens and nothing more: a source whose brackets do not
/// balance is left to the parser that compiles it to report.
bool _isPaperSyntax(List<Token> tokens) {
  for (final s in _itemStarts(tokens)) {
    if (tokens[s].type == TokenType.LPAREN) return true;
    try {
      if (_interactiveDeclaration(tokens, s) != null) return true;
    } on CompileError {
      return false;
    }
  }
  return false;
}

/// [_isPaperSyntax] of a source's text, its widget declarations set aside: a
/// source with one is in the paper's syntax only if it is so without it.
bool isPaperSyntaxSource(String text) {
  final stripped = text.contains('=::=')
      ? extractWidgetDeclarations(text).stripped
      : text;
  return _isPaperSyntax(Lexer(stripped).tokenize());
}

/// Compile [text], a vGLP program in the paper's syntax, by the canonical
/// compilation.
///
/// [dispatcher] is the generic source of the dispatcher and the construct
/// processes, programs/vglp/dispatcher.glp; without it the compilation emits
/// neither, which only a test of the first half, and a self.vglp, ask for.
/// [scope] is the source's scope, whose types the construct processes are
/// built from where the source does not define them; without it, the root's.
/// [scopeWidgets] are the widget declarations of that scope, by moded type,
/// which the source's own override.  [reachingOf] reads, of a module the
/// source imports from, the procedures that reach a question: "A procedure
/// that reaches a question is exported, imported and shared as any procedure
/// is, with its ask stream added" (vGLP, sections/parts/canonical-
/// compilation.tex), so an import of one is given its ask stream, and so is
/// each call of it.  Without it an import of a volitional procedure,
/// `imported procedure (T)*N#p(...)`, is known by its declaration still, and
/// every other import is an import as GLP's are.  [context] is the linked
/// program the source is a module of, where the loader compiles it
/// ([CanonicalContext]); without it the questions are those of the source's
/// own volitional procedures and of those it imports.
CanonicalProgram compileCanonical(String text,
    {DispatcherSource? dispatcher,
    TypeEnvironment? scope,
    Map<String, String> scopeWidgets = const {},
    ReachingReader? reachingOf,
    CanonicalContext? context}) {
  final widgetDecls = extractWidgetDeclarations(text);
  final parsed = _parse(widgetDecls.stripped);
  final m = parsed.module;

  _checkNoOldDesign(m);

  // The volitional procedures, by their source signature p/n.
  final declsByKey = {
    for (final d in m.procDeclarations)
      if (!d.imported) d.key: d
  };
  final procsByKey = {for (final p in m.procedures) p.signature: p};
  final taken = _namesUsed(m)..addAll(context?.reservedProcedures ?? const {});
  final ownTypes = {for (final td in m.typeDefs) td.name: td};
  TypeDef? resolveHere(String name) =>
      ownTypes[name] ??
      context?.resolveSelf?.call(name) ??
      scope?.typeTemplates[name] ??
      scope?.types[name];
  final volitional = _volitionalProcedures(
      parsed, declsByKey, procsByKey, taken, resolveHere);

  // The volitional procedures the source imports, `imported procedure
  // (T)*N#p(T1, ..., Tn)`, by N#p/n: each the import of its asking clause.
  final importedVolitional = _importedVolitional(parsed);
  final outer = _OuterReach(importedVolitional, reachingOf, context, {
    ...procsByKey.keys,
    ...declsByKey.keys,
    for (final v in volitional.values) '${v.name}/${v.arity}',
  });

  final answers = _ofAnswers(volitional, importedVolitional, context,
      resolveHere);
  _checkNoAskedCall(m, volitional);
  if (answers) {
    _checkInputsGround(volitional, declsByKey, resolveHere);
    _checkTotal(volitional, declsByKey, procsByKey, resolveHere);
  } else {
    _checkNoAnonymousTerm(m, volitional);
    _checkLaterClausesRead(m, volitional, declsByKey);
  }
  _checkWritersAtOutputs(m, volitional, declsByKey,
      imported: {
        for (final e in importedVolitional.entries) e.key: e.value.$1
      },
      scope: {
        for (final e in (context?.scopeReaching ?? const {}).entries)
          if (e.value != null && !outer.own.contains(e.key)) e.key: e.value!
      });

  final (:copies, :emittedTypes) = _copyQuestionTypes(context, ownTypes);
  final questions = _questions(
      context, emittedTypes, volitional, importedVolitional, answers);

  // The (n+1)-ary procedures of the volitional procedures, by their parsed
  // signature q/(n+1).
  final askedProcs = {
    for (final v in volitional.values) '${v.name}/${v.arity + 1}': v
  };
  final reaching = _reaching(m, volitional, askedProcs, outer.external);
  bool reaches(Goal g) => _reachesBy(g, reaching, outer.external);

  // The app reads the questions of answer types: the program has no
  // dispatcher.
  final generic = answers ? null : dispatcher;
  final names = _namesAdded(
      m, generic, context, ownTypes, copies, questions, taken, answers);
  final added = names.added;
  final out = _compiledProcedures(
      m, askedProcs, declsByKey, reaching, reaches, added);
  final bare =
      _bareDeclarations(m, importedVolitional, outer.importReaches, added);
  final elicitation = _part2(generic, names, m, questions.interactive,
      scopeWidgets, widgetDecls, scope, copies, context?.layer ?? false);

  final source =
      _emit(m, copies.values.toList(), added.typeDefs, out, bare, elicitation);
  final module = Parser(Lexer(source).tokenize()).parseModule();
  return CanonicalProgram(source, module, volitional.values.toList(),
      reaching, added.ask,
      questionType: added.question,
      functors: questions.functors,
      dispatchName: elicitation?.dispatchName,
      constructName: elicitation?.constructName,
      widgets: elicitation?.widgets ?? const <String, String>{});
}

/// The source's volitional procedures, by their source signature p/n, each
/// with the name of its guarded procedure made fresh against [taken]; and
/// the checks that every clause written (A)*p is of a procedure declared
/// (T)*p, and every clause of such a procedure is written (A)*p.
Map<String, VolitionalProcedure> _volitionalProcedures(
    _Parsed parsed,
    Map<String, ProcDecl> declsByKey,
    Map<String, Procedure> procsByKey,
    Set<String> taken,
    TypeDef? Function(String name) resolve) {
  final volitional = <String, VolitionalProcedure>{};
  for (final v in parsed.declarations) {
    if (v.module != null) continue;  // an imported one: below
    final sig = '${v.name}/${v.arity}';
    final decl = declsByKey['${v.name}/${v.arity + 1}']!;
    if (declsByKey.containsKey(sig) || procsByKey.containsKey(sig)) {
      throw CompileError(
          'The volitional procedure $sig is declared with an interactive type, '
          'and $sig is also declared or defined without one: its asking clause '
          'is $sig (vGLP, Definition "Canonical Compilation")',
          v.line, v.column, phase: 'analyzer');
    }
    final t = decl.argTypes.last;
    final guarded = _fresh('${v.name}1', taken);
    final answered =
        _isAnswerType(t, decl.typeParams, resolve, v.line, v.column);
    volitional[sig] = VolitionalProcedure(v.name, v.arity, t,
        decl.isInputArg(v.arity), guarded, decl.typeParams, v.line, v.column,
        question: answered ? _questionOf(decl) : null,
        answeredName: answered ? _fresh('${v.name}2', taken) : null);
  }

  // Every clause written (A)*p is of a procedure declared (T)*p, and every
  // clause of such a procedure is written (A)*p.
  for (final c in parsed.clauses) {
    if (!volitional.containsKey('${c.name}/${c.arity}')) {
      throw CompileError(
          'The clause (A)*${c.name}/${c.arity} is of no procedure declared '
          '"procedure (T)*${c.name}(...)": a volitional procedure is declared '
          'with its interactive type (vGLP, Definition "Guarded Clause, ...")',
          c.line, c.column, phase: 'analyzer');
    }
  }
  final written = {for (final c in parsed.clauses) '${c.line}:${c.column}'};
  for (final v in volitional.values) {
    final p = procsByKey['${v.name}/${v.arity + 1}'];
    if (p == null) continue;  // the parser requires a declaration's clauses
    for (final c in p.clauses) {
      if (!written.contains('${c.line}:${c.column}')) {
        throw CompileError(
            'A clause of the volitional procedure ${v.name}/${v.arity} is '
            'written "(A)*${v.name}(S1, ..., Sn)", with its interactive term '
            '(vGLP, Definition "Guarded Clause, ...")',
            c.line, c.column, phase: 'analyzer');
      }
    }
  }
  return volitional;
}

/// Whether a call reaches a question through a procedure that is not the
/// source's own: a call N # p(...) of a procedure of N that reaches one,
/// read off N's source ([reachingOf]) or declared volitional by the
/// import ([importReaches]); and a call p(...) of a procedure of the
/// source's scope that reaches one, the source defining no p of its own
/// ([external]).
class _OuterReach {
  final Map<String, (VolitionalCall, ProcDecl)> importedVolitional;
  final ReachingReader? reachingOf;
  final CanonicalContext? context;

  /// The signatures the source defines or declares, a volitional procedure
  /// by its source arity.
  final Set<String> own;

  final _read = <String, Map<String, String>?>{};

  _OuterReach(this.importedVolitional, this.reachingOf, this.context, this.own);

  Map<String, String>? _reachingIn(String module) =>
      _read.putIfAbsent(module, () => reachingOf?.call(module));

  bool importReaches(String module, String sig) =>
      importedVolitional.containsKey('$module#$sig') ||
      _reachingIn(module)?[sig] == sig;

  bool external(Goal g) {
    if (g is RemoteGoal) {
      final inner = g.goal;
      if (inner is RemoteGoal) return false;
      return importReaches(
          g.staticModuleName, '${inner.functor}/${inner.arity}');
    }
    final sig = '${g.functor}/${g.args.length}';
    return !own.contains(sig) &&
        (context?.scopeReaching.containsKey(sig) ?? false);
  }
}

/// The definitions of the types the program's questions name that the
/// source's scope does not define, each copied from the scope of the source
/// that declares the question: a type is its automaton, whatever module
/// defines it (TGLP modules.tex, "Structural type compatibility").  A name
/// the source's scope gives another definition than the declaring source's
/// --- two modules each defining a Card --- is copied under a fresh name,
/// and the names in the copy that are so renamed are renamed in it, so that
/// the question is of the declaring module's type.  The copies, in their
/// order, and the emitted type of each question of the linked program, in
/// its order.
({Map<String, TypeDef> copies, List<TypeExpr> emittedTypes})
    _copyQuestionTypes(
        CanonicalContext? context, Map<String, TypeDef> ownTypes) {
  final copies = <String, TypeDef>{};
  final emittedTypes = <TypeExpr>[];
  if (context != null) {
    // The name each type name of a declaring source is emitted under, by the
    // module that defines it and the name; and the copy each emitted name
    // holds, by the declaring source that gave it.
    final renamed = <String, String>{};
    final copiedFrom = <String, ProgramInteractive>{};
    TypeDef? here(String name) =>
        ownTypes[name] ?? context.resolveSelf?.call(name);
    bool resolvesHere(String name) =>
        ownTypes.containsKey(name) || context.resolvable(name);
    late String Function(ProgramInteractive, String, List<String>) nameIn;
    TypeExpr renameIn(ProgramInteractive pi, TypeExpr t, List<String> params) =>
        _renameTypeNames(t, (n) => nameIn(pi, n, params));
    String freshCopy(String name) {
      for (var n = 1;; n++) {
        final c = '${name}_$n';
        if (!ownTypes.containsKey(c) &&
            !copies.containsKey(c) &&
            !context.reservedTypes.contains(c) &&
            !context.resolvable(c)) {
          return c;
        }
      }
    }

    void copyAs(String emitted, TypeDef td, ProgramInteractive pi) {
      copiedFrom[emitted] = pi;
      copies[emitted] = td;  // its place first, as the copies are ordered
      final alts = [
        for (final alt in td.alternatives) renameIn(pi, alt, td.typeParams)
      ];
      var same = emitted == td.name;
      for (var i = 0; same && i < alts.length; i++) {
        same = identical(alts[i], td.alternatives[i]);
      }
      if (!same) {
        copies[emitted] = TypeDef(emitted, alts, td.line, td.column,
            typeParams: td.typeParams);
      }
    }

    nameIn = (pi, name, params) {
      if (params.contains(name)) return name;
      final source = pi.source;
      final def = source == null ? null : context.definerOf?.call(source, name);
      final key = '${def ?? '?'}\u0000$name';
      final known = renamed[key];
      if (known != null) return known;
      final td = pi.resolve(name);
      if (td == null) return renamed[key] = name;
      if (resolvesHere(name)) {
        final hereDef = context.self == null
            ? null
            : context.definerOf?.call(context.self!, name);
        if (def == hereDef ||
            _sameType(here(name), here, td, pi.resolve, <String>{})) {
          return renamed[key] = name;
        }
      } else {
        final taken = copiedFrom[name];
        if (taken == null) {
          renamed[key] = name;
          copyAs(name, td, pi);
          return name;
        }
        if (_sameType(taken.resolve(name), taken.resolve, td, pi.resolve,
            <String>{})) {
          return renamed[key] = name;
        }
      }
      final fresh = freshCopy(name);
      renamed[key] = fresh;
      copyAs(fresh, td, pi);
      return fresh;
    };

    for (final pi in context.interactive) {
      emittedTypes.add(renameIn(pi, pi.type, pi.params));
    }
  }
  return (copies: copies, emittedTypes: emittedTypes);
}

/// The questions of the compiled module: the interactive types they are
/// formed over, [seeds], each as [InteractiveType] with its functor,
/// [interactive], and the functor of each moded interactive type, [functors].
class _Questions {
  final List<DeclaredInteractive> seeds;
  final List<InteractiveType> interactive;
  final Map<String, String> functors;

  _Questions(this.seeds, this.interactive, this.functors);
}

/// The interactive types the questions are formed over: the linked
/// program's, where the source is compiled as a module of one ("The
/// compilation forms the type of the asks, the construct processes and the
/// dispatcher for the linked program"), the source's own among them; else
/// the source's own and those of the volitional procedures it imports, in
/// the order of their declarations.  Each with the type its functor is
/// named by, as its declaring source writes it, its functor's stem, and the
/// widget declarations in scope where it is declared; and the functor of
/// each, which a volitional procedure of the source takes as its own.
_Questions _questions(
    CanonicalContext? context,
    List<TypeExpr> emittedTypes,
    Map<String, VolitionalProcedure> volitional,
    Map<String, (VolitionalCall, ProcDecl)> importedVolitional,
    bool answers) {
  final seeds = <DeclaredInteractive>[
    if (context != null)
      for (var i = 0; i < context.interactive.length; i++)
        DeclaredInteractive(
            emittedTypes[i],
            context.interactive[i].readerMode,
            context.interactive[i].params,
            context.interactive[i].line,
            context.interactive[i].column,
            named: context.interactive[i].type,
            functor: context.interactive[i].functor,
            widgets: context.interactive[i].widgets),
  ];
  final seen = {for (final s in seeds) typeSource(s.type)};
  for (final s in <DeclaredInteractive>[
    for (final v in volitional.values)
      DeclaredInteractive(
          v.sentType, v.readerMode, v.typeParams, v.line, v.column,
          functor: answers ? v.name : null),
    for (final e in importedVolitional.values)
      DeclaredInteractive(answers ? _questionOf(e.$2) : e.$2.argTypes.last,
          e.$2.isInputArg(e.$1.arity), e.$2.typeParams, e.$2.line, e.$2.column,
          functor: answers ? e.$1.name : null),
  ]) {
    if (context == null || seen.add(typeSource(s.type))) seeds.add(s);
  }

  // The functor of each moded interactive type in Question, in that order:
  // the Definition's t, each name in it formed in the scope of the source
  // that declares the question and prefixed where two modules of the
  // program define types of that name, as the program gives its stem
  // (vGLP ed75782, sections/parts/canonical-compilation.tex), two that
  // still coincide told apart (vGLP #4 Cowork, 2026-10-02 08:26 UTC, Q1).
  // Keyed by the type as emitted, and by the stem where the program gives
  // one.
  final functors = <String, String>{};
  final functorsTaken = <String>{};
  String functorOf(TypeExpr t, TypeExpr named, bool readerMode,
          String? given) =>
      functors.putIfAbsent(
          given == null ? typeSource(t) : '$given#${typeSource(t)}', () {
        final stem = given ?? questionFunctorStem(named, readerMode);
        var name = stem;
        for (var n = 2; functorsTaken.contains(name); n++) {
          name = '${stem}_$n';
        }
        functorsTaken.add(name);
        return name;
      });
  final interactive = <InteractiveType>[
    for (final s in seeds)
      InteractiveType(
          s.type,
          s.readerMode,
          functorOf(s.type, s.named, s.readerMode, s.functor),
          s.params,
          s.line,
          s.column,
          widgets: s.widgets)
  ];
  // A volitional procedure's functor is its own question's: the source's
  // own type, as the program gives its stem.
  final ownStem = <String, String?>{
    if (context != null && context.self != null)
      for (final pi in context.interactive)
        if (pi.source == context.self) typeSource(pi.type): pi.functor,
  };
  for (final v in volitional.values) {
    v.functor = functorOf(v.sentType, v.sentType, v.readerMode,
        ownStem[typeSource(v.sentType)] ?? (answers ? v.name : null));
  }
  return _Questions(seeds, interactive, functors);
}

/// The names the compilation adds: the questions, named fresh against the
/// program's types; the dispatcher's generic source, its names fresh against
/// the program's and those, which defines the asks, Ask(Q) (vGLP #4 Cowork,
/// 2026-10-02 21:02 UTC, B); and without the generic source, the
/// compilation's own Ask(Q), the same.  [drawn] is the type of what the
/// person channel carries, [procTaken] the procedure names taken, which Part
/// 2 adds to, [typeTaken] the type names taken, which Part 2 adds to, [inst]
/// the generic source instantiated and [added] the types the compilation
/// adds.
class _Names {
  final String drawn;
  final Set<String> procTaken;
  final Set<String> typeTaken;
  final InstantiatedDispatcher? inst;
  final _AddedTypes added;

  _Names(this.drawn, this.procTaken, this.typeTaken, this.inst, this.added);
}

/// The names the compilation adds ([_Names]), fresh, too, against every type
/// the source's declarations and types name from its scope, and the
/// questions name: a type of the source's own shadows its scope's of that
/// name within it, so a name the compilation adds that a scope type of the
/// source has would take that type from it, a self.vglp's types among them.
_Names _namesAdded(
    Module m,
    DispatcherSource? dispatcher,
    CanonicalContext? context,
    Map<String, TypeDef> ownTypes,
    Map<String, TypeDef> copies,
    _Questions questions,
    Set<String> taken,
    bool answers) {
  final typeNames = {
    ...ownTypes.keys,
    ...copies.keys,
    ...?context?.reservedTypes,
    for (final d in m.procDeclarations)
      for (final t in d.argTypes) ...typeNamesOf(t),
    for (final td in m.typeDefs)
      for (final a in td.alternatives) ...typeNamesOf(a),
    for (final s in questions.seeds) ...typeNamesOf(s.type),
  };
  final question = _fresh('Question', typeNames);
  // The type of what the person channel carries, the union of the values the
  // program draws, each under the functor of its ask, construct 0's under
  // output, and of the grants' raw inputs: the parameter T of the program's
  // person channel (vGLP, Definition "Construct Process"; vGLP 2026-10-14
  // 11:36 UTC, Udi: yes).
  final drawn = _fresh('Drawn', typeNames);
  final procTaken = {...taken};
  final inst = dispatcher == null
      ? null
      : instantiateDispatcher(dispatcher,
          freshType: (stem) => _fresh(stem, typeNames),
          freshProc: (stem) => _fresh(stem, procTaken));
  final added = _addedTypes(questions.interactive,
      ask: inst?.type(askTypeName) ?? _fresh('Ask', typeNames),
      question: question,
      emitAsk: inst == null && !answers,
      answers: answers);
  return _Names(drawn, procTaken, typeNames, inst, added);
}

/// The compiled procedures, each with its declaration, in source order; a
/// volitional procedure becomes its asking clause and its (n+2)-ary
/// procedure, and a procedure that reaches a question is extended.
List<_Emitted> _compiledProcedures(
    Module m,
    Map<String, VolitionalProcedure> askedProcs,
    Map<String, ProcDecl> declsByKey,
    Set<String> reaching,
    bool Function(Goal) reaches,
    _AddedTypes added) {
  final out = <_Emitted>[];
  for (final p in m.procedures) {
    final v = askedProcs[p.signature];
    if (v == null) {
      final decl = declsByKey[p.signature];
      if (!reaching.contains(p.signature)) {
        out.add(_Emitted(decl, p));
        continue;
      }
      out.add(_Emitted(
          decl == null ? null : _withAskStream(decl, decl.name, added),
          Procedure(p.name, p.arity + 1, [
            for (final c in p.clauses)
              _extended(c, p.name, c.head.args, reaches)
          ], p.line, p.column)));
      continue;
    }
    final decl = declsByKey[p.signature]!;
    if (v.question != null) {
      out.addAll(_answeredProcedures(p, decl, v, reaches, added));
      continue;
    }
    out.add(_Emitted(_askingDeclaration(decl, v, added), _askingClause(decl, v)));
    out.add(_Emitted(_withAskStream(decl, v.guardedName, added),
        _guardedProcedure(p, v, reaches)));
  }
  return out;
}

/// Declarations with no clauses of their own: imported procedures, an
/// import of one that reaches a question with its ask stream added, and
/// declarations of procedures the runtime implements.
List<ProcDecl> _bareDeclarations(
    Module m,
    Map<String, (VolitionalCall, ProcDecl)> importedVolitional,
    bool Function(String module, String sig) importReaches,
    _AddedTypes added) {
  final defined = {for (final p in m.procedures) p.signature};
  return [
    for (final d in m.procDeclarations)
      if (!defined.contains(d.key))
        _bareCompiled(d, importedVolitional, importReaches, added)
  ];
}

/// Part 2: the dispatcher and the construct processes, over the widget
/// declarations of the source's scope, [scopeWidgets], and its own,
/// [widgetDecls]; null without the generic source, which a module's widget
/// declaration then has none to serve.
_Elicitation? _part2(
    DispatcherSource? dispatcher,
    _Names names,
    Module m,
    List<InteractiveType> interactive,
    Map<String, String> scopeWidgets,
    WidgetDeclarations widgetDecls,
    TypeEnvironment? scope,
    Map<String, TypeDef> copies,
    bool layer) {
  if (dispatcher != null) {
    return _elicitation(
        dispatcher,
        names.inst!,
        m,
        interactive,
        names.added,
        names.procTaken,
        names.typeTaken,
        {...scopeWidgets, ...widgetDecls.byModedType},
        scope,
        names.drawn,
        copies);
  }
  if (!layer && widgetDecls.byModedType.isNotEmpty) {
    final d = widgetDecls.positions.first;
    throw CompileError(
        'A widget declaration, and no dispatcher\'s generic source to build '
        'the construct processes it serves', d.$1, d.$2, phase: 'analyzer');
  }
  return null;
}

/// The volitional procedures [parsed] imports, `imported procedure
/// (T)*N#p(T1, ..., Tn)`, by N#p/n, each with its record and its declaration
/// as the front end reads it, `imported procedure N#p(T1, ..., Tn, T)`.
Map<String, (VolitionalCall, ProcDecl)> _importedVolitional(_Parsed parsed) {
  final out = <String, (VolitionalCall, ProcDecl)>{};
  for (final v in parsed.declarations) {
    final module = v.module;
    if (module == null) continue;
    final decl = parsed.module.procDeclarations
        .where((d) =>
            d.imported &&
            d.modulePath == module &&
            d.name == v.name &&
            d.arity == v.arity + 1)
        .firstOrNull;
    if (decl == null) continue;
    out.putIfAbsent('$module#${v.name}/${v.arity}',
        () => (VolitionalCall.of(v.name, v.arity, decl), decl));
  }
  return out;
}

/// A declaration with no clauses as the compiled module carries it: the
/// import of a volitional procedure as the import of its asking clause, its
/// source arguments and the ask stream, "a volitional procedure's
/// declaration being its asking clause's" (vGLP, sections/parts/canonical-
/// compilation.tex); the import of an ordinary procedure that reaches a
/// question with its ask stream added; any other as it is.
ProcDecl _bareCompiled(
    ProcDecl d,
    Map<String, (VolitionalCall, ProcDecl)> importedVolitional,
    bool Function(String module, String sig) importReaches,
    _AddedTypes added) {
  final module = d.modulePath;
  if (!d.imported || module == null) return d;
  final n = d.arity - 1;
  final List<TypeExpr> args;
  if (n >= 0 && importedVolitional.containsKey('$module#${d.name}/$n')) {
    args = d.argTypes.sublist(0, n);
  } else if (importReaches(module, d.key)) {
    args = d.argTypes;
  } else {
    return d;
  }
  return ProcDecl(d.name, [...args, added.stream(d.line, d.column)], d.line,
      d.column,
      typeParams: added.paramsFor(d.typeParams),
      imported: true,
      modulePath: module);
}

/// The type names [t] references, in prefix order.
Iterable<String> typeNamesOf(TypeExpr t) sync* {
  if (t is TypeRef) {
    yield t.name;
    for (final a in t.typeArgs) {
      yield* typeNamesOf(a);
    }
  } else if (t is StructAlt) {
    for (final a in t.args) {
      yield* typeNamesOf(a);
    }
  } else if (t is ListConsAlt) {
    yield* typeNamesOf(t.head);
    yield* typeNamesOf(t.tail);
  } else if (t is DiffListAlt) {
    yield* typeNamesOf(t.content);
    yield* typeNamesOf(t.hole);
  }
}

/// [t] with each type name renamed by [rename], the same object where none
/// is renamed.
TypeExpr _renameTypeNames(TypeExpr t, String Function(String) rename) =>
    mapTypeRefs(t, (r) {
      final name = rename(r.name);
      final args = [for (final a in r.typeArgs) _renameTypeNames(a, rename)];
      var same = name == r.name;
      for (var i = 0; same && i < args.length; i++) {
        same = identical(args[i], r.typeArgs[i]);
      }
      return same
          ? r
          : TypeRef(name, r.line, r.column, isInput: r.isInput, typeArgs: args);
    });

/// Whether [a], in the scope [ra], and [b], in the scope [rb], are one type:
/// the same definition, alternative by alternative, each name in it one type
/// in the two scopes.  Two that are absent are one.
bool _sameType(TypeDef? a, TypeDef? Function(String) ra, TypeDef? b,
    TypeDef? Function(String) rb, Set<String> seen) {
  if (a == null || b == null) return a == null && b == null;
  if (!seen.add('${a.name}\u0000${b.name}')) return true;
  String body(TypeDef td) => '${td.typeParams.join(',')}::='
      '${td.alternatives.map(typeSource).join(' ; ')}';
  if (body(a) != body(b)) return false;
  for (final alt in a.alternatives) {
    for (final n in typeNamesOf(alt)) {
      if (a.typeParams.contains(n)) continue;
      if (!_sameType(ra(n), ra, rb(n), rb, seen)) return false;
    }
  }
  return true;
}

// ---------------------------------------------------------------------------
// The procedures of another module that reach a question
// ---------------------------------------------------------------------------
//
// "A procedure that reaches a question is exported, imported and shared as
// any procedure is, with its ask stream added, so the questions of a program
// are those of all its modules" (vGLP at a89a751, sections/parts/canonical-
// compilation.tex).  Which procedures of a module N reach a question is read
// off N's source ([reachingSignatures]), its own calls and those of the
// procedures it imports and calls from its scope; the loader reads them off
// every source of the program at once ([programReaching]), a module reaching
// a question through another's.

/// The procedures of the vGLP source [text] that reach a question, by every
/// signature an importer may name one by, each to its source signature p/n:
/// p/n itself; p/(n+1), the compiled procedure with its ask stream, which the
/// GLP module forming the initial goal imports, where no other procedure of
/// the source has that signature; and, of a volitional procedure q, q1/(n+2),
/// its guarded clauses under their fresh name.  [reachingOf] and
/// [scopeReaching] are as for [compileCanonical]: the procedures of the
/// modules [text] imports from, and of its scope, that reach one.  Null where
/// [text] is not read by the front end, the old syntax among them: no
/// procedure of it reaches a question by the canonical compilation, its own
/// compilation refusing it where it is no program.
Map<String, String>? reachingSignatures(String text,
    {ReachingReader? reachingOf,
    Map<String, VolitionalCall?> scopeReaching = const {}}) {
  final front = VglpFront.of(text);
  if (front == null) return null;
  final reaching = programReaching({'': front}, target: (_, g) {
    if (g is RemoteGoal) {
      final inner = g.goal;
      final sig = '${inner.functor}/${inner.arity}';
      return reachingOf?.call(g.staticModuleName)?[sig] == sig
          ? ('*', sig)
          : null;
    }
    final sig = '${g.functor}/${g.args.length}';
    return scopeReaching.containsKey(sig) ? ('*', sig) : null;
  })['']!;
  final out = <String, String>{};
  for (final s in reaching) {
    out[s] = s;
    final slash = s.lastIndexOf('/');
    final name = s.substring(0, slash);
    final n = int.parse(s.substring(slash + 1));
    final compiled = '$name/${n + 1}';
    if (front.volitional.containsKey(s) || !front.own.contains(compiled)) {
      out[compiled] = s;
    }
    final v = front.guardedNames[s];
    if (v != null) out['$v/${n + 2}'] = s;
  }
  // A source in neither syntax none of whose procedures reaches a question
  // is a GLP module.
  if (out.isEmpty && !isPaperSyntaxSource(text)) return null;
  return out;
}

/// A vGLP source as the loader reads it before it compiles any module of the
/// program: what the questions of the linked program, and which of its
/// procedures reach one, are read from.
class VglpFront {
  /// The source's own volitional procedures, by source signature p/n.
  final Map<String, VolitionalCall> volitional;

  /// The fresh name of each one's guarded clauses, by source signature.
  final Map<String, String> guardedNames;

  /// The volitional procedures it imports, by N#p/n.
  final Map<String, VolitionalCall> importedVolitional;

  /// Its interactive types, its own volitional procedures' and then those it
  /// imports, in the order of their declarations: the type, its mode, its
  /// procedure's type parameters, and where it is declared.
  final List<DeclaredInteractive> interactive;

  /// The signatures the source defines or declares, a volitional procedure
  /// by its source arity: a call of one is the source's own.
  final Set<String> own;

  /// The calls of each of its procedures, by source signature.
  final Map<String, List<Goal>> calls;

  /// The source's own type definitions, by name.
  final Map<String, TypeDef> types;

  VglpFront._(this.volitional, this.guardedNames, this.importedVolitional,
      this.interactive, this.own, this.calls, this.types);

  /// The front of [text]; null where it is not read by the front end, the
  /// old syntax and a display declaration among what it does not read.
  static VglpFront? of(String text) {
    final _Parsed parsed;
    try {
      parsed = _parse(extractWidgetDeclarations(text).stripped);
    } on CompileError {
      return null;
    }
    final m = parsed.module;
    if (m.displayDecls.isNotEmpty) return null;
    final decls = {
      for (final d in m.procDeclarations)
        if (!d.imported) d.key: d
    };
    final taken = _namesUsed(m);
    final volitional = <String, VolitionalCall>{};
    final guarded = <String, String>{};
    final interactive = <DeclaredInteractive>[];
    for (final v in parsed.declarations) {
      if (v.module != null) continue;
      final decl = decls['${v.name}/${v.arity + 1}'];
      if (decl == null) continue;
      final sig = '${v.name}/${v.arity}';
      if (volitional.containsKey(sig)) continue;
      volitional[sig] = VolitionalCall.of(v.name, v.arity, decl);
      guarded[sig] = _fresh('${v.name}1', taken);
      interactive.add(DeclaredInteractive(decl.argTypes.last,
          decl.isInputArg(v.arity), decl.typeParams, v.line, v.column,
          question: _questionOf(decl)));
    }
    final imported = <String, VolitionalCall>{};
    for (final e in _importedVolitional(parsed).entries) {
      imported[e.key] = e.value.$1;
      final d = e.value.$2;
      interactive.add(DeclaredInteractive(d.argTypes.last,
          d.isInputArg(e.value.$1.arity), d.typeParams, d.line, d.column,
          question: _questionOf(d)));
    }
    final calls = <String, List<Goal>>{};
    for (final p in m.procedures) {
      final asked = p.arity > 0 &&
          volitional.containsKey('${p.name}/${p.arity - 1}');
      final sig = asked ? '${p.name}/${p.arity - 1}' : p.signature;
      calls.putIfAbsent(sig, () => []).addAll(
          p.clauses.expand((c) => _goals(c.body ?? const <Goal>[])));
    }
    return VglpFront._(
        volitional,
        guarded,
        imported,
        interactive,
        {...decls.keys, for (final p in m.procedures) p.signature,
          ...volitional.keys},
        calls,
        {for (final td in m.typeDefs) td.name: td});
  }
}

/// The procedures of each source of a program that reach a question, by
/// source signature, each source by its key in [fronts]: "A procedure of M
/// reaches a question if it is volitional or a clause of it calls a procedure
/// that does" (vGLP, Definition "Canonical Compilation"), the least fixpoint
/// over the calls of every module of the program.  [target] names the
/// procedure of another source a call that is not the caller's own reaches
/// --- a call N # p(...) the procedure p of the module N names, a call p(...)
/// the p of the caller's scope --- as its source's key and its signature, or
/// null where it names none; a key not in [fronts] stands for a procedure
/// known to reach one.  A call of a volitional procedure a source imports
/// reaches one by its declaration.
Map<String, Set<String>> programReaching(Map<String, VglpFront> fronts,
    {required (String, String)? Function(String key, Goal call) target}) {
  final reaching = {
    for (final e in fronts.entries) e.key: {...e.value.volitional.keys}
  };
  bool reachesTarget((String, String)? t) =>
      t != null &&
      (!fronts.containsKey(t.$1) || reaching[t.$1]!.contains(t.$2));
  bool callReaches(String key, VglpFront front, Goal g) {
    if (g is SpawnGoal) return callReaches(key, front, g.innerGoal);
    if (g is RemoteGoal) {
      final inner = g.goal;
      if (inner is RemoteGoal) return false;
      if (front.importedVolitional.containsKey(
          '${g.staticModuleName}#${inner.functor}/${inner.arity}')) {
        return true;
      }
      return reachesTarget(target(key, g));
    }
    final sig = '${g.functor}/${g.args.length}';
    if (reaching[key]!.contains(sig)) return true;
    if (front.own.contains(sig)) return false;
    return reachesTarget(target(key, g));
  }

  var changed = true;
  while (changed) {
    changed = false;
    for (final e in fronts.entries) {
      final r = reaching[e.key]!;
      for (final pc in e.value.calls.entries) {
        if (r.contains(pc.key)) continue;
        if (pc.value.any((g) => callReaches(e.key, e.value, g))) {
          r.add(pc.key);
          changed = true;
        }
      }
    }
  }
  return reaching;
}

// ---------------------------------------------------------------------------
// Part 2: the dispatcher and the construct processes
// ---------------------------------------------------------------------------

/// What the compilation emits of the dispatcher's generic source and the
/// construct processes.
class _Elicitation {
  final List<TypeDef> typeDefs;
  final List<ProcDecl> procDecls;
  final List<Procedure> procedures;
  final String constructs;
  final String dispatchName;
  final String constructName;
  final Map<String, String> widgets;

  _Elicitation(this.typeDefs, this.procDecls, this.procedures, this.constructs,
      this.dispatchName, this.constructName, this.widgets);
}

_Elicitation _elicitation(
    DispatcherSource dispatcher,
    InstantiatedDispatcher inst,
    Module m,
    List<InteractiveType> interactive,
    _AddedTypes added,
    Set<String> procTaken,
    Set<String> typeTaken,
    Map<String, String> widgets,
    TypeEnvironment? scope,
    String drawn,
    Map<String, TypeDef> copies) {
  // Every name is fresh against the program's and against the names the
  // compilation has already given.
  String freshProc(String stem) => _fresh(stem, procTaken);
  final constructName = freshProc(constructHook);
  final constructsName = freshProc(constructsHook);

  final generic = GenericNames(
    dispatch: inst.proc(dispatchEntry),
    constructs: constructsName,
    runEnd: inst.proc('run_end'),
    run: (f) => freshProc('run_$f'),
    view: (f) => _fresh('View_$f', typeTaken),
    consViews: inst.proc('cons_views'),
    allDone: inst.proc('all_done'),
    path: inst.proc('path'),
    formString: inst.proc('form_string'),
    formInteger: inst.proc('form_integer'),
    formNumber: inst.proc('form_number'),
    formReal: inst.proc('form_real'),
    formConstant: inst.proc('form_constant'),
    formModule: inst.proc('form_module'),
    formedType: inst.type('Formed'),
    doneType: inst.type('Done'),
    questionedType: inst.type('Questioned'),
    drawn: drawn,
    inputsType: '${inst.type(inputsTypeName)}($drawn)',
    spawnType: inst.type(spawnTypeName),
    output: (stem) => freshProc(stem),
    askType: added.ask,
  );

  // The source's own types first, then those copied from the program's
  // other modules, then its scope's, then the root's.
  final own = {for (final td in m.typeDefs) td.name: td};
  final outer = scope ?? TypeEnvironment.empty();
  TypeDef? resolve(String name) =>
      own[name] ??
      copies[name] ??
      outer.typeTemplates[name] ??
      outer.types[name];

  // Each interactive type once: its construct process is the program's
  // (Definition "Canonical Compilation").
  final types = <InteractiveType>[];
  final seen = <String>{};
  // Each by its functor: two modules' types of one name are two questions.
  for (final t in interactive) {
    if (!seen.add(t.functor)) continue;
    types.add(t);
  }
  // A declaration names a moded type and holds wherever a position of an
  // interactive variable is of it; one naming a type no position is of is
  // unused, as an unused type definition is.
  final constructs = buildConstructs(
    types: types,
    constructName: constructName,
    questionType: added.question,
    generic: generic,
    resolve: resolve,
    declared: widgets,
    fresh: freshProc,
    output: resolve(outputTypeName),
    widgetAlternative: (functor, arity) {
      // The type in scope that declares the widget term: the source's own
      // first, the platform printing it (vGLP 0eeea71, Section 5.4), then
      // those copied, then its scope's.
      for (final td in [
        ...own.values,
        ...copies.values,
        ...outer.typeTemplates.values,
        ...outer.types.values
      ]) {
        for (final a in td.alternatives) {
          if (a is StructAlt && a.functor == functor && a.arity == arity) {
            return typeSource(a);
          }
        }
      }
      return null;
    },
  );

  // The generic procedures emitted: those reached from the dispatcher's entry
  // point and from those the construct processes call.
  // Those the construct processes call: a procedure of views.glp is well
  // typed at the types its calls give it, and one no call instantiates has
  // no well-typing (TGLP, parameterized-types.tex, sec:abstract-parameters).
  bool called(String g) => RegExp(
          '(?<![A-Za-z0-9_])${RegExp.escape(inst.proc(g))}\\(')
      .hasMatch(constructs.source);
  final reached = reachableGeneric(dispatcher,
      [dispatchEntry, ...GenericNames.used.where(called)]);
  final emittedNames = {for (final g in reached) inst.procNames[g]!};
  return _Elicitation(
    inst.typeDefs,
    [
      for (final d in inst.procDecls)
        if (emittedNames.contains(d.name)) d
    ],
    [
      for (final p in inst.procedures)
        if (emittedNames.contains(p.name)) p
    ],
    constructs.source,
    inst.proc(dispatchEntry),
    constructName,
    constructs.widgets,
  );
}

// ---------------------------------------------------------------------------
// Widget declarations: T =::= W, read from the source text
// ---------------------------------------------------------------------------

/// The widget declarations of a source, and its text with each blanked out,
/// its lines kept, for GLP's lexer, which has no token =::=.
class WidgetDeclarations {
  final String stripped;

  /// The widget each declaration names, an atom, by its moded type as
  /// written: 'Card' inbox_card.
  final Map<String, String> byModedType;

  /// Where each declaration begins, line and column, in source order.
  final List<(int, int)> positions;

  WidgetDeclarations(this.stripped, this.byModedType, this.positions);
}

/// Read the widget declarations `T =::= W.` of [text]: T a moded type, W an
/// atom naming a widget of the construct family (Definition "Widget
/// Declaration, Default Widget"; vGLP 2026-10-01 23:55 UTC, E, Q3).
WidgetDeclarations extractWidgetDeclarations(String text) {
  if (!text.contains('=::=')) {
    return WidgetDeclarations(text, const {}, const []);
  }
  final chars = text.split('');
  final byType = <String, String>{};
  final positions = <(int, int)>[];
  var i = 0;
  int? itemStart;
  while (i < text.length) {
    final c = text[i];
    if (c == '%') {
      while (i < text.length && text[i] != '\n') {
        i++;
      }
      continue;
    }
    if (c == '\'' || c == '"') {
      itemStart ??= i;
      i = _skipQuoted(text, i);
      continue;
    }
    if (c.trim().isEmpty) {
      i++;
      continue;
    }
    itemStart ??= i;
    if (text.startsWith('=::=', i)) {
      final start = itemStart;
      final end = _itemEnd(text, i + 4);
      final (line, column) = _lineColumn(text, start);
      if (end < 0) {
        throw CompileError(
            'A widget declaration "T =::= W" with no full stop', line, column,
            phase: 'parser');
      }
      final left = text.substring(start, i).trim();
      final right = text.substring(i + 4, end).trim();
      final key = _widgetType(left, line, column);
      final widget = _widgetAtom(right, line, column);
      if (byType.containsKey(key)) {
        throw CompileError(
            'Two widget declarations for the moded type $key', line, column,
            phase: 'parser');
      }
      byType[key] = widget;
      positions.add((line, column));
      for (var k = start; k <= end; k++) {
        if (chars[k] != '\n') chars[k] = ' ';
      }
      i = end + 1;
      itemStart = null;
      continue;
    }
    if (c == '.' && _isFullStop(text, i)) {
      itemStart = null;
    }
    i++;
  }
  return WidgetDeclarations(chars.join(), byType, positions);
}

/// The index past the quoted atom or string literal opening at [i].
int _skipQuoted(String text, int i) {
  final q = text[i];
  var j = i + 1;
  while (j < text.length) {
    if (text[j] == '\\') {
      j += 2;
      continue;
    }
    if (text[j] == q) return j + 1;
    j++;
  }
  return j;
}

/// Whether the `.` at [i] ends an item: followed by whitespace, a comment or
/// the end of the text.
bool _isFullStop(String text, int i) =>
    i + 1 >= text.length || text[i + 1].trim().isEmpty || text[i + 1] == '%';

/// The index of the full stop ending the item that goes on at [from], or -1.
int _itemEnd(String text, int from) {
  var i = from;
  while (i < text.length) {
    final c = text[i];
    if (c == '%') {
      while (i < text.length && text[i] != '\n') {
        i++;
      }
      continue;
    }
    if (c == '\'' || c == '"') {
      i = _skipQuoted(text, i);
      continue;
    }
    if (c == '.' && _isFullStop(text, i)) return i;
    i++;
  }
  return -1;
}

(int, int) _lineColumn(String text, int offset) {
  var line = 1, column = 1;
  for (var k = 0; k < offset; k++) {
    if (text[k] == '\n') {
      line++;
      column = 1;
    } else {
      column++;
    }
  }
  return (line, column);
}

/// The moded type a widget declaration names, as written: parsed as the
/// argument type of an imported declaration, which has no clauses.
String _widgetType(String left, int line, int column) {
  try {
    final m = Parser(Lexer('imported procedure m#w($left).').tokenize())
        .parseModule();
    final d = m.procDeclarations.single;
    if (d.argTypes.length == 1) return typeSource(d.argTypes.single);
  } on Object {
    // reported below
  }
  throw CompileError(
      'A widget declaration "T =::= W" whose T, "$left", is not a moded type',
      line, column, phase: 'parser');
}

/// The widget a declaration names: an atom (vGLP 2026-10-01 23:55 UTC, E,
/// Q3), as its constant.  An atom is a string, and a quoted name and a
/// double-quoted string are two spellings of one string (GLP-Spec
/// appendix-lp.tex, Definition "Logic Programs Syntax"), so `'inbox_card'`
/// and `"inbox_card"` name one widget.  Or the atom applied to the list of
/// the labels its declaration gives the type's constructors,
/// `w([label(f, "S"), label(f, 3, "S")])`, or the buttons of a platform's
/// request type, `social_menu([button("Join", [act(...)])])`
/// (programs/vglp/cva/compiler/README.md, 6; vGLP, Section 6.2, "The words a
/// platform shows"): its text as [DeclaredWidget.source] writes it, which
/// [DeclaredWidget.parse] reads back.
String _widgetAtom(String right, int line, int column) {
  if (RegExp(r'^[a-z][A-Za-z0-9_]*$').hasMatch(right)) return right;
  final q = right.isEmpty ? '' : right[0];
  if (right.length >= 2 && (q == "'" || q == '"') && right.endsWith(q)) {
    final toks = Lexer(right).tokenize();
    if (toks.length == 2 &&
        (toks.first.type == TokenType.ATOM ||
            toks.first.type == TokenType.STRING)) {
      return toks.first.lexeme;
    }
  }
  final labelled = DeclaredWidget.tryParse(right);
  if (labelled != null) return labelled.source;
  throw CompileError(
      'A widget declaration "T =::= W" whose W, "$right", is not an atom '
      'naming a widget, nor one applied to the list of its labels, each '
      'label(F, S) or label(F, I, S), F a constructor, I a place of it and S '
      'a string, or of its buttons, button(S, Acts), each act '
      'act(F, M, Pre, Binds, Fields, Same, Text)', line, column,
      phase: 'parser');
}

/// A widget a declaration names, with the labels it gives (vGLP 1126f4f,
/// Section 6.2, "The words a platform shows"): its [name], an atom naming a
/// widget of the construct family, and the labels it gives the constructors
/// of its type, `label(F, S)`, the constructor F --- a tuple's functor or a
/// constant --- labelled S, and `label(F, I, S)`, the I-th argument of the
/// tuple of functor F, a field of its form, labelled S.  The labels hold
/// within the widget of the declared type, the types under it included,
/// down to a type a declaration of its own names (constructs.dart,
/// `_widget`).
class DeclaredWidget {
  final String name;

  /// The label of each constructor, by its functor or its constant.
  final Map<String, String> constructors;

  /// The label of each place, by `F/I`, F the functor and I the place,
  /// from 1.
  final Map<String, String> places;

  /// The buttons of the request type, in the order of the pragmas: "for its
  /// request type, a menu of the buttons and the fields of the contract's
  /// acts" (vGLP, Section 6.2, "The words a platform shows";
  /// programs/vglp/cva/compiler/README.md, 6).
  final List<DeclaredButton> buttons;

  const DeclaredWidget(this.name,
      [this.constructors = const {},
      this.places = const {},
      this.buttons = const []]);

  /// The declaration's widget as the map of widget declarations carries it
  /// ([WidgetDeclarations.byModedType]): its name alone, or its name applied
  /// to its labels, `w([label(f, 'S'), label(f, 3, 'S')])`, and its buttons.
  String get source {
    if (constructors.isEmpty && places.isEmpty && buttons.isEmpty) return name;
    final ls = [
      for (final e in constructors.entries)
        'label(${constantSource(e.key)}, ${constantSource(e.value)})',
      for (final e in places.entries)
        'label(${constantSource(e.key.substring(0, e.key.lastIndexOf('/')))}, '
            '${e.key.substring(e.key.lastIndexOf('/') + 1)}, '
            '${constantSource(e.value)})',
      for (final b in buttons) b.source,
    ];
    return '${constantSource(name)}([${ls.join(', ')}])';
  }

  /// The `W` of the term `named(W, D)` the widget is drawn by: "the widget W
  /// its declaration gives, a term of the construct family" (vGLP e22e2ad,
  /// Section 6.3): its name, and, where it declares buttons, the widget whole,
  /// its text, from which the construct family reads the term ([parse]).
  String get drawnAs => buttons.isEmpty ? name : source;

  /// [drawnAs] as a term of the program's person-channel union T, printed:
  /// "the term W' a widget declaration names is a name or a name applied to
  /// arguments, as the request type's menu is applied to its buttons and
  /// fields" (vGLP 668df7d, Section 6.3, the paragraph after the construct
  /// process; programs/self.glp, `named(T, Widget(T))`).  Until 2026-11-10
  /// the whole was one quoted constant.
  String get drawnTerm => buttons.isEmpty ? constantSource(name) : source;

  /// The arity of [drawnTerm]: 0 for the name alone, 1 for the name applied
  /// to its list.
  int get drawnArity => buttons.isEmpty ? 0 : 1;

  /// The widget [w] names, as [source] writes it or as a declaration writes
  /// it.
  static DeclaredWidget parse(String w) =>
      tryParse(w) ?? DeclaredWidget(w);

  /// The widget [w] names, an atom applied to the list of its labels, or
  /// null where [w] is not one.
  static DeclaredWidget? tryParse(String w) {
    Term? t;
    try {
      final program = Parser(Lexer('w($w).').tokenize()).parseModule();
      final head = program.procedures.single.clauses.single.head;
      if (head.args.length == 1) t = head.args.single;
    } on Object {
      return null;
    }
    if (t is! StructTerm || t.args.length != 1) return null;
    final constructors = <String, String>{};
    final places = <String, String>{};
    final buttons = <DeclaredButton>[];
    Term? cell = t.args.single;
    while (cell is ListTerm && !cell.isNil) {
      final l = cell.head;
      if (l is! StructTerm || l.args.isEmpty) return null;
      final f = _labelConstant(l.args.first);
      if (f == null) return null;
      if (l.functor == 'label') {
        if (!_label(l, f, constructors, places)) return null;
      } else if (l.functor == 'button' && l.args.length == 2) {
        final b = _button(l, f);
        if (b == null) return null;
        buttons.add(b);
      } else {
        return null;
      }
      cell = cell.tail;
    }
    if (cell is! ListTerm || !cell.isNil) return null;
    return DeclaredWidget(t.functor, constructors, places, buttons);
  }

  /// `label(F, S)`, the constructor F labelled S, or `label(F, I, S)`, its
  /// place I labelled S.
  static bool _label(StructTerm l, String f, Map<String, String> constructors,
      Map<String, String> places) {
    final s = _labelConstant(l.args.last);
    if (s == null) return false;
    if (l.args.length == 2) {
      constructors[f] = s;
    } else if (l.args.length == 3) {
      final i = _int(l.args[1]);
      if (i == null) return false;
      places['$f/$i'] = s;
    } else {
      return false;
    }
    return true;
  }

  /// `button(B, Acts)` (programs/vglp/cva/compiler/README.md, 6).
  static DeclaredButton? _button(StructTerm l, String label) {
    final xs = _items(l.args[1]);
    if (xs == null) return null;
    final acts = <DeclaredAct>[];
    for (final x in xs) {
      final a = _act(x);
      if (a == null) return null;
      acts.add(a);
    }
    return DeclaredButton(label, acts);
  }

  /// `act(F, M, Roles, Pre, Binds, Fields, Same, Text)`.
  static DeclaredAct? _act(Term x) {
    if (x is! StructTerm || x.functor != 'act' || x.args.length != 8) {
      return null;
    }
    final f = _labelConstant(x.args[0]);
    final m = _int(x.args[1]);
    final roles = _ints(x.args[2]);
    final pre = _conditions(x.args[3]);
    final binds = _ints(x.args[4]);
    final fields = _fields(x.args[5]);
    final same = _conditions(x.args[6]);
    final text = _words(x.args[7]);
    if (f == null || m == null || roles == null || pre == null ||
        binds == null || fields == null || same == null || text == null) {
      return null;
    }
    return DeclaredAct(f, m, roles, pre, binds, fields, same, text);
  }

  /// `Preconds`: a list of `req(P, As)`, `forb(P, As)`, `unless(P, As)`,
  /// `proved(Q, Ws, P, As)` and `same(K, J)`.
  static List<ActCondition>? _conditions(Term t) {
    final xs = _items(t);
    if (xs == null) return null;
    final out = <ActCondition>[];
    for (final x in xs) {
      final c = _condition(x);
      if (c == null) return null;
      out.add(c);
    }
    return out;
  }

  static ActCondition? _condition(Term x) {
    if (x is! StructTerm) return null;
    if ((x.functor == 'same' || x.functor == 'size') && x.args.length == 2) {
      final k = _int(x.args[0]), j = _int(x.args[1]);
      if (k == null || j == null) return null;
      return ActCondition(x.functor, '', [k, j]);
    }
    // `calc(P, E, K)`: the place P that the constraint determines, of the kind K, `num` or `const`, E over `at(K)`, `lit(N)`, `plus`, `minus`, `mul` and `fn(F, Es)`, a function the owner of a value type gives (programs/vglp/cva/compiler/README.md, 43, 44; OSPM, act-schemas-local: "A variable the constraint determines from the variables the schema-binding binds is bound by the schema-binding to the value the constraint gives it, which the proposer's machine computes and the request names").  The platform computes it when the request reaches it (vGLP #35, 2026-11-25 22:59 UTC); the form puts a placeholder there.
    if (x.functor == 'calc' && x.args.length == 3) {
      final p = _int(x.args[0]);
      final e = CalcExpr.of(x.args[1]);
      final k = _labelConstant(x.args[2]);
      if (p == null || e == null || (k != 'num' && k != 'const')) return null;
      return ActCondition('calc', '', [p, e, k]);
    }
    if (x.functor == 'proved' && x.args.length == 4) {
      final q = _labelConstant(x.args[0]), p = _labelConstant(x.args[2]);
      final ws = _items(x.args[1]);
      final as_ = _condArgs(x.args[3]);
      if (q == null || p == null || ws == null || as_ == null) return null;
      final wc = [for (final w in ws) _labelConstant(w)];
      if (wc.contains(null)) return null;
      return ActCondition('proved', p, as_,
          proves: q, provesArgs: [for (final w in wc) w!]);
    }
    if ((x.functor == 'req' || x.functor == 'forb' || x.functor == 'unless') &&
        x.args.length == 2) {
      final p = _labelConstant(x.args[0]);
      final as_ = _condArgs(x.args[1]);
      if (p == null || as_ == null) return null;
      return ActCondition(x.functor, p, as_);
    }
    return null;
  }

  /// The places of an atom's arguments: `at(K)`, the int K; `grp(J, K)`, the
  /// pair; or `any`, null.
  static List<Object?>? _condArgs(Term t) {
    final as_ = _items(t);
    if (as_ == null) return null;
    final out = <Object?>[];
    for (final a in as_) {
      if (a is StructTerm && a.functor == 'at' && a.args.length == 1) {
        final k = _int(a.args[0]);
        if (k == null) return null;
        out.add(k);
      } else if (a is StructTerm && a.functor == 'grp' && a.args.length == 2) {
        final j = _int(a.args[0]), k = _int(a.args[1]);
        if (j == null || k == null) return null;
        out.add((j, k));
      } else if (a is StructTerm && a.functor == 'cmp' && a.args.length == 2) {
        // `cmp(F, As)`: a compound value F(A1, ..., Ak) in the atom, each Ai a place, a compound value or `any` (vGLP #35, 2026-11-26 01:20 UTC; vGLP 5.4, "every binding of the variables of the atoms the schema requires there"; GSC, Definition "Schema with values").
        final f = _labelConstant(a.args[0]);
        final xs = _condArgs(a.args[1]);
        if (f == null || xs == null) return null;
        out.add(CmpArg(f, xs));
      } else if (_labelConstant(a) == 'any') {
        out.add(null);
      } else {
        return null;
      }
    }
    return out;
  }

  /// `Fields`: a list of `field(I, S, T)`.
  static List<DeclaredField>? _fields(Term t) {
    final xs = _items(t);
    if (xs == null) return null;
    final out = <DeclaredField>[];
    for (final x in xs) {
      if (x is! StructTerm || x.functor != 'field' || x.args.length != 3) {
        return null;
      }
      final i = _int(x.args[0]);
      final s = _labelConstant(x.args[1]);
      final ty = _labelConstant(x.args[2]);
      if (i == null || s == null || ty == null || !DeclaredField.isType(ty)) {
        return null;
      }
      out.add(DeclaredField(i, s, ty));
    }
    return out;
  }

  static int? _int(Term t) =>
      t is ConstTerm && t.value is int ? t.value as int : null;

  static List<Term>? _items(Term t) {
    final xs = <Term>[];
    Term? c = t;
    while (c is ListTerm && !c.isNil) {
      if (c.head == null) return null;
      xs.add(c.head!);
      c = c.tail;
    }
    return c is ListTerm && c.isNil ? xs : null;
  }

  static List<int>? _ints(Term t) {
    final xs = _items(t);
    if (xs == null) return null;
    final is_ = [for (final x in xs) _int(x)];
    return is_.contains(null) ? null : [for (final i in is_) i!];
  }

  static List<Object>? _words(Term t) {
    final xs = _items(t);
    if (xs == null) return null;
    final ws = <Object>[];
    for (final x in xs) {
      if (x is! StructTerm || x.args.length != 1) return null;
      if (x.functor == 'say') {
        final a = x.args.single;
        if (a is! ConstTerm || a.value is! String) return null;
        ws.add(a.value as String);
      } else if (x.functor == 'at') {
        final i = _int(x.args.single);
        if (i == null) return null;
        ws.add(i);
      } else {
        return null;
      }
    }
    return ws;
  }

  static String? _labelConstant(Term t) {
    if (t is ConstTerm && t.value is String) return t.value as String;
    if (t is StructTerm && t.args.isEmpty) return t.functor;
    if (t is ListTerm && t.isNil) return '[]';
    return null;
  }

  /// The label of the constructor [f], or null where none is given: a
  /// schema's the label of the button that names it.
  String? ofConstructor(String f) {
    final l = constructors[f];
    if (l != null) return l;
    for (final b in buttons) {
      if (b.acts.any((a) => a.schema == f)) return b.label;
    }
    return null;
  }

  /// The label of the place [i] of the constructor [f], or null: a schema's
  /// the label of its field at [i].
  String? ofPlace(String f, int i) {
    final l = places['$f/$i'];
    if (l != null) return l;
    for (final b in buttons) {
      for (final a in b.acts) {
        if (a.schema != f) continue;
        for (final x in a.fields) {
          if (x.place == i) return x.label;
        }
      }
    }
    return null;
  }
}

/// A button of a platform's request type, `button(B, Acts)`, [label] its
/// label and [acts] the acts it names (programs/vglp/cva/compiler/README.md,
/// 6; vGLP, Section 5.4, "The contract's words": "A button is of the acts it
/// names").
class DeclaredButton {
  final String label;
  final List<DeclaredAct> acts;
  const DeclaredButton(this.label, this.acts);

  String get source => 'button(${constantSource(label)}, '
      '[${[for (final a in acts) a.source].join(', ')}])';
}

/// An act of a button at one guarding role, `act(F, M, Pre, Binds, Fields,
/// Same, Text)` (programs/vglp/cva/compiler/README.md, 6): the schema [schema],
/// its functor of the request name; the place [proposer] of the viewer; [pre],
/// the atoms it requires and forbids at the proposer's role and what the
/// schemas prove; [binds], the places those atoms bind; its [fields]; [same],
/// its places possibly one person; and [text], the words of its request form,
/// each a string or the place of a person.
class DeclaredAct {
  final String schema;
  final int proposer;

  /// The places of the request that hold roles: "distinct roles are bound to
  /// distinct agents, unless the clause says of two names 'possibly one
  /// person'", and an agent variable is bound by no such rule (vGLP, Section
  /// 5.4, "Speech-act schemas as local specifications").
  final List<int> roles;
  final List<ActCondition> pre;
  final List<int> binds;
  final List<DeclaredField> fields;
  final List<ActCondition> same;
  final List<Object> text;
  const DeclaredAct(this.schema, this.proposer, this.roles, this.pre,
      this.binds, this.fields, this.same, this.text);

  String get source => 'act(${constantSource(schema)}, $proposer, '
      '[${roles.join(', ')}], '
      '[${[for (final c in pre) c.source].join(', ')}], '
      '[${binds.join(', ')}], '
      '[${[for (final f in fields) f.source].join(', ')}], '
      '[${[for (final c in same) c.source].join(', ')}], '
      '[${[
        for (final w in text)
          w is int ? 'at($w)' : 'say(${constantSource(w as String)})'
      ].join(', ')}])';
}

/// An entry of an act's `Pre` or `Same`: `req(P, As)`, `forb(P, As)`,
/// `unless(P, As)`, `proved(Q, Ws, P, As)`, `same(K, J)` or `size(S, F)`, by
/// its [kind].  Of `As`, [args] holds each argument's place: `at(K)` the int K,
/// `grp(J, K)` the pair `(J, K)`, and `any` null; of `same(K, J)`, the two
/// places; of `size(S, F)`, the set place S and the place F of the field that
/// gives its size ("The person gives the size of a set variable in a field, a
/// number", vGLP, VEUI 7db9d2e).
class ActCondition {
  final String kind;
  final String pred;
  final List<Object?> args;

  /// The atom `Q(Ws)` a `proved` entry proves.
  final String proves;
  final List<String> provesArgs;

  const ActCondition(this.kind, this.pred, this.args,
      {this.proves = '', this.provesArgs = const []});

  String get source {
    if (kind == 'same' || kind == 'size') return '$kind(${args[0]}, ${args[1]})';
    if (kind == 'calc') {
      return 'calc(${args[0]}, ${(args[1] as CalcExpr).source}, ${args[2]})';
    }
    final as_ = condArgsSource(args);
    if (kind == 'proved') {
      return 'proved(${constantSource(proves)}, '
          '[${[for (final w in provesArgs) constantSource(w)].join(', ')}], '
          '${constantSource(pred)}, $as_)';
    }
    return '$kind(${constantSource(pred)}, $as_)';
  }
}

/// A field of an act, `field(I, S, T)`: its [place], its [label] and its
/// [type], one of [types], or, for a text field, the type its variable
/// carries in the schema, a constant, as `email` or `name` (vGLP 37fe038,
/// Section 5.4: "a text by the type its variable carries in the schema where
/// it carries one, as an email address or a person's name, which constrains
/// nothing and which the field's widget is told"; programs/vglp/cva/
/// compiler/README.md, 26).
class DeclaredField {
  /// `set`, the field of a set variable, its elements (vGLP #32, GLP 90b2cee71); `value`, the field of a variable over the constants in a contract that names a compound value, which takes a ground compound term the GLP reader reads from its text, as bond(10), or else the constant of the text (vGLP #35, vglp35-functions ec7cdc31b; compiler README 45).
  static const types = {'person', 'key', 'agent', 'text', 'number', 'set', 'value'};

  /// Whether [t] is a field's type: one of [types], or a text's type, a
  /// constant naming it.
  static bool isType(String t) =>
      types.contains(t) || RegExp(r'^[a-z][A-Za-z0-9_]*$').hasMatch(t);

  /// Whether the field takes a text, of a type its variable carries or none.
  bool get isText => type == 'text' || !types.contains(type);

  final int place;
  final String label;
  final String type;
  const DeclaredField(this.place, this.label, this.type);

  String get source => 'field($place, ${constantSource(label)}, $type)';
}

// ---------------------------------------------------------------------------
// The front end: the paper's syntax as the guarded clauses it denotes
// ---------------------------------------------------------------------------

/// A declaration `procedure (T)*p(T1, ..., Tn)`, at its `procedure` token, or
/// `imported procedure (T)*N#p(T1, ..., Tn)`, [module] its N.
class _Declared {
  final String name;
  final int arity;
  final String? module;
  final int line, column;
  _Declared(this.name, this.arity, this.line, this.column, {this.module});
}

/// A clause `(A)*p(S1, ..., Sn) :- ...`, at the token of its name, which is
/// where the parser places the clause it reads.
class _Written {
  final String name;
  final int arity;
  final int line, column;
  _Written(this.name, this.arity, this.line, this.column);
}

class _Parsed {
  final Module module;
  final List<_Declared> declarations;
  final List<_Written> clauses;
  _Parsed(this.module, this.declarations, this.clauses);
}

_Parsed _parse(String text) {
  final tokens = Lexer(text).tokenize();
  final declared = <_Declared>[];
  final written = <_Written>[];
  final out = <Token>[];

  var i = 0;
  final starts = _itemStarts(tokens).toSet();
  while (i < tokens.length) {
    if (!starts.contains(i)) {
      out.add(tokens[i]);
      i++;
      continue;
    }
    final t = tokens[i];

    // The old syntax's volition guard, which the paper's syntax replaces.
    if (t.type == TokenType.STAR) {
      throw CompileError(
          'A volition guard "*(...)" in a source in the paper\'s syntax: a '
          'source is written in the old syntax or in the paper\'s, not both '
          '(vGLP, Definition "Guarded Clause, ...")',
          t.line, t.column, phase: 'parser');
    }

    // A clause (A)*p(S1, ..., Sn) :- ...  reads as p(S1, ..., Sn, A) :- ...
    if (t.type == TokenType.LPAREN) {
      final close = _matching(tokens, i);
      if (close + 2 >= tokens.length ||
          tokens[close + 1].type != TokenType.STAR ||
          tokens[close + 2].type != TokenType.ATOM) {
        throw CompileError(
            'Expected "(A)*p(S1, ..., Sn)": an interactive term in '
            'parentheses, "*" and the procedure\'s name '
            '(vGLP, Definition "Guarded Clause, ...")',
            t.line, t.column, phase: 'parser');
      }
      final interactive = tokens.sublist(i + 1, close);
      if (interactive.isEmpty) {
        throw CompileError('An empty interactive term "()"', t.line, t.column,
            phase: 'parser');
      }
      final name = tokens[close + 2];
      var j = close + 3;
      var args = <Token>[];
      if (j < tokens.length && tokens[j].type == TokenType.LPAREN) {
        final a = _matching(tokens, j);
        args = tokens.sublist(j + 1, a);
        j = a + 1;
      }
      written.add(_Written(
          name.lexeme, _countArgs(args), name.line, name.column));
      out
        ..add(name)
        ..add(_tok(TokenType.LPAREN, '(', name))
        ..addAll(args);
      if (args.isNotEmpty) out.add(_tok(TokenType.COMMA, ',', name));
      out
        ..addAll(interactive)
        ..add(_tok(TokenType.RPAREN, ')', name));
      i = j;
      continue;
    }

    // A declaration procedure (T)*p(T1, ..., Tn) reads as
    // procedure p(T1, ..., Tn, T); an imported one, imported procedure
    // (T)*N#p(T1, ..., Tn), as imported procedure N#p(T1, ..., Tn, T), which
    // the compilation makes the import of its asking clause
    // ([_bareCompiled]).
    final d = _interactiveDeclaration(tokens, i);
    if (d != null) {
      final imported =
          tokens[i].type == TokenType.ATOM && tokens[i].lexeme == 'imported';
      var name = tokens[d.nameIndex];
      if (name.type != TokenType.ATOM) {
        throw CompileError(
            'Expected the volitional procedure\'s name after "(T)*"',
            name.line, name.column, phase: 'parser');
      }
      // The module path of an imported one, N or N1#...#Nk, and the name p
      // after it.
      String? module;
      var last = d.nameIndex;
      if (imported) {
        final path = <String>[];
        while (last + 2 < tokens.length &&
            tokens[last + 1].type == TokenType.HASH &&
            tokens[last + 2].type == TokenType.ATOM) {
          path.add(tokens[last].lexeme);
          last += 2;
        }
        if (path.isEmpty) {
          throw CompileError(
              'An imported declaration of a volitional procedure names the '
              'module it is of, "imported procedure (T)*N#p(T1, ..., Tn)" '
              '(vGLP, Definition "Canonical Compilation")',
              t.line, t.column, phase: 'parser');
        }
        module = path.join('#');
        name = tokens[last];
      }
      var j = last + 1;
      var args = <Token>[];
      if (j < tokens.length && tokens[j].type == TokenType.LPAREN) {
        final a = _matching(tokens, j);
        args = tokens.sublist(j + 1, a);
        j = a + 1;
      }
      declared.add(_Declared(name.lexeme, _countArgs(args), t.line, t.column,
          module: module));
      out
        ..addAll(tokens.sublist(i, d.prefixEnd))
        ..addAll(tokens.sublist(d.nameIndex, last + 1))
        ..add(_tok(TokenType.LPAREN, '(', name))
        ..addAll(args);
      if (args.isNotEmpty) out.add(_tok(TokenType.COMMA, ',', name));
      out
        ..addAll(tokens.sublist(d.typeStart, d.typeEnd))
        ..add(_tok(TokenType.RPAREN, ')', name));
      i = j;
      continue;
    }

    out.add(t);
    i++;
  }

  final module = Parser(out).parseModule();
  return _Parsed(module, declared, written);
}

/// Where the tokens of an interactive declaration lie: its prefix
/// (`exported`, `procedure`, a parameter list) ends at [prefixEnd], its
/// interactive type is [typeStart, typeEnd), and its name is at [nameIndex].
class _DeclarationAt {
  final int prefixEnd, typeStart, typeEnd, nameIndex;
  _DeclarationAt(this.prefixEnd, this.typeStart, this.typeEnd, this.nameIndex);
}

/// The interactive declaration beginning at [s], or null: `procedure (T)*p`,
/// `procedure(X, ...) (T)*p`, either after `exported` or `imported`.
_DeclarationAt? _interactiveDeclaration(List<Token> tokens, int s) {
  var j = s;
  if (j < tokens.length &&
      tokens[j].type == TokenType.ATOM &&
      (tokens[j].lexeme == 'exported' || tokens[j].lexeme == 'imported')) {
    j++;
  }
  if (j >= tokens.length || tokens[j].type != TokenType.PROCEDURE) return null;
  j++;
  if (j >= tokens.length || tokens[j].type != TokenType.LPAREN) return null;
  final k = _matching(tokens, j);
  if (k + 1 < tokens.length && tokens[k + 1].type == TokenType.STAR) {
    return _DeclarationAt(j, j + 1, k, k + 2);
  }
  // A parameter list, then the interactive type.
  if (k + 1 < tokens.length && tokens[k + 1].type == TokenType.LPAREN) {
    final m = _matching(tokens, k + 1);
    if (m + 1 < tokens.length && tokens[m + 1].type == TokenType.STAR) {
      return _DeclarationAt(k + 1, k + 2, m, m + 2);
    }
  }
  return null;
}

/// The indices at which a top-level item --- a declaration, a definition or a
/// clause --- begins: the first token, and each token after a full stop.
List<int> _itemStarts(List<Token> tokens) {
  final starts = <int>[];
  var depth = 0;
  var atStart = true;
  for (var i = 0; i < tokens.length; i++) {
    final t = tokens[i].type;
    if (t == TokenType.EOF) break;
    if (atStart && depth == 0) starts.add(i);
    atStart = false;
    if (t == TokenType.LPAREN ||
        t == TokenType.LBRACKET ||
        t == TokenType.LBRACE) {
      depth++;
    } else if (t == TokenType.RPAREN ||
        t == TokenType.RBRACKET ||
        t == TokenType.RBRACE) {
      if (depth > 0) depth--;
    } else if (t == TokenType.DOT && depth == 0) {
      atStart = true;
    }
  }
  return starts;
}

/// The index of the bracket closing the one at [open].
int _matching(List<Token> tokens, int open) {
  var depth = 0;
  for (var i = open; i < tokens.length; i++) {
    final t = tokens[i].type;
    if (t == TokenType.LPAREN ||
        t == TokenType.LBRACKET ||
        t == TokenType.LBRACE) {
      depth++;
    } else if (t == TokenType.RPAREN ||
        t == TokenType.RBRACKET ||
        t == TokenType.RBRACE) {
      depth--;
      if (depth == 0) return i;
    } else if (t == TokenType.EOF) {
      break;
    }
  }
  final at = tokens[open];
  throw CompileError('Unbalanced "${at.lexeme}"', at.line, at.column,
      phase: 'parser');
}

/// The number of top-level comma-separated arguments in [args].
int _countArgs(List<Token> args) {
  if (args.isEmpty) return 0;
  var n = 1;
  var depth = 0;
  for (final t in args) {
    if (t.type == TokenType.LPAREN ||
        t.type == TokenType.LBRACKET ||
        t.type == TokenType.LBRACE) {
      depth++;
    } else if (t.type == TokenType.RPAREN ||
        t.type == TokenType.RBRACKET ||
        t.type == TokenType.RBRACE) {
      depth--;
    } else if (t.type == TokenType.COMMA && depth == 0) {
      n++;
    }
  }
  return n;
}

Token _tok(TokenType type, String lexeme, Token at) =>
    Token(type, lexeme, at.line, at.column);

// ---------------------------------------------------------------------------
// Checks
// ---------------------------------------------------------------------------

/// The paper's syntax has no display declaration: the redesign of 2026-09-23
/// replaced them (vGLP, Definition "Widget Declaration, Default Widget").
void _checkNoOldDesign(Module m) {
  if (m.displayDecls.isNotEmpty) {
    final d = m.displayDecls.first;
    throw CompileError(
        'A display declaration in a source in the paper\'s syntax: a source is '
        'written in the old syntax or in the paper\'s, not both',
        d.line, d.column, phase: 'analyzer');
  }
}

/// A goal of a volitional procedure is n-ary until it is asked (Definition
/// "Guarded Clause, ..."), so no body calls p with n+1 arguments.
void _checkNoAskedCall(Module m, Map<String, VolitionalProcedure> volitional) {
  final asked = {
    for (final v in volitional.values) '${v.name}/${v.arity + 1}': v
  };
  for (final p in m.procedures) {
    for (final c in p.clauses) {
      for (final g in _calls(c.body ?? const [])) {
        final v = asked['${g.functor}/${g.args.length}'];
        if (v != null) {
          throw CompileError(
              'A call of ${v.name} with ${v.arity + 1} arguments: a goal of '
              'the volitional procedure ${v.name}/${v.arity} is '
              '${v.arity}-ary until it is asked (vGLP, Definition "Guarded '
              'Clause, ...")',
              g.line, g.column, phase: 'analyzer');
        }
      }
    }
  }
}

/// The interactive term "is a term of type T, possibly a variable but not the
/// anonymous variable" (Definition "Guarded Clause, ..."), in either mode of
/// T: written `_` or `_?`, or `_Name` or `_Name?`, an anonymous variable being
/// any variable whose name begins with `_` (GLP-Spec, Remark "Anonymous
/// Variables"), it is refused.  (_) and the handle are out of the language
/// (Udi, 2026-10-03; vGLP c994328, c2e8b57, as vGLP #5 Cowork reports it).
void _checkNoAnonymousTerm(
    Module m, Map<String, VolitionalProcedure> volitional) {
  for (final v in volitional.values) {
    for (final p in m.procedures) {
      if (p.signature != '${v.name}/${v.arity + 1}') continue;
      for (final c in p.clauses) {
        if (!_isAnonymous(c.head.args.last)) continue;
        throw CompileError(
            'The clause ${_asWritten(c, v)} of ${v.name}/${v.arity}, whose '
            'interactive type ${v.typeConstant} is in '
            '${v.readerMode ? 'reader' : 'writer'} mode, has the anonymous '
            'variable as its interactive term: the interactive term is not '
            'the anonymous variable (vGLP, Definition "Guarded Clause, '
            'Volitional Procedure, ...")',
            c.line, c.column, phase: 'analyzer');
      }
    }
  }
}

/// "A clause of a volitional procedure reads an argument at an input
/// position, by a non-variable term at that position in its head or by a
/// guard on it, only if every later clause of the procedure reads it too"
/// (vGLP, Definition "Clause of a Volitional Procedure, Interactive Term").
/// The asking clause passes each
/// argument on through a pair of its own, so a later clause that does not
/// read it could be taken where the source goal takes the earlier one
/// (vGLP, the paragraph after Definition "Canonical Compilation").
///
/// The arguments are S1, ..., Sn, the interactive term A not among them: the
/// asking clause passes S1, ..., Sn through its pairs and A is matched
/// against the goal's end of its fresh interactive variable.  A position is
/// an input position where its declared type is in reader mode, as the
/// asking clause reads it ([_askingClause]).  A guard is on the argument
/// where the variable at that position occurs in it, as writer or reader.
void _checkLaterClausesRead(Module m,
    Map<String, VolitionalProcedure> volitional,
    Map<String, ProcDecl> declsByKey) {
  for (final v in volitional.values) {
    final decl = declsByKey['${v.name}/${v.arity + 1}']!;
    final p = m.procedures
        .where((p) => p.signature == '${v.name}/${v.arity + 1}')
        .firstOrNull;
    if (p == null) continue;
    bool reads(Clause c, int k) {
      final s = c.head.args[k];
      if (s is UnderscoreTerm) return false;
      if (s is! VarTerm) return true;
      for (final g in c.guards ?? const <Guard>[]) {
        if (g.args.any((t) => variableOccurs(t, (v) => v.name == s.name))) {
          return true;
        }
      }
      return false;
    }

    for (var k = 0; k < v.arity; k++) {
      if (!decl.isInputArg(k)) continue;
      for (var i = 0; i < p.clauses.length; i++) {
        if (!reads(p.clauses[i], k)) continue;
        for (var j = i + 1; j < p.clauses.length; j++) {
          final later = p.clauses[j];
          if (reads(later, k)) continue;
          final c = p.clauses[i];
          throw CompileError(
              'The clause ${_asWritten(c, v)} of the volitional procedure '
              '${v.name}/${v.arity}, at line ${c.line}, reads its argument at '
              'input position ${k + 1}, and the later clause '
              '${_asWritten(later, v)}, at line ${later.line}, does not: a '
              'clause of a volitional procedure reads an argument at an input '
              'position, by a non-variable term at that position in its head '
              'or by a guard on it, only if every later clause of the '
              'procedure reads it too (vGLP, Definition "Clause of a '
              'Volitional Procedure, Interactive Term")',
              later.line, later.column, phase: 'analyzer');
        }
      }
    }
  }
}

/// "Every call of a volitional procedure, in a clause body or in the initial
/// goal, holds a writer at each output position" (vGLP, Definition "Clause
/// of a Volitional Procedure, Interactive Term"): "at an output position the
/// asking clause's head
/// carries a reader, which a writer of the goal matches and a term of the
/// goal that is not a writer does not" (the paragraph after Definition
/// "Canonical Compilation").
///
/// The calls are those of every clause body of the source, of its own
/// volitional procedures, of those it imports ([imported], by N#p/n) and of
/// those of its scope ([scope], by p/n); the initial goal is not in the
/// source (the head comment, "The initial goal"): it is formed by a clause of
/// the GLP module that imports the compiled procedures, checked at link time
/// (program_linker.dart), or posted directly (glp_engine.dart), each by the
/// same rule, [checkWritersAtOutputs], over the record [volitionalRecord].
void _checkWritersAtOutputs(Module m,
    Map<String, VolitionalProcedure> volitional,
    Map<String, ProcDecl> declsByKey,
    {Map<String, VolitionalCall> imported = const {},
    Map<String, VolitionalCall> scope = const {}}) {
  final ownClauses = {
    for (final v in volitional.values) '${v.name}/${v.arity + 1}': v
  };
  final printer = GlpPrinter();
  String clauseOf(Procedure p, Clause c) {
    final v = ownClauses[p.signature];
    return v != null ? _asWritten(c, v) : printer.printAtom(c.head);
  }

  for (final p in m.procedures) {
    for (final c in p.clauses) {
      final body = c.body ?? const <Goal>[];
      for (final g in _goals(body)) {
        final where = 'in the clause ${clauseOf(p, c)} at line ${c.line}';
        if (g is RemoteGoal) {
          // A volitional procedure the source imports.
          final inner = g.goal;
          if (inner is RemoteGoal) continue;
          final r = imported[
              '${g.staticModuleName}#${inner.functor}/${inner.arity}'];
          if (r == null) continue;
          checkWritersAtOutputs(g, inner.args, r,
              calledAs: '${g.staticModuleName}#${r.name}', where: where);
          continue;
        }
        final sig = '${g.functor}/${g.args.length}';
        final v = volitional[sig];
        if (v == null) {
          // A volitional procedure of the source's scope.
          final r = scope[sig];
          if (r != null) {
            checkWritersAtOutputs(g, g.args, r, calledAs: r.name, where: where);
          }
          continue;
        }
        checkWritersAtOutputs(
            g,
            g.args,
            VolitionalCall.of(
                v.name, v.arity, declsByKey['${v.name}/${v.arity + 1}']!),
            calledAs: v.name,
            where: where);
      }
    }
  }
}

/// A volitional procedure as a call of it sees it: its name, its source
/// arity n, and its output positions, counted from 0 among its n arguments
/// --- those whose declared type is in writer mode (Definition "Volitional
/// Procedure, ..."; [_askingClause]).  The one record of volition that
/// crosses from the `.vglp` front to the places that check a call of a
/// compiled volitional procedure: a clause of the GLP module that forms the
/// program's initial goal (program_linker.dart) and a goal posted directly
/// (glp_engine.dart), the compiled module itself carrying no mark of it.
class VolitionalCall {
  final String name;
  final int arity;
  final List<int> outputs;

  const VolitionalCall(this.name, this.arity, this.outputs);

  /// The record of the volitional procedure [name]/[arity] declared by
  /// [decl], its declaration of arity n+1, the interactive type last.
  factory VolitionalCall.of(String name, int arity, ProcDecl decl) =>
      VolitionalCall(name, arity,
          [for (var k = 0; k < arity; k++) if (!decl.isInputArg(k)) k]);

  /// The signature of its compiled asking clause, `name/(n+1)`, which the
  /// GLP module forming the initial goal calls with the ask stream added.
  String get compiledKey => '$name/${arity + 1}';
}

/// The rule of a call of a volitional procedure: "every call of a volitional
/// procedure, in a clause body or in the initial goal, holds a writer at each
/// output position" (vGLP, Definition "Clause of a Volitional Procedure,
/// Interactive Term").  [call] is the call as
/// written, printed in the refusal; [args] its arguments, the procedure's n
/// first, an ask stream after them not read; [calledAs] the procedure as the
/// call names it, `q` or `N#q`; [where] the clause or the goal the call is in,
/// as the refusal names it.  A writer is a writer variable or an anonymous
/// variable, which "denotes a fresh writer" (GLP-Spec, Remark "Anonymous
/// Variables"); any other term --- a reader, a constant, a compound --- is
/// refused, as an error: the asking clause's head carries a reader there,
/// which only a writer of the goal matches.
void checkWritersAtOutputs(Goal call, List<Term> args, VolitionalCall v,
    {required String calledAs, required String where}) {
  bool isWriter(Term t) =>
      (t is VarTerm && !t.isReader) || (t is UnderscoreTerm && !t.isReader);
  final printer = GlpPrinter();
  for (final k in v.outputs) {
    final s = args[k];
    if (isWriter(s)) continue;
    throw CompileError(
        'The call ${printer.printGoal(call)} of the volitional procedure '
        '$calledAs/${v.arity}, $where, holds ${printer.printTerm(s)} at '
        'output position ${k + 1}, which is not a writer: every call of a '
        'volitional procedure, in a clause body or in the initial goal, '
        'holds a writer at each output position (vGLP, Definition "Clause '
        'of a Volitional Procedure, Interactive Term"), the asking '
        'clause\'s head carrying a reader '
        'there, which only a writer of the goal matches (vGLP, the paragraph '
        'after Definition "Canonical Compilation")',
        call.line, call.column, phase: 'analyzer');
  }
}

/// The volitional procedures of the vGLP source [text], each by the
/// signature of its compiled asking clause, `q/(n+1)` ([VolitionalCall]):
/// what a module compiled from [text] is called by, which its compiled
/// declarations do not say.  Empty where [text] is not in the paper's syntax
/// or not read by the front end, its own compilation refusing it where it is
/// no program.
Map<String, VolitionalCall> volitionalRecord(String text) {
  final _Parsed parsed;
  try {
    if (!isPaperSyntaxSource(text)) return const {};
    parsed = _parse(extractWidgetDeclarations(text).stripped);
  } on CompileError {
    return const {};
  }
  final decls = {
    for (final d in parsed.module.procDeclarations)
      if (!d.imported) d.key: d
  };
  final out = <String, VolitionalCall>{};
  for (final v in parsed.declarations) {
    if (v.module != null) continue;
    final decl = decls['${v.name}/${v.arity + 1}'];
    if (decl == null) continue;
    final call = VolitionalCall.of(v.name, v.arity, decl);
    out.putIfAbsent(call.compiledKey, () => call);
  }
  return out;
}

/// The head of a clause of a volitional procedure as the source writes it,
/// `(A)*p(S1, ..., Sn)`, its terms by GLP's printer (glp_printer.dart).
String _asWritten(Clause c, VolitionalProcedure v) {
  final printer = GlpPrinter();
  final args = c.head.args;
  final term = printer.printTerm(args.last);
  final rest = args.sublist(0, args.length - 1).map(printer.printTerm);
  return '($term)*${v.name}${rest.isEmpty ? '' : '(${rest.join(', ')})'}';
}

/// The calls a body makes, a placed goal by its inner goal, a call of another
/// module's procedure left out.
Iterable<Goal> _calls(List<Goal> body) =>
    _goals(body).where((g) => g is! RemoteGoal);

/// Every procedure name the module uses, so that a name the compilation adds
/// is fresh against all of them.
Set<String> _namesUsed(Module m) {
  final names = <String>{};
  for (final d in m.procDeclarations) {
    names.add(d.name);
  }
  for (final p in m.procedures) {
    names.add(p.name);
    for (final c in p.clauses) {
      for (final g in c.guards ?? const <Guard>[]) {
        names.add(g.predicate);
      }
      for (final g in _calls(c.body ?? const [])) {
        names.add(g.functor);
      }
    }
  }
  return names;
}

/// A name, [stem] or `stem_N`, fresh against [taken], which it joins.
String _fresh(String stem, Set<String> taken) {
  var name = stem;
  var n = 1;
  while (taken.contains(name)) {
    name = '${stem}_$n';
    n++;
  }
  taken.add(name);
  return name;
}

// ---------------------------------------------------------------------------
// Reaching a question
// ---------------------------------------------------------------------------

/// The procedures that reach a question, by their source signature p/n: "A
/// procedure of M reaches a question if it is volitional or a clause of it
/// calls a procedure that does" (Definition "Canonical Compilation"), the
/// least fixpoint over the source's calls.  A volitional procedure is named
/// by its source arity, which is the arity of its calls.  A call of a
/// procedure that is not the source's own --- of another module, M # p(...),
/// or of the source's scope --- reaches a question where [external] says it
/// does ([compileCanonical]).
Set<String> _reaching(Module m, Map<String, VolitionalProcedure> volitional,
    Map<String, VolitionalProcedure> askedProcs,
    bool Function(Goal) external) {
  final reaching = {for (final v in volitional.values) '${v.name}/${v.arity}'};
  var changed = true;
  while (changed) {
    changed = false;
    for (final p in m.procedures) {
      if (askedProcs.containsKey(p.signature) ||
          reaching.contains(p.signature)) {
        continue;
      }
      final calls = p.clauses.expand((c) => _goals(c.body ?? const []));
      if (calls.any((g) => _reachesBy(g, reaching, external))) {
        reaching.add(p.signature);
        changed = true;
      }
    }
  }
  return reaching;
}

/// Whether the body goal [g] calls a procedure that reaches a question: a
/// placed goal by its inner goal; one of the source's own by [reaching];
/// one of another module, or of the source's scope, by [external].
bool _reachesBy(Goal g, Set<String> reaching, bool Function(Goal) external) {
  if (g is SpawnGoal) return _reachesBy(g.innerGoal, reaching, external);
  if (g is RemoteGoal) return external(g);
  return reaching.contains('${g.functor}/${g.args.length}') || external(g);
}

/// The goals a body calls, a placed goal by its inner goal, a call of another
/// module's procedure as written.
Iterable<Goal> _goals(List<Goal> body) sync* {
  for (final g in body) {
    if (g is SpawnGoal) {
      yield* _goals([g.innerGoal]);
    } else {
      yield g;
    }
  }
}

/// The body goal [g] with [stream] added as its last argument, a placed goal
/// to its inner goal, a call of another module's procedure to the goal it
/// calls there.
Goal _withStream(Goal g, Term stream) {
  if (g is SpawnGoal) {
    return SpawnGoal(_withStream(g.innerGoal, stream), g.agentId, g.line,
        g.column);
  }
  if (g is RemoteGoal) {
    return RemoteGoal(g.module, _withStream(g.goal, stream), g.line, g.column);
  }
  return Goal(g.functor, [...g.args, stream], g.line, g.column);
}

// ---------------------------------------------------------------------------
// The types the compilation adds
// ---------------------------------------------------------------------------

/// The questions, [question], one alternative per moded interactive type, its
/// functor wrapping the type as written in its mode, t(T); and the ask
/// stream's element, [ask] at Question, Ask(Q) ::= ask(Constant, Q), one
/// ask/2 over the union of the functors (vGLP #4 Cowork, 2026-10-02 08:26
/// UTC, Q1), which the dispatcher's generic source defines (2026-10-02 21:02
/// UTC, B) and the compilation defines only where it has no generic source
/// ([emitAsk]).  An interactive type that names a type parameter of its
/// procedure gives Question that parameter, and each declaration with an ask
/// stream takes it.
class _AddedTypes {
  final String ask;
  final String question;
  final bool emitAsk;
  final List<String> params;

  /// Each moded interactive type, once, with its functor; where the types are
  /// answer types, [answers], each question, of the functor.
  final List<(TypeExpr, String)> interactiveTypes;
  final bool answers;

  _AddedTypes(this.ask, this.question, this.emitAsk, this.params,
      this.interactiveTypes, this.answers);

  List<TypeRef> _paramRefs(int l, int c) =>
      [for (final p in params) TypeRef(p, l, c)];

  /// Question, or Question(X, ...) where the interactive types name
  /// parameters.
  TypeRef questionRef(int l, int c) =>
      TypeRef(question, l, c, typeArgs: _paramRefs(l, c));

  /// Stream(Ask(Question)), the type of an ask stream; Stream(Question) where
  /// the types are answer types.
  TypeRef stream(int l, int c) => TypeRef('Stream', l, c, typeArgs: [
        answers
            ? questionRef(l, c)
            : TypeRef(ask, l, c, typeArgs: [questionRef(l, c)])
      ]);

  /// A declaration's type parameters with the questions' added.
  List<String> paramsFor(List<String> own) =>
      [...own, for (final p in params) if (!own.contains(p)) p];

  /// None where the program has no question: nothing then has an ask
  /// stream.
  List<TypeDef> get typeDefs => interactiveTypes.isEmpty
      ? const []
      : [
        TypeDef(
            question,
            [
              for (final (t, f) in interactiveTypes)
                StructAlt(f, t is StructAlt ? t.args : [t], 0, 0)
            ],
            0,
            0,
            typeParams: params),
        if (emitAsk)
          TypeDef(
              ask,
              [
                StructAlt(askFunctor, [
                  TypeRef('Constant', 0, 0),
                  TypeRef('Q', 0, 0),
                ], 0, 0)
              ],
              0,
              0,
              typeParams: const ['Q']),
      ];
}

/// The types the compilation adds, over the program's interactive types, in
/// the order of their declarations, each with the
/// type parameters of its declaration.
_AddedTypes _addedTypes(Iterable<InteractiveType> interactive,
    {required String ask,
    required String question,
    required bool emitAsk,
    required bool answers}) {
  final types = <(TypeExpr, String)>[];
  final seen = <String>{};
  final params = <String>[];
  for (final v in interactive) {
    final t = v.type;
    for (final n in typeNamesOf(t)) {
      if (v.params.contains(n) && !params.contains(n)) params.add(n);
    }
    if (seen.add(v.functor)) types.add((t, v.functor));
  }
  return _AddedTypes(ask, question, emitAsk, params, types, answers);
}

// ---------------------------------------------------------------------------
// The compiled procedures
// ---------------------------------------------------------------------------

/// A procedure's declaration with the ask stream, Stream(Ask), added.
ProcDecl _withAskStream(ProcDecl decl, String name, _AddedTypes added) =>
    ProcDecl(
        name,
        [...decl.argTypes, added.stream(decl.line, decl.column)],
        decl.line,
        decl.column,
        typeParams: added.paramsFor(decl.typeParams),
        exported: decl.exported);

/// The asking clause's declaration: the source declaration's argument types
/// and the ask stream.
ProcDecl _askingDeclaration(
        ProcDecl decl, VolitionalProcedure v, _AddedTypes added) =>
    ProcDecl(
        v.askingName,
        [
          ...decl.argTypes.sublist(0, v.arity),
          added.stream(decl.line, decl.column)
        ],
        decl.line,
        decl.column,
        typeParams: added.paramsFor(decl.typeParams),
        exported: decl.exported);

/// The asking clause
///
///     q(S1, ..., Sn, [ask(T, t(X)) | D?]) :- q1(S1', ..., Sn', X?, D).
///
/// S'_l the reader of S_l at an input position and the writer at an output
/// position, the head carrying the pair's other end; X and X? exchanged where
/// T is in writer mode; t the functor of T in Question.
Procedure _askingClause(ProcDecl decl, VolitionalProcedure v) {
  final l = decl.line, c = decl.column;
  final head = <Term>[];
  final passed = <Term>[];
  for (var k = 0; k < v.arity; k++) {
    final s = 'S${k + 1}';
    final input = decl.isInputArg(k);
    head.add(VarTerm(s, !input, l, c));
    passed.add(VarTerm(s, input, l, c));
  }
  final ask = StructTerm(askFunctor, [
    ConstTerm(v.typeConstant, l, c),
    StructTerm(v.functor, [VarTerm('X', !v.readerMode, l, c)], l, c),
  ], l, c);
  final clause = Clause(
      Atom(v.askingName, [...head, ListTerm(ask, VarTerm('D', true, l, c), l, c)],
          l, c),
      body: [
        Goal(
            v.guardedName,
            [
              ...passed,
              VarTerm('X', v.readerMode, l, c),
              VarTerm('D', false, l, c),
            ],
            l,
            c),
      ],
      line: l,
      column: c);
  return Procedure(v.askingName, v.arity + 1, [clause], l, c);
}

/// The clauses of q as guarded clauses of arity n+1, named q1, then extended
/// (Definition "Canonical Compilation"): a compiled clause of arity n+2, its
/// ask stream and nothing else added.
Procedure _guardedProcedure(
    Procedure p, VolitionalProcedure v, bool Function(Goal) reaches) {
  final clauses = [
    for (final c in p.clauses) _extended(c, v.guardedName, c.head.args, reaches)
  ];
  return Procedure(v.guardedName, v.arity + 2, clauses, p.line, p.column);
}

// ---------------------------------------------------------------------------
// The questions of an answer type
// ---------------------------------------------------------------------------
//
// IVMAT, Section 7, Definitions "Volitional Procedure, Clause of a Volitional
// Procedure", "Question, Total" and "Answer", and Appendix B, "The questions
// in GLP".  A volitional procedure q of arity n, `procedure (T)*q(T1, ...,
// Tn)`, T an answer type, becomes three procedures.  With X1, ..., Xk its
// inputs, and an output X3 as in the paper's example:
//
//     q(X1, X2, X3?, [q(X1?, X2?, A)|Qs?]) :-
//         ground(X1?), ground(X2?) | q1(X1?, X2?, X3, A?, Qs).
//     q1(X1, X2, X3?, A, Qs?) :- ground(A?) | q2(X1?, X2?, X3, A?, Qs).
//     q2(S1, ..., Sn, A, Qs?) :- G | B.
//
// the last a clause for each clause (A)*q(S1, ..., Sn) :- G | B, in order, Qs
// the stream of the questions of B.  The first sends the goal once each of its
// inputs is ground, and it is then a question.  The second waits until the
// answer is ground, and the reduction by q2 is the Answer.
//
// The compiler tests that a volitional procedure is total by the heads of its
// clauses that have no guard, or only the guards ground, known, true and
// otherwise ([_checkTotal]).

/// Whether [t], the T of a declaration `(T)*q`, is an answer type: "a type
/// with no recursion or parameters", whose "ground terms are its answers"
/// (IVMAT, Section 7), so in writer mode and with no reader in it.  A type in
/// reader mode, or with a reader in it, is an interactive type of the earlier
/// vGLP.  One that is neither, with no reader and with recursion or a
/// parameter, is refused.  A name that [resolve] does not define, and that is
/// no primitive type, is an undefined type, which the checker reports.
bool _isAnswerType(TypeExpr t, List<String> params,
    TypeDef? Function(String name) resolve, int line, int column) {
  if (t is! TypeRef || t.isInput || _hasReader(t, resolve)) return false;
  String? why;
  var unknown = false;
  final under = <String>[];
  final done = <String>{};
  bool open(TypeExpr e) =>
      e is PrimitiveModeAlt ||
      (e is StructAlt && e.args.any(open)) ||
      (e is ListConsAlt && (open(e.head) || open(e.tail)));
  void walk(TypeExpr e) {
    if (open(e)) why ??= '${typeSource(e)} has the open type _';
    if (e is TypeRef && e.typeArgs.isNotEmpty) {
      why ??= '${typeSource(e)} has a parameter';
    }
    for (final n in typeNamesOf(e)) {
      if (params.contains(n)) why ??= '$n is a parameter';
      if (under.contains(n)) why ??= '$n is recursive';
      if (why != null || !done.add(n)) continue;
      final td = resolve(n);
      if (td == null) {
        if (!const {'Integer', 'Real', 'String', 'Module'}.contains(n)) {
          unknown = true;
        }
        continue;
      }
      if (td.typeParams.isNotEmpty) why ??= '$n has a parameter';
      under.add(n);
      done.remove(n);
      td.alternatives.forEach(walk);
      done.add(n);
      under.removeLast();
    }
  }

  walk(t);
  if (unknown) return false;
  if (why == null) return true;
  throw CompileError(
      'The type ${typeSource(t)} of the answers of a volitional procedure is '
      'no answer type: $why (IVMAT, Section 7: "An answer type is a type with '
      'no recursion or parameters")',
      line, column, phase: 'analyzer');
}

/// Whether a reader occurs in a term of the type [t], its own mode apart.
bool _hasReader(TypeExpr t, TypeDef? Function(String name) resolve) {
  final seen = <String>{};
  var found = false;
  void walk(TypeExpr e, bool top) {
    if (found) return;
    if (!top && e.isInputMode) {
      found = true;
      return;
    }
    if (e is TypeRef) {
      for (final a in e.typeArgs) {
        walk(a, false);
      }
      if (!seen.add(e.name)) return;
      for (final a in resolve(e.name)?.alternatives ?? const <TypeExpr>[]) {
        walk(a, false);
      }
    } else if (e is StructAlt) {
      for (final a in e.args) {
        walk(a, false);
      }
    } else if (e is ListConsAlt) {
      walk(e.head, false);
      walk(e.tail, false);
    } else if (e is DiffListAlt) {
      walk(e.content, false);
      walk(e.hole, false);
    }
  }

  walk(t, true);
  return found;
}

/// The question of the volitional procedure declared by [decl], T last: the
/// term q(T1, ..., Tk, T?) of its inputs and the place of its answer, which
/// the app writes.
StructAlt _questionOf(ProcDecl decl) {
  final n = decl.arity - 1;
  TypeExpr mode(TypeExpr t, bool input) => t is TypeRef
      ? TypeRef(t.name, t.line, t.column, isInput: input, typeArgs: t.typeArgs)
      : t;
  return StructAlt(
      decl.name,
      [
        for (var k = 0; k < n; k++)
          if (decl.isInputArg(k)) mode(decl.argTypes[k], false),
        mode(decl.argTypes[n], true),
      ],
      decl.line,
      decl.column);
}

/// Whether the volitional procedures of the program, the source's own, those
/// it imports and those of the program's other modules, have answer types.
/// All have, or none has.
bool _ofAnswers(
    Map<String, VolitionalProcedure> volitional,
    Map<String, (VolitionalCall, ProcDecl)> importedVolitional,
    CanonicalContext? context,
    TypeDef? Function(String name) resolve) {
  final each = <(String, bool, int, int)>[
    for (final v in volitional.values)
      (v.name, v.question != null, v.line, v.column),
    if (context == null)
      for (final (v, d) in importedVolitional.values)
        (
          v.name,
          _isAnswerType(
              d.argTypes.last, d.typeParams, resolve, d.line, d.column),
          d.line,
          d.column
        ),
    for (final p in context?.interactive ?? const <ProgramInteractive>[])
      ('${p.source}: ${typeSource(p.type)}', p.answered, p.line, p.column),
  ];
  if (each.isEmpty) return false;
  final first = each.first;
  for (final e in each) {
    if (e.$2 == first.$2) continue;
    final (a, b) = e.$2 ? (e, first) : (first, e);
    throw CompileError(
        'The volitional procedure ${a.$1} has an answer type, and ${b.$1} has '
        'none: every volitional procedure of a program has an answer type, or '
        'none has (IVMAT, Section 7, Definition "Volitional Procedure, Clause '
        'of a Volitional Procedure")',
        b.$3, b.$4, phase: 'analyzer');
  }
  return first.$2;
}

/// An argument of a volitional procedure with an answer type is an input,
/// "ground once it has its value", or an output (IVMAT, Appendix B, "The
/// questions in GLP"): the type of an input has no reader in it, which would
/// be a writer of the question.
void _checkInputsGround(Map<String, VolitionalProcedure> volitional,
    Map<String, ProcDecl> declsByKey, TypeDef? Function(String name) resolve) {
  for (final v in volitional.values) {
    final decl = declsByKey['${v.name}/${v.arity + 1}']!;
    for (var k = 0; k < v.arity; k++) {
      if (!decl.isInputArg(k) || !_hasReader(decl.argTypes[k], resolve)) {
        continue;
      }
      throw CompileError(
          'The input ${k + 1} of the volitional procedure ${v.name}/${v.arity} '
          'has the type ${typeSource(decl.argTypes[k])}, whose terms have '
          'writers: an input is ground once it has its value (IVMAT, Appendix '
          'B, "The questions in GLP")',
          v.line, v.column, phase: 'analyzer');
    }
  }
}

/// Every volitional procedure q is total: some clause of q reduces each
/// question with each answer (IVMAT, Section 7, Definition "Question, Total").
/// The arithmetic of a guard leaves this undecidable, so the test is by the
/// heads: those of the clauses with no guard, or with only the guards of
/// [_reducesByHead], have one that matches each tuple of ground inputs and an
/// answer, of their types.  A procedure that is total only by another guard is
/// refused too, and has `otherwise` in its place.
///
/// The type checker holds that each input path is accepted by a clause, "per
/// input path, not per argument tuple, so a goal matching no clause may still
/// fail" (TGLP, sections/glp-semantics.tex).
void _checkTotal(
    Map<String, VolitionalProcedure> volitional,
    Map<String, ProcDecl> declsByKey,
    Map<String, Procedure> procsByKey,
    TypeDef? Function(String name) resolve) {
  for (final v in volitional.values) {
    final decl = declsByKey['${v.name}/${v.arity + 1}']!;
    final p = procsByKey['${v.name}/${v.arity + 1}'];
    if (p == null) continue;
    // The columns read: the inputs, and the answer.
    final read = [
      for (var k = 0; k <= v.arity; k++)
        if (k == v.arity || decl.isInputArg(k)) k
    ];
    final rows = <List<Term?>>[];
    var settled = true;  // whether each clause so far reduces or fails
    for (final c in p.clauses) {
      final heads = [for (final k in read) c.head.args[k]];
      final inputs = {for (final t in heads) ..._variablesOf(t)};
      final guards = c.guards ?? const <Guard>[];
      if (guards.every((g) => _reducesByHead(g, inputs, settled))) {
        rows.add([for (final t in heads) _pattern(t)]);
      }
      settled = settled &&
          guards.every((g) =>
              !const {'wait', 'wait_until'}.contains(g.predicate) &&
              g.args.every((t) => inputs.containsAll(_variablesOf(t))));
    }
    final missed = _uncovered(
        rows, [for (final k in read) decl.argTypes[k]], resolve);
    if (missed == null) continue;
    final shown = List.filled(v.arity + 1, '_');
    for (var i = 0; i < read.length; i++) {
      shown[read[i]] = missed[i];
    }
    final question = v.arity == 0
        ? v.name
        : '${v.name}(${shown.sublist(0, v.arity).join(', ')})';
    throw CompileError(
        'The volitional procedure ${v.name}/${v.arity} is not total: no clause '
        'reduces the question $question with the answer ${shown.last}, by its '
        'head and with no guard but ground, known, true and otherwise (IVMAT, '
        'Section 7, Definition "Question, Total")',
        v.line, v.column, phase: 'analyzer');
  }
}

/// Whether the guard [g] holds of each question and answer that the head of
/// its clause matches, [inputs] the variables of the head that they give a
/// ground value; or, for `otherwise`, whether it holds of each that no earlier
/// clause reduces, as it does where each of those is [settled].
bool _reducesByHead(Guard g, Set<String> inputs, bool settled) =>
    switch (g.predicate) {
      'true' => true,
      'otherwise' => settled,
      'ground' || 'known' =>
        g.args.every((t) => inputs.containsAll(_variablesOf(t))),
      _ => false,
    };

Set<String> _variablesOf(Term? t) => switch (t) {
      VarTerm() => {t.name},
      StructTerm() => {for (final a in t.args) ..._variablesOf(a)},
      ListTerm() => {..._variablesOf(t.head), ..._variablesOf(t.tail)},
      _ => const {},
    };

/// The head's argument [t] as a pattern: null where it is a variable, which
/// matches every term.
Term? _pattern(Term t) => t is VarTerm || t is UnderscoreTerm ? null : t;

/// A tuple of ground terms of the types [types] that no row of [rows]
/// matches, each term as text, with the name of a type for any term of it; or
/// null where there is none.  The rows are the patterns of the clauses, each
/// variable once.
List<String>? _uncovered(List<List<Term?>> rows, List<TypeExpr> types,
    TypeDef? Function(String name) resolve) {
  if (types.isEmpty) return rows.isEmpty ? const [] : null;
  final t = types.first;
  final rest = types.sublist(1);
  // The tuples whose first term is one that only a variable matches.
  List<String>? byVariable(String shown) {
    final missed = _uncovered(
        [for (final r in rows) if (r.first == null) r.sublist(1)],
        rest,
        resolve);
    return missed == null ? null : [shown, ...missed];
  }

  if (rows.every((r) => r.first == null)) return byVariable(_typeShown(t));
  // The tuples whose first term is made of terms of [parts], [partsOf] the
  // subterms of a pattern that it matches, and null of one that it does not.
  List<String>? by(List<TypeExpr> parts, List<Term?>? Function(Term) partsOf,
      String Function(List<String>) shown) {
    final under = <List<Term?>>[];
    for (final r in rows) {
      final first = r.first;
      final ps = first == null
          ? List<Term?>.filled(parts.length, null)
          : partsOf(first);
      if (ps != null) under.add([...ps, ...r.sublist(1)]);
    }
    final missed = _uncovered(under, [...parts, ...rest], resolve);
    return missed == null
        ? null
        : [
            shown(missed.sublist(0, parts.length)),
            ...missed.sublist(parts.length)
          ];
  }

  for (final a in _alternatives(t, resolve)) {
    final missed = switch (a) {
      ConstantAlt() => by(
          const [],
          (p) => p is ConstTerm && sameConstant(p.value, a.value)
              ? const []
              : null,
          (_) => typeSource(a)),
      ListNilAlt() =>
        by(const [], (p) => p is ListTerm && p.isNil ? const [] : null,
            (_) => '[]'),
      StructAlt() => by(
          a.args,
          (p) => p is StructTerm &&
                  p.functor == a.functor &&
                  p.args.length == a.args.length
              ? [for (final x in p.args) _pattern(x)]
              : null,
          (ms) => '${a.functor}(${ms.join(', ')})'),
      ListConsAlt() => by(
          [a.head, a.tail],
          (p) => p is ListTerm && !p.isNil
              ? [
                  _pattern(p.head!),
                  _pattern(p.tail ?? ListTerm(null, null, p.line, p.column))
                ]
              : null,
          (ms) => '[${ms[0]} | ${ms[1]}]'),
      // A primitive type, whose terms are without end: past the constants of
      // the rows it has one that only a variable matches.
      _ => byVariable(_typeShown(a)),
    };
    if (missed != null) return missed;
  }
  return null;
}

/// The alternatives of the type [t], those of a type that is an alternative
/// of it among them; [t] itself where it has no definition, as a primitive
/// type has none.
List<TypeExpr> _alternatives(
    TypeExpr t, TypeDef? Function(String name) resolve) {
  final out = <TypeExpr>[];
  final seen = <String>{};
  void walk(TypeExpr e) {
    if (e is! TypeRef) {
      out.add(e);
      return;
    }
    if (!seen.add('${e.name}(${e.typeArgs.join(', ')})')) return;
    final td = resolve(e.name);
    if (td == null) {
      out.add(e);
      return;
    }
    final args = Map.fromIterables(
        td.typeParams.take(e.typeArgs.length), e.typeArgs);
    TypeExpr given(TypeExpr x) => mapTypeRefs(
        x,
        (r) =>
            args[r.name] ??
            (r.typeArgs.isEmpty
                ? r
                : TypeRef(r.name, r.line, r.column,
                    isInput: r.isInput,
                    typeArgs: [for (final a in r.typeArgs) given(a)])));
    for (final a in td.alternatives) {
      walk(given(a));
    }
  }

  walk(t);
  return out;
}

String _typeShown(TypeExpr t) => typeSource(t is TypeRef && t.isInput
    ? TypeRef(t.name, t.line, t.column, typeArgs: t.typeArgs)
    : t);

/// The three procedures of the volitional procedure [p], whose answer type is
/// that of [v].
List<_Emitted> _answeredProcedures(Procedure p, ProcDecl decl,
    VolitionalProcedure v, bool Function(Goal) reaches, _AddedTypes added) {
  final l = decl.line, c = decl.column;
  final n = v.arity;
  VarTerm x(int k, bool reader) => VarTerm('X${k + 1}', reader, l, c);
  VarTerm w(String name) => VarTerm(name, false, l, c);
  VarTerm rd(String name) => VarTerm(name, true, l, c);
  Guard ground(Term t) => Guard('ground', [t], l, c);
  final head = [for (var k = 0; k < n; k++) x(k, !decl.isInputArg(k))];
  final passed = [for (var k = 0; k < n; k++) x(k, decl.isInputArg(k))];
  final inputs = [
    for (var k = 0; k < n; k++)
      if (decl.isInputArg(k)) k
  ];
  final answer = _questionOf(decl).args.last;
  ProcDecl declared(String name, bool answered) => ProcDecl(
      name,
      [
        ...decl.argTypes.sublist(0, n),
        if (answered) answer,
        added.stream(l, c)
      ],
      l,
      c,
      typeParams: added.paramsFor(decl.typeParams),
      exported: decl.exported && !answered);
  Procedure one(String name, List<Term> args, List<Guard> guards, Goal goal) =>
      Procedure(name, args.length, [
        Clause(Atom(name, args, l, c),
            guards: guards.isEmpty ? null : guards,
            body: [goal],
            line: l,
            column: c)
      ], l, c);
  final asks = one(
      v.askingName,
      [
        ...head,
        ListTerm(
            StructTerm(v.functor, [for (final k in inputs) x(k, true), w('A')],
                l, c),
            rd('Qs'), l, c)
      ],
      [for (final k in inputs) ground(x(k, true))],
      Goal(v.guardedName, [...passed, rd('A'), w('Qs')], l, c));
  final waits = one(
      v.guardedName,
      [...head, w('A'), rd('Qs')],
      [ground(rd('A'))],
      Goal(v.answeredName!, [...passed, rd('A'), w('Qs')], l, c));
  final clauses = Procedure(v.answeredName!, n + 2, [
    for (final cl in p.clauses)
      _extended(cl, v.answeredName!, cl.head.args, reaches)
  ], p.line, p.column);
  return [
    _Emitted(declared(v.askingName, false), asks),
    _Emitted(declared(v.guardedName, true), waits),
    _Emitted(declared(v.answeredName!, true), clauses),
  ];
}

/// Whether [t] is an anonymous variable, in either mode: `_`, `_?`, or a
/// variable whose name begins with `_` (GLP-Spec, Remark "Anonymous
/// Variables").
bool _isAnonymous(Term t) =>
    t is UnderscoreTerm || (t is VarTerm && t.name.startsWith('_'));

/// A clause of a procedure that reaches a question, named [name], its head's
/// arguments [headArgs] and then its ask stream (Definition "Canonical
/// Compilation"): each body call of a procedure that reaches a question is
/// given a fresh writer as its ask stream, and the head carries D?, D the
/// clause's ask stream --- the one such call given D itself, more merged into
/// D by merge goals, a chain of them after the body's own goals --- and []
/// in place of D? where there is none.
Clause _extended(
    Clause c, String name, List<Term> headArgs, bool Function(Goal) reaches) {
  final body = c.body ?? const <Goal>[];
  final l = c.head.line, col = c.head.column;
  final k = body.where(reaches).length;
  if (k == 0) {
    return Clause(
        Atom(name, [...headArgs, ListTerm(null, null, l, col)], l, col),
        guards: c.guards,
        body: c.body,
        line: c.line,
        column: c.column);
  }
  final names = FreshNames(c);
  final d = names.fresh('D');
  final streams =
      k == 1 ? [d] : [for (var i = 0; i < k; i++) names.fresh('D')];
  var i = 0;
  final extended = <Goal>[
    for (final g in body)
      reaches(g)
          ? _withStream(g, VarTerm(streams[i++], false, g.line, g.column))
          : g
  ];
  var merged = streams.first;
  for (var j = 1; j < k; j++) {
    final into = j == k - 1 ? d : names.fresh('D');
    extended.add(Goal(mergeGoal, [
      VarTerm(merged, true, l, col),
      VarTerm(streams[j], true, l, col),
      VarTerm(into, false, l, col),
    ], l, col));
    merged = into;
  }
  return Clause(Atom(name, [...headArgs, VarTerm(d, true, l, col)], l, col),
      guards: c.guards, body: extended, line: c.line, column: c.column);
}

// ---------------------------------------------------------------------------
// Emission
// ---------------------------------------------------------------------------

/// The first line of every emitted module, by which the emitter tells its own
/// output from a hand-written module it must not overwrite.
const compiledHeader =
    '%% Compiled from vGLP by the canonical compilation\n'
    '%% (vGLP, Definition "Canonical Compilation").  Do not edit: edit\n'
    '%% the .vglp source and compile again.\n';

/// Whether [text], a file's, begins with [compiledHeader]: whether the compiler
/// wrote it.  Its lines may end as Windows ends them, which git for Windows
/// makes of every text file it checks out: until 2026-12-29 no compiled module
/// was known there, and a program with one was refused, its types undefined
/// (GLP issue 182).
bool isCompiledText(String text) =>
    text.startsWith(compiledHeader) || text.startsWith(_compiledHeaderCrLf);

final _compiledHeaderCrLf = compiledHeader.replaceAll('\n', '\r\n');

class _Emitted {
  final ProcDecl? decl;
  final Procedure procedure;
  _Emitted(this.decl, this.procedure);
}

String _emit(Module m, List<TypeDef> copied, List<TypeDef> added,
    List<_Emitted> procs, List<ProcDecl> bare, _Elicitation? elicitation) {
  final b = StringBuffer();
  // Every clause by GLP's printer, a constant in its one canonical print
  // (glp_printer.dart, [constantSource]): GLP-Spec appendix-lp.tex,
  // Definition "Logic Programs Syntax", one string constant, 'x' and "x" one
  // value, the double-quoted form read and never printed.
  final printer = GlpPrinter();
  b.write(compiledHeader);
  b.writeln();

  for (final td in m.typeDefs) {
    b.writeln(printTypeDef(td));
  }
  // The definitions copied from the program's other modules, of the types
  // its questions name that the source's scope does not define.
  for (final td in copied) {
    b.writeln(printTypeDef(td));
  }
  b.writeln();
  for (final td in added) {
    b.writeln(printTypeDef(td));
  }
  b.writeln();

  for (final d in bare) {
    b.writeln(printDeclaration(d));
  }
  if (bare.isNotEmpty) b.writeln();
  for (final e in procs) {
    if (e.decl != null) b.writeln(printDeclaration(e.decl!));
    for (final c in e.procedure.clauses) {
      b.writeln(printer.printClause(c));
    }
    b.writeln();
  }
  if (elicitation == null) return b.toString();

  // The dispatcher and what the construct processes share, from
  // programs/vglp/dispatcher.glp; then the construct process of each
  // interactive type.
  b.writeln('%% --- the dispatcher (programs/vglp/dispatcher.glp) ---');
  b.writeln();
  for (final td in elicitation.typeDefs) {
    b.writeln(printTypeDef(td));
  }
  b.writeln();
  final decls = <String, List<ProcDecl>>{};
  for (final d in elicitation.procDecls) {
    decls.putIfAbsent(d.name, () => []).add(d);
  }
  for (final p in elicitation.procedures) {
    for (final d in decls[p.name] ?? const <ProcDecl>[]) {
      if (d.arity == p.arity) b.writeln(printDeclaration(d));
    }
    for (final c in p.clauses) {
      b.writeln(printer.printClause(c));
    }
    b.writeln();
  }
  b.writeln('%% --- the construct process of each interactive type ---');
  b.writeln();
  b.write(elicitation.constructs);
  return b.toString();
}

/// A procedure declaration as GLP source, an imported one with its module
/// path.
String printDeclaration(ProcDecl d) {
  final prefix = d.exported ? 'exported ' : (d.imported ? 'imported ' : '');
  final params = d.typeParams.isEmpty ? '' : '(${d.typeParams.join(', ')})';
  return '${prefix}procedure$params ${d.qualifiedName}'
      '(${d.argTypes.map(typeSource).join(', ')}).';
}

/// An argument `cmp(F, As)` of an atom an act names: the compound value F(A1, ..., Ak), each Ai a place (an int), a group (a pair), a compound value or `any` (null) (vGLP #35, 2026-11-26 01:20 UTC; GSC, Definition "Schema with values").
class CmpArg {
  final String functor;
  final List<Object?> args;
  const CmpArg(this.functor, this.args);

  /// The places it names, at any depth.
  Iterable<int> get places sync* {
    for (final a in args) {
      if (a is int) {
        yield a;
      } else if (a is (int, int)) {
        yield a.$1;
        yield a.$2;
      } else if (a is CmpArg) {
        yield* a.places;
      }
    }
  }

  /// Whether it names `any` at some depth.
  bool get hasAny =>
      args.any((a) => a == null || (a is CmpArg && a.hasAny));
}

/// The source of the arguments [args] of an atom an act names: `at(K)`, `grp(J, K)`, `cmp(F, As)` or `any`.
String condArgsSource(List<Object?> args) => '[${[
      for (final a in args)
        a is int
            ? 'at($a)'
            : a is (int, int)
                ? 'grp(${a.$1}, ${a.$2})'
                : a is CmpArg
                    ? 'cmp(${constantSource(a.functor)}, ${condArgsSource(a.args)})'
                    : 'any'
    ].join(', ')}]';

/// The expression `E` of an act's `calc(P, E, K)`: `at(K)`, the value at the place K of the request; `lit(N)`, the number N; `plus`, `minus` and `mul` of two; and `fn(F, Es)`, the function F, which the owner of a value type gives, at the values of Es (programs/vglp/cva/compiler/README.md, 43, 44).  The platform computes it; the form reads it only to print it again.
class CalcExpr {
  final String op;
  final int n;
  final CalcExpr? l, r;

  /// The function's name and its arguments, of `fn(F, Es)`.
  final String fn;
  final List<CalcExpr> es;

  const CalcExpr(this.op,
      {this.n = 0, this.l, this.r, this.fn = '', this.es = const []});

  static CalcExpr? of(Term t) {
    if (t is! StructTerm) return null;
    if ((t.functor == 'at' || t.functor == 'lit') && t.args.length == 1) {
      final n = DeclaredWidget._int(t.args[0]);
      return n == null ? null : CalcExpr(t.functor, n: n);
    }
    if ((t.functor == 'plus' || t.functor == 'minus' || t.functor == 'mul') &&
        t.args.length == 2) {
      final l = of(t.args[0]), r = of(t.args[1]);
      return l == null || r == null ? null : CalcExpr(t.functor, l: l, r: r);
    }
    if (t.functor == 'fn' && t.args.length == 2) {
      final f = DeclaredWidget._labelConstant(t.args[0]);
      final xs = DeclaredWidget._items(t.args[1]);
      if (f == null || xs == null) return null;
      final es = <CalcExpr>[];
      for (final x in xs) {
        final e = of(x);
        if (e == null) return null;
        es.add(e);
      }
      return CalcExpr('fn', fn: f, es: es);
    }
    return null;
  }

  String get source => switch (op) {
        'at' || 'lit' => '$op($n)',
        'fn' => 'fn(${constantSource(fn)}, [${es.map((e) => e.source).join(', ')}])',
        _ => '$op(${l!.source}, ${r!.source})',
      };
}
