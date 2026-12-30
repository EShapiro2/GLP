/// Type identity for dynamic activation (TGLP modules.tex §Dynamic Activation;
/// step 1 of /Grassroots/docs/typed-dynamic-activation-plan.md).
///
/// The identity of a procedure declaration is the hash of its full type
/// automaton in canonical minimised form, every referenced type expanded — not
/// of the declaration's text. These tests pin the four properties that makes
/// it usable as the activation check: equal automata give equal identities
/// whatever the names, different automata give different identities,
/// minimisation collapses the difference between a type and a longer definition
/// of the same language, and a parameterised declaration has no identity.
library;

import 'dart:io';
import 'package:test/test.dart';
import 'package:glp_runtime/analysis/type_checker/type_identity.dart';
import 'package:glp_runtime/analysis/type_checker/program_dfa.dart'
    show UnknownTypeError;
import 'package:glp_runtime/analysis/type_checker/param_expansion.dart'
    show expandParameterizedTypes;
import 'package:glp_runtime/analysis/type_checker/type_environment_builder.dart'
    show buildTypeEnvironment;
import 'package:glp_runtime/analysis/type_checker/type_ast.dart'
    show TypeEnvironment, TypeRef;
import 'package:glp_runtime/analysis/type_checker/type_checker.dart'
    show buildModuleTypeEnvironment;
import 'package:glp_runtime/compiler/lexer.dart';
import 'package:glp_runtime/compiler/parser.dart';
import 'package:glp_runtime/compiler/program_linker.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/runtime/module_hierarchy.dart' show rootScope;
import 'package:glp_runtime/wire/artefact.dart' show Artefact;

/// The scope the sources below are tabled in: the root self.glp's, passed in.
TypeEnvironment? _scope;

TypeIdentityTables tablesOf(String source) => typeIdentityTablesForModule(
    Parser(Lexer(source).tokenize()).parseModule(),
    ancestorScope: _scope);

String identityIn(String source, String key) {
  final id = tablesOf(source).identityOf(key);
  expect(id, isNotNull, reason: '$key has no identity in:\n$source');
  return id!;
}

void main() {
  // The scope of a module directly under the root, programs/self.glp its one
  // layer: the identities of declarations over Number, Stream(X) and the rest
  // are built against the same scope the type checker uses.
  final rootSelfGlp = File('../programs/self.glp');
  final hasRootScope = rootSelfGlp.existsSync();
  if (hasRootScope) {
    _scope = rootScope(rootSelfGlp.absolute.path);
  }

  group('canonical print', () {
    test('carries the version tag and is stable across calls', () {
      const src = '''
Colour ::= red ; green.
procedure paint(Colour?).
paint(_).
''';
      final module = Parser(Lexer(src).tokenize()).parseModule();
      final first = typeIdentityTablesForModule(module, ancestorScope: _scope);
      final second = typeIdentityTablesForModule(
          Parser(Lexer(src).tokenize()).parseModule(),
          ancestorScope: _scope);
      expect(first.identityOf('paint/1'), second.identityOf('paint/1'));
      expect(typeAutomatonPrintVersion, 'type-automaton/1');
    });
  });

  group('equal automata, equal identity', () {
    test('the procedure name is not part of the identity', () {
      final a = identityIn('''
Colour ::= red ; green.
procedure paint(Colour?).
paint(_).
''', 'paint/1');
      final b = identityIn('''
Colour ::= red ; green.
procedure tint(Colour?).
tint(_).
''', 'tint/1');
      expect(a, b);
    });

    test('the type name is not part of the identity', () {
      final a = identityIn('''
Colour ::= red ; green.
procedure paint(Colour?).
paint(_).
''', 'paint/1');
      final b = identityIn('''
Shade ::= red ; green.
procedure paint(Shade?).
paint(_).
''', 'paint/1');
      expect(a, b);
    });

    test('alternative order is not part of the identity', () {
      final a = identityIn('''
Colour ::= red ; green.
procedure paint(Colour?).
paint(_).
''', 'paint/1');
      final b = identityIn('''
Colour ::= green ; red.
procedure paint(Colour?).
paint(_).
''', 'paint/1');
      expect(a, b);
    });

    test('minimisation collapses a two-state definition of one language', () {
      // Even and Odd accept exactly the streams Ints accepts; their automata
      // minimise to the same one-state automaton.
      final split = identityIn('''
Even ::= [] ; [Integer | Odd].
Odd ::= [] ; [Integer | Even].
procedure walk(Even?).
walk(_).
''', 'walk/1');
      final single = identityIn('''
Ints ::= [] ; [Integer | Ints].
procedure walk(Ints?).
walk(_).
''', 'walk/1');
      expect(split, single);
    });

    test('a bare type-name alternative inherits the named type transitions',
        () {
      final union = identityIn('''
Num ::= Integer ; Real.
procedure measure(Num?).
measure(_).
''', 'measure/1');
      final reordered = identityIn('''
Num ::= Real ; Integer.
procedure measure(Num?).
measure(_).
''', 'measure/1');
      expect(union, reordered);
      final integerOnly = identityIn('''
procedure measure(Integer?).
measure(_).
''', 'measure/1');
      expect(union, isNot(integerOnly));
    });

    test('two declarations of one signature share an identity', () {
      final tables = tablesOf('''
Colour ::= red ; green.
exported procedure paint(Colour?).
paint(_).
procedure mix(Colour?).
mix(_).
''');
      expect(tables.declared['paint/1'], tables.declared['mix/1']);
    });
  });

  group('different automata, different identity', () {
    test('argument mode', () {
      final consumed = identityIn('''
Colour ::= red ; green.
procedure paint(Colour?).
paint(_).
''', 'paint/1');
      final produced = identityIn('''
Colour ::= red ; green.
procedure paint(Colour).
paint(_).
''', 'paint/1');
      expect(consumed, isNot(produced));
    });

    test('an embedded mode inversion', () {
      final plain = identityIn('''
Colour ::= red ; green.
Box ::= box(Colour).
procedure hold(Box?).
hold(_).
''', 'hold/1');
      final inverted = identityIn('''
Colour ::= red ; green.
Box ::= box(Colour?).
procedure hold(Box?).
hold(_).
''', 'hold/1');
      expect(plain, isNot(inverted));
    });

    test('an added alternative', () {
      final two = identityIn('''
Colour ::= red ; green.
procedure paint(Colour?).
paint(_).
''', 'paint/1');
      final three = identityIn('''
Colour ::= red ; green ; blue.
procedure paint(Colour?).
paint(_).
''', 'paint/1');
      expect(two, isNot(three));
    });

    test('the element type of a stream', () {
      final ints = identityIn('''
Ints ::= [] ; [Integer | Ints].
procedure walk(Ints?).
walk(_).
''', 'walk/1');
      final strings = identityIn('''
Strs ::= [] ; [String | Strs].
procedure walk(Strs?).
walk(_).
''', 'walk/1');
      expect(ints, isNot(strings));
    });

    test('arity', () {
      final one = identityIn('''
Colour ::= red ; green.
procedure paint(Colour?).
paint(_).
''', 'paint/1');
      final two = identityIn('''
Colour ::= red ; green.
procedure paint(Colour?, Colour?).
paint(_, _).
''', 'paint/2');
      expect(one, isNot(two));
    });

    test('a wildcard argument is not a concrete type', () {
      final wildcard = identityIn('''
procedure paint(_?).
paint(_).
''', 'paint/1');
      final colour = identityIn('''
Colour ::= red ; green.
procedure paint(Colour?).
paint(_).
''', 'paint/1');
      expect(wildcard, isNot(colour));
    });
  });

  group('the two tables', () {
    test('exported is the exported subset of declared', () {
      final tables = tablesOf('''
Colour ::= red ; green.
exported procedure paint(Colour?).
paint(_).
procedure mix(Colour?, Colour).
mix(_, _).
''');
      expect(tables.declared.keys, containsAll(['paint/1', 'mix/2']));
      expect(tables.exported.keys, ['paint/1']);
      expect(tables.exported['paint/1'], tables.declared['paint/1']);
    });

    test('a parameterised declaration has no identity', () {
      final tables = tablesOf('''
List2(X) ::= [] ; [X | List2(X)].
procedure(X) head(List2(X)?, X).
head(_, _).
''');
      expect(tables.parametric, contains('head/2'));
      expect(tables.declared.containsKey('head/2'), isFalse);
      expect(tables.exported.containsKey('head/2'), isFalse);
      expect(tables.identityOf('head/2'), isNull);
    });

    test('an undeclared procedure has no identity', () {
      final tables = tablesOf('''
Colour ::= red ; green.
procedure paint(Colour?).
paint(_).
''');
      expect(tables.identityOf('scrub/1'), isNull);
    });

  });

  group('over the root scope', () {
    test('a parameterised type expands before the automaton is built', () {
      if (!hasRootScope) return;
      final viaStream = identityIn('''
procedure walk(Stream(Integer)?).
walk(_).
''', 'walk/1');
      final viaLocal = identityIn('''
Ints ::= [] ; [Integer | Ints].
procedure walk(Ints?).
walk(_).
''', 'walk/1');
      expect(viaStream, viaLocal);
    });

    test('a root-scope union expands to the primitives it accepts', () {
      if (!hasRootScope) return;
      final viaNumber = identityIn('''
procedure measure(Number?).
measure(_).
''', 'measure/1');
      final viaLocal = identityIn('''
Num ::= Integer ; Real.
procedure measure(Num?).
measure(_).
''', 'measure/1');
      expect(viaNumber, viaLocal);
    });

    test('a linked program has tables over its linked declarations', () {
      if (!hasRootScope) return;
      const root = '../programs/tests/linker_nested';
      if (!Directory(root).existsSync()) return;
      final modules = discoverProgram(root,
          rootSelfGlpPath: rootSelfGlp.absolute.path);
      final linked = checkedLinkedProgram(modules, rootDir: root);
      final tables = linkedTypeIdentityTables(modules, linked);

      // `play` is the program's entry point: the root self.glp exports it, and
      // linking gives it a bare alias (modules.tex §Static Linking step 5).
      expect(tables.declared, contains('play/0'));
      for (final entry in tables.exported.entries) {
        expect(tables.declared[entry.key], entry.value);
      }
    });
  });

  // ===========================================================================
  // The exported table, derived from the artefact's interface text
  // ===========================================================================
  //
  // A shipped table can disagree with the source it describes; one recomputed
  // from the attested source cannot (modules.tex §Dynamic Activation; the
  // Implementation Notes appendix, "Deriving the exported table at load").  So
  // the table `run/3` compares against is derived at load from the artefact's
  // interface text, and these tests are what says the derivation and the
  // compiled program agree.
  group('exported table derived from the interface text', () {
    /// Loads [target] and returns the compiled program's exported table beside
    /// the one derived from its artefact's interface text.
    ({TypeIdentityTables compiled, TypeIdentityTables derived, Artefact art})
        bothPathsFor(String target, {required bool single}) {
      final rootSelf = rootSelfGlp.absolute.path;

      final engine = GlpEngine(rootSelfGlpPath: rootSelf);
      if (single) {
        engine.loadFile(target);
      } else {
        engine.loadProgram(target);
      }
      final art = engine.appModule!.artefact as Artefact;

      final modules = single
          ? discoverSingleModule(target, rootSelfGlpPath: rootSelf)
          : discoverProgram(target, rootSelfGlpPath: rootSelf);
      final linked = single
          ? linkProgram(modules,
              rootDir: File(target).parent.path, singleModulePath: target)
          : checkedLinkedProgram(modules, rootDir: target);

      return (
        compiled: linkedTypeIdentityTables(modules, linked),
        derived: interfaceTypeIdentityTables(
          typeDefsText: art.typeDefsText,
          exportDeclarationTexts: art.exports.map((e) => e.declarationText),
        ),
        art: art,
      );
    }

    test('a directory program: the two tables agree key for key', () {
      if (!hasRootScope) return;
      const root = '../programs/tests/interface_table';
      if (!Directory(root).existsSync()) return;
      final r = bothPathsFor(root, single: false);

      expect(r.derived.exported, isNotEmpty);
      expect(r.derived.exported, equals(r.compiled.exported));
    });

    test('an export reaching a root-scope type resolves the same on both paths',
        () {
      if (!hasRootScope) return;
      const root = '../programs/tests/interface_table';
      if (!Directory(root).existsSync()) return;
      final r = bothPathsFor(root, single: false);

      // The root self.glp is a module of the program, the first link of every
      // chain (TGLP modules.tex, Compilation, first step), so the root types
      // an export reaches are the program's and travel in its interface text
      // with its other types: nothing is ambient (GLP's round six, item 1).
      // `run_jobs/2` reaches Stream(X) and `serve/1` reaches Channel(In, Out);
      // both must come out the same on the derived path as on the compiled
      // one, or the same program has two identities.  Until 2026-10-04 they
      // were absent from the text and supplied by an ambient root scope.
      expect(r.art.typeDefsText, contains('Stream(X) ::= '));
      expect(r.art.typeDefsText, contains('Channel(In, Out) ::= '));
      expect(r.derived.exported['run_jobs/2'],
          equals(r.compiled.exported['run_jobs/2']));
      expect(r.derived.exported['serve/1'],
          equals(r.compiled.exported['serve/1']));
      expect(r.derived.exported['serve/1'], isNotNull);
    });

    test('a parameterised export carries no identity on either path', () {
      if (!hasRootScope) return;
      const root = '../programs/tests/interface_table';
      if (!Directory(root).existsSync()) return;
      final r = bothPathsFor(root, single: false);

      // A parameterised declaration is a template, not a type: it is checked
      // once per instantiation and has no automaton of its own.
      expect(r.art.exports.map((e) => '${e.name}/${e.arity}'),
          contains('drain/1'));
      expect(r.derived.parametric, contains('drain/1'));
      expect(r.compiled.parametric, contains('drain/1'));
      expect(r.derived.exported, isNot(contains('drain/1')));
      expect(r.compiled.exported, isNot(contains('drain/1')));
    });

    test('a single-module program: every procedure is an entry point', () {
      if (!hasRootScope) return;
      const target = '../programs/tests/interface_table_single.glp';
      if (!File(target).existsSync()) return;
      final r = bothPathsFor(target, single: true);

      // "A single-module program, having no self.glp, exports all its
      // procedures, so every one is an entry point" (modules.tex §Static
      // Linking).  The linker keeps them bare and flags them exported; until it
      // did, the compiled table was empty here while the artefact listed all
      // three, and the two paths disagreed.
      expect(r.derived.exported, contains('tally/2'));
      expect(r.derived.exported, equals(r.compiled.exported));
    });

    test('a single-file load of a self.glp tables the types it defines', () {
      if (!hasRootScope) return;
      const target = '../programs/tests/agent_roundtrip/self.glp';
      if (!File(target).existsSync()) return;
      // The modules it exposes name its types --- typed_social_agent's
      // inject_msg/5 names Response --- and see them as a module of the
      // directory sees its self.glp (modules.tex, Definition "Root, Scope").
      // Until 2026-10-02 the loaded self.glp was no ancestor scope of the
      // modules it exposes, Response stayed unrenamed and undefined in the
      // flat module, and the tables were not built; a table that cannot be
      // built now fails the load, so the load succeeding is the check.
      final engine = GlpEngine(rootSelfGlpPath: rootSelfGlp.absolute.path);
      expect(engine.loadFile(target), isTrue);
      expect(engine.appModule!.declaredTypes, isA<TypeIdentityTables>());
    });

    test('an empty interface derives an empty table', () {
      expect(
          interfaceTypeIdentityTables(
                  typeDefsText: '', exportDeclarationTexts: const [])
              .exported,
          isEmpty);
    });
  });

  // ===========================================================================
  // Opaque types: the type identity of a type, the opaque instance, and the
  // record of a guest's entry
  // ===========================================================================
  //
  // TGLP modules.tex, Dynamic Activation: Definition "Type Identity of a Type,
  // Opaque Instance", and the paragraph "Opaque types": "A guest M whose entry
  // is the template D's instance at its type T records in its exports, for its
  // entry, the type identity of D<iota(T)>, and with it iota(T).  The host
  // obtains iota(T) from the module value and computes the type identity of
  // D<iota(T)> from its own declaration of D."
  //
  // programs/tests/opaque/self.glp is the host's scope and declares the
  // template entry/2; guest_a, guest_b and guest_c below it declare their
  // entries as its instances at Move, Hand (Move's automaton under another
  // name) and Bid; guest_not's entry/2 is the instance of no type.
  group('opaque types', () {
    const dir = '../programs/tests/opaque';

    /// The guest's tables on the two paths: compiled, and derived from its
    /// artefact's interface text.
    ({TypeIdentityTables compiled, TypeIdentityTables derived}) guest(
        String name) {
      final engine = GlpEngine(rootSelfGlpPath: rootSelfGlp.absolute.path);
      engine.loadProgram('$dir/$name');
      final art = engine.appModule!.artefact as Artefact;
      return (
        compiled: engine.appModule!.declaredTypes as TypeIdentityTables,
        derived: interfaceTypeIdentityTables(
          typeDefsText: art.typeDefsText,
          exportDeclarationTexts: art.exports.map((e) => e.declarationText),
        ),
      );
    }

    /// The host's scope: the root self.glp and the template's self.glp, which
    /// defines none of the guests' types.
    TypeEnvironment hostScope() {
      final src = File('$dir/self.glp').readAsStringSync();
      return buildModuleTypeEnvironment(
          Parser(Lexer(src).tokenize()).parseModule(),
          ancestorScope: _scope);
    }

    test('two guests at equal T record equal entry identities', () {
      if (!hasRootScope) return;
      final a = guest('guest_a').derived.opaque['entry/2'];
      final b = guest('guest_b').derived.opaque['entry/2'];
      expect(a, isNotNull);
      expect(b, isNotNull);
      expect(a!.types, b!.types);
      expect(a.entry, b.entry);
    });

    test('two guests at different T record different entry identities', () {
      if (!hasRootScope) return;
      final a = guest('guest_a').derived.opaque['entry/2']!;
      final c = guest('guest_c').derived.opaque['entry/2']!;
      expect(a.types, isNot(c.types));
      expect(a.entry, isNot(c.entry));
    });

    test('the identity of D<iota(T)> computed from D and iota(T) alone, T '
        'absent from the scope, equals the guest\'s record', () {
      if (!hasRootScope) return;
      final host = hostScope();
      final template = host.paramProcDecls['entry/2'];
      expect(template, isNotNull);
      for (final g in ['guest_a', 'guest_b', 'guest_c']) {
        final record = guest(g).derived.opaque['entry/2']!;
        expect(opaqueInstanceIdentityHex(template!, record.types, host),
            record.entry,
            reason: g);
      }
      for (final t in ['Move', 'Hand', 'Bid']) {
        expect(host.types, isNot(contains(t)));
      }
    });

    test('the record is beside the exported table, which is as before', () {
      if (!hasRootScope) return;
      for (final g in ['guest_a', 'guest_b', 'guest_c', 'guest_not']) {
        final r = guest(g);
        // The entry keeps its own identity in the exported table.
        expect(r.derived.exported['entry/2'], isNotNull, reason: g);
        expect(r.derived.exported, equals(r.compiled.exported), reason: g);
        expect(r.derived.opaque, equals(r.compiled.opaque), reason: g);
        expect(r.derived.parametric, isNot(contains('entry/2')), reason: g);
      }
    });

    test('an entry that is the instance of no type has no record', () {
      if (!hasRootScope) return;
      final r = guest('guest_not');
      expect(r.derived.opaque, isEmpty);
      expect(r.compiled.opaque, isEmpty);
    });

    test('iota(T) is the hash of T\'s minimised automaton', () {
      if (!hasRootScope) return;
      TypeEnvironment envOf(String src) => buildModuleTypeEnvironment(
          Parser(Lexer(src).tokenize()).parseModule(),
          ancestorScope: _scope);
      final move = envOf('Move ::= rock ; paper ; scissors.\n');
      final hand = envOf('Hand ::= scissors ; rock ; paper.\n');
      final bid = envOf('Bid ::= bid(Integer) ; pass.\n');
      final idMove = typeIdentityOfTypeHex(TypeRef('Move', 0, 0), move.types);
      expect(typeIdentityOfTypeHex(TypeRef('Hand', 0, 0), hand.types), idMove);
      expect(typeIdentityOfTypeHex(TypeRef('Move', 0, 0, isInput: true),
          move.types), idMove, reason: 'T? names the type T');
      expect(typeIdentityOfTypeHex(TypeRef('Bid', 0, 0), bid.types),
          isNot(idMove));
      expect(guest('guest_a').derived.opaque['entry/2']!.types, [idMove]);
    });

    test('opaque states are one state exactly when their labels are equal, '
        'printed as the label', () {
      if (!hasRootScope) return;
      final env = buildModuleTypeEnvironment(
          Parser(Lexer('''
procedure(X, Y) pair(Stream(X)?, Stream(Y)).
pair([A|As], [A?|Bs?]) :- pair(As?, Bs).
pair([], []).
''').tokenize()).parseModule(),
          ancestorScope: _scope);
      final d = env.paramProcDecls['pair/2']!;
      final h1 = 'a' * 64, h2 = 'b' * 64;
      final same = canonicalOpaqueInstancePrint(d, [h1, h1], env);
      final apart = canonicalOpaqueInstancePrint(d, [h1, h2], env);
      final lines = same.split('\n');
      expect(lines.where((l) => l.endsWith(' $h1')).length, 1,
          reason: 'two opaque types labelled h1 are one state:\n$same');
      expect(apart.split('\n').where((l) => l.endsWith(' $h1')).length, 1);
      expect(apart.split('\n').where((l) => l.endsWith(' $h2')).length, 1);
      expect(opaqueInstanceIdentityHex(d, [h1, h1], env),
          isNot(opaqueInstanceIdentityHex(d, [h1, h2], env)));
      expect(opaqueInstanceIdentityHex(d, [h1, h2], env),
          isNot(opaqueInstanceIdentityHex(d, [h2, h1], env)));
    });

    test('a parameter as an alternative of a type has no opaque instance', () {
      if (!hasRootScope) return;
      final env = buildModuleTypeEnvironment(
          Parser(Lexer('''
Opt(X) ::= none ; X.
procedure(X) keep(Opt(X)?).
keep(_).
''').tokenize()).parseModule(),
          ancestorScope: _scope);
      final d = env.paramProcDecls['keep/1']!;
      expect(() => opaqueInstanceIdentityHex(d, ['a' * 64], env),
          throwsA(isA<OpaqueAlternativeError>()));
    });
  });

  group('the tables, built over one automaton for the scope', () {
    // buildTypeIdentityTables minimises the union of the declarations'
    // automata once; typeIdentityHex minimises each declaration's apart.
    int compare(TypeEnvironment env, String where) {
      final TypeIdentityTables tables;
      try {
        tables = buildTypeIdentityTables(env);
      } on StateError catch (e) {
        // A declaration read outside its program's scope has no table, and the
        // error is the first such declaration's apart.
        for (final d in env.procedures.values) {
          if (d.imported ||
              d.isParameterized ||
              env.paramProcDecls.containsKey(d.key)) {
            continue;
          }
          try {
            typeIdentityHex(d, env);
          } on UnknownTypeError {
            continue;
          } on StateError catch (apart) {
            expect(e.message, apart.message, reason: where);
            return 0;
          }
        }
        fail('$where: only the tables fail: $e');
      }
      var n = 0;
      for (final d in env.procedures.values) {
        if (d.imported || tables.parametric.contains(d.key)) continue;
        String? apart;
        try {
          apart = typeIdentityHex(d, env);
        } on UnknownTypeError {
          apart = null;
        }
        expect(tables.declared[d.key], apart, reason: '${d.key} of $where');
        expect(tables.unresolved.contains(d.key), apart == null,
            reason: '${d.key} of $where');
        expect(tables.exported[d.key], d.exported ? apart : null,
            reason: '${d.key} of $where');
        n++;
      }
      return n;
    }

    test('each identity is the one of type-automaton/1', () {
      // Recorded from the runtime of GLP 3c99abbae.  An identity is in the
      // saved states and the certificates of agents, so a change of the
      // construction must change [typeAutomatonPrintVersion].
      final env = buildModuleTypeEnvironment(
          Parser(Lexer(r"""
Even ::= [] ; [Integer | Odd].
Odd ::= [] ; [Integer | Even].
Deep ::= a(Deep1) ; b.
Deep1 ::= a(Deep2) ; b.
Deep2 ::= a(Deep2) ; c.
Reply ::= ask(Integer, Reply?) ; 'it''s "x"\\y' ; 0 ; '0' ; Even.
Str(X) ::= [] ; [X | Str(X)].
exported procedure even(Even?, Odd).
even(_, []).
procedure deep(Deep?, Deep1?, Deep2).
deep(_, _, c).
procedure reply(Reply?, Term, Real?, _, _?).
reply(_, 0, _, 0, _).
procedure start.
start.
procedure(X, Y) pair(Str(X)?, Str(Y)).
pair([A|As], [A?|Bs?]) :- pair(As?, Bs).
pair([], []).
""").tokenize()).parseModule(),
          ancestorScope: TypeEnvironment.empty());
      final ids = {
        for (final k in ['even/2', 'deep/3', 'reply/5', 'start/0'])
          k: typeIdentityHex(env.procedures[k]!, env),
        for (final t in ['Even', 'Odd', 'Deep', 'Deep2', 'Reply', 'Term'])
          t: typeIdentityOfTypeHex(TypeRef(t, 0, 0), env.types),
        'pair/2 at a, b': opaqueInstanceIdentityHex(
            env.paramProcDecls['pair/2']!, ['a' * 64, 'b' * 64], env),
      };
      expect(ids, {
        'even/2':
            '5ebe43a2f5477d23fb8dbf9ffa7a07a3490c03654503108cf3b94d8d6bdf13d5',
        'deep/3':
            '08a5a6347aac20e3248b6cebe5500c17be9b24e5f7c4844bbb916c3e73d0e49c',
        'reply/5':
            'e35a1f1b2fa92bb17f34885d599f97971b00d6999b54b8ef185d33d9a7560891',
        'start/0':
            '2ae64cb9c95050a91600766abad8389c60579e298e7bf8567a57b2b6877d5708',
        'Even':
            '740b9d5a546cf6f30b803b54fae66254a9119d089635a2ac429be84af5903673',
        'Odd':
            '740b9d5a546cf6f30b803b54fae66254a9119d089635a2ac429be84af5903673',
        'Deep':
            'f4fe625411ef0ee6ee6935e1eea9f2f785a24fe8169419b88b764229430ac66b',
        'Deep2':
            '715f8f6f2b0ea804fd491bbaa3fe39c791eaa979b6b92b42076a526c6ec03503',
        'Reply':
            '0b4fa307479f17492955f556817dea5e401e5a89a51cd0753f85b334931a2d21',
        'Term':
            'e65e796e9239c1c7a5d5ef98dc60ca2eb0e3a676aded52883b00d038e21a4619',
        'pair/2 at a, b':
            '8cf90a2677affae65c34ca2952f9eabc0bf18c1685586113af32ad37e422b011',
      });
      expect(buildTypeIdentityTables(env).declared, {
        for (final k in ['even/2', 'deep/3', 'reply/5', 'start/0']) k: ids[k],
      });
    });

    // The scope typeIdentityTablesForModule tables.
    TypeEnvironment envOf(String source) {
      final base = _scope ?? TypeEnvironment.empty();
      return buildTypeEnvironment(
          expandParameterizedTypes(
              Parser(Lexer(source).tokenize()).parseModule(),
              knownTypeNames: base.types.keys.toSet(),
              externalTemplates: base.typeTemplates),
          ancestorScope: base);
    }

    test('equal types, duals, eleven arguments, an unknown type', () {
      final env = envOf(r"""
Even ::= [] ; [Integer | Odd].
Odd ::= [] ; [Integer | Even].
Ints ::= [] ; [Integer | Ints].
Deep ::= a(Deep1) ; b.
Deep1 ::= a(Deep2) ; b.
Deep2 ::= a(Deep2) ; c.
Reply ::= ask(Integer, Reply?) ; 'it''s "x"\\y' ; 0 ; '0' ; Even.
exported procedure even(Even?, Odd).
even(_, []).
procedure ints(Ints?, Ints).
ints(_, []).
procedure deep(Deep?, Deep1?, Deep2).
deep(_, _, c).
exported procedure reply(Reply?, Integer).
reply(_, 0).
procedure many(Even?, Odd?, Ints?, Deep?, Deep1?, Deep2?, Reply?, _?, String?, Term?, _).
many(_, _, _, _, _, _, _, _, _, _, 0).
""");
      expect(compare(env, 'the source'), greaterThanOrEqualTo(5));
      final tables = buildTypeIdentityTables(env);
      expect(tables.declared['even/2'], tables.declared['ints/2']);

      // The definition of Deep2 removed: what reaches it is unresolved, and
      // the rest as before.
      final less = TypeEnvironment(
          {...env.types}..remove('Deep2'), env.procedures,
          paramProcDecls: env.paramProcDecls,
          typeTemplates: env.typeTemplates);
      compare(less, 'the source less Deep2');
      final t = buildTypeIdentityTables(less);
      expect(t.unresolved, containsAll(['deep/3', 'many/11']));
      expect(t.declared['reply/2'], tables.declared['reply/2']);
    });

    test('every module of programs/ whose scope can be built', () {
      if (!hasRootScope) return;
      var modules = 0, identities = 0;
      for (final f in Directory('../programs').listSync(recursive: true)) {
        if (f is! File || !f.path.endsWith('.glp')) continue;
        final TypeEnvironment env;
        try {
          env = envOf(f.readAsStringSync());
        } catch (_) {
          continue; // a file that is no module, or a test of a refusal
        }
        final n = compare(env, f.path);
        if (n > 0) modules++;
        identities += n;
      }
      printOnFailure('$modules modules, $identities identities');
      expect(modules, greaterThan(500));
    }, timeout: const Timeout(Duration(minutes: 5)));
  });
}
