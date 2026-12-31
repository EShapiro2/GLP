/// Tests for module-as-value: the kernels `_self_module`/1 (producer) and
/// `_run`/2 (consumer), and the module value's payload — the compiled Artefact
/// (h(M) + code). The unprefixed `self_module`/`run` are the user-facing system
/// predicates that wrap these kernels.
///
/// Spec: IGLP sections/appendix-implementation-notes.tex §Self-Module — "a goal
/// carries the module value of the app it belongs to. `self_module` takes no
/// argument and returns that value", and "the Module constant carries the
/// artefact — h(M) and code — not code alone: the adopter checks h(M) against
/// the offer and runs the code". `run(Goal, Module)` is the inverse: it launches
/// Goal as a fresh initial goal on the Module value, PC into its code.
///
/// These are Dart-level tests: the user-facing `self_module`/`run` system
/// predicates are TGLP's, so the kernels are driven directly by name, as the
/// arithmetic kernel tests do.
library;

import 'dart:io';
import 'dart:typed_data';

import 'package:test/test.dart';
import 'package:glp_runtime/analysis/type_checker/type_identity.dart'
    show interfaceTypeIdentityTables;
import 'package:glp_runtime/compiler/compiler.dart';
import 'package:glp_runtime/bytecode/runner.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/engine_v2/code_image.dart';
import 'package:glp_runtime/engine_v2/module_kernels.dart';
import 'package:glp_runtime/multiagent/identity.dart'
    show AgentSigner, LayerSigner, PersonIdentity;
import 'package:glp_runtime/multiagent/simulation_network.dart'
    show SimulationNetworkClient;
import 'package:glp_runtime/runtime/runtime.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:glp_runtime/runtime/body_kernels.dart';
import 'package:glp_runtime/wire/artefact.dart';
import 'package:glp_runtime/wire/codec.dart' show WireWriter;
import 'package:glp_runtime/wire/flattening.dart';

const _rootSelf = '../programs/self.glp';

/// A project whose exported `go/2` reaches `helper/2`.
const _projectSource = '''
exported procedure go(Integer?, Integer).
go(X, Y?) :- helper(X?, Y).

procedure helper(Integer?, Integer).
helper(X, Y?) :- Y := X? + 1.
''';

/// A project of [source] as main.glp, its self.glp exporting go/2 by
/// forwarding it there: a directory with no self.glp is not a program (TGLP
/// modules.tex, "Entry and the absence of a boot module").
Directory _tempProject(String source) {
  // Under the root, programs/ (TGLP modules.tex, "Scope construction": "A
  // program lies at or below the root"): a program in the system's temporary
  // directory, outside it, is refused since 2026-10-04.
  final dir = Directory('../programs/tests').createTempSync('glp_modvalue_');
  File('${dir.path}/self.glp').writeAsStringSync('''
imported procedure main#go(Integer?, Integer).
exported procedure go(Integer?, Integer).
go(X, Y?) :- main # go(X?, Y).
''');
  File('${dir.path}/main.glp').writeAsStringSync(source);
  return dir;
}

/// The compiling person's layer, which holds the key pair and signs: the
/// signer the engines here certify by (the GLP paper f265fec, "Identity and
/// signature"); an engine with no layer bound certifies nothing.
final AgentSigner _compiler =
    LayerSigner(SimulationNetworkClient.alone(PersonIdentity.generate().keyPair));

void main() {
  late BytecodeProgram prog;
  late Artefact artefact;

  // A genuinely runnable module value: the project of [_projectSource] put
  // through the real loader, so its artefact carries the exports `run/3`
  // checks. The `artefact` above is built straight from the root self.glp's
  // compiled ops with no exports at all (`Artefact.fromCompiled` defaults
  // `exports` to const []), and the root self.glp declares no `exported
  // procedure` — so nothing in it is runnable from outside, by construction.
  // It stays the fixture for the hash, round-trip, and abort cases.
  late Directory projectDir;
  late ModuleTerm projectModule;

  setUpAll(() {
    prog = GlpCompiler().compile(File(_rootSelf).readAsStringSync());
    artefact = Artefact.fromCompiled(
      ops: prog.ops.cast<Object>(),
      hM: Uint8List.fromList(List<int>.generate(32, (i) => i)),
      moduleName: 'testmod',
      isaVersion: glpIsaVersion,
    );

    projectDir = _tempProject(_projectSource);
    final engine = GlpEngine(rootSelfGlpPath: _rootSelf, identity: _compiler);
    engine.loadProgram(projectDir.path);
    projectModule = engine.appModule!;
  });

  tearDownAll(() => projectDir.deleteSync(recursive: true));

  /// A signature `run/3` will accept, with its entry byte offset — chosen from
  /// the artefact rather than hard-coded.
  ///
  /// `run/3` requires both conditions, so the helper must apply both: the
  /// signature is an export alias of the module, and it has a compiled entry.
  /// Compiled-ness alone is not enough — an internal procedure is compiled but
  /// is not runnable from outside (module_kernels.dart, export check), and the
  /// compiled symbol of an exported procedure carries its qualified name
  /// (`<the module's path from the root>:go/2`) while the alias `run/3`
  /// matches is unqualified (`go/2`).
  (String, int) firstRunnableEntry(Artefact a) {
    final image = CodeImage.fromArtefactBytes(a.toBytes());
    for (final sig in image.exportAliases) {
      final off = image.entryOffsetOf(sig);
      if (off != null) return (sig, off);
    }
    fail('no exported entry point with code found in artefact');
  }

  /// The type identity that the exports of [module] record for [sig].
  Term identityOf(ModuleTerm module, String sig) {
    final a = module.artefact as Artefact;
    final identity = interfaceTypeIdentityTables(
      typeDefsText: a.typeDefsText,
      exportDeclarationTexts: a.exports.map((e) => e.declarationText),
    ).exported[sig];
    expect(identity, isNotNull, reason: 'the exports record $sig');
    return ConstTerm(identity!);
  }

  ({Term goal, int arity}) bootGoalFor(GlpRuntime rt, String sig) {
    final arity = int.parse(sig.split('/').last);
    final name = sig.substring(0, sig.lastIndexOf('/'));
    final args = <Term>[];
    for (var i = 0; i < arity; i++) {
      final (w, _) = rt.heap.allocateVariable();
      args.add(VarRef(w));
    }
    return (
      goal: arity == 0 ? ConstTerm(name) : StructTerm(name, args),
      arity: arity
    );
  }

  group('self_module/1 — producer', () {
    test('binds its output to the module value the calling goal carries', () {
      final rt = GlpRuntime();
      final module = ModuleTerm(artefact, name: 'testmod');

      const goalId = 7777;
      rt.setGoalModule(goalId, module);
      rt.currentGoalId = goalId;

      final (outWriter, _) = rt.heap.allocateVariable();
      final kernel = rt.bodyKernels.lookup('_self_module', 1);
      expect(kernel, isNotNull,
          reason: '_self_module/1 should be a registered body kernel');

      final result = kernel!(rt, [VarRef(outWriter)]);
      expect(result, equals(BodyKernelResult.success));

      final value = rt.heap.getValue(outWriter);
      expect(value, isA<ModuleTerm>());
      expect(identical(value, module), isTrue,
          reason: 'returns the very module value the goal carries');
      expect((value as ModuleTerm).artefact, isA<Artefact>(),
          reason: 'the Module constant carries an artefact, not bare code');
    });

    test('aborts when the calling goal carries no module value', () {
      final rt = GlpRuntime();
      rt.currentGoalId = 4242; // no setGoalModule for this goal

      final (outWriter, _) = rt.heap.allocateVariable();
      final kernel = rt.bodyKernels.lookup('_self_module', 1)!;
      expect(kernel(rt, [VarRef(outWriter)]), equals(BodyKernelResult.abort));
    });
  });

  group('run/3 — consumer (the start primitive)', () {
    test('launches a fresh goal on the module value, PC into its code', () {
      final rt = GlpRuntime();
      registerModuleKernels(rt); // normally done by the GlpEngine constructor

      final module = projectModule;
      final (sig, entry) =
          firstRunnableEntry(projectModule.artefact as Artefact);
      final boot = bootGoalFor(rt, sig);

      final before = rt.gq.length;
      final kernel = rt.bodyKernels.lookup('_run', 3);
      expect(kernel, isNotNull, reason: '_run/3 should be registered');

      final result =
          kernel!(rt, [boot.goal, identityOf(module, sig), module]);
      expect(result, equals(BodyKernelResult.success));
      expect(rt.gq.length, equals(before + 1),
          reason: 'run enqueues exactly one new goal');

      final launched = rt.gq.items.last;
      expect(launched.pc, equals(entry),
          reason: "PC is the boot goal's entry offset in the module's code");
      expect(identical(rt.getGoalModule(launched.id), module), isTrue,
          reason: 'the launched goal carries the module it was run on');

      final key = rt.getGoalProgram(launched.id);
      expect(key, isA<String>());
      expect((key as String).startsWith('module:'), isTrue);
      expect(rt.runners[key], isNotNull,
          reason: "a runner over the module's code is registered for the "
              'scheduler to route the goal to');
    });

    test('run keys the module\'s runner by its compiled identity', () {
      // "Artefacts are cached and deduplicated by compiled identity" (IGLP
      // code-format-fragment.tex, Loader, step 4): the SHA-256 of the body,
      // not the source identity h(M), which two compilations of one source
      // share.
      final rt = GlpRuntime();
      registerModuleKernels(rt);

      final module = projectModule;
      final artefact = projectModule.artefact as Artefact;
      final (sig, _) = firstRunnableEntry(artefact);
      final boot = bootGoalFor(rt, sig);
      expect(
          rt.bodyKernels.lookup('_run', 3)!(
              rt, [boot.goal, identityOf(module, sig), module]),
          equals(BodyKernelResult.success));

      String hex(Uint8List b) =>
          b.map((x) => x.toRadixString(16).padLeft(2, '0')).join();
      final key = rt.getGoalProgram(rt.gq.items.last.id);
      expect(key, equals('module:${hex(artefact.compiledIdentity)}'));
      expect(hex(artefact.compiledIdentity), isNot(equals(hex(artefact.hM))));
      expect(rt.runners[key], isNotNull);
    });

    test('run then self_module round-trips the same module value', () {
      final rt = GlpRuntime();
      registerModuleKernels(rt);

      final module = projectModule;
      final (sig, _) = firstRunnableEntry(projectModule.artefact as Artefact);
      final boot = bootGoalFor(rt, sig);

      expect(
          rt.bodyKernels.lookup('_run', 3)!(
              rt, [boot.goal, identityOf(module, sig), module]),
          equals(BodyKernelResult.success));

      // Stand in the launched goal and ask for its module.
      final launched = rt.gq.items.last;
      rt.currentGoalId = launched.id;

      final (outWriter, _) = rt.heap.allocateVariable();
      expect(rt.bodyKernels.lookup('_self_module', 1)!(rt, [VarRef(outWriter)]),
          equals(BodyKernelResult.success));
      expect(identical(rt.heap.getValue(outWriter), module), isTrue,
          reason: 'self_module is the inverse of run');
    });

    test('aborts when the third argument is not a module value', () {
      final rt = GlpRuntime();
      registerModuleKernels(rt);
      final kernel = rt.bodyKernels.lookup('_run', 3)!;
      expect(kernel(
              rt, [ConstTerm('boot'), ConstTerm('t'), ConstTerm('not_a_module')]),
          equals(BodyKernelResult.abort));
    });

    test('aborts when the module exposes no such entry point', () {
      final rt = GlpRuntime();
      registerModuleKernels(rt);
      // A certified module, so that the certificate check passes and the
      // entry point is what is asked (the `artefact` fixture carries no
      // certificate, and run/3 refuses it for that first).
      final module = projectModule;
      final kernel = rt.bodyKernels.lookup('_run', 3)!;
      final before = rt.gq.length;
      expect(kernel(
              rt, [ConstTerm('no_such_procedure_xyz'), ConstTerm('t'), module]),
          equals(BodyKernelResult.abort));
      expect(rt.gq.length, equals(before),
          reason: 'a failed resolution enqueues nothing');
    });

    test('aborts under another type identity than the exports record', () {
      final rt = GlpRuntime();
      registerModuleKernels(rt);
      final (sig, _) =
          firstRunnableEntry(projectModule.artefact as Artefact);
      final boot = bootGoalFor(rt, sig);
      final before = rt.gq.length;
      expect(
          rt.bodyKernels.lookup('_run', 3)!(
              rt, [boot.goal, ConstTerm('0000'), projectModule]),
          equals(BodyKernelResult.abort));
      expect(rt.gq.length, before);
      expect(rt.bodyKernels.lookup('_run', 2), isNull,
          reason: 'run/2 is not in the language');
    });

    test('a ground argument of the posted goal is put in a variable bound to '
        'it', () {
      // Runtime specification v2.16.3 §1.1: a goal's argument registers hold
      // variables.  Until 2026-10-13 run/3 put a ground argument
      // there as it was, and run(entry([], Out), T, M) failed the runner's
      // assertion at the goal's first reduction.
      final rt = GlpRuntime();
      registerModuleKernels(rt);
      final (y, _) = rt.heap.allocateVariable();
      final kernel = rt.bodyKernels.lookup('_run', 3)!;
      expect(
          kernel(rt, [
            StructTerm('go', [ConstTerm(41), VarRef(y)]),
            identityOf(projectModule, 'go/2'),
            projectModule
          ]),
          equals(BodyKernelResult.success));
      final env = rt.getGoalEnv(rt.gq.items.last.id)!;
      final first = env.arg(0);
      expect(first, isA<VarRef>());
      final bound = rt.heap.getValue((first as VarRef).addr);
      expect(bound is ConstTerm ? bound.value : bound, 41);
      expect(env.arg(1), isA<VarRef>());
    });
  });

  group('the module value carries the artefact — h(M) and code', () {
    test("h(M) is the unit's flattened-source hash, and the code is intact",
        () {
      final dir = _tempProject(_projectSource);
      try {
        final engine = GlpEngine(rootSelfGlpPath: _rootSelf, identity: _compiler);
        engine.loadProgram(dir.path);

        final moduleValue = engine.appModule;
        expect(moduleValue, isNotNull,
            reason: 'loading a program gives the app a module value');
        final a = moduleValue!.artefact;
        expect(a, isA<Artefact>());
        final art = a as Artefact;

        // h(M): the source identity, independently recomputed from disk.
        final expected =
            flattenProject(dir.path, rootSelfGlpPath: _rootSelf).hM;
        expect(art.hM.length, equals(32));
        expect(art.hM, equals(expected),
            reason: "h(M) is the SHA-256 of the linked, pruned program's "
                'canonical print');

        // Code: the reachable procedures are present as compiled symbols.
        final compiledSigs =
            art.symbols.where((s) => s.compiled).map((s) => s.signature);
        expect(compiledSigs, isNotEmpty);
        expect(compiledSigs.any((s) => s.contains('go')), isTrue,
            reason: 'the exported entry point is compiled into the artefact');
      } finally {
        dir.deleteSync(recursive: true);
      }
    });

    test('the artefact round-trips through toBytes/fromBytes', () {
      final dir = _tempProject(_projectSource);
      try {
        final engine = GlpEngine(rootSelfGlpPath: _rootSelf, identity: _compiler);
        engine.loadProgram(dir.path);
        final art = engine.appModule!.artefact as Artefact;

        final bytes = art.toBytes();
        final back = Artefact.fromBytes(bytes);

        expect(back.hM, equals(art.hM), reason: 'h(M) survives the wire');
        expect(back.moduleName, equals(art.moduleName));
        expect(back.isaVersion, equals(art.isaVersion));
        expect(back.symbols.length, equals(art.symbols.length));
        expect(back.toBytes(), equals(bytes),
            reason: 'byte-for-byte stable — the artefact is what gets shipped');
      } finally {
        dir.deleteSync(recursive: true);
      }
    });

    test('a module value built at load can be run', () {
      final dir = _tempProject(_projectSource);
      try {
        final engine = GlpEngine(rootSelfGlpPath: _rootSelf, identity: _compiler);
        engine.loadProgram(dir.path);
        final moduleValue = engine.appModule!;
        final art = moduleValue.artefact as Artefact;

        final rt = GlpRuntime();
        registerModuleKernels(rt);
        final (sig, entry) = firstRunnableEntry(art);
        final boot = bootGoalFor(rt, sig);

        expect(
            rt.bodyKernels.lookup('_run', 3)!(
                rt, [boot.goal, identityOf(moduleValue, sig), moduleValue]),
            equals(BodyKernelResult.success));
        final launched = rt.gq.items.last;
        expect(launched.pc, equals(entry));
        expect(identical(rt.getGoalModule(launched.id), moduleValue), isTrue);
      } finally {
        dir.deleteSync(recursive: true);
      }
    });
  });

  // The certificate is verified before the code runs: the loader "computes
  // SHA-256 of the body and verifies it equals the compiled identity in the
  // certificate; verifies the certificate's signature under the key the
  // certificate carries" (IGLP code-format-fragment.tex, Loader, step 1), and
  // the machine "activates no program whose certificate does not verify" (GSG
  // s6-security.tex, G1).  run/3 is the activation, an adopter's of
  // a module it received included (GLP #3 Cowork, 2026-10-02 15:46 UTC, B6).
  group('run/3 activates no module whose certificate does not verify', () {
    /// [module]'s artefact with its body as it is and [certificate] after it,
    /// read back as a module value does when it arrives (payload_codec.dart).
    ModuleTerm withCertificate(ModuleTerm module, Certificate certificate) {
      final bytes = (module.artefact as Artefact).toBytes();
      final w = WireWriter();
      for (final b in Uint8List.sublistView(
          bytes, 0, Artefact.bodyLength(bytes))) {
        w.u8(b);
      }
      certificate.write(w);
      final artefact = Artefact.fromBytes(w.toBytes());
      return ModuleTerm(artefact, name: artefact.moduleName);
    }

    Certificate certificateOf(ModuleTerm module) =>
        (module.artefact as Artefact).certificate;

    /// Run [module]'s first runnable entry by `_run/3` under the type identity
    /// the module's exports record for it, so that the type check passes; the
    /// kernel's result, and how many goals it enqueued.
    (BodyKernelResult, int) activate(ModuleTerm module) {
      final rt = GlpRuntime();
      registerModuleKernels(rt);
      final (sig, _) = firstRunnableEntry(module.artefact as Artefact);
      final boot = bootGoalFor(rt, sig);
      final before = rt.gq.length;
      final result = rt.bodyKernels.lookup('_run', 3)!(
          rt, [boot.goal, identityOf(module, sig), module]);
      return (result, rt.gq.length - before);
    }

    test('a module compiled and signed at load runs (control)', () {
      expect(certificateOf(projectModule).verifies(), isTrue);
      expect(activate(projectModule), (BodyKernelResult.success, 1));
    });

    test('the same code read back with its certificate as it is runs', () {
      final module =
          withCertificate(projectModule, certificateOf(projectModule));
      expect(activate(module), (BodyKernelResult.success, 1));
    });

    test('a module refused a certificate is not activated', () {
      final c = certificateOf(projectModule);
      final module = withCertificate(
          projectModule, Certificate.refused(hSrc: c.hSrc, hBin: c.hBin));
      expect(activate(module), (BodyKernelResult.abort, 0));
    });

    test('a forged signature is not activated', () {
      final c = certificateOf(projectModule);
      final forged = Uint8List.fromList(c.signature)..[0] ^= 0xFF;
      final module = withCertificate(
          projectModule,
          Certificate(
              agent: c.agent, hSrc: c.hSrc, hBin: c.hBin, signature: forged));
      expect(activate(module), (BodyKernelResult.abort, 0));
    });

    test('a certificate over another compiled identity is not activated, '
        'though its signature verifies', () {
      final c = certificateOf(projectModule);
      final other = Uint8List.fromList(c.hBin)..[0] ^= 0xFF;
      final signed = Certificate.signed(
          signer: LayerSigner(
              SimulationNetworkClient.alone(PersonIdentity.generate().keyPair)),
          hSrc: c.hSrc,
          hBin: other);
      expect(signed.verifies(), isTrue);
      final module = withCertificate(projectModule, signed);
      expect(activate(module), (BodyKernelResult.abort, 0));
    });
  });
}
