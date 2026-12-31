/// `resolveGlpPaths()` must choose its source tree by the platform, and this
/// test is what holds it to that.
///
/// The loader used to take the first of three branches whose directory
/// existed: the repo beside the package, then the hard-coded clone under
/// `/Users/udi/Grassroots/GLP/programs`, then the bundle.  An iOS Simulator
/// build runs on the Mac's own filesystem, so the second directory is there
/// and the sandboxed app read the repo and never opened its bundle.  What it
/// then ran was whichever artefacts a suite run had last left in the clone ---
/// `denominated.glpw` not among them --- and the super-app's `load_file/2`
/// aborted, with the home agent dead after it (Currencies, 2026-09-17).
///
/// So the branch is asserted, not the desktop behaviour: a test that only
/// checks that a desktop host reads the repo passes on the defect.  The
/// platform is injected because that is the one thing a host running
/// `flutter test` cannot be --- a phone --- and the sandboxed branch is the
/// branch that was never taken.
///
/// `getApplicationDocumentsDirectory()` reaches the platform through the
/// `path_provider` method channel, which no plugin answers under
/// `flutter test`; the mock handler below answers it with a fresh temporary
/// directory, which stands in for the app's Documents directory.
library;

import 'dart:io';

import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/glp_sources.dart';

const _pathProvider = MethodChannel('plugins.flutter.io/path_provider');

/// The artefact whose absence killed the simulator run.
const _denominated = 'programs/social/graph/core/denominated.glpw';

void main() {
  TestWidgetsFlutterBinding.ensureInitialized();

  late Directory docs;

  setUp(() {
    docs = Directory.systemTemp.createTempSync('glp_docs_');
    TestDefaultBinaryMessengerBinding.instance.defaultBinaryMessenger
        .setMockMethodCallHandler(
      _pathProvider,
      (call) async =>
          call.method == 'getApplicationDocumentsDirectory' ? docs.path : null,
    );
  });

  tearDown(() {
    TestDefaultBinaryMessengerBinding.instance.defaultBinaryMessenger
        .setMockMethodCallHandler(_pathProvider, null);
    if (docs.existsSync()) docs.deleteSync(recursive: true);
  });

  test('a sandboxed build copies its bundle once, and again when the bundle '
      'has other files or a copy did not end', () async {
    final glp = await resolveGlpPaths(sandboxed: true);
    final root = File(glp.rootSelfGlp), copied = File('${docs.path}/glp/copied');
    final text = root.readAsStringSync(), digest = copied.readAsStringSync();
    expect(digest, matches(RegExp(r'^# [0-9a-f]{64}$')));

    // Copied already: the file stays as it is.
    root.writeAsStringSync('%');
    await resolveGlpPaths(sandboxed: true);
    expect(root.readAsStringSync(), '%');

    // The copy of another bundle.
    copied.writeAsStringSync('# ${'0' * 64}');
    await resolveGlpPaths(sandboxed: true);
    expect(root.readAsStringSync(), text);
    expect(copied.readAsStringSync(), digest);

    // A copy that did not end.
    root.writeAsStringSync('%');
    copied.deleteSync();
    await resolveGlpPaths(sandboxed: true);
    expect(root.readAsStringSync(), text);
  });

  test('a sandboxed build reads its bundle, never a desktop path', () async {
    final glp = await resolveGlpPaths(sandboxed: true);

    // Every path the loader hands the engine, the derived ones included: the
    // super-app's own directory is where a mini-app artefact is read from, and
    // the currency's directory is derived from the root self.glp.
    final returned = <String, String>{
      'graphDir': glp.graphDir,
      'cssnDir': glp.cssnDir,
      'rootSelfGlp': glp.rootSelfGlp,
      'coreDir': glp.coreDir,
      'pingappDir': glp.pingappDir,
      'bondsDir': glp.bondsDir,
      'testerDir': glp.testerDir,
    };
    returned.forEach((name, p) {
      expect(p, startsWith('${docs.path}/'),
          reason: '$name is not under the documents directory: $p');
      expect(p.contains('/Users/udi/'), isFalse,
          reason: '$name reaches the developer\'s filesystem: $p');
      expect(p.contains('../programs'), isFalse,
          reason: '$name reaches the repo beside the package: $p');
    });

    // The bundle is the source, so everything it carries must have landed.
    final bundled = await bundledGlp();
    expect(bundled, isNotEmpty, reason: 'the bundle\'s manifest names nothing');
    for (final a in bundled.keys) {
      final f = File('${docs.path}/glp/$a');
      expect(f.existsSync(), isTrue,
          reason: '$a was not written under the documents directory');
      expect(f.lengthSync(), greaterThan(0), reason: '$a landed empty');
    }

    // Its sources are every .glp of the trees the app loads --- the
    // directories GlpPaths names --- read from the repository as discovery
    // reads a program: every .glp of the tree, the self.glp of each directory
    // from the root down to it (TGLP modules.tex, Compilation, first step),
    // and a .vglp no .glp stands beside, with the dispatcher's generic source
    // and the part typed over the type of a position, views.glp, as
    // tool/sync_glp_assets.sh stages them; and
    // nothing else.  Until 2026-10-07 the loader and the script each listed
    // the files, and both lacked programs/social/graph/ui/self.glp (GSG,
    // gap abe6081f).
    final repo = await resolveGlpPaths(sandboxed: false);
    final programs = File(repo.rootSelfGlp).parent.path;
    String rel(String path) => 'programs/${path.substring(programs.length + 1)}';
    final expected = <String>{'programs/self.glp'};
    var vglp = false;
    for (final tree in [
      repo.graphDir,
      repo.cssnDir,
      repo.bondsDir,
    ]) {
      expect(tree.startsWith('$programs/'), isTrue, reason: tree);
      for (var d = Directory(tree).parent;
          d.path.length > programs.length;
          d = d.parent) {
        if (File('${d.path}/self.glp').existsSync()) {
          expected.add(rel('${d.path}/self.glp'));
        }
      }
      for (final f in Directory(tree).listSync(recursive: true).whereType<File>()) {
        if (f.path.endsWith('.glp')) {
          expected.add(rel(f.path));
        } else if (f.path.endsWith('.vglp') &&
            !File('${f.path.substring(0, f.path.length - 5)}.glp').existsSync()) {
          expected.add(rel(f.path));
          vglp = true;
        }
      }
    }
    if (vglp) {
      expected.add('programs/vglp/dispatcher.glp');
      expected.add('programs/vglp/views.glp');
    }
    // The services the app is configured with, beside the program (GSA
    // paper, Appendix "The Operating System", "Boot": "the configuration is
    // a file of the repository the app reads when it is built"), which the
    // asset sync stages and SuperAppHost reads.
    expected.add('programs/social/graph/core/services.json');
    // The drawing programs of the UI layer, which the asset sync stages
    // beside them: the renderer loads each in an engine of its own
    // (lib/ui_runtime/pictures.dart).
    for (final f in Directory('$programs/gce/ui/pictures').listSync().whereType<File>()) {
      if (f.path.endsWith('.glp')) expected.add(rel(f.path));
    }
    // The cards the mini-apps' screens are drawn by (lib/app_cards.dart).
    for (final f in Directory('$programs/gce/ui').listSync().whereType<File>()) {
      if (f.path.endsWith('.json')) expected.add(rel(f.path));
    }
    // The look of each app, which the asset sync stages where the site's
    // build reads it (lib/ui_runtime/look.dart): the families' colours,
    // every contract's NAME.txt, a .txt with a "% Owner:" line, and the
    // site's about.json beside programs/.
    expected.add('programs/apps/look.json');
    for (final f in Directory(programs).listSync(recursive: true).whereType<File>()) {
      // A tree that another test makes under programs/tests while it runs, as superapp_update_test does, is no
      // tree of the app's.
      if (rel(f.path).startsWith(RegExp(r'programs/tests/glp_\w+_\w{6}/'))) continue;
      if (f.path.endsWith('.txt') &&
          f.readAsLinesSync().any((l) => l.startsWith('% Owner:'))) {
        expected.add(rel(f.path));
      }
    }
    expected.add('servers/peoplesweb/web/about.json');
    final sources = bundled.keys.where((p) => !p.endsWith('.glpw')).toSet();
    // The tester's harness (programs/phones/harness, Phones') is staged only
    // by `tool/sync_glp_assets.sh --tester`, for the tester's build
    // (lib/main_tester.dart): the default bundle, the released app's and the
    // one the suite's asset step stages, carries none of it.
    expect(bundled.keys.where((p) => p.startsWith('programs/phones/')), isEmpty,
        reason: 'the default bundle holds the tester\'s harness; '
            'only tool/sync_glp_assets.sh --tester stages it');
    expect(sources, contains('programs/social/graph/ui/self.glp'));
    expect(sources.difference(expected), isEmpty,
        reason: 'the bundle holds sources no tree the app loads holds');
    expect(expected.difference(sources), isEmpty,
        reason: 'the bundle lacks sources of the trees the app loads');

    // And every certified mini-app the asset sync builds: the
    // `for a in` list of tool/sync_glp_assets.sh, which the suite's asset
    // step reads too.
    final script = File('tool/sync_glp_assets.sh').readAsStringSync();
    final built = RegExp(r'^for a in (.*); do$', multiLine: true)
        .firstMatch(script)!
        .group(1)!
        .trim()
        .split(RegExp(r'\s+'));
    expect(built, isNotEmpty);
    expect(bundled.keys, contains(_denominated),
        reason: 'the denominated mini-app is not in the bundle');
    for (final a in built) {
      expect(bundled.keys, contains('programs/social/graph/core/$a.glpw'),
          reason: 'the $a mini-app is not in the bundle');
    }
  });

  test('a desktop build still reads the repo beside the package', () async {
    final glp = await resolveGlpPaths(sandboxed: false);

    expect(glp.rootSelfGlp, endsWith('/programs/self.glp'));
    expect(glp.rootSelfGlp.startsWith(docs.path), isFalse,
        reason: 'the desktop branch fell through to the bundle: '
            '${glp.rootSelfGlp}');
    expect(File(glp.rootSelfGlp).existsSync(), isTrue,
        reason: 'the desktop branch names no root self.glp on disc: '
            '${glp.rootSelfGlp}');
  });
}
