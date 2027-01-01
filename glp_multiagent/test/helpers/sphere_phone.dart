/// The phones of a Sphere App in a test, by the app's own host
/// (lib/sphere_host.dart): what each one's person sees and presses, and the
/// build of the app.
library;

import 'dart:io';

import 'package:glp_multiagent/glp_sources.dart';
import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/superapp_host.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_runtime/multiagent/glp_network.dart';
import 'package:glp_runtime/multiagent/identity.dart' show PersonIdentity;
import 'package:glp_runtime/multiagent/stored_program.dart';

import '../programs_dir.dart';

/// A phone: its app, and what its person sees and does.
class SpherePhone {
  final String name;
  final SuperAppHost host;
  final GlpNetwork net;
  late final SphereView view = sphereView(host);
  final List<String> errors = [];
  SpherePhone(this.name, this.host, this.net) {
    host.onOutput = (line) {
      if (line.startsWith('[ERROR]') || line.contains('ABORT')) {
        errors.add(line);
      }
    };
    view;
  }

  String get key => host.key;
  SphereScreenTerm get screen => view.screen ?? const SphereScreenTerm();

  /// How long a phone waits before the test fails.
  static Duration patience = const Duration(seconds: 30);

  /// Waits until [test] holds of what the person sees.
  Future<void> until(String what, bool Function() test) async {
    final clock = Stopwatch()..start();
    while (!test()) {
      if (errors.isNotEmpty) throw StateError('$name: ${errors.first}');
      if (clock.elapsed > patience) {
        throw StateError('$name waits for $what; buttons '
            '${[for (final b in screen.buttons) SphereView.keyOf(b)]}, '
            'lists ${[
          for (final l in screen.lists) '${l.name}: ${l.rows.length}'
        ]}, '
            'waiting ${screen.waiting.map(formatTerm)}, '
            'declined ${screen.declined.map(formatTerm)}, '
            'refused ${screen.refused.map(formatTerm)}, '
            'notice ${view.notice}, errors $errors');
      }
      await Future<void>.delayed(const Duration(milliseconds: 20));
    }
  }

  SphereButton? button(String title, [String? with_]) => screen.buttons
      .where((b) =>
          isCalled(b, title) &&
          (with_ == null || b.shown.any((v) => textOf(v.value) == with_)))
      .firstOrNull;

  Future<void> press(String title,
      {String? with_, List<GTerm> values = const []}) async {
    await until('the button $title', () => button(title, with_) != null);
    await view.press(button(title, with_)!, values);
  }

  Future<void> yes() async {
    await until('a question', () => screen.questions.isNotEmpty);
    await view.answer(screen.questions.first, true);
  }

  bool has(String list, String who) => screen.lists.any((l) =>
      l.name == list &&
      l.rows.any(
          (r) => r.any((w) => w.value != null && textOf(w.value!) == who)));
}

/// Whether [b] is the button [title], or, where several acts have its title,
/// `Create child`, the one of them with that field, as the lines `Word` of a
/// sphere name it.
bool isCalled(SphereButton b, String title) =>
    b.title == title || b.fields.any((f) => '${b.title} ${f.name}' == title);

/// The Childhood Sphere App built for a test under a name of its own.
typedef SphereBuild = ({
  String name,
  Directory sphere,
  GlpPaths glp,
  StoredProgram compiled
});

/// The build of the app (phones/tools/build-sphere.sh): the program printed,
/// then compiled, then staged in [dir] with what the phone reads besides; the
/// phones read the staged tree alone.  The test deletes the directory of the
/// sphere at its end.
Future<SphereBuild> buildSphere(Directory dir) async {
  final programs = programsDir(), name = 'test_$pid';
  final sphere = Directory('$programs/spheres/$name')..createSync();
  Future<void> run(String what, List<String> args,
      [Map<String, String>? env]) async {
    final r = await Process.run(what, args, environment: env);
    if (r.exitCode != 0) {
      throw StateError('$args: ${r.stdout}\n${r.stderr}');
    }
  }

  for (final f in ['sphere.txt', 'sphere.term']) {
    File('$programs/spheres/childhood/$f').copySync('${sphere.path}/$f');
  }
  // SPHERE_KEPT=<directory> keeps the program there, and takes the one that it
  // has: for a second run with the same sources, since the build takes minutes.
  final kept = Platform.environment['SPHERE_KEPT'];
  if (kept != null && File('$kept/app.program').existsSync()) {
    await run('cp', ['-r', '$kept/app', '$kept/app.program', sphere.path]);
  } else {
    await run('sh', [
      '$programs/vglp/cva/platform/sphere.sh',
      '${sphere.path}/sphere.txt',
      '${sphere.path}/app',
    ]);
    File('${sphere.path}/app.program').writeAsBytesSync(StoredProgram.compile(
            '${sphere.path}/app',
            rootSelfGlpPath: '$programs/self.glp',
            host: PersonIdentity.generate(),
            hostsOwn: true)
        .toBytes());
    if (kept != null) {
      Directory(kept).createSync(recursive: true);
      await run('cp', ['-r', '${sphere.path}/app', kept]);
      await run('cp', ['${sphere.path}/app.program', kept]);
    }
  }
  await run('bash', ['tool/sync_glp_assets.sh', '--sphere', name],
      {'GLP_ASSETS_OUT': '${dir.path}/glp'});
  final glp = GlpPaths('', '', '${dir.path}/glp/programs/self.glp');
  final compiled =
      StoredProgram.fromBytes(File(glp.sphereCompiled(name)).readAsBytesSync());
  return (name: name, sphere: sphere, glp: glp, compiled: compiled);
}
