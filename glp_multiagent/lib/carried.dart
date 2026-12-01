/// The mini-apps the phone carries, as the operating system's program has them (programs/gce/app/os.glp,
/// carries/1): the phone reads its names, titles and artefacts from there and keeps no table of its own.
library;

import 'dart:io';

import 'package:glp_runtime/runtime/terms.dart' as rt;

import 'ui_runtime/glp_program.dart';

/// A mini-app the phone carries, as os.glp's carries/1 has it: the name home installs it under, its title (its
/// contract's name, by which App's programs name it), and its artefact beside the super-app's program.
typedef Carry = ({String name, String title, String artefact});

/// The mini-apps the phone carries, read from os.glp (carries/1); empty where it does not load.
class Carried {
  final List<Carry> all;
  const Carried(this.all);
  static const none = Carried([]);

  static Carried read(String rootSelfGlp) {
    final os = GlpProgram.load('${File(rootSelfGlp).parent.path}/gce/app/os.glp', rootSelfGlp);
    if (os == null) return none;
    return Carried([
      for (final t in GlpProgram.list(os.run('carries(C)', 'C')))
        if (t is rt.StructTerm && t.functor == 'carry' && t.args.length == 3)
          (name: GlpProgram.text(t.args[0]), title: GlpProgram.text(t.args[1]), artefact: GlpProgram.text(t.args[2]))
    ]);
  }

  /// The name of the mini-app titled [title]; null where the phone carries none.
  String? nameOf(String title) => all.where((c) => c.title == title).firstOrNull?.name;

  /// The title of the mini-app named [name]; the name itself where the phone carries none.
  String titleOf(String name) => all.where((c) => c.name == name).firstOrNull?.title ?? name;
}

