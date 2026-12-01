/// A GLP program run on the device in an engine of its own, for answers a screen or a person's program asks of
/// it: the drawing programs of the UI language (pictures.dart) and the bot's choices (app_bot.dart).  The program
/// is a file, with the programs it names on a line `%% uses: PATH` (relative to it) loaded with it, one program.
library;

import 'dart:io';

import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/runtime/terms.dart' as rt;

import 'term.dart';

class GlpProgram {
  final GlpEngine _engine;
  GlpProgram._(this._engine);

  /// The program at [path], with what it uses, its root self.glp [rootSelf]; null where it does not load.
  static GlpProgram? load(String path, String rootSelf) {
    // Each path in the platform's own form, as the runtime keys its modules (one separator throughout on Windows).
    path = native(path);
    rootSelf = native(rootSelf);
    try {
      final f = File(path);
      if (!f.existsSync()) return null;
      final own = f.readAsStringSync();
      final parts = <String>[
        for (final m in RegExp(r'^%% uses: (\S+)\s*$', multiLine: true).allMatches(own))
          File('${f.parent.path}/${m.group(1)}').readAsStringSync(),
        own,
      ];
      final e = GlpEngine(rootSelfGlpPath: rootSelf);
      if (!e.loadSource(parts.join('\n'), filename: 'program:${f.uri.pathSegments.last}')) return null;
      return GlpProgram._(e);
    } catch (_) {
      return null;
    }
  }

  /// [path] absolute and normalised, in the platform's own form.
  static String native(String path) => File(path).absolute.uri.normalizePath().toFilePath();

  /// A constant of GLP's term syntax: a quoted atom or string.
  static String quoted(String s) => "'${s.replaceAll(r'\', r'\\').replaceAll("'", r"\'")}'";

  /// A string of GLP's term syntax.
  static String string(String s) => '"${s.replaceAll(r'\', r'\\').replaceAll('"', r'\"')}"';

  rt.Term? _deref(rt.Term t) {
    final d = _engine.runtime.heap.dereference(t);
    if (d is rt.StructTerm) return rt.StructTerm(d.functor, [for (final a in d.args) _deref(a) ?? a]);
    return d is rt.VarRef ? null : d;
  }

  /// The value of the variable [out] once [goal] is run; null where it is not bound.
  rt.Term? run(String goal, String out) {
    final g = _engine.postGoal(goal);
    g.scheduler.drainToQuiescence(maxCycles: 50000000);
    final v = g.variables[out];
    return v == null ? null : _deref(rt.VarRef(v));
  }

  static List<rt.Term> list(rt.Term? t) {
    final out = <rt.Term>[];
    while (t is rt.StructTerm && t.functor == '.' && t.args.length == 2) {
      out.add(t.args[0]);
      t = t.args[1];
    }
    return out;
  }

  /// A term of the runtime as the screens' terms: a structure, a list, a number, an atom.
  static GTerm term(rt.Term t) {
    if (t is rt.StructTerm && t.functor == '.' && t.args.length == 2) return GList([for (final x in list(t)) term(x)]);
    if (t is rt.StructTerm) return GStruct(t.functor, [for (final a in t.args) term(a)]);
    if (t is rt.ConstTerm) {
      final v = t.value;
      if (v is int) return GInt(v);
      if (v is rt.Nil) return const GList([]);
      return GAtom('$v');
    }
    return GAtom('$t');
  }

  static String text(rt.Term? t) => t is rt.ConstTerm ? '${t.value}' : '';
  static int integer(rt.Term? t) => t is rt.ConstTerm && t.value is int ? t.value as int : -1;
}
