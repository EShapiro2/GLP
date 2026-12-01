/// Reading a mini-app's screen and acting on it, for the bot (app_bot.dart): its machine state, the persons in it,
/// its request form and its questions.  Flutter-free.
library;

import '../app_home.dart';
import '../superapp_host.dart';
import '../ui_runtime/bridge.dart';
import '../ui_runtime/runtime.dart';
import '../ui_runtime/term.dart';

/// A value as text: an atom's name, a string's value, any other term printed.
String textOf(GTerm t) => t is GAtom ? t.name : t is GString ? t.value : formatTerm(t);

/// The text a speech act says: `speech(utterance(Text), Signer)`'s Text.
String? saidOf(GTerm t) {
  if (t is GStruct && t.functor == 'speech' && t.args.isNotEmpty) return saidOf(t.args[0]);
  if (t is GStruct && t.functor == 'utterance' && t.args.length == 1) return textOf(t.args.single);
  return null;
}

GTerm speechOf(String text, String me) => GStruct('speech', [GStruct('utterance', [GString(text)]), GAtom(me)]);

class MiniApp {
  final SuperAppHost host;
  final String name;
  MiniApp(this.host, this.name);

  UiRuntime? get ui => host.apps[name];
  String get me => host.key;

  List<GTerm> get atoms => AppHome.atomsOfView(ui?.bridge.construct(0)?.view) ?? const [];
  List<GTerm> get pending => AppHome.pendingOfView(ui?.bridge.construct(0)?.view);

  /// The atoms of [functor], each its arguments.
  List<List<GTerm>> facts(String functor) => [
        for (final a in atoms)
          if (a is GStruct && a.functor == functor) a.args
      ];

  bool holds(String f) => atoms.any((a) => (a is GAtom && a.name == f) || (a is GStruct && a.functor == f));

  List<String> get friends => [for (final a in facts('friend')) if (a.length == 1) textOf(a.single)];

  OpenConstruct? get menu => ui == null ? null : AppHome.menuOf(ui!);

  /// The person proposes [act] on the app's request form.
  bool propose(GTerm act) {
    final r = ui, m = menu;
    if (r == null || m == null) return false;
    r.bridge.grant(m.id, questionAt(m.view) ?? const GList([]), GStruct('propose', [act]));
    return true;
  }

  /// The questions the app asks its person, each its construct, the attempt asked about and its path.
  List<({OpenConstruct c, GTerm? attempt, GList path})> get questions {
    final r = ui;
    if (r == null) return const [];
    return [
      for (final c in r.bridge.constructs)
        if (c.id != 0 && !formatTerm(c.widget).contains('social_menu'))
          if (AppHome.questionIn(c.view) case final GList path) (c: c, attempt: attemptIn(c.view), path: path)
    ];
  }

  void answer(OpenConstruct c, GList path, bool yes) => ui?.bridge.grant(c.id, path, GAtom(yes ? 'yes' : 'no'));

  static GTerm? attemptIn(GTerm v) {
    if (v is GStruct && v.functor == 'attempt' && v.args.length == 5) return v;
    final kids = v is GStruct ? v.args : v is GList ? v.items : const <GTerm>[];
    for (final k in kids) {
      final a = attemptIn(k);
      if (a != null) return a;
    }
    return null;
  }

  /// The act an attempt proposes: `attempt(I, N, K, C, R)`'s C.
  static GTerm? actOf(GTerm? attempt) => attempt is GStruct && attempt.args.length == 5 ? attempt.args[3] : null;
}
