/// Home as the App contract's own app (fork prototype for EShapiro2/GLP#189).
///
/// The super-app's home is App, the Grassroots App's contract, run as the person's first mini-app
/// (programs/apps/app) and drawn from its UI structure (programs/gce/ui/App.ui).  What the operating system does
/// for App is decided in GLP, programs/gce/app/os.glp: here home's screen and App's state are read into the terms it
/// takes, and the acts it gives are carried out, each once, and again only where its effect has not come.  No act
/// of the person's is taken here: the scripts she chose take hers ([RoutingScript], ui_runtime/routing.dart).
library;

import 'dart:async';
import 'dart:io';

import 'package:glp_runtime/runtime/terms.dart' as rt;
import 'package:glp_runtime/wire/artefact.dart' show Artefact;

import 'carried.dart';
import 'superapp_host.dart';
import 'ui_runtime/glp_program.dart';
import 'ui_runtime/bridge.dart';
import 'ui_runtime/runtime.dart';
import 'ui_runtime/term.dart';

class AppHome {
  final SuperAppHost host;
  Timer? _timer;
  final Set<String> _installing = {};
  bool _placeOpen = false;
  final Map<String, DateTime> _proposed = {};
  final Set<String> _answered = {};
  final Set<String> _activated = {};

  /// Told whenever the policy acted, for a log.
  void Function(String what)? onAct;

  /// Called after each tick: the device's script of the person's routing rules runs here, where she chose one
  /// (ui_runtime/routing.dart).
  void Function()? afterTick;

  /// The mini-apps the phone carries (os.glp).
  final Carried carried;

  AppHome(this.host, {Carried? carried}) : carried = carried ?? host.carried;


  /// The compiler keys home was told to trust, each once.
  final Set<String> _trusted = {};

  /// When the first install may be carried out: at once at a first start; at a restart, once the mini-apps restored
  /// with the agent's state have drawn again (self.glp, refreshes/3), so that one installed is not installed twice.
  DateTime? _installFrom;

  void start() {
    _timer ??= Timer.periodic(const Duration(milliseconds: 300), (_) {
      try {
        tick();
        afterTick?.call();
      } catch (e, st) {
        onAct?.call('ERROR $e ${st.toString().split('\n').take(3).join(' | ')}');
      }
    });
  }

  void dispose() => _timer?.cancel();

  // ---------- home's screen ----------

  OpenConstruct? _find(UiRuntime r, bool Function(OpenConstruct c) p) {
    for (final c in r.bridge.constructs) {
      if (c.id != 0 && p(c)) return c;
    }
    return null;
  }

  static GList? questionIn(GTerm v) {
    final p = questionAt(v);
    if (p != null) return p;
    final kids = v is GStruct ? v.args : v is GList ? v.items : const <GTerm>[];
    for (final a in kids) {
      final q = questionIn(a);
      if (q != null) return q;
    }
    return null;
  }

  OpenConstruct? get _form => _find(host.ui, (c) => formatTerm(c.widget).startsWith('input_box(menu('));

  void _request(GTerm r) {
    final f = _form;
    if (f == null) return;
    final q = questionAt(f.view);
    if (q == null) return;
    host.ui.bridge.grant(f.id, q, r);
    onAct?.call('home request ${formatTerm(r)}');
  }

  void _answer(OpenConstruct c, String a) {
    host.ui.bridge.grant(c.id, questionIn(c.view)!, GAtom(a));
    onAct?.call('answered $a on ${formatTerm(c.widget).split('(').take(2).join('(')}');
  }

  // ---------- App's state ----------

  /// App's machine state, its atoms; null before its first view.
  List<GTerm>? get appAtoms => atomsOfView(host.apps['app']?.bridge.construct(0)?.view);

  /// The approvals pending in the last view a mini-app wrote on construct 0, `view(Me, S, K, A, Ts)`'s A.
  static List<GTerm> pendingOfView(GTerm? output) {
    if (output is! GList) return const [];
    List<GTerm> pending = const [];
    for (final e in output.items) {
      if (e is GStruct && e.functor == 'view' && e.args.length == 5 && e.args[3] is GList) {
        pending = (e.args[3] as GList).items;
      }
    }
    return pending;
  }

  /// The machine state of the last view a mini-app wrote on construct 0, `view(Me, S, K, A, Ts)`'s S
  /// (vGLP, Section 5.4, "The compilation"); null before the first.
  static List<GTerm>? atomsOfView(GTerm? output) {
    if (output is! GList) return null;
    List<GTerm>? atoms;
    for (final e in output.items) {
      if (e is GStruct && e.functor == 'view' && e.args.length == 5 && e.args[1] is GList) {
        atoms = (e.args[1] as GList).items;
      }
    }
    return atoms;
  }

  /// The carried mini-app a program term names: the utterance inside it, by title.
  String? carriedOf(GTerm prog) {
    if (prog is GStruct) {
      if (prog.functor == 'utterance' && prog.args.length == 1) {
        final t = prog.args.single;
        final title = t is GString ? t.value : t is GAtom ? t.name : null;
        return title == null ? null : carried.nameOf(title);
      }
      for (final a in prog.args) {
        final c = carriedOf(a);
        if (c != null) return c;
      }
    }
    return null;
  }

  static String _key(GTerm t) => t is GAtom ? t.name : t is GString ? t.value : formatTerm(t);


  // ---------- the person's acts in a mini-app ----------

  String get me => host.key;

  static OpenConstruct? menuOf(UiRuntime r) {
    for (final c in r.bridge.constructs) {
      if (c.id != 0 && formatTerm(c.widget).contains('social_menu')) return c;
    }
    return null;
  }

  /// Proposes [act] in the mini-app [app] once, and again after [again] where its effect has not come.
  bool propose(String app, GTerm act, String once, {Duration again = const Duration(seconds: 15)}) {
    final at = _proposed[once];
    if (at != null && DateTime.now().difference(at) < again) return false;
    final r = host.apps[app];
    final m = r == null ? null : menuOf(r);
    if (m == null) return false;
    _proposed[once] = DateTime.now();
    r!.bridge.grant(m.id, questionAt(m.view) ?? const GList([]), GStruct('propose', [act]));
    onAct?.call('proposed in $app ${formatTerm(act)}');
    return true;
  }

  static List<GTerm> atomsOf(SuperAppHost host, String app) =>
      atomsOfView(host.apps[app]?.bridge.construct(0)?.view) ?? const [];

  static bool holds(List<GTerm> atoms, String f, [String? arg]) => atoms.any((a) =>
      (a is GAtom && a.name == f && arg == null) || (a is GStruct && a.functor == f && (arg == null || a.args.any((x) => _key(x) == arg))));

  /// The operating system's program, os.glp; loaded at the first tick.
  GlpProgram? _os;
  bool _osTried = false;
  String _lastObs = '';
  DateTime _lastRun = DateTime(2000);
  List<rt.Term> _acts = const [];
  final Map<String, DateTime> _cardSeen = {};

  static String _q(String s) => GlpProgram.quoted(s);
  static String _flag(bool b) => b ? 'yes' : 'no';
  static String _keys(Iterable<String> ks) => '[${ks.map(_q).join(', ')}]';

  /// What a card of home's is about, read from its view as home.vglp writes it: its kind, the mini-app and the
  /// person.  A friend and a mini-app she installed, invitation(Friend, MiniApp, Invite?); a friend's invitation,
  /// approval(invited(Friend, MiniApp), Words, Decision?); a person nearby, nearby(Friend, Befriend?); a person's
  /// request to be friends, from(Friend, Decision?).  Null where
  /// the view is none of these.
  static ({String kind, String app, String who})? cardOf(GTerm v) {
    if (v is GStruct) {
      if (v.functor == 'invitation' && v.args.length == 3) return (kind: 'invitation', app: _key(v.args[1]), who: _key(v.args[0]));
      if (v.functor == 'invited' && v.args.length == 2) return (kind: 'invited', app: _key(v.args[1]), who: _key(v.args[0]));
      if (v.functor == 'nearby' && v.args.length == 2) return (kind: 'nearby', app: 'none', who: _key(v.args[0]));
      // A person's request to be friends, from(Friend, Decision?) (home.vglp, respond_friend).
      if (v.functor == 'from' && v.args.length == 2) return (kind: 'request', app: 'none', who: _key(v.args[0]));
    }
    final kids = v is GStruct ? v.args : v is GList ? v.items : const <GTerm>[];
    for (final k in kids) {
      final r = cardOf(k);
      if (r != null) return r;
    }
    return null;
  }

  /// What a mini-app's approval question asks (vGLP, Section 5.4, "The compilation": approval(Asking, Words, YesNo?)):
  /// the act and the person asking, from an attempt, attempt(Peer, _, _, Class, _), its class's act, or from a
  /// greeting, hello(Peer, Proposal), the proposal's act; null where the view holds no approval.
  static (String, String)? asked(GTerm v) {
    if (v is GStruct && v.functor == 'approval' && v.args.length == 3) {
      final a = v.args[0];
      if (a is GStruct && a.functor == 'attempt' && a.args.length == 5) {
        final c = a.args[3];
        return (c is GStruct ? c.functor : _key(c), _key(a.args[0]));
      }
      if (a is GStruct && a.functor == 'hello' && a.args.length == 2) {
        final p = a.args[1];
        return (p is GStruct ? p.functor : _key(p), _key(a.args[0]));
      }
    }
    final kids = v is GStruct ? v.args : v is GList ? v.items : const <GTerm>[];
    for (final k in kids) {
      final r = asked(k);
      if (r != null) return r;
    }
    return null;
  }

  /// A value of a fact as os.glp takes it: a program value by its title, the utterance it holds (GSA's program
  /// values), any other value as written.
  static String _value(GTerm t) {
    String? title(GTerm x) {
      if (x is GStruct && x.functor == 'utterance' && x.args.length == 1) {
        final s = x.args.single;
        return s is GString ? s.value : s is GAtom ? s.name : null;
      }
      if (x is GStruct) {
        for (final a in x.args) {
          final r = title(a);
          if (r != null) return r;
        }
      }
      return null;
    }

    return title(t) ?? _key(t);
  }

  /// What App's state says, as os.glp takes it: each fact by its predicate and its values.
  String _appSeen() {
    final atoms = appAtoms;
    if (atoms == null) return 'no_app';
    final facts = [
      for (final a in atoms)
        if (a is GAtom)
          'fact(${_q(a.name)}, [])'
        else if (a is GStruct)
          'fact(${_q(a.functor)}, ${_keys(a.args.map(_value))})'
    ];
    return 'app([${facts.join(', ')}])';
  }

  /// The persons App says the person is in the mini-app [app] with, by their keys (os.glp, together_in/3).
  Set<String> together(String app) {
    final os = _os;
    if (os == null) return const {};
    return {for (final t in GlpProgram.list(os.run('together_in(${_appSeen()}, ${_q(app)}, Ks)', 'Ks'))) GlpProgram.text(t)};
  }

  /// The mini-apps on the phone, each opened once, so that its agent runs.
  void _begin() {
    for (final app in host.apps.keys.toList()) {
      final r = host.apps[app]!;
      if (r.bridge.constructs.isEmpty && _activated.add(app)) host.activate(app);
    }
  }

  /// Home's cards, each with a question open, as os.glp takes them.
  String _cardsSeen() => '[${[
        for (final c in host.ui.bridge.constructs)
          if (c.id != 0 && questionIn(c.view) != null)
            if (cardOf(c.view) case final k?) 'card(${c.id}, ${k.kind}, ${_q(k.app)}, ${_q(k.who)})'
      ].join(', ')}]';

  static GTerm _g(rt.Term t) {
    if (t is rt.StructTerm) return GStruct(t.functor, [for (final a in t.args) _g(a)]);
    if (t is rt.ConstTerm) {
      final v = t.value;
      if (v is int) return GInt(v);
      return GAtom('$v');
    }
    return GAtom('$t');
  }

  /// The compiler's key the certificate of the artefact [file] beside the super-app's program carries.
  String? _compilerKey(String file) {
    try {
      final f = File('${host.program}/$file');
      return Artefact.certifiedFromBytes(f.readAsBytesSync())?.certificate.compilerKey?.hex;
    } catch (_) {
      return null;
    }
  }

  void tick() {
    if (_form == null) return;
    if (!_osTried) {
      _osTried = true;
      final programs = File(host.rootSelfGlpPath).parent.path;
      _os = GlpProgram.load('$programs/gce/app/os.glp', host.rootSelfGlpPath);
      if (_os == null) onAct?.call('ERROR os.glp did not load');
    }
    final os = _os;
    if (os == null) return;
    _installFrom ??= host.agent.firstStart ? DateTime(2000) : DateTime.now().add(const Duration(seconds: 20));
    _begin();
    final obs = 'decide(${_q(me)}, ${_keys(host.apps.keys)}, ${_appSeen()}, ${_flag(_placeOpen)}, ${_cardsSeen()}, Acts)';
    final now = DateTime.now();
    if (obs != _lastObs || now.difference(_lastRun) > const Duration(seconds: 3)) {
      _lastObs = obs;
      _lastRun = now;
      _acts = GlpProgram.list(os.run(obs, 'Acts'));
    }
    for (final t in _acts) {
      final a = _g(t);
      if (a is! GStruct) continue;
      switch (a.functor) {
        case 'install' when now.isBefore(_installFrom!) && host.apps.length < host.carried.all.length:
          break;
        case 'install':
          // Home's two requests (home.vglp, trust and install): the compiler's key the artefact's certificate
          // carries trusted, then the artefact installed under its name (GSG Programs:4).
          final n = _key(a.args[0]), file = _key(a.args[1]);
          if (_installing.contains(n)) break;
          final key = _compilerKey(file);
          if (key == null) {
            onAct?.call('ERROR $file carries no certified compiler key');
            _installing.add(n);
            break;
          }
          if (_trusted.add(key)) _request(GStruct('trust', [GAtom(key)]));
          _installing.add(n);
          _request(GStruct('install', [GAtom(n), GString(file)]));
        case 'place':
          final open = _key(a.args[0]) == 'open';
          if (open != _placeOpen) {
            _placeOpen = open;
            _request(GAtom(open ? 'open_place' : 'close_place'));
          }
        case 'answer':
          final id = (a.args[0] as GInt).value, ans = _key(a.args[1]);
          final c = host.ui.bridge.constructs.where((x) => x.id == id).firstOrNull;
          final q = c == null ? null : questionIn(c.view);
          if (c == null || q == null) break;
          final k = '$id ${formatTerm(c.view)}';
          // An invitation to a mini-app is answered a moment after it is seen, so that the friend's phone has it.
          final seen = _cardSeen.putIfAbsent(k, () => now);
          if (ans == 'invite' && cardOf(c.view)?.app != 'app' && now.difference(seen) < const Duration(seconds: 3)) break;
          if (_answered.add(k)) _answer(c, ans);
      }
    }
  }
}

/// App's atoms of a host, for tests and tools.
class AppHomeAtoms {
  static List<GTerm> of(SuperAppHost host) => AppHome.atomsOfView(host.apps['app']?.bridge.construct(0)?.view) ?? const [];
}
