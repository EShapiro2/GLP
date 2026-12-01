/// The person's routing rules and the script that follows them (the paper The Grassroots UI Layer, Section "The UI
/// Layer"): a question may be answered by a script, a fixed rule the person chooses.  The layer offers a rule once,
/// on home, after she takes the act herself:
///
/// - an act of hers whose only place is herself, which every other act of the contract needs (as establishing her
///   identity): in each app she opens, the script takes it for her;
/// - an act she takes jointly with another person, whose fact other acts of the contract need (as becoming
///   friends): in each app she opens, the script takes it, or the first step of the way to it, with each person she
///   took it with on home, and answers yes to their questions there about it or a step on its way.
///
/// Nothing is taken for her unless she said yes.  The rules are hers, kept on the device; the script reads each app
/// as its UI structure describes it, and names no contract.
library;

import 'dart:convert';

import 'package:flutter/foundation.dart';
import 'package:glp_runtime/vglp/canonical.dart' show DeclaredAct;

import '../app_home.dart';
import 'bridge.dart' show questionAt;
import 'described.dart';
import 'named_widgets.dart';
import 'runtime.dart';
import 'term.dart';

/// The person's routing rules, by schema: yes or no, asked once each; [joint] the schemas whose rule is joint.
class RoutingRules extends ValueNotifier<Map<String, bool>> {
  final Set<String> joint;
  RoutingRules([Map<String, bool>? chosen, Set<String>? joint])
      : joint = joint ?? {},
        super(chosen ?? {});

  /// Her answer to the rule of [schema]: [yes], and [isJoint] whether it is a joint one.
  void choose(String schema, bool yes, {bool isJoint = false}) {
    if (yes && isJoint) joint.add(schema);
    value = {...value, schema: yes};
  }

  /// The schemas whose rule she said yes to, of one place or joint.
  Iterable<String> get own => [for (final e in value.entries) if (e.value && !joint.contains(e.key)) e.key];
  Iterable<String> get joined => [for (final e in value.entries) if (e.value && joint.contains(e.key)) e.key];

  /// The rules as written by [toJson]; none where [json] does not read.
  static RoutingRules fromJson(String? json) {
    try {
      final j = jsonDecode(json!) as Map<String, dynamic>;
      return RoutingRules({for (final e in (j['chosen'] as Map<String, dynamic>).entries) e.key: e.value as bool},
          {for (final s in j['joint'] as List) s as String});
    } catch (_) {
      return RoutingRules();
    }
  }

  String toJson() => jsonEncode({'chosen': value, 'joint': joint.toList()});

  /// Kept by [write] whenever she answers: the device's own storage (a file on a phone, the browser's on the web).
  RoutingRules keptBy(void Function(String json) write) {
    addListener(() {
      try {
        write(toJson());
      } catch (_) {}
    });
    return this;
  }
}

/// The script of the person's rules, run over the apps she has: each app read as its UI structure describes it.
class RoutingScript {
  final RoutingRules rules;

  /// Told whenever the script acted, for a log, and for the person ("done for you, as you asked").
  void Function(String app, String what)? onAct;
  RoutingScript(this.rules);

  /// An act asked once, and again after a while where its effect has not come.
  final Map<String, DateTime> _asked = {};
  final Set<String> _answered = {};

  bool _once(String k, {Duration again = const Duration(seconds: 15)}) {
    final at = _asked[k], now = DateTime.now();
    if (at != null && now.difference(at) < again) return false;
    _asked[k] = now;
    return true;
  }

  /// Follows the rules in every app of [apps] that [described] describes, [home] the name of the device's home.
  void runAll(Map<String, UiRuntime> apps, Map<String, UiDescription> described,
      {String home = 'app', Set<String> Function(String app)? together}) {
    final homeUi = described[home], homeR = apps[home];
    final h = homeUi == null || homeR == null ? null : coreOf(homeUi, homeR);
    for (final e in apps.entries) {
      final ui = described[e.key];
      if (ui == null || e.value.bridge.constructs.isEmpty) continue;
      run(e.key, e.value, ui, e.key == home ? null : h, together: together?.call(e.key));
    }
  }

  /// An app's screens as the renderer reads them: its description over its last view and its request question.
  static DescribedCore? coreOf(UiDescription ui, UiRuntime r) {
    final (_, state) = SocialState.read(r.bridge.construct(0)?.view);
    if (state == null) return null;
    final m = AppHome.menuOf(r);
    final ask = m == null
        ? null
        : SocialAsk(state.me, questionAt(m.view), RequestOffers.of(m.widget), (path, raw) => r.bridge.grant(m.id, path, raw));
    return DescribedCore(ui, state, ask);
  }

  /// A person's key as written, quoted or not.
  static String keyOf(GTerm t) => formatTerm(t).replaceAll("'", '').replaceAll('"', '');

  /// The persons the person took the joint act [schema] with on home: those its facts there name beside her.
  static List<GTerm> partners(DescribedCore home, String schema) {
    final adds = home.ui.effects[schema]?.adds ?? const <String>[];
    final out = <GTerm>[];
    for (final a in home.s.atoms) {
      if (!adds.contains(home.pred(a))) continue;
      final xs = [for (final x in home.args(a)) if (keyOf(x) != keyOf(home.s.me)) x];
      if (xs.length == 1 && !out.any((y) => keyOf(y) == keyOf(xs.single))) out.add(xs.single);
    }
    return out;
  }

  /// The acts on the way to [schema]: itself, and those that add a fact it requires.
  static Set<String> wayOf(DescribedCore c, String schema) {
    final out = {schema};
    for (final a in c.declared) {
      if (a.schema != schema) continue;
      for (final p in a.pre) {
        if (p.kind != 'req') continue;
        for (final x in c.ui.addedBy[p.pred] ?? const <UiAdder>[]) {
          out.add(x.schema);
        }
      }
    }
    return out;
  }

  /// Follows the rules in the app [app], drawn as [ui], with [home] the device's home read the same way.
  /// [together]: the persons the device says she is in this app with; the joint rule acts only with them, an act
  /// put to one not in it waiting for them.
  void run(String app, UiRuntime r, UiDescription ui, DescribedCore? home, {Set<String>? together}) {
    final c = coreOf(ui, r), ask = c?.ask;
    if (c == null || ask == null) return;
    // Her own acts: taken where offered now.
    for (final schema in rules.own) {
      for (final a in c.declared) {
        if (a.schema != schema || a.roles.length > 1 || ActInfo(a).ways(c.s.atoms, c.s.me).isEmpty) continue;
        final req = c.request(a, const {});
        if (req != null && ask.at != null && _once('$app ${formatTerm(req)}')) {
          ask.propose(req);
          onAct?.call(app, schema);
        }
      }
    }
    if (home == null) return;
    for (final schema in rules.joined) {
      final with_ = partners(home, schema), way = wayOf(c, schema);
      if (with_.isEmpty) continue;
      // Their questions about it, or about a step on its way: yes.
      final asking = <String>{};
      for (final q in r.bridge.constructs) {
        if (q.id == 0 || formatTerm(q.widget).contains('social_menu')) continue;
        final path = AppHome.questionIn(q.view), what = AppHome.asked(q.view);
        if (path == null || what == null) continue;
        final (kind, who) = what;
        if (!way.contains(kind) || !with_.any((p) => keyOf(p) == who.replaceAll("'", ''))) continue;
        asking.add(who.replaceAll("'", ''));
        if (_answered.add('$app ${q.id} ${formatTerm(q.view)}')) {
          r.bridge.grant(q.id, path, const GAtom('yes'));
          onAct?.call(app, 'yes to $who');
        }
      }
      // With each of them, the act, or the first step of the way to it; none where its fact holds with them here.
      final adds = ui.effects[schema]?.adds ?? const <String>[];
      bool done(GTerm p) => c.s.atoms.any((a) => adds.contains(c.pred(a)) && c.args(a).any((x) => keyOf(x) == keyOf(p)));
      for (final p in with_) {
        // Only with one who is in this app with her (invited, or joined).
        if (together != null && !together.contains(keyOf(p))) continue;
        if (asking.contains(keyOf(p)) || ask.at == null || done(p)) continue;
        final req = _jointRequest(c, schema, p);
        if (req != null && _once('$app ${formatTerm(req)}')) {
          ask.propose(req);
          onAct?.call(app, formatTerm(req));
        }
      }
    }
  }

  /// The request of the joint act [schema] with [p], or of the first step of the way to it; null where neither is
  /// offered now.
  static GTerm? _jointRequest(DescribedCore c, String schema, GTerm p) {
    // The act with her and p, where her state allows it now: a way of it binding p, or leaving p's place open.
    GTerm? with1(DeclaredAct a) {
      final other = [for (final x in a.roles) if (x != a.proposer) x];
      if (other.length != 1) return null;
      final o = other.single;
      final ok = ActInfo(a).ways(c.s.atoms, c.s.me).any((w) => w[o] == null || keyOf(w[o]!) == keyOf(p));
      return ok ? c.request(a, {o: p}) : null;
    }

    for (final a in c.declared) {
      if (a.schema != schema) continue;
      final r = with1(a);
      if (r != null) return r;
    }
    // The way: an act of hers with the same person that brings what is missing.
    for (final a in c.declared) {
      if (a.schema == schema || !wayOf(c, schema).contains(a.schema)) continue;
      final r = with1(a);
      if (r != null) return r;
    }
    return null;
  }
}
