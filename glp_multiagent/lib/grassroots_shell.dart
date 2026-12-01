/// The Grassroots App on a device, laid out as a phone: home is App (programs/gce/ui/App.ui), its start screen the
/// person's apps as icons, with People, the Store and Settings beside them; a tap on an app's icon starts it, full
/// screen, and Back on its start screen comes home; holding the icon, or sharing from the app's header, opens App's
/// sheet about it (invite a friend, send to a friend, remove).  The super-app's own screen, home.vglp's, is the
/// device's System program, on home beside the rest.  Every screen is drawn by the general renderer from the
/// program and its UI structure and style (described.dart); the device only says where the person is.
library;

import 'package:flutter/material.dart';

import 'app_home.dart';
import 'superapp_described.dart';
import 'superapp_host.dart';
import 'ui_runtime/agent_surface.dart';
import 'ui_runtime/described.dart';
import 'ui_runtime/look.dart';
import 'ui_runtime/routing.dart';
import 'ui_runtime/term.dart';

class GrassrootsShell extends StatefulWidget {
  final SuperAppHost host;

  /// The descriptions of the apps the device carries, App's among them.
  final CarriedDescriptions described;

  /// The super-app's own screen, home.vglp's: the System program.
  final Widget system;

  /// The contracts' looks (their Look lines): each app's icon its contract's symbol, in its family's colour.
  final Looks? looks;

  /// Makes contact with a person added by their code, where the device has a way of its own to reach them; null where
  /// it has none, and the act is proposed at once.
  final Future<bool> Function(String key)? reach;

  /// The person's routing rules, one set for every app she opens (ui_runtime/routing.dart).
  final RoutingRules? rules;

  /// Whether App is installed as home at the first start (app_home.dart); if not, home is the System program
  /// until it is.
  final bool appHome;

  const GrassrootsShell(
      {super.key, required this.host, required this.described, required this.system, this.appHome = false, this.looks, this.reach, this.rules});

  @override
  State<GrassrootsShell> createState() => GrassrootsShellState();
}

class GrassrootsShellState extends State<GrassrootsShell> {
  /// Where the person is: null home, [systemName] the System program, else the name of an app she started.
  String? _at;

  /// The device's System program, by the name the shell keeps it under.
  static const systemName = '#system';

  /// The apps begun here, each once.
  final Set<String> _begun = {};

  /// App's sheet about a program, asked for from outside App: home opens it ([DescribedHost.focus]).
  final ValueNotifier<GTerm?> _focus = ValueNotifier(null);

  SuperAppHost get host => widget.host;

  /// Where the person is now: null home, '#system', or an app's name.
  String? get at => _at;

  @override
  void initState() {
    super.initState();
    host.onAppsChange = () {
      if (mounted) setState(() {});
    };
  }

  @override
  void dispose() {
    _focus.dispose();
    super.dispose();
  }

  /// Opens the app installed under [app]; one whose screen is still empty is begun, with the person alone.
  void open(String app) {
    setState(() => _at = app);
    final ui = host.apps[app];
    if (ui != null && ui.bridge.constructs.isEmpty && _begun.add(app)) host.activate(app);
  }

  void home() => setState(() => _at = null);

  /// Opens the device's System program, the super-app's own screen.
  void system() => setState(() => _at = systemName);

  /// The installed app a program value of App's names: by its title (os.glp, carries/1).
  String? _appOf(GTerm program) {
    final t = _title(program);
    return t == null ? null : host.carried.nameOf(t);
  }

  static String? _title(GTerm t) {
    if (t is GStruct) {
      if (t.functor == 'utterance' && t.args.length == 1) {
        final x = t.args.single;
        return x is GString ? x.value : x is GAtom ? x.name : null;
      }
      for (final a in t.args) {
        final r = _title(a);
        if (r != null) return r;
      }
    }
    return null;
  }

  Future<bool> _reach(GTerm person) async {
    final r = widget.reach;
    if (person is! GAtom || r == null) return true;
    return r(person.name);
  }

  /// An app's look, from its contract's Look line, by the app's title; null where its contract has none.
  ({String icon, Color tone})? _lookOf(GTerm program) {
    final t = _title(program), looks = widget.looks;
    if (t == null || looks == null) return null;
    final l = looks.of(t);
    return l.icon == Looks.otherIcon ? null : (icon: l.icon, tone: l.colours.to);
  }

  /// How many questions wait for the person in an app: its constructs asking, but its request menu.
  int _waiting(String app) {
    final r = host.apps[app];
    if (r == null) return 0;
    var n = 0;
    for (final c in r.bridge.constructs) {
      if (c.id == 0 || formatTerm(c.widget).contains('social_menu')) continue;
      if (AppHome.questionIn(c.view) != null) n++;
    }
    return n;
  }

  /// The program value App names the app [app] by: the installed fact's, found again from its title.
  void _share(String app) {
    final title = host.carried.titleOf(app);
    setState(() => _at = null);
    _focus.value = GStruct('utterance', [GString(title)]);
  }

  @override
  Widget build(BuildContext context) {
    final at = _at;
    Widget page;
    if (at == systemName) {
      page = Column(children: [
        Material(
          color: Colors.white,
          child: SafeArea(
            bottom: false,
            child: Container(
              constraints: const BoxConstraints(minHeight: 60),
              decoration: BoxDecoration(border: Border(bottom: BorderSide(color: Colors.grey.shade200))),
              child: Row(children: [
                IconButton(
                    key: const ValueKey('shell:home'),
                    tooltip: 'Home',
                    icon: const Icon(Icons.arrow_back_ios_new, size: 18),
                    onPressed: home),
                const SizedBox(width: 6),
                Expanded(child: Text('System', style: Theme.of(context).textTheme.titleLarge?.copyWith(fontWeight: FontWeight.w700))),
              ]),
            ),
          ),
        ),
        Expanded(child: widget.system),
      ]);
    } else if (at != null && host.apps[at] != null) {
      final ui = host.apps[at]!;
      final title = host.carried.titleOf(at);
      page = ui.bridge.constructs.isEmpty
          ? Center(child: Text('Opening $title…', style: const TextStyle(color: Colors.grey)))
          : widget.described.wrap(at, AgentSurface(agentId: host.agentId, runtime: ui),
              where: [title],
              rules: widget.rules,
              host: DescribedHost(reach: _reach, exit: home, share: at == 'app' ? null : () => _share(at)));
    } else {
      // Home: App's start screen, its icons starting the apps; the System program among them.
      final app = host.apps['app'];
      if (app == null && !widget.appHome) {
        // A device whose home is not App: home is the System program.
        page = widget.system;
      } else if (app == null || app.bridge.constructs.isEmpty) {
        if (app != null && _begun.add('app')) WidgetsBinding.instance.addPostFrameCallback((_) => host.activate('app'));
        page = const Center(child: Text('Getting your phone ready…', style: TextStyle(color: Colors.grey)));
      } else {
        page = widget.described.wrap(
            'app',
            AgentSurface(agentId: host.agentId, runtime: app),
            rules: widget.rules,
            host: DescribedHost(reach: _reach, home: true,
              start: (p) {
                final a = _appOf(p);
                if (a != null && host.apps[a] != null) open(a);
              },
              waiting: (p) {
                final a = _appOf(p);
                return a == null ? 0 : _waiting(a);
              },
              focus: _focus,
              lookOf: _lookOf,
              programs: [(label: 'System', icon: Icons.memory_rounded, start: () => setState(() => _at = systemName))],
            ));
      }
    }
    // Back on the device: from an app or the System program, home.
    return PopScope(
      canPop: at == null,
      onPopInvokedWithResult: (didPop, _) {
        if (!didPop) home();
      },
      child: KeyedSubtree(key: ValueKey('shell:${at ?? 'home'}'), child: page),
    );
  }
}
