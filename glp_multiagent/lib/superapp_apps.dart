/// The Grassroots App's screens on a phone: home, as the super-app's program draws it, and each
/// mini-app the person installed, as the mini-app draws it on its own person channel, which the
/// super-app shows under its name (programs/social/graph/core/self.glp, shown_superapp/7,
/// app_screens/1; [SuperAppHost.apps]).  The person moves between them by the row on top, which
/// says where she is; opening a mini-app whose screen is still empty begins it, with her alone
/// (activate).  Installing a mini-app, inviting a friend to one and answering a friend's
/// invitation are home's own requests and cards (home.vglp: trust and install, invite_card/4,
/// respond_invite/4), drawn with the rest of home.
///
/// Since the browser design's Task 10, the row ends in My code: the person's own key as a QR code and as
/// text, for a browser to scan, and on a phone the scanning of a browser's code that makes it her ward
/// (pairing.dart; docs/superpowers/specs/2026-12-11-vouched-browser-design.md, "Pairing (Enter)").  A host
/// may draw it otherwise, as the browser does with its own code and its guardian's ([SuperAppScreens.code]).
/// Since Task 10c (2026-12-18), My code also shows Invite by link: the person's invitation link as a QR code
/// and as text, and the scanning or pasting of one, by which a person befriends a browser, or a browser a
/// person (invitation_code.dart).
library;

import 'package:flutter/foundation.dart' show kIsWeb;
import 'package:flutter/material.dart';
import 'package:path_provider/path_provider.dart';

import 'invitation_code.dart';
import 'pairing.dart';
import 'superapp_host.dart';
import 'ui_runtime/agent_surface.dart';
import 'ui_runtime/home_actions.dart' show HomeActionsScope;
import 'ui_runtime/nicknames.dart';
import 'ui_runtime/qr_code.dart' as face_to_face;

/// The mini-apps the app carries, by the name the person installs them under (home.vglp,
/// install), and the name the person reads.
const Map<String, String> carriedTitles = {'friendship': 'Friendship', 'groups': 'Groups', 'coins': 'Coins'};

/// How a mini-app's screen is drawn: its surface, which a host may wrap, as with a description of
/// its screens; by default the surface as it is.
typedef AppScreenBuilder = Widget Function(String app, String title, Widget surface);

class SuperAppScreens extends StatefulWidget {
  final SuperAppHost host;

  /// Home's screen, as the super-app's program draws it.
  final Widget home;

  /// The mini-app's screen, its surface wrapped.
  final AppScreenBuilder? appScreen;

  /// The screen My code: by default the phone's, its key and the scanning of a browser's code ([PhoneCode]).
  final Widget? code;

  /// Whether a wide window draws the screens as a desktop page: a side list of where the person can go, and
  /// the screen beside it, no wider than [maxContentWidth] (since 2026-12-26, for the browser; Dan: "it should
  /// look like a browser not a phone").  A window narrower than [desktopMinWidth] keeps the phone's row.
  final bool desktop;

  /// The name of My code in the side list and the row.
  final String codeLabel;
  static const double desktopMinWidth = 720;
  static const double maxContentWidth = 1100;
  const SuperAppScreens(
      {super.key,
      required this.host,
      required this.home,
      this.appScreen,
      this.code,
      this.desktop = false,
      this.codeLabel = 'My code'});

  @override
  State<SuperAppScreens> createState() => _SuperAppScreensState();
}

class _SuperAppScreensState extends State<SuperAppScreens> {
  /// Where the person is: null home, else a mini-app's name.
  String? _at;

  /// The mini-apps the person opened here, begun once each.
  final Set<String> _begun = {};

  /// Whether the person is at My code.
  bool _atCode = false;

  /// Whether My code opens its scanner at once: the person tapped Scan a browser's code on home.
  bool _scanNow = false;

  SuperAppHost get host => widget.host;

  @override
  void initState() {
    super.initState();
    // The host's own listener, where it has one, is told first
    // (main_superapp.dart, the proposals of act_proposal.dart).
    final prior = host.onAppsChange;
    host.onAppsChange = () {
      prior?.call();
      if (mounted) setState(() {});
    };
    // Since 2026-12-27: on a phone, the nicknames the person gives are kept in a file of the app's own directory,
    // apart for each person (nicknames.dart); a browser keeps them in its storage (main_web.dart).
    if (!kIsWeb && !nicknames.attached) {
      getApplicationSupportDirectory().then((d) {
        if (!nicknames.attached) nicknames.attach(FileNicknameKeeper('${d.path}/agents/${host.agentId}.nicknames.json'));
      }).catchError((_) {});
    }
  }

  String _title(String app) => carriedTitles[app] ?? app;

  void _open(String app) {
    setState(() {
      _at = app;
      _atCode = false;
    });
    final ui = host.apps[app];
    if (ui != null && ui.bridge.constructs.isEmpty && _begun.add(app)) host.activate(app);
  }

  /// The phone's code: its key, and a browser's code scanned and confirmed, home's request Make this browser
  /// my ward granted for it, as the person would enter the key in its form (pairing.dart, [wardGrant]).
  /// Since Task 10b the cards of the pairing go to and come from the host's network, and the person stays
  /// at My code once the ward is granted, its code then carrying the phone's card for the browser to read.
  /// Was: after the grant, `if (mounted) setState(() => _atCode = false);`, back to Home.
  ///
  /// Since Task 10c (2026-12-18), and under it Invite by link: the invitation link as a QR code and as text,
  /// and a link scanned or pasted (invitation_code.dart; the browser design, "Meeting and befriending",
  /// "Befriending a browser by link or QR code").  Was: the PhoneCode alone in the SingleChildScrollView.
  Widget _phoneCode() => SingleChildScrollView(
        child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
          PhoneCode(
            key: ValueKey('phone_code:$_scanNow'),
            scanAtStart: _scanNow,
            me: host.key,
            // Since 2026-12-25: a browser's pairing code used by home's request pair_link(L) (pairing.dart).
            bridge: host.ui.bridge,
            network: host.network,
            onWard: (w) async {
              final g = wardGrant(host.ui.bridge, w);
              if (g == null) return;
              final (id, path, raw) = g;
              host.ui.bridge.grant(id, path, raw);
            },
          ),
          const Divider(),
          InvitationCode(bridge: host.ui.bridge, scan: face_to_face.scanCode),
        ]),
      );

  void _goHome() => setState(() {
        _at = null;
        _atCode = false;
      });

  void _goCode() => setState(() {
        _atCode = true;
        _scanNow = false;
      });

  /// The screen where the person is: My code, home, or a mini-app.
  Widget _body() {
    final at = _at, ui = at == null ? null : host.apps[at];
    if (_atCode) return widget.code ?? _phoneCode();
    if (at == null || ui == null) {
      // Since 2026-12-24: home's Scan a browser's code opens My code with the scanner on.
      return HomeActionsScope(
          scanBrowser: widget.code != null
              ? null
              : () => setState(() {
                    _atCode = true;
                    _scanNow = true;
                  }),
          child: widget.home);
    }
    if (ui.bridge.constructs.isEmpty) {
      return Center(child: Text('Opening ${_title(at)}…', style: const TextStyle(color: Colors.grey)));
    }
    return (widget.appScreen ?? (a, t, surface) => surface)(at, _title(at), AgentSurface(agentId: host.agentId, runtime: ui));
  }

  static IconData _icon(String? app) => switch (app) {
        null => Icons.home_outlined,
        'friendship' => Icons.people_outline,
        'groups' => Icons.groups_outlined,
        'coins' => Icons.toll_outlined,
        _ => Icons.widgets_outlined,
      };

  /// The desktop page: the side list, and the screen beside it, centred and no wider than a page.
  Widget _desktop(ThemeData theme) {
    final tabs = <(String?, String)>[(null, 'Home'), for (final n in host.apps.keys) (n, _title(n))];
    Widget item(Key key, IconData icon, String label, bool selected, VoidCallback onTap) => Padding(
          padding: const EdgeInsets.symmetric(horizontal: 12, vertical: 2),
          child: ListTile(
            key: key,
            dense: true,
            leading: Icon(icon, size: 20),
            title: Text(label),
            selected: selected,
            selectedTileColor: theme.colorScheme.secondaryContainer,
            selectedColor: theme.colorScheme.onSecondaryContainer,
            shape: RoundedRectangleBorder(borderRadius: BorderRadius.circular(24)),
            onTap: onTap,
          ),
        );
    return Row(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
      SizedBox(
        width: 232,
        child: Material(
          key: const ValueKey('superapp:where'),
          color: theme.colorScheme.surfaceContainerLow,
          child: ListView(padding: const EdgeInsets.symmetric(vertical: 12), children: [
            for (final (a, label) in tabs)
              item(ValueKey('superapp:tab:${a ?? 'home'}'), _icon(a), label, !_atCode && _at == a,
                  () => a == null ? _goHome() : _open(a)),
            const Padding(padding: EdgeInsets.symmetric(horizontal: 24, vertical: 8), child: Divider(height: 1)),
            item(const ValueKey('superapp:tab:code'), Icons.qr_code_2, widget.codeLabel, _atCode, _goCode),
          ]),
        ),
      ),
      const VerticalDivider(width: 1),
      Expanded(
        child: Align(
          alignment: Alignment.topCenter,
          child: ConstrainedBox(
            constraints: const BoxConstraints(maxWidth: SuperAppScreens.maxContentWidth),
            child: Padding(padding: const EdgeInsets.fromLTRB(24, 16, 24, 0), child: _body()),
          ),
        ),
      ),
    ]);
  }

  @override
  Widget build(BuildContext context) =>
      // Since 2026-12-27: a nickname given or changed is shown at once wherever the person is named (nicknames.dart).
      ListenableBuilder(listenable: nicknames, builder: (context, _) => _build(context));

  Widget _build(BuildContext context) {
    final theme = Theme.of(context);
    if (widget.desktop) {
      return LayoutBuilder(
          builder: (context, c) =>
              c.maxWidth >= SuperAppScreens.desktopMinWidth ? _desktop(theme) : _phone(theme));
    }
    return _phone(theme);
  }

  /// The phone's page: the row of where the person can go on top, and the screen under it.
  Widget _phone(ThemeData theme) {
    final tabs = <(String?, String)>[(null, 'Home'), for (final n in host.apps.keys) (n, _title(n))];
    return Column(children: [
      Material(
        color: theme.colorScheme.surface,
        child: SingleChildScrollView(
          key: const ValueKey('superapp:where'),
          scrollDirection: Axis.horizontal,
          padding: const EdgeInsets.fromLTRB(8, 4, 8, 4),
          child: Row(children: [
            for (final (a, label) in tabs)
              Padding(
                padding: const EdgeInsets.only(right: 6),
                child: ChoiceChip(
                  key: ValueKey('superapp:tab:${a ?? 'home'}'),
                  label: Text(label),
                  selected: !_atCode && _at == a,
                  onSelected: (_) => a == null ? _goHome() : _open(a),
                ),
              ),
            ChoiceChip(
              key: const ValueKey('superapp:tab:code'),
              label: Text(widget.codeLabel),
              selected: _atCode,
              onSelected: (_) => _goCode(),
            ),
          ]),
        ),
      ),
      const Divider(height: 1),
      Expanded(child: _body()),
    ]);
  }
}
