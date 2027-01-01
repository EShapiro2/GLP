/// The Browser of a Sphere App, an app of its own (browser/README.md): a press
/// on a site that the program allows, `web_pages(Sites)`, opens its first page
/// there.  The App's half in Kotlin answers the Browser for each further page
/// by the same sites, and closes it when a site is gone.
///
/// The Browser ends with what the person pressed: the way back, the sign for
/// help, which leads to the button that the sphere's file names on its line
/// `Help`, or a request for a page that is not allowed, which fills in the
/// button of its line `Ask`.  Each is the person's own act, by a press here.
library;

import 'dart:async';

import 'package:flutter/services.dart';
import 'package:flutter/widgets.dart';

import 'sphere_host.dart';
import 'sphere_screen.dart';

class SphereBrowser {
  static const channel = MethodChannel('grassroots/browser');
  final SphereView _view;
  final SphereFile _own;
  SphereFile get _file => _view.told(_own);
  final BuildContext? Function() _context;
  SphereBrowser(this._view, this._own, this._context);

  /// Joins the Browser to the view, where the phone has it, and gives whether
  /// it does.
  Future<bool> start() async {
    try {
      if (await channel.invokeMethod<bool>('installed') != true) return false;
    } on MissingPluginException {
      return false;
    }
    channel.setMethodCallHandler((call) async {
      if (call.method != 'ended') return;
      final how = call.arguments as Map;
      if (how['how'] == 'help') unawaited(_press(_file.help));
      if (how['how'] == 'request') {
        unawaited(_press(_file.ask, how['site'] as String?));
      }
    });
    _view.onPages = (sites) => channel.invokeMethod<void>('sites', sites);
    await channel.invokeMethod<void>('sites', _view.pages);
    _view.openPage = _open;
    _view.pagesReady();
    return true;
  }

  List<SphereButton> _ways(String? title) => [
        for (final b in _view.screen?.buttons ?? const <SphereButton>[])
          if (b.entry == title) b
      ];

  Future<void> _open(String site) => channel.invokeMethod<bool>('open', {
        'address': 'https://$site/',
        'name': _file.name,
        'help': _ways(_file.help).isEmpty ? null : '🆘',
        'ask': _ways(_file.ask).isEmpty ? null : _file.ask,
        'strict': true,
      });

  Future<void> _press(String? title, [String? text]) async {
    final ways = _ways(title), context = _context();
    if (ways.isEmpty || context == null || !context.mounted) return;
    await pressOne(context, _view, ways, text: text);
  }
}
