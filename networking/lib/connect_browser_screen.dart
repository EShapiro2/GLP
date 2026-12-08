/// The phone's half of connecting a browser by connection codes
/// (lib/connect_codes.dart): scan the browser's key and rendezvous server,
/// show this phone's card, scan the browser's card.  The browser is then a
/// known peer of this phone, connected over WebRTC, and its chat is the demo
/// application's like any other peer's.
library;

import 'package:flutter/material.dart';
import 'package:flutter/services.dart';
import 'package:grassroots_networking/grassroots_networking.dart';

import 'connect_codes.dart';

class ConnectBrowserScreen extends StatefulWidget {
  final GrassrootsNetwork layer;
  final Uint8List myKey;

  const ConnectBrowserScreen(
      {super.key, required this.layer, required this.myKey});

  @override
  State<ConnectBrowserScreen> createState() => _ConnectBrowserScreenState();
}

class _ConnectBrowserScreenState extends State<ConnectBrowserScreen> {
  /// The browser's key, once its first code is read.
  String? _browser;

  /// This phone's code, its key and card, once the card is made.
  String? _shown;
  bool _done = false;
  String? _status;

  static String _hex(Uint8List b) =>
      b.map((x) => x.toRadixString(16).padLeft(2, '0')).join();

  static Uint8List _bytes(String hex) => Uint8List.fromList([
        for (var i = 0; i < hex.length; i += 2)
          int.parse(hex.substring(i, i + 2), radix: 16)
      ]);

  Future<String?> _read(bool scan) =>
      scan ? scanCode(context) : pasteCode(context);

  /// Step 2: the browser's key and server; this phone's card toward it.
  Future<void> _useBrowserKey(String text) async {
    final code = ConnectCode.decode(text);
    final wan = widget.layer.wan;
    if (code == null || code.card != null) {
      setState(() => _status = 'That is not a browser\'s first code.');
      return;
    }
    if (wan == null) {
      setState(() => _status = 'This phone does not run the WAN.');
      return;
    }
    setState(() => _status = 'Making this phone\'s card…');
    try {
      final server = code.rendezvousServer;
      if (server != null) wan.putRendezvousServer(_bytes(server.$1), server.$2);
      widget.layer.putKnownPeer(_bytes(code.key));
      final card = await wan.webRtcCard(_bytes(code.key));
      setState(() {
        _browser = code.key;
        _shown = ConnectCode(key: _hex(widget.myKey), card: card).encode();
        _status = null;
      });
    } catch (e) {
      setState(() => _status = 'Could not make the card: $e');
    }
  }

  /// Step 4: the browser's card completes the connection.
  Future<void> _useBrowserCard(String text) async {
    final code = ConnectCode.decode(text);
    final card = code?.card;
    final wan = widget.layer.wan;
    if (code == null || card == null || code.key != _browser || wan == null) {
      setState(() => _status = 'That is not this browser\'s second code.');
      return;
    }
    try {
      await wan.punchWebRtc(_bytes(code.key), card);
      setState(() {
        _done = true;
        _status = 'Connecting.  The browser appears among the chats once '
            'it sends a message.';
      });
    } catch (e) {
      setState(() => _status = 'Could not connect: $e');
    }
  }

  Widget _readButtons(Future<void> Function(String) use) => Wrap(
        spacing: 8,
        children: [
          OutlinedButton(
              onPressed: () async {
                final t = await _read(true);
                if (t != null) await use(t);
              },
              child: const Text('Scan')),
          OutlinedButton(
              onPressed: () async {
                final t = await _read(false);
                if (t != null) await use(t);
              },
              child: const Text('Paste')),
        ],
      );

  @override
  Widget build(BuildContext context) {
    final shown = _shown;
    final title = Theme.of(context).textTheme.titleMedium;
    return Scaffold(
      appBar: AppBar(title: const Text('Connect a browser')),
      body: ListView(padding: const EdgeInsets.all(16), children: [
        Text('1. The browser\'s first code', style: title),
        const Text('Open the demo in the browser and scan or paste the code '
            'it shows.'),
        _readButtons(_useBrowserKey),
        if (shown != null) ...[
          const Divider(),
          Text('2. Show this code to the browser', style: title),
          const SizedBox(height: 8),
          Center(child: QrView(shown)),
          Row(children: [
            Expanded(
                child: SelectableText(shown,
                    // The code whole, for a screen reader and for automation.
                    semanticsLabel: shown,
                    maxLines: 2,
                    style: const TextStyle(fontSize: 11))),
            IconButton(
                tooltip: 'Copy the code',
                icon: const Icon(Icons.copy),
                onPressed: () =>
                    Clipboard.setData(ClipboardData(text: shown))),
          ]),
          const Divider(),
          Text('3. The browser\'s second code', style: title),
          _readButtons(_useBrowserCard),
        ],
        if (_status != null) ...[
          const SizedBox(height: 12),
          Text(_status!,
              style: TextStyle(color: _done ? Colors.green : null)),
        ],
      ]),
    );
  }
}
