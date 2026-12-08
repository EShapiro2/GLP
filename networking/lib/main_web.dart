/// The demo application in a browser, on the browser profile (GNA,
/// Implementation Notes): a chat with the peers it connects to by connection
/// codes (lib/connect_codes.dart), over WebRTC through its rendezvous server.
///
/// The rendezvous server is the one `rendezvous.json` beside the page names,
/// `{"key": <hex>, "address": "<ip>:<port>"}`, which the deployment writes.
/// The key is kept in the browser's storage, so a reload is the same peer.
///
/// Its messages are the demo application's (lib/app_payload.dart): a text is
/// the block payload `[0x01]` and a TextSayBlock, so the phone's chat shows
/// it; a read receipt from the phone is acknowledged and not shown.
///
/// Build: from networking/, `bash tool/fetch_sodium_js.sh`, then
/// `flutter build web --wasm --base-href /gna/ -t lib/main_web.dart`.
library;

import 'dart:async';
import 'dart:convert';
import 'dart:math';

import 'package:cryptography/cryptography.dart';
import 'package:flutter/material.dart';
import 'package:flutter/services.dart';
import 'package:grassroots_networking_core/browser.dart';
import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:http/http.dart' as http;
import 'package:shared_preferences/shared_preferences.dart';
import 'package:sodium_libs/sodium_libs_sumo.dart';

import 'connect_codes.dart';

void main() => runApp(const MaterialApp(
      title: 'GNA demo',
      debugShowCheckedModeBanner: false,
      home: WebDemo(),
    ));

String _hex(Uint8List b) =>
    b.map((x) => x.toRadixString(16).padLeft(2, '0')).join();

Uint8List _bytes(String hex) => Uint8List.fromList([
      for (var i = 0; i < hex.length; i += 2)
        int.parse(hex.substring(i, i + 2), radix: 16)
    ]);

/// A line of the chat with one peer.
class _Line {
  final bool mine;
  final String text;
  const _Line(this.mine, this.text);
}

class WebDemo extends StatefulWidget {
  const WebDemo({super.key});

  @override
  State<WebDemo> createState() => _WebDemoState();
}

class _WebDemoState extends State<WebDemo> {
  BrowserGrassrootsNetwork? _layer;
  String? _me;
  String? _server; // `<key hex>@<ip:port>`
  String? _error;
  bool _serverUp = false;

  /// The code to show: the key and server first, then the card.
  String? _shown;

  /// The peers connected, by key, with the underlay of their session.
  final Map<String, Underlay> _connected = {};
  final Map<String, List<_Line>> _chats = {};
  String? _selected;
  final TextEditingController _text = TextEditingController();

  @override
  void initState() {
    super.initState();
    unawaited(_start().catchError((Object e) {
      if (mounted) setState(() => _error = '$e');
    }));
  }

  Future<void> _start() async {
    final config = await http.get(Uri.base.resolve('rendezvous.json'));
    final rv = jsonDecode(config.body) as Map<String, dynamic>;
    final rvKey = rv['key'] as String;
    final rvAddress = rv['address'] as String;

    final prefs = await SharedPreferences.getInstance();
    var seedHex = prefs.getString('gna_demo_seed');
    if (seedHex == null) {
      final random = Random.secure();
      seedHex = _hex(
          Uint8List.fromList(List.generate(32, (_) => random.nextInt(256))));
      await prefs.setString('gna_demo_seed', seedHex);
    }
    final identity = await GrassrootsIdentity.create(
        keyPair: await Ed25519().newKeyPairFromSeed(_bytes(seedHex)));
    final layer = BrowserGrassrootsNetwork(
      identity: identity,
      sodium: await SodiumSumoInit.init(),
      outboundQueueStore: MemoryOutboundQueueStore(),
    );
    layer.onPeerConnected = (pk, underlay, _) {
      final k = _hex(pk);
      if (!mounted) return;
      setState(() {
        if (k == rvKey) {
          _serverUp = true;
        } else {
          _connected[k] = underlay;
          _selected ??= k;
        }
      });
    };
    layer.onPeerDisconnected = (pk, _) {
      final k = _hex(pk);
      if (!mounted) return;
      setState(() {
        if (k == rvKey) {
          _serverUp = false;
        } else {
          _connected.remove(k);
        }
      });
    };
    layer.onMessageReceived =
        (sender, payload, messageId, senderMessageId, underlay) {
      final text = _textOf(payload);
      if (text != null && mounted) {
        setState(() => _chats
            .putIfAbsent(_hex(sender), () => [])
            .add(_Line(false, text)));
      }
      unawaited(layer.acknowledge(messageId));
    };
    layer.wan.putRendezvousServer(_bytes(rvKey), rvAddress);
    await layer.start();
    final me = _hex(identity.publicKey);
    setState(() {
      _layer = layer;
      _me = me;
      _server = '$rvKey@$rvAddress';
      _shown = ConnectCode(key: me, rendezvous: _server).encode();
    });
  }

  /// The text of a text block payload, or null for any other payload.
  static String? _textOf(Uint8List payload) {
    if (payload.isEmpty || payload[0] != 0x01) return null;
    final block = Block.tryDeserialize(payload.sublist(1));
    return block is TextSayBlock ? block.content : null;
  }

  /// Step 3: the phone's key and card, from which this side makes its own
  /// card and completes the connection.
  Future<void> _usePhoneCode(String text) async {
    final layer = _layer;
    final me = _me;
    if (layer == null || me == null) return;
    final code = ConnectCode.decode(text);
    final card = code?.card;
    if (code == null || card == null) {
      _say('That is not a phone\'s code: it carries no card.');
      return;
    }
    try {
      layer.putKnownPeer(_bytes(code.key));
      final mine = await layer.wan.webRtcCard(_bytes(code.key));
      await layer.wan.punchWebRtc(_bytes(code.key), card);
      setState(() {
        _shown = ConnectCode(key: me, card: mine).encode();
        _selected ??= code.key;
      });
    } catch (e) {
      _say('Could not use the code: $e');
    }
  }

  Future<void> _send() async {
    final layer = _layer;
    final to = _selected;
    final text = _text.text.trim();
    if (layer == null || to == null || text.isEmpty) return;
    final payload = Uint8List.fromList(
        [0x01, ...TextSayBlock(content: text).serialize()]);
    await layer.send(_bytes(to), payload);
    setState(() {
      _chats.putIfAbsent(to, () => []).add(_Line(true, text));
      _text.clear();
    });
  }

  void _say(String message) => ScaffoldMessenger.of(context)
      .showSnackBar(SnackBar(content: Text(message)));

  @override
  Widget build(BuildContext context) {
    final error = _error;
    if (error != null) {
      return Scaffold(body: Center(child: Text('Could not start: $error')));
    }
    final me = _me;
    if (me == null) {
      return const Scaffold(body: Center(child: CircularProgressIndicator()));
    }
    final shown = _shown!;
    final selected = _selected;
    return Scaffold(
      appBar: AppBar(title: const Text('GNA demo, in a browser')),
      body: ListView(padding: const EdgeInsets.all(16), children: [
        Text('Me: ${me.substring(0, 16)}…'),
        Text(_serverUp
            ? 'Rendezvous server: connected'
            : 'Rendezvous server: connecting…'),
        const Divider(),
        Text(
            ConnectCode.decode(shown)?.card == null
                ? '1. Show this code to the phone (Connect a browser)'
                : '3. Show this code to the phone, to finish',
            style: Theme.of(context).textTheme.titleMedium),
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
        const SizedBox(height: 8),
        Text('2. The phone\'s code', style: Theme.of(context).textTheme.titleMedium),
        Wrap(spacing: 8, children: [
          OutlinedButton(
              onPressed: () async {
                final t = await scanCode(context);
                if (t != null) await _usePhoneCode(t);
              },
              child: const Text('Scan the phone\'s code')),
          OutlinedButton(
              onPressed: () async {
                final t = await pasteCode(context);
                if (t != null) await _usePhoneCode(t);
              },
              child: const Text('Paste the phone\'s code')),
        ]),
        const Divider(),
        Text('Peers', style: Theme.of(context).textTheme.titleMedium),
        if (_connected.isEmpty) const Text('None connected yet.'),
        for (final e in _connected.entries)
          ListTile(
            selected: e.key == selected,
            onTap: () => setState(() => _selected = e.key),
            leading: Icon(e.key == selected
                ? Icons.radio_button_checked
                : Icons.radio_button_unchecked),
            title: Text('${e.key.substring(0, 16)}…'),
            subtitle: Text('connected over the ${e.value.name.toUpperCase()}'),
          ),
        if (selected != null) ...[
          const Divider(),
          Text('Chat with ${selected.substring(0, 16)}…',
              style: Theme.of(context).textTheme.titleMedium),
          for (final line in _chats[selected] ?? const <_Line>[])
            Align(
              alignment:
                  line.mine ? Alignment.centerRight : Alignment.centerLeft,
              child: Padding(
                padding: const EdgeInsets.symmetric(vertical: 2),
                child: Text(line.mine ? 'me: ${line.text}' : line.text),
              ),
            ),
          Row(children: [
            Expanded(
                child: TextField(
                    controller: _text,
                    decoration: const InputDecoration(hintText: 'Message'),
                    onSubmitted: (_) => _send())),
            IconButton(
                tooltip: 'Send',
                icon: const Icon(Icons.send),
                onPressed: _send),
          ]),
        ],
      ]),
    );
  }
}
