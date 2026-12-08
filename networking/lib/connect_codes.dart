/// The demo application's connection codes: what one side shows the other so
/// that the two swap their WebRTC cards by hand, where GLP would swap them
/// through a rendezvous agent (GNA, Implementation Notes, the browser
/// profile).  A code is shown as a QR code and as text, and passes by any
/// channel, so the two may be on any two networks.
///
/// The exchange, a browser B and a smartphone P:
///   1. B shows its key and its rendezvous server, [ConnectCode.key] and
///      [ConnectCode.rendezvous].
///   2. P declares that server and B a known peer, calls `webRtcCard(B)`
///      and shows its key and its card, [ConnectCode.card].
///   3. B declares P a known peer, calls `webRtcCard(P)` and
///      `punchWebRtc(P, card)`, and shows its key and its own card.
///   4. P calls `punchWebRtc(B, card)` from it.
library;

import 'dart:convert';

import 'package:flutter/material.dart';
import 'package:mobile_scanner/mobile_scanner.dart';
import 'package:qr/qr.dart';

/// One side's connection code: its key, and its rendezvous server or its
/// card.
class ConnectCode {
  /// The side's public key, 64 lowercase hex digits.
  final String key;

  /// The side's rendezvous server, `<key hex>@<ip:port>`, or null.
  final String? rendezvous;

  /// The side's WebRTC card toward the other, or null.
  final String? card;

  const ConnectCode({required this.key, this.rendezvous, this.card});

  static const String _prefix = 'gna1:';
  static final RegExp _hexKey = RegExp(r'^[0-9a-f]{64}$');
  static final RegExp _server = RegExp(r'^[0-9a-f]{64}@[^@\s]+:\d+$');

  /// The code as text: `gna1:` and a JSON object.
  String encode() => _prefix +
      jsonEncode({
        'k': key,
        if (rendezvous != null) 'r': rendezvous,
        if (card != null) 'c': card,
      });

  /// The code [text] carries, surrounding white space ignored, or null where
  /// it is not one.
  static ConnectCode? decode(String text) {
    final t = text.trim();
    if (!t.startsWith(_prefix)) return null;
    final Object? json;
    try {
      json = jsonDecode(t.substring(_prefix.length));
    } on FormatException {
      return null;
    }
    if (json is! Map) return null;
    final key = json['k'];
    final rendezvous = json['r'];
    final card = json['c'];
    if (key is! String || !_hexKey.hasMatch(key)) return null;
    if (rendezvous != null &&
        (rendezvous is! String || !_server.hasMatch(rendezvous))) {
      return null;
    }
    if (card != null && card is! String) return null;
    return ConnectCode(
        key: key, rendezvous: rendezvous as String?, card: card as String?);
  }

  /// The rendezvous server's key, hex, and its address, `ip:port`.
  (String, String)? get rendezvousServer {
    final r = rendezvous;
    if (r == null) return null;
    final at = r.indexOf('@');
    return (r.substring(0, at), r.substring(at + 1));
  }
}

/// A QR code of [data], on white.
class QrView extends StatelessWidget {
  final String data;
  final double size;
  const QrView(this.data, {super.key, this.size = 280});

  @override
  Widget build(BuildContext context) {
    final image = QrImage(QrCode(
        payload: QrPayload.fromString(data),
        errorCorrectLevel: QrErrorCorrectLevel.low));
    return Container(
      color: Colors.white,
      width: size,
      height: size,
      child: CustomPaint(painter: _QrPainter(image)),
    );
  }
}

class _QrPainter extends CustomPainter {
  final QrImage image;
  _QrPainter(this.image);

  @override
  void paint(Canvas canvas, Size size) {
    const quiet = 4;
    final n = image.moduleCount;
    final cell = size.width / (n + 2 * quiet);
    final dark = Paint()..color = Colors.black;
    for (var r = 0; r < n; r++) {
      for (var c = 0; c < n; c++) {
        if (image.isDark(r, c)) {
          canvas.drawRect(
              Rect.fromLTWH((c + quiet) * cell, (r + quiet) * cell, cell + 0.4,
                  cell + 0.4),
              dark);
        }
      }
    }
  }

  @override
  bool shouldRepaint(_QrPainter old) => old.image != image;
}

/// The text of a QR code the camera reads, or null where the person goes
/// back.
Future<String?> scanCode(BuildContext context) =>
    Navigator.of(context).push<String>(MaterialPageRoute(builder: (ctx) {
      var done = false;
      return Scaffold(
        appBar: AppBar(title: const Text('Scan their code')),
        body: MobileScanner(onDetect: (capture) {
          final v = capture.barcodes
              .map((b) => b.rawValue)
              .whereType<String>()
              .firstOrNull;
          if (v == null || done) return;
          done = true;
          Navigator.of(ctx).pop(v);
        }),
      );
    }));

/// The text the person pastes, or null where they cancel.
Future<String?> pasteCode(BuildContext context) {
  final controller = TextEditingController();
  return showDialog<String>(
    context: context,
    builder: (ctx) => AlertDialog(
      title: const Text('Paste their code'),
      content: TextField(
        controller: controller,
        maxLines: 4,
        decoration: const InputDecoration(hintText: 'gna1:{...}'),
      ),
      actions: [
        TextButton(
            onPressed: () => Navigator.of(ctx).pop(),
            child: const Text('Cancel')),
        TextButton(
            onPressed: () => Navigator.of(ctx).pop(controller.text),
            child: const Text('Use')),
      ],
    ),
  );
}
