/// A value the screen shows: its text, which the person can select, and,
/// where the value is a link, a button that copies it and, on a phone, one
/// that opens the platform's share sheet (GLP issue 80; GSA T15, 2026-12-29,
/// agrees to a Copy and a Share button for the invitation link).  An
/// invitation link is about 680 characters, so without these the person has no
/// way to send it to the friend it is for.
library;

import 'package:flutter/foundation.dart'
    show TargetPlatform, defaultTargetPlatform;
import 'package:flutter/material.dart';
import 'package:flutter/services.dart' show Clipboard, ClipboardData;
import 'package:share_plus/share_plus.dart' show ShareParams, SharePlus;

/// Whether [text] is a link and nothing else: an http or https address with a
/// host, and no white space.
bool isLink(String text) {
  if (text.contains(RegExp(r'\s'))) return false;
  final u = Uri.tryParse(text);
  return u != null &&
      (u.isScheme('https') || u.isScheme('http')) &&
      u.host.isNotEmpty;
}

/// Whether the platform is a phone's.
bool get _phone =>
    defaultTargetPlatform == TargetPlatform.android ||
    defaultTargetPlatform == TargetPlatform.iOS;

class ShownValue extends StatelessWidget {
  final String text;
  const ShownValue(this.text, {super.key});

  @override
  Widget build(BuildContext context) {
    if (!isLink(text)) return SelectableText(text);
    return Row(
      mainAxisSize: MainAxisSize.min,
      crossAxisAlignment: CrossAxisAlignment.start,
      children: [
        // At most four lines of the link, the rest by scrolling: the person
        // sends it, and does not read it.
        Flexible(child: SelectableText(text, minLines: 1, maxLines: 4)),
        IconButton(
          key: const ValueKey('link:copy'),
          tooltip: 'Copy',
          icon: const Icon(Icons.copy, size: 18),
          onPressed: () => _copy(context),
        ),
        if (_phone)
          Builder(
            builder: (button) => IconButton(
              key: const ValueKey('link:share'),
              tooltip: 'Share',
              icon: const Icon(Icons.share, size: 18),
              onPressed: () => _share(button),
            ),
          ),
      ],
    );
  }

  Future<void> _copy(BuildContext context) async {
    final messenger = ScaffoldMessenger.maybeOf(context);
    await Clipboard.setData(ClipboardData(text: text));
    messenger?.showSnackBar(const SnackBar(
        content: Text('Copied'), duration: Duration(seconds: 2)));
  }

  /// Open the share sheet, at the button on an iPad.  The link goes as text:
  /// iOS fetches the page of a link shared as an address.
  Future<void> _share(BuildContext button) async {
    final box = button.findRenderObject() as RenderBox?;
    await SharePlus.instance.share(ShareParams(
      text: text,
      sharePositionOrigin:
          box == null ? null : box.localToGlobal(Offset.zero) & box.size,
    ));
  }
}
