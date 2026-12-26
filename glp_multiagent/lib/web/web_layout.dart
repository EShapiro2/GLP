/// The browser's page in a wide window, apart from main_web.dart so that it can be tested off the browser (since
/// 2026-12-26; Dan: "The browser UI shouldn't be smartphone based, it should look like a browser not a phone"):
/// the top bar, with the app's name and whether this browser has a guardian's phone, and My code's two parts,
/// the pairing with the phone and the invitation, side by side.
library;

import 'package:flutter/material.dart';

import '../pairing.dart' show BrowserSide;
import '../ui_runtime/plain_look.dart';

/// The top of the page in a wide window: the app's name, and whether this browser has a guardian's phone.
class WebTopBar extends StatelessWidget {
  final BrowserSide? side;
  const WebTopBar({super.key, required this.side});

  @override
  Widget build(BuildContext context) {
    final theme = Theme.of(context);
    final side = this.side;
    Widget status() {
      final g = side?.guardian;
      final paired = g != null;
      return Chip(
        key: const ValueKey('web:guardian'),
        avatar: Icon(paired ? Icons.phone_iphone : Icons.link_off, size: 18),
        label: Text(paired ? 'Paired with your phone · ${g.length > 8 ? g.substring(0, 8) : g}…' : 'Not paired with a phone yet'),
        side: BorderSide.none,
        backgroundColor: paired ? theme.colorScheme.secondaryContainer : theme.colorScheme.surfaceContainerHighest,
      );
    }

    return Material(
      color: theme.colorScheme.surface,
      elevation: 1,
      child: SizedBox(
        height: 60,
        child: Padding(
          padding: const EdgeInsets.symmetric(horizontal: 20),
          child: Row(children: [
            Icon(Icons.spa_outlined, color: theme.colorScheme.primary),
            const SizedBox(width: 10),
            Text('Grassroots', style: theme.textTheme.titleLarge),
            const SizedBox(width: 10),
            Text('in your browser', style: theme.textTheme.bodyMedium?.copyWith(color: theme.colorScheme.outline)),
            const Spacer(),
            if (side == null) status() else ListenableBuilder(listenable: side, builder: (_, __) => status()),
            const SizedBox(width: 8),
            // The look the person reads the app in, which a phone's home has in its own bar (agent_surface.dart).
            ValueListenableBuilder<bool>(
              valueListenable: plainLook,
              builder: (_, plain, __) => IconButton(
                key: const ValueKey('look:toggle'),
                tooltip: plain ? 'Show technical names' : 'Show plain words',
                icon: Icon(plain ? Icons.code : Icons.chat_bubble_outline),
                onPressed: () => plainLook.value = !plain,
              ),
            ),
          ]),
        ),
      ),
    );
  }
}

/// The browser's My code in a wide window: the pairing with the phone and the invitation, side by side, each in a
/// panel of its own; in a narrow one, one under the other.
class WebCodePage extends StatelessWidget {
  final Widget pairing;
  final Widget invitation;
  const WebCodePage({super.key, required this.pairing, required this.invitation});

  static const double sideBySideMinWidth = 820;

  @override
  Widget build(BuildContext context) => LayoutBuilder(builder: (context, c) {
        Widget panel(Widget w) => Card(
              elevation: 0,
              color: Theme.of(context).colorScheme.surfaceContainerLow,
              child: Padding(padding: const EdgeInsets.all(8), child: w),
            );
        if (c.maxWidth < sideBySideMinWidth) {
          return SingleChildScrollView(
              child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
            pairing,
            const Divider(),
            invitation,
          ]));
        }
        return SingleChildScrollView(
          padding: const EdgeInsets.only(bottom: 24),
          child: Row(crossAxisAlignment: CrossAxisAlignment.start, children: [
            Expanded(key: const ValueKey('web:code:pairing'), child: panel(pairing)),
            const SizedBox(width: 16),
            Expanded(key: const ValueKey('web:code:invitation'), child: panel(invitation)),
          ]),
        );
      });
}
