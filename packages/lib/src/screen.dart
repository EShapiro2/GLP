/// A screen drawn by UI packages only: the standard UI package lays out the
/// screen --- title, facts, actions as native buttons --- with the app's UI
/// style as its settings, and each value the screen shows is drawn in its
/// slot by the UI package the style names for its type ("Board IS DRAWN BY
/// tictactoe-board.").  A tap on a slot is handed to that package, and its
/// pick fills the field the slot is for; a tap on an action whose fields are
/// filled picks the action.  Everything on the screen is a UI package's.
library;

import 'dart:convert';

import 'ui.dart';

/// A value of a screen: its type, its text, and the field its picks fill.
class ScreenValue {
  final String name, type, value;
  final String? field;
  const ScreenValue(this.name, this.type, this.value, {this.field});
}

class ScreenAction {
  final String id, label;
  final List<String> fields;
  const ScreenAction(this.id, this.label, {this.fields = const []});
}

class Screen {
  final String title;
  final List<String> facts;
  final List<ScreenValue> values;
  final List<ScreenAction> actions;
  const Screen(this.title, this.facts, this.values, this.actions);

  String toJson() => jsonEncode({
        'title': title,
        'facts': facts,
        'slots': [
          for (final v in values) {'type': v.type, 'value': v.value, if (v.field != null) 'field': v.field}
        ],
        'actions': [
          for (final a in actions) {'id': a.id, 'label': a.label, 'fields': a.fields}
        ],
      });
}

/// What a tap on a screen did: nothing, a new selection, or an act with the
/// values of its fields.
sealed class ScreenTap {
  const ScreenTap();
}

class ScreenNothing extends ScreenTap {
  const ScreenNothing();
}

class ScreenSelect extends ScreenTap {
  final String selection;
  const ScreenSelect(this.selection);
}

class ScreenAct extends ScreenTap {
  final String action;
  final Map<String, String> fields;
  const ScreenAct(this.action, this.fields);
}

class ScreenHost {
  final UiHost standard;
  final Map<String, UiHost> byType;
  final String style;

  /// [standard] lays the screen out; [packages] are the UI packages the
  /// person holds, and [style] the app's UI style, which names the one that
  /// draws each type ("X IS DRAWN BY package.").
  ScreenHost(this.standard, List<UiHost> packages, this.style)
      : byType = _drawers(packages, style);

  static Map<String, UiHost> _drawers(List<UiHost> packages, String style) {
    final named = {for (final p in packages) p.package.manifest.name: p};
    final out = <String, UiHost>{};
    for (final line in style.split('\n')) {
      final m = RegExp(r'^(\S+) IS DRAWN BY ([a-z0-9-]+)\.$').firstMatch(line.trim());
      if (m != null && named[m[2]] != null) out[named[m[2]]!.draws] = named[m[2]]!;
    }
    return out;
  }

  static Map<String, String> fieldsOf(String selection) => {
        for (final kv in selection.split(';'))
          if (kv.contains('=')) kv.split('=').first: kv.split('=').last,
      };

  /// The whole screen: the standard package's display list with each slot
  /// filled by its value's UI package, its ops moved into the slot.
  List<DrawOp> draw(Screen s, String selection, int width, int height) {
    final out = <DrawOp>[];
    for (final op in standard.draw(s.toJson(), selection, width, height, style: style)) {
      if (op is! SlotOp) {
        out.add(op);
        continue;
      }
      final v = s.values[op.index];
      final ui = byType[v.type];
      if (ui == null) {
        out.add(TextOp(op.x + op.w ~/ 2, op.y + op.h ~/ 2, 14, '#9a9a9a', v.value));
        continue;
      }
      final chosen = v.field == null ? '' : (fieldsOf(selection)[v.field!] ?? '');
      out.addAll(ui.draw(v.value, chosen, op.w, op.h, style: style).map((o) => _moved(o, op.x, op.y)));
    }
    return out;
  }

  ScreenTap tap(Screen s, String selection, int width, int height, int x, int y) {
    final r = standard.tap(s.toJson(), selection, width, height, x, y, style: style);
    switch (r) {
      case TapNothing():
        return const ScreenNothing();
      case TapSelect(:final selection):
        return ScreenSelect(selection);
      case TapPick(:final value):
        final a = s.actions.firstWhere((a) => a.id == value);
        final f = fieldsOf(selection);
        return ScreenAct(a.id, {for (final k in a.fields) k: f[k]!});
      case TapSlot(:final index, x: final sx, y: final sy, :final side):
        final v = s.values[index];
        final ui = byType[v.type];
        if (ui == null || v.field == null) return const ScreenNothing();
        final t = ui.tap(v.value, '', side, side, sx, sy, style: style);
        if (t is! TapPick) return const ScreenNothing();
        final f = fieldsOf(selection)..[v.field!] = t.value;
        return ScreenSelect(f.entries.map((e) => '${e.key}=${e.value}').join(';'));
    }
  }
}

DrawOp _moved(DrawOp o, int dx, int dy) => switch (o) {
      RectOp() => RectOp(o.x + dx, o.y + dy, o.w, o.h, o.fill, r: o.r),
      CircleOp() => CircleOp(o.x + dx, o.y + dy, o.r, o.fill),
      LineOp() => LineOp(o.x1 + dx, o.y1 + dy, o.x2 + dx, o.y2 + dy, o.stroke, o.width),
      TextOp() => TextOp(o.x + dx, o.y + dy, o.size, o.fill, o.text, left: o.left, bold: o.bold),
      ButtonOp() => ButtonOp(o.id, o.label, o.x + dx, o.y + dy, o.w, o.h, o.primary, o.enabled),
      SlotOp() => SlotOp(o.index, o.x + dx, o.y + dy, o.w, o.h),
      ScrollOp() => ScrollOp(o.x + dx, o.y + dy, o.w, o.h, o.from, o.to),
      EndOp() => o,
    };
