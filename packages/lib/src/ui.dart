/// UI packages: personal packages that draw a value of one type on a
/// canvas and turn a person's taps into a value of a type.
///
/// A view is a pure function, run in a fresh instance on each call: it is
/// given the value, the selection so far (text it chose itself, empty at the
/// start), and the canvas size; `ui_draw` returns a display list, and
/// `ui_tap` returns what a tap at (x, y) does: nothing (empty text), a new
/// selection (`sel:` and the selection) or a pick (`pick:` and the value).
/// The host draws display lists with its own widgets; the UI package never reaches
/// the screen, the network or the GLP program.
library;

import 'dart:convert';

import 'host.dart';
import 'manifest.dart';
import 'package.dart';
import 'profile.dart';
import 'wasm/interpreter.dart';
import 'wasm/module.dart';

class DisplayListError implements Exception {
  final String message;
  DisplayListError(this.message);
  @override
  String toString() => 'DisplayListError: $message';
}

/// One drawing operation, in canvas units (integers), colors as `#rrggbb`.
sealed class DrawOp {
  const DrawOp();
  static DrawOp fromJson(Map<String, Object?> j) {
    int n(String k) {
      final v = j[k];
      if (v is! int) throw DisplayListError('$k is not an integer');
      return v;
    }

    String color(String k) {
      final v = j[k];
      if (v is! String || !RegExp(r'^#[0-9a-f]{6}$').hasMatch(v)) {
        throw DisplayListError('$k is not a color #rrggbb');
      }
      return v;
    }

    switch (j['op']) {
      case 'rect':
        return RectOp(n('x'), n('y'), n('w'), n('h'), color('fill'), r: j['r'] is int ? j['r'] as int : 0);
      case 'circle':
        return CircleOp(n('x'), n('y'), n('r'), color('fill'));
      case 'line':
        return LineOp(n('x1'), n('y1'), n('x2'), n('y2'), color('stroke'), n('width'));
      case 'button':
        final l = j['label'];
        final id = j['id'];
        if (l is! String || id is! String) throw DisplayListError('a button has an id and a label');
        return ButtonOp(id, l, n('x'), n('y'), n('w'), n('h'), n('primary') == 1, n('enabled') == 1);
      case 'slot':
        return SlotOp(n('index'), n('x'), n('y'), n('w'), n('h'));
      case 'scroll':
        return ScrollOp(n('x'), n('y'), n('w'), n('h'), n('from'), n('to'));
      case 'end':
        return const EndOp();
      case 'text':
        final t = j['text'];
        if (t is! String) throw DisplayListError('text is not a string');
        final align = j['align'] ?? 'center';
        if (align != 'center' && align != 'left') throw DisplayListError('align is center or left');
        return TextOp(n('x'), n('y'), n('size'), color('fill'), t, left: align == 'left', bold: j['bold'] == 1);
      default:
        throw DisplayListError('unknown operation ${j['op']}');
    }
  }
}

/// A rectangle, its corners rounded by [r] (0, square).
class RectOp extends DrawOp {
  final int x, y, w, h, r;
  final String fill;
  const RectOp(this.x, this.y, this.w, this.h, this.fill, {this.r = 0});
}

class CircleOp extends DrawOp {
  final int x, y, r;
  final String fill;
  const CircleOp(this.x, this.y, this.r, this.fill);
}

class LineOp extends DrawOp {
  final int x1, y1, x2, y2, width;
  final String stroke;
  const LineOp(this.x1, this.y1, this.x2, this.y2, this.stroke, this.width);
}

/// A button, a widget the host draws with the phone's own button: its label,
/// whether it is the screen's primary action, and whether it can be tapped.
class ButtonOp extends DrawOp {
  final String id, label;
  final int x, y, w, h;
  final bool primary, enabled;
  const ButtonOp(this.id, this.label, this.x, this.y, this.w, this.h, this.primary, this.enabled);
}

/// A slot of a screen: the place where the value [index] of the screen is
/// drawn, by the UI package its type names (ScreenHost).
class SlotOp extends DrawOp {
  final int index, x, y, w, h;
  const SlotOp(this.index, this.x, this.y, this.w, this.h);
}

/// The start of a region that scrolls: the ops up to the next [EndOp] are drawn in the package's units from
/// [from] to [to], seen through the window at ([x], [y]), [w] by [h], from [from] plus the host's offset on.
/// The package draws them below the screen, at [from] (its height) on, so that no place in them is a place
/// of the screen outside the window, and a tap in the window, moved by the offset, means one thing only.
class ScrollOp extends DrawOp {
  final int x, y, w, h, from, to;
  const ScrollOp(this.x, this.y, this.w, this.h, this.from, this.to);

  /// The largest offset: the region's height beyond the window, or 0.
  int get most => (to - from - h).clamp(0, 1 << 30);

  bool holds(int px, int py) => px >= x && px < x + w && py >= y && py < y + h;

  /// A place of the window, in the package's units, at [offset].
  int down(int py, int offset) => from + (py - y) + offset;
}

/// The end of a region that scrolls.
class EndOp extends DrawOp {
  const EndOp();
}

/// The region that scrolls in [ops], where there is one.
ScrollOp? scrollOf(List<DrawOp> ops) {
  for (final o in ops) {
    if (o is ScrollOp) return o;
  }
  return null;
}

/// Text centered on (x, y), or, [left], beginning at x, centered on y; [bold]
/// in the bold weight of the screen's font.
class TextOp extends DrawOp {
  final int x, y, size;
  final String fill, text;
  final bool left, bold;
  const TextOp(this.x, this.y, this.size, this.fill, this.text, {this.left = false, this.bold = false});
}

List<DrawOp> parseDisplayList(String text) {
  final Object? j;
  try {
    j = jsonDecode(text);
  } on FormatException {
    throw DisplayListError('not JSON');
  }
  if (j is! List) throw DisplayListError('not a list');
  return j.map((e) {
    if (e is! Map) throw DisplayListError('an operation is not an object');
    return DrawOp.fromJson(e.cast<String, Object?>());
  }).toList();
}

/// [ops] as an SVG document, for tests and for hosts without a canvas.
String toSvg(List<DrawOp> ops, int width, int height) {
  String esc(String s) =>
      s.replaceAll('&', '&amp;').replaceAll('<', '&lt;').replaceAll('>', '&gt;');
  final b = StringBuffer(
    '<svg xmlns="http://www.w3.org/2000/svg" width="$width" height="$height" viewBox="0 0 $width $height">',
  );
  for (final o in ops) {
    switch (o) {
      case RectOp():
        b.write('<rect x="${o.x}" y="${o.y}" width="${o.w}" height="${o.h}" rx="${o.r}" fill="${o.fill}"/>');
      case CircleOp():
        b.write('<circle cx="${o.x}" cy="${o.y}" r="${o.r}" fill="${o.fill}"/>');
      case LineOp():
        b.write(
          '<line x1="${o.x1}" y1="${o.y1}" x2="${o.x2}" y2="${o.y2}" '
          'stroke="${o.stroke}" stroke-width="${o.width}"/>',
        );
      case ButtonOp():
        final fill = o.primary ? '#2f6fdb' : '#ffffff';
        final ink = o.primary ? '#ffffff' : (o.enabled ? '#2f6fdb' : '#9a9a9a');
        b.write('<rect x="${o.x}" y="${o.y}" width="${o.w}" height="${o.h}" rx="10" fill="$fill" '
            'stroke="#d0d0d0" stroke-width="1" opacity="${o.enabled || o.id == 'menu' ? 1 : 0.6}"/>');
        b.write('<text x="${o.x + o.w ~/ 2}" y="${o.y + o.h ~/ 2}" font-size="16" fill="$ink" '
            'text-anchor="middle" dominant-baseline="central" font-family="sans-serif">${esc(o.label)}</text>');
      case SlotOp():
        b.write('<rect x="${o.x}" y="${o.y}" width="${o.w}" height="${o.h}" fill="none" stroke="#d0d0d0"/>');
      case ScrollOp():
        b.write('<svg x="${o.x}" y="${o.y}" width="${o.w}" height="${o.h}" viewBox="0 ${o.from} ${o.w} ${o.h}">');
      case EndOp():
        b.write('</svg>');
      case TextOp():
        b.write(
          '<text x="${o.x}" y="${o.y}" font-size="${o.size}" fill="${o.fill}" '
          'text-anchor="${o.left ? 'start' : 'middle'}" dominant-baseline="central" font-family="sans-serif"'
          '${o.bold ? ' font-weight="bold"' : ''}>${esc(o.text)}</text>',
        );
    }
  }
  b.write('</svg>');
  return b.toString();
}

sealed class TapResult {
  const TapResult();
}

class TapNothing extends TapResult {
  const TapNothing();
}

class TapSelect extends TapResult {
  final String selection;
  const TapSelect(this.selection);
}

class TapPick extends TapResult {
  final String value;
  const TapPick(this.value);
}

/// A tap on a slot of a screen, at (x, y) within it, a square of [side].
class TapSlot extends TapResult {
  final int index, x, y, side;
  const TapSlot(this.index, this.x, this.y, this.side);
}

class UiHost {
  final Package package;
  final WasmModule _module;
  final CoreSettings settings;

  UiHost(this.package, {this.settings = const CoreSettings(fuelPerCall: 20000000)})
    : _module = checkProfile(package.manifest, package.code) {
    if (package.manifest.kind != PackageKind.ui) {
      throw PackageCallError('${package.manifest.name} is not a UI package');
    }
  }

  /// The type the UI package draws, `package.Type`.
  String get draws => package.manifest.draws!;

  /// The type its taps pick.
  String get picks => package.manifest.picks ?? draws;

  WasmInstance _fresh() => WasmInstance.instantiate(
    _module,
    maxPages: settings.maxPages,
    maxCallDepth: settings.maxCallDepth,
    fuel: settings.fuelPerCall,
  );

  String _run(String fn, String value, String selection, String style, List<int> rest) {
    try {
      final inst = _fresh();
      final v = placeText(inst, value, settings.fuelPerCall);
      final s = placeText(inst, selection, settings.fuelPerCall);
      final c = placeText(inst, style, settings.fuelPerCall);
      final out = inst.invoke(fn, [
        v,
        _len(value),
        s,
        _len(selection),
        c,
        _len(style),
        ...rest,
      ], fuel: settings.fuelPerCall);
      return readText(inst, out.single);
    } on WasmTrap catch (e) {
      throw PackageCallError('${package.manifest.name}.$fn: ${e.message}');
    }
  }

  /// The display list of [value], with the selection so far and the
  /// package's settings, [style], the lines of the app's UI style.
  List<DrawOp> draw(String value, String selection, int width, int height, {String style = ''}) =>
      parseDisplayList(_run('ui_draw', value, selection, style, [width, height]));

  /// What a tap at ([x], [y]) does; [scroll], the offset of the region that scrolls, where the display list
  /// has one ([ScrollOp]): a tap in its window is moved into it.
  TapResult tap(String value, String selection, int width, int height, int x, int y,
      {String style = '', int scroll = 0}) {
    final sc = scrollOf(draw(value, selection, width, height, style: style));
    if (sc != null && sc.holds(x, y)) y = sc.down(y, scroll.clamp(0, sc.most));
    final r = _run('ui_tap', value, selection, style, [width, height, x, y]);
    if (r.isEmpty) return const TapNothing();
    if (r.startsWith('sel:')) return TapSelect(r.substring(4));
    if (r.startsWith('pick:')) return TapPick(r.substring(5));
    if (r.startsWith('slot:')) {
      final p = r.substring(5).split(':').map(int.parse).toList();
      return TapSlot(p[0], p[1], p[2], p[3]);
    }
    throw PackageCallError('${package.manifest.name}.ui_tap returned "$r"');
  }
}

int _len(String s) => utf8.encode(s).length;
