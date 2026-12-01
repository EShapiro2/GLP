/// Ground-term model, its print, and a reader of term source.
///
/// Everything crossing the Dart/GLP boundary is a ground term (vGLP, "One
/// bridge"), and crosses as one, never as text.  A `UserNotify`, what the
/// agent's program emits to the person by send_to_user/1, arrives as the term
/// the `_output/1` kernel was given (isolate_protocol.dart, `screenTermOf`
/// and `AgentNotify`); a `UserCmd`, the person's act, goes back as a term the
/// agent isolate hands the agent runtime as the runtime's own
/// (`runtimeTermOf`).  Until 2026-10-11 a notify arrived as the line the
/// kernel printed and was parsed here.  This file gives the generic UI
/// runtime its own model of those ground terms; their print is GLP's own
/// (glp_runtime glp_printer.dart).
library;

import 'package:glp_runtime/compiler/glp_printer.dart'
    show constantNameSource, functorNameSource;

/// A ground GLP term.
sealed class GTerm {
  const GTerm();
}

/// A string constant: an identifier (`alice`, `yes`) or a quoted name
/// (`'_user'`, `'Hi there'`).  GLP has one string constant (GLP-Spec
/// appendix-lp.tex, Definition "Logic Programs Syntax"), so this and a
/// [GString] of the same text are one value (isolate_protocol.dart,
/// `runtimeTermOf`); a string the agent emits arrives as one of these
/// (`screenTermOf`).
class GAtom extends GTerm {
  final String name;
  const GAtom(this.name);
}

/// An integer constant.
class GInt extends GTerm {
  final int value;
  const GInt(this.value);
}

/// A real constant, GLP's `Real`: what a number field forms over a `Real`
/// position (vGLP, Definition "Widget Declaration, Default Widget": "a number
/// (`Integer` or `Real`): ... a number field").
class GReal extends GTerm {
  final double value;
  const GReal(this.value);
}

/// The person's text, as a `text` widget grants it: GLP's one string
/// constant, the same value as a [GAtom] of the same text (GLP-Spec
/// appendix-lp.tex, Definition "Logic Programs Syntax"; GLP #3 Cowork,
/// 2026-10-04 15:19 UTC, FAULT 2 (b)), and printed as one ([formatTerm]).
/// Until 2026-10-10 a `"..."` string was a constant of its own, not an atom.
class GString extends GTerm {
  final String value;
  const GString(this.value);
}

/// A compound term `functor(arg, ...)` with arity >= 1.
class GStruct extends GTerm {
  final String functor;
  final List<GTerm> args;
  const GStruct(this.functor, this.args);
}

/// A proper list `[a, b, c]`.
class GList extends GTerm {
  final List<GTerm> items;
  const GList(this.items);
}

/// The functor name and argument list of any term.
///
/// Atoms are arity-0 constructors; integers and lists have no constructor name
/// and yield an empty functor (they never match a notify descriptor).
(String functor, List<GTerm> args) ctorArgs(GTerm t) {
  return switch (t) {
    GAtom(:final name) => (name, const []),
    GStruct(:final functor, :final args) => (functor, args),
    GInt() => ('', const []),
    GReal() => ('', const []),
    GString() => ('', const []),
    GList() => ('', const []),
  };
}

/// A ground term as GLP's canonical print writes it, text that reads back as
/// the term: each string and functor as the printer writes it (glp_runtime
/// glp_printer.dart, [constantNameSource] and [functorNameSource]) ---
/// single-quoted, bare where the lexer reads it so, never in double quotes,
/// a [GAtom] and a [GString] of one text alike, being one value --- lists as
/// `[a, b]` and `[a | T]`, structures as `f(a, b)`, as the REPL shows a
/// binding.  It is a term's identity on the screen, a row's key among them;
/// what the person reads is [displayText].  Until 2026-10-11 a name was
/// written raw, `Hi there` and `G`, and a [GString] in double quotes.
String formatTerm(GTerm t) {
  switch (t) {
    case GAtom(:final name):
      return constantNameSource(name);
    case GInt(:final value):
      return '$value';
    case GReal(:final value):
      return '$value';
    case GString(:final value):
      return constantNameSource(value);
    case GStruct(functor: '.', args: [_, _]):
      final items = <String>[];
      GTerm rest = t;
      while (rest is GStruct && rest.functor == '.' && rest.args.length == 2) {
        items.add(formatTerm(rest.args[0]));
        rest = rest.args[1];
      }
      if (rest is GList) {
        return '[${[...items, ...rest.items.map(formatTerm)].join(', ')}]';
      }
      return '[${items.join(', ')} | ${formatTerm(rest)}]';
    case GStruct(:final functor, :final args):
      return '${functorNameSource(functor)}(${args.map(formatTerm).join(', ')})';
    case GList(:final items):
      return '[${items.map(formatTerm).join(', ')}]';
  }
}

/// The default display of a value where no functor is drawn.  Until
/// 2026-11-26 this quoted vGLP's Section 6.3, the ruling of 2026-09-18, "a
/// term never being shown to the person", which the paper no longer says:
/// VEUI a39fc56, Definition "Default Widget", draws "a tuple: a form headed
/// by its functor, with one field per argument", as [valueText] does.
///
/// This is the rule's one implementation, and every place a value reaches the
/// screen without a widget of its own goes through it: a card's context
/// values, the panel's list, a declared view's rows and keys, a template's
/// substitutions, a bubble's text. The construct family has the text, string,
/// number and peer widgets and no widget of a lot, a coin or a list of
/// bonds, and a display declaration declares no `context(Y, W)` item for
/// them, so the default display is what shows them. No widget is added to
/// the family and no declaration changes.
///
/// [scalarGroups] is the rendering as rows. A scalar is one cell; a compound
/// is its arguments in order, each rendered in turn, so a compound of scalars
/// is one row; a list ends the row before it and is one row per element. So
/// `lot(alice, usd, 0, 2)` is one row of four, `[bond(bob, usd, 30, 7),
/// bond(bob, usd, 30, 8)]` two rows of four, and `menu(bob, [lot(alice, 3),
/// lot(carol, 2)])` the row `bob` and then a row per lot. No functor appears,
/// and an empty list contributes no row.
List<List<String>> scalarGroups(GTerm t) {
  final rows = <List<String>>[];
  var row = <String>[];
  void flush() {
    if (row.isNotEmpty) {
      rows.add(row);
      row = <String>[];
    }
  }

  void walk(GTerm t) {
    switch (t) {
      case GAtom(:final name):
        row.add(name);
      case GInt(:final value):
        row.add('$value');
      case GReal(:final value):
        row.add('$value');
      case GString(:final value):
        row.add(value);
      case GStruct(:final args):
        args.forEach(walk);
      case GList(:final items):
        flush();
        for (final i in items) {
          walk(i);
          flush();
        }
    }
  }

  walk(t);
  flush();
  return rows;
}

/// The scalar leaves of a term, in order — the functors dropped and the
/// rows of [scalarGroups] run together.
List<String> scalarsOf(GTerm t) => switch (t) {
      GAtom(:final name) => [name],
      GInt(:final value) => ['$value'],
      GReal(:final value) => ['$value'],
      GString(:final value) => [value],
      GStruct(:final args) => [for (final a in args) ...scalarsOf(a)],
      GList(:final items) => [for (final i in items) ...scalarsOf(i)],
    };

/// The default display of a value where the screen has one line of text for
/// it — a template's `{name}`, a tile's title or trailing figure: the rows of
/// [scalarGroups], the cells of a row a space apart and the rows a comma
/// apart. A scalar is itself; a string is its text, not the print
/// [formatTerm] writes for its identity.
String displayText(GTerm t) =>
    scalarGroups(t).map((row) => row.map(_named).join(' ')).join(', ');

/// How a person's key is read where the app shows a value in one line of text: set by the app (main_superapp.dart)
/// to the person's name ([PersonNames]); null, and the key itself.
String Function(String key)? keyName;

final _hexKey = RegExp(r'^[0-9a-f]{64}$');
String _named(String s) => keyName != null && _hexKey.hasMatch(s) ? keyName!(s) : s;

/// An argument of an atom, or a value of a field, drawn as one value: a compound value `f(v1, ..., vk)` as its functor with its arguments, `bond(5)`, each argument drawn the same way, and any other value by [displayText].  VEUI a39fc56, sections/elicitation.tex, Definition "Default Widget": "a tuple: a form headed by its functor, with one field per argument", and "a value the program writes: shown and not edited" (vGLP #35, Code_inbox.md, 2026-11-26 01:20 and 01:32 UTC; GSC, Definition "Schema with values": f(v1, ..., vk) in V).
String valueText(GTerm t) => switch (t) {
      GStruct(:final functor, :final args) when functor != '.' =>
        '$functor(${args.map(valueText).join(', ')})',
      _ => displayText(t),
    };

/// Read one ground term from the source text [s], requiring the whole string
/// to be consumed: a display declaration's pattern ([GPattern.parse]), and a
/// test's fixture; and the text of a conjunct a notice unable(Lacks, Has,
/// Unmet) carries, which the agent emits as a string, the contract's term
/// printed (`SocialNotice.conjunctWords`; vGLP vglp36-unmet 35454a65).  No
/// other output of the agent is read here --- it arrives as a term --- and no
/// row key is read back: a key's term is the store's (runtime.dart,
/// `ActivityStore.termOf`).
///
/// Returns `null` when [s] is not a single well-formed ground term — e.g.
/// `[INIT] Loaded ...` (trailing text) or `> connect(bob)` (leading prompt).
GTerm? tryParseTerm(String s) {
  final p = _Parser(s);
  try {
    p._skipWs();
    final t = p._term();
    p._skipWs();
    if (!p._atEnd) return null;
    return t;
  } catch (_) {
    return null;
  }
}

class _ParseError implements Exception {}

class _Parser {
  final String _s;
  int _i = 0;
  _Parser(this._s);

  bool get _atEnd => _i >= _s.length;

  void _skipWs() {
    while (!_atEnd) {
      final c = _s[_i];
      if (c == ' ' || c == '\t' || c == '\n' || c == '\r') {
        _i++;
      } else {
        break;
      }
    }
  }

  Never _fail() => throw _ParseError();

  GTerm _term() {
    _skipWs();
    if (_atEnd) _fail();
    final c = _s[_i];
    if (c == '[') return _list();
    if (c == '"') return _string();
    if (c == "'") return _quotedAtomOrStruct();
    if (c == '-' || _isDigit(c)) return _number();
    if (_isIdentStart(c)) return _identAtomOrStruct();
    _fail();
  }

  GTerm _list() {
    _expect('[');
    _skipWs();
    final items = <GTerm>[];
    if (_peekChar() == ']') {
      _i++;
      return const GList([]);
    }
    items.add(_term());
    _skipWs();
    while (_peekChar() == ',') {
      _i++;
      items.add(_term());
      _skipWs();
    }
    // A tail `[H | T]` is not expected in ground notifies; reject it.
    if (_peekChar() != ']') _fail();
    _i++;
    return GList(items);
  }

  GTerm _string() {
    _expect('"');
    final sb = StringBuffer();
    while (!_atEnd && _s[_i] != '"') {
      sb.write(_s[_i]);
      _i++;
    }
    if (_atEnd) _fail();
    _i++; // closing quote
    return GString(sb.toString());
  }

  /// An integer, or a real where a fraction or an exponent follows the
  /// digits, as the runtime prints a `Real` (`2.5`, `1e-7`, `1.0e+21`).
  GTerm _number() {
    final start = _i;
    if (_peekChar() == '-') _i++;
    if (_atEnd || !_isDigit(_s[_i])) _fail();
    _digits();
    var real = false;
    if (_i + 1 < _s.length && _s[_i] == '.' && _isDigit(_s[_i + 1])) {
      real = true;
      _i++;
      _digits();
    }
    if (!_atEnd && (_s[_i] == 'e' || _s[_i] == 'E')) {
      var j = _i + 1;
      if (j < _s.length && (_s[j] == '+' || _s[j] == '-')) j++;
      if (j < _s.length && _isDigit(_s[j])) {
        real = true;
        _i = j;
        _digits();
      }
    }
    final text = _s.substring(start, _i);
    return real ? GReal(double.parse(text)) : GInt(int.parse(text));
  }

  void _digits() {
    while (!_atEnd && _isDigit(_s[_i])) {
      _i++;
    }
  }

  GTerm _quotedAtomOrStruct() {
    _expect("'");
    final sb = StringBuffer();
    while (!_atEnd && _s[_i] != "'") {
      sb.write(_s[_i]);
      _i++;
    }
    if (_atEnd) _fail();
    _i++; // closing quote
    return _maybeStruct(sb.toString());
  }

  GTerm _identAtomOrStruct() {
    final start = _i;
    while (!_atEnd && _isIdentPart(_s[_i])) {
      _i++;
    }
    return _maybeStruct(_s.substring(start, _i));
  }

  GTerm _maybeStruct(String name) {
    if (_peekChar() == '(') {
      _i++;
      final args = <GTerm>[];
      args.add(_term());
      _skipWs();
      while (_peekChar() == ',') {
        _i++;
        args.add(_term());
        _skipWs();
      }
      if (_peekChar() != ')') _fail();
      _i++;
      return GStruct(name, args);
    }
    return GAtom(name);
  }

  void _expect(String ch) {
    if (_atEnd || _s[_i] != ch) _fail();
    _i++;
  }

  String? _peekChar() {
    _skipWs();
    return _atEnd ? null : _s[_i];
  }

  static bool _isDigit(String c) => c.codeUnitAt(0) >= 0x30 && c.codeUnitAt(0) <= 0x39;

  static bool _isIdentStart(String c) {
    final u = c.codeUnitAt(0);
    return (u >= 0x61 && u <= 0x7a) || (u >= 0x41 && u <= 0x5a) || c == '_';
  }

  static bool _isIdentPart(String c) {
    return _isIdentStart(c) || _isDigit(c);
  }
}

// =============================================================================
// Patterns — a display declaration's message pattern (vGLP, Definition
// "Display Declaration")
// =============================================================================

/// A message pattern of a display declaration, e.g.
/// `msg(agent, person, holdings(Lots))`: the same ground-term syntax, with a
/// capitalised identifier standing for a variable that binds what it matches.
/// A declaration names the messages it views by such a pattern, so the runtime
/// selects a view without naming any constructor of its own.
class GPattern {
  final GTerm term;
  const GPattern(this.term);

  /// Parse [source] as a pattern. Returns null if it is not a well-formed term.
  static GPattern? parse(String source) {
    final t = tryParseTerm(source);
    return t == null ? null : GPattern(t);
  }

  /// The variable names occurring in the pattern, in order of occurrence.
  List<String> get variables {
    final out = <String>[];
    void walk(GTerm t) {
      switch (t) {
        case GAtom(:final name):
          if (isPatternVariable(name) && !out.contains(name)) out.add(name);
        case GStruct(:final args):
          args.forEach(walk);
        case GList(:final items):
          items.forEach(walk);
        case GInt():
        case GReal():
        case GString():
          break;
      }
    }

    walk(term);
    return out;
  }

  /// Match [t] against this pattern, returning the bindings of its variables,
  /// or null where it does not match.
  Map<String, GTerm>? match(GTerm t) {
    final out = <String, GTerm>{};
    return _match(term, t, out) ? out : null;
  }
}

/// Whether an identifier read off a pattern is a variable: GLP spells a
/// variable with a leading capital or underscore, a constant without one.
bool isPatternVariable(String name) {
  if (name.isEmpty) return false;
  final u = name.codeUnitAt(0);
  return name[0] == '_' || (u >= 0x41 && u <= 0x5a);
}

bool _match(GTerm pattern, GTerm t, Map<String, GTerm> out) {
  if (pattern is GAtom && isPatternVariable(pattern.name)) {
    if (pattern.name == '_') return true;
    final seen = out[pattern.name];
    if (seen != null) return formatTerm(seen) == formatTerm(t);
    out[pattern.name] = t;
    return true;
  }
  switch (pattern) {
    case GAtom(:final name):
      return t is GAtom && t.name == name;
    case GInt(:final value):
      return t is GInt && t.value == value;
    case GReal(:final value):
      return t is GReal && t.value == value;
    case GString(:final value):
      return t is GString && t.value == value;
    case GStruct(:final functor, :final args):
      if (t is! GStruct || t.functor != functor || t.args.length != args.length) {
        return false;
      }
      for (var i = 0; i < args.length; i++) {
        if (!_match(args[i], t.args[i], out)) return false;
      }
      return true;
    case GList(:final items):
      if (t is! GList || t.items.length != items.length) return false;
      for (var i = 0; i < items.length; i++) {
        if (!_match(items[i], t.items[i], out)) return false;
      }
      return true;
  }
}
