/// A package's manifest: what the package is and what it provides.
///
/// A package is one of three kinds:
///  * a **logic package**, shared by everyone in a contract and pinned by its
///    hash in the program's package map, which provides types of values and
///    functions on them;
///  * a **UI package**, personal, which draws values of one kind on a
///    canvas and returns the values a person picks by tapping;
///  * a **helper package**, personal, which computes for its person alone
///    (a local classifier, say), possibly with the interfaces the person
///    grants it (a GPU, a model runtime).
///
/// A logic package is written in WebAssembly or in GLP; views and helpers in
/// WebAssembly.
library;

import 'canonical_json.dart';

class ManifestError implements Exception {
  final String message;
  ManifestError(this.message);
  @override
  String toString() => 'ManifestError: $message';
}

enum PackageKind { logic, ui, helper }

/// The language of a package's code: WebAssembly, the one language the
/// package manager runs, so that every package is sandboxed, metered and
/// computed the same on every device.
enum PackageLanguage { wasm }

/// The types of a function's parameters and results: GLP's primitive
/// `Integer`, `Real` or `String`, or a type a logic package provides (by its
/// name), whose values GLP
/// holds as opaque strings.
class ValueType {
  final String name;
  const ValueType(this.name);
  static const integer = ValueType('Integer');
  static const real = ValueType('Real');
  static const string = ValueType('String');
  bool get isDeclared => name != 'Integer' && name != 'Real' && name != 'String';
  @override
  bool operator ==(Object other) => other is ValueType && other.name == name;
  @override
  int get hashCode => name.hashCode;
  @override
  String toString() => name;
}

class FunctionDecl {
  final String name;
  final List<ValueType> params;
  final List<ValueType> results;
  const FunctionDecl(this.name, this.params, this.results);

  Map<String, Object> toJson() => {
    'name': name,
    'params': params.map((t) => t.name).toList(),
    'results': results.map((t) => t.name).toList(),
  };
}

class Requirement {
  final String name;
  final Version min;
  const Requirement(this.name, this.min);
  Map<String, Object> toJson() => {'name': name, 'min': min.toString()};
  @override
  String toString() => '$name >= $min';
}

/// A version, major.minor.patch.  A breaking change is a new package name,
/// never a new major number, so every version of one name is compatible with
/// every earlier one (minimal version selection needs only that).
class Version implements Comparable<Version> {
  final int major, minor, patch;
  const Version(this.major, this.minor, this.patch);

  static final _re = RegExp(r'^(0|[1-9][0-9]{0,8})\.(0|[1-9][0-9]{0,8})\.(0|[1-9][0-9]{0,8})$');

  static Version parse(String s) {
    final m = _re.firstMatch(s);
    if (m == null) throw ManifestError('version "$s" is not major.minor.patch');
    return Version(int.parse(m[1]!), int.parse(m[2]!), int.parse(m[3]!));
  }

  @override
  int compareTo(Version o) => major != o.major
      ? major.compareTo(o.major)
      : minor != o.minor
      ? minor.compareTo(o.minor)
      : patch.compareTo(o.patch);
  bool operator <(Version o) => compareTo(o) < 0;
  bool operator >(Version o) => compareTo(o) > 0;
  @override
  bool operator ==(Object other) => other is Version && compareTo(other) == 0;
  @override
  int get hashCode => Object.hash(major, minor, patch);
  @override
  String toString() => '$major.$minor.$patch';
}

/// The interfaces a personal package may ask its person for.  A logic package
/// asks for none.
const Set<String> knownInterfaces = {'canvas', 'gpu', 'ml'};

final _nameRe = RegExp(r'^[a-z][a-z0-9]*(-[a-z0-9]+)*$');
final _identRe = RegExp(r'^[a-z][a-z0-9_]*$');
final _typeRe = RegExp(r'^[A-Z][A-Za-z0-9]*$');

class Manifest {
  final String name;
  final Version version;
  final PackageKind kind;
  final PackageLanguage language;

  /// The types of values a logic package provides.
  final List<String> types;

  /// The functions a logic package or a helper provides.
  final List<FunctionDecl> functions;

  /// The type a UI package draws: `package.Type`, a primitive type, or
  /// `Screen`.
  final String? draws;

  /// The type of the values a UI package's taps pick: a primitive type, or a
  /// type of a package it requires as `package.Type`; the type it draws when
  /// not given (a chess board is drawn as a position
  /// and picks a move).
  final String? picks;

  final List<Requirement> requires;
  final List<String> interfaces;

  Manifest({
    required this.name,
    required this.version,
    required this.kind,
    required this.language,
    this.types = const [],
    this.functions = const [],
    this.draws,
    this.picks,
    this.requires = const [],
    this.interfaces = const [],
  }) {
    _check();
  }

  void _check() {
    void fail(String s) => throw ManifestError('$name: $s');
    if (!_nameRe.hasMatch(name)) fail('a package name is lower-case words joined by hyphens');
    final seen = <String>{};
    for (final k in types) {
      if (!_typeRe.hasMatch(k)) fail('type "$k" is not a capitalized identifier');
      if (k == 'Integer' || k == 'Real' || k == 'String') fail('type $k is a primitive type');
      if (!seen.add(k)) fail('type $k twice');
    }
    final fseen = <String>{};
    for (final f in functions) {
      if (!_identRe.hasMatch(f.name)) fail('function "${f.name}" is not an identifier');
      if (!fseen.add(f.name)) fail('function ${f.name} twice');
      if (f.results.isEmpty) fail('function ${f.name} has no result');
      for (final t in [...f.params, ...f.results]) {
        if (t.isDeclared && !_typeVisible(t.name)) {
          fail('function ${f.name}: type ${t.name} is neither provided nor required');
        }
      }
    }
    final rseen = <String>{};
    for (final r in requires) {
      if (!_nameRe.hasMatch(r.name)) fail('required package "${r.name}"');
      if (r.name == name) fail('requires itself');
      if (!rseen.add(r.name)) fail('requires ${r.name} twice');
    }
    for (final i in interfaces) {
      if (!knownInterfaces.contains(i)) fail('unknown interface $i');
    }
    switch (kind) {
      case PackageKind.logic:
        if (types.isEmpty && functions.isEmpty) fail('a logic package provides types or functions');
        if (interfaces.isNotEmpty) fail('a logic package uses no interfaces');
        if (draws != null || picks != null) fail('a logic package draws nothing');
        break;
      case PackageKind.ui:
        if (language != PackageLanguage.wasm) fail('a UI package is WebAssembly');
        final primitive = draws != null && !ValueType(draws!).isDeclared;
        if (draws == null || (!draws!.contains('.') && draws != 'Screen' && !primitive)) {
          fail('a UI package draws one type: package.Type, a primitive type, or Screen, a screen of an app');
        }
        if (types.isNotEmpty || functions.isNotEmpty) fail('a UI package provides nothing');
        if (!interfaces.contains('canvas')) fail('a UI package uses the canvas');
        if (draws != 'Screen' && !primitive && !requires.any((r) => r.name == draws!.split('.').first)) {
          fail('a UI package requires the package of the type it draws');
        }
        if (picks != null &&
            ValueType(picks!).isDeclared &&
            (!picks!.contains('.') || !requires.any((r) => r.name == picks!.split('.').first))) {
          fail('a UI package picks a primitive type or a type of a package it requires, package.Type');
        }
        break;
      case PackageKind.helper:
        if (language != PackageLanguage.wasm) fail('a helper package is WebAssembly');
        if (types.isNotEmpty) fail('a helper provides no types');
        if (draws != null || picks != null) fail('a helper draws nothing');
        break;
    }
  }

  /// A type is written `T` for this package's own and `package.T` for one of
  /// a required package.
  bool _typeVisible(String k) {
    if (!k.contains('.')) return types.contains(k);
    final pkg = k.split('.').first;
    return requires.any((r) => r.name == pkg);
  }

  Map<String, Object?> toJson() => {
    'name': name,
    'version': version.toString(),
    'kind': kind.name,
    'language': language.name,
    if (types.isNotEmpty) 'types': types,
    if (functions.isNotEmpty) 'functions': functions.map((f) => f.toJson()).toList(),
    if (draws != null) 'draws': draws,
    if (picks != null) 'picks': picks,
    if (requires.isNotEmpty) 'requires': requires.map((r) => r.toJson()).toList(),
    if (interfaces.isNotEmpty) 'interfaces': interfaces,
  };

  String toCanonical() => canonicalJson(toJson());

  static Manifest fromJson(Map<String, Object?> j) {
    T get<T>(String k) {
      final v = j[k];
      if (v is! T) throw ManifestError('manifest field "$k" missing or of the wrong type');
      return v;
    }

    List<String> strings(String k) =>
        j[k] == null ? const [] : (get<List>(k)).map((e) => e as String).toList();
    const allowed = {
      'name',
      'version',
      'kind',
      'language',
      'types',
      'functions',
      'draws',
      'picks',
      'requires',
      'interfaces',
    };
    for (final k in j.keys) {
      if (!allowed.contains(k)) throw ManifestError('unknown manifest field "$k"');
    }
    PackageKind kind;
    PackageLanguage lang;
    try {
      kind = PackageKind.values.byName(get<String>('kind'));
      lang = PackageLanguage.values.byName(get<String>('language'));
    } on ArgumentError {
      throw ManifestError('kind is logic, ui or helper; language is wasm');
    }
    return Manifest(
      name: get<String>('name'),
      version: Version.parse(get<String>('version')),
      kind: kind,
      language: lang,
      types: strings('types'),
      functions: j['functions'] == null
          ? const []
          : get<List>('functions').map((f) {
              final m = (f as Map).cast<String, Object?>();
              return FunctionDecl(
                m['name'] as String,
                (m['params'] as List).map((t) => ValueType(t as String)).toList(),
                (m['results'] as List).map((t) => ValueType(t as String)).toList(),
              );
            }).toList(),
      draws: j['draws'] as String?,
      picks: j['picks'] as String?,
      requires: j['requires'] == null
          ? const []
          : get<List>('requires').map((r) {
              final m = (r as Map).cast<String, Object?>();
              return Requirement(m['name'] as String, Version.parse(m['min'] as String));
            }).toList(),
      interfaces: strings('interfaces'),
    );
  }
}
