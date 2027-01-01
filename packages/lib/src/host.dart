/// The package host: the third channel of the GLP virtual machine, beside the
/// screen and the network.  The VM asks it to call a function of a logic
/// package, named in the program's own text by name and hash, `name@hash`
/// (the pins of the program's package map, printed into its functions file);
/// the host finds the package by its hash in the device's store, runs the
/// function in a fresh instance with a fixed amount of fuel, and returns its
/// value or fails, the same on every device.  One host serves every program
/// on the device: two programs that pin two versions of a package call two
/// hashes.
library;

import 'dart:convert';
import 'dart:typed_data';

import 'package_map.dart';
import 'manifest.dart';
import 'package.dart';
import 'profile.dart';
import 'store.dart';
import 'wasm/interpreter.dart';
import 'wasm/module.dart';
import 'wasm/numeric.dart';

/// A call that has no value: the arguments are not of the declared types,
/// the package traps, or the fuel runs out.  The GLP kernel turns it into an
/// abort.
class PackageCallError implements Exception {
  final String message;
  PackageCallError(this.message);
  @override
  String toString() => 'PackageCallError: $message';
}

/// The settings the core fixes for every logic package, so that a call costs
/// and does the same everywhere; they belong to the core version that the
/// package map names.
class CoreSettings {
  final int fuelPerCall;
  final int maxPages;
  final int maxCallDepth;
  const CoreSettings({this.fuelPerCall = 50000000, this.maxPages = 256, this.maxCallDepth = 1000});
  static const v1 = CoreSettings();
}

class _Loaded {
  final Manifest manifest;
  final WasmModule module;
  _Loaded(this.manifest, this.module);
}

class PackageHost {
  final PackageStore store;

  /// A program's package map, where the host serves one program and calls
  /// may name a package by its name alone (a test, the REPL); null for the
  /// device's host, which takes only `name@hash`.
  final PackageMap? map;
  final CoreSettings settings;
  final Map<String, _Loaded> _loaded = {};

  /// The core version this host implements.
  static const coreVersion = '1';

  PackageHost(this.store, this.map, {this.settings = CoreSettings.v1}) {
    final m = map;
    if (m != null) checkMap(store, m);
  }

  /// Refuses a program whose package map is of another core, or pins a
  /// package the store does not hold: a program runs only where every
  /// package it pins is installed.
  static void checkMap(PackageStore store, PackageMap map) {
    if (map.core != coreVersion) {
      throw PackageCallError(
        'the program was compiled for core ${map.core}; this is core $coreVersion',
      );
    }
    final missing = map.packages.where((p) => !store.has(p.hash)).map((p) => p.name).toList();
    if (missing.isNotEmpty) {
      throw PackageCallError('packages not installed: ${missing.join(', ')}');
    }
  }

  /// The reference of [pin] in a program's text.
  static String ref(String name, String hash) => '$name@$hash';

  _Loaded _load(String package) {
    final cached = _loaded[package];
    if (cached != null) return cached;
    final at = package.indexOf('@');
    final String name, hash;
    Version? version;
    if (at >= 0) {
      name = package.substring(0, at);
      hash = package.substring(at + 1);
    } else {
      final pin = map?[package];
      if (pin == null) {
        throw PackageCallError(map == null
            ? '$package names no hash'
            : '$package is not in the program\'s package map');
      }
      name = package;
      hash = pin.hash;
      version = pin.version;
    }
    if (!store.has(hash)) throw PackageCallError('package $name is not installed ($hash)');
    final Package p;
    try {
      p = store.get(hash);
    } on StoreError catch (e) {
      throw PackageCallError(e.message);
    }
    if (p.manifest.name != name || (version != null && p.manifest.version != version)) {
      throw PackageCallError('package $hash is not $name${version == null ? '' : ' $version'}');
    }
    if (p.manifest.kind != PackageKind.logic) throw PackageCallError('$name is not a logic package');
    final l = _Loaded(p.manifest, checkProfile(p.manifest, p.code));
    return _loaded[package] = l;
  }

  /// Calls [function] of the logic package [package] with [args]: an `int`
  /// for an `Integer`, a `double` for a `Real`, a `String` for a `String` or
  /// a declared type.  Returns one Dart value for each declared result.
  List<Object> call(String package, String function, List<Object> args) {
    final l = _load(package);
    final decl = l.manifest.functions.where((f) => f.name == function).firstOrNull;
    if (decl == null) throw PackageCallError('$package has no function $function');
    // A logic package's function is pure, its value fixed by its arguments, so
    // a value once computed is kept: the platform asks the same call many
    // times, once for each role that checks a condition.  A call with no
    // value is not kept, and fails again the same way.
    final key = jsonEncode([package, function, args]);
    final hit = _cache.remove(key);
    if (hit != null) {
      _cache[key] = hit;
      lastCached = true;
      return hit;
    }
    final r = callIn(l.module, decl, args, settings);
    lastFuel = r.fuel;
    lastCached = false;
    _cache[key] = r.values;
    if (_cache.length > cacheSize) _cache.remove(_cache.keys.first);
    return r.values;
  }

  /// The values kept, the most recently used last.
  final Map<String, List<Object>> _cache = {};

  /// How many values are kept.
  static const cacheSize = 4096;

  /// The fuel the last call spent, and whether its value was kept from before.
  int lastFuel = 0;
  bool lastCached = false;
}

/// Runs [decl] of [module] in a fresh instance: no state survives from one
/// call to the next, so a call's value depends on its arguments alone.
({List<Object> values, int fuel}) callIn(
  WasmModule module,
  FunctionDecl decl,
  List<Object> args,
  CoreSettings settings,
) {
  if (args.length != decl.params.length) {
    throw PackageCallError('${decl.name} takes ${decl.params.length} arguments');
  }
  try {
    final inst = WasmInstance.instantiate(
      module,
      maxPages: settings.maxPages,
      maxCallDepth: settings.maxCallDepth,
      fuel: settings.fuelPerCall,
    );
    final raw = <int>[];
    var fuel = settings.fuelPerCall;
    for (var i = 0; i < args.length; i++) {
      final t = decl.params[i];
      final a = args[i];
      switch (t.name) {
        case 'Integer':
          if (a is! int) {
            throw PackageCallError('argument ${i + 1} of ${decl.name} is not an integer');
          }
          raw.add(a);
          break;
        case 'Real':
          if (a is! double) {
            throw PackageCallError('argument ${i + 1} of ${decl.name} is not a real');
          }
          raw.add(f64RawBits(a));
          break;
        default:
          if (a is! String) {
            throw PackageCallError('argument ${i + 1} of ${decl.name} is not a string');
          }
          final bytes = utf8.encode(a);
          final ptr = inst.invoke('gpm_alloc', [bytes.length], fuel: fuel).single;
          fuel -= inst.fuelUsed;
          _write(inst, ptr, bytes);
          raw
            ..add(ptr)
            ..add(bytes.length);
      }
    }
    final out = inst.invoke(decl.name, raw, fuel: fuel);
    final spent = settings.fuelPerCall - fuel + inst.fuelUsed;
    final results = <Object>[];
    for (var i = 0; i < decl.results.length; i++) {
      final t = decl.results[i];
      switch (t.name) {
        case 'Integer':
          results.add(out[i]);
          break;
        case 'Real':
          final v = f64Value(out[i]);
          if (!v.isFinite) {
            throw PackageCallError('${decl.name} gave ${v.isNaN ? 'no number' : 'an infinity'}');
          }
          results.add(v);
          break;
        default:
          results.add(readText(inst, out[i]));
      }
    }
    return (values: results, fuel: spent);
  } on WasmTrap catch (e) {
    throw PackageCallError('${decl.name}: ${e.message}');
  }
}

void _write(WasmInstance inst, int ptr, List<int> bytes) {
  final p = u32(ptr);
  if (p + bytes.length > inst.memory.length) throw WasmTrap('gpm_alloc gave memory out of bounds');
  inst.memory.setRange(p, p + bytes.length, bytes);
}

/// The text a packed result names (address times 2^32 plus length).
String readText(WasmInstance inst, int packed) {
  final ptr = (packed >> 32) & 0xFFFFFFFF;
  final len = packed & 0xFFFFFFFF;
  if (ptr + len > inst.memory.length) throw WasmTrap('result text out of bounds');
  try {
    return utf8.decode(Uint8List.sublistView(inst.memory, ptr, ptr + len));
  } on FormatException {
    throw WasmTrap('result text is not UTF-8');
  }
}

/// Places [s] in [inst]'s memory by its `gpm_alloc`; returns its address.
int placeText(WasmInstance inst, String s, int fuel) {
  final bytes = utf8.encode(s);
  final ptr = inst.invoke('gpm_alloc', [bytes.length], fuel: fuel).single;
  _write(inst, ptr, bytes);
  return ptr;
}
