// Nimrod Talmon's, from 549153f09 (nimrodtalmon/GLP-nimrod, branch app-web-relay), taken as it is (plan 5 Task 2).
/// The files of the Grassroots App in a browser (fork prototype): a browser has no file system, and the GLP engine
/// reads its programs by path, so the app's bundle is laid out in memory, at the paths the engine reads, and every
/// file the app opens is opened there ([IOOverrides.global]).  What must outlive the page, the person's key and the
/// agent's state, is kept in the browser's storage ([WebKept]).
library;

import 'dart:async';
import 'dart:convert';
import 'dart:js_interop';
import 'dart:io';
import 'dart:typed_data';

import 'package:file/memory.dart';
import 'package:flutter/services.dart' show rootBundle;
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:web/web.dart' as web;

/// The memory the files are kept in.
final MemoryFileSystem memoryFiles = MemoryFileSystem(style: FileSystemStyle.posix);

final class _MemoryOverrides extends IOOverrides {
  @override
  Directory createDirectory(String path) => memoryFiles.directory(path);
  @override
  File createFile(String path) => memoryFiles.file(path);
  @override
  Link createLink(String path) => memoryFiles.link(path);
  @override
  Directory getCurrentDirectory() => memoryFiles.currentDirectory;
  @override
  void setCurrentDirectory(String path) => memoryFiles.currentDirectory = path;
  @override
  Directory getSystemTempDirectory() => memoryFiles.systemTempDirectory;
  @override
  Future<FileStat> stat(String path) => memoryFiles.stat(path);
  @override
  FileStat statSync(String path) => memoryFiles.statSync(path);
  @override
  Future<bool> fseIdentical(String path1, String path2) => memoryFiles.identical(path1, path2);
  @override
  bool fseIdenticalSync(String path1, String path2) => memoryFiles.identicalSync(path1, path2);
  @override
  Future<FileSystemEntityType> fseGetType(String path, bool followLinks) => memoryFiles.type(path, followLinks: followLinks);
  @override
  FileSystemEntityType fseGetTypeSync(String path, bool followLinks) => memoryFiles.typeSync(path, followLinks: followLinks);
}

/// Every file of the app opened in memory, from now on.
void useMemoryFiles() {
  IOOverrides.global = _MemoryOverrides();
  memoryFiles.directory('/glp').createSync(recursive: true);
  memoryFiles.currentDirectory = '/glp';
}

/// The bundle laid out under /glp, as the phone lays it out in its Documents (glp_sources.dart): each file of the
/// manifest at its path in the tree.  Returns the root self.glp.
Future<String> layOutBundle({void Function(int done, int all)? progress}) async {
  final manifest = await rootBundle.loadString('assets/glp/manifest.txt', cache: false);
  final files = <String, String>{};
  // A server that rewrote the line ends (a Windows checkout) leaves a carriage return at each: taken off.
  for (final line in manifest.split('\n').map((l) => l.trimRight())) {
    final tab = line.indexOf('\t');
    if (tab < 0) continue;
    files[line.substring(tab + 1)] = 'assets/glp/bundle/${line.substring(0, tab)}';
  }
  var done = 0;
  await Future.wait([
    for (final e in files.entries)
      rootBundle.load(e.value).then((data) {
        final out = File('/glp/${e.key}');
        out.parent.createSync(recursive: true);
        out.writeAsBytesSync(data.buffer.asUint8List(data.offsetInBytes, data.lengthInBytes));
        progress?.call(++done, files.length);
      }),
  ]);
  return '/glp/programs/self.glp';
}

/// What the page keeps in the browser's storage, by name, as text.
class WebKept {
  /// Whose things these are, where one browser holds more than one person (the page's `?as=` name): each person's
  /// apart.
  static String scope = '';
  static String get _prefix => scope.isEmpty ? 'grassroots.' : 'grassroots.$scope.';

  static String? get(String name) {
    try {
      return web.window.localStorage.getItem('$_prefix$name');
    } catch (_) {
      return null;
    }
  }

  /// Whether it was kept: the storage may be full or refused.
  static bool set(String name, String? value) {
    try {
      if (value == null) {
        web.window.localStorage.removeItem('$_prefix$name');
      } else {
        web.window.localStorage.setItem('$_prefix$name', value);
      }
      return true;
    } catch (_) {
      return false;
    }
  }

  static Uint8List? bytes(String name) {
    final v = get(name);
    return v == null ? null : base64Decode(v);
  }

  static bool setBytes(String name, Uint8List? b) => set(name, b == null ? null : base64Encode(b));

  /// Forget everything kept: a new person at the next start.
  static void clear() {
    try {
      final s = web.window.localStorage;
      for (var i = s.length - 1; i >= 0; i--) {
        final k = s.key(i);
        if (k != null && k.startsWith(_prefix)) s.removeItem(k);
      }
    } catch (_) {}
  }
}

/// The browser's database, for what is too large for its storage (the agent's state and program, megabytes): one
/// table of bytes by name.
class WebBlobs {
  static web.IDBDatabase? _db;

  static Future<web.IDBDatabase> _open() async {
    final d = _db;
    if (d != null) return d;
    final done = Completer<web.IDBDatabase>();
    final req = web.window.indexedDB.open('grassroots', 1);
    req.onupgradeneeded = ((web.Event _) {
      final db = req.result as web.IDBDatabase;
      if (!db.objectStoreNames.contains('kv')) db.createObjectStore('kv');
    }).toJS;
    req.onsuccess = ((web.Event _) => done.complete(req.result as web.IDBDatabase)).toJS;
    req.onerror = ((web.Event _) => done.completeError(StateError('the browser refused its database'))).toJS;
    return _db = await done.future;
  }

  static Future<T> _request<T>(web.IDBRequest req, T Function(JSAny?) read) {
    final done = Completer<T>();
    req.onsuccess = ((web.Event _) => done.complete(read(req.result))).toJS;
    req.onerror = ((web.Event _) => done.completeError(StateError('the browser refused a read or write'))).toJS;
    return done.future;
  }

  static Future<Uint8List?> get(String name) async {
    final store = (await _open()).transaction('kv'.toJS, 'readonly').objectStore('kv');
    return _request(store.get(name.toJS), (r) => r == null || r.isUndefinedOrNull ? null : (r as JSUint8Array).toDart);
  }

  static Future<void> put(String name, Uint8List? bytes) async {
    final store = (await _open()).transaction('kv'.toJS, 'readwrite').objectStore('kv');
    await _request(bytes == null ? store.delete(name.toJS) : store.put(bytes.toJS, name.toJS), (_) => null);
  }

  /// Forget every name that starts with [prefix].
  static Future<void> clear(String prefix) async {
    final store = (await _open()).transaction('kv'.toJS, 'readwrite').objectStore('kv');
    final keys = await _request(store.getAllKeys(), (r) => (r as JSArray<JSAny?>).toDart);
    for (final k in keys) {
      final name = (k as JSString).toDart;
      if (name.startsWith(prefix)) await _request(store.delete(k), (_) => null);
    }
  }
}

/// Start over, `?new`: forget everything this page's person kept, in the browser's storage, the seed and the
/// known peers ([WebKept.clear]), and in its database, the agent's state and the layer's queue
/// ([WebStateStore.forget]).  Since Task 10c (2026-12-18): called before the layer opens (main_web.dart), so that
/// the layer, under the new seed, never loads the queue another person kept ("grassroots.queue holds the queue
/// of …").
Future<void> startOver() async {
  WebKept.clear();
  await WebStateStore.forget();
}

/// The agent's store in a browser: the agent's state in the browser's storage ([WebKept]), written at once, and its
/// key pair and program in a [FileAgentStateStore] in memory, each file it writes copied to the browser's database,
/// and copied back at the next start ([open]).
///
/// Since Task 10h (2026-12-19): the state is kept in the browser's storage, which a page writes at once, and not in
/// its database.  The state is saved when the page is hidden or left (main_web.dart; IGLP d70ec2e, Implementation
/// Notes, "Persistence": "when the application goes to the background, which the platform announces before it may
/// kill the application, and at no other time"), and a reload or a closed tab ends the page in the task that
/// announced it: the database's write of the state, begun then, never finished, while the running mark was cleared,
/// so the next start was a first start (device run 6, R2; task-10h-report.md).  A save now completes once the
/// state is kept and fails where the storage refuses it ([AgentStateStore.save]).  Was: "a [FileAgentStateStore] in
/// memory, each file it writes copied to the browser's database, and copied back at the next start ([open])", the
/// state among those files.
class WebStateStore implements AgentStateStore {
  final FileAgentStateStore _files;
  static const _path = '/state/agent';
  static const _suffixes = ['.key', '.program'];
  static const _state = 'state';

  WebStateStore._(this._files);

  static String get _scope => WebKept._prefix;

  /// The store, with what the browser kept laid out again.
  ///
  /// Since Task 10h, fix round 1 (2026-12-19): a state kept in the database, `<scope>state`, the form before Task
  /// 10h, which nothing now writes, is refused loudly: the store does not open, and the page says so, rather than
  /// the agent starting afresh as if it had none.  It is not converted (Dan: "ALWAYS BREAK FAST"); `?new` forgets it
  /// ([forget]).
  static Future<WebStateStore> open() async {
    if (await WebBlobs.get('${_scope}state') != null) {
      throw StateError('this browser keeps the agent\'s state in the form before 2026-12-19, in its database, which '
          'is no longer read; open the page with ?new to start over');
    }
    for (final s in _suffixes) {
      Uint8List? b;
      try {
        b = await WebBlobs.get('${_scope}state$s');
      } catch (_) {}
      if (b == null) continue;
      final f = File('$_path$s');
      f.parent.createSync(recursive: true);
      f.writeAsBytesSync(b);
    }
    return WebStateStore._(FileAgentStateStore(_path));
  }

  /// Forget the agent's state: a new person at the next start.
  static Future<void> forget() {
    WebKept.set(_state, null);
    return WebBlobs.clear(_scope);
  }

  /// The file copied to the database, completing once the database has kept it ([AgentStateStore.saveKeyPair],
  /// [AgentStateStore.saveProgram]: "Completes once it is kept").  Since Task 10h (2026-12-19), awaited.  Was: "not
  /// awaited, so that a save the page makes as it is left reaches the running mark before the page goes (the
  /// database finishes a write begun)"; a page that ends finishes no write begun (task-10h-report.md).
  Future<void> _keep(String s) {
    final f = File('$_path$s');
    return WebBlobs.put('${_scope}state$s', f.existsSync() ? f.readAsBytesSync() : null);
  }

  /// The state last saved, from the browser's storage.
  @override
  Future<Uint8List?> load() async => WebKept.bytes(_state);

  /// The state written to the browser's storage at once, so that it is kept by the time the save completes, in the
  /// task that announced the page's end; where the storage refuses it (full, or refused), the save fails and the
  /// state saved before it stands, and the runtime does not clear the running mark (IGLP db0a117, "Persistence",
  /// Failure: "If the save fails, the store keeps the state saved before it, and the runtime reports the failure").
  @override
  Future<void> save(Uint8List state) async {
    if (!WebKept.setBytes(_state, state)) {
      throw StateError('the browser\'s storage refused the agent\'s state (${state.length} bytes)');
    }
  }

  @override
  Future<AgentKeyPair?> loadKeyPair() => _files.loadKeyPair();
  @override
  Future<void> saveKeyPair(AgentKeyPair keyPair) async {
    await _files.saveKeyPair(keyPair);
    await _keep('.key');
  }

  @override
  Future<Uint8List?> loadProgram() => _files.loadProgram();
  @override
  Future<void> saveProgram(Uint8List program) async {
    await _files.saveProgram(program);
    await _keep('.program');
  }

  /// The running mark is kept in the browser's storage, written at once: a page left saves its state and clears the
  /// mark before it goes, and its next start is not taken for a crash.
  @override
  Future<bool> loadRunning() async => WebKept.get('running') == 'running';
  @override
  Future<void> saveRunning(bool running) async {
    WebKept.set('running', running ? 'running' : null);
  }
}
