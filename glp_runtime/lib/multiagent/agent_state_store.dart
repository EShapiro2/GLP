/// Where an agent's local state is kept across a graceful exit of its
/// application, and its key pair and incarnation across a crash (IGLP
/// eb40e65, Definitions "Graceful Exit, Crash", "Restart" and "Restart after
/// a Crash"; Implementation Notes, "Persistence": "The agent's local state
/// survives a graceful exit of its application.  A crash erases it, and the
/// agent keeps its key pair and its incarnation.  The runtime keeps them in a
/// store the host gives it, beside the layer's queue").
///
/// The embedding application gives the agent's host its store, as it gives
/// the layer the file of its queue: a file the application names, or, in the
/// simulation and the tests, the memory of the process that outlives the
/// agent.  The host saves the state at a graceful exit of the application,
/// and at no other time, on a phone when the application goes to the
/// background ([AgentRuntime.save]; Persistence, When), and the runtime reads
/// it at a start that follows a graceful exit ([AgentRuntime.initialize]).
///
/// The store keeps the agent's key pair apart from the state: the key pair is
/// needed before the first save, the layer being instantiated with it and the
/// modules compiled for the agent certified under it (Implementation Notes,
/// "Boot"), and it outlives a crash, which erases the state; [keptKeyPair]
/// makes it once, at the first start.  It keeps the incarnation apart from
/// the state too, as a crash erases the state and not the incarnation: the
/// runtime writes it at a restart after a crash, at once, the incarnation one
/// above the one the store kept (Persistence, Restart).
///
/// The store keeps the compiled program the agent runs beside the key pair
/// (Persistence, What is saved; [StoredProgram]): a restart may load a new
/// version of the program, and where the update is refused the agent
/// restarts under the version it exited under (Graceful Exit, Crash and
/// Restart), which the store holds.  The program is kept apart from the state
/// too, as it changes only at an update, which the first save under it then
/// keeps.
library;

import 'dart:io';
import 'dart:typed_data';

import 'glp_network.dart' show PubKey;
import 'identity.dart';
import 'sure_files.dart';

/// An agent's Ed25519 key pair: its public key, and the 64-byte private key
/// of `ed25519_edwards`, the 32-byte seed followed by the public key.
typedef AgentKeyPair = ({PubKey pub, Uint8List priv});

/// The key pair [store] keeps for the agent of persona [persona], made and
/// saved at the agent's first start: "it makes the agent's key pair from a
/// seed drawn from outside the program --- the SHA-256 of the clock, the
/// device's hardware identifiers and the persona's name ... --- and keeps it
/// across restarts (Persistence), so the key pair is made once, at the
/// agent's first start" (IGLP, Implementation Notes, "Boot").  Throws where
/// the key pair cannot be kept: an agent whose key is not kept would have
/// another at its next start.
Future<AgentKeyPair> keptKeyPair(AgentStateStore store, String persona) async {
  final kept = await store.loadKeyPair();
  if (kept != null) return kept;
  final made = PersonIdentity.forPersona(persona).keyPair;
  await store.saveKeyPair(made);
  return made;
}

/// The store of one agent's saved state and key pair.
abstract class AgentStateStore {
  /// The state last saved, or null where none was.
  Future<Uint8List?> load();

  /// Save [state] in place of the state saved before it.  Completes once the
  /// state is kept; completes with an error where it is not, and then the
  /// state saved before it stands.
  Future<void> save(Uint8List state);

  /// Save [state] and [program], the program that it is the state of, in
  /// place of the two saved before them, in one step: an end of the
  /// application at any point leaves the store with the two earlier ones or
  /// with the two new ones.  So the store never has a state of a program that
  /// it does not have.  Completes once the two are kept; completes with an
  /// error where they are not, and then the two saved before them stand, or
  /// the next use of the store puts the new ones in their place.
  Future<void> saveWithProgram(Uint8List state, Uint8List program);

  /// Discard the state saved, as the runtime does at a restart after a crash
  /// (IGLP 3923073, Persistence, Restart: "The runtime then discards the
  /// saved state").  Completes once the store holds none.
  Future<void> discard();

  /// The incarnation the agent is in, as last saved, or null where none was.
  /// The store keeps it across a crash (IGLP 3923073, Persistence: "A crash
  /// erases it, and the agent keeps its key pair and its incarnation").
  Future<int?> loadIncarnation();

  /// Save the agent's [incarnation].  Completes once it is kept; completes
  /// with an error where it is not.
  Future<void> saveIncarnation(int incarnation);

  /// The agent's key pair, or null where none was saved: before its first
  /// start.
  Future<AgentKeyPair?> loadKeyPair();

  /// Save the agent's [keyPair].  Completes once it is kept; completes with
  /// an error where it is not.
  Future<void> saveKeyPair(AgentKeyPair keyPair);

  /// The compiled program the agent runs, as last saved ([StoredProgram]'s
  /// bytes), or null where none was.
  Future<Uint8List?> loadProgram();

  /// Save [program] in place of the program saved before it.  Completes once
  /// it is kept; completes with an error where it is not, and then the
  /// program saved before it stands.
  Future<void> saveProgram(Uint8List program);

  /// Whether the running mark is set: "At every start and at every
  /// resumption the runtime sets a mark, running, in the store, and the save
  /// clears it" (IGLP f0baae5, Implementation Notes, "Persistence", When).
  /// Set at a start, the application crashed since it last ran ("A start
  /// that finds the mark set follows a crash"), or a save failed ("If a save
  /// fails, the running mark stays set").  False where the store is new.
  Future<bool> loadRunning();

  /// Set the running mark, or clear it.  Completes once the mark is kept;
  /// completes with an error where it is not.
  Future<void> saveRunning(bool running);
}

/// A store in one file, which the embedding application names, the key
/// pair's file beside it, `<path>.key`, holding the 32-byte seed from which
/// the pair is made again, the program's, `<path>.program`, and the
/// incarnation's, `<path>.incarnation`, holding it in decimal.  A save writes
/// a file beside it and renames it over the file, so an end of the
/// application during the save leaves the file saved before it.  A save, the
/// running mark too, is done only when the disk keeps it through a loss of
/// power (sure_files.dart).
///
/// A save of the state with its program ([saveWithProgram]) writes the new
/// state, `<path>.next`, and then the new program, `<path>.program.new`; that
/// file is there only when both are whole.  Then it renames the two over the
/// earlier ones.  A store that finds `<path>.program.new` finishes the renames
/// before anything else ([_finish]).
class FileAgentStateStore implements AgentStateStore {
  final String path;

  FileAgentStateStore(this.path);

  File get _keyFile => File('$path.key');

  File get _programFile => File('$path.program');

  /// The incarnation: the file `<path>.incarnation`, a decimal number.
  File get _incarnationFile => File('$path.incarnation');

  /// The new program of a save of the two files, whole, with the new state in
  /// `<path>.next` or already in its place.
  File get _newProgramFile => File('$path.program.new');

  /// Whether no save of the two files is left half done by this store.
  bool _finished = false;

  /// Put the two files of a save that did not end in their places.
  Future<void> _finish() async {
    if (_finished) return;
    final program = _newProgramFile;
    if (await program.exists()) {
      final state = File('$path.next');
      if (await state.exists()) await putInPlace(state.path, path);
      await putInPlace(program.path, _programFile.path);
    }
    _finished = true;
  }

  @override
  Future<void> saveWithProgram(Uint8List state, Uint8List program) async {
    await _finish();
    final nextState = File('$path.next');
    await nextState.parent.create(recursive: true);
    await nextState.writeAsBytes(state, flush: true);
    final nextProgram = File('${_programFile.path}.next');
    await nextProgram.writeAsBytes(program, flush: true);
    _finished = false;
    await putInPlace(nextProgram.path, _newProgramFile.path);
    await _finish();
  }

  @override
  Future<void> discard() async {
    await _finish();
    final f = File(path);
    if (await f.exists()) await deleteSurely(f.path);
  }

  /// The running mark: the file `<path>.running`, which exists while the
  /// mark is set.
  File get _runningFile => File('$path.running');

  @override
  Future<bool> loadRunning() => _runningFile.exists();

  @override
  Future<void> saveRunning(bool running) async {
    final f = _runningFile;
    if (running) {
      await f.parent.create(recursive: true);
      final next = File('${f.path}.next');
      await next.writeAsString('running', flush: true);
      await putInPlace(next.path, f.path);
    } else if (await f.exists()) {
      await deleteSurely(f.path);
    }
  }

  @override
  Future<int?> loadIncarnation() async {
    final f = _incarnationFile;
    if (!await f.exists()) return null;
    final text = (await f.readAsString()).trim();
    final incarnation = int.tryParse(text);
    if (incarnation == null || incarnation < 1) {
      throw StateError('${f.path} holds "$text", and an agent\'s incarnation '
          'is kept as an integer of 1 or more');
    }
    return incarnation;
  }

  @override
  Future<void> saveIncarnation(int incarnation) async {
    final f = _incarnationFile;
    await f.parent.create(recursive: true);
    final next = File('${f.path}.next');
    await next.writeAsString('$incarnation', flush: true);
    await putInPlace(next.path, f.path);
  }

  @override
  Future<Uint8List?> loadProgram() async {
    await _finish();
    final f = _programFile;
    if (!await f.exists()) return null;
    return f.readAsBytes();
  }

  @override
  Future<void> saveProgram(Uint8List program) async {
    await _finish();
    final f = _programFile;
    await f.parent.create(recursive: true);
    final next = File('${f.path}.next');
    await next.writeAsBytes(program, flush: true);
    await putInPlace(next.path, f.path);
  }

  @override
  Future<Uint8List?> load() async {
    await _finish();
    final f = File(path);
    if (!await f.exists()) return null;
    return f.readAsBytes();
  }

  @override
  Future<void> save(Uint8List state) async {
    await _finish();
    final next = File('$path.next');
    // The directory the application names may not exist before the agent's
    // first save, as on a phone at its first launch.
    await next.parent.create(recursive: true);
    await next.writeAsBytes(state, flush: true);
    await putInPlace(next.path, path);
  }

  @override
  Future<AgentKeyPair?> loadKeyPair() async {
    final f = _keyFile;
    if (!await f.exists()) return null;
    final seed = await f.readAsBytes();
    if (seed.length != 32) {
      throw StateError('${f.path} holds ${seed.length} bytes, and an '
          'agent\'s key pair is kept as its 32-byte seed');
    }
    return PersonIdentity.fromSeed(seed).keyPair;
  }

  @override
  Future<void> saveKeyPair(AgentKeyPair keyPair) async {
    await _keyFile.parent.create(recursive: true);
    final next = File('${_keyFile.path}.next');
    await next.writeAsBytes(Uint8List.sublistView(keyPair.priv, 0, 32),
        flush: true);
    await putInPlace(next.path, _keyFile.path);
  }
}

/// A store in the memory of the process, which outlives the agents it hosts:
/// the simulation's and the tests'.  [failNextSaves] makes the next saves fail,
/// as a full disc does.
class MemoryAgentStateStore implements AgentStateStore {
  Uint8List? _state;

  /// The number of saves still to fail.
  int failNextSaves = 0;

  /// The number of saves kept.
  int saves = 0;

  AgentKeyPair? _keyPair;

  Uint8List? _program;

  /// The number of programs saved.
  int programSaves = 0;

  @override
  Future<void> discard() async => _state = null;

  /// The running mark ([loadRunning]).
  bool running = false;

  /// The incarnation kept ([loadIncarnation]).
  int? incarnation;

  /// The number of incarnations saved.
  int incarnationSaves = 0;

  @override
  Future<int?> loadIncarnation() async => incarnation;

  @override
  Future<void> saveIncarnation(int incarnation) async {
    this.incarnation = incarnation;
    incarnationSaves++;
  }

  @override
  Future<bool> loadRunning() async => running;

  @override
  Future<void> saveRunning(bool running) async => this.running = running;

  @override
  Future<Uint8List?> loadProgram() async => _program;

  @override
  Future<void> saveProgram(Uint8List program) async {
    _program = Uint8List.fromList(program);
    programSaves++;
  }

  @override
  Future<AgentKeyPair?> loadKeyPair() async => _keyPair;

  @override
  Future<void> saveKeyPair(AgentKeyPair keyPair) async => _keyPair = keyPair;

  @override
  Future<Uint8List?> load() async => _state;

  @override
  Future<void> save(Uint8List state) async {
    if (failNextSaves > 0) {
      failNextSaves--;
      throw const FileSystemException('the state was not kept');
    }
    _state = Uint8List.fromList(state);
    saves++;
  }

  @override
  Future<void> saveWithProgram(Uint8List state, Uint8List program) async {
    await save(state);
    await saveProgram(program);
  }
}
