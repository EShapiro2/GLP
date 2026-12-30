/// Helper types and operations for madGLP
///
/// Provides Globalize and Localize operations as specified in
/// IGLP Definitions Globalize and Localize.
///
/// These operations transform terms between local and global representations
/// for inter-agent communication.
library;

import 'package:glp_runtime/runtime/terms.dart';
import 'package:glp_runtime/runtime/heap_fcp.dart' show HeapCell;
import 'package:glp_runtime/runtime/saved_state.dart';
import 'global_send.dart';
import 'global_writers_table.dart';
import 'imported_writer_records.dart';

/// Type of global variable name
enum GlobalNameType {
  /// `_w(p, i)` - writer globalized at p
  writer,

  /// `_r(p, i)` - reader globalized at p
  reader,
}

/// Global variable name: `_w(p, e, i)` or `_r(p, e, i)`, where p is the
/// allocating agent, the link's anchor, e the incarnation of p at the allocation
/// and i the index p allocated (IGLP db0a117, Definition "Global Variable
/// Name").  A name's incarnation is fixed: "a name of p allocated in one incarnation is
/// allocated again in no later one" (Termination and Restart), so names are
/// unique across p's crashes, whose restarts open new incarnations.  The
/// serializer is `_w(p, 0, 0)`, "of incarnation 0 and of every incarnation of p"
/// (Definition "Index-0 Serializer").  To a program a name is the 2-ary
/// structure `'_w'(P, I)` or `'_r'(P, I)`, the incarnation not at issue ([toStruct];
/// "Where the incarnation is not at issue we write _w(p, i) for _w(p, e_p, i)").
///
/// See: IGLP Definition Global Variable Name (app:global-variable-names)
class GlobalName {
  final GlobalNameType type;
  final String agent;
  final int incarnation;
  final int index;

  GlobalName(this.type, this.agent, this.incarnation, this.index);

  /// Create a writer global name `_w(agent, incarnation, index)`.  [incarnation] is the
  /// anchor's incarnation at the allocation; where not given, 0 for the serializer,
  /// index 0, and 1 otherwise, the incarnation of every agent at its first start,
  /// which an agent that never crashed is in still (Definition "Incarnation").
  GlobalName.writer(this.agent, this.index, {int? incarnation})
      : type = GlobalNameType.writer,
        incarnation = incarnation ?? (index == 0 ? 0 : 1);

  /// Create a reader global name `_r(agent, incarnation, index)`; [incarnation] as
  /// [GlobalName.writer] takes it.
  GlobalName.reader(this.agent, this.index, {int? incarnation})
      : type = GlobalNameType.reader,
        incarnation = incarnation ?? (index == 0 ? 0 : 1);

  bool get isWriter => type == GlobalNameType.writer;
  bool get isReader => type == GlobalNameType.reader;

  /// Whether this is the serializer name `_w(p, 0, 0)`.
  bool get isSerializer => isWriter && index == 0;

  @override
  String toString() => type == GlobalNameType.writer
      ? '_w($agent, $incarnation, $index)'
      : '_r($agent, $incarnation, $index)';

  @override
  bool operator ==(Object other) =>
      other is GlobalName &&
      type == other.type &&
      agent == other.agent &&
      incarnation == other.incarnation &&
      index == other.index;

  @override
  int get hashCode => Object.hash(type, agent, incarnation, index);

  /// The name [t] stands for, a global name in the place of a variable.  A
  /// structure `'_w'(P, I)` or `'_r'(P, I)` presents no such name: it is a
  /// program's term (IGLP madglp-spec.tex:17, at IGLP 1e01638).
  static GlobalName fromTerm(GlobalNameTerm t) => t.isReader
      ? GlobalName.reader(t.agent, t.index, incarnation: t.incarnation)
      : GlobalName.writer(t.agent, t.index, incarnation: t.incarnation);

  /// This name in the place of a variable, as Globalize puts it in T↑.
  GlobalNameTerm toTerm() => GlobalNameTerm(
      isReader: isReader, agent: agent, incarnation: incarnation, index: index);

  /// This name as the 3-ary structure a program sees, `'_w'(P, E, I)` or
  /// `'_r'(P, E, I)`, "the functor giving the polarity, the first argument
  /// the anchor, the second its incarnation and the third the index" (IGLP
  /// cec4682, "Global Variable Names"; the GLP paper 07835e1,
  /// appendix-guards.tex, "Held links": `GlobalName ::= '_r'(Key, Integer,
  /// Integer) ; '_w'(Key, Integer, Integer)`).
  StructTerm toStruct() => StructTerm(isWriter ? '_w' : '_r',
      [ConstTerm(agent), ConstTerm(incarnation), ConstTerm(index)]);

  /// The name of the other polarity, the paired end's: `_r(p, e, i)` for
  /// `_w(p, e, i)` and the converse.
  GlobalName get paired => GlobalName(
      isWriter ? GlobalNameType.reader : GlobalNameType.writer,
      agent,
      incarnation,
      index);

  /// Write this name into an agent's saved state.
  void save(StateWriter w) {
    w.boolean(isWriter);
    w.str(agent);
    w.uint(incarnation);
    w.uint(index);
  }

  /// A name [save] wrote.
  static GlobalName restore(StateReader r) {
    final isWriter = r.boolean();
    final agent = r.str();
    final incarnation = r.uint();
    final index = r.uint();
    return isWriter
        ? GlobalName.writer(agent, index, incarnation: incarnation)
        : GlobalName.reader(agent, index, incarnation: incarnation);
  }
}

/// Information needed to spawn a global_send goal
///
/// Represents the goal: `global_send(readerAddr, globalName, destAgent)`
///
/// See: IGLP Definition global_send Predicate (app:global-send)
class GlobalSendSpawn {
  /// The writer address of the pair whose reader the goal watches: the key
  /// `heap.onBind` fires under when the writer is bound (see [globalize],
  /// [localize]).
  final HeapCell readerAddr;

  /// Global name identifying the link
  final GlobalName globalName;

  /// Destination agent
  final String destAgent;

  /// The incarnation of [destAgent] that the end records, or null where it
  /// records none: for a reader name anchored here, the one that the message
  /// exporting it is addressed to; for an imported writer, the one in its name.
  final int? otherIncarnation;

  /// Whether the reader was exported under the same name before
  /// ([LinkHolders.again]).
  final bool again;

  GlobalSendSpawn({
    required this.readerAddr,
    required this.globalName,
    required this.destAgent,
    int? otherIncarnation,
    this.again = false,
  }) : otherIncarnation = globalName.isWriter
            ? globalName.incarnation
            : otherIncarnation;

  @override
  String toString() =>
      'GlobalSendSpawn(reader=$readerAddr, name=$globalName, dest=$destAgent)';
}

/// A variable reference in a term (for globalize/localize)
///
/// Represents either a writer (addr) or reader (addr with isReader=true).
/// Always carries both writer and reader addresses of the pair.
class TermVar {
  final HeapCell addr;
  final bool isReader;

  /// Writer address of the variable pair
  final HeapCell writerAddr;

  /// Reader address of the variable pair
  final HeapCell readerAddr;

  /// Create a writer variable reference
  TermVar.writer(this.addr, {required this.readerAddr})
      : isReader = false,
        writerAddr = addr;

  /// Create a reader variable reference
  TermVar.reader(this.addr, {required this.writerAddr})
      : isReader = true,
        readerAddr = addr;

  bool get isWriter => !isReader;

  @override
  String toString() => isReader
      ? 'TermVar.reader($addr, writer=$writerAddr)'
      : 'TermVar.writer($addr, reader=$readerAddr)';
}

/// Result of a Globalize operation
///
/// See: IGLP Definition Globalize
class GlobalizeResult {
  /// Global names substituted for variables, in order of occurrence
  final List<GlobalName> globalNames;

  /// Spawns needed for reader variables
  final List<GlobalSendSpawn> spawns;

  /// Reader names forwarded under their original anchor (Definition Globalize,
  /// case 3): the LocalizeEntry was removed and no goal spawned.
  /// The caller records these so a later value arriving for the name is
  /// dropped as stale, not held as early.
  final List<GlobalName> forwardedNames;

  /// Imported writers forwarded under their original anchor (Definition
  /// Globalize, case 4): the record was removed and the original name `_w(o,k)`
  /// emitted. The caller removes each record's `global_send` goal — the goal is
  /// registered under the record's writer address — so the exporting agent
  /// leaves the link instead of relaying its values.
  final List<ImportedWriterRecord> forwardedWriters;

  GlobalizeResult({
    required this.globalNames,
    required this.spawns,
    this.forwardedNames = const [],
    this.forwardedWriters = const [],
  });
}

/// The two ends of a link's pair met at one agent, and Localize joined them
/// (IGLP, Definition "Localize", cases ia and ib): in the place of [name]
/// stands an end of the agent's own pair of the writer [writerAddr].
class LinkJoin {
  /// The name that came: the writer name in case ia, the reader name in ib.
  final GlobalName name;

  /// The writer of the pair of which an end replaced [name].
  final HeapCell writerAddr;

  LinkJoin(this.name, this.writerAddr);

  @override
  String toString() => 'LinkJoin($name, writer=$writerAddr)';
}

/// A fresh variable pair created during localization
class FreshPair {
  final HeapCell writerAddr;
  final HeapCell readerAddr;

  FreshPair(this.writerAddr, this.readerAddr);

  @override
  String toString() => 'FreshPair(writer=$writerAddr, reader=$readerAddr)';
}

/// Result of a Localize operation
///
/// See: IGLP Definition Localize
class LocalizeResult {
  /// The variable pair of each global name: a fresh one, or, where the two
  /// ends of the link's pair were joined ([joins]), the pair the agent had
  final List<FreshPair> freshPairs;

  /// What to substitute in the term: writer addr or reader addr per position
  /// false = use writer (Y_q) for _w names, true = use reader (Z_q?) for _r names
  final List<bool> useReader;

  /// Spawns needed for _w(p,i) global names
  final List<GlobalSendSpawn> spawns;

  /// Requests to queue (Definition Localize, request rule): for each _r(p, i)
  /// received from a sender s ≠ p the name was forwarded, and req(_r(p,i)) is
  /// sent to the anchor p — the request is how the anchor learns the reader's
  /// current holder. Each name here is addressed to its own anchor (gn.agent).
  final List<GlobalName> requests;

  /// Requests to queue that are not held: for each _r(p, i) received from its
  /// anchor p by an agent that has forwarded the name before, "since the value
  /// may have come to q before the name, and q has dropped it then".
  final List<GlobalName> renewedRequests;

  /// The joins made.  The caller removes the callback of the goal of each, and
  /// closes the link ([MadContext]).
  final List<LinkJoin> joins;

  LocalizeResult({
    required this.freshPairs,
    required this.useReader,
    required this.spawns,
    this.requests = const [],
    this.renewedRequests = const [],
    this.joins = const [],
  });
}

/// Globalize operation
///
/// Given agent p, remote agent q, and a list of variables occurring in term T,
/// produces the globalized representation T_p↑.
///
/// Definition Globalize (IGLP, madglp.tex):
/// - Case 1. If Y is a writer: create entry (Y, q) at index i, replace with
///   _w(p, i). If p has a global_send goal that Globalize spawned for Y? and a
///   name _r(p, j), then i = j. Otherwise i is the next index. No goal is
///   spawned.
/// - Case 2. If Y? is a reader: replace with _r(p, i), spawn
///   global_send(Y?, _r(p,i), q). If p has an entry (Y, q') at an index j > 0,
///   then i = j. Otherwise i is the next index. No entry is created.
/// - Case 3. If Y? is the reader of an imported pair — its paired writer
///   carries a LocalizeEntry (Y, o, k) with anchor o — replace with the
///   original name _r(o, k) and remove the entry: the name is forwarded, no
///   goal is spawned.
/// - Case 4. If Y is the writer of an imported pair — [records] has the record
///   (Y, o, k) with anchor o — replace with the original name _w(o, k), remove
///   the record and the global_send goal watching Y?, and create no entry: the
///   name is forwarded, and p leaves the link.
///
/// So the names of the two ends of a pair that p has exported have one index.
/// [goals] has the global_send goals of p.
///
/// Returns GlobalizeResult with global names, spawn info, forwarded reader
/// names, and the forwarded imported-writer records whose goals the caller
/// must remove. Updates the GlobalWritersTable and the imported-writer records.
GlobalizeResult globalize({
  required List<TermVar> variables,
  required String localAgent,
  required int localIncarnation,
  required String remoteAgent,
  required GlobalWritersTable table,
  required ImportedWriterRecords records,
  required GlobalSendRegistry goals,
  int? remoteIncarnation,
}) {
  final globalNames = <GlobalName>[];
  final spawns = <GlobalSendSpawn>[];
  // The index of each reader exported here, by its writer.
  final spawnedAt = <HeapCell, int>{};
  final forwardedNames = <GlobalName>[];
  final forwardedWriters = <ImportedWriterRecord>[];

  for (final v in variables) {
    if (v.isWriter) {
      // Case 4 — writer of an imported pair: forward under the original name.
      // Spec: "replace Y in T_p↑ with the original name _w(o, k), remove the
      // record and the global_send goal watching Y?, and create no entry: the
      // name is forwarded, and p leaves the link." The record's presence is
      // the condition; it is removed when the value is sent, so a writer whose
      // value has already gone carries none.
      final importedWriter = records.remove(v.writerAddr);
      if (importedWriter != null) {
        globalNames.add(importedWriter.name);
        forwardedWriters.add(importedWriter);
        continue;
      }

      // Case 1 — writer: create entry, no spawn
      // Spec: "create entry (Y, q) at index i in W'_p, and replace Y in T_p↑
      //        with _w(p, i). If p has a global_send goal that Globalize
      //        spawned for Y? and a name _r(p, j), then i = j. Otherwise i is
      //        the next index."
      // Entry stores the writer address Y for later binding when value arrives.
      // A goal of Y that Localize spawned has a record, and is case 4.
      final goal = goals.getGoalFor(v.writerAddr)?.globalName;
      final index = table.addGlobalizeEntry(v.writerAddr, remoteAgent,
          holderIncarnation: remoteIncarnation,
          at: spawnedAt[v.writerAddr] ??
              (goal != null && goal.isReader ? goal.index : null));
      globalNames.add(GlobalName.writer(localAgent, index, incarnation: localIncarnation));
      continue;
    }

    // Case 3 — reader of an imported pair: forward under the original name.
    // Spec: "replace Y? with the original name _r(o, k) and remove the entry:
    // the name is forwarded, and no goal is spawned." The entry's presence
    // implies the reader is unbound — applying the incoming value removes it.
    final imported = table.findLocalizeEntryByWriter(v.writerAddr);
    if (imported != null) {
      final original = imported.name;
      table.removeLocalizeEntry(original);
      globalNames.add(original);
      forwardedNames.add(original);
      continue;
    }

    // Case 2 — reader: spawn global_send, no entry
    // Spec: "replace Y? in T_p↑ with _r(p, i), and spawn goal
    //        global_send(Y?, _r(p,i), q) into p's resolvent. If p has an entry
    //        (Y, q') at an index j > 0, then i = j. Otherwise i is the next
    //        index."
    final at = table.indexOfWriter(v.writerAddr);
    final index = at ?? table.allocateIndex();
    spawnedAt[v.writerAddr] = index;
    final globalName = GlobalName.reader(localAgent, index, incarnation: localIncarnation);
    globalNames.add(globalName);

    // Spawn global_send(Y?, _r(p,i), q)
    // Note: GlobalSendSpawn.readerAddr is used as the key for heap.onBind(),
    // which is indexed by *writer* address. We pass writerAddr so the
    // callback fires when bindVariable is called on Y.
    spawns.add(GlobalSendSpawn(
      readerAddr: v.writerAddr,
      globalName: globalName,
      destAgent: remoteAgent,
      otherIncarnation: remoteIncarnation,
      again: at != null && table.lookupByIndex(at)!.readerReturned,
    ));
  }

  return GlobalizeResult(
    globalNames: globalNames,
    spawns: spawns,
    forwardedNames: forwardedNames,
    forwardedWriters: forwardedWriters,
  );
}

/// Localize operation
///
/// Given agent q, remote agent p, and a list of global names from term T_p↑,
/// produces the localized representation T_q↓.
///
/// Definition Localize (IGLP, madglp.tex):
/// - If _w(p, i): create fresh pair (Y_q, Y_q?), replace with Y_q (writer),
///   add the record (Y_q, p, i) to U'_q, and spawn global_send(Y_q?, _w(p,i),
///   p). No entry is created.
/// - If _r(p, i): create fresh pair (Z_q, Z_q?), add entry (Z_q, p, i),
///   replace with Z_q? (reader). No goal is spawned. If the sending agent
///   [fromAgent] is not p, the name was forwarded, and req(_r(p,i)) is added
///   to the result's requests, addressed to the anchor p.  If it is p, and q
///   has forwarded the name before ([forwardedBefore]), the same request is
///   made, and is not held.
///
/// "If the other end of the link's pair is at q, then in place of these two
/// cases q joins the two ends, and creates no pair":
/// - (ia) If _w(p, i), and q has the entry (Z, p, i), or q = p and p has an
///   entry (Z, s) at index i: replace with Z, and remove the entry.
/// - (ib) If _r(p, i), and q has the goal global_send(V?, _w(p,i), p), or q = p
///   and p has a goal global_send(V?, _r(p,i), s): replace with V?, and remove
///   the goal and the record of the link, if there is one.
/// [goals] has the global_send goals of q; a goal of this same localization is
/// taken out of the result's spawns.
///
/// Returns LocalizeResult with fresh pairs, usage info, spawn info, and
/// requests. Updates the GlobalWritersTable with entries for _r names and the
/// imported-writer records [records] with records for _w names.
///
/// The [freshAddrAllocator] function is called to allocate each fresh variable pair,
/// returning (writerAddr, readerAddr).
LocalizeResult localize({
  required List<GlobalName> globalNames,
  required String localAgent,
  required String fromAgent,
  required GlobalWritersTable table,
  required ImportedWriterRecords records,
  required GlobalSendRegistry goals,
  required int localIncarnation,
  required (HeapCell, HeapCell) Function() freshAddrAllocator,
  Set<GlobalName> forwardedBefore = const {},
}) {
  final freshPairs = <FreshPair>[];
  final useReader = <bool>[];
  final spawns = <GlobalName, GlobalSendSpawn>{};
  final requests = <GlobalName>[];
  final renewedRequests = <GlobalName>[];
  final joins = <LinkJoin>[];

  for (final gn in globalNames) {
    // Cases ia and ib: the other end is here.
    final home = gn.agent == localAgent && gn.incarnation == localIncarnation;
    HeapCell? joined;
    if (gn.isWriter) {
      if (home) {
        joined = table.lookupByIndex(gn.index)?.writerAddr;
        if (joined != null) table.removeGlobalizeEntry(gn.index);
      } else {
        joined = table.findByRemote(gn.paired)?.writerAddr;
        if (joined != null) table.removeLocalizeEntry(gn.paired);
      }
    } else {
      final link = home ? gn : gn.paired;
      joined = spawns.remove(link)?.readerAddr ??
          goals.removeGoalForLink(link)?.readerAddr;
      if (joined != null) {
        records.remove(joined);
        if (home) table.lookupByIndex(gn.index)?.readerReturned = true;
      }
    }
    if (joined != null) {
      freshPairs.add(FreshPair(joined, joined.pairedReader!));
      useReader.add(gn.isReader);
      joins.add(LinkJoin(gn, joined));
      continue;
    }

    // Allocate fresh pair
    final (writerAddr, readerAddr) = freshAddrAllocator();
    final pair = FreshPair(writerAddr, readerAddr);
    freshPairs.add(pair);

    if (gn.isWriter) {
      // _w(p, i): record the imported writer, spawn global_send, use writer
      // Spec: "create fresh local pair (Y_q, Y_q?), replace _w(p, i) with
      //        Y_q (the writer) in T_q↓, add the record (Y_q, p, i) to U'_q,
      //        and spawn global_send(Y_q?, _w(p,i), p)."
      //        No entry is created—the global_send goal handles outgoing communication.
      useReader.add(false); // Use Y_q (writer)

      // The record marks Y_q as the sending end of the link anchored at
      // _w(p, i): re-exporting Y_q forwards that name (Globalize case 4)
      // instead of anchoring a new link here. The anchor is gn.agent whether
      // or not the sender is the anchor — a forwarded writer keeps its name.
      // The sender is recorded too: "If the sending agent is not p, the name
      // was forwarded, and the value that goal produces is held" (Definition
      // Held Link, case 2). The hold happens at binding, long after this
      // message is gone, so the sender has to travel in the record.
      records.add(writerAddr, gn, fromAgent);

      // Spawn global_send(Y_q?, _w(p,i), p)
      // When q assigns Y_q, Y_q? becomes known, gs fires and sends value to p.
      // Note: GlobalSendSpawn.readerAddr is used as the key for heap.onBind(),
      // which is indexed by *writer* address. We pass writerAddr so the callback
      // fires when bindVariable(writerAddr, ...) is called.
      spawns[gn] = GlobalSendSpawn(
        readerAddr: writerAddr,
        globalName: gn,
        destAgent: gn.agent, // Send back to agent p who created the name
      );
    } else {
      // _r(p, i): create entry, use reader
      // Spec: "create fresh local pair (Z_q, Z_q?), allocate the next index k
      //        in W'_q, add entry (Z_q, p, i), and replace _r(p, i) with Z_q?
      //        (the reader) in T_q↓. No goal is spawned—q will receive the
      //        assignment on this link."
      table.addLocalizeEntry(writerAddr, gn);
      useReader.add(true); // Use Z_q? (reader)

      // Request rule: "If the sending agent is not p, the name was forwarded,
      // and q adds the request (req(_r(p,i)), p) to its outgoing messages —
      // the request is how the anchor p learns the reader's current holder."
      // "If the sending agent is p, and q has forwarded the name before, then
      // q adds the same request".
      if (fromAgent != gn.agent) {
        requests.add(gn);
      } else if (forwardedBefore.contains(gn)) {
        renewedRequests.add(gn);
      }
    }
  }

  return LocalizeResult(
    freshPairs: freshPairs,
    useReader: useReader,
    spawns: spawns.values.toList(),
    requests: requests,
    renewedRequests: renewedRequests,
    joins: joins,
  );
}

// ============================================================================
// Term Transformation Functions
// ============================================================================

/// Transform a term by replacing variables with their global names
///
/// Takes the original term and the GlobalizeResult from globalize().
/// Returns a new term with VarRefs replaced by [GlobalNameTerm]s, the global
/// names `_w(agent, index)` and `_r(agent, index)` in the place of variables;
/// a structure, a program's `'_w'(P, I)` among them, stays a structure.
Term globalizeTermWithResult(
  Term term,
  List<TermVar> variables,
  GlobalizeResult result,
) {
  final varToGlobalName = <HeapCell, GlobalName>{};
  for (var i = 0; i < variables.length; i++) {
    varToGlobalName[variables[i].addr] = result.globalNames[i];
  }
  return _substituteGlobalNames(term, varToGlobalName);
}

Term _substituteGlobalNames(Term term, Map<HeapCell, GlobalName> mapping) =>
    _rebuild(term, (t) {
      if (t is VarRef) {
        final gn = mapping[t.addr];
        if (gn != null) return gn.toTerm();
        return t;
      }
      return t is StructTerm ? null : t; // ConstTerm unchanged
    });

/// [term] rebuilt: each subterm for which [leafOf] gives a term replaced by
/// it, and each other subterm, a structure, rebuilt over its arguments rebuilt
/// left to right.  The walk keeps a stack of its own, a frame for each
/// structure being rebuilt: until 2026-10-02 the substitutions recursed once
/// a structure argument, and a cold call carrying a long list overflowed the
/// Dart stack at its sender's globalization and its receiver's localization.
Term _rebuild(Term term, Term? Function(Term) leafOf) {
  final first = leafOf(term);
  if (first != null) return first;
  // Each frame: a structure, and its arguments rebuilt so far.
  final frames = <(StructTerm, List<Term>)>[(term as StructTerm, <Term>[])];
  Term? built; // the structure just rebuilt, for its parent
  while (true) {
    final (source, args) = frames.last;
    if (built != null) {
      args.add(built);
      built = null;
    }
    if (args.length == source.args.length) {
      frames.removeLast();
      final s = StructTerm(source.functor, args);
      if (frames.isEmpty) return s;
      built = s;
      continue;
    }
    final arg = source.args[args.length];
    final leaf = leafOf(arg);
    if (leaf != null) {
      args.add(leaf);
    } else {
      frames.add((arg as StructTerm, <Term>[]));
    }
  }
}

/// Extract the global names from a term
///
/// Finds every [GlobalNameTerm], each a global name in the place of a
/// variable; a structure `'_w'(P, I)` or `'_r'(P, I)` is a program's term and
/// no name, and its arguments are searched as any structure's are (IGLP
/// madglp-spec.tex:17, at IGLP 1e01638: "only a variable is encoded as a
/// global name").  Until 2026-11-02 such a structure was taken for a name.
/// Returns the list of GlobalNames in order of occurrence: depth first and
/// left to right, the order Localize takes them in (Definition Localize: "For
/// each global name in T_p↑").  The walk keeps a stack of its own; until
/// 2026-10-02 it recursed once a structure argument and overflowed the Dart
/// stack on a long list.
List<GlobalName> extractGlobalNames(Term term) {
  final result = <GlobalName>[];
  final pending = <Term>[term];
  while (pending.isNotEmpty) {
    final t = pending.removeLast();
    if (t is GlobalNameTerm) {
      result.add(GlobalName.fromTerm(t));
    } else if (t is StructTerm) {
      // The first argument is met next, so it goes on the stack last.
      for (var i = t.args.length - 1; i >= 0; i--) {
        pending.add(t.args[i]);
      }
    }
  }
  return result;
}

/// Transform a term by replacing global names with local variables
///
/// Takes the globalized term and the LocalizeResult from localize().
/// Returns a new term with its [GlobalNameTerm]s replaced by VarRefs.
Term localizeTermWithResult(
  Term term,
  List<GlobalName> globalNames,
  LocalizeResult result,
) {
  final globalNameToLocal = <GlobalName, HeapCell>{};
  for (var i = 0; i < globalNames.length; i++) {
    final pair = result.freshPairs[i];
    final useReader = result.useReader[i];
    globalNameToLocal[globalNames[i]] =
        useReader ? pair.readerAddr : pair.writerAddr;
  }
  return _substituteLocalVars(term, globalNameToLocal);
}

Term _substituteLocalVars(Term term, Map<GlobalName, HeapCell> mapping) =>
    _rebuild(term, (t) {
      if (t is GlobalNameTerm) {
        final localAddr = mapping[GlobalName.fromTerm(t)];
        return localAddr != null ? VarRef(localAddr) : t;
      }
      return t is StructTerm ? null : t; // a structure, rebuilt over its arguments
    });
