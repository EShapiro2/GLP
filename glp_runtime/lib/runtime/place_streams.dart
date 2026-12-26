/// The declared places of one agent and their event streams: the runtime's
/// bookkeeping behind `declare(place(P, R, E))` and `remove(place(P))`, layer or none.
///
/// IGLP madglp-spec.tex, "A place event is bridged below the madGLP layer":
/// "the runtime assigns the tail writer of the named place's stream ... The
/// stream is fed serializer-fashion ...: the runtime retains the new tail
/// rather than closing the stream, so one declaration yields one stream however
/// many entries and exits follow.  The stream is closed, its tail assigned
/// `[]`, in exactly two cases: `remove(place(P))`, and a further declaration of
/// the same place, which supersedes the earlier one.  An event for a place
/// removed or superseded is dropped."  GLP-Spec appendix-guards.tex,
/// "Networking seam": "A further declaration of the same place supersedes the
/// earlier one and closes its stream.  `remove(place(P))` ends the declaration
/// of `P`, and does nothing where `P` is not declared."
///
/// Closing a place's stream is the runtime's and not the layer's, so it holds
/// where no layer is bound as where one is: with none, `remove(place(P))` and a
/// further declaration close the stream as ever, and only the reporting is
/// absent (GLP, 2026-10-11 12:59 UTC, "23:12" (a); IGLP
/// appendix-implementation-notes.tex, "One interface").  Until 2026-10-12 the
/// bookkeeping was MadContext's alone, kept where a layer was bound, and a
/// stream declared with none was never closed.
///
/// A nearby declaration's stream is kept by a second instance,
/// [GlpRuntime.nearbyStreams], keyed by the proximity underlay's name, `pan`
/// or `lan`: "A place event and a presence on a nearby stream are bridged
/// below the madGLP layer ... A further declaration on the same underlay
/// supersedes the earlier one; each closes the stream, as for a place" (IGLP
/// b20951d, madglp-spec.tex, Definition "Seam Predicates" and the paragraph
/// after it; GLP-Spec 210cee1, appendix-guards, "Networking seam").
library;

import 'heap_fcp.dart' show HeapCell;
import 'machine_state.dart' show GoalRef;
import 'runtime.dart';
import 'saved_state.dart';
import 'terms.dart';

class PlaceStreams {
  PlaceStreams(this._rt);

  final GlpRuntime _rt;

  /// The current tail writer of each declared place's event stream, by place
  /// name.  A place is here exactly while its declaration stands.
  final Map<String, HeapCell> _tails = {};

  /// Which declaration of each place is the standing one, incremented on every
  /// [declare], so an answer the layer returns late can be told from the
  /// declaration it answers: the tail writer moves with every event and cannot
  /// identify a declaration, this does.
  final Map<String, int> _declarations = {};

  /// The agents each standing stream was given, by `seen(K)` or
  /// `connected(K)`, and that were not taken off it since, by `gone(K)` or
  /// `lost(K)`, each K as the stream names it, in order: what the program was
  /// told, which is not what the layer has reported while an event waits.
  /// Kept with the state, so that a restart can take them off
  /// ([MadContext.takeOffPresent]; audit issue 339).
  final Map<String, Set<String>> _present = {};

  /// The agents [place]'s standing stream was given and that were not taken
  /// off it since.
  List<String> present(String place) => [...?_present[place]];

  /// Whether [place]'s standing stream was given [agent], not since taken off.
  bool isPresent(String place, String agent) =>
      _present[place]?.contains(agent) ?? false;

  /// Whether [place]'s declaration stands.
  bool isDeclared(String place) => _tails.containsKey(place);

  /// The places whose declarations stand.
  Iterable<String> get places => _tails.keys;

  /// The number of [place]'s standing declaration, as [declare] numbered it,
  /// or null where none stands.
  int? standing(String place) =>
      _tails.containsKey(place) ? _declarations[place] : null;

  /// Whether [declaration], as [declare] numbered it, is [place]'s standing one.
  bool isStanding(String place, int declaration) =>
      _tails.containsKey(place) && _declarations[place] == declaration;

  /// Declare [place], its stream growing from [streamWriter], the writer of
  /// the `E` of `declare(place(P, R, E))`; a declaration of [place] already
  /// standing is superseded and its stream closed.  Returns the number of this
  /// declaration, for [isStanding].
  int declare(String place, HeapCell streamWriter) {
    close(place);
    _tails[place] = streamWriter;
    final declaration = (_declarations[place] ?? 0) + 1;
    _declarations[place] = declaration;
    return declaration;
  }

  /// Deliver [event] on [place]'s stream, serializer-fashion: bind the current
  /// tail writer to `[event | E'?]`, retain the fresh writer as the new tail,
  /// and reactivate whatever suspended on the stream.  Returns false, having
  /// done nothing, where [place] is not declared: its event is dropped.
  bool deliver(String place, Term event) {
    final current = _tails[place];
    if (current == null) return false;
    final (freshWriter, freshReader) = _rt.heap.allocateVariable();
    _tails[place] = freshWriter;
    _wake(_rt.heap.bindVariable(
        current, StructTerm('.', [event, VarRef(freshReader)])));
    _notePresent(place, event);
    return true;
  }

  void _notePresent(String place, Term event) {
    if (event is! StructTerm || event.args.length != 1) return;
    final agent = event.args.single;
    if (agent is! ConstTerm) return;
    switch (event.functor) {
      case 'seen' || 'connected':
        (_present[place] ??= {}).add('${agent.value}');
      case 'gone' || 'lost':
        _present[place]?.remove('${agent.value}');
    }
  }

  /// Close [place]'s stream, its tail assigned `[]`, and end its declaration.
  /// Returns false, having done nothing, where [place] is not declared.
  bool close(String place) {
    final writer = _tails.remove(place);
    if (writer == null) return false;
    _present.remove(place);
    _wake(_rt.heap.bindVariable(writer, ConstTerm(nil)));
    return true;
  }

  /// Write the places declared, each with its stream's tail writer, the
  /// number of each place's standing declaration (IGLP, Implementation Notes,
  /// "Persistence": "the places ... declared"), and the agents each stream was
  /// given and that were not taken off it.
  void saveState(StateWriter w) {
    w.uint(_tails.length);
    for (final MapEntry(key: place, value: tail) in _tails.entries) {
      w.str(place);
      w.cell(tail);
    }
    w.uint(_declarations.length);
    for (final MapEntry(key: place, value: n) in _declarations.entries) {
      w.str(place);
      w.uint(n);
    }
    w.uint(_present.length);
    for (final MapEntry(key: place, value: agents) in _present.entries) {
      w.str(place);
      w.uint(agents.length);
      for (final agent in agents) {
        w.str(agent);
      }
    }
  }

  /// Read back what [saveState] wrote.
  void restoreState(StateReader r) {
    _tails.clear();
    _declarations.clear();
    for (var i = r.uint(); i > 0; i--) {
      final place = r.str();
      _tails[place] = r.cell();
    }
    for (var i = r.uint(); i > 0; i--) {
      final place = r.str();
      _declarations[place] = r.uint();
    }
    _present.clear();
    if (r.version < 9) return;
    for (var i = r.uint(); i > 0; i--) {
      final place = r.str();
      _present[place] = {for (var j = r.uint(); j > 0; j--) r.str()};
    }
  }

  void _wake(List<GoalRef> activations) {
    for (final act in activations) {
      _rt.enqueueReactivatedGoal(act);
    }
  }
}
