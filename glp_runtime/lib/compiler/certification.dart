/// The OS-privileged refusal (SGSG, Section 3 "What the super-app grants a
/// mini-app" and Section 6.1 G1; IGLP code format §Program Artefact): the
/// compiler certifies no program that calls a system predicate or kernel
/// reaching the network or the person, so a certified module reaches them only
/// through variables its host gives it.
///
/// The decision is by reachability in the flat, pruned program — the linked
/// program restricted to the procedures reachable from its exported entry
/// points — and not by names in source text, so that a wrapper does not pass:
/// a procedure whose body names a privileged predicate or kernel is itself
/// privileged, and so is any procedure that calls it. The root `self.glp`'s
/// own clauses, the seam predicates among them, are part of every flat
/// program, renamed under the empty path, and are closed over with the rest;
/// a root-scope predicate such as `send_to_user/1` is refused under the name
/// the flat program calls it by, `:send_to_user/1`, and named as the source
/// writes it.
library;

import 'ast.dart';
import 'lexer.dart';
import 'parser.dart';
import '../analysis/type_checker/root_scope.dart' show rootRenamed;

/// The body kernels that reach the network or the person (IGLP Cowork,
/// 2026-09-08; GLP-Spec appendix-guards, the Network and I/O kernel rows).
/// '_declare' and '_remove' since 2026-11-03 (GLP-Spec 1ce0263, IGLP 3b736bb), in place of the five kernels of place_declare/3, place_remove/1, trust_declare/2, peer_declare/1 and address_declare/2: the system predicates of the networking layer and the kernels beneath them are OS-privileged (GSG, Section 3); peer_app/2 and '_peer_app' since 2026-11-07, a fifth system predicate of the networking layer (GLP-Spec 5fab8ac, its catalogue row naming the networking layer); self_app/2 and '_self_app' since 2026-11-09 (GLP-Spec cce13ce, its catalogue row naming the platform); punch_webrtc/3, a sixth seam predicate of the networking layer, and the two kernels beneath it, '_webrtc_card' and '_punch_webrtc', since 2026-12-03 (as proposed in docs/superpowers/papers/2026-12-03-webrtc-glp-spec-iglp.md §1.3-1.4, §2.1), its root helpers webrtc_made/4 and webrtc_theirs/2 privileged by closure; retire/1 and '_retire', which take a peer off the networking layer's known peers (IGLP 75e7baa, Definition "Retire an Agent").
const Set<String> privilegedKernels = {
  '_send/3',
  '_output/1',
  '_peer_address/2',
  '_peer_app/2',
  '_self_app/2',
  '_punch_udp/1',
  '_webrtc_card/2',
  '_punch_webrtc/2',
  '_declare/1',
  '_remove/1',
  '_retire/1',
  '_authorise_link/2',
};

/// The system predicates named as OS-privileged (SGSG's request; the
/// catalogue's seam rows), by the names the flat program calls them by. The
/// closure over the root clauses below finds these again from the kernels; they
/// are listed so the refusal is by specification and not only by the clauses
/// that happen to stand in the root today.  The person's is `send_to_user/1`,
/// the catalogue's name (GLP-Spec 0c92c11; GLP #3 Cowork, 2026-10-04 09:14
/// UTC); until 2026-10-04 the list also named `send_to_person/1`, which the
/// root does not define.
const Set<String> privilegedPredicates = {
  'send_to_net/1',
  'send_to_user/1',
  'peer_address/2',
  'peer_app/2',
  'self_app/2',
  'punch_udp/1',
  'punch_webrtc/3',
  'declare/1',
  'remove/1',
  'retire/1',
  'authorise_link/2',
};

/// Every goal a clause body reaches, through spawn wrappers and residual
/// dynamic remote goals.
Iterable<Goal> _bodyGoals(Clause c) sync* {
  for (final g in c.body ?? const <Goal>[]) {
    yield* calledGoals(g);
  }
}

/// The signatures of [procedures] from which a signature in [seed] is
/// reachable: the least set containing [seed] and every procedure whose body
/// names a member of it.
Set<String> _closure(List<Procedure> procedures, Set<String> seed) {
  final privileged = <String>{...seed};
  var grew = true;
  while (grew) {
    grew = false;
    for (final p in procedures) {
      final sig = '${p.name}/${p.arity}';
      if (privileged.contains(sig)) continue;
      for (final c in p.clauses) {
        if (_bodyGoals(c)
            .any((g) => privileged.contains('${g.functor}/${g.arity}'))) {
          privileged.add(sig);
          grew = true;
          break;
        }
      }
    }
  }
  return privileged;
}

/// The privileged names of the root scope: the kernels, the predicates named
/// above, and every procedure of [rootSources] (root `self.glp`) from which one
/// of them is reachable. Computed once per engine.
Set<String> privilegedRootNames(Iterable<String> rootSources) {
  final procedures = <Procedure>[];
  for (final src in rootSources) {
    final module = Parser(Lexer(src).tokenize()).parseModule();
    procedures.addAll(module.procedures);
  }
  return _closure(procedures, {...privilegedKernels, ...privilegedPredicates});
}

/// The privileged names a linked program is refused for reaching: the
/// kernels, which keep their names in it, and the predicates named above under
/// the names the root self.glp's procedures carry there, renamed under the
/// empty path (TGLP modules.tex, Compilation, third step; [rootRenamed]).  The
/// root's own procedures are in the linked program since 2026-10-04, so
/// [privilegedCalls] closes over them there, and a root procedure from which
/// one of these is reachable is privileged by that closure.
Set<String> privilegedRootSeed() => {
      ...privilegedKernels,
      for (final p in privilegedPredicates) rootRenamed(p),
    };

/// An offending call: [caller] names [callee], which reaches the network or
/// the person.
class PrivilegedCall {
  final String caller;
  final String callee;
  const PrivilegedCall(this.caller, this.callee);

  /// The call as the mini-app's source writes it: a root procedure by the
  /// name the source calls it by, not the one the linked program renamed it
  /// to.
  @override
  String toString() => '${_source(caller)} calls ${_source(callee)}';

  static String _source(String sig) =>
      sig.startsWith(':') ? sig.substring(1) : sig;
}

/// The calls for which [program] — a flat, pruned program — is refused a
/// certificate. The decision is by reachability: the program is refused where
/// any of its procedures reaches, through any chain of calls, a privileged
/// root name. The calls NAMED are the boundary crossings — a body goal of the
/// program's own code ([ownModules], by the `M:` prefix the linker gave each
/// procedure; bare names are the program's own too) that names something
/// privileged outside it: a kernel, a root-scope predicate, or a procedure of
/// an exposed system module — so that the line names the call in the
/// mini-app's source and not the chain beneath it. Empty where the program is
/// certifiable.
List<PrivilegedCall> privilegedCalls(
    Program program, Set<String> privilegedRoot,
    {required Set<String> ownModules}) {
  final privileged = _closure(program.procedures, privilegedRoot);
  // A module's path has no colon, so a renamed name's module is what precedes
  // its first one: `M` of `M:p`, and the empty path of the root's `:p`,
  // `::=` among them.
  bool own(String name) {
    final colon = name.indexOf(':');
    return colon < 0 || ownModules.contains(name.substring(0, colon));
  }

  // A boundary callee: a privileged root name (a kernel, or a root-scope
  // predicate, which the flat program calls renamed under the empty path), or
  // a privileged procedure of a module that is not the program's own.
  bool boundary(String callee, String functor) =>
      privileged.contains(callee) &&
      (privilegedRoot.contains(callee) || !own(functor));

  final offending = <PrivilegedCall>[];
  for (final p in program.procedures) {
    if (!own(p.name)) continue;
    final caller = '${p.name}/${p.arity}';
    final seen = <String>{};
    for (final c in p.clauses) {
      for (final g in _bodyGoals(c)) {
        final callee = '${g.functor}/${g.arity}';
        if (boundary(callee, g.functor) && seen.add(callee)) {
          offending.add(PrivilegedCall(caller, callee));
        }
      }
    }
  }
  // A program that reaches a privileged name only through its own code — every
  // boundary crossing lies in an exposed module it calls into — is still
  // refused; name the first own call into the privileged set.
  if (offending.isEmpty) {
    for (final p in program.procedures) {
      if (!own(p.name)) continue;
      final caller = '${p.name}/${p.arity}';
      for (final c in p.clauses) {
        for (final g in _bodyGoals(c)) {
          final callee = '${g.functor}/${g.arity}';
          if (privileged.contains(callee)) {
            offending.add(PrivilegedCall(caller, callee));
            return offending;
          }
        }
      }
    }
  }
  return offending;
}
