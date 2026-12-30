/// Direct bytecode execution — the byte interpreter.
///
/// Goal (IGLP `app:code-format`): execute the §cf code-format byte string
/// DIRECTLY. [ByteRunner] is the FCP-style fetch/decode/dispatch loop over a
/// [CodeImage]'s `code` section — `switch (code[pc])`, operands read inline from
/// the byte stream, a byte-offset program counter — calling the per-opcode
/// executors (`OpExecutors` in `runner.dart`). There is no
/// second in-memory instruction form: the executed bytes are the shipped, hashed
/// bytes.
///
/// The semantics live once, in `OpExecutors`. This file is only the byte driver:
/// it decodes operands (mirroring `wire/instruction_codec.dart` `decodeInstruction`
/// case-for-case), calls `execX`, and maps the returned [StepOutcome] to a
/// byte-offset PC — `advance` → the byte after the operands; `nextClause` → the
/// next clause of the procedure; `suspended`/
/// `proceed`/`halt` → a [RunResult]. The loop-divergent control ops
/// (`ClauseTry`/`Commit`/`NoMoreClauses`/`Proceed`/`Spawn`/`Requeue`) are handled
/// here, resolving `proc` indices to entry byte offsets via the [CodeImage]
/// symbol table.
///
/// Run contract: `runWithStatus(RunnerContext) → RunResult`, with `cx.kappa`
/// the goal's entry as a BYTE OFFSET into the code section. The scheduler/engine
/// drives every goal through this runner.
library;

import 'dart:typed_data';

import 'package:glp_runtime/bytecode/runner.dart';
import 'package:glp_runtime/engine_v2/code_image.dart';
import 'package:glp_runtime/engine_v2/step_outcome.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:glp_runtime/runtime/body_kernels.dart';
import 'package:glp_runtime/runtime/scheduler.dart' show formatGoalText;
import 'package:glp_runtime/wire/artefact.dart';
import 'package:glp_runtime/wire/codec.dart';
import 'package:glp_runtime/wire/instruction_codec.dart';

/// Flatten an object [BytecodeProgram] to a §cf artefact and reload it as a
/// [CodeImage] for direct byte execution: how the engine runs a compiled
/// program through the byte loop (GlpEngine._post).
CodeImage codeImageFromProgram(BytecodeProgram prog,
        {String moduleName = 'main'}) =>
    CodeImage.fromArtefactBytes(
        codeArtefactFromProgram(prog, moduleName: moduleName));

/// The §cf artefact's bytes of an object [BytecodeProgram], which
/// [codeImageFromProgram] loads: the code an agent's goals run, as the store
/// keeps it (IGLP, Implementation Notes, "Persistence": "the compiled program
/// it runs").
Uint8List codeArtefactFromProgram(BytecodeProgram prog,
    {String moduleName = 'main'}) {
  final artefact = Artefact.fromCompiled(
    ops: prog.ops.cast<Object>(),
    hM: Uint8List(32),
    moduleName: moduleName,
    isaVersion: glpIsaVersion,
    typeDefsText: '',
    exports: const [],
  );
  return artefact.toBytes();
}

/// Executes a [CodeImage] directly over its code bytes, calling [OpExecutors]
/// for every per-opcode semantic.
class ByteRunner with OpExecutors implements GoalRunner {
  final CodeImage image;

  ByteRunner(this.image);

  /// The signature of the first compiled symbol at each entry offset, made
  /// once: [procNameForPc] is asked for every goal the scheduler takes, and
  /// walked the symbol table each time until 2026-10-02.
  late final Map<int, String> _procNameByPc = () {
    final m = <int, String>{};
    for (final s in image.symbols) {
      if (s.compiled) m.putIfAbsent(s.codeOffset, () => s.signature);
    }
    return m;
  }();

  @override
  String? procNameForPc(int pc) => _procNameByPc[pc];

  /// The clause whose `clause_try` ends at [at], read off its instructions the
  /// first time it is tried ([_Clause]).
  _Clause _clauseFrom(int at) {
    final code = image.code;
    _Ins? key;
    final writers = <int>{}, repeated = <int>{};
    var inHead = true;
    while (at < code.length &&
        code[at] != Opcode.clauseTry &&
        code[at] != Opcode.clauseNext &&
        code[at] != Opcode.noMoreClauses) {
      final ins = _decoded[at] ??= _decodeAt(at);
      at = ins.next;
      inHead &= ins.op >= Opcode.headConstant && ins.op <= Opcode.pop;
      if (!inHead) continue;
      switch (ins.op) {
        case Opcode.headConstant:
        case Opcode.headNil:
        case Opcode.headStructure:
          key ??= ins;
        case Opcode.getVariable:
        case Opcode.getValue:
        case Opcode.unifyVariable:
        case Opcode.headVariable:
          if (!ins.pol && !writers.add(ins.a)) repeated.add(ins.a);
      }
    }
    return _Clause(at, key, repeated.isEmpty ? null : repeated);
  }

  /// The decoded operands of each instruction executed, by its byte offset:
  /// an instruction's operands are decoded at its first execution and kept,
  /// the bytes being what is run, shipped and hashed.  Until 2026-10-02 each
  /// execution decoded them again, a reader over a view of the code made
  /// for it and a functor's or constant's bytes decoded afresh.
  late final List<_Ins?> _decoded =
      List<_Ins?>.filled(image.code.length, null);

  /// Decode the instruction at [pc], as the loop below once did at each
  /// execution: the opcode, its operands in order, and the byte after them.
  _Ins _decodeAt(int pc) {
    final code = image.code;
    final r = WireReader(Uint8List.sublistView(code, pc));
    final opcode = r.u8();

    bool pol() {
      final p = r.u8();
      if (p != 0 && p != 1) throw WireFormatException('polarity not 0/1: $p');
      return p == 1;
    }

    Object? constant() => valueOfWireConst(decodeConstantPayload(r));

    switch (opcode) {
      case Opcode.clauseTry:
        final at = pc + r.offset;
        return _Ins(opcode, at, clause: _clauseFrom(at));
      case Opcode.clauseNext:
      case Opcode.noMoreClauses:
      case Opcode.commit:
      case Opcode.proceed:
      case Opcode.halt:
      case Opcode.nop:
      case Opcode.otherwise:
      case Opcode.deallocate:
        return _Ins(opcode, pc + r.offset);
      case Opcode.push:
      case Opcode.pop:
      case Opcode.headNil:
      case Opcode.headList:
      case Opcode.unifyVoid:
      case Opcode.putNil:
      case Opcode.putList:
      case Opcode.putBoundNil:
      case Opcode.allocate:
      case Opcode.ground:
      case Opcode.known:
      case Opcode.unknown:
      case Opcode.noReaders:
        final a = r.clen();
        return _Ins(opcode, pc + r.offset, a: a);
      case Opcode.headConstant:
      case Opcode.putConstant:
      case Opcode.putBoundConst:
        final k = constant();
        final a = r.clen();
        return _Ins(opcode, pc + r.offset, k: k, a: a);
      case Opcode.unifyConstant:
      case Opcode.setConstant:
        final k = constant();
        return _Ins(opcode, pc + r.offset, k: k);
      case Opcode.headStructure:
      case Opcode.putStructure:
        final f = r.string();
        final a = r.clen();
        final b = r.clen();
        return _Ins(opcode, pc + r.offset, k: f, a: a, b: b);
      case Opcode.unifyStructure:
        final f = r.string();
        final a = r.clen();
        return _Ins(opcode, pc + r.offset, k: f, a: a);
      case Opcode.headVariable:
      case Opcode.unifyVariable:
      case Opcode.setVariable:
        final p = pol();
        final a = r.clen();
        return _Ins(opcode, pc + r.offset, pol: p, a: a);
      case Opcode.getVariable:
      case Opcode.getValue:
      case Opcode.putVariable:
        final p = pol();
        final a = r.clen();
        final b = r.clen();
        return _Ins(opcode, pc + r.offset, pol: p, a: a, b: b);
      case Opcode.guard:
        final sig = image.symbolAt(r.clen()).signature;
        final arity = r.clen();
        final name = sig.substring(0, sig.lastIndexOf('/'));
        return _Ins(opcode, pc + r.offset, k: name, a: arity);
      case Opcode.groundEqual:
      case Opcode.spawn:
      case Opcode.requeue:
        final a = r.clen();
        final b = r.clen();
        return _Ins(opcode, pc + r.offset, a: a, b: b);
      default:
        throw WireFormatException(
            'unknown opcode 0x${opcode.toRadixString(16)} at byte $pc');
    }
  }

  /// The operands kept for the instruction at [pc], decoded now if it has not
  /// run yet: its opcode, the byte after its operands, its clen operands in
  /// order, its polarity, and its constant, functor or guard name.
  ({int op, int next, int a, int b, bool pol, Object? k}) decodedOperandsAt(
      int pc) {
    final ins = _decoded[pc] ??= _decodeAt(pc);
    return (op: ins.op, next: ins.next, a: ins.a, b: ins.b, pol: ins.pol, k: ins.k);
  }

  /// Where the run goes from the clause whose `clause_try` is at [pc] when it
  /// fails or suspends.
  int nextClauseOf(int pc) => (_decoded[pc] ??= _decodeAt(pc)).clause!.next;

  /// A constant operand as the instruction carries it: a byte string copied,
  /// as each decode once made it afresh, the rest shared, being immutable.
  static Object? _k(Object? k) => k is Uint8List ? Uint8List.fromList(k) : k;

  RunResult runWithStatus(RunnerContext cx) {
    final code = image.code;
    final decoded = _decoded;
    var pc = cx.kappa; // byte offset of the goal's entry instruction
    // The clause being tried, and the argument its key names, dereferenced:
    // kept for the clauses after it whose keys name the same, and read again
    // after a tail call, which gives the goal new arguments.
    var clause = const _Clause(0, null, null);
    var keySlot = -1;
    Object? keyValue;
    // The byte offset of the instruction after the one being executed.
    var after = 0;
    // Where the loop goes on after an executor's outcome: the next instruction,
    // or, where it soft-failed the clause, the next clause.  A clause that
    // SUSPENDED --- the commit added readers to U ([SuspensionSet.touched]) ---
    // gives U its suspension set Si; one that FAILED gives nothing, whatever it
    // suspended on before: "The writer mgu is the union of all writer
    // assignments if no fail was encountered and the suspension set is empty"
    // (GLP-Spec appendix-term-matching.tex, Definition "Term Matching").
    int route(StepOutcome o) {
      if (o.kind != StepKind.nextClause) return after;
      if (cx.U.touched) cx.U.addCells(cx.Si);
      return clause.next;
    }

    while (pc < code.length) {
      final ins = decoded[pc] ??= _decodeAt(pc);
      // Byte offset of the next instruction (after this opcode's operands).
      after = ins.next;

      switch (ins.op) {
        // ===== Clause control =====
        case Opcode.clauseTry:
          clause = ins.clause!;
          final key = clause.key;
          if (key != null) {
            final slot = key.op == Opcode.headStructure ? key.b : key.a;
            if (slot != keySlot) {
              keySlot = slot;
              final arg = cx.env.arg(slot);
              keyValue = arg is VarRef ? cx.rt.heap.derefAddr(arg.addr) : null;
            }
            if (_mismatch(key, keyValue)) {
              pc = clause.next;
              continue;
            }
          }
          execClauseTry(cx);
          cx.repeatedHeadWriters = clause.repeatedWriters;
          pc = after;
          continue;

        case Opcode.noMoreClauses:
          return execNoMoreClauses(cx).kind == StepKind.suspended
              ? RunResult.suspended
              : RunResult.terminated;

        case Opcode.commit:
          pc = route(execCommit(cx));
          continue;

        case Opcode.proceed:
          execProceed(cx); // fires the reduction callback
          return RunResult.terminated;

        case Opcode.halt:
          execHalt();
          return RunResult.terminated;

        case Opcode.nop:
          pc = after;
          continue;

        case Opcode.otherwise:
          pc = route(execOtherwise(cx));
          continue;

        // ===== Structure traversal control =====
        case Opcode.push:
          execPush(cx, ins.a);
          pc = after;
          continue;

        case Opcode.pop:
          execPop(cx, ins.a);
          pc = after;
          continue;

        // ===== HEAD matching =====
        case Opcode.headConstant:
          pc = route(execHeadConstant(cx, _k(ins.k), ins.a));
          continue;

        case Opcode.headNil:
          pc = route(execHeadNil(cx, ins.a));
          continue;

        case Opcode.headStructure:
          pc = route(execHeadStructure(cx, ins.k as String, ins.a, ins.b));
          continue;

        case Opcode.headList:
          pc = route(execHeadList(cx, ins.a));
          continue;

        case Opcode.headVariable:
          pc = route(execHeadVariable(cx, ins.a, ins.pol));
          continue;

        case Opcode.getVariable:
          pc = route(execGetVariable(cx, ins.a, ins.b, ins.pol));
          continue;

        case Opcode.getValue:
          pc = route(execGetValue(cx, ins.a, ins.b, ins.pol));
          continue;

        // ===== Structure subterm matching =====
        case Opcode.unifyVariable:
          pc = route(execUnifyVariable(cx, ins.a, ins.pol));
          continue;

        case Opcode.unifyConstant:
          pc = route(execUnifyConstant(cx, _k(ins.k)));
          continue;

        case Opcode.unifyVoid:
          // A goal writer at a head `_` fails ([OpExecutors.execUnifyVoid]).
          pc = route(execUnifyVoid(cx, ins.a));
          continue;

        case Opcode.unifyStructure:
          pc = route(execUnifyStructure(cx, ins.k as String, ins.a));
          continue;

        // ===== BODY argument setup =====
        case Opcode.putVariable:
          execPutVariable(cx, ins.a, ins.b, ins.pol);
          pc = after;
          continue;

        case Opcode.putConstant:
          execPutConstant(cx, _k(ins.k), ins.a);
          pc = after;
          continue;

        case Opcode.putNil:
          execPutNil(cx, ins.a);
          pc = after;
          continue;

        case Opcode.putList:
          execPutList(cx, ins.a);
          pc = after;
          continue;

        case Opcode.putStructure:
          execPutStructure(cx, ins.k as String, ins.a, ins.b);
          pc = after;
          continue;

        case Opcode.putBoundConst:
          execPutBoundConst(cx, _k(ins.k), ins.a);
          pc = after;
          continue;

        case Opcode.putBoundNil:
          execPutBoundNil(cx, ins.a);
          pc = after;
          continue;

        case Opcode.setVariable:
          execSetVariable(cx, ins.a, ins.pol);
          pc = after;
          continue;

        case Opcode.setConstant:
          execSetConstant(cx, _k(ins.k));
          pc = after;
          continue;

        case Opcode.allocate:
          execAllocate(cx, ins.a, after); // continuation = next instr byte
          pc = after;
          continue;

        case Opcode.deallocate:
          execDeallocate(cx);
          pc = after;
          continue;

        // ===== Guards =====
        case Opcode.guard:
          pc = route(execGuard(cx, ins.k as String, ins.a));
          continue;

        case Opcode.ground:
          pc = route(execGround(cx, ins.a));
          continue;

        case Opcode.known:
          pc = route(execKnown(cx, ins.a));
          continue;

        case Opcode.unknown:
          pc = route(execUnknown(cx, ins.a));
          continue;

        case Opcode.noReaders:
          pc = route(execNoReaders(cx, ins.a));
          continue;

        case Opcode.groundEqual:
          pc = route(execGroundEqual(cx, ins.a, ins.b));
          continue;

        // ===== Goal spawning / control =====
        case Opcode.spawn:
          {
            final result = _spawn(cx, ins.a, ins.b);
            if (result != null) return result; // terminal (kernel abort / error)
            pc = after;
            continue;
          }

        case Opcode.requeue:
          {
            final (result, nextPc) = _requeue(cx, ins.a, ins.b);
            if (result != null) return result;
            if (nextPc != null) {
              keySlot = -1;
              pc = nextPc;
              continue;
            }
            pc = after;
            continue;
          }

        default:
          throw WireFormatException(
              'unknown opcode 0x${ins.op.toRadixString(16)} at byte $pc');
      }
    }
    return RunResult.terminated;
  }

  /// Spawn a body goal: resolve the `proc` symbol index to the callee's entry
  /// byte offset via [CodeImage], and enqueue a `GoalRef` carrying that byte
  /// offset. Returns a [RunResult] only
  /// on a terminal outcome (kernel abort or unresolved symbol); otherwise null
  /// (advance).
  RunResult? _spawn(RunnerContext cx, int procIndex, int arity) {
    if (!cx.inBody) return null;

    final symbol = image.symbolAt(procIndex);

    if (!symbol.compiled) {
      // Codeless symbol — a runtime body kernel bound by name.
      final kernel = cx.rt.bodyKernels.lookup(symbol.name, arity);
      if (kernel != null) {
        final args = <Object?>[];
        for (var i = 0; i < arity; i++) {
          args.add(cx.argSlots[i]);
        }
        // Expose the calling goal to the kernel (self_module and friends): the
        // (rt, args) signature carries no goal handle.
        cx.rt.setCurrentGoal(cx.goal);
        final result = kernel(cx.rt, args);
        if (result == BodyKernelResult.abort) {
          print('ERROR: Body kernel ${symbol.name}/$arity aborted');
          return RunResult.terminated;
        }
        cx.argSlots.clear();
        return null;
      }
      // No kernel of that name.  A root-scope procedure --- merge/3, send/3,
      // the clauses of programs/self.glp --- is in the module's own code: the
      // root self.glp is the first link of every program's chain, and the
      // procedures of it the program reaches are compiled into the program's
      // module, renamed `:p` (TGLP modules.tex, Compilation), an activated
      // module's artefact among them.  Until 2026-10-04 they were not, and an
      // activated module reached them through a root runner the engine
      // registered as `__root__`.  So the spawned body goal has no procedure
      // and FAILS. It does not end the parent's run: IGLP gives a reduction exactly
      // three outcomes — succeeds, suspends with a suspension set, or fails —
      // and the dGLP and madGLP Reduce transactions each put a failed goal in F
      // and continue with the remainder of the queue. No transaction ends a
      // computation. So the parent goes on spawning the rest of its body and
      // proceeds, and this goal joins F.
      //
      // The diagnostic carries the call's arguments, not the signature alone.
      // No := domain error arrives here: a body kernel whose precondition
      // fails aborts (GLP-Spec appendix-guards), so '_div', '_idiv', '_mod',
      // '_sqrt', '_ln', '_log10', '_asin' and '_acos' abort themselves, and
      // the root self.glp sends nothing to the undefined abort/1, as its
      // domain-error clauses did until 2026-10-02.
      final call = _callText(symbol.name, arity, cx);
      cx.rt.failedGoals.add(call);
      print('ERROR: no procedure for goal, failed: $call');
      cx.argSlots.clear();
      return null;
    }

    // Compiled callee — enqueue a new goal at its entry byte offset.
    final newEnv = CallEnv.ofList(cx.argSlots.toList());

    // Format the spawned goal for the reduction trace, where the run keeps one.
    if (cx.tracing) {
      cx.spawnedGoals.add(formatGoalText(symbol.name, newEnv.arg, (term) =>
          cx.termFormatter != null ? cx.termFormatter!(term) : term.toString()));
    }

    // The child's record, made once: its registers; the parent's program key,
    // where it has one, so the scheduler routes the child to the same runner;
    // and the parent's module value, since a spawned goal runs its parent's
    // module (its PC indexes into that module's code).
    final parent = cx.goal;
    final child = cx.rt.addGoal(newEnv, symbol.codeOffset);
    final parentProgram = parent.program;
    if (parentProgram != null) child.program = parentProgram;
    child.module = parent.module;

    cx.rt.gq.enqueue(child);

    cx.argSlots.clear();
    return null;
  }

  /// A goal's call text — `name(arg, ...)`, or `name/arity` when it has no
  /// arguments — formatted from the argument slots with the context's formatter,
  /// the same way a spawned goal is formatted for the reduction trace.
  String _callText(String name, int arity, RunnerContext cx) {
    final args = <String>[];
    for (var i = 0; i < arity; i++) {
      final t = cx.argSlots[i];
      if (t == null) continue;
      args.add(
          cx.termFormatter != null ? cx.termFormatter!(t) : t.toString());
    }
    return args.isEmpty ? '$name/$arity' : '$name(${args.join(', ')})';
  }

  /// Tail call (`Requeue`): jump to the callee's entry byte offset. Returns
  /// `(result, nextPc)`: a non-null
  /// `result` is terminal (`yielded` on a fairness yield, `terminated` on an
  /// unresolved symbol); a non-null `nextPc` is the byte offset to continue the
  /// in-line tail call from; both null means advance.
  (RunResult?, int?) _requeue(RunnerContext cx, int procIndex, int arity) {
    if (!cx.inBody) return (null, null);

    final symbol = image.symbolAt(procIndex);
    if (!symbol.compiled) {
      // The callee's code is in this image wherever the program reaches it,
      // a root-scope procedure's included (see [_spawn]).
      print('ERROR: Requeue could not find procedure: ${symbol.signature}');
      return (RunResult.terminated, null);
    }
    final entryByte = symbol.codeOffset;

    // Format the requeued goal for the reduction trace, where the run keeps
    // one; the reduction is counted either way.
    final tracing = cx.tracing;
    String? newHeadGoalStr;
    if (tracing) {
      newHeadGoalStr = formatGoalText(symbol.name, (i) => cx.argSlots[i],
          (term) => cx.termFormatter != null
              ? cx.termFormatter!(term)
              : term.toString());
      cx.spawnedGoals.add(newHeadGoalStr);

      final body = cx.spawnedGoals.join(', ');
      cx.onReduction!(cx.goalId, cx.reformatHead(), body);
    }
    cx.reductions++;

    cx.env.update(cx.argSlots.toList());
    cx.argSlots.clear();
    cx.spawnedGoals.clear();
    if (tracing) cx.goalHead = newHeadGoalStr;

    // Reset clause state for the new procedure.
    cx.U.clear();

    cx.kappa = entryByte;

    // Tail-recursion fairness (ISA §9.2): spend the tail budget; on exhaustion,
    // re-enqueue at the entry byte offset and yield.
    if (cx.rt.tailReduceGoal(cx.goal)) {
      cx.rt.gq.enqueue(cx.goal..pc = entryByte);
      return (RunResult.yielded, null);
    }

    return (null, entryByte);
  }
}

/// An instruction's decoded operands ([ByteRunner._decodeAt]): its opcode,
/// the byte offset after its operands, and the operands by kind --- clen
/// operands in [a] and [b] in their order, a polarity in [pol], a constant, a
/// functor or a guard's name in [k].
final class _Ins {
  final int op;
  final int next;
  final int a;
  final int b;
  final bool pol;
  final Object? k;

  /// Of a `clause_try`, its clause.
  final _Clause? clause;
  const _Ins(this.op, this.next,
      {this.a = 0, this.b = 0, this.pol = false, this.k, this.clause});
}

/// What the loop reads off a clause's instructions once, the operand of its
/// `clause_try` ([ByteRunner._clauseFrom]).
final class _Clause {
  /// The byte offset of the next clause, or of `no_more_clauses`.
  final int next;

  /// The first instruction of its head that matches an argument against a
  /// constant or a structure, null for none.  A goal whose argument there is
  /// bound to anything else fails the clause, whatever the rest of its head
  /// (GLP-Spec appendix-term-matching.tex, Definition "Term Matching"), and a
  /// failed clause leaves no trace (IGLP Implementation Notes, "Clause try"),
  /// so the clause is passed over.
  final _Ins? key;

  /// The clause variables whose writer occurs more than once in its head, null
  /// for none ([RunnerContext.repeatedHeadWriters]).
  final Set<int>? repeatedWriters;
  const _Clause(this.next, this.key, this.repeatedWriters);
}

/// Whether [value], what an argument of the goal is bound to, is not what the
/// head instruction [key] matches there.  False where the argument is unbound.
bool _mismatch(_Ins key, Object? value) {
  if (value is StructTerm) {
    return key.op != Opcode.headStructure ||
        value.functor != key.k ||
        value.args.length != key.a;
  }
  if (value is! ConstTerm) return value != null && value is! VarRef;
  return key.op == Opcode.headStructure ||
      value.value != (key.op == Opcode.headNil ? nil : key.k);
}
