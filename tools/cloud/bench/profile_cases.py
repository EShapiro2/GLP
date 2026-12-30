#!/usr/bin/env python3
"""profile_cases.py: where the engine's time goes, by samples of the compiled engine (Linux perf).

  python3 -I profile_cases.py <out.json> [case or group ...]

engine_bench.dart is compiled ahead of time to a snapshot whose symbols perf reads, run under
`perf record -e cpu-clock --call-graph fp`, and only the samples of the goal's run are kept.  Each sample is
put in two ways:
- by phase: the innermost function of the engine on its stack that names a phase (PHASE);
- by operation: its own function, the leaf (OPERATION).
The samples of the Dart runtime itself (its library has no symbols) are the garbage collector's, the
allocation of new pages, and the rest of the runtime; the collector's own log (--verbose_gc), of a second run,
gives its pauses and the bytes allocated."""
import collections, json, os, re, subprocess, sys, tempfile
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import run_cases as rc

PERF = os.environ.get("PERF", "perf")

# The innermost frame that matches names the phase.
PHASE = [
    ("suspension", r"suspendGoalFCP|suspendGoal|suspendNode|_armedFrom|suspensionsOf|new Suspension|_suspendOnVariable|suspendOnWriter|_pushSuspension|execNoMoreClauses"),
    ("wake-up", r"enqueueReactivatedGoal|_removeFromSuspended|_walkAndActivate|leaveReaders|wakeIdle|wakeWidowed|_occurrences"),
    ("commit", r"execCommit|applySigmaHat|applyBindings|CommitOps|_convertTentative|bindWriter|releaseWait|fireBoundCallbacks|firePendingCallback"),
    ("kernels", r"Kernel|kernel|_stream|_arith"),
    ("guards", r"execGuard|_evaluateGuard|execGround|execKnown|execUnknown|execNoReaders|execOtherwise|_guard|_undecided|_termVariables|_dereferenceWithTracking|_evaluateArith|_compleGuard|_completeGuardStructure|_groundEquality|_evalua"),
    ("body: building goals and terms", r"execPut|execSet|_completeBodyStructure|_bodyStructureDone|_unifyVariableWriteBody|_structureTargetWriter"),
    ("head: matching", r"execHead|execGet|execUnify|_unifyVariable|_buildTentative|_readStructure|execPush|execPop|_matchRepeated|_writerMgu|_isGoalWriter|_isUnboundWriterCell|_followBoundChain|_finalUnboundVar"),
    ("spawn", r"ByteRunner\._spawn|addGoal|_requeue|new GoalRecord"),
    ("clause control", r"clearClause|_applyNextClauseByte|nextClauseByte|execClauseTry|_clauseFails|_indexedArg"),
    ("dispatch loop", r"runWithStatus"),
    ("scheduler", r"Scheduler|GoalQueue|GoalTable|goalOf|beginDrain|setCurrentGoal|goalEnded|goalRecordOf|RunnerContext\.reset|QueueList"),
]
PHASE = [(n, re.compile(r)) for n, r in PHASE]

OPERATION = [
    ("tables of cells in arrays", r"CellTable|CellSet|_CellSetIterator"),
    ("hash maps and sets", r"LinkedHash|_HashBase|_HashVMBase|_CompactIterator|_CompactLinked|_CompactEntries|_CompactValues|_CompactKeys|HashMap|HashSet|SuspensionSet|get:hashCode|hashCode|_HashAbstract|new _Map|new _Set|SetBase|MapBase|_mapGet"),
    ("allocation of objects", r"stub Allocate|stub _Allocate|new _GrowableList|_GrowableList\.|new _List|AllocateArray|allocateVariable|allocateValue|new VarRef|new HeapCell"),
    ("dereferencing", r"derefAddr|isFullyBound|isReaderBound|getReaderValue|getValue|dereference|tryWriterForReader|pairedReaderAddr"),
    ("strings", r"String|_interpolate|concat|StringBuffer"),
    ("write barriers and type checks", r"stub .*(WriteBarrier|TypeTest|Subtype|Instantiate|TypeArg|Call|Null|Range)|TypeTest|Subtype"),
]
OPERATION = [(n, re.compile(r)) for n, r in OPERATION]

# The engine's own functions, for the callers of the hash operations and of the allocations.
ENGINE = r"(new )?(OpExecutors|ByteRunner|GlpRuntime|HeapFCP|CommitOps|SuspendOps|Scheduler|RunnerContext|GoalQueue|GoalTable|CellTable|CellSet|SuspensionSet|BodyKernel|_[a-z]\w+$|_[a-z]\w+Kernel)"

def build():
    aot = f"{rc.REPO}/glp_runtime/.dart_tool/engine_bench.aot"
    subprocess.run(["dart", "compile", "aot-snapshot", "--packages=.dart_tool/package_config.json", f"{rc.HERE}/engine_bench.dart", "-o", aot],
                   cwd=f"{rc.REPO}/glp_runtime", check=True, stdout=subprocess.DEVNULL)
    return aot

def result(text):
    return json.loads([l for l in text.splitlines() if l.startswith('{"load_ms"')][-1])

def samples(data):
    """The samples of a perf file: (time in seconds, thread, [(symbol, object) from the leaf up])."""
    p = subprocess.Popen([PERF, "script", "-i", data, "-F", "tid,time,ip,sym,dso", "--no-inline"], stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True)
    head, stack = None, []
    for line in p.stdout:
        line = line.rstrip("\n")
        if not line:
            if head: yield (*head, stack)
            head, stack = None, []
        elif head is None:
            m = re.match(r"\s*(\d+)\s+([\d.]+):", line); head = (float(m[2]), int(m[1]))
        else:
            m = re.match(r"\s*[0-9a-f]+ (.*) \((.*)\)$", line)
            if m: stack.append((m[1], os.path.basename(m[2])))
    if head: yield (*head, stack)

def classify(stack):
    leaf, dso = stack[0] if stack else ("?", "?")
    phase = None
    for sym, obj in stack:
        if not obj.endswith(".aot"): continue
        phase = next((n for n, r in PHASE if r.search(sym)), None)
        if phase: break
    kernel = "kernel" in dso or dso.startswith("[")
    if dso.endswith(".aot"):
        op = next((n for n, r in OPERATION if r.search(leaf)), "the engine's own code")
    else:
        op = "the runtime and the collector"
    return phase or "other", op, leaf if dso.endswith(".aot") else f"[{'kernel' if kernel else dso}]"

def gc_log(text):
    """The collector's log: its pauses in ms, new space and old, and the MB allocated in new space."""
    pauses, n, mb, last = {"new": 0.0, "old": 0.0}, collections.Counter(), 0.0, 0.0
    for l in text.splitlines():
        m = re.match(r"\[ \S+\s*,\s*(\S+)\(\s*(.*?)\),\s*\d+,\s*[\d.]+,\s*([\d.]+),\s*([\d.]+),\s*([\d.]+),", l)
        if not m: continue
        kind = "new" if "Scav" in m[1] or "Evac" in m[1] else "old"
        n[kind] += 1; pauses[kind] += float(m[3])
        mb += max(0.0, float(m[4]) - last); last = float(m[5])
    return {"pause_new_ms": round(pauses["new"], 1), "pause_old_ms": round(pauses["old"], 1), "collections_new": n["new"], "collections_old": n["old"], "allocated_mb": round(mb, 1)}

def main():
    out, names = sys.argv[1], sys.argv[2:]
    aot, exe, res = build(), rc.build(rc.REPO), {}
    with tempfile.TemporaryDirectory() as tmp:
        for c in rc.select(names):
            cmd = rc.command(aot, rc.REPO, c, tmp)
            data = f"{tmp}/perf.data"
            p = subprocess.run([PERF, "record", "-q", "-k", "CLOCK_MONOTONIC", "-e", "cpu-clock", "-F", "997", "--call-graph", "fp", "-o", data, "dartaotruntime", *cmd],
                               cwd=f"{rc.REPO}/glp_runtime", capture_output=True, text=True)
            r = result(p.stdout)
            phases, ops, both, leaves, callers = (collections.Counter() for _ in range(5))
            n = 0
            mutator = collections.Counter(); kept = []
            for t, tid, stack in samples(data):
                if r["t0"] <= t <= r["t1"]: kept.append((tid, stack)); mutator[tid] += any(o.endswith(".aot") for _, o in stack)
            main_tid = mutator.most_common(1)[0][0]
            helpers = 0
            for tid, stack in kept:
                if tid != main_tid: helpers += 1; continue
                ph, op, leaf = classify(stack)
                phases[ph] += 1; ops[op] += 1; both[f"{ph} / {op}"] += 1; leaves[leaf] += 1; n += 1
                if op in ("hash maps and sets", "allocation of objects"):
                    who = next((sym for sym, obj in stack if obj.endswith(".aot") and re.match(ENGINE, sym)), "?")
                    callers[f"{op}: {who}"] += 1
            g = subprocess.run(rc.command(exe, rc.REPO, c, tmp), cwd=f"{rc.REPO}/glp_runtime", stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, env=dict(os.environ, DART_VM_OPTIONS="--verbose_gc"))
            whole = g.stdout
            # Only the collections of the run: the driver prints a line before it.
            i = whole.find("run begins")
            res[c["name"]] = {"samples": n, "helper_samples": helpers, "run_ms": r["run_ms"], "reductions": r["reductions"],
                              "phases": dict(phases.most_common()), "operations": dict(ops.most_common()), "both": dict(both.most_common()),
                              "callers": dict(callers.most_common(40)),
                              "leaves": dict(leaves.most_common(40)), "gc": gc_log(whole[i:] if i >= 0 else whole), "gc_run_ms": result(whole)["run_ms"]}
            x = res[c["name"]]
            print(c["name"], n, "samples;", ", ".join(f"{k} {100 * v / n:.0f}%" for k, v in phases.most_common(11)), "|", ", ".join(f"{k} {100 * v / n:.0f}%" for k, v in ops.most_common()), "|", x["gc"], flush=True)
    json.dump(res, open(out, "w"), indent=1)

if __name__ == "__main__":
    main()
