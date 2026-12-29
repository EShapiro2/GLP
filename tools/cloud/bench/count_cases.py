#!/usr/bin/env python3
"""count_cases.py: what the engine does in each benchmark, counted, and what kinds of work cost.

  python3 -I count_cases.py counts <out.json> [case or group ...]
  python3 -I count_cases.py twice <reps> <out.json> <what>[,<what> ...] [case or group ...]

Both work in a copy of the tree with probe.patch applied, made beside the clone at ../glp-probe:
  git worktree add --detach ../glp-probe HEAD && git -C ../glp-probe apply tools/cloud/bench/probe.patch
counts prints the counters of each case.  twice runs each case with one kind of work done twice (<what>:
index, index1, clauses, constants, goals, suspensions, records for both of these) or another tail budget (budget=<n>), in turn with the
unchanged engine, and prints the time it adds."""
import json, os, statistics as st, subprocess, sys, tempfile
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import platforms, run_cases as rc

PROBE = os.path.join(os.path.dirname(rc.REPO), "glp-probe")

def build(flag, name):
    exe = f"{PROBE}/glp_runtime/.dart_tool/probe_{name}"
    subprocess.run(["dart", "compile", "exe", *flag, "--packages=.dart_tool/package_config.json", f"{rc.HERE}/engine_bench.dart", "-o", exe],
                   cwd=f"{PROBE}/glp_runtime", check=True, stdout=subprocess.DEVNULL)
    return exe

def run(exe, case, tmp):
    if case.get("platform") and not os.path.isdir(f"{PROBE}/programs/{case['load'][0]}"): platforms.write(PROBE, case["name"])
    p = subprocess.run(rc.command(exe, PROBE, case, tmp), cwd=f"{PROBE}/glp_runtime", capture_output=True, text=True)
    r = [json.loads(l) for l in p.stdout.splitlines() if l.startswith('{"load_ms"')]
    if not r: sys.exit(f"{case['name']}: no result\n{p.stdout[-500:]}\n{p.stderr[-500:]}")
    c = [json.loads(l[7:]) for l in p.stdout.splitlines() if l.startswith("counts {")]
    return dict(r[-1], counts=c[-1] if c else {})

def main():
    a = sys.argv[1:]
    with tempfile.TemporaryDirectory() as tmp:
        if a[0] == "counts":
            exe = build(["-DCOUNT=true"], "count")
            res = {c["name"]: run(exe, c, tmp) for c in rc.select(a[2:])}
            json.dump(res, open(a[1], "w"), indent=1)
            return
        reps, out, whats = int(a[1]), a[2], a[3].split(",")
        exes = {"": build([], "plain")}
        for w in whats:
            exes[w] = build([f"-DBUDGET={w[7:]}"] if w.startswith("budget=") else [f"-DTWICE={w}"], w.replace("=", ""))
        res = {(c["name"], w): [] for c in rc.select(a[4:]) for w in exes}
        for i in range(reps):
            for c in rc.select(a[4:]):
                order = list(exes)
                order = order[i % len(order):] + order[:i % len(order)]
                for w in order: res[c["name"], w].append(run(exes[w], c, tmp))
        json.dump([{"case": c, "twice": w, "runs": r} for (c, w), r in res.items()], open(out, "w"), indent=1)
        print(f"{'case':12s} {'plain s':>8s} " + " ".join(f"{w:>14s}" for w in whats))
        for c in rc.select(a[4:]):
            m = {w: st.median(x["run_ms"] for x in res[c["name"], w]) for w in exes}
            print(f"{c['name']:12s} {m[''] / 1000:8.3f} " + " ".join(f"{100 * (m[w] / m[''] - 1):+13.1f}%" for w in whats))

if __name__ == "__main__":
    main()
