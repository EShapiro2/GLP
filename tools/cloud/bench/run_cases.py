#!/usr/bin/env python3
"""run_cases.py: the engine's benchmarks (cases.json), each run in a process of its own.

  python3 -I run_cases.py <reps> [--tree <GLP tree>]... [--out <file.json>] [case or group ...]

Each round runs every case once on every tree, so a drift of the machine falls on all alike.  With several
trees, the first is the one the others are compared with.  A tree's driver is compiled from its own
glp_runtime with this directory's engine_bench.dart.  The reductions, the tries, the cells and the status of a
case must be the same in every run of a tree, or the script says so and exits 1."""
import json, os, statistics as st, subprocess, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import platforms
REPO = os.path.abspath(f"{HERE}/../../..")

def build(tree):
    exe = f"{tree}/glp_runtime/.dart_tool/engine_bench_exe"
    src = f"{HERE}/engine_bench.dart"
    newest = max(os.path.getmtime(os.path.join(d, f)) for d, _, fs in os.walk(f"{tree}/glp_runtime/lib") for f in fs)
    if not os.path.exists(exe) or os.path.getmtime(exe) < max(newest, os.path.getmtime(src)):
        subprocess.run(["dart", "compile", "exe", "--packages=.dart_tool/package_config.json", src, "-o", exe],
                       cwd=f"{tree}/glp_runtime", check=True, stdout=subprocess.DEVNULL)
    return exe

def goal_file(case, tmp):
    if "goal_file" in case:
        return f"{HERE}/inputs/{case['goal_file']}"
    path = f"{tmp}/{case['name']}.goal"
    with open(path, "w") as f:
        f.write(case["goal"])
    return path

def command(exe, tree, case, tmp):
    return [exe, f"{tree}/programs/self.glp", str(case.get("limit", 1000000000)), goal_file(case, tmp)] + \
           [f"{tree}/programs/{p}" for p in case["load"]]

def select(names):
    cases = json.load(open(f"{HERE}/cases.json"))["cases"]
    return [c for c in cases if not names or c["name"] in names or c["group"] in names]

def main():
    a = sys.argv[1:]
    reps, trees, out, names = int(a.pop(0)), [], None, []
    while a:
        x = a.pop(0)
        if x == "--tree": trees.append(os.path.abspath(a.pop(0)))
        elif x == "--out": out = a.pop(0)
        else: names.append(x)
    trees = trees or [REPO]
    cases = select(names)
    exes = [build(t) for t in trees]
    for c in cases:
        for t in trees:
            if c.get("platform") and not os.path.isdir(f"{t}/programs/{c['load'][0]}"): platforms.write(t, c["name"])
    runs = {(c["name"], t): [] for c in cases for t in trees}
    with tempfile.TemporaryDirectory() as tmp:
        for i in range(reps):
            for c in cases:
                for t, exe in zip(trees, exes) if i % 2 == 0 else reversed(list(zip(trees, exes))):
                    p = subprocess.run(command(exe, t, c, tmp), cwd=f"{t}/glp_runtime", capture_output=True, text=True)
                    lines = [l for l in p.stdout.splitlines() if l.startswith('{"load_ms"')]
                    if not lines: sys.exit(f"{c['name']}: no result\n{p.stdout[-800:]}\n{p.stderr[-800:]}")
                    runs[c["name"], t].append(json.loads(lines[-1]))
    if out: json.dump([{"case": n, "tree": t, "runs": r} for (n, t), r in runs.items()], open(out, "w"), indent=1)
    med = lambda r, k: st.median(x[k] for x in r)
    bad = False
    print(f"{'case':12s} {'run s':>7s} {'min':>6s} {'max':>6s} {'spread':>6s} {'reductions':>10s} {'tries':>9s} {'k red/s':>8s} {'us/red':>6s} {'cells/red':>9s} {'RSS MB':>7s} {'load s':>6s}  status")
    for c in cases:
        base = None
        for t in trees:
            r = runs[c["name"], t]
            same = all((x["reductions"], x["tries"], x["cells"], x["status"]) == (r[0]["reductions"], r[0]["tries"], r[0]["cells"], r[0]["status"]) for x in r)
            bad |= not same
            v = sorted(x["run_ms"] / 1000 for x in r); m = st.median(v); red = r[0]["reductions"]
            note = "" if base is None else f"  {100 * (m / base - 1):+.1f}% against the first tree"
            base = base or m
            print(f"{c['name']:12s} {m:7.3f} {v[0]:6.3f} {v[-1]:6.3f} {100 * (v[-1] - v[0]) / m:5.1f}% {red:10d} {r[0]['tries']:9d} {red / m / 1000:8.1f} {1e6 * m / max(red, 1):6.2f} {r[0]['cells'] / max(red, 1):9.2f} {med(r, 'max_rss_mb'):7.0f} {med(r, 'load_ms') / 1000:6.2f}  {r[0]['status']}{'' if same else '  NOT THE SAME IN EVERY RUN'}{note}")
    sys.exit(1 if bad else 0)

if __name__ == "__main__":
    main()
