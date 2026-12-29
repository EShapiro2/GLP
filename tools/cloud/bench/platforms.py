#!/usr/bin/env python3
"""platforms.py: the programs of the four platform benchmarks (cases.json, group platform), written into
programs/sglp/runs/bench_<name>/ of a tree, which git ignores.

  python3 -I platforms.py <GLP tree> [name ...]

They are the four runs of cycle.py (compiler/), which sGLP T18 measured on 2026-12-29: the platform that the
cascade records, with persons who repeat the requests and the answers of a recorded run.  Here the course is
cut at a shorter horizon, so that a run takes some seconds.  The harness is programs/sglp/cva, put together as
its run.sh does it."""
import os, re, shutil, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, f"{HERE}/compiler")
import compare, replay

HORIZON = {  # name: (the course's name, the horizon in seconds, when an approval is answered)
    "friendship": ("Friendship", 2400, True),
    "coins": ("Coins", 30, False),
    "dcoins": ("Denominated-Coins", 150, False),
    "bonds": ("Bonds", 14400, False),
}

def write(tree, name):
    case, horizon, in_order = HORIZON[name]
    record, run, source, _ = compare.CASES[case]
    out = f"{tree}/programs/sglp/runs/bench_{name}"
    platform = f"{tree}/cascade/{record}/platform.glp"
    if os.path.isdir(out): shutil.rmtree(out)
    with tempfile.TemporaryDirectory() as tmp:
        os.makedirs(f"{tmp}/printed")
        compare.shell(["bash", "programs/sglp/transform.sh", "--interface", f"cascade/{record}/interface.glp",
                       "--source", f"{run}/{source}", "--out", f"{tmp}/printed"], tree)
        n = replay.population(f"{HERE}/compiler/courses/{case}.log", f"{tree}/cascade/{record}/interface.glp",
                              f"{tmp}/printed", f"{tmp}/out", horizon, in_order)
        # The platform's agent has five arguments, or six with an environment: the two ends of the harness.
        args = re.search(r"^exported procedure agent\((.*)\)\.$", open(platform).read(), re.M)[1]
        cva = f"{tree}/programs/sglp/cva"
        os.makedirs(out)
        shutil.copyfile(f"{cva}/self.glp.in", f"{out}/self.glp")
        with open(f"{out}/harness.glp", "w") as f:
            f.write(open(f"{cva}/harness.glp.in").read())
            f.write(open(f"{cva}/agent{len(compare.split_top(args))}.glp.in").read())
        shutil.copyfile(platform, f"{out}/platform.glp")
        for f in ("profiles.glp", "population.glp"): shutil.copyfile(f"{tmp}/out/{f}", f"{out}/{f}")
    return n

if __name__ == "__main__":
    tree = os.path.abspath(sys.argv[1])
    for name in sys.argv[2:] or HORIZON:
        print(name, write(tree, name), "events")
