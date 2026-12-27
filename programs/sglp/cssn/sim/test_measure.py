#!/usr/bin/env python3
# test_measure.py --- the monitor of measure.py on the act End guardian, of a child with three guardians
# (Childhood #2, 2026-12-27 21:12 UTC, item 4; ChatGPT's review of that evening, Section 7).
#
#   python3 test_measure.py <Children.glp>
#
# <Children.glp> is the contract of the platform of the runs.  The guardians of w are a, b and c, and a requests the
# end of b: a and c decide, and b does not.
import json, os, subprocess, sys, tempfile
from collections import Counter

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import measure

contract = sys.argv[1]
S, REFL = measure.schemas(contract)
failed = 0

def check(name, ok, seen):
    global failed
    print("%s %s%s" % ("PASS" if ok else "FAIL", name, "" if ok else ": %s" % (seen,)))
    failed += not ok

def guardians(gs):
    """The states of w and of a, b and c, the agents gs being w's guardians."""
    st = {"w": ["identity", "child"] + ["has_guardian(%s)" % g for g in gs]}
    for g in "abc": st[g] = ["identity", "person"] + (["guardian(w)"] if g in gs else [])
    return st

# The guards of an act.
snap = {k: Counter(v) for k, v in guardians("abc").items()}
END = {"Bob": "b", "Wendy": "w", "Carol": "a"}
for name, sch, env, want in [
        ("end_guardian: every guardian but the one ended", "end_guardian", END, ["a", "c"]),
        ("end_guardian: the same where the request names a decider", "end_guardian", {**END, "Codecider": "a"}, ["a", "c"]),
        ("make_guardian: the new guardian and every guardian", "make_guardian", {"Bob": "d", "Wendy": "w", "Carol": "a"}, ["a", "b", "c", "d"])]:
    got = measure.guards_of(S[sch], env, snap, REFL)
    check(name, sorted(got) == want, got)

# The monitor on a log: a requests the end of b, the guardians answers names answer it, and it commits.
ACT = "end_guardian(b, w, a)"

def monitor(answers, before="abc", at_request=None):
    lines = []
    def views(t, st, pending=()):
        for i, k in enumerate("wabc", 1):
            lines.append("%s\t%d\toutput\tview(%s, [%s], [], [%s], [])" % (t, i, k, ", ".join(st[k]), ACT if k in pending else ""))
    views(0.0, guardians(at_request or before))
    lines.append("1.0\t2\tRequest?\tpropose(%s)" % ACT)
    views(1.0, guardians(at_request or before), "a")
    if at_request: views(2.0, guardians(before), "a")
    for g, yn in answers:
        lines.append("3.0\t%d\tApproval\tapproval(attempt(w, 1, 1, end_guardian(b, w, a, [a, c]), []), [], %s)" % (" wabc".index(g), yn))
    views(4.0, guardians([g for g in before if g != "b"]))
    with tempfile.NamedTemporaryFile("w", suffix=".log") as f:
        f.write("\n".join(lines) + "\n5.0\n"); f.flush()
        out = subprocess.run([sys.executable, measure.__file__, f.name, contract], capture_output=True, text=True, check=True).stdout
    r = json.loads(out)
    return r["commits"], [w for e in r["monitor_exceptions"] for w in e["why"]]

UNASKED = "c neither requested %s nor answered yes to an attempt or hello of it" % ACT
for name, got, want in [
        ("c's yes and no answer of b: no exception", monitor([("c", "yes")]), (1, [])),
        ("c's no: an exception, of c", monitor([("c", "no")]), (1, [UNASKED])),
        ("no answer of c, and b's yes: an exception, of c", monitor([("b", "yes")]), (1, [UNASKED])),
        ("c a guardian after the request: c decides", monitor([], at_request="ab"), (1, [UNASKED])),
        ("c no guardian at the commit: a decides", monitor([], before="ab", at_request="abc"), (1, []))]:
    check(name, got == want, got)

sys.exit(1 if failed else 0)
