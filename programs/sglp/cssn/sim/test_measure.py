"""The guards measure.py reads off a schema with a listed role, over three guardians a, b and c of the child w.
Usage: python3 test_measure.py CONTRACT.glp, a contract of Children as adopt.py prints it."""
import sys
from collections import Counter
from measure import schemas, guards_of, check_pre

S, REFL = schemas(sys.argv[1])
snap = {"w": Counter(["identity", "child", "has_guardian(a)", "has_guardian(b)", "has_guardian(c)"]),
        "d": Counter(["identity", "person", "friend(a)", "friend(w)"])}
for k in "abc": snap[k] = Counter(["identity", "person", "guardian(w)"])
snap["a"]["friend(d)"] = 1
snap["w"]["friend(d)"] = 1

bad = 0
def test(name, env, want):
    global bad
    got = sorted(guards_of(S[name], env, snap)); pre = check_pre(S[name], env, snap, REFL)
    ok = got == want and not pre
    bad += not ok
    print("%s %s %s: guards %s, expected %s; conditions %s" % ("ok  " if ok else "FAIL", name, env, got, want, pre or "hold"))

end = {"Bob": "b", "Wendy": "w", "Carol": "a"}
make = {"Bob": "d", "Wendy": "w", "Carol": "a"}
test("end_guardian", end, ["a", "c"])
test("end_guardian", dict(end, Codecider="a"), ["a", "c"])
test("make_guardian", make, ["a", "b", "c", "d"])
test("resign", end, ["a", "b"])
sys.exit(bad > 0)
