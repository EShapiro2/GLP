#!/usr/bin/env python3
"""checks.py --- tests of build.py and uic.js on small contracts made up here; reprint.sh tests them on the four cards.

    python3 programs/gce/ui/tools/checks.py      prints "WHAT ok" or "WHAT FAILED: ..." for each, and exits 1 on a failure

Standard library and Node only.
"""
import json, os, subprocess, sys, tempfile
HERE = os.path.dirname(os.path.abspath(__file__))
BUILD, UIC = os.path.join(HERE, "build.py"), os.path.join(HERE, "uic.js")

# Base has two acts.  Play is a subcontract of Base.  Heir inherits from Play.  Last is a subcontract of Heir.
# Union inherits from Play and from Base, so it has the acts of Base as its own.
MEET = "sas(meet, ['Alice', 'Bob'], [], [atom(knows, ['Alice', 'Bob']), atom(knows, ['Bob', 'Alice'])], [atom(person, ['Alice']), atom(person, ['Bob'])], true, ['Alice', 'Bob'])"
JOIN = "sas(join, ['Alice'], [], [atom(person, ['Alice'])], [], true, ['Alice'])"
MOVE = ("sas(move, ['Alice', 'Bob'], ['Board', 'Next', 'Side', 'SideTwo'], [not(atom(at, ['Alice', 'Bob', const('Board')])), atom(at, ['Alice', 'Bob', const('Next')])], "
        "[atom(knows, ['Alice', 'Bob']), atom(at, ['Alice', 'Bob', const('Board')]), atom(colour, ['Bob', num('Side')]), atom(side, ['Alice', const('Board'), num('SideTwo')]), atom(follows, ['Alice', const('Next'), const('Board')])], "
        "eq(num('Side'), num('SideTwo')), ['Alice'])")
TERM = "environment([today%s], reflexive([], [%s]))"
CONTRACTS = {
    "Base": ("Base", ["1. ■ Join: Alice may join.", "2. ■ Meet: Alice and Bob may jointly meet.",
                      "Logic pragmas.", "Vocabulary: x is a person = person(x); x knows y = knows(x,y)."], TERM % ("", ", ".join([JOIN, MEET]))),
    "Play": ("Play is a subcontract of Base.", ["1. ■ Move: Alice may move against Bob from Board to Next.", "Logic pragmas.",
             "Vocabulary: x plays y at b = at(x,y,b); x has the colour s = colour(x,s); x sees that the side to move of b is s = side(x,b,s); x sees that c is legal after b = follows(x,c,b); x sees that b is lost = lost(x,b).",
             "Functional: x sees that the side to move of b is s.",
             "Computable: x sees that the side to move of b is s; x sees that c is legal after b; x sees that b is lost."], TERM % (", side, follows", MOVE)),
    "Heir": ("Heir inherits from Play.", ["Logic pragmas."], TERM % (", side, follows", MOVE)),
    "Last": ("Last is a subcontract of Heir.", ["Logic pragmas."], TERM % ("", "")),
    "Two Base": ("Two Base is a subcontract of Base.", ["Logic pragmas."], TERM % ("", "")),
    "Union": ("Union inherits from Play and Base.", ["Logic pragmas."], TERM % ("", "")),
    "Clash": ("Clash is a subcontract of Base.", ["Logic pragmas."], TERM % ("", JOIN.replace("sas(join, ['Alice'], [], [atom(person, ['Alice'])]", "sas(join, ['Alice'], [], [atom(member, ['Alice'])]"))),
}
UI = """SCREEN Home ABOUT Alice:
    %s
    SHOW Alice: person
    LIST People: PERSONS WITH knows OPENS Person
    LIST Games: "Alice plays Bob at Board" OPENS Game
    Join: Alice may join
    Meet: Alice and Bob may jointly meet, Bob TYPED
SCREEN Person ABOUT Bob:
    SHOW Bob: knows
SCREEN Game ABOUT "Alice plays Bob at Board":
    %s
    SHOW: at
    Move: Alice may move against Bob from Board to Next, Next TYPED
"""
failed = 0


def check(what, ok, got=""):
    global failed
    failed += not ok
    print(what + " ok" if ok else "%s FAILED: %s" % (what, str(got).strip()[:400]))


def run(*a):
    r = subprocess.run(a, capture_output=True, text=True)
    return r.returncode, r.stdout, r.stderr


def main():
    with tempfile.TemporaryDirectory() as t:
        for d in ("gr", "rev", "glp"):
            os.mkdir(os.path.join(t, d))
        open(os.path.join(t, "NAMES.txt"), "w").write("".join("%s | %s | %s | %s | %s\n" % (n, n, n.replace(" ", "-"), n.lower(), n.lower()) for n in CONTRACTS))
        for n, (first, rest, term) in CONTRACTS.items():
            text = "\n".join([n, first] + rest) + "\n"
            for d, s in (("gr", text), ("rev", text)):
                open(os.path.join(t, d, n.replace(" ", "-") + ".txt"), "w").write(s)
            open(os.path.join(t, "glp", n.replace(" ", "-") + ".glp.txt"), "w").write(term)

        for n, want in (("Base", []), ("Play", ["Base"]), ("Heir", ["Base"]), ("Last", ["Base", "Heir"]), ("Two Base", ["Base"]), ("Union", [])):
            c, o, e = run(sys.executable, BUILD, "--supercontracts", t, n)
            check("the supercontracts of %s" % n, c == 0 and o.split() == want, o + e)

        sim = os.path.join(t, "Play.json")
        c, o, e = run(sys.executable, BUILD, t, "Play", sim, t)
        acts = {s["name"]: s for s in json.load(open(sim))["schemas"]} if c == 0 else {}
        check("a subcontract has the acts of its supercontract", list(acts) == ["join", "meet", "move"], e or list(acts))
        d = acts.get("move", {}).get("derived")
        check("a functional phrase gives its last value, and a legal move is the person's to give", d is not None and set(d) == {"Side", "SideTwo"}, d)
        env = json.load(open(sim))["env"] if c == 0 else []
        check("a computable phrase that no act uses is no fact to show", set(env) == {"today", "side", "follows", "lost"}, e or env)
        c, o, e = run(sys.executable, BUILD, t, "Clash", os.path.join(t, "Clash.json"), t)
        check("two different acts of one name are refused", c != 0 and "each have an act named join" in e, e or o)

        def uic(home, game, style="", meet="TYPED", sim=sim):
            p, q = os.path.join(t, "Play.ui"), os.path.join(t, "Play.style")
            open(p, "w").write((UI % (home, game)).replace("Bob TYPED", "Bob " + meet))
            open(q, "w").write(style)
            return run("node", UIC, sim, p, "--style", q)
        c, o, e = uic("QUESTIONS", "QUESTIONS")
        check("a complete UI structure is printed, with no warning", c == 0 and json.loads(o)["complete"] and not e, e)
        c, o, e = uic("SHOW Alice: person", "QUESTIONS")
        check("a start screen with no QUESTIONS is refused", c != 0 and "the start screen has no QUESTIONS" in e, e or "printed")
        j, sim2 = json.load(open(sim)), os.path.join(t, "Rested.json")
        next(s for s in j["schemas"] if s["name"] == "move")["pre"].append({"p": "rested", "args": ["Alice"], "neg": False})
        next(s for s in j["schemas"] if s["name"] == "meet")["pre"].append({"p": "knows", "args": ["Alice", "Bob"], "neg": False})
        json.dump(j, open(sim2, "w"))
        c, o, e = uic("QUESTIONS", "QUESTIONS", "STYLE Home:\nMove IS IMPORTANT.\n", sim=sim2)
        check("an important act that needs a fact no act adds is warned of", c == 0 and "warning: the UI style, line 2: Move needs rested, which no act adds" in e, e)
        c, o, e = uic("QUESTIONS", "QUESTIONS", meet="FROM knows", sim=sim2)
        check("an act about a person that no screen about a person offers is warned of", c == 0 and "warning: the UI structure, line 7: Meet on Home picks Bob" in e, e)
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
