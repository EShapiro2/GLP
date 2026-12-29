#!/usr/bin/env python3
"""agentfirst.py --- a fact begins with its agent (the Calculus, Section 2: 'A sequence of words and places whose first
place is of an agent is a phrase'; Section 3: each atom is of an agent).  Contracts of today have phrases whose first
place is not their agent, 'the current date is e, for x', and facts of numbers with no agent, 'Pot is Sum plus Total'.
spheres.py writes each of them with its agent first, 'Alice sees that Sum plus Total is Pot', with the value of a
functional phrase in its last place, and declares the facts of numbers in the vocabulary of each contract that has one.
A text that has the new forms stays as it is.  When the owners' texts have them, this file goes."""
import re

PLACE = r"(?:[A-Z][A-Za-z0-9]*|[a-z]|\d+)"
B, E = r"(?<![A-Za-z0-9*'’])", r"(?![A-Za-z0-9'’])"

# An item of a vocabulary as it was -> as it is: the phrase, its atom, and whether it is functional.  A phrase that ends
# with ', for x' and is not here has 'x sees that' in its place, and keeps its atom.
NEW = {
    "d is for the profile of x": [("x sees that d is for the profile of x", None, False)],
    "x stays backed in z": [("z sees that x stays backed", None, False)],
    "at least as many persons voted on m in z as z has officers": [("z sees that at least as many persons voted on m as z has officers", None, False)],
    "x has asked y for issuers": [("y has x's request for issuers", None, False)],
    "p asks x's d to decide by consensus": [("x sees that p asks x's d to decide by consensus", None, False)],
    "p asks x's d to decide by a majority": [("x sees that p asks x's d to decide by a majority", None, False)],
    "m keeps the bylaws of z egalitarian": [("z sees that m keeps the bylaws of z egalitarian", None, False)],
    "m keeps the purpose of z": [("z sees that m keeps the purpose of z", None, False)],
    "y has paid z the fee": [("z has the fee of y", None, False)],
    "y is closer to x by more than e than some person pointed to by x": [("x sees that y is closer to x by more than e than some person pointed to by x", None, False)],
    "y is furthest from x among the persons x points to": [("x sees that y is furthest from x among the persons x points to", None, False)],
    "no check-in at l is recorded on the first night while x is at the place": [("x sees that no check-in at l is recorded on the first night while x is at the place", None, False)],
    "the votes decide m according to the bylaws of z": [("z sees that the votes decide m according to the bylaws of z", None, False)],
    "the bylaws of z entitle x to propose motions": [("x sees that the bylaws of z entitle x to propose motions", None, False)],
    "the bylaws of z entitle x to vote on m": [("x sees that the bylaws of z entitle x to vote on m", None, False)],
    "y is the bidder on x's call c whose admissible bid has the highest score, ties broken as the terms say":
        [("x sees that y is the bidder on x's call c whose admissible bid has the highest score, ties broken as the terms say", None, False)],
    "p suits x in z": [("x sees that p suits x in z", None, False)],
    "the current date is e, for x": [("x sees that the current date is e", None, True)],
    "n is a budget of a new post, for x": [("x sees that n is a budget of a new post", None, False)],
    "the gossip protocol forwards p to y with m of the rest of n, for x": [("x sees that the gossip protocol forwards p to y from the rest of n with m", None, True)],
    "the gossip protocol leaves x n of p": [("x sees that the gossip protocol leaves of p the budget n", None, True)],
    "x has s as public pages": [("x has as public pages s", None, True)],
    "x has t as a first homepage": [("x has as a first homepage t", None, True)],
    "p carries the public key of k, for x": [("x sees that p carries the public key of k", None, True)],
    "d is named by the one of p and q whose public key has the smaller hash, for x": [("x sees that the one of p and q whose public key has the smaller hash names d", None, True)],
    "n is the arbiter's fee of k, for w": [("w sees that the terms of k set the arbiter's fee at n", None, True)],
}
for _l in 'lj':
    NEW["p is the customer's release of %s on cancellation, for x" % _l] = [("x sees that the customer's release of %s on cancellation is p" % _l, None, True)]
    NEW["q is the provider's release of %s on cancellation, for x" % _l] = [("x sees that the provider's release of %s on cancellation is q" % _l, None, True)]
    NEW["the terms of %s set the payment at n and the deposit at m, for x" % _l] = [
        ("x sees that the terms of %s set the payment at n" % _l, "payment(x,%s,n)" % _l, True),
        ("x sees that the terms of %s set the deposit at m" % _l, "deposit(x,%s,m)" % _l, True)]
NEW["p is the release of c to x on arrival, for w"] = [("w sees that the release of c to x on arrival is p", None, True)]
NEW["p is the release of c to x on cancellation, for w"] = [("w sees that the release of c to x on cancellation is p", None, True)]
NEW["the fare and the deposit of x's call c are n and m z-coins"] = [
    ("x sees that the fare of x's call c in z-coins is n", "fare(x,c,z,n)", True),
    ("x sees that the deposit of x's call c in z-coins is m", "fare_deposit(x,c,z,m)", True)]
# A phrase defined by such phrases, which had no agent either: its new left side; None, the definition goes, since the
# phrase is now one of the vocabulary.
DEFS = {
    "the terms of l release p to the customer and q to the provider on cancellation": "x sees that the terms of l release p to the customer and q to the provider on cancellation",
    "the terms of j release p to the customer and q to the provider on cancellation": "x sees that the terms of j release p to the customer and q to the provider on cancellation",
    "the terms of c release p to x and q to y on arrival": "w sees that the terms of c release p to x and q to y on arrival",
    "the terms of c release p to x and q to y on cancellation": "w sees that the terms of c release p to x and q to y on cancellation",
    "the terms of k set the arbiter's fee at n": None,
}
NUMBERS = [      # the facts of numbers: as they were, as they are, the atom, functional
    ("n is m plus k", "x sees that m plus k is n", "sum(x,m,k,n)", True),
    ("n is m times k", "x sees that m times k is n", "product(x,m,k,n)", True),
    ("n is at most m", "x sees that n is at most m", "le(x,n,m)", False),
    ("n is at least m", "x sees that n is at least m", "ge(x,n,m)", False),
    ("n is more than m", "x sees that n is more than m", "gt(x,n,m)", False),
    ("n is less than m", "x sees that n is less than m", "lt(x,n,m)", False),
]


# The denial of a phrase of NEW in the words of its verb.
DENIED = {"x has not asked y for issuers": "y does not have x's request for issuers", "y has not paid z the fee": "z does not have the fee of y"}


def places(t):
    """The places of a phrase, its single letters; the d and e of Local Overlay are constants, and are here alike."""
    return list(dict.fromkeys(re.findall(r"(?<![A-Za-z'’-])([a-z])(?![A-Za-z’])(?!'[a-rt-z])", re.sub(r"\ba (?=[a-z]{2,}|\()", "", t))))


def rx(t, holder=None):
    """A phrase as a pattern, but in a phrase that has it after ', or ' (Local Overlay): a name in each place, and an optional ' for NAME' at its end where holder is a place."""
    out, seen = [], set()
    ps = set(places(t))
    for tok in re.split(r"(?<![A-Za-z'’-])([a-z])(?![A-Za-z’])", t):
        if tok in ps and len(tok) == 1:
            out.append("(?P=%s)" % tok if tok in seen else "(?P<%s>%s)" % (tok, PLACE))
            seen.add(tok)
        else:
            out.append(re.escape(tok))
    return B + r"(?<!sees that )(?<!, or )" + "".join(out) + E + (r"(?:,? for (?P<%s>%s)%s)?" % (holder, PLACE, E) if holder else "")


def put(t, b):
    return re.sub(r"(?<![A-Za-z'’-])([a-z])(?![A-Za-z’])", lambda m: b.get(m.group(1), m.group(1)), t)


def table(items):
    """(pattern, new phrases, the place of the agent)"""
    out = []
    for old, new in sorted(items.items(), key=lambda kv: -len(kv[0])):
        m = re.search(r", for ([a-z])$", old)
        out.append((re.compile(rx(old[:m.start()] if m else old, m and m.group(1))), [n for n, _, _ in new], places(new[0][0])[0]))
    out += [(re.compile(rx(o)), [n], first_letter(n)) for o, n in DENIED.items()]
    for old, new in DEFS.items():
        if new:
            out.append((re.compile(rx(old)), [new], new[0]))
        else:
            out.append((re.compile(rx(old)), ["x sees that " + old], 'x'))
    return out


def facts(s, actor, rules, used=None):
    """The facts of the text s, each with its agent first."""
    for pat, new, ag in rules:
        def f(m):
            b = {k: v for k, v in m.groupdict().items() if v}
            if ag not in b:
                if not actor:
                    raise SystemExit("agentfirst.py: no agent for %r in %r" % (m.group(0), s[:200]))
                b[ag] = actor
            if used is not None:
                used.update(new)
            fs = [put(n, b) for n in new]
            if len(fs) == 1:
                return fs[0]
            return ", ".join(fs) if re.match(r", | and ", s[m.end():]) else "\0" + " and ".join(fs)
        s = pat.sub(f, s)
        s = s.replace(" and \0", ", ").replace("\0", "")
    return s


def sentences(l):
    """A clause as its sentences that are acts: (text, the act's name)."""
    out = []
    for x in re.split(r"(?<=\.) (?=[A-Z][A-Za-z' -]*: )", l):
        if out and re.fullmatch(r"\d+\. \S [^:]*\.", out[-1]):      # '4. ○ Escrow.', the title of the clause
            out[-1] += " " + x
        else:
            out.append(x)
    return out


CITE = re.compile(r"^((?:[A-Z][\w'-]*)(?: (?:and )?[A-Z][\w'-]*)*):(\d+)(?: ([A-Z][^,.]*?))?(?=[,.])")


def body(sent):
    """An act without its number, its title and its name: (name, text)."""
    s = re.sub(r"^\d+\. \S ", "", sent)
    parts = re.match(r"^((?:[A-Z][^:.]*\. )?)(?:([A-Z][A-Za-z' -]*): )(.*)$", s, re.S)
    return (parts.group(2), parts.group(3)) if parts else (None, s)


def actor_of(sent, texts, seen=()):
    """The first of those who take the act: before 'may', the first name of an act that no one wills, or of the act cited."""
    _, t = body(sent)
    m = CITE.match(t)
    if m and m.group(1) in texts:
        c, n, a = m.group(1), m.group(2), m.group(3)
        for l in texts[c].split("\n"):
            if re.match(n + r"\. \S ", l):
                got = [(body(x)[0], x) for x in sentences(l)]
                hit = [x for nm, x in got if a is None or nm == a] or [x for nm, x in got]
                who = {actor_of(x, texts, seen + ((c, n),)) for x in hit}
                if len(who) > 1:
                    raise SystemExit("agentfirst.py: the acts of %s:%s are of %s: cite each by its name: %s" % (c, n, " and ".join(sorted(map(str, who))), sent[:80]))
                return who.pop()
        return None
    m = re.match(r"(?:The \w+ )?(?:[^,.]*? )??([A-Z][a-z]\w*)\b", t)
    return m.group(1) if m else None


def first_letter(t):
    return (places(t) or [None])[0]


def agent_first(name, text, texts, parents, have):
    """The Logic pragmas of the contract name with each fact's agent first; texts, those of its sphere as they were, by
    which the act that a citation names is read; have, the facts of numbers that each contract it is written from
    declares, name -> phrases, to which its own are added."""
    items = dict(NEW)
    for v in re.findall(r"(?m)^Vocabulary: (.*)\.$", "\n".join(texts[c] for c in [name] + lineage(name, parents) if c in texts)):
        for it in v.split("; "):
            t = it.rsplit(" = ", 1)[0]
            m = re.search(r", for ([a-z])$", t)
            if m and t not in items:
                items[t] = [("%s sees that %s" % (m.group(1), t[:m.start()]), None, False)]
    rules = table(items)
    numbers = [(re.compile(rx(o)), [n], "x") for o, n, _, _ in NUMBERS]
    used, lines, out, fun = set(), text.split("\n"), [], []
    own = lambda t: items.get(t)
    pragmas = False
    for i, l in enumerate(lines):
        if l == "Logic pragmas.":
            pragmas = True
        elif i < 2 or not l:
            pass
        elif not pragmas:
            if re.match(r"\d+\. ", l):
                l = " ".join(facts(facts(x, actor_of(x, texts), rules), actor_of(x, texts), numbers, used) for x in sentences(l))
                if "is the author of" in l:
                    used.add("x is the author of t")
        elif l.startswith("Vocabulary: "):
            vs = []
            for it in l[len("Vocabulary: "):-1].split("; "):
                t, atom = it.rsplit(" = ", 1)
                vs += ["%s = %s" % (n, a or atom) for n, a, _ in own(t)] if own(t) else [it]
                fun += [n for n, _, fn in own(t) or [] if fn]
            l = "Vocabulary: " + "; ".join(vs) + "."
        elif re.match(r"(Computable|Functional|Persistent|Reflexive|Environment): ", l):
            k, v = l[:-1].split(": ", 1)
            l = "%s: %s." % (k, "; ".join(n for t in v.split("; ") for n in ([x for x, _, _ in own(t)] if own(t) else [t])))
        elif ": " in l:
            m = re.match(r"(.*?)((?:, which requires (?:that )?.*?)?): (.*)$", l)
            left, req, right = m.groups()
            if left in DEFS:
                if DEFS[left] is None:
                    continue
                left = DEFS[left]
            ag = first_letter(left[len("After "):] if left.startswith("After ") else left)
            g = lambda s: facts(facts(s, ag, rules), ag, numbers, used)
            l = left + g(req) + ": " + g(right)
        out.append(l)
    # what the contract declares anew
    got = set().union(*[have.get(p, set()) for p in lineage(name, parents)]) if lineage(name, parents) else set()
    facts_ = [(n, a, fn) for _, n, a, fn in NUMBERS] + [("x is the author of t", "author(x,t)", False)]
    decl = "\n".join(out)
    new = [(n, a, fn) for n, a, fn in facts_ if n in used and n not in got and n + " = " not in decl]
    have[name] = {n for n, _, _ in new} | {n for n, _, _ in facts_ if n + " = " in decl}
    if new:
        k = next((i for i, l in enumerate(out) if l.startswith("Vocabulary: ")), None)
        if k is None:
            out.insert(out.index("Logic pragmas.") + 1, "Vocabulary: " + "; ".join("%s = %s" % (n, a) for n, a, _ in new) + ".")
        else:
            out[k] = out[k][:-1] + "; " + "; ".join("%s = %s" % (n, a) for n, a, _ in new) + "."
    comp = [n for n, _, _ in new] + [n for n in fun if n.endswith("the current date is e")]
    fun += [n for n, _, fn in new if fn]
    for word, ns in (("Computable", comp), ("Functional", fun)):
        there = {t for l in out if l.startswith(word + ": ") for t in l[len(word) + 2:-1].split("; ")}
        ns = [n for n in dict.fromkeys(ns) if n not in there]
        if ns:
            k = next((i for i, l in enumerate(out) if l.startswith(word + ": ")), None)
            if k is None:
                while out and not out[-1]:
                    out.pop()
                out += ["%s: %s." % (word, "; ".join(ns)), ""]
            else:
                out[k] = out[k][:-1] + "; " + "; ".join(ns) + "."
    # Time declares the date (Udi, 2026-12-29 20:19 UTC) and the facts of numbers, once for each contract under it: a
    # union has one declaration of a predicate (the Calculus, Operations on well-formed contracts, item 5; CSSN T24, 21:20 UTC)
    for q in [DATE] + [n for _, n, _, _ in NUMBERS]:
        if any(q + " = " in texts.get(p, "") for p in lineage(name, parents)):
            out = [l for l in (undeclared(l, q) for l in out) if l is not None]
    return "\n".join(out)


DATE = "x sees that the current date is e"


def undeclared(l, phrase):
    """The line l without the declaration of phrase; None, l declares nothing more."""
    m = re.match(r"(Vocabulary|Computable|Functional): (.*)\.$", l)
    if not m:
        return l
    its = m.group(2).split("; ")
    keep = [t for t in its if t != phrase and not t.startswith(phrase + " = ")]
    return l if keep == its else "%s: %s." % (m.group(1), "; ".join(keep)) if keep else None


def lineage(n, parents):
    out, todo = [], list(parents.get(n, ()))
    while todo:
        p = todo.pop(0)
        if p not in out:
            out.append(p)
            todo += parents.get(p, ())
    return out


def sphere(texts, parents):
    """The Logic pragmas of a sphere, name -> text, with each fact's agent first."""
    have, done, out = {}, set(), {}

    def do(n):
        if n in done:
            return
        done.add(n)
        for p in parents.get(n, ()):
            do(p)
        if n in texts:
            out[n] = agent_first(n, texts[n], texts, parents, have)
    for n in sorted(texts):
        do(n)
    return out
