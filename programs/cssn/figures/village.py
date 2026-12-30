#!/usr/bin/env python3
# The village figure of CSSN, Section 4.6, "Village Demonstration" (figures/cssn-village.png): one panel per agent, the narrative of the agent's screen in the run of play_village (programs/cssn/plays.glp).  The narrative is read off the screen the scripted person reports (person.glp): each request the person makes, did(R); each approval it gives, gave(K, yes); and, from each view the agent writes, view(Id, S, K, A, Ts), what changed in the machine state S since the last view: a person known, but where the same view adds them as a friend, a friend, a ward or a guardian gained or lost, an identity established, a group created, joined, left or closed, a member listed or no longer, the agent retired, and a message received, from a friend or in a group.  Nothing is added that the screens do not show.
#
#   python3 programs/cssn/figures/village.py <log> [<png>]
#
# <log> is the REPL's output of play_village(A, B, G, F, C, D, E), or cascade/Children/run.log, whose first seven lists are the screens of alice, bob, grace, frank, carol, dave and eve, in that order; <png> defaults to programs/cssn/figures/cssn-village.png.  The font is Calibri where it is installed (the style guide: never Arial), with Helvetica in its place where it is not.

import os
import re
import sys

from PIL import Image, ImageDraw, ImageFont

AGENTS = ["alice", "bob", "grace", "frank", "carol", "dave", "eve"]
TITLES = {
    "alice": "Alice (Guardian)",
    "bob": "Bob (Guardian)",
    "grace": "Grace (Guardian)",
    "frank": "Frank (Teacher)",
    "carol": "Carol (Alice's child)",
    "dave": "Dave (Bob and Grace's child)",
    "eve": "Eve (Bob and Grace's child)",
}
ACTS = "1 Coming into the contract · 2 Adult friendships · 3 Child friendships · 4 Child-adult friendships · 5 Child-managed group · 6 Adult-managed group · 7 Guardians ending · 8 Coming of age"


# --- GLP terms, as the REPL prints them ------------------------------------

class Tok:
    def __init__(self, s):
        self.s = s
        self.i = 0

    def ws(self):
        while self.i < len(self.s) and self.s[self.i] in " \t\n":
            self.i += 1

    def peek(self):
        self.ws()
        return self.s[self.i] if self.i < len(self.s) else ""


def parse(t):
    c = t.peek()
    if c == "[":
        t.i += 1
        items = []
        if t.peek() == "]":
            t.i += 1
            return ("list", items)
        while True:
            items.append(parse(t))
            c = t.peek()
            if c == ",":
                t.i += 1
                continue
            if c == "|":
                t.i += 1
                parse(t)
                if t.peek() != "]":
                    raise ValueError("list tail at %d" % t.i)
                t.i += 1
                return ("list", items)
            if c == "]":
                t.i += 1
                return ("list", items)
            raise ValueError("list at %d: %r" % (t.i, t.s[t.i:t.i + 20]))
    if c == "'":
        j = t.i + 1
        out = []
        while True:
            if t.s[j] == "\\":
                out.append(t.s[j + 1])
                j += 2
                continue
            if t.s[j] == "'":
                if j + 1 < len(t.s) and t.s[j + 1] == "'":
                    out.append("'")
                    j += 2
                    continue
                break
            out.append(t.s[j])
            j += 1
        t.i = j + 1
        name = "".join(out)
    else:
        m = re.compile(r"[A-Za-z0-9_]+").match(t.s, t.i)
        if not m:
            raise ValueError("term at %d: %r" % (t.i, t.s[t.i:t.i + 20]))
        name = m.group(0)
        t.i = m.end()
    if t.i < len(t.s) and t.s[t.i] == "(":
        t.i += 1
        args = []
        while True:
            args.append(parse(t))
            c = t.peek()
            t.i += 1
            if c == ",":
                continue
            if c == ")":
                return (name, args)
            raise ValueError("args at %d" % t.i)
    return (name, [])


def screens(path):
    found = []
    for line in open(path, encoding="utf-8"):
        line = re.sub(r"^(GLP> )+", "", line.rstrip("\n"))
        m = re.match(r"^[A-Z][A-Za-z0-9_]* = (\[.*)$", line)
        if m:
            found.append(parse(Tok(m.group(1)))[1])
    if len(found) < 7:
        sys.exit("village.py: %s holds %d screens, not seven" % (path, len(found)))
    return dict(zip(AGENTS, found[:7]))


# --- The narrative -----------------------------------------------------------

def name(t):
    return t[0].capitalize()


def text(x):
    # speech(utterance(T), P): the utterance's text
    while x[0] == "speech":
        x = x[1][0]
    if x[0] == "utterance":
        return x[1][0][0]
    return x[0]


def author(x):
    # speech(utterance(T), P): its author P
    return name(x[1][1])


def group(n):
    return text(n)


def says(t):
    return "“%s”" % t


def pair(a):
    return "%s–%s" % (name(a[0]), name(a[1]))


def request(me, r):
    if r[0] != "propose":
        return None
    f, a = r[1][0]
    if f == "establish":
        return "Establishing my identity"
    if f == "enter":
        return "Entering %s as my child" % name(a[0])
    if f == "make_guardian":
        return "Making %s a guardian of %s" % (name(a[0]), name(a[1]))
    if f == "acquaint":
        return "Asking to come to know %s" % name(a[1])
    if f == "introduce":
        return "Introducing %s to %s" % (name(a[2]), name(a[0]))
    if f == "befriend":
        return "Offering %s friendship" % name(a[1])
    if f == "message":
        return "Sending %s to %s" % (says(text(a[2])), name(a[0]))
    if f in ("child_acquaint", "children_acquaint"):
        return "Proposing %s acquaintance" % pair(a)
    if f in ("child_befriend", "children_befriend", "children_of_one_guardian_befriend"):
        return "Proposing %s friendship" % pair(a)
    if f == "create":
        return "Creating the group %s" % group(a[1])
    if f == "child_create":
        return "Creating the group %s, with %s" % (group(a[2]), name(a[1]))
    if f == "children_join":
        return "Inviting %s to %s" % (name(a[0]), group(a[4]))
    if f == "child_join":
        return "Inviting %s to %s, with %s" % (name(a[0]), group(a[3]), name(a[2]))
    if f in ("post_own", "child_post_own"):
        return "Posting %s to %s" % (says(text(a[1])), group(a[2]))
    if f in ("post", "child_post"):
        return "Posting %s to %s" % (says(text(a[2])), group(a[3]))
    if f in ("leave", "child_leave"):
        return "Leaving %s" % group(a[2])
    if f == "child_unfriend":
        return "Ending %s's friendship with %s" % (name(a[0]), name(a[1]))
    if f == "child_withdraw":
        return "Ending %s's membership of %s" % (name(a[0]), group(a[3]))
    if f == "guardian_close":
        return "Closing %s" % group(a[2])
    if f == "of_age":
        return "Declaring %s of age" % name(a[0])
    sys.exit("village.py: no words for the request %s" % f)


def approval(me, k):
    f, a = k
    if f == "make_guardian":
        return "Agreeing to be %s's guardian" % name(a[1])
    if f == "acquaint":
        return "Agreeing to come to know %s" % name(a[0])
    if f == "introduce":
        return "Accepting %s's introduction of %s" % (name(a[1]), name(a[2]))
    if f in ("child_acquaint", "children_acquaint"):
        return "Approving %s acquaintance" % pair(a)
    if f == "befriend":
        return "Accepting %s's friendship" % name(a[0])
    if f in ("child_befriend", "children_befriend", "children_of_one_guardian_befriend"):
        return "Approving %s friendship" % pair(a)
    if f == "child_create":
        return "Approving %s's group %s" % (name(a[0]), group(a[2]))
    if f == "children_join":
        return "Approving %s joining %s" % (name(a[0]), group(a[4]))
    if f == "child_join":
        return "Approving %s joining %s" % (name(a[0]), group(a[3]))
    sys.exit("village.py: no words for the approval %s" % f)


def changes(me, old, new):
    added = [x for x in new if x not in old]
    removed = [x for x in old if x not in new]
    lines = []
    closed = [x[1][0] for x in removed if x[0] == "leader"]
    for x in removed:
        f, a = x
        if f == "friend":
            lines.append(("result", "No longer friends with %s" % name(a[0])))
        elif f == "guardian":
            lines.append(("result", "No longer %s's guardian" % name(a[0])))
        elif f == "has_guardian":
            lines.append(("result", "%s is no longer my guardian" % name(a[0])))
        elif f == "member":
            lines.append(("result", ("Closed %s" if a[0] in closed else "Left %s") % group(a[0])))
        elif f == "listed" and a[0][0] != me and a[1] not in closed:
            lines.append(("result", "%s left %s" % (name(a[0]), group(a[1]))))
    befriended = [x[1][0] for x in added if x[0] == "friend"]
    # The machine state has its newest atom first: the lines are in the order the atoms came.
    for x in reversed(added):
        f, a = x
        if f == "knows" and a[0] not in befriended:
            lines.append(("result", "Now knows %s" % name(a[0])))
        elif f == "identity":
            lines.append(("result", "Identity established"))
        elif f == "friend":
            lines.append(("result", "Now friends with %s" % name(a[0])))
        elif f == "guardian":
            lines.append(("result", "%s is my ward" % name(a[0])))
        elif f == "has_guardian":
            lines.append(("result", "%s is my guardian" % name(a[0])))
        elif f == "member":
            lines.append(("result", ("Created %s" if a[1][0] == me else "Joined %s") % group(a[0])))
        elif f == "listed" and a[0][0] != me:
            lines.append(("result", "%s joined %s" % (name(a[0]), group(a[1]))))
        elif f == "message":
            lines.append(("message", "%s (%s)" % (says(text(a[1])), author(a[1]))))
        elif f == "group_message":
            # group_message(p, x, n, a): x, of the author p, in the group n of the leader a
            lines.append(("message", says(text(a[1])) + (" (%s)" % name(a[0]) if a[0] == a[3] else " (%s, via %s)" % (name(a[0]), name(a[3])))))
        elif f == "retired":
            lines.append(("result", "Retired"))
    return lines


def narrative(me, screen):
    lines = []
    last = []
    for e in screen:
        f, a = e
        if f == "view":
            state = a[1][1]
            lines += changes(me, last, state)
            last = state
        elif f == "did":
            r = request(me, a[0])
            if r:
                lines.append(("request", r))
        elif f == "gave" and a[1][0] == "yes":
            lines.append(("request", approval(me, a[0])))
        elif f == "refused":
            lines.append(("result", "%s: %s" % (f, a[0][0])))
    return lines


# --- The picture -------------------------------------------------------------

def font(size, bold=False, italic=False):
    calibri = "/Applications/Microsoft Word.app/Contents/Resources/DFonts/"
    names = {(False, False): "Calibri.ttf", (True, False): "Calibrib.ttf", (False, True): "Calibrii.ttf", (True, True): "Calibriz.ttf"}
    p = calibri + names[(bold, italic)]
    if os.path.exists(p):
        return ImageFont.truetype(p, size)
    if not os.path.exists("/System/Library/Fonts/Helvetica.ttc"):
        # A machine that is no Mac: the font Pillow carries, for a look at the figure and not for the paper.
        return ImageFont.load_default(size)
    return ImageFont.truetype("/System/Library/Fonts/Helvetica.ttc", size, index=1 if bold else 0)


COLORS = {
    "alice": (63, 72, 170), "bob": (46, 125, 110), "grace": (122, 82, 150), "frank": (92, 104, 112),
    "carol": (112, 122, 196), "dave": (92, 160, 146), "eve": (160, 128, 180),
}
INK = {"request": (20, 20, 20), "result": (32, 110, 92), "message": (40, 50, 150)}


def draw(screens_by_agent, out):
    stories = {a: narrative(a, screens_by_agent[a]) for a in AGENTS}
    S = 2
    W = 1600 * S
    pad = 14 * S
    line = 23 * S
    head = 34 * S
    f_line = font(17 * S)
    f_req = font(17 * S)
    f_msg = font(17 * S, italic=True)
    f_head = font(18 * S, bold=True)
    f_title = font(26 * S, bold=True)
    f_acts = font(15 * S)
    rows = [AGENTS[:4], AGENTS[4:]]
    heights = [max(len(stories[a]) for a in row) * line + head + 2 * pad for row in rows]
    top = 60 * S + 34 * S
    H = top + sum(heights) + pad
    img = Image.new("RGB", (W, H), (255, 255, 255))
    d = ImageDraw.Draw(img)
    d.rectangle([0, 0, W, 60 * S], fill=(40, 96, 84))
    t = "CSSN Village"
    tw = d.textlength(t, font=f_title)
    d.text(((W - tw) / 2, 14 * S), t, font=f_title, fill=(255, 255, 255))
    d.rectangle([0, 60 * S, W, top], fill=(232, 242, 238))
    d.text((pad, 60 * S + 8 * S), ACTS, font=f_acts, fill=(30, 30, 30))
    y = top
    for row, h in zip(rows, heights):
        cw = W / len(row)
        for i, a in enumerate(row):
            x0 = int(i * cw)
            x1 = int((i + 1) * cw)
            c = COLORS[a]
            d.rectangle([x0, y, x1, y + head], fill=c)
            d.text((x0 + pad, y + 7 * S), TITLES[a], font=f_head, fill=(255, 255, 255))
            d.rectangle([x0, y + head, x1, y + h], fill=tuple(int(v + (255 - v) * 0.9) for v in c))
            d.line([x1, y, x1, y + h], fill=(200, 200, 200), width=S)
            ly = y + head + pad
            for kind, s in stories[a]:
                fnt = f_msg if kind == "message" else (f_req if kind == "request" else f_line)
                indent = 10 * S if kind == "request" else 0
                while d.textlength(s, font=fnt) > cw - 2 * pad - indent and len(s) > 4:
                    s = s[:-2] + "…" if not s.endswith("…") else s[:-2] + "…"
                d.text((x0 + pad + indent, ly), s, font=fnt, fill=INK[kind])
                ly += line
        y += h
        d.line([0, y, W, y], fill=(200, 200, 200), width=S)
    img.save(out)
    return {a: len(stories[a]) for a in AGENTS}


if __name__ == "__main__":
    if len(sys.argv) not in (2, 3):
        sys.exit("usage: village.py <log> [<png>]")
    here = os.path.dirname(os.path.abspath(__file__))
    out = sys.argv[2] if len(sys.argv) == 3 else os.path.join(here, "cssn-village.png")
    counts = draw(screens(sys.argv[1]), out)
    print("%s: %s" % (out, ", ".join("%s %d lines" % (a, counts[a]) for a in AGENTS)))
