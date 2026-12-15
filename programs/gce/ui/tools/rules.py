#!/usr/bin/env python3
"""rules.py --- the rules of Chess that the drawing program chessboard carries in it.

    python3 programs/gce/ui/tools/rules.py           write them into pictures/chessboard.glp
    python3 programs/gce/ui/tools/rules.py --check   write nothing; print "chessboard same" or "chessboard differs"

chessboard.glp loads on its own (GUI's review of EShapiro2/GLP#229, item 1): it cannot call Chess-functions.glp
through the module linker, whose qualifier is a child directory or a module file (typed-glp-manual 19.4), and
Chess-functions.glp exports only the seven functions of Chess.txt.  So the part of Chess-functions.glp it needs,
its types, as_constant and its procedures over terms, is copied into it, after the line MARK, by this tool, and
Section GCE checks the copy is what Chess-functions.glp has now.  Standard library only.
"""
import os, sys
GLP = os.path.dirname(os.path.dirname(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))))
SRC = os.path.join(GLP, "programs/gce/chess/Chess-functions.glp")
DST = os.path.join(GLP, "programs/gce/ui/pictures/chessboard.glp")
MARK = "%% ======== Chess's rules, copied from ../../chess/Chess-functions.glp by ../tools/rules.py; do not edit below"

def part(lines, first, last=None):
    """The lines from the one that starts with first to the one that starts with last, both kept (or to the end)."""
    i = next(k for k, l in enumerate(lines) if l.startswith(first))
    if last is None:
        return lines[i:]
    j = next(k for k in range(i, len(lines)) if lines[k].startswith(last))
    return lines[i:j + 1]

def rules():
    L = open(SRC, encoding="utf-8").read().split("\n")
    out = []
    out += part(L, "Cells ::=", "Move ::=") + [""]
    out += part(L, "PosRead ::=", "MoveRead ::=") + [""]
    out += part(L, "%% A string as a constant", "as_constant(") + [""]
    out += part(L, "%% the term read from a constant")
    return "\n".join(out).rstrip("\n") + "\n"

def main():
    s = open(DST, encoding="utf-8").read()
    own = s.split("\n" + MARK + "\n")[0].rstrip("\n")
    new = own + "\n\n" + MARK + "\n\n" + rules()
    if "--check" in sys.argv[1:]:
        print("chessboard same" if new == s else "chessboard differs")
        return 0 if new == s else 1
    open(DST, "w", encoding="utf-8").write(new)
    print("chessboard written")
    return 0

if __name__ == "__main__":
    sys.exit(main())
