#!/bin/sh
# term.sh TREE SPHERE NAME ... > TERM --- the set of the contracts NAME ... with their supercontracts, as compile.sh reads it, a file of seven lines.
# TREE is the tree of the sphere that ../compiler/cvgi.py reads, and SPHERE the directory of its contracts, calculus/digital of the branch spheres, with the pragmas of each contract C in C/interface-pragmas.txt, C/implementation-pragmas.txt and C/logic-pragmas.txt.
# The first five lines and the seventh, the texts of the contracts, are those of cvgi.py --terms.  The sixth is pragmas([text(C, KIND, LINES), ...]): the lines of the pragmas of each contract that the fifth names, as words.
# KIND is interface, implementation or words, the last for the vocabulary of the logic pragmas and the phrases that they declare computable.  A line is line(I, WORDS), I yes if it is indented, and a word is w(X), act(N) for [N], label(L) for <L>, p(C) for the sign C, or s for a space.
set -e
D=$(cd "$(dirname "$0")" && pwd)
W=$(mktemp); trap 'rm "$W"' EXIT
T=$1; S=$2; shift 2
python3 "$D/../compiler/cvgi.py" "$T" "$@" --terms > "$W"
sed 5q "$W"
{ printf 'pragmas(['
  for d in "$S"/*/; do
    c=$(basename "$d" | tr 'A-Z-' 'a-z_')
    sed -n 5p "$W" | grep -q "of('$c',\[" || continue
    for k in interface implementation words; do
      f="$d$k-pragmas.txt"; [ $k = words ] && f="$d/logic-pragmas.txt"
      [ ! -f "$f" ] || LC_ALL=C awk -v c="$c" -v k=$k '
        function add(t) { o = o (o == "" ? "" : ",") t }
        function q(t) { gsub(/\\/, "\\\\", t); gsub(/\047/, "\\\047", t); return "\047" t "\047" }
        /^(Interface|Implementation|Logic) pragmas\.[ \r]*$/ { on = 1; next }
        !on || /^[ \r]*$/ || (k == "words" && !/^(Vocabulary|Computable): /) { next }
        { sub(/[ \r]+$/, ""); i = /^ /; sub(/^ +/, ""); o = ""
          while ($0 != "") {
            if (match($0, /^ +/)) { add("s"); n = RLENGTH }
            else if (match($0, /^\[[^]\[]+\]/)) { n = RLENGTH; add("act(" q(substr($0, 2, n - 2)) ")") }
            else if (match($0, /^<[^<>]+>/)) { n = RLENGTH; add("label(" q(substr($0, 2, n - 2)) ")") }
            else if (match($0, /^[A-Za-z0-9_\200-\377]+/)) { n = RLENGTH; add("w(" q(substr($0, 1, n)) ")") }
            else { n = 1; add("p(" q(substr($0, 1, 1)) ")") }
            $0 = substr($0, n + 1) }
          printf "%sline(%s,[%s])", (m++ ? "," : "\ntext(\047" c "\047," k ",["), (i ? "yes" : "no"), o }
        END { if (m) printf "])" }' "$f"
    done
  done | sed 1d | paste -sd, - | tr -d '\n'
  printf '])\n'; }
sed -n 6p "$W"
