#!/bin/sh
# types.sh TERM [MOTIONS [TYPES [FIELDS]]] --- the types of the values in the acts of the contracts of TERM: what types.glp.txt prints.  Exit 1 with a line "%% Wrong" for each variable whose type is not as W6 and W8 of the Calculus require.
# Its last line, kinds(...), has the kind of each value of an answer, for tables.glp.txt, with MOTIONS the list of the predicates of the motion phrases, TYPES that of the types of the fields of procedures, and FIELDS what the pragmas print of the motion phrases that no act has.
# types.sh --value LINE [TYPES] --- the line "Value ::= ..." of the tables, with the terms of ../algorithms/self.glp and of TYPES that it has not, and then the other definitions there.
# ALGORITHMS is the directory of the modules, for a test, in place of ../algorithms.
set -e
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd); A=${ALGORITHMS:-$D/../algorithms}
# Each definition of self.glp on a line, with no comment.
defs() { sed 's/%.*//' "$A/self.glp" | tr '\n' ' ' | tr -s ' ' | sed 's/\. */.\
/g' | grep '::='; }
BASE='^ *\(Value\|Part\|Parts\|Values\|Agent\|YesNo\|Rows\|Rel\|Store\|Bound\) *::='
if [ "$1" = --value ]; then
  # The alternatives of Value, one on a line.
  alts() { sed 's/^ *Value *::= *//; s/ *\. *$//; s/ *; */\
/g'; echo; }
  { printf '%s\n' "$2" | alts; defs | grep '^ *Value *::=' | alts
    for t in $(echo "$3" | tr -d "[]'" | tr ',' ' '); do case $t in Value|Agent|Constant|Integer|String|Bound) ;; *) defs | grep "^ *$t *::=" | sed 's/^[^:]*::=/Value ::=/' | alts | grep '(' || true;; esac; done; } | grep . |
    awk '{ f = $0; sub(/\(.*/, "", f); if (!(f in seen)) { seen[f] = 1; o = o (o == "" ? "" : " ; ") $0 } } END { print "Value ::= " o "." }'
  defs | grep -v "$BASE" | sed 's/^ *//'
  exit
fi
T=$1; MOTIONS=${2:-[]}; TYPES=${3:-[]}; FIELDS=${4:-[]}; W=$(mktemp -d "$D/tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
cat "$D/../compiler/cvgi.glp" "$D/tables.glp.txt" "$D/offers.glp.txt" "$D/algorithms.glp.txt" "$D/pragmas.glp.txt" "$D/buttons.glp.txt" "$D/types.glp.txt" > "$W/types.glp"
MAPS=$(for f in "$A"/*.glp; do sed -n "s/^%% Type: \(.*\) = \([A-Z][A-Za-z0-9_]*\)\.\$/map('$(basename "$f" .glp)','\1','\2')/p" "$f"; done | paste -sd, -)
DEFS=$(defs | awk '
  { sub(/^ */, ""); n = $1; sub(/^[^:]*::= */, ""); sub(/ *\. *$/, ""); k = split($0, as, / *; */); o = ""
    for (i = 1; i <= k; i++) { a = as[i]; o = o (i > 1 ? "," : "")
      if (a ~ /^\[/) { gsub(/[][ ]/, "", a); o = o "a_term(list,[" (a == "" ? "" : q(a, "|")) "])" }
      else if (a ~ /^[A-Z]/) o = o "a_name(\047" a "\047)"
      else { f = a; sub(/\(.*/, "", f); r = ""; if (a ~ /\(/) { r = a; sub(/^[^(]*\(/, "", r); sub(/\) *$/, "", r); gsub(/ /, "", r); r = q(r, ",") }; o = o "a_term(\047" f "\047,[" r "])" } }
    printf "%stdef(\047%s\047,[%s])", (m++ ? "," : ""), n, o }
  function q(s, c, p, j, l, t) { l = split(s, p, c == "|" ? "[|]" : ","); for (j = 1; j <= l; j++) t = t (j > 1 ? "," : "") "\047" p[j] "\047"; return t }')
{ echo "load ../${W#"$R/"}/types.glp"; echo ":limit 2000000000"
  printf 'types(%s,%s,%s,[%s],[%s],%s,%s,%s).\n' "$(sed -n 1p "$T")" "$(sed -n 5p "$T")" "$(sed -n 4p "$T")" "$MAPS" "$DEFS" "$MOTIONS" "$TYPES" "$FIELDS"; echo ":quit"; } |
  (cd "$R/glp_runtime" && ${GLPC:-bin/glpc}) > "$W/out"
sed 's/^GLP> //' "$W/out" | sed -n '/^%% The types of the values/,$p' | { grep -v '^→\|^GLP\|^$\|^red\|Goodbye' || true; } > "$W/types"
grep -q '^%% Wrong\|^kinds(' "$W/types" || { cat "$W/out" >&2; exit 2; }
cat "$W/types"; ! grep -q '^%% Wrong' "$W/types"
