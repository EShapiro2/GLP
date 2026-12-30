#!/bin/sh
# types_test.sh --- the test of the types of the values (W6 and W8 of the Calculus), types.sh, on Stays, with a definition of the type place in a module of Stays.  A line for each definition, and exit 1 if types.sh prints of it another thing than it is to print.
D=$(cd "$(dirname "$0")" && pwd); R=$(cd "$D/../../../.." && pwd); T="$R/programs/tests/vglp/cvgi/stays.term"
W=$(mktemp -d "$D/../tmp.XXXXXX"); trap 'rm -r "$W"' EXIT
# types N DEFINITION LINE: with DEFINITION, in place of the type Place, types.sh prints LINE
types() {
  mkdir "$W/$1"; { cat "$D/../algorithms/self.glp"; echo "$2"; } > "$W/$1/self.glp"; echo '%% Type: place = Place.' > "$W/$1/stays.glp"
  ALGORITHMS="$W/$1" sh "$D/types.sh" "$T" > "$W/$1/out" 2>&1
  if grep -qxF "$3" "$W/$1/out"; then echo "ok $2"; else echo "FAIL $2"; cat "$W/$1/out"; fi
}
N='the type of the variable has an agent, and the value is new in the act (W8)'
types 1 'Place ::= at(Constant, Integer).' 'Tagged ::= a_plain(Ans) ; a_motion(Ans_motion) ; a_con(Constant) ; a_Integer(Integer) ; a_String(String) ; a_Value(Value) ; a_Place(Place).' > "$W/1.all" &
types 2 'Place ::= home(Agent) ; at(Constant).' "%% Wrong: digital_stays: List place: $N: Place." > "$W/2.all" &
types 3 'Place ::= at(Street).  Street ::= of(Constant, Agent).' "%% Wrong: digital_stays: List place: $N: Place." > "$W/3.all" &
types 4 'Place ::= town ; in(Place).' '%% Wrong: digital_stays: Book: the type of the variable has recursion, and so is no answer type (W6): Place.' > "$W/4.all" &
wait
cat "$W"/*.all; ! grep -q '^FAIL' "$W"/*.all
