#!/bin/sh
# terms.sh TREE [NAME ...] --- is the set of the contracts of each NAME.term, its first line, that of the contracts now?  TREE is as in programs/vglp/cva/platform/term.sh.
# A line for each term, and exit 1 if one is old.  With no NAME it tests each term that is of a digital contract.  The pragmas are not compared, since some terms have lines of their test.  Then it also tests that two contracts with no common subcontract that each declare one predicate name are refused (IVMAT, Section 3, "Renaming").
C=$(cd "$(dirname "$0")" && pwd); P="$C/../../../vglp/cva/compiler/cvgi.py"; TREE=$1; r=0; A=; shift
[ $# -gt 0 ] || { A=1; set -- friendship bonds auction dating denominated encounters rendezvous stays websites constitution disputes organisation; }
W=$(mktemp); trap 'rm "$W"' EXIT
for n in "$@"; do
  case $n in
    dating|rendezvous) c=$(echo "$n" | sed 's/^d/D/; s/^r/R/') ;;
    denominated) c="Digital Denominated Currencies" ;;
    *) c="Digital $(echo "$n" | cut -c1 | tr a-z A-Z)$(echo "$n" | cut -c2-)" ;;
  esac
  if ! python3 "$P" "$TREE" "$c" --terms > "$W" 2>/dev/null; then echo "FAIL $n: $c is not printed"; r=1
  elif [ "$(sed -n 1p "$W")" = "$(sed -n 1p "$C/$n.term")" ]; then echo "ok $n"
  else echo "FAIL $n: the contracts changed since $n.term"; r=1; fi
done
[ -z "$A" ] || case $(python3 "$P" "$TREE" "Digital Coins" "Digital Friendship" --term 2>&1) in
  *"with no common subcontract, each declare knows"*) echo "ok one name of two predicates is refused" ;;
  *) echo "FAIL: Digital Coins and Digital Friendship, which each declare knows, are not refused"; r=1 ;;
esac
exit $r
