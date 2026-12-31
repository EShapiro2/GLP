#!/bin/bash
# Tests for the syntactically-grassroots checker and the compiler
# (programs/gsc).
#
#   bash programs/gsc/test_gsc.sh
#
# GSC's contracts GKK, GSG and GSN (programs/gsc/), GKK the base contract every contract extends, its establish forbidding the identity it adds (GKK:1, GSC b2bb8be), its introductory act acquaint, knows of traceable provenance and introduce's roles joined by knows(q) at p (GSC, Sections 2.1 and 7.1; intro_acts/2 and variants of GKK), GSN being the social network of /Grassroots/GSC Section 3.3, which Section 7.1 certifies by hand by def:syntactically-grassroots, one definition for a contract of agent roles and listed roles (GSC ac7ad63); each read from its file, each schema listing its variables in its head (GSC 0228e79), each extending GKK holding GKK's schemas as GKK.glp writes them; and contracts over GSG, broken in one place each, one per way of failing the three conjuncts of def:syntactically-grassroots; then clause 1 of def:unobstructed on a schema of arity one that forbids the atom it adds; then clause 2 of def:unobstructed with the other agent in a reading role; then contracts declaring a predicate reflexive (GAI's appendix "Contracts with Wards"); then schemas not formed as def:schema requires, refused, a guarding role adding and deleting nothing, admitted, and reading roles (GSC 0380a8a), admitted where a guarding role requires an atom naming them, compiled with their state unchanged, and failing volition otherwise; and those of a schema with no guarding role (GSC c100cdc), admitted with a signature atom and refused without one or as listed roles; then the compilation of Section 5, against the displays of befriend and close in Section 5.1; then small contracts on the speech-act variables of traceable provenance and on volition by connected component, and a contract with a name term based on an agent variable, which def:role does not admit, refused; then the signed speech-act term, on contracts admitted with it and on contracts refused for a signed term where it is forbidden; then contracts with wards (GAI's appendix "Contracts with Wards"), on a fixture of children and parents, on one of children and AI agents, on each broken in one place per clause, on one of children and AI agents whose relay acts require the AI agent's attestation, an atom of h of clause 2 of def:relay, which adds no record of it and is refused, and on it broken in one place per condition of that alternative, on one with a leaving mark and on it broken in one place per clause of def:leaving, and on agent-named contracts with wards (def:sg-wards, CSSN's paper) with a listed role; then contracts with listed roles and name terms over GSN, failing a condition each by a listed role, a listed role refused for the mark ?, and a listed reading role, failing volition or admitted; then listed roles formed otherwise than def:role allows, and schemas whose head is not their variables (def:schema); then the clause of Definition Speech-act schema, tau: H <- B guarded by G, printed from a contract's term (notation.glp, GSC 859a007); then cleared atoms (GSC 327e035): GSN's unfriend in the notation and compiled with K_p, and fixtures on each rule --- a cleared atom puts no edge in the role graph, is no change a role makes, matches no atom its role adds, a wildcard only in an atom marked -, and a schema of arity one that clears supplies nothing under clause 1 of def:unobstructed; then the values speech-act schemas allow (GSC, Section 3.2 and its appendix "Values in Speech-Act Schemas"), which traceable provenance and volition do not concern, a value naming no agent: a contract with numbers certified, def:unobstructed on numbers --- a number required and supplied, or not, by a schema of arity one at a binding satisfying its constraint, a number matched by equality, a number forbidden and added, or not, at such a binding, a value the introduction chooses, a value below every number the contract writes, and a multiplicity, refused, a local state being a set --- and a fixture of each malformation the passage forbids; then signing conditions in a constraint, signed(u, y) and unsigned(u, y) (def:numbers, GSC 10fcc92), accepted with the verdict of the same fixture without them, printed, compiled, and refused where u is no agent role or agent variable or y no speech-act variable; then equalities and inequalities of two speech-act variables or two name terms, as of two agent variables (def:numbers, GSC 6f0bda1), in a schema's constraint and in a count's, a sum's and a quantifier's phi; and the clause syntax, sas(Name, Names, Vars, Head, Body, Constraint, Guards) (GSC 859a007, Sections 3.1 and 3.2): GKK, GSG and GSN so written by their owner, each read from its file, each fault of the reading, and a required k.A with one copy or j copies deleted, read and refused for its multiplicities; then traceable provenance through a safe formula of the body (def:grounded, GSC cd0f73e), a positive and a negative for each way a safe formula names a base or a speech-act variable: an atom of Phi_E held by an agent role, a conjunction, u = v beside a conjunct naming v, a disjunction, and exists Xs (A and phi), Xs not binding it; then the author author(y), the item item(y) and a condition on that utterance in a constraint (def:numbers, GSC 6df39d4), taken as true, read, printed and compiled, and refused elsewhere; then the item item(y) as an argument of an atom (def:numbers, GSC 4401dd6), admitted where y is a speech-act variable an agent role requires, naming no agent, read, printed and compiled, an utterance that def:unobstructed matches against an item and not against a speech act, and refused where no agent role requires y or y is no speech-act variable; then environment predicates over agents (GSC a380dab, def:grounded and def:syntactically-grassroots, the appendix "Values in Speech-Act Schemas"), which have no traceable provenance: an atom added by a schema whose reading role is named only by an environment atom its guarding role requires is untraceable, and traceable where an atom of another predicate names it or where the predicate is not an environment predicate, and an environment predicate is never itself reported untraceable.  The federation extension of speech-act schemas left GSC's paper (GSC f3c4f43) and its checks left with its code (Coordination #7, 2026-10-20).  A contract is its owner's and the checker reads its term (contracts.glp, the header): a fixture that changes one is a variant, given by name and the owner's term.  This script expects GSC's contracts, GKK, GSG and GSN, the checker's fixtures, and, for as_read/2's wrapped forms, GAI's GSNP.glp and Currencies' DGC.glp read unchanged (Code #23, 2026-11-05); every other owner's contract is checked and recorded by Code from its own .glp, by cascade.sh (GSC #8, 2026-10-25 18:26 UTC).  Exits non-zero if any check fails.

set -u
GLP_DIR="$(cd "$(dirname "$0")/../.." && pwd)"
GSC_DIR="$GLP_DIR/programs/gsc/"
PASS=0
FAIL=0

check() {   # check <name> <expected substring> <output>
  if printf '%s' "$3" | grep -qF -- "$2"; then
    echo "  PASS  $1"
    PASS=$((PASS + 1))
  else
    echo "  FAIL  $1"
    echo "        expected: $2"
    FAIL=$((FAIL + 1))
  fi
}

check_not() {
  if printf '%s' "$3" | grep -qF -- "$2"; then
    echo "  FAIL  $1"
    echo "        unexpected: $2"
    FAIL=$((FAIL + 1))
  else
    echo "  PASS  $1"
    PASS=$((PASS + 1))
  fi
}

check_eq() { # check_eq <name> <expected> <actual>
  if [ "$2" = "$3" ]; then
    echo "  PASS  $1"
    PASS=$((PASS + 1))
  else
    echo "  FAIL  $1"
    echo "        expected: $2"
    echo "        got:      $3"
    FAIL=$((FAIL + 1))
  fi
}

squash() { tr -d ' \t\n'; }

run() {     # run <goal> ... ; loads the program, then posts each goal
  local goals=""
  for g in "$@"; do goals="$goals$g\n"; done
  # The REPL's default reduction limit is 10000, which cs18's twenty-eight
  # schemas exceed; :limit is the REPL's knob for it.  Four million since GSC
  # 7e00aba: the search of an introduction with wards over the kinds takes
  # wd_attest_deleted past one million (it took about three quarters of a
  # million before).
  (cd "$GLP_DIR/glp_runtime" \
     && printf "%b" "$GSC_DIR\n:limit 4000000\n$goals:quit\n" | bin/glpc 2>&1)
}

term() {    # term <owner's file> <name> ; the contract's term, as it prints it
  (cd "$GLP_DIR/glp_runtime" \
     && printf '%s\ncontract_named(%s, C).\n:quit\n' "$1" "$2" | bin/glpc 2>&1) \
    | sed -e 's/^\(GLP> \)*//' | grep -E '^C = ' | head -1 | sed -e 's/^C = //'
}

contract_term() {   # contract_term <owner's directory> <name on main> ; the contract's term, by its file and atom under either name of calculus/NAMES.txt: the new file name and the atom of contract_named, the file name in lower case, a hyphen as an underscore, where its file is there, and the name on main otherwise, so the checks hold before and after the renaming (Code #33's task, 2026-11-16 20:57 UTC)
  local dir="$1" old="$2" new atom
  new=$(awk -F' [|] ' -v o="$old" '$1 == o { print $3; exit }' "$GLP_DIR/calculus/NAMES.txt")
  if [ -n "$new" ] && [ -f "$dir/$new.glp" ]; then
    atom=$(printf '%s' "$new" | tr 'A-Z-' 'a-z_')
    term "$dir/$new.glp" "$atom"
  else
    atom=$(printf '%s' "$old" | tr 'A-Z-' 'a-z_')
    term "$dir/$old.glp" "$atom"
  fi
}

instance() { # instance <owner's file> <name> <base's term> ; an instance's contract, instantiate/4 of the bindings and additions its file prints, instance_named(Name, Base, Bindings, Additions), on the base's term, as cascade.sh's read_contract makes it (GSC 22605d6, Definition Parametric contract)
  local out bs a
  out=$(cd "$GLP_DIR/glp_runtime" \
     && printf '%s\ninstance_named(%s, B, Bs, A).\n:quit\n' "$1" "$2" | bin/glpc 2>&1 | sed -e 's/^\(GLP> \)*//')
  bs=$(printf '%s\n' "$out" | grep -E '^Bs = ' | head -1 | sed -e 's/^Bs = //')
  a=$(printf '%s\n' "$out" | grep -E '^A = ' | head -1 | sed -e 's/^A = //')
  run "instantiate($3, $bs, $a, D)." | sed -e 's/^\(GLP> \)*//' | grep -E '^D = ' | head -1 | sed -e 's/^D = //'
}

compiled() { # compiled <fixture> <schema> ; the display, whitespace removed
  run "compile_schema($1, $2)." | sed -n '/begin{align/,/end{align/p' \
    | sed 's/GLP>//' | squash
}

compiled_in() { # compiled_in <name> <term> <schema> ; the display of a contract given as a term
  run "compile_schema_in($1, $2, $3)." | sed -n '/begin{align/,/end{align/p' \
    | sed 's/GLP>//' | squash
}

echo "=== gsc: the syntactically-grassroots checker ==="

# The contracts, each read from its owner's file: one copy, which GSC's
# checker and vGLP's compiler load from there, each schema written in the
# clause syntax, sas(Name, Names, Vars, Head, Body, Constraint, Guards), the
# clause tau: H <- B, gamma guarded by G (GSC, Section 3.2, Definition
# Speech-act schema; GKK.glp, GSG.glp and GSN.glp at GLP 88770a89).
# GKK, the base contract: establish, GKK:1, adds identity, requires nothing
# and forbids the identity it adds (GKK:1, "act once", GSC b2bb8be), and
# every other role requires identity.  GSG and GSN extend GKK (Udi,
# 2026-10-20, to GSC #5), so each opens with GKK's three schemas, as GKK.glp
# writes them: GKK_SCHEMAS is GKK's term, its closing bracket left off.
# GSGT is GSG, GSNT is GSN, with the listed role of close (GSC 8064cfb).
# The variants of a contract below change it in the checker's form
# (contracts.glp, the header), so each is made on the owner's contract as
# the checker reads it, GKKV, GSGV and GSNV (as_read, self.glp): each schema
# in the checker's form with its roles' names, introduce's agent variable
# Carol as GKK.glp writes it.
asread() { run "as_read($1, R)." | sed -e 's/^\(GLP> \)*//' | grep -E '^R = ' | head -1 | sed -e 's/^R = //'; }
GKKT=$(term "$GLP_DIR/programs/gsc/gkk_fixture.glp" gkk_fixture)   # the tests' fixture, a plain list of GKK's schemas; the adopted GKK.glp, which declares knows reflexive, is checked at the end of this script
check "GKK's contract is read from programs/gsc/GKK.glp, in the clause syntax, establish first" \
      "[sas(establish, ['Alice'], [], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Alice'])], [not(atom(identity, ['Alice']))], true, ['Alice']), sas(acquaint, ['Alice', 'Bob'], [], " "$GKKT"
GKKV=$(asread "$GKKT")
check "GKK as the checker reads it: establish forbidding the identity it adds, then acquaint and introduce, each naming its roles" \
      "[schema(establish, ['Alice'], [], [rs(guarded, [atom(identity, []), atom(knows, [role(1)])], [], [], [atom(identity, [])])]), schema(acquaint, ['Alice', 'Bob'], [], [rs(guarded, [atom(knows, [role(2)])], [], [atom(identity, [])], []), rs(guarded, [atom(knows, [role(1)])], [], [atom(identity, [])], [])]), schema(introduce, ['Bob', 'Alice'], [pvar('Carol')], " "$GKKV"
GKK_SCHEMAS="${GKKT%]}"
GSGT=$(term "$GLP_DIR/programs/gsc/gsg_fixture.glp" gsg_fixture)   # the tests' fixture, as gkk_fixture.glp
check "GSG's contract is read from programs/gsc/GSG.glp, GKK's schemas first" "$GKK_SCHEMAS" "$GSGT"
GSNT=$(term "$GLP_DIR/programs/gsc/gsn_fixture.glp" gsn_fixture)   # GSN as GSC wrote it by hand until its adoption (2026-11-15), the tests' fixture; GSN.glp is printed from GSN.txt
# The fixture gsn_fixture.glp writes GKK's schemas as GSC wrote them by hand, establish adding identity alone; the adopted GSN.glp, which begins with the adopted GKK's schemas, is checked at the end of this script.
check "GSN's contract as GSC wrote it by hand, the network without provenance, is read from programs/gsc/gsn_fixture.glp, GKK's schemas first" \
      "[sas(establish, ['Alice'], [], [atom(identity, ['Alice'])], [not(atom(identity, ['Alice']))], true, ['Alice']), sas(acquaint, ['Alice', 'Bob'], [], [atom(knows, ['Alice', 'Bob']), atom(knows, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(identity, ['Bob'])], true, ['Alice', 'Bob']), sas(introduce, ['Alice', 'Bob', 'Carol'], ['Carol'], " "$GSNT"
GSGV=$(asread "$GSGT")
GSNV=$(asread "$GSNT")
# as_read takes a contract in either wrapped form, reflexive(Preds,
# Contract) and environment(Preds, Body), as check/2 and unnamed/2 do, and
# gives the same wrapper with each schema inside as read: GKK in the clause
# syntax, wrapped, reads to GKK as read, wrapped; DGC's environment contract,
# in the checker's form, reads to itself; and GSNP's reflexive contract, in
# the clause syntax since GAI d0d98714, reads to its wrapper with each schema
# in the checker's form, its author(y) in a constraint read too (GSC
# 6df39d4, def:numbers).
check_eq "as_read gives a reflexive contract its wrapper, each schema inside as read" \
      "reflexive([friend, knows], $GKKV)" "$(asread "reflexive([friend, knows], $GKKT)")"
check_eq "as_read gives an environment contract its wrapper, each schema inside as read" \
      "environment([today], $GKKV)" "$(asread "environment([today], $GKKT)")"
check_eq "as_read descends an environment contract's reflexive body as unnamed/2 does" \
      "environment([today], reflexive([friend], $GKKV))" "$(asread "environment([today], reflexive([friend], $GKKT))")"
# GAI and GSNP are instances of GnW, instance_named(gai, gnw, ...) and instance_named(gsnp, gnw, ...) (GLP 6154e1e6; Udi, 2026-11-10, to GAI #13 and to GSC #14): each read as its instance of GnW's term.
GNWI=$(term "$GLP_DIR/programs/gsc/gnw_parametric.glp" gnw_parametric)   # GnW as GSC wrote it by hand until its adoption from the Calculus (2026-11-15), the tests' fixture; GnW.glp is printed from GnW.txt and is no parametric term
# GSNP and GAI are adopted from the Calculus by GAI (2026-11-15): each file holds its full schemas, a term of its own and no instance of GnW, knows reflexive.
GSNPT=$(contract_term "$GLP_DIR/programs/gai" GSNP)
check "GSNP's contract is reflexive, in the clause syntax" "reflexive([knows], [sas(" "$GSNPT"
GSNPV=$(asread "$GSNPT")
check "as_read gives GSNP its wrapper, each schema in the checker's form" "reflexive([knows], [schema(" "$GSNPV"
check "and reads the author of its message, author(Text) = a role" "eq(author_of(svar('Text')), role(" "$GSNPV"
# A ward role has at most one guardian role (GSC a885275, def:relay, clause 1: "with at most one other role sigma of chi, its guardian role"): GAI's agent_acquaint, a ward role and a free role, and agents_acquaint, two ward roles, have none (GnW:3 and GnW:4, GLP 2e8797b8), and the checker finds them as the relay acts of GAI's introduction with wards, a ward party with no guardian role written ward(Role, Mark, no_guardian) (programs/gsc/wards, Cloud #12, 2026-11-09).
GAIT=$(contract_term "$GLP_DIR/programs/gai" GAI)
check "GAI's contract is grassroots with wards, its relay acts agent_acquaint, a ward role and a free role, and agents_acquaint, two ward roles, each ward role with no guardian role" \
      "V = syntactically_grassroots_with_wards(acquaint, [ai_agent], [guardianship(ai_agent, guardian, has_guardian)], [relay(ai_agent_acquaint, ward(1, ai_agent, no_guardian), free(2)), relay(ai_agents_acquaint, ward(1, ai_agent, no_guardian), ward(2, ai_agent, no_guardian))], [identity, person])" \
      "$(run "check($GAIT, V).")"
DGCT=$(contract_term "$GLP_DIR/programs/currencies/sovereign" DGC)
# DGC is adopted from the Calculus by Currencies (2026-11-15), its environment today alone since the batch const (the coin carries its denomination): DGC.glp is the full schemas in the clause syntax, an environment declaration over them; as_read gives it in the checker's form, and gives a contract in the checker's form as it is.
check "DGC's contract is an environment contract, knows reflexive within it" "environment([today], reflexive([knows], [sas(" "$DGCT"
DGCV=$(asread "$DGCT")
check "as_read gives DGC its wrappers, each schema in the checker's form" "environment([today], reflexive([knows], [schema(" "$DGCV"
check_eq "as_read gives DGC, an environment contract in the checker's form, as it is" "$DGCV" "$(asread "$DGCV")"
# as_read keeps the mark one(Name, Other) of an agent variable that is no role, in the read names after the roles' (Definition Binding, GSC 8af7b7c: distinct agent variables to distinct agents but for two the schema marks as possibly one; vGLP #30's question, 2026-11-17)
out=$(run "as_read([sas(lu, ['Alice', 'Carol', one('Dave', 'Carol')], ['Carol', 'Dave'], [not(atom(pointer, ['Alice', 'Carol', 'Dave']))], [atom(pointer, ['Alice', 'Carol', 'Dave'])], true, ['Alice'])], R).")
check "as_read keeps a variable's mark of possibly one after the roles' names" "schema(lu, ['Alice', one('Dave', 'Carol')], [pvar('Carol'), pvar('Dave')]" "$out"
out=$(run "as_read([sas(lu, ['Alice', 'Carol', 'Dave'], ['Carol', 'Dave'], [not(atom(pointer, ['Alice', 'Carol', 'Dave']))], [atom(pointer, ['Alice', 'Carol', 'Dave'])], true, ['Alice'])], R).")
check "and adds no mark where the variables are not marked" "schema(lu, ['Alice'], [pvar('Carol'), pvar('Dave')]" "$out"
check "GSN's close as the checker reads it deletes member(<Alice>.n) at Alice, as Section 3.2 writes it" \
      "cschema(close, ['Alice', 'Bob'], [svar(n)], [], [rs(guarded, [atom(closed, [svar(n)])], [atom(listed, [role(1), svar(n)]), atom(member, [nterm(ext(own(1), n))])], [atom(identity, [])], [])" "$GSNV"
# A listed role is named by the variable its quantifier binds, the clause's
# name for the member (GSC 7324ec7, Section 2): close's Bob, not its base
# Alice; vGLP's pragma reader maps a pragma's name to its role by these.
check_not "GSN's close names its listed role by its base no more" "cschema(close, ['Alice', 'Alice']" "$GSNV"
# GSG: befriend is an introductory act and meet too; meet is unobstructed,
# identity being added by establish, of arity one, guarded, requiring
# nothing and forbidding only the identity it adds, which meet requires once
# at each role (def:unobstructed, clause 1), and meet forbidding nothing
# (clause 2); identity, knows and friend have traceable provenance
# (def:grounded); unfriend's role Alice requires friend(Bob) (def:volition);
# so it is syntactically grassroots (def:syntactically-grassroots).  GSN
# (GSN.glp at 542ec8ca): a group is the community name <a>.n and close takes
# the listed role a[listed(*, n)], every member a lists (GSC 8064cfb,
# def:role), every name term based on the agent role a.  One definition
# decides it (GSC ac7ad63): meet is unobstructed, and close's listed role
# adds no atom of a predicate meet forbids, meet forbidding none (clause 2);
# its message, group and delivery schemas add atoms whose arguments are
# roles, the name <a>.n and speech-act variables no role requires or that an
# atom required at an agent role carries (def:grounded); and every role
# graph is connected or has a guarding agent role in each component, close's
# two roles sharing the base a, the base of a listed role being its agent
# role (def:volition).  So it is syntactically grassroots (Theorem
# "Grassroots realisation"), and not malformed: message's and post's guarding
# role adds and deletes nothing, which def:schema admits.
out=$(run "check($GSGT, V).")
check "GSG is syntactically grassroots" "V = syntactically_grassroots" "$out"
out=$(run "check($GSNT, V).")
check "the program loads" "Loaded program" "$out"
check_not "no type error" "Error loading" "$out"
check "GSN, with the listed role of close, is syntactically grassroots by the one definition" \
      "V = syntactically_grassroots" "$out"
check_not "GSN's message and post, guarded at a role that adds and deletes nothing, are admitted" \
          "malformed(" "$out"

# GKK (programs/gsc/GKK.glp; GSC, Section 2.1, its schemas in Section 3.3's
# table, certified with GSN in Section 7.1).  Meet is its introductory act,
# unobstructed: guarded in both roles, it adds knows of the other at each,
# and it requires identity once at each role, which establish adds, of arity
# one, guarded, requiring nothing and forbidding only that atom, and forbids
# nothing (def:introduction, def:unobstructed, its clause 1 at GSC b2bb8be;
# Section 7.1); introduce is no introductory act, adding at Alice no
# atom naming Bob.  knows has traceable provenance: meet adds at each role an
# atom naming the other role, and introduce adds knows(c) at Bob, c an
# argument of knows(c), which Alice requires (def:grounded).  Volition holds:
# meet and introduce are guarded in both roles, and introduce's roles are
# joined besides by knows(Bob) at Alice, an atom of traceable provenance
# naming the other role (def:volition).  intro_acts/2 names each
# introductory act and whether it is unobstructed; the verdict says only that
# one is.
out=$(run "check($GKKT, V)." "intro_acts($GKKT, A)." "traceable_preds($GKKT, E).")
check "GKK is syntactically grassroots" "V = syntactically_grassroots" "$out"
check "GKK: acquaint is its one introductory act, and unobstructed" \
      "A = [intro_act(acquaint, unobstructed)]" "$out"
check "GKK: knows has traceable provenance, with identity" "E = [identity, knows]" "$out"
# In GSG befriend is an introductory act too, but obstructed: it requires
# knows of the other, which no schema of arity one adds (GSC, Section 3.6,
# the example after def:introduction); meet is unobstructed, so GSG is
# syntactically grassroots.  GSN likewise.
out=$(run "intro_acts($GSGT, A)." "traceable_preds($GSGT, E).")
check "GSG: acquaint unobstructed, befriend an introductory act obstructed by the knows of the other it requires at each role, which no schema of arity one adds" \
      "A = [intro_act(acquaint, unobstructed), intro_act(befriend, obstructed([obstructed(befriend, 1, atom(knows, [role(2)]), unobtainable), obstructed(befriend, 2, atom(knows, [role(1)]), unobtainable)]))]" "$out"
check "GSG: identity, knows and friend have traceable provenance" "E = [identity, knows, friend]" "$out"
out=$(run "intro_acts($GSNT, A).")
check "GSN: acquaint unobstructed, befriend obstructed" \
      "A = [intro_act(acquaint, unobstructed), intro_act(befriend, obstructed([obstructed(befriend, 1, atom(knows, [role(2)]), unobtainable), obstructed(befriend, 2, atom(knows, [role(1)]), unobtainable)]))]" "$out"
# Introduce's roles joined by knows(Bob) at Alice: with Bob not guarding and
# requiring no knows(Alice), the role graph still joins them, and volition
# holds (gkk_intro_joined); with Alice requiring no knows(Bob) besides,
# nothing joins them, Bob's component holds no guarding role, and volition
# fails at introduce (gkk_intro_unjoined).  And knows traced through the
# knows(c) Alice requires: with c known to neither role, knows loses
# traceable provenance (gkk_intro_loose).
out=$(run "check_variant(gkk_intro_joined, $GKKV, V).")
check "GKK, introduce guarded by Alice alone and Bob requiring no knows(Alice): knows(Bob) at Alice joins the two roles, volition holds" \
      "V = syntactically_grassroots" "$out"
out=$(run "check_variant(gkk_intro_unjoined, $GKKV, V).")
check "GKK, ... and Alice requiring no knows(Bob): nothing joins introduce's roles, volition fails" \
      "V = not_grassroots([volition(introduce, 1, 2)])" "$out"
out=$(run "check_variant(gkk_intro_loose, $GKKV, V)." "traceable_variant(gkk_intro_loose, $GKKV, E).")
check "GKK, knows(c) added at Bob and c required at neither role: knows is untraceable" \
      "V = not_grassroots([untraceable([knows])])" "$out"
check "GKK, ... and identity alone has traceable provenance" "E = [identity]" "$out"
# Clause 2 of def:unobstructed asks the other agent of the introduction to be
# in a role that is not a reading role (GSC 0380a8a): acquaint forbidding
# blocked(Bob) at Alice, which block adds there with Bob in a reading role,
# is obstructed (gkk_block_reading); with Bob adding blocked_by(Alice) it is
# excused, and the contract is syntactically grassroots (gkk_block_changing).
out=$(run "check_variant(gkk_block_reading, $GKKV, V).")
check "GKK, acquaint forbidding an atom a schema adds with the other agent in a reading role: obstructed (clause 2)" \
      "V = not_grassroots([obstructed(acquaint, 1, atom(blocked, [role(2)]), blocked_by(block, 1, atom(blocked, [role(2)])))])" "$out"
out=$(run "check_variant(gkk_block_changing, $GKKV, V).")
check "GKK, ... and with the other agent changing state there: excused, syntactically grassroots" \
      "V = syntactically_grassroots" "$out"

# Clause 1 of def:unobstructed (GSC, Section 3.6, at GSC b2bb8be): the schema
# of arity one adding an atom the introductory act requires may require
# nothing and forbid nothing or only that atom, the act then requiring that
# atom once at the role.  GKK's establish forbids the identity it adds, and
# meet requires it once at each role (above).  uo_twice's meet requires
# identity twice at Alice, which establish, forbidding it, does not supply,
# a fault for each copy; uo_twice_free's establish forbids nothing and
# supplies it however many times it is required; uo_other's establish
# forbids an atom other than the one it adds and supplies nothing; nm_once's
# score forbids only the score it adds at the binding sending both its
# value variables to the number meet requires once at each role.
out=$(run 'check_named(uo_twice, V).' 'check_named(uo_twice_free, V).' \
          'check_named(uo_other, V).' 'check_named(nm_once, V).')
uov() { printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^V = ' | sed -n "$1p"; }
check_eq "an atom required twice is not supplied by a schema of arity one forbidding it" \
         "V = not_grassroots([obstructed(meet, 1, atom(identity, []), unobtainable), obstructed(meet, 1, atom(identity, []), unobtainable)])" "$(uov 1)"
check_eq "an atom required twice is supplied by a schema of arity one forbidding nothing" \
         "V = syntactically_grassroots" "$(uov 2)"
check_eq "a schema of arity one forbidding an atom other than the one it adds supplies nothing" \
         "V = not_grassroots([obstructed(meet, 1, atom(identity, []), unobtainable), obstructed(meet, 2, atom(identity, []), unobtainable)])" "$(uov 3)"
check_eq "a number required once is supplied by a schema of arity one forbidding only the atom it adds, at a binding the match extends" \
         "V = syntactically_grassroots" "$(uov 4)"

# Befriend guarded in one role only: nothing is an introductory act, and
# befriend fails volition as well.
out=$(run 'check_named(sg_unguarded, V).')
check "one guard dropped: no introductory act" \
      "no_introductory_act" "$out"
check "one guard dropped: befriend fails volition" \
      "volition(befriend, 1, 2)" "$out"

# The variants below are made on GSG, a contract of agent roles.  An act
# that adds the forbidden atom while giving the other party a role, and
# naming it in what it adds, is excused by clause 2 of def:unobstructed; what
# rejects it is volition.
out=$(run "check_variant(sg_imposed, $GSGV, V).")
check "impose is rejected by volition, not by clause 2" \
      "V = not_grassroots([volition(impose, 1, 2)])" "$out"
check_not "impose does not obstruct befriend" "obstructed" "$out"

# An act that adds it while sending no role to the other party is not excused:
# p is left holding friend(q) with q taking no part.  On GSG, which extends
# GKK, meet stays an unobstructed introductory act, so the contract is
# syntactically grassroots, and befriend's obstructions are read off
# intro_acts.
out=$(run "check_variant(sg_gossip, $GSGV, V)." "intro_acts_variant(sg_gossip, $GSGV, A).")
check "on GSG with gossip acquaint is unobstructed, and the contract is syntactically grassroots" \
      "V = syntactically_grassroots" "$out"
check "gossip blocks befriend at role 1" \
      "obstructed(befriend, 1, atom(friend, [role(2)]), blocked_by(gossip, 1," "$out"
check "gossip blocks befriend at role 2" \
      "obstructed(befriend, 2, atom(friend, [role(1)]), blocked_by(gossip, 1," "$out"
check_not "befriend is not blocked by itself" \
      "blocked_by(befriend" "$out"
check_not "gossip itself satisfies volition" "volition(gossip" "$out"
# The same on GSN, a contract with a listed role, the second part of
# clause 2 of def:unobstructed asked of the agent roles.  GSN extends GKK, so
# acquaint stays an unobstructed introductory act there too, and befriend's
# obstructions are read off intro_acts.
out=$(run "check_variant(sg_gossip, $GSNV, V)." "intro_acts_variant(sg_gossip, $GSNV, A).")
check "on GSN with gossip acquaint is unobstructed, and the contract is syntactically grassroots" \
      "V = syntactically_grassroots" "$out"
check "on GSN gossip blocks befriend at both roles" \
      "A = [intro_act(acquaint, unobstructed), intro_act(befriend, obstructed([obstructed(befriend, 1, atom(knows, [role(2)]), unobtainable), obstructed(befriend, 1, atom(friend, [role(2)]), blocked_by(gossip, 1, atom(friend, [pvar(u)]))), obstructed(befriend, 2, atom(knows, [role(1)]), unobtainable), obstructed(befriend, 2, atom(friend, [role(1)]), blocked_by(gossip, 1, atom(friend, [pvar(u)])))]))]" \
      "$out"

# Volition above arity two is connectedness of the role graph, or a guarding
# role in every connected component of it, not a test on every pair: a schema
# of arity four guarded at one role, whose role graph is the path 1-2-3-4,
# passes; cutting one edge of the path splits it, and the half {3,4} holds no
# guarding role.
out=$(run "check_variant(sg_chain, $GSGV, V).")
check "a path role graph at arity four certifies" \
      "V = syntactically_grassroots" "$out"
out=$(run "check_variant(sg_chain, $GSNV, V).")
check "and on GSN, a contract with a listed role" \
      "V = syntactically_grassroots" "$out"

out=$(run "check_variant(sg_chain_cut, $GSGV, V).")
check "cutting an edge of the path fails volition" \
      "V = not_grassroots([volition(chain, 1, 3)])" "$out"

# def:volition by connected component (GSC 7652554): tri(p?, q, r?) is
# guarded neither in all its roles nor connected, its role graph falling
# into {1,2} and {3}, each holding a guarding role, so it meets def:volition,
# as it does written as a cschema (sg_tri_cschema, below).
out=$(run "check_variant(sg_tri, $GSGV, V).")
check "a guarding role in every connected component meets volition" \
      "V = syntactically_grassroots" "$out"

# No mint: the swap requires at each role a coin no act of arity one supplies.
out=$(run 'check_named(cur_no_mint, V).')
check "no mint: the swap is unobtainable at role 1" \
      "obstructed(swap, 1, atom(coin, [pvar(u)]), unobtainable)" "$out"
check "no mint: the swap is unobtainable at role 2" \
      "obstructed(swap, 2, atom(coin, [pvar(v)]), unobtainable)" "$out"

# Minting a coin of another party's issue breaks provenance, which the verdict
# names as the second conjunct of def:syntactically-grassroots, and the acts
# guarded at one role that rest on it then fail volition.
out=$(run 'check_named(cur_loose_mint, V).' 'traceable_of(cur_loose_mint, E).')
check "loose mint: nothing has traceable provenance" "E = []" "$out"
check "loose mint: the verdict names the coin as untraceable" \
      "untraceable([coin])" "$out"
check "loose mint: pay fails volition" "volition(pay, 1, 2)" "$out"
check "loose mint: redeem fails volition" "volition(redeem, 1, 2)" "$out"
check_not "loose mint: the swap is still unobstructed" "obstructed(swap" "$out"

# cs18, the checker's fixture of eighteen schemas, twenty-eight expanded: a
# child-safe social contract as CSSN drafted it in Legal's inbox on 2026-08-15
# and 2026-08-16 and as it was brought to their paper on 2026-10-09, since
# revised by CSSN (its contract is programs/cssn/CSSN.glp, CSSN's).  Its
# introductory act is parent_child; befriending is obstructed there by design.
out=$(run 'check_named(cs18, V).' 'traceable_of(cs18, E).')
check "cs18 is syntactically grassroots" \
      "V = syntactically_grassroots" "$out"
check "cs18's predicates of traceable provenance" \
      "E = [parenting, parent, child, friend, approval, withdrawal, member, listed, item, sent, posted, delivered]" \
      "$out"

# send: the sender requires the item it sends and nothing else, the recipient
# that the sender is its friend.  Its display in the form of the swap's,
# Appendix B.3.
send_cs18=$(cat <<'EOF' | squash
\begin{align*}
& c'_{\Alice} := c_{\Alice} \cup \{\mathit{\detokenize{sent}}(x,\Bob)\}, \qquad c'_{\Bob} := c_{\Bob} \cup \{\mathit{\detokenize{item}}(x,a,\Alice)\},\\
& \text{provided } \mathit{\detokenize{item}}(x,a,f) \in c_{\Alice} \text{ and } \mathit{\detokenize{friend}}(\Alice) \in c_{\Bob},\\
& \text{guarded by } \{\Alice\}
\end{align*}
EOF
)
check_eq "cs18's send requires at the sender the item it sends and nothing else" \
         "$send_cs18" "$(compiled cs18 send)"

# friend is reflexive, and parent_child forbids parent(r) at the parent's role.
out=$(run 'contract_named(cs18, C).')
check "cs18 declares friend reflexive" \
      "C = reflexive([friend], [schema(parent_child," "$out"
parent_child_cs18=$(cat <<'EOF' | squash
\begin{align*}
& c'_{\Alice} := c_{\Alice} \cup \{\mathit{\detokenize{parenting}}(\Bob)\}, \qquad c'_{\Bob} := c_{\Bob} \cup \{\mathit{\detokenize{parent}}(\Alice),\mathit{\detokenize{child}}\},\\
& \text{provided } \mathit{\detokenize{parent}}(\Bob) \notin c_{\Alice} \text{ and } \mathit{\detokenize{parent}}(\Alice) \notin c_{\Bob},\\
& \text{guarded by } \{\Alice,\Bob\}
\end{align*}
EOF
)
check_eq "cs18's parent_child forbids parent(r) at the parent's role" \
         "$parent_child_cs18" "$(compiled cs18 parent_child)"

# unfriend, child_unfriend, leave, child_leave and child_leave_2 each stand for
# one schema per role, guarded at that role, so the contract is twenty-eight
# schemas expanded, every one of them a willed act.  The one guarded at the
# role the table writes r is <schema>_r, and its display, in the form of
# the swap's display, Appendix B.3, is guarded by the person at that role alone; deliver is left the
# one schema no party guards.
out=$(run 'compile_named(cs18).')
check_eq "cs18 compiles to twenty-eight displays" "28" \
         "$(printf '%s' "$out" | grep -c 'begin{align')"
check_eq "and deliver's is the one guarded by the empty set" "1" \
         "$(printf '%s' "$out" | grep -cF 'guarded by } \emptyset')"

IFS= read -r -d '' unfriend_body <<'EOF'
\begin{align*}
& c'_{\Alice} := c_{\Alice} \setminus \{\mathit{\detokenize{friend}}(\Bob)\}, \qquad c'_{\Bob} := c_{\Bob} \setminus \{\mathit{\detokenize{friend}}(\Alice)\},\\
& \text{provided } \mathit{\detokenize{friend}}(\Bob) \in c_{\Alice} \text{ and } \mathit{\detokenize{friend}}(\Alice) \in c_{\Bob},\\
& \text{guarded by }
EOF
IFS= read -r -d '' child_unfriend_body <<'EOF'
\begin{align*}
& c'_{\Alice} := c_{\Alice} \setminus \{\mathit{\detokenize{friend}}(\Bob)\}, \qquad c'_{\Bob} := c_{\Bob} \setminus \{\mathit{\detokenize{friend}}(\Alice)\}, \qquad c'_{\mathit{Carol}} := c_{\mathit{Carol}} \cup \{\mathit{\detokenize{withdrawal}}\}, \qquad c'_{\mathit{Dave}} := c_{\mathit{Dave}} \cup \{\mathit{\detokenize{withdrawal}}\},\\
& \text{provided } \mathit{\detokenize{parent}}(\mathit{Carol}),\mathit{\detokenize{friend}}(\Bob) \in c_{\Alice} \text{ and } \mathit{\detokenize{parent}}(\mathit{Dave}),\mathit{\detokenize{friend}}(\Alice) \in c_{\Bob} \text{ and } \mathit{\detokenize{parenting}}(\Alice) \in c_{\mathit{Carol}} \text{ and } \mathit{\detokenize{parenting}}(\Bob) \in c_{\mathit{Dave}},\\
& \text{guarded by }
EOF
IFS= read -r -d '' leave_body <<'EOF'
\begin{align*}
& c'_{\Alice} := c_{\Alice} \setminus \{\mathit{\detokenize{listed}}(\Bob,n)\}, \qquad c'_{\Bob} := c_{\Bob} \setminus \{\mathit{\detokenize{member}}(\Alice,n)\},\\
& \text{provided } \mathit{\detokenize{listed}}(\Bob,n) \in c_{\Alice} \text{ and } \mathit{\detokenize{member}}(\Alice,n) \in c_{\Bob},\\
& \text{guarded by }
EOF
IFS= read -r -d '' child_leave_body <<'EOF'
\begin{align*}
& c'_{\Alice} := c_{\Alice} \setminus \{\mathit{\detokenize{listed}}(\Bob,n)\}, \qquad c'_{\Bob} := c_{\Bob} \setminus \{\mathit{\detokenize{member}}(\Alice,n)\}, \qquad c'_{\mathit{Carol}} := c_{\mathit{Carol}} \cup \{\mathit{\detokenize{withdrawal}}\},\\
& \text{provided } \mathit{\detokenize{listed}}(\Bob,n) \in c_{\Alice} \text{ and } \mathit{\detokenize{member}}(\Alice,n) \in c_{\Bob} \text{ and } \mathit{\detokenize{parenting}}(\Bob) \in c_{\mathit{Carol}},\\
& \text{guarded by }
EOF
IFS= read -r -d '' child_leave_2_body <<'EOF'
\begin{align*}
& c'_{\Alice} := c_{\Alice} \setminus \{\mathit{\detokenize{listed}}(\Bob,n)\}, \qquad c'_{\Bob} := c_{\Bob} \setminus \{\mathit{\detokenize{member}}(\Alice,n)\}, \qquad c'_{\mathit{Carol}} := c_{\mathit{Carol}} \cup \{\mathit{\detokenize{withdrawal}}\}, \qquad c'_{\mathit{Dave}} := c_{\mathit{Dave}} \cup \{\mathit{\detokenize{withdrawal}}\},\\
& \text{provided } \mathit{\detokenize{listed}}(\Bob,n) \in c_{\Alice} \text{ and } \mathit{\detokenize{member}}(\Alice,n) \in c_{\Bob} \text{ and } \mathit{\detokenize{parenting}}(\Alice) \in c_{\mathit{Carol}} \text{ and } \mathit{\detokenize{parenting}}(\Bob) \in c_{\mathit{Dave}},\\
& \text{guarded by }
EOF

expanded() { # expanded <schema> <role as the table writes it> <role's person> <body>
  check_eq "cs18's $1 is ${1%_*} guarded at $2 alone" \
           "$(printf '%s' "$4\\{$3\\}\\end{align*}" | squash)" "$(compiled cs18 "$1")"
}
expanded unfriend_p       p '\Alice'         "$unfriend_body"
expanded unfriend_q       q '\Bob'           "$unfriend_body"
expanded child_unfriend_r r '\Alice'         "$child_unfriend_body"
expanded child_unfriend_s s '\Bob'           "$child_unfriend_body"
expanded child_unfriend_p p '\mathit{Carol}' "$child_unfriend_body"
expanded child_unfriend_q q '\mathit{Dave}'  "$child_unfriend_body"
expanded leave_a          a '\Alice'         "$leave_body"
expanded leave_q          q '\Bob'           "$leave_body"
expanded child_leave_a    a '\Alice'         "$child_leave_body"
expanded child_leave_s    s '\Bob'           "$child_leave_body"
expanded child_leave_p    p '\mathit{Carol}' "$child_leave_body"
expanded child_leave_2_r  r '\Alice'         "$child_leave_2_body"
expanded child_leave_2_s  s '\Bob'           "$child_leave_2_body"
expanded child_leave_2_p  p '\mathit{Carol}' "$child_leave_2_body"
expanded child_leave_2_q  q '\mathit{Dave}'  "$child_leave_2_body"

# --- reflexive predicates (GSC's Section 8, "Contracts with Wards") -------
# A contract may declare a predicate of arity one reflexive.  The social graph
# with friend declared so certifies as it does without.  These variants are
# made on GSG.
out=$(run "check_variant(sg_reflexive, $GSGV, V).")
check "the social graph with friend reflexive is syntactically grassroots" \
      "V = syntactically_grassroots" "$out"

# No schema adds or deletes, at a role, the atom of a reflexive predicate
# naming that role: a contract in which one does is refused as malformed,
# naming the schema, the role and the atom, and is not compiled.
out=$(run "check_variant(sg_refl_malformed, $GSGV, V).")
check "adding or deleting friend of its own role makes the contract malformed" \
      "V = malformed([reflexive(self_befriend, 1, atom(friend, [role(1)])), reflexive(self_unfriend, 1, atom(friend, [role(1)]))])" \
      "$out"
out=$(run "compile_variant(sg_refl_malformed, $GSGV).")
check "a malformed contract is not compiled" \
      "% not compiled: sg_refl_malformed is malformed" "$(printf '%s' "$out" | tr '\n' ' ')"
check "and the message names the fault, in the words of GSC's Section 8" \
      "self_befriend at role 1 adds or deletes the atom of a reflexive predicate naming that role; self_unfriend at role 1 adds or deletes the atom of a reflexive predicate naming that role; check_named gives the faults." \
      "$(printf '%s' "$out" | tr '\n' ' ')"
check_not "and no display is printed for it" "begin{align" "$out"

# Clause 1 of def:unobstructed skips a required atom of a reflexive predicate
# naming the role: befriend requiring friend of each party at its own role is
# obstructed by it when friend is not reflexive and not when it is.  On GSG
# befriend is obstructed besides by the knows of the other it requires and
# meet is unobstructed, so befriend's obstructions are read off intro_acts.
out=$(run "intro_acts_variant(sg_self_required, $GSGV, A).")
check "friend of its own role required, friend not reflexive: clause 1 fails" \
      "A = [intro_act(acquaint, unobstructed), intro_act(befriend, obstructed([obstructed(befriend, 1, atom(friend, [role(1)]), unobtainable), obstructed(befriend, 1, atom(knows, [role(2)]), unobtainable), obstructed(befriend, 2, atom(friend, [role(2)]), unobtainable), obstructed(befriend, 2, atom(knows, [role(1)]), unobtainable)]))]" \
      "$out"
out=$(run "check_variant(sg_refl_required, $GSGV, V)." "intro_acts_variant(sg_refl_required, $GSGV, A).")
check "friend of its own role required, friend reflexive: the contract is syntactically grassroots" \
      "V = syntactically_grassroots" "$out"
check "friend of its own role required, friend reflexive: clause 1 skips it, befriend obstructed by knows alone" \
      "A = [intro_act(acquaint, unobstructed), intro_act(befriend, obstructed([obstructed(befriend, 1, atom(knows, [role(2)]), unobtainable), obstructed(befriend, 2, atom(knows, [role(1)]), unobtainable)]))]" \
      "$out"

# Clause 3 of def:unobstructed: the introductory act forbids at a role no atom
# of a reflexive predicate naming that role.
out=$(run "intro_acts_variant(sg_refl_forbidden, $GSGV, A).")
check "friend of its own role forbidden, friend reflexive: clause 3 fails" \
      "A = [intro_act(acquaint, unobstructed), intro_act(befriend, obstructed([obstructed(befriend, 1, atom(knows, [role(2)]), unobtainable), obstructed(befriend, 1, atom(friend, [role(1)]), reflexive), obstructed(befriend, 2, atom(knows, [role(1)]), unobtainable), obstructed(befriend, 2, atom(friend, [role(2)]), reflexive)]))]" \
      "$out"

# A contract with no schemas.
out=$(run 'check_named(nonesuch, V).')
check "the empty contract has no introductory act" \
      "V = not_grassroots([no_introductory_act])" "$out"

# --- the form of a schema (def:schema) and reading roles (def:volition) -----
# def:schema at GSC 0380a8a requires +(i) and -(i) disjoint, and +(i) u -(i)
# nonempty at some role; a guarding role may add and delete nothing (the
# sentence after the example of def:schema), and a role that is not a
# guarding role and adds and deletes nothing is a reading role, which
# def:volition admits only where it has an edge to a guarding role from an
# atom that guarding role requires.  GSN's message and post are guarded at a
# role that adds and deletes nothing and are admitted, above.  On GSG a
# reading role no guarding role records fails volition, changes_nothing,
# and the contract is not compiled; a reading role the guarding role
# records is admitted, and compiles with its state unchanged; and an
# unguarded schema with a reading role is admitted with signature atoms
# (GSC c100cdc, def:signature) and refused without one.  A schema no role of
# which adds or deletes an atom, and an atom added and deleted at one role,
# are each refused, the contract malformed, and it is not compiled.  The
# same of a listed role (sn_listed_inert and sn_listed_reading below).
out=$(run "check_variant(sg_inert_role, $GSGV, V).")
check "a reading role that the guarding role requires no atom naming fails volition" \
      "V = not_grassroots([changes_nothing(poke, 2)])" "$out"
out=$(run "check_variant(sg_reading_point, $GSGV, V).")
check "a reading role the guarding role records, Alice pointing to Carol through Bob, is admitted" \
      "V = syntactically_grassroots" "$out"
read -r -d '' point_tex <<'EOF'
\begin{align*}
&c'_{\Alice} := c_{\Alice} \cup \{\mathit{\detokenize{points}}(c)\}, \qquad c'_{\Bob} := c_{\Bob},\\
&\text{provided } \mathit{\detokenize{identity}},\mathit{\detokenize{points}}(\Bob) \in c_{\Alice} \text{ and } \mathit{\detokenize{identity}},\mathit{\detokenize{points}}(c) \in c_{\Bob},\\
&\text{guarded by } \{\Alice\}
\end{align*}
EOF
check_eq "and it compiles with the reading participant's state unchanged (def:compile)" \
         "$(printf '%s' "$point_tex" | squash)" \
         "$(run "compile_schema_variant(sg_reading_point, $GSGV, point)." | sed -n '/begin{align/,/end{align/p' | sed 's/GLP>//' | squash)"
out=$(run "check_variant(sg_reading_unguarded, $GSGV, V).")
check "an unguarded schema with a reading role and a signature atom, nudged(Bob), is admitted (def:signature)" \
      "V = syntactically_grassroots" "$out"
# Every so often (GSC c100cdc, def:signature, def:volition): a schema with no
# guarding role may have reading roles, agent roles, given a connected role
# graph and a signature atom.  sg_update's tell and untell, as GFF's update
# and update_ceased, are admitted; a second schema with no guarding role
# adding, or clearing, an atom of the signature atom's predicate takes it
# away; an atom not naming the other agent role, or not holding the schema's
# variable, is none; a listed reading role is refused; and a variable may
# occur in the signature atom as its multiplicity.
out=$(run "check_variant(sg_update, $GSGV, V).")
check "tell and untell, no guarding role and Carol's a reading role, each with the signature atom told(Carol, b), are admitted" \
      "V = syntactically_grassroots" "$out"
out=$(run "check_variant(sg_update_twice, $GSGV, V).")
check "a second schema with no guarding role adding told leaves tell with no signature atom" \
      "V = not_grassroots([no_signature_atom(tell)])" "$out"
out=$(run "check_variant(sg_update_cleared, $GSGV, V).")
check "a second schema with no guarding role clearing told leaves untell with no signature atom" \
      "V = not_grassroots([no_signature_atom(untell)])" "$out"
out=$(run "check_variant(sg_update_unnamed, $GSGV, V).")
check "an atom not naming the other agent role is no signature atom" \
      "V = not_grassroots([no_signature_atom(tell)])" "$out"
out=$(run "check_variant(sg_update_unvaried, $GSGV, V).")
check "an atom not holding the schema's variable is a signature atom, def:signature asking that it name the other agent roles only (GSC c3c5ec7)" \
      "V = syntactically_grassroots" "$out"
# Signature atoms are a set at one role (def:signature, GSC 5e014fd).
out=$(run "check_variant(sg_sig_set, $GSGV, V)." "check_variant(sg_sig_split, $GSGV, V)." "check_variant(sg_sig_twice, $GSGV, V).")
sg() { printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^V = ' | sed -n "$1p"; }
check_eq "two atoms at one role, each the only one of its predicate, together naming the other agent roles, are signature atoms" \
         "V = syntactically_grassroots" "$(sg 1)"
check_eq "atoms at two roles are none" \
         "V = not_grassroots([no_signature_atom(tell)])" "$(sg 2)"
check_eq "two atoms of one predicate are none" \
         "V = not_grassroots([no_signature_atom(tell)])" "$(sg 3)"
# A listed role's literal is traced through the anchor of its conjunct, which
# counts as an atom its holder requires (def:schema, GSC 5e014fd).
out=$(run "check_variant(sg_anchor_traced, $GSGV, V)." "check_variant(sg_anchor_loose, $GSGV, V)." "check_variant(sg_anchor_other, $GSGV, V).")
check_eq "a second bound variable of a listed role's literal is traced through the anchor" \
         "V = syntactically_grassroots" "$(sg 1)"
check_eq "not through an anchor of a predicate with no traceable provenance" \
         "V = not_grassroots([untraceable([paired, met])])" "$(sg 2)"
check_eq "and a variable that is no argument of the anchor is not traced by it" \
         "V = not_grassroots([untraceable([met])])" "$(sg 3)"
# Theorem What the check preserves, clause 2: a reading role added by a
# stronger body needs its edge, which check/2 reports as it reports any.
out=$(run "check_variant(sg_added_reading, $GSGV, V)." "check_variant(sg_added_reading_edge, $GSGV, V).")
check_eq "a reading role added to unfriend with no edge to a guarding role is reported" \
         "V = not_grassroots([volition(unfriend, 1, 3), changes_nothing(unfriend, 3)])" "$(sg 1)"
check_eq "and with the edge it holds" \
         "V = syntactically_grassroots" "$(sg 2)"
out=$(run "check_variant(sg_inert_schema, $GSGV, V).")
check "a schema adding and deleting nothing at any role is refused, though its roles guard" \
      "V = malformed([no_role_changes(look)])" "$out"
out=$(run "check_variant(sg_added_deleted, $GSGV, V).")
check "an atom added and deleted at one role is admitted, Definition Denotation's proviso deciding it at a transaction (GSC f5b3f06)" \
      "V = syntactically_grassroots" "$out"
out=$(run "compile_variant(sg_inert_role, $GSGV)." "compile_variant(sg_inert_schema, $GSGV)." "compile_variant(sg_added_deleted, $GSGV).")
check "a contract with a reading role no guarding role records is not compiled, being not syntactically grassroots" \
      "% not compiled: sg_inert_role is not syntactically grassroots; check_named gives the faults." \
      "$(printf '%s' "$out" | tr '\n' ' ')"
check "nor one whose schema changes nothing at any role" \
      "% not compiled: sg_inert_schema is malformed: look adds and deletes nothing at any role; check_named gives the faults." \
      "$(printf '%s' "$out" | tr '\n' ' ')"
check_not "and neither is one adding and deleting an atom at one role refused" \
          "sg_added_deleted is malformed" "$(printf '%s' "$out" | tr '\n' ' ')"

# --- the compilation (Section 5) -------------------------------------------
# The displays of the paper, befriend's in Section 5.1, after def:compile,
# transcribed from /Grassroots/GSC/sections/05-compilation.tex at GSC
# aca046b, and close's below, compared with the whitespace removed: the compiler emits a display one token to a line, GLP having no
# string concatenation, and a newline is whitespace to LaTeX.  The comma and
# the full stop that close the paper's two displays belong to the sentences
# around them, not to the compiled form, and are not expected here.  The
# layout is Udi's ruling (GSC #3 to Code, 2026-10-18 21:49 UTC), which the
# displays print: the assignments, the required atoms on one proviso line and
# the forbidden atoms on the next, each in role order, a line omitted when it
# has no atom, and the guard on a line of its own.  Befriend is GSG's, which
# requires identity and knows of the other at both roles (GKK:1, GSG:1;
# GSC 21c1b28, Section 5.1, its two required atoms at a role listed before
# \in).
befriend_paper=$(cat <<'EOF' | squash
\begin{align*}
& c'_{\Alice} := c_{\Alice} \cup \{\mathit{\detokenize{friend}}(\Bob)\}, \qquad c'_{\Bob} := c_{\Bob} \cup \{\mathit{\detokenize{friend}}(\Alice)\},\\
& \text{provided } \mathit{\detokenize{identity}}, \mathit{\detokenize{knows}}(\Bob) \in c_{\Alice} \text{ and } \mathit{\detokenize{identity}}, \mathit{\detokenize{knows}}(\Alice) \in c_{\Bob},\\
& \text{provided } \mathit{\detokenize{friend}}(\Bob) \notin c_{\Alice} \text{ and } \mathit{\detokenize{friend}}(\Alice) \notin c_{\Bob},\\
& \text{guarded by } \{\Alice,\Bob\}
\end{align*}
EOF
)
check_eq "GSG's befriend compiles to the display of Section 5.1" \
         "$befriend_paper" "$(compiled_in gsg "$GSGT" befriend)"

# A contract compiles schema by schema (Section 5.1), and only after it is
# checked: GSN's fifteen schemas, GKK's establish, acquaint and introduce,
# GSG's befriend and unfriend, message, and the nine of a group, deliver_leader
# among them (the leader's own receipt, the audit's finding of 2026-11-12), to
# fifteen displays.
out=$(run "compile_contract(gsn, $GSNT).")
check_eq "GSN compiles to fifteen displays" "15" \
         "$(printf '%s' "$out" | grep -c 'begin{align')"

# compile_contract/3 checks the contract once, compiles it on that verdict and
# gives the verdict back, as cascade.sh takes it: the same displays as
# compile_contract/2 and the same verdict as check/2, of the one term.
out3=$(run "compile_contract(gsn, $GSNT, V).")
check_eq "compile_contract/3 prints the displays compile_contract/2 prints" \
         "$(printf '%s' "$out" | grep -c 'begin{align')" "$(printf '%s' "$out3" | grep -c 'begin{align')"
check_eq "and prints them the same" \
         "$(printf '%s' "$out" | sed -e 's/^\(GLP> \)*//' | grep -v '^V = ')" \
         "$(printf '%s' "$out3" | sed -e 's/^\(GLP> \)*//' | grep -v '^V = ')"
check_eq "compile_contract/3 gives the verdict check/2 gives" \
         "$(run "check($GSNT, V)." | sed -e 's/^\(GLP> \)*//' | grep '^V = ')" \
         "$(printf '%s' "$out3" | sed -e 's/^\(GLP> \)*//' | grep '^V = ')"

# sg_chain_cut on GSG, which fails volition (above): sg_gossip certifies on
# GSG and on GSN, both extending GKK, whose acquaint stays unobstructed.
out=$(run "compile_variant(sg_chain_cut, $GSGV).")
check "a contract that fails the conditions is not compiled" \
      "% not compiled: sg_chain_cut" "$(printf '%s' "$out" | tr '\n' ' ')"
check_not "and no display is printed for it" "begin{align" "$out"

# A schema with no guarding role compiles to transactions with an empty guard
# (Section 5.1); cs18's deliver is unguarded at both roles.
out=$(run 'compile_schema(cs18, deliver).')
check "an unguarded schema compiles to an empty guard" \
      "\\text{guarded by } \\emptyset" "$(printf '%s' "$out" | tr '\n' ' ')"

out=$(run 'compile_schema(cs18, nosuch).')
check "a schema the contract does not hold is reported" \
      "% no schema named" "$(printf '%s' "$out" | tr '\n' ' ')"


# The speech-act variables of def:grounded.  The first requirement asks
# after the arguments of an added atom outside Y, the second after every
# speech-act variable that is an argument of it or occurs in a name term among
# its arguments.  sv_signed is the smallest case on which it matters that the
# first clause leaves Y out: a speech act signed and required nowhere.  The
# sv_ contracts are agent-named, of agent roles, and are decided by
# def:grounded, each psi required at an agent role; none has an
# introductory act.
out=$(run 'check_named(sv_signed, V).' 'traceable_of(sv_signed, E).')
check "a signed speech act required nowhere: item has traceable provenance" \
      "E = [item, got, mark]" "$out"
check "and the item take requires joins its role graph, no introductory act failing it" \
      "V = not_grassroots([no_introductory_act])" "$out"

# The case of sg_svar_loose written with a cschema: the same speech act
# carried from an untraceable record.  The verdict names item and tagged as
# untraceable, as sg_svar_loose's names its own, before the volition fault.
out=$(run 'check_named(sv_loose, V).' 'traceable_of(sv_loose, E).')
check "a speech act from an untraceable record: item loses traceable provenance" \
      "E = [got, mark]" "$out"
check "and the verdict names item and tagged, and take, resting on item, fails volition" \
      "V = not_grassroots([no_introductory_act, untraceable([item, tagged]), volition(take, 1, 2)])" "$out"

# The name-term case of the second clause, on the side of the added atom and
# on the side of the required one.
out=$(run 'traceable_of(sv_in_name_loose, E).')
check "a speech act in a name term, from an untraceable record: club loses it" \
      "E = []" "$out"

out=$(run 'traceable_of(sv_in_name_carried, E).')
check "a speech act carried from a name term of a required atom: cited keeps it" \
      "E = [club, cited]" "$out"

# Volition by connected component (def:volition) with a schema written as a
# cschema: sg_tri_cschema, a variant of the social graph without the signed
# term, the fixture sg_plain.
SGP=$(run 'contract_named(sg_plain, C).' | sed -e 's/^\(GLP> \)*//' | grep -E '^C = ' | head -1 | sed -e 's/^C = //')
check "the social graph without the signed term, sg_plain, is read" \
      "[schema(befriend, [], [rs(guarded, [atom(friend, [role(2)])]" "$SGP"

# sg_tri with tri written as a cschema, of agent roles and no name term:
# def:volition holds of tri, each component holding a guarding role, as it
# holds of sg_tri.
out=$(run "check_variant(sg_tri_cschema, $SGP, V).")
check "tri as a cschema is syntactically grassroots, as tri is" \
      "V = syntactically_grassroots" "$out"

# A name term based on an agent variable (def:role, GSC f5b3f06: "<pi> for an
# agent variable pi of it"): nn_tag's tag(p? ; q, y) adds tagged(<q>.y), <q>.y
# based on the agent variable q, which friend(q) traces, and it is
# syntactically grassroots; nn_tag_loose, the same with tag requiring no
# friend(q), is not, by def:grounded.
out=$(run 'check_named(nn_tag, V).' 'traceable_of(nn_tag, E).')
check "a name term based on an agent variable is admitted" \
      "V = syntactically_grassroots" "$out"
check "and traceable_of gives its three predicates" \
      "E = [identity, friend, tagged]" "$out"
out=$(run 'check_named(nn_tag_loose, V).')
check "with q traced through nothing, tagged has no traceable provenance" \
      "V = not_grassroots([untraceable([tagged])])" "$out"
out=$(run 'compile_named(nn_tag).')
check "and it compiles, in the general form" "begin{align" "$out"
out=$(run 'compile_named(nn_tag_loose).')
check "nn_tag_loose is not compiled" \
      "% not compiled: nn_tag_loose" "$(printf '%s' "$out" | tr '\n' ' ')"
check_not "and no display is printed for it" "begin{align" "$out"

# The form of a display (compile.glp): a schema of agent roles and no name
# term in the short form, befriend's in Section 5.1 (above), as Section 5.1
# prints befriend of Section 3.3; any other in the general form, a line per
# agent, as def:compile's display has it and Section 5.1 prints close's (Udi,
# 2026-10-23, to GSC #7, reported by GSC #7 Cowork): the agent of each agent
# role, its line joining what every role whose extent holds it does there,
# then the other agents q of a listed role's extent; the required atoms of
# every role on one proviso line, a listed role's in c_q over its extent;
# the forbidden atoms on the next; the freshness of a name; the guard.  The
# compiler names role i by its index, role 1 \Alice and role 2 \Bob.
#
# create(a? ; n) forms the name <a>.n, which occurs in no atom any role
# requires, so def:compile asks that it be an argument
# of no atom of c; join requires member(<a>.n) at the leader, so join asks
# it not.
# (read, not cat in a command substitution: its one apostrophe would open a
# quote to the shell's scan of the substitution)
IFS= read -r -d '' create_tex <<'TEX'
\begin{align*}
& c'_{\Alice} := c_{\Alice} \cup \{\mathit{\detokenize{member}}(\langle\Alice\rangle\cdot n),\mathit{\detokenize{listed}}(\Alice,n)\},\\
& \text{provided } \mathit{\detokenize{identity}} \in c_{\Alice},\\
& \text{provided } \{\mathit{\detokenize{member}}(\langle\Alice\rangle\cdot n),\mathit{\detokenize{closed}}(n)\} \cap c_{\Alice} = \emptyset,\\
& \text{provided } \langle\Alice\rangle\cdot n \text{ is an argument of no atom of } c,\\
& \text{guarded by } \{\Alice\}
\end{align*}
TEX
check_eq "create compiles with the freshness of the name it forms" \
         "$(printf '%s' "$create_tex" | squash)" "$(compiled_in gsn "$GSNT" create)"
check_not "join, requiring member(<a>.n), asks no freshness of it" \
          "noatomof" "$(compiled_in gsn "$GSNT" join)"

# close(Alice?, Alice[listed(*, n)]; n), Section 5.1's example of
# def:compile (GSC f3e3f40), with the identity the paper leaves out and the
# extent the paper calls L written out: the leader Alice lists herself,
# requiring and deleting listed(Alice, n) and member(<Alice>.n) (GSN.glp at
# GLP 88770a89, as Section 3.2 writes close), so she is in the extent of
# the listed role, and her line joins what both roles do, listed(Alice, n)
# and member(<Alice>.n) deleted and closed(n) added; her required atoms are
# printed those she keeps, then those she deletes, in the order of the
# head, where the paper writes member(<Alice>.n) first; every other member q she lists deletes
# member(<Alice>.n); the required atoms, the leader's and those of the
# listed role, over its extent; no freshness line, member(<Alice>.n) being
# required; and the guard, the leader.
close_gsn=$(cat <<'TEX' | squash
\begin{align*}
& c'_{\Alice} := (c_{\Alice} \setminus \{\mathit{\detokenize{listed}}(\Alice,n),\mathit{\detokenize{member}}(\langle\Alice\rangle\cdot n)\}) \cup \{\mathit{\detokenize{closed}}(n)\},\\
& c'_q := c_q \setminus \{\mathit{\detokenize{member}}(\langle\Alice\rangle\cdot n)\} \qquad (q \in \mathrm{ext}_c(\Alice[\mathit{\detokenize{listed}}(\ast,n)]),\ q \neq \Alice),\\
& \text{provided } \mathit{\detokenize{identity}},\mathit{\detokenize{listed}}(\Alice,n),\mathit{\detokenize{member}}(\langle\Alice\rangle\cdot n) \in c_{\Alice} \text{ and } \mathit{\detokenize{identity}},\mathit{\detokenize{member}}(\langle\Alice\rangle\cdot n) \in c_q \qquad (q \in \mathrm{ext}_c(\Alice[\mathit{\detokenize{listed}}(\ast,n)])),\\
& \text{guarded by } \{\Alice\}
\end{align*}
TEX
)
check_eq "GSN's close compiles a line per agent, the leader's joining what both her roles do, as Section 5.1 prints it" \
         "$close_gsn" "$(compiled_in gsn "$GSNT" close)"

# --- the signed speech-act term (GAI's extension, held here for GAI) -------
# An introduction through the signed term alone: each role of exchange adds
# an atom naming the other only as the role of its signed term (Section 3.1,
# what an atom names), so it is an introductory act; with plain speech-act
# variables in place of the signed terms nothing names the other party.
out=$(run 'check_named(sgn_intro, V).' 'traceable_of(sgn_intro, E).')
check "an act naming the other party by a signed term is an introductory act" \
      "V = syntactically_grassroots" "$out"
check "and the atom carrying the signed term has traceable provenance" \
      "E = [item, got]" "$out"
out=$(run 'check_named(sgn_intro_plain, V).')
check "with plain speech-act variables it names nobody and there is no introductory act" \
      "V = not_grassroots([no_introductory_act])" "$out"

# def:schema (GSC 9e42d53): a signed term occurs only in an atom marked +,
# and its speech-act variable occurs in an atom its role requires, whether or
# not that role guards; a schema violating either is refused, the contract
# malformed.  sgn_other_role signs x by Bob, who requires no atom with x among
# its arguments, Alice being the role that requires item(x); sgn_not_required
# signs x by the one role of sign, which requires nothing.  sgn_unguarded_signer
# signs x by Alice, who requires item(x) and does not guard, and is admitted:
# its verdict is the conditions', no introductory act, and not malformed.
out=$(run 'check_named(sgn_not_added, V).')
check "a signed term in an atom not marked + is refused" \
      "V = malformed([signed(forward, 2, atom(item, [sgn(x, 1)]), not_added)])" "$out"
out=$(run 'check_named(sgn_other_role, V).')
check "a signed term whose role requires no atom with its speech-act variable is refused" \
      "V = malformed([signed(forward, 2, atom(item, [sgn(x, 2)]), not_required)])" "$out"
out=$(run 'check_named(sgn_not_required, V).')
check "a signed term whose speech-act variable no role requires is refused" \
      "V = malformed([signed(sign, 1, atom(item, [sgn(x, 1)]), not_required)])" "$out"
out=$(run 'check_named(sgn_unguarded_signer, V).')
check "a signed term of a role that requires its speech act and does not guard is admitted" \
      "V = not_grassroots([no_introductory_act])" "$out"
out=$(run 'compile_named(sgn_not_required).')
check "and a contract refused for its signed term is not compiled" \
      "% not compiled: sgn_not_required is malformed" "$(printf '%s' "$out" | tr '\n' ' ')"
check "and the message names the fault, in the words of def:schema" \
      "sign at role 1 carries a signed term whose speech-act variable occurs in no atom its role requires; check_named gives the faults." \
      "$(printf '%s' "$out" | tr '\n' ' ')"

# GAI's Definition Speech-act schema admits a signed term sgn(y, pi) for pi an
# agent role, in a schema written as a cschema too: sgn_community, sign
# written as a cschema, is admitted, and has no introductory act; sgn_listed
# signs at a listed role and is refused.
out=$(run 'check_named(sgn_community, V).')
check "a signed term of an agent role in a contract with community roles is admitted" \
      "V = not_grassroots([no_introductory_act])" "$out"
out=$(run 'check_named(sgn_listed, V).' 'compile_named(sgn_listed).')
check "a signed term of a listed role is refused" \
      "V = malformed([signed(note, 2, atom(got, [sgn(x, 2)]), not_agent_role)])" "$out"
check "and the message names the fault: its role is not an agent role" \
      "note at role 2 carries a signed term whose role is not an agent role; check_named gives the faults." \
      "$(printf '%s' "$out" | tr '\n' ' ')"

# The speech-act variable of a signed term is put to the clause of
# def:grounded on speech-act variables: carried from a required atom of no
# traceable provenance, the item loses it, and sent after it.
out=$(run 'check_named(sg_sgn_loose, V).' 'traceable_of(sg_sgn_loose, E).')
check "a signed speech act from an untraceable record: only friend keeps provenance" \
      "E = [friend]" "$out"
check "and the verdict is the second conjunct alone" \
      "V = not_grassroots([untraceable([item, sent, tagged])])" "$out"

# --- contracts with wards (GSC's Section 8, "Contracts with Wards", GSC 070c5d1)
# wd, children and their parents, stated positively (GSC 7e00aba): not
# syntactically grassroots, and grassroots with wards (def:introduction-wards,
# thm:grassroots-wards) through befriend, the kinds (identity, person,
# {child}), the guardianship (child, parenting, parent), child_adult_befriend
# and child_befriend; the verdict names [identity, person] last, where the
# leaving marks stood until GSC 7e00aba.  wards_of gives what the search
# found, whatever the verdict, and guardianships the guardianships for the
# kinds [iota, f] and a set of marks.
wd_found="introduction_with_wards(befriend, [child], [guardianship(child, parenting, parent)], [relay(child_adult_befriend, ward(1, child, guardian(3)), free(2)), relay(child_befriend, ward(1, child, guardian(3)), ward(2, child, guardian(4)))], [identity, person])"
out=$(run 'check_named(wd, V).' 'wards_of(wd, W).' 'contract_named(wd, C), guardianships(C?, [identity, person], [child], G).')
check "wd is grassroots with wards, its kinds identity and person" \
      "V = grassroots_with_wards(befriend, [child], [guardianship(child, parenting, parent)], [relay(child_adult_befriend, ward(1, child, guardian(3)), free(2)), relay(child_befriend, ward(1, child, guardian(3)), ward(2, child, guardian(4)))], [identity, person])" \
      "$out"
check "wards_of gives its introduction with wards" "W = $wd_found" "$out"
check "guardianships gives child's" \
      "G = [guardianship(child, parenting, parent)]" "$out"
out=$(run 'compile_named(wd).')
check_eq "a contract grassroots with wards is compiled, wd to eight displays" "8" \
         "$(printf '%s' "$out" | grep -c 'begin{align')"

# def:kinds and def:guardianship, one fixture per clause: each leaves child
# no guardianship, and the verdict is that of Section 3, the introductory act
# enter obstructed.
no_guardianship() { # no_guardianship <fixture> <what it breaks>
  out=$(run "check_named($1, V)." "wards_of($1, W)." "contract_named($1, C), guardianships(C?, [identity, person], [child], G).")
  check "$1: $2, so child has no guardianship" "G = []" "$out"
  check "$1: and no introduction with wards" "W = no_introduction_with_wards" "$out"
  check "$1: and the verdict is Section 3's" "V = not_grassroots([obstructed(enter, " "$out"
}
no_guardianship wd_iota_deleted "a schema deletes identity (def:kinds, clause 1)"
no_guardianship wd_no_iota      "adopt adds child without adding and forbidding identity (def:kinds, clause 2)"
no_guardianship wd_no_g         "enter adds parenting(r) at p and no parent(p) at r, v with no u (def:guardianship, clause 3)"
no_guardianship wd_no_w         "enter adds parent(p) at r and no parenting(r) at p, u with no v (def:guardianship, clause 3)"
no_guardianship wd_sigma_marked "enter's parent does not require person (def:guardianship, clause 3)"
no_guardianship wd_del_half     "of_age deletes parent(p) and not parenting(r) (def:guardianship, clause 4)"

# def:unobstructed-marks and def:relay, one fixture per clause: the
# guardianship stands and the introduction with wards fails.
no_wards() { # no_wards <fixture> <what it breaks>
  out=$(run "check_named($1, V)." "wards_of($1, W)." "contract_named($1, C), guardianships(C?, [identity, person], [child], G).")
  check "$1: child keeps its guardianship" "G = [guardianship(child, parenting, parent)]" "$out"
  check "$1: $2, so no introduction with wards" "W = no_introduction_with_wards" "$out"
  check "$1: and the verdict is Section 3's" "V = not_grassroots([obstructed(enter, " "$out"
  check_not "$1: no fault but the introductory act's" "volition(" "$out"
}
no_wards wd_req_unsupplied    "befriend requires vetted, which vet adds requiring approval besides identity and person (def:unobstructed-marks)"
no_wards wd_forb_other        "befriend forbids blocked of the other, and it forbids nothing (def:unobstructed-marks, GSC 7e00aba)"
no_wards wd_forb_added        "befriend forbids the friend atom it adds, and it forbids nothing (def:unobstructed-marks, GSC 7e00aba)"
no_wards wd_two_atoms         "befriend adds two atoms at a role (def:unobstructed-marks)"
no_wards wd_no_adult_relay    "no relay act with a ward role of child and a free role (def:introduction-wards)"
no_wards wd_no_child_relay    "no relay act with two ward roles of child (def:introduction-wards)"
no_wards wd_relay_extra_role  "a role of the relay act is neither a party nor a guardian role (def:relay, clause 1)"
no_wards wd_relay_guard_names "a guardian role adds an atom naming the other guardian role (def:relay, clause 1)"
no_wards wd_relay_req         "a free role requires parent(p) (def:relay, clause 2)"
no_wards wd_relay_forb        "a guardian role forbids friend(a), and a relay act forbids nothing (def:relay, GSC 7e00aba)"
no_wards wd_relay_forb_ward   "a ward role forbids friend of the other related role, and a relay act forbids nothing (def:relay, GSC 7e00aba)"
no_wards wd_relay_forb_free   "a free role forbids friend of the ward, and a relay act forbids nothing (def:relay, GSC 7e00aba)"
no_wards wd_relay_unguarded   "the adult's role does not guard, so the two are no parties (def:relay)"

# def:unobstructed-marks has no clause on the symmetry of e (GSC a885275):
# a schema adding friend of one role only, and one adding friend of
# an agent variable at a role that requires person, are admitted, and each
# contract is grassroots with wards as wd is.
admitted_wards() { # admitted_wards <fixture> <what it adds>
  out=$(run "check_named($1, V).")
  check "$1: $2, and it is grassroots with wards" \
        "V = grassroots_with_wards(befriend, [child], [guardianship(child, parenting, parent)], [relay(child_adult_befriend, ward(1, child, guardian(3)), free(2)), relay(child_befriend, ward(1, child, guardian(3)), ward(2, child, guardian(4)))], [identity, person])" \
        "$out"
}
admitted_wards wd_asymmetric "follow adds friend(q) at p and no friend(p) at q"
admitted_wards wd_introduce  "introduce adds friend(c) at q, c an agent variable, at a role that requires person"

# wd2, children and AI agents: two marks, a guardianship for each, befriend
# unobstructed but for both, and the relay acts of every pair -- child with a
# free role, child with child, child with agent, agent with a free role,
# agent with agent -- in the order of the set.
out=$(run 'check_named(wd2, V).')
check "wd2 is grassroots with wards for the two marks child and agent" \
      "V = grassroots_with_wards(befriend, [child, agent], [guardianship(child, parenting, parent), guardianship(agent, principal_of, principal)], [relay(child_adult_befriend, ward(1, child, guardian(3)), free(2)), relay(child_befriend, ward(1, child, guardian(3)), ward(2, child, guardian(4))), relay(child_agent_befriend, ward(1, child, guardian(3)), ward(2, agent, guardian(4))), relay(agent_person_befriend, ward(1, agent, guardian(3)), free(2)), relay(agents_befriend, ward(1, agent, guardian(3)), ward(2, agent, guardian(4)))], [identity, person])" \
      "$out"

# wd_two_marks adds a schema adding child and agent at one role: no kinds
# (identity, person, {child, agent}), the role adding two of person and the
# marks of M (def:kinds, clause 2); none with {child} alone either,
# enter_agent adding identity with agent and none of person and child; so no
# guardianship, and no introduction with wards.
out=$(run 'contract_named(wd_two_marks, C), guardianships(C?, [identity, person], [child, agent], G).' \
          'contract_named(wd_two_marks, C), guardianships(C?, [identity, person], [child], G).' \
          'wards_of(wd_two_marks, W).')
check "two marks added at one role: no guardianship for the pair" \
      "G = []" "$out"
check "and child alone has none, enter_agent adding identity with neither person nor child (def:kinds, clause 2)" \
      "G = []" "$out"
check "and there is no introduction with wards" \
      "W = no_introduction_with_wards" "$out"

# The atom of h of clause 2 of def:relay, on wd_attest: wd2 with the AI agent's attestation, enter_agent adding attestation(sgn(x, p)) at the agent, the one schema adding agent, and no schema deleting one, and every relay act with a ward role of agent requiring attestation(y) there, y in no other atom it requires.  Clause 2 at GSC a885275 admits an atom of h only where every schema that adds m at rho adds the record h'(rho, args) at the role at which it adds w(rho), principal_of here; enter_agent adds no record, so clause 2 admits no attestation, the relay acts with a ward role of agent fail, and wd_attest has no introduction with wards.  wr below adds the record at every guardian and is certified.
out=$(run 'check_named(wd_attest, V).' 'wards_of(wd_attest, W).' 'contract_named(wd_attest, C), relay_h(C?, H).')
check "wd_attest, enter_agent adding no record of the attestation at the principal, has no introduction with wards (def:relay, clause 2, GSC a885275)" \
      "W = no_introduction_with_wards" "$out"
check "and no atom of h" "H = []" "$out"
out=$(run 'check_named(wd2, V).' 'contract_named(wd2, C), relay_h(C?, H).')
check "wd2's relay acts require no atom of h" "H = []" "$out"

# One fixture per condition of that alternative: the guardianships stand, a relay act requires an attestation clause 2 does not admit, and there is no introduction with wards.
no_attest() { # no_attest <fixture> <what it breaks>
  out=$(run "check_named($1, V)." "wards_of($1, W)." "contract_named($1, C), guardianships(C?, [identity, person], [child, agent], G)." "contract_named($1, C), relay_h(C?, H).")
  check "$1: child and agent keep their guardianships" \
        "G = [guardianship(child, parenting, parent), guardianship(agent, principal_of, principal)]" "$out"
  check "$1: $2, so no introduction with wards" "W = no_introduction_with_wards" "$out"
  check "$1: and no atom of h" "H = []" "$out"
  check "$1: and the verdict is Section 3's" "V = not_grassroots([obstructed(enter, " "$out"
  check_not "$1: no fault but the introductory act's" "volition(" "$out"
  check_not "$1: and every predicate has traceable provenance" "untraceable(" "$out"
}
no_attest wd_attest_unadded "adopt_agent adds agent and no attestation (every schema that adds m adds an atom of h)"
no_attest wd_attest_deleted "revoke deletes an attestation (no schema deletes an atom of h)"
no_attest wd_attest_shared  "agents_befriend requires attestation(y) at both agents (a variable in no other atom it requires)"
no_attest wd_attest_role    "agent_person_befriend requires attestation(p) (arguments speech-act variables)"
no_attest wd_attest_child   "child_adult_befriend requires an attestation of the child, and enter adds none (a ward role of m)"
no_attest wd_attest_free    "agent_person_befriend requires an attestation of the person (a ward role)"

# Retiring, on wd_leaving: wd with retire(p?, r), which ends the guardianship
# of p over r, deleting friend(r) and parenting(r) at p and friend(p),
# parent(p) and child at r, adding person and retired at r.  Leaving marks
# are gone at GSC 7e00aba: retired is a record, which no definition asks to
# be forbidden, and wd_leaving is grassroots with wards as wd is.
# wd_leaving_forbidden forbids retired at every guarding role, as def:leaving
# had it: befriend forbids it then, and an introductory act unobstructed
# among the free forbids nothing, so there is no introduction with wards.
wl_found="introduction_with_wards(befriend, [child], [guardianship(child, parenting, parent)], [relay(child_adult_befriend, ward(1, child, guardian(3)), free(2)), relay(child_befriend, ward(1, child, guardian(3)), ward(2, child, guardian(4)))], [identity, person])"
out=$(run 'check_named(wd_leaving, V).' 'wards_of(wd_leaving, W).' 'wards_of(wd_leaving_forbidden, W).')
check "wd_leaving is grassroots with wards, retired a record" \
      "V = grassroots_with_wards(befriend, [child], [guardianship(child, parenting, parent)], [relay(child_adult_befriend, ward(1, child, guardian(3)), free(2)), relay(child_befriend, ward(1, child, guardian(3)), ward(2, child, guardian(4)))], [identity, person])" \
      "$out"
check "wards_of gives its introduction with wards" "W = $wl_found" "$out"
check "wd_leaving_forbidden, retired forbidden at every guarding role, has no introduction with wards (def:unobstructed-marks, GSC 7e00aba)" \
      "W = no_introduction_with_wards" "$out"
out=$(run 'compile_named(wd_leaving).')
check_eq "and wd_leaving is compiled, to nine displays" "9" \
         "$(printf '%s' "$out" | grep -c 'begin{align')"

# The fixtures that each failed a clause of def:leaving until GSC 7e00aba:
# with retired a record, each is grassroots with wards as wd_leaving is.
admitted_leaving() { # admitted_leaving <fixture> <what it does with retired>
  out=$(run "wards_of($1, W)." "check_named($1, V)." \
            "contract_named($1, C), guardianships(C?, [identity, person], [child], G).")
  check "$1: $2, and it is grassroots with wards" \
        "V = grassroots_with_wards(befriend, [child], [guardianship(child, parenting, parent)], [relay(child_adult_befriend, ward(1, child, guardian(3)), free(2)), relay(child_befriend, ward(1, child, guardian(3)), ward(2, child, guardian(4)))], [identity, person])" "$out"
  check "$1: child keeps its guardianship" "G = [guardianship(child, parenting, parent)]" "$out"
}
admitted_leaving wd_leave_unforbidden "retire's guarding role does not forbid retired"
admitted_leaving wd_leave_deleted     "revive deletes retired"
admitted_leaving wd_leave_unmarked    "quit adds retired at a person's role"
admitted_leaving wd_leave_guardian    "adopt adds parent(p) at r and does not forbid retired at p"

# --- agent-named contracts with wards (def:sg-wards, CSSN's paper) ---------
# wd_leaving with gather(p?, p[club(*, n)] ; n), whose listed role is the
# agents p lists and requires child: an agent-named contract with wards.
# wd_listed's listed role adds noted, no mark in M, friend atom or atom of
# g or w, so it meets clause 2 of def:sg-wards, and clauses 1 and 3 as
# wd_leaving does: syntactically grassroots with wards.  wd_listed_leaving's
# adds retired, a leaving mark until GSC 7e00aba, and a record since, so it
# is syntactically grassroots with wards as well; GSC 070c5d1's guardianship
# has no g or w, and clause 2 of def:sg-wards asks of a listed role then
# only that it add or delete no mark in M and no atom of e.
out=$(run 'check_named(wd_listed, V).')
check "a listed role adding no mark, leaving mark, friend or guardianship atom: syntactically grassroots with wards" \
      "V = syntactically_grassroots_with_wards(befriend, [child], [guardianship(child, parenting, parent)], [relay(child_adult_befriend, ward(1, child, guardian(3)), free(2)), relay(child_befriend, ward(1, child, guardian(3)), ward(2, child, guardian(4)))], [identity, person])" \
      "$out"
out=$(run 'check_named(wd_listed_leaving, V).' 'wards_of(wd_listed_leaving, W).')
check "a listed role adding retired, a record, is syntactically grassroots with wards (GSC 7e00aba)" \
      "V = syntactically_grassroots_with_wards(befriend, [child], [guardianship(child, parenting, parent)], [relay(child_adult_befriend, ward(1, child, guardian(3)), free(2)), relay(child_befriend, ward(1, child, guardian(3)), ward(2, child, guardian(4)))], [identity, person])" \
      "$out"

# --- contracts with wards, GSC a885275 (sections/07c-wards.tex) -------------
# A schema deletes an atom at a role if the role deletes it, marking it -, or
# clears an atom it matches; clause 1 of def:guardianship asks that no schema add
# or delete a mark in M at more than one role; and clause 2 of def:relay
# admits, in a relay act with two ward roles, e of the other ward role at the
# guardian role of one (GnW:4), and an atom of h at a ward role only where
# every schema adding v(rho) at a role adds there the record h'(rho, args),
# and adds the atom of h at rho or requires the record at a role requiring
# w(rho).  A leaving mark, a mark, has no argument, and a cleared atom
# carries the wildcard as one, so no cleared atom deletes a leaving mark.
out=$(run 'check_named(wd_ward_e, V).')
check "wd_ward_e: each parent of child_befriend requires friend of the other child, e of the other ward role (def:relay, clause 2, GnW:4): grassroots with wards" \
      "V = grassroots_with_wards(befriend, [child], [guardianship(child, parenting, parent)], [relay(child_adult_befriend, ward(1, child, guardian(3)), free(2)), relay(child_befriend, ward(1, child, guardian(3)), ward(2, child, guardian(4)))], [identity, person])" \
      "$out"
no_wards wd_ward_e_own         "a parent of child_befriend requires friend of their own child, e of no other ward role (def:relay, clause 2)"
no_wards wd_relay_guard_clears "a parent of child_befriend clears friend(*), deleting an atom naming the other guardian role (def:relay, clause 1)"
no_guardianship wd_twins       "twins adds child at two roles (def:kinds, clause 2)"
no_guardianship wd_clear_g     "drop clears parent(*), an atom of u, with no listed role over it (def:guardianship, clause 4)"

# A guarding role that can act (GSC 0a30d52, def:guardianship): sign(p? ; y),
# an act for any agent who can act, with person(p) or child(p) and parent of
# someone in its body: certified as wd is; with no such formula, or with
# person(p) alone, sign's guarding role is held to nothing it meets, and
# there is no introduction with wards.
out=$(run 'check_named(wd_can_act, V).' 'wards_of(wd_cannot_act, W).' 'wards_of(wd_can_act_f, W).')
check "wd_can_act: sign's role can act, and the contract is certified as wd is" \
      "V = syntactically_grassroots_with_wards(befriend, [child], [guardianship(child, parenting, parent)], [relay(child_adult_befriend, ward(1, child, guardian(3)), free(2)), relay(child_befriend, ward(1, child, guardian(3)), ward(2, child, guardian(4)))], [identity, person])" "$out"
check_eq "wd_cannot_act: sign requires identity alone, so no introduction with wards" \
      "W = no_introduction_with_wards" "$(printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^W = ' | sed -n 1p)"
check_eq "wd_can_act_f: person(p) alone in sign's body is not that p can act" \
      "W = no_introduction_with_wards" "$(printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^W = ' | sed -n 2p)"

# wr: AI agents, every guardian holding the record of the agent's
# attestation, added by enter_agent at the creator and by make_guardian at
# the guardian it makes, who copies it from a guardian; guardian_of and
# guarded_by the v and u of agent's guardianship (GSC 070c5d1).
wr_found="introduction_with_wards(befriend, [agent], [guardianship(agent, guardian_of, guarded_by)], [relay(agent_person_befriend, ward(1, agent, guardian(3)), free(2)), relay(agents_befriend, ward(1, agent, guardian(3)), ward(2, agent, guardian(4)))], [identity, person])"
out=$(run 'check_named(wr, V).' 'wards_of(wr, W).' 'contract_named(wr, C), relay_h(C?, H).')
check "wr: the record at every guardian, the attestation an atom of h: grassroots with wards" \
      "V = grassroots_with_wards(befriend, [agent], [guardianship(agent, guardian_of, guarded_by)], [relay(agent_person_befriend, ward(1, agent, guardian(3)), free(2)), relay(agents_befriend, ward(1, agent, guardian(3)), ward(2, agent, guardian(4)))], [identity, person])" \
      "$out"
check "wards_of gives its introduction with wards" "W = $wr_found" "$out"
check "relay_h names the attestation at each ward role" \
      "H = [h(agent_person_befriend, 1, attestation), h(agents_befriend, 1, attestation), h(agents_befriend, 2, attestation)]" "$out"
out=$(run 'contract_named(wr, C), guardianships(C?, [identity, person], [agent], G).')
check "wr: (agent, guardian_of, guarded_by) a guardianship for agent" \
      "guardianship(agent, guardian_of, guarded_by)" "$out"

no_record() { # no_record <fixture> <what it breaks>
  out=$(run "check_named($1, V)." "wards_of($1, W)." "contract_named($1, C), relay_h(C?, H).")
  check "$1: $2, so no introduction with wards" "W = no_introduction_with_wards" "$out"
  check "$1: and no atom of h" "H = []" "$out"
  check "$1: and the verdict is Section 3's" "V = not_grassroots([obstructed(befriend, " "$out"
}
no_record wr_rec_creator    "make_guardian adds guardian_of(r) and no record at the guardian (def:relay, clause 2)"
no_record wr_rec_unrequired "make_guardian adds the record at the guardian, adding no attestation at r and requiring the record at no role requiring guardian_of(r) (def:relay, clause 2)"
no_record wr_clear_h        "wipe clears attestation(*), deleting atoms of h (def:relay, clause 2)"
no_record wr_clear_v        "quit clears guardian_of(*), an atom of v (def:guardianship, clause 1, GSC a885275)"
out=$(run 'contract_named(wr_clear_v, C), guardianships(C?, [identity, person], [agent], G).')
check "wr_clear_v: guardian_of is a v of no guardianship for agent" \
      "G = [guardianship(agent, principal_of, principal)]" "$out"

# GSC a885275 (sections/07c-wards.tex): clause 1 of def:guardianship asks
# that no schema clear an atom of g, of w or of v; and clause 2 of def:relay that
# a schema adding m at rho add the record at the role at which it adds
# w(rho), and that every other schema adding v(rho) require a record at a
# role requiring w(rho) and add it where it adds v(rho).
out=$(run "check_named(wr_clear_w, V)." "wards_of(wr_clear_w, W)." "contract_named(wr_clear_w, C), guardianships(C?, [identity, person], [agent], G).")
check "wr_clear_w: drop deletes agent requiring no guarded_by, and clears principal_of(*), an atom of v (def:guardianship, clauses 2 and 1), so agent has no guardianship" "G = []" "$out"
check "wr_clear_w: and no introduction with wards" "W = no_introduction_with_wards" "$out"
check "wr_clear_w: and the verdict is Section 3's" "V = not_grassroots([obstructed(befriend, " "$out"
no_record wr_rec_h_added "make_guardian adds the attestation at r and the record at q, adds no agent, and requires no record (def:relay, clause 2)"
no_record wr_rec_third "enter_agent adds guardian_of(r) at a third role with no record, the record being asked at every role at which it adds an atom of v naming r (def:relay, clause 2, GSC 070c5d1)"

# GSC a885275 (sections/07c-wards.tex): clause 1 of def:guardianship asks
# that no schema clear an atom of g, of w or of v; and clause 5 that a
# schema deleting, at a role, v(u) for a role or an agent variable u delete
# or forbid w(u) there.
no_record wr_quit "quit(q?) clears guardian_of(*), an atom of v, and adds resigned, deleting v(u) for no role and no agent variable u (def:guardianship, clause 1)"
out=$(run 'contract_named(wr_quit, C), guardianships(C?, [identity, person], [agent], G).')
check "wr_quit: guardian_of is a v of no guardianship for agent" \
      "G = [guardianship(agent, principal_of, principal)]" "$out"
no_record wr_release "release deletes guardian_of(x), x an agent variable and no role of it, deleting no guarded_by at a role (def:guardianship, clause 4, GSC 070c5d1)"
no_record wr_release_kept "release deletes guardian_of(x), x an agent variable, and neither deletes nor forbids principal_of(x) (def:guardianship, clause 5)"
out=$(run 'contract_named(wr_release_kept, C), guardianships(C?, [identity, person], [agent], G).')
check_not "wr_release_kept: guardian_of is no v of a guardianship for agent" \
      "guardianship(agent, guardian_of, guarded_by)" "$out"
check "wr_release_kept: principal_of the v of its one guardianship" \
      "guardianship(agent, principal_of, principal)" "$out"

# GSC a885275 (sections/07c-wards.tex, Definition Relay act, clause 2): where
# a relay act has two ward roles, the guardian role of one may require e of
# the other ward role and its record; and a relay act adds at a free role
# the record of each ward role.  wr's agent_person_befriend adds at Bob the
# record agent_of(role(1), y), as GAI's agent_acquaint does.
no_record wr_free_unrecorded "agent_person_befriend adds at its free role no record of the agent (def:relay, clause 2, GSC a885275)"
out=$(run 'check_named(wr_rec_other, V).' 'contract_named(wr_rec_other, C), relay_h(C?, H).')
check "wr_rec_other: a guardian role of agents_befriend requires the record of the other ward, agent_of(role(2), z) (def:relay, clause 2, GSC a885275; GnW:4): grassroots with wards as wr is" \
      "V = grassroots_with_wards(befriend, [agent], [guardianship(agent, guardian_of, guarded_by)], [relay(agent_person_befriend, ward(1, agent, guardian(3)), free(2)), relay(agents_befriend, ward(1, agent, guardian(3)), ward(2, agent, guardian(4)))], [identity, person])" \
      "$out"
check "wr_rec_other: relay_h names the attestation at each ward role" \
      "H = [h(agent_person_befriend, 1, attestation), h(agents_befriend, 1, attestation), h(agents_befriend, 2, attestation)]" "$out"
no_record wr_rec_other_w "a guardian role of agents_befriend requires principal_of(role(2)), w of the other ward role, which clause 2 admits only at its own guardian role (def:relay, clause 2, GSC a885275)"

# --- listed roles and name terms (def:role, def:introduction, def:unobstructed)
# GSN with one schema more, each failing one condition, and two contracts
# that stand on their own, failing def:introduction and clause 1 of
# def:unobstructed by a name term.
out=$(run 'check_named(an_named_intro, V).')
check "an introductory act with a name term is none, by def:introduction" \
      "V = not_grassroots([no_introductory_act])" "$out"
out=$(run 'check_named(an_named_unary, V).')
check "identity added only by a schema with a name term is unobtainable, by clause 1 of def:unobstructed" \
      "V = not_grassroots([obstructed(befriend, 1, atom(identity, []), unobtainable), obstructed(befriend, 2, atom(identity, []), unobtainable)])" \
      "$out"
# Over a listed role pi[rho(*, u_2, ..., u_r)] (def:role, def:extent, GSC
# 8064cfb): its base is the agent role pi, so it joins pi in the role graph
# (def:volition), it is no agent role, so an atom it requires is no psi of
# def:grounded, and the first part of clause 2 of def:unobstructed asks of
# it what the second asks of an agent role, the fault naming it
# listed_role.  Only an agent role may carry the mark ?, and a role that
# does not guard adds or deletes an atom (def:schema, GSC f3c4f43 and
# 70afdc4): sn_listed_guard's listed
# role carries ?, and sn_listed_inert's adds and deletes nothing, and each is
# refused.
# GSN extends GKK: acquaint stays its unobstructed introductory act, and
# befriend's obstructions are read off intro_acts.
out=$(run "intro_acts_variant(sn_listed_forbidden, $GSNV, A).")
check "a listed role adding friend, which befriend forbids, fails clause 2 at both roles" \
      "A = [intro_act(acquaint, unobstructed), intro_act(befriend, obstructed([obstructed(befriend, 1, atom(knows, [role(2)]), unobtainable), obstructed(befriend, 2, atom(knows, [role(1)]), unobtainable), obstructed(befriend, 1, atom(friend, [role(2)]), listed_role(befriend_listed, 2, atom(friend, [role(1)]))), obstructed(befriend, 2, atom(friend, [role(1)]), listed_role(befriend_listed, 2, atom(friend, [role(1)])))]))]" \
      "$out"
out=$(run "check_variant(sn_listed_witness, $GSNV, V)." "traceable_variant(sn_listed_witness, $GSNV, E).")
check "a speech act traced through a listed role only fails traceable provenance" \
      "V = not_grassroots([untraceable([noted])])" "$out"
check_not "and noted is not among the predicates traced through agent roles" "noted" \
          "$(printf '%s' "$out" | grep '^E = \|GLP> E = ')"
out=$(run "check_variant(sn_listed_guard, $GSNV, V)." "compile_variant(sn_listed_guard, $GSNV).")
check "a listed role in the guard is admitted, and guards no component of the role graph (def:volition: a guarding agent role in each)" \
      "V = not_grassroots([volition(split, 1, 2)])" "$out"
check "and it is not compiled, being not syntactically grassroots" \
      "% not compiled: sn_listed_guard is not syntactically grassroots" \
      "$(printf '%s' "$out" | tr '\n' ' ')"
out=$(run "check_variant(sn_listed_inert, $GSNV, V).")
check "a listed reading role whose base is a guarding role, which its anchor names, needs no atom of the guarding role (def:volition, GSC 5e014fd)" \
      "V = syntactically_grassroots" "$out"
out=$(run "check_variant(sn_listed_far, $GSNV, V).")
check "a listed reading role whose base is no guarding role and no guarding role's atom names has no edge" \
      "V = not_grassroots([volition(idle, 1, 2), changes_nothing(idle, 3)])" "$out"
out=$(run "check_variant(sn_listed_far_edge, $GSNV, V).")
check "and with the guarding role requiring an atom naming its base it is admitted" \
      "V = syntactically_grassroots" "$out"
out=$(run "check_variant(sn_cond_listed, $GSNV, V)." "variant(sn_cond_listed, $GSNV, D), as_read(D, R)." "variant(sn_cond_listed_named, $GSNV, D), as_read(D, R).")
check "a variable bound in a condition, holding an atom, its anchor held by the guarding role, is admitted (GSC #12, 2026-11-06 11:26 UTC, 1)" \
      "V = syntactically_grassroots" "$out"
check_eq "and the reader infers it, reading the contract as if it were among the names" \
         "$(printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^R = ' | sed -n 1p)" \
         "$(printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^R = ' | sed -n 2p)"
out=$(run "check_variant(sn_listed_reading, $GSNV, V).")
check "a listed reading role whose guarding role requires listed(Alice, n), as close's leader does, is admitted" \
      "V = syntactically_grassroots" "$out"
out=$(run "check_variant(sn_listed_unguarded, $GSNV, V).")
check "a listed reading role in a schema with no guarding role is refused, though idled(n) is a signature atom (def:volition)" \
      "V = not_grassroots([listed_reading(idle, 2)])" "$out"
read -r -d '' idle_tex <<'EOF'
&c'_q := c_q \qquad (q \in \mathrm{ext}_c(\Alice[\mathit{\detokenize{listed}}(\ast,n)]),\ q \neq \Alice),\\
EOF
check "and each member's line of its compiled form leaves the member's state unchanged (def:compile)" \
      "$(printf '%s' "$idle_tex" | squash)" \
      "$(run "compile_schema_variant(sn_listed_reading, $GSNV, idle)." | sed -n '/begin{align/,/end{align/p' | sed 's/GLP>//' | squash)"

# --- listed roles formed otherwise (def:role) ------------------------------
# close_b's listed role is of itself, no agent role; note_l's carries a
# signed term among its arguments, which GAI's Definition Speech-act schema admits
# only in an atom marked +; close_h's has an argument m its head does not list: the
# contract is malformed, each fault named, and it is not compiled.
out=$(run 'check_named(ls_faults, V).' 'compile_named(ls_faults).')
check "listed roles of no agent role, with a signed term, or with an unlisted variable are refused" \
      "V = malformed([not_in_head(close_h, svar(m)), listed_base(close_b, 2), listed_signed(note_l, 2)])" \
      "$out"
check "and it is not compiled, the message naming the faults" \
      "% not compiled: ls_faults is malformed: close_h has a variable its head does not list; close_b at role 2 has a listed role whose base is not an agent role of the schema; note_l at role 2 has a listed role with a signed term among its arguments; check_named gives the faults." \
      "$(printf '%s' "$out" | tr '\n' ' ')"

# --- the head of a schema (def:schema at GSC 0228e79) ----------------------
# sign's head lists x twice and the role p, and leaves out y: the contract is
# malformed, each fault named, and it is not compiled.
out=$(run 'check_named(hd_faults, V).' 'compile_named(hd_faults).')
check "a head that repeats a variable, lists a role and leaves out a variable is refused" \
      "V = malformed([head_repeated(sign, svar(x)), head_not_variable(sign, role(1)), not_in_head(sign, svar(y))])" \
      "$out"
check "and it is not compiled, the message naming the faults" \
      "% not compiled: hd_faults is malformed: sign lists a variable twice in its head; sign lists in its head an entry that is not a variable; sign has a variable its head does not list; check_named gives the faults." \
      "$(printf '%s' "$out" | tr '\n' ' ')"

# --- the notation (def:schema, def:numbers) --------------------------------
# notation_contract prints a contract's schemas from its term as Definition
# Speech-act schema writes them (GSC 859a007, Section 3.2), the clause
# tau: H <- B guarded by G, a token to a line, an empty line ending a line of
# the text (notation.glp; README, "The notation"); cascade.sh joins the tokens
# into a record's schemas.txt, as notation() does here.  GSG's befriend is
# the schema Section 3.2 displays, after GKK's establish, forbidding the
# identity it adds, acquaint and introduce; GSN's close is Section 3.2's
# example of a listed role (def:role), its quantified conjuncts in its head
# and its body, as GSN.glp writes it, with the identity and without the
# leader's own -member the paper's display has; and sg_reflexive, GSG's
# variant, declares friend reflexive.
notation() { # notation <term> ; the text notation_contract prints, its tokens joined
  run "notation_contract($1)." | sed -e 's/^\(GLP> \)*//' | perl -ne '
    chomp;
    if ($_ eq "%% notation begin") { $on = 1; next }
    if ($on && $_ eq "%% notation end") { $on = 0; next }
    next unless $on;
    if ($_ eq "") { print "$line\n"; $line = "" } else { $line .= $_ }'
}
one_schema() { # one_schema <name> ; from the notation on stdin, the lines of the schema <name>
  awk -v s="$1: " 'index($0, s) == 1 { on = 1 } on && /^$/ { exit } on'
}
gsg_notation=$(cat <<'EOF'
establish: identity(Alice), knows(Alice, Alice) <-
    not identity(Alice) guarded by Alice

acquaint: knows(Alice, Bob), knows(Bob, Alice) <-
    identity(Alice), identity(Bob) guarded by Alice, Bob

introduce: knows(Bob, Carol) <-
    identity(Bob), knows(Bob, Alice), identity(Alice), knows(Alice, Bob), knows(Alice, Carol) guarded by Bob, Alice

befriend: friend(Alice, Bob), friend(Bob, Alice) <-
    identity(Alice), knows(Alice, Bob), not friend(Alice, Bob), identity(Bob), knows(Bob, Alice), not friend(Bob, Alice) guarded by Alice, Bob

unfriend: not friend(Alice, Bob), not friend(Bob, Alice) <-
    identity(Alice), friend(Alice, Bob), identity(Bob), friend(Bob, Alice) guarded by Alice
EOF
)
check_eq "GSG's schemas print as def:schema writes a clause, befriend as Section 3.2 writes it" \
         "$gsg_notation" "$(notation "$GSGT")"
close_notation=$(cat <<'EOF'
close: closed(Alice, n), not listed(Alice, Alice, n), not member(Alice, <Alice>.n), forall Bob (listed(Alice, Bob, n) -> not member(Bob, <Alice>.n)) <-
    identity(Alice), listed(Alice, Alice, n), member(Alice, <Alice>.n), forall Bob (listed(Alice, Bob, n) -> identity(Bob), member(Bob, <Alice>.n)) guarded by Alice
EOF
)
check_eq "GSN's close prints its listed role as quantified conjuncts of its head and its body, and its name term, as def:role writes them" \
         "$close_notation" "$(notation "$GSNT" | one_schema close)"
REFL=$(run "variant(sg_reflexive, $GSGV, C)." | sed -e 's/^\(GLP> \)*//' | grep -E '^C = ' | head -1 | sed -e 's/^C = //')
check_eq "a contract declaring friend reflexive prints the declaration first" \
         "Reflexive predicates: friend" "$(notation "$REFL" | head -1)"

# --- Values (GSC, Section 3.2 and the appendix "Values in Speech-Act Schemas") -----
# "Speech-act schemas allow values of any type: an argument of an atom may be a
# value or a value variable, a schema may carry a constraint on its value
# variables, which every binding satisfies, and an atom added or deleted may
# carry a multiplicity, a count of copies and so a positive whole number ...
# A value names no agent, so the conditions below do not concern it."  The
# term form is Currencies' GB.glp: num(x), the value variable x or the
# number x; times(num(k), A); nschema(Name, Vars,
# Constraint, Roles), the constraint a conjunction of linear equalities and
# inequalities (def:numbers; README, "Writing a contract").  A binding sends a
# value variable to a value and a multiplicity to a positive whole number,
# and an introduction chooses its own values (def:binding-numbers; the
# appendix "Values in Speech-Act Schemas"), and whether some choice meets the
# clauses is decided exactly, the constraints being linear (linear.glp).
# A local state is a finite set of ground atoms (GSC, branch sets-2026-11-24,
# Calculus record items 49, 56 and 57): an atom carries no multiplicity, an
# amount is a set variable, and the checker refuses every multiplicity,
# multiplicity(Schema, Role, Atom).  The fixtures below that write one stay,
# each refused; the comments above them tell what they tested when the domain
# was multisets.
echo "--- numbers (GSC, Section 3.2 and its appendix) ---"

# The checker's fixtures with values (contracts.glp, "Values").  nm_bonds
# is syntactically grassroots.  def:unobstructed asks that an atom be added
# by a schema at a binding, a number matched by equality there, "no condition
# reading a constraint" (the appendix, after def:binding-numbers), and a
# schema of arity one of clause 1 carrying none (def:numbers).  Clause 1:
# nm_supplied's meet requires score(5), which score adds at the binding
# sending k to 5, carrying no constraint; nm_admits's and nm_excludes's score
# carries one, and supplies nothing, whatever it says; nm_other_number's
# score adds score(4), and 4 is not 5.  Clause 2: nm_forbid_admits's and
# nm_forbid_excludes's meet forbids date(0), which set_date adds at the
# binding sending t to 0, its constraint unread, set_date having Bob in no
# role.  A value of the introductory act is the introduction's to choose (the
# appendix "Values in Speech-Act Schemas"): in nm_intro_var score adds score(n)
# whatever the value, and in nm_intro_var_bounded score carries a constraint,
# so supplies nothing.  nm_blocked's advance adds date(0), its constraint
# unread, Bob in no role: obstructed.  A multiplicity is a positive whole
# number at every binding, and the constraints of raise are unread:
# nm_mult_unsat's and nm_mult_sat's raise add flag, which meet forbids; and
# nm_mult_zero writes a multiplicity 0, which is refused.
out=$(run "check_named(nm_bonds, V)." "traceable_of(nm_bonds, E)." \
          "check_named(nm_supplied, V)." "check_named(nm_blocked, V).")
check "a contract with numbers, multiplicities and constraints of each kind is syntactically grassroots" \
      "V = syntactically_grassroots" "$(printf '%s\n' "$out" | grep 'V = ' | sed -n 1p)"
check "its predicates all have traceable provenance, bond and date with numeric arguments" \
      "E = [identity, knows, bond, date, coin]" "$out"
check "a number required at the introductory act is supplied by a schema of arity one adding it at the binding sending its value variable to that number" \
      "V = syntactically_grassroots" "$(printf '%s\n' "$out" | grep 'V = ' | sed -n 2p)"
check "a value forbidden at the introductory act, added at the binding sending t to -1, is obstructed" \
      "V = not_grassroots([obstructed(meet, 1, atom(date, [num(0)]), blocked_by(advance, 1, atom(date, [num(t1)])))])" "$out"
out=$(run "check_named(nm_admits, V)." "check_named(nm_excludes, V)." \
          "check_named(nm_other_number, V)." "check_named(nm_forbid_admits, V)." \
          "check_named(nm_forbid_excludes, V)." "check_named(nm_intro_var, V)." \
          "check_named(nm_intro_var_bounded, V)." "compile_named(nm_blocked).")
nmv() { printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^V = ' | sed -n "$1p"; }
check_eq "a required score(5) is not supplied by a schema of arity one carrying a constraint, though it admits 5, k > 3" \
         "V = not_grassroots([obstructed(meet, 1, atom(score, [num(5)]), unobtainable), obstructed(meet, 2, atom(score, [num(5)]), unobtainable)])" "$(nmv 1)"
check_eq "nor by one carrying a constraint that excludes 5, k <= 4" \
         "V = not_grassroots([obstructed(meet, 1, atom(score, [num(5)]), unobtainable), obstructed(meet, 2, atom(score, [num(5)]), unobtainable)])" "$(nmv 2)"
check_eq "a required score(5) is not supplied by a schema adding score(4), a number matched by equality" \
         "V = not_grassroots([obstructed(meet, 1, atom(score, [num(5)]), unobtainable), obstructed(meet, 2, atom(score, [num(5)]), unobtainable)])" "$(nmv 3)"
check_eq "a forbidden date(0) is added by a schema adding date(t) under a constraint that admits 0, t <= 3, the other party in no role: obstructed" \
         "V = not_grassroots([obstructed(meet, 1, atom(date, [num(0)]), blocked_by(set_date, 1, atom(date, [num(t)])))])" "$(nmv 4)"
check_eq "a forbidden date(0) is added by a schema adding date(t), the constraint that excludes 0, t > 3, unread: obstructed" \
         "V = not_grassroots([obstructed(meet, 1, atom(date, [num(0)]), blocked_by(set_date, 1, atom(date, [num(t)])))])" "$(nmv 5)"
check_eq "a number of the introductory act required, supplied whatever number its introduction chooses" \
         "V = syntactically_grassroots" "$(nmv 6)"
check_eq "a value of the introductory act required, by a schema carrying a constraint: not supplied" \
         "V = not_grassroots([obstructed(meet, 1, atom(score, [num(n)]), unobtainable), obstructed(meet, 2, atom(score, [num(n)]), unobtainable)])" "$(nmv 7)"
check "a contract whose introductory act is obstructed by a value is not compiled" \
      "% not compiled: nm_blocked is not syntactically grassroots" "$(printf '%s\n' "$out" | tr '\n' ' ')"
NMBL=$(run "contract_named(nm_blocked, C)." | sed -e 's/^\(GLP> \)*//' | grep -E '^C = ' | head -1 | sed -e 's/^C = //')
check "the introductory acts of that contract name meet obstructed by advance" \
      "A = [intro_act(meet, obstructed([obstructed(meet, 1, atom(date, [num(0)]), blocked_by(advance, 1, atom(date, [num(t1)])))]))]" "$(run "intro_acts($NMBL, A).")"
out=$(run "check_named(nm_mult_unsat, V)." "check_named(nm_mult_sat, V)." "check_named(nm_mult_zero, V)." "compile_named(nm_mult_zero).")
mmv() { printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^V = ' | sed -n "$1p"; }
check_eq "a schema adding a forbidden atom k times is refused, a local state being a set" \
         "V = malformed([multiplicity(raise, 1, atom(flag, []))])" "$(mmv 1)"
check_eq "under k <= 1 too: refused" \
         "V = malformed([multiplicity(raise, 1, atom(flag, []))])" "$(mmv 2)"
check_eq "a multiplicity written as 0 is refused" \
         "V = malformed([multiplicity(mint, 1, atom(coin, [role(1)]))])" "$(mmv 3)"
check "and the message names the fault" \
      "mint at role 1 carries a multiplicity, and a local state is a set;" "$(printf '%s\n' "$out" | tr '\n' ' ')"
nm_mint_display='\begin{align*}&c'"'"'_{\Alice}:=c_{\Alice}\cup\{\mathit{\detokenize{bond}}(\Alice,d)\},\\&\text{provided}\mathit{\detokenize{identity}},\mathit{\detokenize{date}}(t)\inc_{\Alice},\\&\text{provided}d>t\landd\let+30,\\&\text{guardedby}\{\Alice\}\end{align*}'
check_eq "nm_bonds's mint compiles its constraint, a conjunction, and as \\land and a sum as +" \
         "$nm_mint_display" "$(compiled nm_bonds mint)"
nm_mint_notation=$(cat <<'EOF'
mint: bond(Alice, Alice, d) <-
    identity(Alice), date(Alice, t), d > t, d <= t + 30 guarded by Alice
EOF
)
NMB=$(run "contract_named(nm_bonds, C)." | sed -e 's/^\(GLP> \)*//' | grep -E '^C = ' | head -1 | sed -e 's/^C = //')
check_eq "nm_bonds's mint prints its constraint after its body, and as a comma" \
         "$nm_mint_notation" "$(notation "$NMB" | one_schema mint)"

# An introductory act carries no constraint, and no condition reads one
# (def:numbers and the appendix, after def:binding-numbers).  nm_two_between's
# and nm_half's meet carries one, so is no introductory act.  nm_cover's,
# nm_gap's and nm_evens's and nm_counts's meet forbid date(x) or date(k), which
# low, high and count add whatever their constraints say.  nm_joint's meet
# requires score(x), which a schema with a constraint does not supply, and
# forbids date(x), added whatever x is.  A constraint is any decidable
# condition combined by the connectives: nm_or's disjunction and
# nm_nonlinear's product of two value variables are admitted.
out=$(run "check_named(nm_two_between, V)." "check_named(nm_cover, V)." \
          "check_named(nm_gap, V)." "check_named(nm_evens, V)." \
          "check_named(nm_counts, V)." "check_named(nm_half, V)." \
          "check_named(nm_joint, V)." "check_named(nm_or, V)." \
          "check_named(nm_nonlinear, V)." "compile_named(nm_nonlinear).")
lnv() { printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^V = ' | sed -n "$1p"; }
check_eq "a schema with a constraint is no introductory act" \
         "V = not_grassroots([no_introductory_act])" "$(lnv 1)"
check_eq "a value forbidden at the introductory act, added by one schema below 5 and by another above 5: obstructed at every introduction" \
         "V = not_grassroots([obstructed(meet, 1, atom(date, [num(x)]), blocked_by(low, 1, atom(date, [num(t)])))])" "$(lnv 2)"
check_eq "added below 5 and above 6, the constraints unread: obstructed" \
         "V = not_grassroots([obstructed(meet, 1, atom(date, [num(x)]), blocked_by(low, 1, atom(date, [num(t)])))])" "$(lnv 3)"
check_eq "a multiplicity of the act forbidden as a date, and one of count, refused, a local state being a set" \
         "V = malformed([multiplicity(meet, 1, atom(badge, [])), multiplicity(count, 1, atom(tally, []))])" "$(lnv 4)"
check_eq "the same, count adding date(t) at every whole number: refused" \
         "V = malformed([multiplicity(meet, 1, atom(badge, [])), multiplicity(count, 1, atom(tally, []))])" "$(lnv 5)"
check_eq "a multiplicity with 2k = 3: refused" \
         "V = malformed([multiplicity(meet, 1, atom(badge, []))])" "$(lnv 6)"
check_eq "neither clause met, the constraints unread" \
         "V = not_grassroots([obstructed(meet, 1, atom(score, [num(x)]), unobtainable), obstructed(meet, 1, atom(date, [num(x)]), blocked_by(set_date, 1, atom(date, [num(t)])))])" "$(lnv 7)"
check_eq "a constraint with a disjunction is admitted" \
         "V = syntactically_grassroots" "$(lnv 8)"
check_eq "a constraint with a product of two value variables is admitted" \
         "V = syntactically_grassroots" "$(lnv 9)"
check "and it is compiled, the product printed" \
      "begin{align" "$out"

# A reading role that reads a number, admitted, the guarding role requiring
# knows of it (def:schema and def:volition, GSC 0380a8a; GB's mature of
# b9369200, which GB's redemption replaces, redeem since 18f28661).  The
# malformations the passage forbids, each refused (README, "The
# verdicts"): a multiplicity that is not a number; a constraint on an agent,
# the passage admitting one on the value variables; and a head that lists a
# number and a value variable twice and leaves out the value variables
# the atoms and the constraint carry.  A multiplicity on an atom required, on
# one forbidden, and on an atom added and deleted at one role is refused, a
# local state being a set.
out=$(run "check_named(nm_reading_role, V).")
check "a reading role that reads a number, the guarding role requiring knows of it, is admitted" \
      "V = syntactically_grassroots" "$out"
out=$(run "check_named(nm_tally, V).")
check "a schema with no guarding role whose signature atom carries a multiplicity is refused, a local state being a set" \
      "V = malformed([multiplicity(tally, 2, atom(tallied, [role(1)]))])" "$out"
out=$(run "check_named(nm_mult_kept, V)." \
          "check_named(nm_mult_forbidden, V)." "check_named(nm_mult_agent, V)." \
          "check_named(nm_constraint_agent, V)." "check_named(nm_added_deleted, V)." \
          "check_named(nm_head, V)." "compile_named(nm_head).")
check "a multiplicity on an atom required and not deleted is refused, a local state being a set" \
      "V = malformed([multiplicity(spend, 1, atom(coin, [role(1)]))])" "$(printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^V = ' | sed -n 1p)"
check "a multiplicity on an atom forbidden is refused" \
      "V = malformed([multiplicity(hoard, 1, atom(coin, [role(1)]))])" "$(printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^V = ' | sed -n 2p)"
check "a multiplicity that is not a number is refused" \
      "V = malformed([multiplicity(mint, 1, atom(coin, [role(1)]))])" "$out"
check "a constraint on an agent variable is refused" \
      "V = malformed([constraint_not_numeric(mint, pvar(u))])" "$out"
check "an atom added with a multiplicity and deleted at one role is refused" \
      "V = malformed([multiplicity(churn, 1, atom(coin, [role(1)]))])" "$(printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^V = ' | sed -n 5p)"
check "a head listing a number and a value variable twice, and leaving out two, is refused" \
      "V = malformed([head_not_variable(mint, num(5)), head_repeated(mint, num(k)), not_in_head(mint, num(d)), not_in_head(mint, num(t))])" "$out"
check "and it is not compiled, the faults named" \
      "lists in its head an entry that is not a variable;" "$out"

# Cleared atoms (GSC 327e035; Udi, 2026-10-30, to GSC #9, on EC6): an atom
# marked - with the wildcard among its arguments, or in place of the
# speech-act variable of a name term among them, deletes every atom of the
# agent's state that it matches and requires none (Definition Speech-act
# schema, Binding, Compilation's K_p).  GSN's unfriend clears listed(Bob, *)
# and member(<Bob>.*) at Alice and the converse at Bob, as Section 3.3's
# table writes it (GSN.glp: any, and ext_any(N) for <N>.*).
unfriend_notation=$(cat <<'EOF'
unfriend: not friend(Alice, Bob), not listed(Alice, Bob, _), not member(Alice, <Bob>._), not friend(Bob, Alice), not listed(Bob, Alice, _), not member(Bob, <Alice>._) <-
    identity(Alice), friend(Alice, Bob), identity(Bob), friend(Bob, Alice) guarded by Alice
EOF
)
check_eq "GSN's unfriend prints its cleared atoms negated in its head, the wildcard _, as Definition Name term, role writes it" \
         "$unfriend_notation" "$(notation "$GSNT" | one_schema unfriend)"
# Compiled (def:compile): c'_p := ((c_p \ -(i)) \ K_p) u +(i), K_p holding
# every atom of c_p that matches a cleared atom; the
# cleared atoms require nothing, so the proviso holds friend of the other
# alone.  unfriend has a name term, <Bob>.*, so it is printed in the general
# form, a line per agent.
read -r -d '' unfriend_tex <<'EOF'
\begin{align*}
&c'_{\Alice} := (c_{\Alice} \setminus \{\mathit{\detokenize{friend}}(\Bob)\}) \setminus K_{\Alice},\\
&\text{where } K_{\Alice} \text{ holds every atom of } c_{\Alice} \text{ that matches } \mathit{\detokenize{listed}}(\Bob,\ast) \text{ or } \mathit{\detokenize{member}}(\langle\Bob\rangle\cdot\ast),\\
&c'_{\Bob} := (c_{\Bob} \setminus \{\mathit{\detokenize{friend}}(\Alice)\}) \setminus K_{\Bob},\\
&\text{where } K_{\Bob} \text{ holds every atom of } c_{\Bob} \text{ that matches } \mathit{\detokenize{listed}}(\Alice,\ast) \text{ or } \mathit{\detokenize{member}}(\langle\Alice\rangle\cdot\ast),\\
&\text{provided } \mathit{\detokenize{identity}},\mathit{\detokenize{friend}}(\Bob) \in c_{\Alice} \text{ and } \mathit{\detokenize{identity}},\mathit{\detokenize{friend}}(\Alice) \in c_{\Bob},\\
&\text{guarded by } \{\Alice\}
\end{align*}
EOF
check_eq "GSN's unfriend compiles with K_p, the atoms its cleared atoms match (def:compile)" \
         "$(printf '%s' "$unfriend_tex" | squash)" "$(compiled_in gsn "$GSNT" unfriend)"
# A cleared atom requires none, so it puts no edge in the role graph
# (def:volition): shun's Alice clears listed(Bob, *) and its Bob
# member(<Alice>.*), each naming the other role, and Bob does not guard, so
# volition fails at shun (cl_no_edge); with Alice deleting listed(Bob, n),
# which she then requires, the roles are joined (cl_edge).
out=$(run "check_variant(cl_no_edge, $GSNV, V)." "check_variant(cl_edge, $GSNV, V).")
check "a cleared atom naming the other role puts no edge in the role graph: volition fails" \
      "V = not_grassroots([volition(shun, 1, 2)])" "$out"
check "the same atom deleted, and so required, joins the roles: syntactically grassroots" \
      "V = syntactically_grassroots" "$out"
# A cleared atom is no change a role makes: +(i) u -(i) is nonempty at some
# role, -(i) the atoms marked - with no wildcard (def:schema).
out=$(run "check_variant(cl_inert, $GSNV, V).")
check "a schema whose roles only clear changes nothing, and is refused" \
      "V = malformed([no_role_changes(purge)])" "$out"
# An atom added that a cleared atom of its role matches is admitted, the
# denotation's proviso deciding it at a transaction (GSC f5b3f06).
out=$(run "check_variant(cl_added, $GSNV, V)." "compile_variant(cl_added, $GSNV).")
check "an atom added that a cleared atom of its role matches is admitted" \
      "V = syntactically_grassroots" "$out"
check_not "and it is not refused on compiling" "is malformed" "$(printf '%s' "$out" | tr '\n' ' ')"
# The wildcard may stand anywhere (def:schema, GSC f5b3f06): a variable of its
# own in an unnegated atom.  seen(_), added, is such a variable in an atom
# added, which def:grounded cannot trace.
out=$(run "check_variant(cl_wild, $GSNV, V).")
check "the wildcard outside a negated atom of the head is read, and an atom added with one has no traceable provenance" \
      "V = not_grassroots([untraceable([seen])])" "$out"
# A multiplicity is refused, a local state being a set, on every atom.
out=$(run "check_variant(cl_mult, $GSNV, V)." "compile_variant(cl_mult, $GSNV).")
check "a multiplicity on an atom with the wildcard is refused, on the cleared atoms and on an atom added, each named" \
      "V = malformed([multiplicity(drop, 1, atom(seen, [any])), multiplicity(drop, 1, atom(listed, [role(1), any])), multiplicity(drop, 1, atom(member, [nterm(ext_any(own(1)))]))])" "$out"
check "and it is not compiled, the fault named" \
      "drop at role 1 carries a multiplicity, and a local state is a set;" "$(printf '%s' "$out" | tr '\n' ' ')"
# Clause 1 of def:unobstructed: the schema of arity one adding an atom the
# introductory act requires "requires and clears nothing".  GKK's establish
# clearing note(*) besides supplies no identity, so acquaint is obstructed.
out=$(run "check_variant(gkk_establish_clears, $GKKV, V)." "intro_acts_variant(gkk_establish_clears, $GKKV, A).")
check "a schema of arity one that clears supplies nothing under clause 1: acquaint obstructed at both roles" \
      "V = not_grassroots([obstructed(acquaint, 1, atom(identity, []), unobtainable), obstructed(acquaint, 2, atom(identity, []), unobtainable)])" "$out"
check "and acquaint is GKK's one introductory act, obstructed" \
      "A = [intro_act(acquaint, obstructed([obstructed(acquaint, 1, atom(identity, []), unobtainable), obstructed(acquaint, 2, atom(identity, []), unobtainable)]))]" "$out"

# Signing conditions (def:numbers, GSC 10fcc92): a constraint may hold
# signed(u, y) and unsigned(u, y), u an agent role or agent variable and y a
# speech-act variable of the schema, and no condition of
# def:syntactically-grassroots reads them (the appendix "Values in
# Speech-Act Schemas", after def:binding-numbers).  So each fixture with them
# has the verdict of the same fixture without them: deliver certified,
# deliver failing volition, and nm_blocked's advance with unsigned(a, x)
# beside its linear t1 = t + 1, obstructing meet as before.
out=$(run "check_named(sig_plain, V)." "check_named(sig_conds, V)." \
          "check_named(sig_novol, V)." "check_named(sig_novol_conds, V)." \
          "check_named(nm_blocked, V)." "check_named(sig_blocked, V).")
sgv() { printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^V = ' | sed -n "$1p"; }
check_eq "deliver with no constraint: syntactically grassroots" \
         "V = syntactically_grassroots" "$(sgv 1)"
check_eq "deliver with the constraint unsigned(Bob, x), signed(Alice, x): accepted, and the same verdict" \
         "$(sgv 1)" "$(sgv 2)"
check_eq "deliver with no role requiring an atom naming the other: volition fails" \
         "V = not_grassroots([volition(deliver, 1, 2)])" "$(sgv 3)"
check_eq "the same with the constraint signed(Alice, x): the same verdict" \
         "$(sgv 3)" "$(sgv 4)"
check_eq "nm_blocked: meet obstructed by advance" \
         "V = not_grassroots([obstructed(meet, 1, atom(date, [num(0)]), blocked_by(advance, 1, atom(date, [num(t1)])))])" "$(sgv 5)"
check_eq "advance with unsigned(a, x) beside t1 = t + 1: the same verdict, the linear part decided as before" \
         "$(sgv 5)" "$(sgv 6)"
SIGC=$(run "contract_named(sig_conds, C)." | sed -e 's/^\(GLP> \)*//' | grep -E '^C = ' | head -1 | sed -e 's/^C = //')
sig_notation=$(cat <<'EOF'
deliver: sent(Alice, x, Bob), item(Bob, x, Alice) <-
    identity(Alice), knows(Alice, Bob), identity(Bob), knows(Bob, Alice), unsigned(Bob, x), signed(Alice, x) guarded by Alice
EOF
)
check_eq "deliver prints its signing conditions after its body, as def:numbers writes them" \
         "$sig_notation" "$(notation "$SIGC" | one_schema deliver)"
sig_display='\begin{align*}&c'"'"'_{\Alice}:=c_{\Alice}\cup\{\mathit{\detokenize{sent}}(x,\Bob)\},\qquadc'"'"'_{\Bob}:=c_{\Bob}\cup\{\mathit{\detokenize{item}}(x,\Alice)\},\\&\text{provided}\mathit{\detokenize{identity}},\mathit{\detokenize{knows}}(\Bob)\inc_{\Alice}\text{and}\mathit{\detokenize{identity}},\mathit{\detokenize{knows}}(\Alice)\inc_{\Bob},\\&\text{provided}\mathrm{unsigned}(\Bob,x)\land\mathrm{signed}(\Alice,x),\\&\text{guardedby}\{\Alice\}\end{align*}'
check_eq "deliver compiles its signing conditions into its proviso (def:compile)" \
         "$sig_display" "$(compiled sig_conds deliver)"
# A signing condition not formed as def:numbers says is refused: u that is
# no agent role or agent variable (a speech-act variable, a role the schema
# does not have, a value, a listed role), y that is no speech-act variable
# (an agent variable, a role), and a variable the head does not list.
out=$(run "check_named(sig_malformed, V)." "compile_named(sig_malformed).")
check "signing conditions on what is not an agent role or agent variable, and not a speech-act variable, are refused, each named" \
      "V = malformed([not_in_head(deliver, pvar(z)), not_in_head(deliver, svar(w)), signing_not_agent(deliver, svar(x)), signing_not_agent(deliver, role(3)), signing_not_speech_act(deliver, pvar(c)), signing_not_agent(deliver, num(k)), signing_not_speech_act(deliver, role(2)), signing_not_agent(close, role(2))])" "$out"
check_not "a signing condition is not read as a constraint on values" \
          "constraint_not_numeric" "$out"
check "and it is not compiled, the faults named" \
      "carries a signing condition whose signer is not an agent role or an agent variable;" "$(printf '%s' "$out" | tr '\n' ' ')"
check "and the speech-act fault named" \
      "carries a signing condition on what is not a speech-act variable;" "$(printf '%s' "$out" | tr '\n' ' ')"

# --- the clause syntax (GSC 859a007, Sections 3.1 and 3.2) -----------------
# A schema written sas(Name, Names, Vars, Head, Body, Constraint, Guards), the
# clause tau: H <- B, gamma guarded by G (Definition Speech-act schema,
# Definition Schema with values; self.glp, sas_schema; README, "Writing a
# contract"), is read into the checker's form.  GKK, GSG and GSN are so
# written by their owner (GLP 88770a89), and every check above reads them
# from their files.
# What the clause syntax requires and its reading cannot carry is refused
# before the checker reads the contract (self.glp, sas_faults; README,
# "Writing a contract"): an atom whose holder is no name; a constant that is
# no name and not in Vars; an atom deleted and not required (def:schema,
# -(i) a subset of =(i)), a copy for each copy; a listed role under two
# anchors, or holding a literal outside its quantifier (def:role); a guard no
# agent variable of the schema (def:schema).  A bound variable holding an atom
# need not be among the names.
SAS_EST="sas(establish, ['Alice'], [], [atom(identity, ['Alice'])], [not(atom(identity, ['Alice']))], true, ['Alice'])"
SAS_CREATE="sas(create, ['Alice'], [n], [atom(listed, ['Alice', 'Alice', n]), atom(member, ['Alice', ext(own('Alice'), n)])], [atom(identity, ['Alice'])], true, ['Alice'])"   # adds listed and member, which close requires (GSC, Section 3.2, "A contract is required to supply what its acts require")
sas_close() { # sas_close <names> <head conjunct cond> <body conjunct cond> <body conjunct lits> <more body>
  printf "[%s, $SAS_CREATE, sas(close, %s, [n], [atom(closed, ['Alice', n]), forall('Bob', %s, [not(atom(member, ['Bob', ext(own('Alice'), n)]))])], [atom(identity, ['Alice'])%s, forall('Bob', %s, [%s])], true, ['Alice'])]" \
    "$SAS_EST" "$1" "$2" "$5" "$3" "$4"
}
LC="atom(listed, ['Alice', 'Bob', n])"
MB="atom(member, ['Bob', ext(own('Alice'), n)])"
out=$(run "check([sas(establish, ['Alice'], [], [atom(identity, ['Alice'])], [not(atom(identity, ['Zed']))], true, ['Alice'])], V)." \
          "check([sas(introduce, ['Alice', 'Bob', 'Carol'], [], [atom(knows, ['Bob', 'Carol'])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Carol']), atom(identity, ['Bob'])], true, ['Alice', 'Bob'])], V)." \
          "check([sas(unfriend, ['Alice', 'Bob'], [], [not(atom(friend, ['Alice', 'Bob']))], [atom(identity, ['Alice']), atom(identity, ['Bob'])], true, ['Alice'])], V)." \
          "check([sas(spend, ['Alice'], [], [not(times(num(2), atom(coin, ['Alice', 'Alice'])))], [atom(identity, ['Alice']), atom(coin, ['Alice', 'Alice'])], true, ['Alice'])], V)." \
          "check([sas(spend, ['Alice'], [], [not(times(num(2), atom(coin, ['Alice', 'Alice'])))], [atom(identity, ['Alice']), times(num(3), atom(coin, ['Alice', 'Alice']))], true, ['Alice'])], V)." \
          "check($(sas_close "['Alice', 'Bob']" "$LC" "atom(member, ['Alice', 'Bob', n])" "$MB" ""), V)." \
          "check($(sas_close "['Alice', 'Bob']" "$LC" "$LC" "$MB, atom(identity, ['Alice'])" ""), V)." \
          "check($(sas_close "['Alice', 'Bob']" "$LC" "$LC" "$MB" ", atom(identity, ['Bob'])"), V)." \
          "check($(sas_close "['Alice']" "$LC" "$LC" "$MB" ""), V)." \
          "check([sas(establish, ['Alice'], [], [atom(identity, ['Alice'])], [not(atom(identity, ['Alice']))], true, ['Alice', 'Bob'])], V)." \
          "check([$SAS_EST, sas(hoard, ['Alice'], [k], [atom(coin, ['Alice', 'Alice'])], [atom(identity, ['Alice']), not(times(num(k), atom(coin, ['Alice', 'Alice'])))], true, ['Alice'])], V)." \
          "compile_contract(unf, [sas(unfriend, ['Alice', 'Bob'], [], [not(atom(friend, ['Alice', 'Bob']))], [atom(identity, ['Alice']), atom(identity, ['Bob'])], true, ['Alice'])]).")
sv() { printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^V = ' | sed -n "$1p"; }
check_eq "an atom whose holder is no name is refused" \
         "V = malformed([not_holder(establish, identity)])" "$(sv 1)"
check_eq "introduce leaving Carol out of Vars: each atom carrying her is refused" \
         "V = malformed([not_in_vars(introduce, knows), not_in_vars(introduce, knows)])" "$(sv 2)"
check_eq "unfriend deleting friend(Alice, Bob) and not requiring it is refused (-(i) a subset of =(i))" \
         "V = malformed([deleted_not_required(unfriend, 1, atom(friend, [role(2)]))])" "$(sv 3)"
check_eq "two copies deleted and one required: refused" \
         "V = malformed([deleted_not_required(spend, 1, atom(coin, [role(1)]))])" "$(sv 4)"
check_not "two copies deleted and three required: read, the copy left required" \
          "deleted_not_required" "$(sv 5)"
check_eq "close quantifying Bob over two conditions is refused" \
         "V = malformed([quantified_condition(close, 'Bob')])" "$(sv 6)"
check_eq "close with Alice's identity in Bob's conjunct of the body is read, a condition" \
         "V = not_grassroots([no_introductory_act, untraceable([closed])])" "$(sv 7)"
check_eq "close with Bob holding a literal outside his conjunct is refused" \
         "V = malformed([listed_agent_role(close, 'Bob')])" "$(sv 8)"
check_eq "close leaving Bob out of its names is read, the reader inferring a bound variable holding an atom" \
         "$(sv 7)" "$(sv 9)"
check_eq "establish guarded by Bob, no agent variable of it, is refused" \
         "V = malformed([guard_not_role(establish, 'Bob')])" "$(sv 10)"
check_eq "a multiplicity on an atom forbidden is read in the clause syntax, and refused" \
         "V = malformed([multiplicity(hoard, 1, atom(coin, [role(1)]))])" "$(sv 11)"
check "a contract whose reading has faults is not compiled, its faults named" \
      "deletes an atom it does not require;" "$(printf '%s' "$out" | tr '\n' ' ')"
# A required k.A with one copy deleted (Definition Speech-act schema: "It is
# required that -(i) is a subset of =(i)"; a multiplicity a positive whole
# number at every binding, def:binding-numbers): one copy is a sub-multiset
# of k.A, so the reader accepts it, and the compiled form deletes the copy
# deleted and requires k.A (Definition Denotation: "beta(=(i)) is a subset
# of d_p" and "d'_p = (d_p \ beta(-(i))) ..."); spend_one is GKK with mint
# and that spend.  The two fixtures above stay refused: unfriend deletes
# friend(Alice, Bob) and its body does not require it, and spend deletes
# 2.coin and requires one copy, neither a sub-multiset of =(i).
SPEND1="${GKK_SCHEMAS}, sas(mint, ['Alice'], [k], [times(num(k), atom(coin, ['Alice', 'Alice']))], [atom(identity, ['Alice'])], gt(num(k), num(0)), ['Alice']), sas(spend, ['Alice'], [k], [not(atom(coin, ['Alice', 'Alice']))], [atom(identity, ['Alice']), times(num(k), atom(coin, ['Alice', 'Alice']))], true, ['Alice'])]"
out=$(run "check($SPEND1, V)." "as_read($SPEND1, R).")
check "a required k.coin with one copy deleted is read, and refused, a local state being a set" \
      "V = malformed([multiplicity(mint, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)]))])" "$out"
check "spend as read: coin deleted, the copies of k.coin beyond it kept" \
      "schema(spend, ['Alice'], [num(k)], [rs(guarded, [], [atom(coin, [role(1)])], [atom(identity, []), rest(num(k), num(1), atom(coin, [role(1)]))], [])])" "$out"
check "spend is not compiled, its multiplicity named" \
      "spend at role 1 carries a multiplicity, and a local state is a set;" "$(run "compile_schema_in(spend_one, $SPEND1, spend)." | tr '\n' ' ')"
spend_clause=$(cat <<'EOF2'
spend: not coin(Alice, Alice) <-
    identity(Alice), k.coin(Alice, Alice) guarded by Alice
EOF2
)
check_eq "spend prints as its clause, k.coin required" \
         "$spend_clause" "$(notation "$SPEND1" | one_schema spend)"
# A required k.A with j copies deleted, j a number or a variable
# (def:numbers: "where an atom is required with multiplicity kappa and
# deleted with multiplicity kappa', the schema's constraint ensures kappa' <=
# kappa, so that -(i) is a subset of =(i) at every binding"): the reader
# accepts it where no values satisfy the constraint with j > k, each
# multiplicity a positive whole number (def:binding-numbers), and refuses it
# as deleted_not_required otherwise.  Each fixture is spend_one with spend
# so changed, with the constraint and without it.
spend_j() { # spend_j <vars> <deleted multiplicity> <required multiplicity> <constraint>
  printf "%s, sas(mint, ['Alice'], [k], [times(num(k), atom(coin, ['Alice', 'Alice']))], [atom(identity, ['Alice'])], gt(num(k), num(0)), ['Alice']), sas(spend, ['Alice'], %s, [not(times(%s, atom(coin, ['Alice', 'Alice'])))], [atom(identity, ['Alice']), times(%s, atom(coin, ['Alice', 'Alice']))], %s, ['Alice'])]" \
    "$GKK_SCHEMAS" "$1" "$2" "$3" "$4"
}
SPEND2C=$(spend_j "[k]" "num(2)" "num(k)" "ge(num(k), num(2))")
SPEND2N=$(spend_j "[k]" "num(2)" "num(k)" "true")
SPENDJC=$(spend_j "[j, k]" "num(j)" "num(k)" "le(num(j), num(k))")
SPENDJN=$(spend_j "[j, k]" "num(j)" "num(k)" "true")
SPENDJ3C=$(spend_j "[j]" "num(j)" "num(3)" "le(num(j), num(3))")
SPENDJ3N=$(spend_j "[j]" "num(j)" "num(3)" "true")
SPENDJM=$(spend_j "[j, k, m]" "num(j)" "num(k)" "and(le(num(j), num(m)), le(num(m), num(k)))")
SPEND5K=$(spend_j "[k]" "num(5)" "num(k)" "ge(num(k), num(4))")
out=$(run "check($SPEND2C, V)." "check($SPEND2N, V)." "check($SPENDJC, V)." "check($SPENDJN, V)." "check($SPENDJ3C, V)." "check($SPENDJ3N, V)." \
          "as_read($SPEND2C, R)." "as_read($SPENDJC, R)." "as_read($SPENDJ3C, R)." \
          "check($SPENDJM, V)." "check($SPEND5K, V).")
check_eq "k.coin required, 2.coin deleted, k >= 2: read, and refused, a local state being a set" \
         "V = malformed([multiplicity(mint, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)]))])" "$(sv 1)"
check_eq "k.coin required, 2.coin deleted, no constraint: refused" \
         "V = malformed([deleted_not_required(spend, 1, atom(coin, [role(1)]))])" "$(sv 2)"
check_eq "k.coin required, j.coin deleted, j <= k: read, and refused, a local state being a set" \
         "V = malformed([multiplicity(mint, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)]))])" "$(sv 3)"
check_eq "k.coin required, j.coin deleted, no constraint: refused" \
         "V = malformed([deleted_not_required(spend, 1, atom(coin, [role(1)]))])" "$(sv 4)"
check_eq "3.coin required, j.coin deleted, j <= 3: read, and refused, a local state being a set" \
         "V = malformed([multiplicity(mint, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)]))])" "$(sv 5)"
check_eq "3.coin required, j.coin deleted, no constraint: refused" \
         "V = malformed([deleted_not_required(spend, 1, atom(coin, [role(1)]))])" "$(sv 6)"
check_eq "k.coin required, j.coin deleted, j <= m and m <= k over a value m: read, and refused, a local state being a set" \
         "V = malformed([multiplicity(mint, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)]))])" "$(sv 7)"
check_eq "k.coin required, 5.coin deleted, k >= 4: refused, k being 4 at a binding" \
         "V = malformed([deleted_not_required(spend, 1, atom(coin, [role(1)]))])" "$(sv 8)"
check "spend as read, 2.coin deleted: the copies of k.coin beyond the two kept" \
      "rs(guarded, [], [times(num(2), atom(coin, [role(1)]))], [atom(identity, []), rest(num(k), num(2), atom(coin, [role(1)]))], [])" "$out"
check "spend as read, j.coin deleted: the copies of k.coin beyond the j kept" \
      "rs(guarded, [], [times(num(j), atom(coin, [role(1)]))], [atom(identity, []), rest(num(k), num(j), atom(coin, [role(1)]))], [])" "$out"
check "spend as read, j.coin deleted of 3.coin: the copies beyond the j kept" \
      "rs(guarded, [], [times(num(j), atom(coin, [role(1)]))], [atom(identity, []), rest(num(3), num(j), atom(coin, [role(1)]))], [])" "$out"
check "spend deleting j copies of coin and requiring k.coin is not compiled, its multiplicities named" \
      "spend at role 1 carries a multiplicity, and a local state is a set;" "$(run "compile_schema_in(spend_j, $SPENDJC, spend)." | tr '\n' ' ')"
spendj_clause=$(cat <<'EOF2'
spend: not j.coin(Alice, Alice) <-
    identity(Alice), k.coin(Alice, Alice), j <= k guarded by Alice
EOF2
)
check_eq "spend prints as its clause, j.coin deleted and k.coin required" \
         "$spendj_clause" "$(notation "$SPENDJC" | one_schema spend)"
# The constraint follows the body, as def:numbers writes it.
mint_clause=$(cat <<'EOF'
mint: k.coin(Alice, Alice) <-
    identity(Alice), k > 0 guarded by Alice
EOF
)
check_eq "a schema with values in the clause syntax prints its multiplicity and its constraint" \
         "$mint_clause" "$(notation "[sas(mint, ['Alice'], [k], [times(num(k), atom(coin, ['Alice', 'Alice']))], [atom(identity, ['Alice'])], gt(num(k), num(0)), ['Alice'])]" | one_schema mint)"

# --- Safe bodies, listed roles and the rest (GSC c8c5ead, bf0d1df) ----------
# Each fixture is GKK with the schema named.  The term is settled in the
# README, "Writing a contract".
gkk_with() { printf '%s, %s]' "$GKK_SCHEMAS" "$1"; }
CLS="sas(start, ['Alice'], [n], [atom(leads, ['Alice', n])], [atom(identity, ['Alice'])], true, ['Alice'])"
ADD1="sas(invite, ['Alice', 'Bob'], [n], [atom(listed, ['Alice', 'Bob', n]), atom(member, ['Bob', n])], [atom(leads, ['Alice', n]), atom(knows, ['Alice', 'Bob'])], true, ['Alice', 'Bob'])"
# def:schema: a head of literals and quantified conjuncts; the literals an
# agent role holds in a conjunct of the head are conditional, and def:grounded
# reads the anchor of the conjunct as required.
COND_OK=$(gkk_with "$CLS, $ADD1, sas(note, ['Alice', 'Bob'], [n], [atom(busy, ['Alice']), forall(['Bob'], atom(listed, ['Alice', 'Bob', n]), true, [atom(noted, ['Alice', 'Bob', n])])], [atom(leads, ['Alice', n])], true, ['Alice'])")
COND_BAD=$(gkk_with "$CLS, $ADD1, sas(note, ['Alice', 'Bob', 'Carol'], ['Carol', n], [atom(busy, ['Alice']), forall(['Bob'], atom(listed, ['Alice', 'Bob', n]), true, [atom(noted, ['Alice', 'Carol', n])])], [atom(leads, ['Alice', n])], true, ['Alice'])")
# A conditional atom is added at a binding: clause 2 of def:unobstructed.
COND_BLK=$(gkk_with "$CLS, $ADD1, sas(gate, ['Alice', 'Bob'], [], [atom(met, ['Alice', 'Bob']), atom(met, ['Bob', 'Alice'])], [atom(identity, ['Alice']), not(atom(open, ['Alice'])), atom(identity, ['Bob']), not(atom(open, ['Bob']))], true, ['Alice', 'Bob']), sas(ajar, ['Alice', 'Bob'], [n], [atom(busy, ['Alice']), forall(['Bob'], atom(listed, ['Alice', 'Bob', n]), true, [atom(open, ['Alice'])])], [atom(leads, ['Alice', n])], true, ['Alice'])")
# A safe formula of the body gives no edge: Bob, held only in a condition of
# Alice's, is an agent role with no edge from it.
BODY_FORM=$(gkk_with "$CLS, $ADD1, sas(greet, ['Alice', 'Bob'], [n], [atom(greeted, ['Bob'])], [atom(identity, ['Alice']), exists(['Carol'], atom(listed, ['Alice', 'Carol', n]), true), or(atom(leads, ['Alice', n]), atom(knows, ['Alice', 'Bob'])), atom(identity, ['Bob'])], true, ['Alice'])")
# A listed role bound in a safe formula, every member a reading role.
LIST_EX=$(gkk_with "$CLS, $ADD1, sas(check, ['Alice', 'Bob'], [n], [atom(checked, ['Alice', n])], [atom(leads, ['Alice', n]), exists(['Bob'], atom(listed, ['Alice', 'Bob', n]), atom(member, ['Bob', n]))], true, ['Alice'])")
# A listed role in the guard, and a guard holding no atom, an agent role.
LIST_G=$(gkk_with "$CLS, $ADD1, sas(vote, ['Alice', 'Bob'], [n], [atom(voted, ['Alice', n]), forall(['Bob'], atom(listed, ['Alice', 'Bob', n]), true, [atom(saw, ['Bob', n])])], [atom(leads, ['Alice', n])], true, ['Alice', 'Bob'])")
GUARD_BARE=$(gkk_with "sas(watch, ['Alice', 'Bob'], [], [atom(watched, ['Alice'])], [atom(identity, ['Alice'])], true, ['Alice', 'Bob'])")
# Constraints on agents and in a quantifier; the wildcard in a required atom;
# fewer than k copies; cardinality.
CONS_AG=$(gkk_with "$CLS, $ADD1, sas(pick, ['Alice', 'Bob', 'Carol'], ['Bob', n], [atom(picked, ['Alice', 'Bob'])], [atom(leads, ['Alice', n]), atom(listed, ['Alice', 'Alice', n]), atom(knows, ['Alice', 'Bob']), forall(['Carol'], atom(listed, ['Alice', 'Carol', n]), ne('Carol', 'Bob'), atom(member, ['Carol', n]))], ne('Alice', 'Bob'), ['Alice'])")
WILD_REQ=$(gkk_with "$CLS, sas(any_lead, ['Alice'], [], [atom(leader, ['Alice'])], [atom(leads, ['Alice', '_'])], true, ['Alice'])")
FEWER=$(gkk_with "$CLS, sas(cap, ['Alice'], [n, k], [atom(leads, ['Alice', n])], [atom(identity, ['Alice']), not(times(num(k), atom(leads, ['Alice', n])))], true, ['Alice'])")
CARD=$(gkk_with "$CLS, $ADD1, sas(room, ['Alice'], [n, d], [atom(has_room, ['Alice', n])], [atom(leads, ['Alice', n])], lt(cardinality(['Bob'], atom(listed, ['Alice', 'Bob', n]), true), num(d)), ['Alice'])")
# The introductory act and clause 1's schemas have literals for body and head.
INTRO_F="[sas(establish, ['Alice'], [], [atom(identity, ['Alice'])], [not(atom(identity, ['Alice']))], true, ['Alice']), sas(acquaint, ['Alice', 'Bob'], [], [atom(knows, ['Alice', 'Bob']), atom(knows, ['Bob', 'Alice'])], [atom(identity, ['Alice']), or(atom(identity, ['Bob']), atom(identity, ['Alice']))], true, ['Alice', 'Bob'])]"
# The faults.
F_ANCHOR=$(gkk_with "sas(bad, ['Alice', 'Bob'], [], [atom(x, ['Alice'])], [atom(identity, ['Alice']), exists(['Bob'], atom(knows, ['Alice', 'Alice']), true)], true, ['Alice'])")
F_TWO=$(gkk_with "sas(bad, ['Alice', 'Bob'], [], [atom(x, ['Alice'])], [forall(['Bob'], atom(knows, ['Alice', 'Bob']), true, [atom(identity, ['Bob'])]), forall(['Bob'], atom(friend, ['Alice', 'Bob']), true, [atom(identity, ['Bob'])])], true, ['Alice'])")
F_HOLD=$(gkk_with "sas(bad, ['Alice', 'Bob', 'Carol'], [], [atom(x, ['Alice'])], [atom(identity, ['Alice']), exists(['Bob'], atom(knows, ['Alice', 'Bob']), exists(['Carol'], atom(knows, ['Bob', 'Carol']), atom(identity, ['Carol'])))], true, ['Alice'])")
F_HEAD=$(gkk_with "sas(bad, ['Alice'], [], [or(atom(x, ['Alice']), atom(y, ['Alice']))], [atom(identity, ['Alice'])], true, ['Alice'])")
out=$(run "check($COND_OK, V)." "check($COND_BAD, V)." "check($COND_BLK, V)." "check($BODY_FORM, V)." "check($LIST_EX, V)." \
          "check($LIST_G, V)." "check($GUARD_BARE, V)." "check($CONS_AG, V)." "check($WILD_REQ, V)." "check($FEWER, V)." \
          "check($CARD, V)." "check($INTRO_F, V)." "check($F_ANCHOR, V)." "check($F_TWO, V)." "check($F_HOLD, V)." "check($F_HEAD, V).")
sf() { printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^V = ' | sed -n "$1p"; }
check_eq "a conditional atom naming the anchor's bound variable: traced by the anchor, read as required" \
         "V = syntactically_grassroots" "$(sf 1)"
check_eq "a conditional atom naming an agent variable the anchor does not: untraceable" \
         "V = not_grassroots([untraceable([noted])])" "$(sf 2)"
check_eq "a conditional atom an introductory act forbids blocks it, clause 2 reading what a role adds at an instance" \
         "V = syntactically_grassroots" "$(sf 3)"
check_eq "a safe formula of the body gives no edge: Bob, no guard, adds and is joined to nothing" \
         "V = not_grassroots([volition(greet, 1, 2)])" "$(sf 4)"
check_eq "a variable bound in a safe formula and holding an atom is a listed reading role, its base the guarding role (def:volition, GSC 5e014fd)" \
         "V = syntactically_grassroots" "$(sf 5)"
check_eq "a listed role in the guard, in the component of its agent role" \
         "V = syntactically_grassroots" "$(sf 6)"
check_eq "a guard holding no atom is an agent role, and guards a component of its own" \
         "V = syntactically_grassroots" "$(sf 7)"
check_eq "ne on agent variables and on a bound variable, in a constraint and in a quantifier" \
         "V = syntactically_grassroots" "$(sf 8)"
check_eq "the wildcard in a required atom is a variable of its own" \
         "V = syntactically_grassroots" "$(sf 9)"
check_eq "a multiplicity negated in the body, fewer than k copies: refused, a local state being a set" \
         "V = malformed([multiplicity(cap, 1, atom(leads, [svar(n)]))])" "$(sf 10)"
check_eq "a cardinality in a constraint" \
         "V = syntactically_grassroots" "$(sf 11)"
check_eq "a schema with a safe formula in its body is no introductory act" \
         "V = not_grassroots([no_introductory_act])" "$(sf 12)"
check_eq "a bound variable absent from its anchor is refused" \
         "V = malformed([quantified_condition(bad, 'Bob')])" "$(sf 13)"
check_eq "a listed role under two anchors is refused" \
         "V = malformed([quantified_condition(bad, 'Bob')])" "$(sf 14)"
check_eq "a listed role whose anchor no agent role holds is refused" \
         "V = malformed([condition_holder(bad, knows)])" "$(sf 15)"
check_eq "a head with a formula that is no literal and no quantified conjunct is refused" \
         "V = malformed([head_formula(bad)])" "$(sf 16)"
out=$(run "as_read($LIST_G, R)." "as_read($COND_OK, R).")
check "a listed role in the guard reads guarded, its literals among its role" \
      "crs(listed(1, listed, [svar(n)]), guarded, [atom(saw, [svar(n)])], [], [], [])" "$out"
check "a conditional literal reads into a conjunct, at the agent role holding it" \
      "[hm(1, atom(noted, [pvar('Bob'), svar(n)]))]" "$out"
# The names as_read gives a listed role: the variable its quantifier binds
# (GSC 7324ec7, Section 2), of a listed role bound with no condition, Bob of
# vote, and of one bound with a condition, Dave of vote2, its base Alice and
# the agent role Carol beside it.
LIST_Q=$(gkk_with "$CLS, $ADD1, sas(vote2, ['Alice', 'Carol', 'Dave'], [n], [atom(voted, ['Alice', n]), forall(['Dave'], atom(listed, ['Alice', 'Dave', n]), ne('Dave', 'Carol'), [atom(saw, ['Dave', n])])], [atom(leads, ['Alice', n]), atom(listed, ['Alice', 'Carol', n]), atom(identity, ['Carol'])], true, ['Alice', 'Dave'])")
out=$(run "as_read($LIST_G, R)." "as_read($LIST_Q, R).")
check "vote's listed role is named Bob, the variable its quantifier binds" "schema(vote, ['Alice', 'Bob']" "$out"
check "vote2's listed role, bound with a condition, is named Dave, the variable its quantifier binds" "schema(vote2, ['Alice', 'Carol', 'Dave']" "$out"
check_not "and not Alice, its base" "schema(vote2, ['Alice', 'Carol', 'Alice']" "$out"
# def:numbers: "deleted with multiplicities kappa_1, ..., kappa_n, the
# schema's constraint implies kappa_1 + ... + kappa_n <= kappa ... the checker
# decides the implication where the constraint is linear over whole numbers,
# and refuses the schema otherwise".
spend_two() { # spend_two <vars> <deleted> <deleted> <required> <constraint>
  printf "%s, sas(mint, ['Alice'], [k], [times(num(k), atom(coin, ['Alice', 'Alice']))], [atom(identity, ['Alice'])], true, ['Alice']), sas(spend, ['Alice'], %s, [not(times(%s, atom(coin, ['Alice', 'Alice']))), not(times(%s, atom(coin, ['Alice', 'Alice'])))], [atom(identity, ['Alice']), %s], %s, ['Alice'])]" \
    "$GKK_SCHEMAS" "$1" "$2" "$3" "$4" "$5"
}
KREQ="times(num(k), atom(coin, ['Alice', 'Alice']))"
TWO_OK=$(spend_two "[i, j, k]" "num(i)" "num(j)" "$KREQ" "le(plus(num(i), num(j)), num(k))")
TWO_NO=$(spend_two "[i, j, k]" "num(i)" "num(j)" "$KREQ" "and(le(num(i), num(k)), le(num(j), num(k)))")
TWO_OR=$(spend_two "[i, j, k]" "num(i)" "num(j)" "$KREQ" "or(le(plus(num(i), num(j)), num(k)), le(plus(num(i), num(j)), minus(num(k), num(1))))")
TWO_NL=$(spend_two "[i, j, k]" "num(i)" "num(j)" "$KREQ" "and(le(plus(num(i), num(j)), num(k)), le(mul(num(i), num(j)), num(k)))")
TWO_REQ=$(spend_two "[]" "num(1)" "num(2)" "atom(coin, ['Alice', 'Alice']), times(num(2), atom(coin, ['Alice', 'Alice']))" "true")
out=$(run "check($TWO_OK, V)." "check($TWO_NO, V)." "check($TWO_OR, V)." "check($TWO_NL, V)." "check($TWO_REQ, V)." "as_read($TWO_OK, R).")
check_eq "i.coin and j.coin deleted, k.coin required, i + j <= k: read, and refused, a local state being a set" \
         "V = malformed([multiplicity(mint, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)]))])" "$(sf 1)"
check_eq "each at most k and not their sum: refused" \
         "V = malformed([deleted_not_required(spend, 1, atom(coin, [role(1)]))])" "$(sf 2)"
check_eq "a linear constraint with a disjunction implying it: read, and refused" \
         "V = malformed([multiplicity(mint, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)]))])" "$(sf 3)"
check_eq "a constraint that is not linear: refused, though a conjunct implies it, each deletion named" \
         "V = malformed([deleted_not_required(spend, 1, atom(coin, [role(1)])), deleted_not_required(spend, 1, atom(coin, [role(1)]))])" "$(sf 4)"
check_eq "1.coin and 2.coin deleted, coin and 2.coin required: read, and refused" \
         "V = malformed([multiplicity(mint, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)]))])" "$(sf 5)"
check "the copies beyond the two deletions kept" \
      "rest(num(k), plus(num(i), num(j)), atom(coin, [role(1)]))" "$out"
n_form=$(cat <<'EOF'
vote: voted(Alice, n), forall Bob (listed(Alice, Bob, n) -> saw(Bob, n)) <-
    leads(Alice, n) guarded by Alice, Bob
EOF
)
check_eq "the notation prints a quantified conjunct of a schema written qschema, and a listed role in the guard" \
         "$n_form" "$(notation "$LIST_G" | one_schema vote)"
n_card=$(cat <<'EOF'
room: has_room(Alice, n) <-
    leads(Alice, n), cardinality(Bob, listed(Alice, Bob, n)) < d guarded by Alice
EOF
)
check_eq "the notation prints a cardinality" \
         "$n_card" "$(notation "$CARD" | one_schema room)"
n_pick=$(cat <<'EOF'
pick: picked(Alice, Bob) <-
    leads(Alice, n), listed(Alice, Alice, n), knows(Alice, Bob), forall Carol (listed(Alice, Carol, n), Carol != Bob -> member(Carol, n)), Alice != Bob guarded by Alice
EOF
)
check_eq "the notation prints a safe formula of the body and a constraint on agents" \
         "$n_pick" "$(notation "$CONS_AG" | one_schema pick)"
# The sum (def:numbers, GSC 0ee69c7): "the sum sum(x, A and phi, u) of a
# numeric term u over the instances of its anchor A at which phi holds,
# binding x as cardinality does", written sum(Xs, A, Phi, U).
ADDV="sas(pledge, ['Alice', 'Bob'], [n, k], [atom(pledged, ['Alice', 'Bob', n, num(k)]), atom(member, ['Bob', n])], [atom(leads, ['Alice', n]), atom(knows, ['Alice', 'Bob'])], true, ['Alice', 'Bob'])"
PLEDGED="atom(pledged, ['Alice', 'Bob', n, num(k)])"
room_with() { # room_with <vars> <constraint>
  gkk_with "$CLS, $ADD1, $ADDV, sas(room, ['Alice'], $1, [atom(has_room, ['Alice', n])], [atom(leads, ['Alice', n])], $2, ['Alice'])"
}
SUM=$(room_with "[n, d]" "lt(sum(['Bob', k], $PLEDGED, true, num(k)), num(d))")
SUM_PHI=$(room_with "[n, d, w]" "le(sum(['Bob', k], $PLEDGED, gt(num(k), num(w)), mul(num(w), num(k))), num(d))")
SUM_TERM=$(room_with "[n, d, w]" "le(sum(['Bob', k], $PLEDGED, true, mul(num(w), num(k))), num(d))")
SUM_NEST=$(room_with "[n, d]" "le(sum(['Bob', k], $PLEDGED, true, plus(num(k), cardinality(['Carol'], atom(listed, ['Alice', 'Carol', n]), true))), num(d))")
SUM_FORM=$(gkk_with "$CLS, $ADD1, $ADDV, sas(room, ['Alice', 'Carol'], [n, d], [atom(has_room, ['Alice', n])], [atom(leads, ['Alice', n]), exists(['Carol'], atom(listed, ['Alice', 'Carol', n]), lt(sum(['Bob', k], $PLEDGED, true, num(k)), num(d)))], true, ['Alice'])")
F_SUMX=$(room_with "[n, d]" "lt(sum(['Bob', 'Carol', k], $PLEDGED, true, num(k)), num(d))")
F_SUMU=$(room_with "[n, d]" "lt(sum(['Bob', k], $PLEDGED, true, zz), num(d))")
SUM_NL=$(spend_two "[i, j, k]" "num(i)" "num(j)" "$KREQ" "and(le(plus(num(i), num(j)), num(k)), le(sum(['Bob'], atom(knows, ['Alice', 'Bob']), true, num(i)), num(k)))")
out=$(run "check($SUM, V)." "check($SUM_PHI, V)." "check($SUM_NEST, V)." "check($SUM_FORM, V)." \
          "check($F_SUMX, V)." "check($F_SUMU, V)." "check($SUM_NL, V)." "as_read($SUM, R)." "as_read($SUM_TERM, R).")
check_eq "a sum in a constraint, binding as a cardinality does" \
         "V = syntactically_grassroots" "$(sf 1)"
check_eq "a sum with phi, its term naming a value variable of the schema" \
         "V = syntactically_grassroots" "$(sf 2)"
check_eq "a cardinality in the term of a sum" \
         "V = syntactically_grassroots" "$(sf 3)"
check_eq "a sum in a constraint of a safe formula" \
         "V = syntactically_grassroots" "$(sf 4)"
check_eq "a variable a sum binds, absent from its anchor, is refused" \
         "V = malformed([quantified_condition(room, 'Carol')])" "$(sf 5)"
check_eq "a term of a sum naming no variable of the schema or of the sum is refused" \
         "V = malformed([not_in_vars(room, constraint)])" "$(sf 6)"
check_eq "a sum is not linear: the deletions it would imply are refused" \
         "V = malformed([deleted_not_required(spend, 1, atom(coin, [role(1)])), deleted_not_required(spend, 1, atom(coin, [role(1)]))])" "$(sf 7)"
check "a sum reads into its bound variables, its anchor's holder, its anchor, phi and its term" \
      "lt(sum([svar('Bob'), svar(k)], role(1), atom(pledged, [svar('Bob'), svar(n), num(k)]), fcons(true), num(k)), num(d))" "$out"
check "a value variable that only the term of a sum names is a variable of the schema" \
      "qschema(room, ['Alice'], [svar(n), num(d), num(w)]" "$out"
n_sum=$(cat <<'EOF'
room: has_room(Alice, n) <-
    leads(Alice, n), sum(Bob, k, pledged(Alice, Bob, n, k), k) < d guarded by Alice
EOF
)
check_eq "the notation prints a sum" \
         "$n_sum" "$(notation "$SUM" | one_schema room)"
n_sum_phi=$(cat <<'EOF'
room: has_room(Alice, n) <-
    leads(Alice, n), sum(Bob, k, pledged(Alice, Bob, n, k), k > w, w*k) <= d guarded by Alice
EOF
)
check_eq "the notation prints a sum with phi" \
         "$n_sum_phi" "$(notation "$SUM_PHI" | one_schema room)"
check "the compiler prints a sum as def:numbers writes it" \
      "\\mathrm{sum}(" "$(compiled_in sum_c "$SUM" room)"
# Multisets (GSC 67a7da0, Section 3.1, def:extent, def:numbers): a cardinality
# and a sum take each instance "as many times as its multiplicity", so k
# copies of an atom count k.  The checker reads no constraint, so the
# multiplicity is the realisation's; what it reads is the form that says so, a
# cardinality or a sum binding no variable, whose one instance is a copy of
# its anchor.
COPIES="atom(listed, ['Alice', b, n])"
CARD_COPIES=$(room_with "[n, d, b]" "lt(cardinality([], $COPIES, true), num(d))")
SUM_COPIES=$(room_with "[n, d, b, w]" "le(sum([], $COPIES, true, num(w)), num(d))")
out=$(run "check($CARD_COPIES, V)." "check($SUM_COPIES, V)." "as_read($CARD_COPIES, R).")
check_eq "a cardinality binding no variable, its anchor's copies its instances" \
         "V = syntactically_grassroots" "$(sf 1)"
check_eq "a sum binding no variable" \
         "V = syntactically_grassroots" "$(sf 2)"
check "a cardinality binding no variable reads with no binders" \
      "lt(cardinality([], role(1), atom(listed, [svar(b), svar(n)]), fcons(true)), num(d))" "$out"
n_copies=$(cat <<'EOF2'
room: has_room(Alice, n) <-
    leads(Alice, n), cardinality(listed(Alice, b, n)) < d guarded by Alice
EOF2
)
check_eq "the notation prints a cardinality binding no variable with no comma" \
         "$n_copies" "$(notation "$CARD_COPIES" | one_schema room)"
n_sum_copies=$(cat <<'EOF2'
room: has_room(Alice, n) <-
    leads(Alice, n), sum(listed(Alice, b, n), w) <= d guarded by Alice
EOF2
)
check_eq "the notation prints a sum binding no variable with no comma" \
         "$n_sum_copies" "$(notation "$SUM_COPIES" | one_schema room)"
check "the compiler prints a cardinality binding no variable with no comma" \
      "\\mathrm{cardinality}(\\mathit{\\detokenize{listed}}" "$(compiled_in card_copies_c "$CARD_COPIES" room)"
# "A numeric term" (def:numbers): an agent is not a value, so a term with an
# agent in it is not numeric, and no more is a speech-act variable's (GSC #12,
# 2026-11-06 17:23 UTC, 1).  The same fault as in any constraint expression.
sum_of() { room_with "[n, d]" "le(sum(['Bob', k], $PLEDGED, true, $1), num(d))"; }
LISTED="atom(listed, ['Alice', 'Bob', n])"
card_where() { room_with "[n, d]" "le(cardinality(['Bob'], $LISTED, $1), num(d))"; }
named_where() { gkk_with "$CLS, $ADD1, sas(room, ['Alice', 'Bob'], [n, d], [atom(has_room, ['Alice', n])], [atom(leads, ['Alice', n])], le(cardinality(['Bob'], $LISTED, $1), num(d)), ['Alice'])"; }
F_U_ROLE=$(sum_of "mul(num(k), 'Alice')")
F_U_BOUND=$(sum_of "'Bob'")
F_U_FN=$(sum_of "fn(price, ['Alice'])")
F_U_NEST=$(sum_of "plus(num(k), sum(['Carol'], atom(listed, ['Alice', 'Carol', n]), true, 'Alice'))")
F_U_SA=$(sum_of "n")
F_U_FORM=$(gkk_with "$CLS, $ADD1, $ADDV, sas(room, ['Alice', 'Carol'], [n, d], [atom(has_room, ['Alice', n])], [atom(leads, ['Alice', n]), exists(['Carol'], atom(listed, ['Alice', 'Carol', n]), lt(sum(['Bob', k], $PLEDGED, true, 'Alice'), num(d)))], true, ['Alice'])")
F_PHI_ROLE=$(card_where "lt(num(d), 'Alice')")
PHI_NE=$(named_where "ne('Bob', 'Alice')")
out=$(run "check($F_U_ROLE, V)." "check($F_U_BOUND, V)." "check($F_U_FN, V)." "check($F_U_NEST, V)." "check($F_U_SA, V)." \
          "check($F_U_FORM, V)." "check($F_PHI_ROLE, V)." "check($PHI_NE, V).")
check_eq "a term of a sum with an agent role in it is no numeric term" \
         "V = malformed([constraint_not_numeric(room, role(1))])" "$(sf 1)"
check_eq "a term of a sum that is its bound agent variable is none" \
         "V = malformed([constraint_not_numeric(room, svar('Bob'))])" "$(sf 2)"
check_eq "nor a function of a type applied to an agent" \
         "V = malformed([constraint_not_numeric(room, role(1))])" "$(sf 3)"
check_eq "nor an agent in the term of a sum in the term of a sum" \
         "V = malformed([constraint_not_numeric(room, role(1))])" "$(sf 4)"
check_eq "nor a speech-act variable" \
         "V = malformed([constraint_not_numeric(room, svar(n))])" "$(sf 5)"
check_eq "nor an agent in the term of a sum in a constraint of a safe formula" \
         "V = malformed([constraint_not_numeric(room, role(1))])" "$(sf 6)"
check_eq "an agent in an order relation of phi is refused as in any constraint" \
         "V = malformed([constraint_not_numeric(room, role(1))])" "$(sf 7)"
check_eq "and an inequality of two agent variables in phi is read" \
         "V = syntactically_grassroots" "$(sf 8)"
# A cardinality's or a sum's anchor and phi are an anchored safe formula as a
# quantifier's are (GSC #12, 2026-11-06 17:23 UTC, 2), in a schema's
# constraint as in a formula's.
F_A_ARG=$(room_with "[n, d]" "le(cardinality(['Bob'], atom(listed, ['Alice', 'Bob', zz]), true), num(d))")
F_S_ARG=$(room_with "[n, d]" "le(sum(['Bob', k], atom(pledged, ['Alice', 'Bob', zz, num(k)]), true, num(k)), num(d))")
F_PHI_ATOM=$(card_where "atom(member, ['Alice', zz])")
F_PHI_CONS=$(card_where "lt(num(d), zz)")
F_PHI_MULT=$(card_where "times(num(0), atom(member, ['Alice', n]))")
F_PHI_WILD=$(card_where "times(num(d), atom(member, ['Alice', '_']))")
F_A_NT=$(room_with "[n, d]" "le(cardinality(['Bob'], atom(listed, ['Alice', 'Bob', ext(own('Alice'), y)]), true), num(d))")
F_A_HOLD=$(room_with "[n, d]" "le(cardinality(['Bob'], atom(knows, [zz, 'Bob']), true), num(d))")
F_A_TWO=$(room_with "[n, d]" "and(le(cardinality(['Bob'], $LISTED, atom(identity, ['Bob'])), num(d)), le(cardinality(['Bob'], atom(knows, ['Alice', 'Bob']), atom(identity, ['Bob'])), num(d)))")
F_PHI_SIGN=$(card_where "signed(num(d), n)")
A_LISTED=$(card_where "atom(identity, ['Bob'])")
out=$(run "check($F_A_ARG, V)." "check($F_S_ARG, V)." "check($F_PHI_ATOM, V)." "check($F_PHI_CONS, V)." "check($F_PHI_MULT, V)." \
          "check($F_PHI_WILD, V)." "check($F_A_NT, V)." "check($F_A_HOLD, V)." "check($F_A_TWO, V)." "check($F_PHI_SIGN, V)." \
          "check($A_LISTED, V).")
check_eq "an argument of a cardinality's anchor in no variable of the schema is refused" \
         "V = malformed([not_in_vars(room, listed)])" "$(sf 1)"
check_eq "and of a sum's" \
         "V = malformed([not_in_vars(room, pledged)])" "$(sf 2)"
check_eq "and of an atom of phi" \
         "V = malformed([not_in_vars(room, member)])" "$(sf 3)"
check_eq "and of a constraint of phi" \
         "V = malformed([not_in_vars(room, constraint)])" "$(sf 4)"
check_eq "a multiplicity of phi is refused" \
         "V = malformed([multiplicity(room, 1, atom(member, [svar(n)]))])" "$(sf 5)"
check_eq "a multiplicity of phi on the wildcard is refused" \
         "V = malformed([multiplicity(room, 1, atom(member, [any]))])" "$(sf 6)"
check_eq "a speech-act variable of a name term of the anchor outside the head is refused" \
         "V = malformed([not_in_head(room, svar(y))])" "$(sf 7)"
check_eq "an anchor whose holder is no name is refused" \
         "V = malformed([not_holder(room, knows)])" "$(sf 8)"
check_eq "a listed role under two anchors of cardinalities is refused" \
         "V = malformed([quantified_condition(room, 'Bob')])" "$(sf 9)"
check_eq "a signing condition of phi on no agent is refused" \
         "V = malformed([signing_not_agent(room, num(d))])" "$(sf 10)"
check_eq "a variable a cardinality binds, holding an atom of phi, is a listed role" \
         "V = syntactically_grassroots" "$(sf 11)"
check "a schema written qschema compiles in the general form, its conjunct on a line of its own" \
      "\\text{making}" "$(compiled_in cond_c "$COND_OK" note)"

# Equalities and inequalities u = v and u != v of two speech-act variables or
# two name terms, as of two agent variables (def:numbers, GSC 6f0bda1), in a
# count's or a sum's or a quantifier's phi as anywhere a constraint stands.
# Over no value, they are no constraint_not_numeric, and no condition reads
# them.  Each side is of one kind: a pair of two kinds is refused as before.
# A wildcard stands in an atom (def:schema), so a name term with one is none.
room_two() { gkk_with "$CLS, sas(room, ['Alice'], [n, m], [atom(has_room, ['Alice', n])], [atom(leads, ['Alice', n]), atom(leads, ['Alice', m])], $1, ['Alice'])"; }
NT_N="ext(own('Alice'), n)"
NT_M="ext(own('Alice'), m)"
BOUND_Y="atom(listed, ['Alice', 'Bob', y])"
PLEDGED_Y="atom(pledged, ['Alice', 'Bob', y, num(k)])"
card_y() { room_with "[n, d]" "le(cardinality(['Bob', y], $BOUND_Y, $1), num(d))"; }
body_with() { gkk_with "$CLS, $ADD1, sas(room, ['Alice'], [n], [atom(has_room, ['Alice', n])], [atom(leads, ['Alice', n]), $1], true, ['Alice'])"; }
head_with() { gkk_with "$CLS, $ADD1, sas(room, ['Alice'], [n], [atom(has_room, ['Alice', n]), $1], [atom(leads, ['Alice', n])], true, ['Alice'])"; }
E_S=$(room_two "eq(n, m)")
E_S_NE=$(room_two "ne(n, m)")
E_N=$(room_two "eq($NT_N, $NT_M)")
E_N_NE=$(room_two "ne(own('Alice'), $NT_N)")
E_NV=$(gkk_with "$CLS, sas(room, ['Alice', c], [c, n, m], [atom(has_room, ['Alice', n])], [atom(leads, ['Alice', n]), atom(leads, ['Alice', m]), atom(knows, ['Alice', c])], ne(ext(own(c), n), $NT_M), ['Alice'])")
E_C=$(card_y "eq(y, n)")
E_C_NT=$(card_y "ne(ext(own('Alice'), y), $NT_N)")
E_SUM=$(room_with "[n, d]" "le(sum(['Bob', y, k], $PLEDGED_Y, eq(y, n), num(k)), num(d))")
E_EX=$(body_with "exists(['Bob', y], $BOUND_Y, ne(y, n))")
E_FA=$(body_with "forall(['Bob', y], $BOUND_Y, ne(ext(own('Alice'), y), $NT_N), atom(leads, ['Alice', y]))")
E_HD=$(head_with "forall(['Bob', y], $BOUND_Y, ne(y, n), [atom(seen, ['Alice', y])])")
out=$(run "check($E_S, V)." "check($E_S_NE, V)." "check($E_N, V)." "check($E_N_NE, V)." "check($E_NV, V)." "check($E_C, V)." \
          "check($E_C_NT, V)." "check($E_SUM, V)." "check($E_EX, V)." "check($E_FA, V)." "check($E_HD, V).")
check_eq "an equality of two speech-act variables in a schema's constraint is read" \
         "V = syntactically_grassroots" "$(sf 1)"
check_eq "and an inequality" "V = syntactically_grassroots" "$(sf 2)"
check_eq "an equality of two name terms is read" "V = syntactically_grassroots" "$(sf 3)"
check_eq "and an inequality, the terms of different depths" "V = syntactically_grassroots" "$(sf 4)"
check_eq "a name term over an agent variable that is no role is one too" "V = syntactically_grassroots" "$(sf 5)"
check_eq "a speech-act variable a cardinality binds is compared in its phi" "V = syntactically_grassroots" "$(sf 6)"
check_eq "and a name term over it" "V = syntactically_grassroots" "$(sf 7)"
check_eq "a speech-act variable a sum binds is compared in its phi" "V = syntactically_grassroots" "$(sf 8)"
check_eq "and one an existential quantifier of a body binds" "V = syntactically_grassroots" "$(sf 9)"
check_eq "and a name term in a universal quantifier's phi of a body" "V = syntactically_grassroots" "$(sf 10)"
check_eq "and one in a quantified conjunct of a head" "V = syntactically_grassroots" "$(sf 11)"
# Each side of one kind; of two kinds, each side named, as before.
X_AS=$(room_two "eq('Alice', n)")
X_SN=$(room_two "eq(n, own('Alice'))")
X_AN=$(room_two "ne('Alice', own('Alice'))")
X_SV=$(room_two "eq(n, num(0))")
X_ORD=$(room_two "le(n, m)")
X_WILD=$(room_two "eq(ext(own('Alice'), '_'), $NT_N)")
X_BARE=$(room_two "eq('_', n)")
X_SGN=$(room_two "eq(sgn(n, 'Alice'), n)")
X_CHI=$(card_y "eq('Alice', y)")
out=$(run "check($X_AS, V)." "check($X_SN, V)." "check($X_AN, V)." "check($X_SV, V)." "check($X_ORD, V)." "check($X_WILD, V)." \
          "check($X_BARE, V)." "check($X_SGN, V)." "check($X_CHI, V).")
check_eq "an agent and a speech-act variable are not compared" \
         "V = malformed([constraint_not_numeric(room, role(1)), constraint_not_numeric(room, svar(n))])" "$(sf 1)"
check_eq "nor a speech-act variable and a name term" \
         "V = malformed([constraint_not_numeric(room, svar(n)), constraint_not_numeric(room, nterm(own(1)))])" "$(sf 2)"
check_eq "nor an agent and a name term" \
         "V = malformed([constraint_not_numeric(room, role(1)), constraint_not_numeric(room, nterm(own(1)))])" "$(sf 3)"
check_eq "nor a speech-act variable and a value" \
         "V = malformed([constraint_not_numeric(room, svar(n))])" "$(sf 4)"
check_eq "speech-act variables have no order" \
         "V = malformed([constraint_not_numeric(room, svar(n)), constraint_not_numeric(room, svar(m))])" "$(sf 5)"
check_eq "a name term with a wildcard is not compared" \
         "V = malformed([constraint_not_numeric(room, nterm(ext_any(own(1)))), constraint_not_numeric(room, nterm(ext(own(1), n)))])" "$(sf 6)"
check_eq "nor the wildcard" \
         "V = malformed([constraint_not_numeric(room, any), constraint_not_numeric(room, svar(n))])" "$(sf 7)"
check_eq "nor a signed term" \
         "V = malformed([constraint_not_numeric(room, sgn(n, 1)), constraint_not_numeric(room, svar(n))])" "$(sf 8)"
check_eq "and two kinds in a cardinality's phi are refused as in any constraint" \
         "V = malformed([constraint_not_numeric(room, role(1)), constraint_not_numeric(room, svar(y))])" "$(sf 9)"
# The variables of an equality are the schema's, and a name term's base an
# agent variable, as an atom's.
V_S=$(room_two "eq(n, zz)")
V_NTY=$(room_two "eq(ext(own('Alice'), zz), $NT_N)")
V_NTB=$(room_two "eq(own(zz), own('Alice'))")
V_NTS=$(room_two "eq(own(n), own('Alice'))")
V_LISTED=$(room_with "[n, d]" "and(le(cardinality(['Bob'], $LISTED, atom(identity, ['Bob'])), num(d)), eq(own('Bob'), own('Alice')))")
out=$(run "check($V_S, V)." "check($V_NTY, V)." "check($V_NTB, V)." "check($V_NTS, V)." "check($V_LISTED, V)." "check_named(eq_name_base, V).")
check_eq "a variable of an equality in no variable of the schema is refused" \
         "V = malformed([not_in_vars(room, constraint)])" "$(sf 1)"
check_eq "a speech-act variable of a name term outside the head is refused" \
         "V = malformed([not_in_head(room, svar(zz))])" "$(sf 2)"
check_eq "and the base of a name term outside the head" \
         "V = malformed([not_in_head(room, pvar(zz))])" "$(sf 3)"
check_eq "a speech-act variable is no base of a name term" \
         "V = malformed([not_in_head(room, pvar(n))])" "$(sf 4)"
check_eq "a listed role is out of scope in a schema's constraint, as an agent role's base asks" \
         "V = malformed([name_term_base(room, own(2))])" "$(sf 5)"
check_eq "a name term over no role of the schema is refused" \
         "V = malformed([name_term_base(tag, own(3))])" "$(sf 6)"
# linear.glp takes an equality over no value as true: it stands beside the
# linear part of an implication, and supplies none of it.
L_YES=$(spend_j "[j, k, n, m]" "num(j)" "num(k)" "and(le(num(j), num(k)), ne(n, m))")
L_NO=$(spend_j "[j, k, n, m]" "num(j)" "num(k)" "ne(n, m)")
out=$(run "check($L_YES, V)." "check($L_NO, V).")
check_eq "an inequality of speech-act variables beside the linear part of an implication is read, and refused for its multiplicities" \
         "V = malformed([multiplicity(mint, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)])), multiplicity(spend, 1, atom(coin, [role(1)]))])" "$(sf 1)"
check_eq "and implies no multiplicity" \
         "V = malformed([deleted_not_required(spend, 1, atom(coin, [role(1)]))])" "$(sf 2)"
# Printed and compiled as the equalities of agent variables are.
check "an inequality of speech-act variables is printed" "n != m" "$(notation "$E_S_NE")"
check "an equality of name terms is printed" "<Alice>.n = <Alice>.m" "$(notation "$E_N")"
check "an inequality of speech-act variables is compiled" 'n\neqm' "$(compiled_in e_s "$E_S_NE" room)"
check "an equality of name terms is compiled" '=\langle' "$(compiled_in e_n "$E_N" room)"

# Traceable provenance through a safe formula of the body (def:grounded, GSC
# cd0f73e): the base of an argument of an added atom, or a speech-act
# variable in it, may be named by a safe formula of the body through E --- an
# atom of Phi_E held by an agent role naming it; a conjunction a conjunct of
# which names it, or a conjunct u = v with another conjunct naming v's base,
# u's being named; a disjunction both disjuncts of which name it; exists(Xs,
# A and phi) with A and phi naming it and Xs not binding it.  tell adds
# told(Alice, Dave), Dave an agent variable no atom it requires names, so
# told is traced only where its formula F names Dave.  The body is read as
# one conjunction, of its literals, its safe formulas and its constraint
# (def:grounded, GSC 7324ec7): a constraint u = v that is a body item of its
# own, or the schema's constraint, names Dave beside a literal naming Carol.
tell_with() { gkk_with "sas(tell, ['Alice', 'Bob', 'Carol', 'Dave'], ['Carol', 'Dave'], [atom(told, ['Alice', 'Dave'])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), atom(identity, ['Bob']), $1], true, ['Alice'])"; }
SF_OR=$(tell_with "or(atom(knows, ['Bob', 'Dave']), atom(knows, ['Alice', 'Dave']))")
SF_OR1=$(tell_with "or(atom(knows, ['Bob', 'Dave']), atom(identity, ['Bob']))")
SF_AND=$(tell_with "and(atom(knows, ['Bob', 'Dave']), not(atom(knows, ['Alice', 'Dave'])))")
SF_NOT=$(tell_with "and(not(atom(knows, ['Bob', 'Dave'])), atom(identity, ['Bob']))")
SF_EQ=$(tell_with "and(atom(knows, ['Bob', 'Carol']), eq('Dave', 'Carol'))")
SF_EQR=$(tell_with "and(eq('Carol', 'Dave'), atom(knows, ['Bob', 'Carol']))")
SF_NE=$(tell_with "and(atom(knows, ['Bob', 'Carol']), ne('Dave', 'Carol'))")
SF_EQAPART=$(tell_with "atom(knows, ['Bob', 'Carol']), eq('Dave', 'Carol')")
SF_GUIDE=$(tell_with "or(atom(knows, ['Bob', 'Dave']), and(atom(knows, ['Bob', 'Carol']), eq('Carol', 'Dave')))")
SF_EX=$(tell_with "exists([c], atom(knows, ['Bob', c]), atom(knows, ['Bob', 'Dave']))")
SF_EXA=$(tell_with "exists([c], atom(knows, ['Bob', c]), and(atom(knows, ['Bob', 'Carol']), eq('Dave', 'Carol')))")
SF_EXB=$(tell_with "exists(['Dave'], atom(knows, ['Bob', 'Dave']), true)")
SF_EXN=$(tell_with "exists([c], atom(knows, ['Bob', c]), true)")
SF_IMP=$(tell_with "implies(atom(knows, ['Bob', 'Carol']), atom(knows, ['Bob', 'Dave']))")
out=$(run "check($SF_OR, V)." "check($SF_OR1, V)." "check($SF_AND, V)." "check($SF_NOT, V)." \
          "check($SF_EQ, V)." "check($SF_EQR, V)." "check($SF_NE, V)." "check($SF_EQAPART, V)." \
          "check($SF_GUIDE, V)." "check($SF_EX, V)." "check($SF_EXA, V)." "check($SF_EXN, V)." "check($SF_IMP, V)." "check($SF_EXB, V).")
check_eq "a disjunction both disjuncts of which name Dave, each an atom of Phi_E held by an agent role, traces told" \
         "V = syntactically_grassroots" "$(sf 1)"
check_eq "a disjunction one disjunct of which does not name Dave traces nothing" \
         "V = not_grassroots([untraceable([told])])" "$(sf 2)"
check_eq "a conjunction one conjunct of which names Dave traces told" \
         "V = syntactically_grassroots" "$(sf 3)"
check_eq "a negated atom names nothing" \
         "V = not_grassroots([untraceable([told])])" "$(sf 4)"
check_eq "a conjunct Dave = Carol beside a conjunct naming Carol names Dave" \
         "V = syntactically_grassroots" "$(sf 5)"
check_eq "and Carol = Dave, written the other way" \
         "V = syntactically_grassroots" "$(sf 6)"
check_eq "Dave != Carol beside a conjunct naming Carol names nothing" \
         "V = not_grassroots([untraceable([told])])" "$(sf 7)"
check_eq "Dave = Carol as a safe formula of its own, beside a literal naming Carol, names Dave: the body is one conjunction (GSC 7324ec7)" \
         "V = syntactically_grassroots" "$(sf 8)"
check_eq "the guide's disjunction, an atom naming Dave or Carol = Dave beside an atom naming Carol, traces told" \
         "V = syntactically_grassroots" "$(sf 9)"
check_eq "exists c (knows(Bob, c) and knows(Bob, Dave)) names Dave, c not binding it" \
         "V = syntactically_grassroots" "$(sf 10)"
check_eq "exists c (knows(Bob, c) and knows(Bob, Carol) and Dave = Carol) names Dave through u = v" \
         "V = syntactically_grassroots" "$(sf 11)"
check_eq "exists c (knows(Bob, c)) names c, which it binds, and not Dave" \
         "V = not_grassroots([untraceable([told])])" "$(sf 12)"
check_eq "an implication, a disjunction with a negated disjunct, names nothing" \
         "V = not_grassroots([untraceable([told])])" "$(sf 13)"
check_eq "exists Dave (knows(Bob, Dave)) binds Dave, and so names it not" \
         "V = not_grassroots([untraceable([told])])" "$(sf 14)"
# The speech-act variable: fwd adds item(Alice, x), x in held(Bob, x), which
# Bob requires and which is no atom of Phi_E, held being untraceable (hold
# adds it naming Dave, whom nothing traces); so item is traced only where a
# safe formula names x, heard being traceable.
SVX="sas(hold, ['Alice', 'Dave'], ['Dave', x], [atom(held, ['Alice', 'Dave', x])], [atom(identity, ['Alice'])], true, ['Alice']), sas(hear, ['Alice'], [x], [atom(heard, ['Alice', x])], [atom(identity, ['Alice'])], true, ['Alice'])"
fwd_with() { gkk_with "$SVX, sas(fwd, ['Alice', 'Bob'], [x], [atom(item, ['Alice', x])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), atom(identity, ['Bob']), atom(held, ['Bob', 'Bob', x]), $1], true, ['Alice'])"; }
SV_OR=$(fwd_with "or(atom(heard, ['Bob', x]), atom(heard, ['Alice', x]))")
SV_OR1=$(fwd_with "or(atom(heard, ['Bob', x]), atom(identity, ['Bob']))")
out=$(run "check($SV_OR, V)." "check($SV_OR1, V).")
check_eq "a speech-act variable named in both disjuncts by atoms of Phi_E traces item" \
         "V = not_grassroots([untraceable([held])])" "$(sf 1)"
check_eq "and named in one disjunct only, item is untraceable" \
         "V = not_grassroots([untraceable([held, item])])" "$(sf 2)"
# The body read as one conjunction with its constraint (def:grounded, GSC
# 7324ec7): eq(Dave, Carol) as the schema's constraint, beside the literal
# knows(Bob, Carol), names Dave; ne names nothing; and u = v names a
# speech-act variable as it names a base, y = y' beside an atom naming y'
# naming y.
tell_cn() { gkk_with "sas(tell, ['Alice', 'Bob', 'Carol', 'Dave'], ['Carol', 'Dave'], [atom(told, ['Alice', 'Dave'])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), atom(identity, ['Bob']), $1], $2, ['Alice'])"; }
CN_EQ=$(tell_cn "atom(knows, ['Bob', 'Carol'])" "eq('Dave', 'Carol')")
CN_NE=$(tell_cn "atom(knows, ['Bob', 'Carol'])" "ne('Dave', 'Carol')")
CN_NONE=$(tell_cn "atom(identity, ['Bob'])" "eq('Dave', 'Carol')")
fwd_cn() { gkk_with "$SVX, sas(fwd, ['Alice', 'Bob'], [x, y], [atom(item, ['Alice', x])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), atom(identity, ['Bob']), atom(held, ['Bob', 'Bob', x]), $1], $2, ['Alice'])"; }
SY_EQ=$(fwd_cn "atom(heard, ['Bob', y])" "eq(x, y)")
SY_NE=$(fwd_cn "atom(heard, ['Bob', y])" "ne(x, y)")
SY_BODY=$(fwd_cn "atom(heard, ['Bob', y]), eq(y, x)" true)
out=$(run "check($CN_EQ, V)." "check($CN_NE, V)." "check($CN_NONE, V)." "check($SY_EQ, V)." "check($SY_NE, V)." "check($SY_BODY, V).")
check_eq "the constraint Dave = Carol beside the literal knows(Bob, Carol) names Dave: the body is read with its constraint" \
         "V = syntactically_grassroots" "$(sf 1)"
check_eq "the constraint Dave != Carol names nothing" \
         "V = not_grassroots([untraceable([told])])" "$(sf 2)"
check_eq "the constraint Dave = Carol with nothing naming Carol names nothing" \
         "V = not_grassroots([untraceable([told])])" "$(sf 3)"
check_eq "x = y in the constraint beside heard(Bob, y), an atom of Phi_E, names the speech-act variable x, and item is traced" \
         "V = not_grassroots([untraceable([held])])" "$(sf 4)"
check_eq "x != y names nothing, and item is untraceable" \
         "V = not_grassroots([untraceable([held, item])])" "$(sf 5)"
check_eq "y = x as a body item of its own, beside heard(Bob, y), names x" \
         "V = not_grassroots([untraceable([held])])" "$(sf 6)"
# A bound variable's kind (README, "Writing a contract"): the c bound by
# exists([c], knows(Bob, c), c = Dave) is an agent variable where it is
# among Names, and c = Dave, of two agent variables, names Dave; left out of
# Names, c is a speech-act variable, and c = Dave, of two kinds, is refused
# (def:numbers).
bound_c() { gkk_with "sas(tell, $1, ['Carol', 'Dave'], [atom(told, ['Alice', 'Dave'])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), atom(identity, ['Bob']), $2], true, ['Alice'])"; }
BC_IN=$(bound_c "['Alice', 'Bob', 'Carol', 'Dave', c]" "exists([c], atom(knows, ['Bob', c]), eq(c, 'Dave'))")
BC_FIRST=$(bound_c "[c, 'Alice', 'Bob', 'Carol', 'Dave']" "exists([c], atom(knows, ['Bob', c]), eq(c, 'Dave'))")
BC_OUT=$(bound_c "['Alice', 'Bob', 'Carol', 'Dave']" "exists([c], atom(knows, ['Bob', c]), eq(c, 'Dave'))")
BC_NOEQ=$(bound_c "['Alice', 'Bob', 'Carol', 'Dave', c]" "exists([c], atom(knows, ['Bob', c]), true)")
out=$(run "check($BC_IN, V)." "check($BC_FIRST, V)." "check($BC_OUT, V)." "check($BC_NOEQ, V)." "as_read($BC_IN, R).")
check_eq "c among Names is a bound agent variable, and exists c (knows(Bob, c) and c = Dave) names Dave" \
         "V = syntactically_grassroots" "$(sf 1)"
check_eq "and so wherever Names writes it, a bound name holding no atom taking no role's number" \
         "V = syntactically_grassroots" "$(sf 2)"
check_eq "c out of Names is a speech-act variable, and c = Dave, of two kinds, is refused" \
         "V = malformed([constraint_not_numeric(tell, svar(c)), constraint_not_numeric(tell, pvar('Dave'))])" "$(sf 3)"
check_eq "exists c (knows(Bob, c)) names c, which it binds, and not Dave" \
         "V = not_grassroots([untraceable([told])])" "$(sf 4)"
check "the bound c read as an agent variable, pvar(c), in the quantifier" "fexists([pvar(c)], role(2), atom(knows, [pvar(c)]), fcons(eq(pvar(c), pvar('Dave'))))" "$out"

# A value variable has a type, which the term form writes (GSC 8b1460f, the
# appendix "Values in Speech-Act Schemas"): num(X) whole and real(X) real.
# The reader writes the type in the schema's Vars and the value argument
# num(X) in its atoms; a variable written both ways is refused, value_type;
# and the checker takes a whole one over the whole numbers: the act meet
# forbids date(x), which low and high add at every binding of their t, clause
# 2 reading no constraint ("Values" in README.md), so a whole t blocks every
# whole x and no real x but a whole one.
RE_MINT=$(gkk_with "sas(mint, ['Alice'], [k], [atom(coin, ['Alice', real(k)])], [atom(identity, ['Alice'])], gt(real(k), num(0)), ['Alice'])")
RE_MIX=$(gkk_with "sas(mint, ['Alice'], [k], [atom(coin, ['Alice', real(k)])], [atom(identity, ['Alice'])], gt(num(k), num(0)), ['Alice'])")
gap_of() { gkk_with "sas(meet, ['Alice', 'Bob'], [x], [atom(met, ['Alice', 'Bob']), atom(met, ['Bob', 'Alice'])], [atom(identity, ['Alice']), not(atom(date, ['Alice', $1(x)])), atom(identity, ['Bob'])], true, ['Alice', 'Bob']), sas(low, ['Alice'], [t], [atom(date, ['Alice', $2(t)])], [atom(identity, ['Alice'])], le($2(t), num(5)), ['Alice']), sas(high, ['Alice'], [t], [atom(date, ['Alice', $2(t)])], [atom(identity, ['Alice'])], ge($2(t), num(6)), ['Alice'])"; }
out=$(run "as_read($RE_MINT, R)." "check($RE_MINT, V)." "check($RE_MIX, V)." "intro_acts($(gap_of num num), A)." "intro_acts($(gap_of real num), A)." "intro_acts($(gap_of real real), A).")
check "real(k) is read as the value argument num(k), its type real(k) in the head" "nschema(mint, ['Alice'], [real(k)], gt(num(k), num(0)), [rs(guarded, [atom(coin, [num(k)])]" "$out"
check_eq "a contract with a real value variable is checked as one with a whole one" "V = syntactically_grassroots" "$(sf 1)"
check_eq "a value variable written num(k) and real(k) is refused, of two types" "V = malformed([value_type(mint, k)])" "$(sf 2)"
check "a whole t blocks every whole x: meet obstructed" "intro_act(meet, obstructed([obstructed(meet, 1, atom(date, [num(x)]), blocked_by(low, 1, atom(date, [num(t)])))]))" "$(printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^A = ' | sed -n 1p)"
check "a whole t blocks no real x but a whole one: meet unobstructed" "intro_act(meet, unobstructed)" "$(printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^A = ' | sed -n 2p)"
check "a real t blocks every real x: meet obstructed" "intro_act(meet, obstructed(" "$(printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^A = ' | sed -n 3p)"

# A number is written num(N), and val(C) is a value of any other type
# (programs/gsc/self.glp, Arg): val(N) of a number N, in an atom or in a
# constraint, is refused, value_number (Audit PR 76, Finding 5).
RE_VALN=$(gkk_with "sas(mint, ['Alice'], [k], [atom(coin, ['Alice', num(k)])], [atom(identity, ['Alice'])], gt(num(k), val(0)), ['Alice'])")
RE_VALA=$(gkk_with "sas(mint, ['Alice'], [k], [atom(coin, ['Alice', num(k)]), atom(tag, ['Alice', val(2)])], [atom(identity, ['Alice'])], gt(num(k), num(0)), ['Alice'])")
RE_VALC=$(gkk_with "sas(mint, ['Alice'], [k], [atom(coin, ['Alice', num(k)]), atom(tag, ['Alice', val(blue)])], [atom(identity, ['Alice'])], gt(num(k), num(0)), ['Alice'])")
out=$(run "check($RE_VALN, V)." "check($RE_VALA, V)." "check($RE_VALC, V).")
check_eq "a number written val(0) in a constraint is refused" "V = malformed([value_number(mint, 0)])" "$(sf 1)"
check_eq "a number written val(2) in an atom is refused" "V = malformed([value_number(mint, 2)])" "$(sf 2)"
check_eq "a constant written val(blue) is read" "V = syntactically_grassroots" "$(sf 3)"

# Restriction by its syntactic approximations (GSC, Section 9: def:stronger,
# prop:syntactic; restrict.glp, README "Restriction"), over GSG written in the
# clause syntax: befriend strengthened by an atom of its body, by (a); unfriend
# deleted, by (a); an unguarded befriend_auto with befriend's head and roles
# and a stronger body added, by (b); an added guarded schema, no step; a
# predicate the base has not, outside the proposition; introduce with its
# variable renamed, the same schema read up to the names of its variables; an
# unguarded nudge strengthened, by (c), under an invariant; a step of (a) in a
# contract whose unguarded poke has no atom naming both its roles, no simple
# unguarded classes; and the base against its restriction, no step.
EST="sas(establish, ['Alice'], [], [atom(identity, ['Alice'])], [not(atom(identity, ['Alice']))], true, ['Alice'])"
ACQ="sas(acquaint, ['Alice', 'Bob'], [], [atom(knows, ['Alice', 'Bob']), atom(knows, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(identity, ['Bob'])], true, ['Alice', 'Bob'])"
INTRO="sas(introduce, ['Alice', 'Bob', 'Carol'], ['Carol'], [atom(knows, ['Bob', 'Carol'])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), atom(knows, ['Alice', 'Carol']), atom(identity, ['Bob']), atom(knows, ['Bob', 'Alice'])], true, ['Alice', 'Bob'])"
INTRO_D="sas(introduce, ['Alice', 'Bob', 'Dave'], ['Dave'], [atom(knows, ['Bob', 'Dave'])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), atom(knows, ['Alice', 'Dave']), atom(identity, ['Bob']), atom(knows, ['Bob', 'Alice'])], true, ['Alice', 'Bob'])"
BF="sas(befriend, ['Alice', 'Bob'], [], [atom(friend, ['Alice', 'Bob']), atom(friend, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), not(atom(friend, ['Alice', 'Bob'])), atom(identity, ['Bob']), atom(knows, ['Bob', 'Alice']), not(atom(friend, ['Bob', 'Alice']))], true, ['Alice', 'Bob'])"
BFS="sas(befriend, ['Alice', 'Bob'], [], [atom(friend, ['Alice', 'Bob']), atom(friend, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), atom(knows, ['Alice', 'Alice']), not(atom(friend, ['Alice', 'Bob'])), atom(identity, ['Bob']), atom(knows, ['Bob', 'Alice']), not(atom(friend, ['Bob', 'Alice']))], true, ['Alice', 'Bob'])"
BFT="sas(befriend, ['Alice', 'Bob'], [], [atom(friend, ['Alice', 'Bob']), atom(friend, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), atom(trusts, ['Alice', 'Bob']), not(atom(friend, ['Alice', 'Bob'])), atom(identity, ['Bob']), atom(knows, ['Bob', 'Alice']), not(atom(friend, ['Bob', 'Alice']))], true, ['Alice', 'Bob'])"
BFA="sas(befriend_auto, ['Alice', 'Bob'], [], [atom(friend, ['Alice', 'Bob']), atom(friend, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), atom(knows, ['Alice', 'Alice']), not(atom(friend, ['Alice', 'Bob'])), atom(identity, ['Bob']), atom(knows, ['Bob', 'Alice']), not(atom(friend, ['Bob', 'Alice']))], true, [])"
BF2="sas(befriend2, ['Alice', 'Bob'], [], [atom(friend, ['Alice', 'Bob']), atom(friend, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), atom(knows, ['Alice', 'Alice']), not(atom(friend, ['Alice', 'Bob'])), atom(identity, ['Bob']), atom(knows, ['Bob', 'Alice']), not(atom(friend, ['Bob', 'Alice']))], true, ['Alice'])"
UF="sas(unfriend, ['Alice', 'Bob'], [], [not(atom(friend, ['Alice', 'Bob'])), not(atom(friend, ['Bob', 'Alice']))], [atom(identity, ['Alice']), atom(friend, ['Alice', 'Bob']), atom(identity, ['Bob']), atom(friend, ['Bob', 'Alice'])], true, ['Alice'])"
NUDGE="sas(nudge, ['Alice', 'Bob'], [], [atom(nudged, ['Alice', 'Bob'])], [atom(identity, ['Alice']), atom(friend, ['Alice', 'Bob']), not(atom(nudged, ['Alice', 'Bob'])), atom(identity, ['Bob'])], true, [])"
NUDGES="sas(nudge, ['Alice', 'Bob'], [], [atom(nudged, ['Alice', 'Bob'])], [atom(identity, ['Alice']), atom(friend, ['Alice', 'Bob']), atom(knows, ['Alice', 'Bob']), not(atom(nudged, ['Alice', 'Bob'])), atom(identity, ['Bob'])], true, [])"
POKE="sas(poke, ['Alice', 'Bob'], [], [atom(poked, ['Alice']), atom(poked, ['Bob'])], [atom(identity, ['Alice']), atom(friend, ['Alice', 'Bob']), not(atom(poked, ['Alice'])), atom(identity, ['Bob']), not(atom(poked, ['Bob']))], true, [])"
RS_GSG="[$EST, $ACQ, $INTRO, $BF, $UF]"
RS_A="[$EST, $ACQ, $INTRO, $BFS, $UF]"
RS_DEL="[$EST, $ACQ, $INTRO, $BF]"
RS_B="[$EST, $ACQ, $INTRO, $BF, $UF, $BFA]"
RS_G="[$EST, $ACQ, $INTRO, $BF, $UF, $BF2]"
RS_T="[$EST, $ACQ, $INTRO, $BFT, $UF]"
RS_REN="[$EST, $ACQ, $INTRO_D, $BFS, $UF]"
RS_CB="[$EST, $ACQ, $INTRO, $BF, $UF, $NUDGE]"
RS_C="[$EST, $ACQ, $INTRO, $BF, $UF, $NUDGES]"
RS_PB="[$EST, $ACQ, $INTRO, $BF, $UF, $POKE]"
RS_PA="[$EST, $ACQ, $INTRO, $BFS, $UF, $POKE]"

out=$(run "restricts($RS_A, $RS_GSG, V)." "restricts($RS_DEL, $RS_GSG, V)." "restricts($RS_B, $RS_GSG, V)." "restricts($RS_G, $RS_GSG, V)." "restricts($RS_T, $RS_GSG, V)." "restricts($RS_REN, $RS_GSG, V)." "restricts($RS_C, $RS_CB, V)." "restricts($RS_PA, $RS_PB, V)." "restricts($RS_GSG, $RS_A, V).")
check_eq "befriend with a stronger body, its name and guards, restricts GSG by (a)" \
         "V = restriction([kept(establish), kept(acquaint), kept(introduce), replaced_a(befriend), kept(unfriend)])" "$(sf 1)"
check_eq "deleting unfriend, which has a guarding agent role, restricts GSG by (a)" \
         "V = restriction([kept(establish), kept(acquaint), kept(introduce), kept(befriend), deleted_a(unfriend)])" "$(sf 2)"
check_eq "adding an unguarded befriend_auto with befriend's head and roles and a stronger body restricts GSG by (b)" \
         "V = restriction([kept(establish), kept(acquaint), kept(introduce), kept(befriend), kept(unfriend), added_b(befriend_auto, befriend)])" "$(sf 3)"
check_eq "adding a guarded schema is no step of the proposition" \
         "V = not_shown([added_guarded(befriend2)])" "$(sf 4)"
check_eq "a predicate the base has not puts the contract outside the proposition, and, no act adding it, the contract is malformed besides (GSC, Section 3.2: a contract supplies what its acts require; an act adding trusts would be an added guarded schema, another fault)" \
         "V = not_shown([not_pv(restriction, malformed([unsupplied(befriend, trusts)])), preds_not_in_base([trusts])])" "$(sf 5)"
check_eq "introduce with Carol named Dave is read up to the names of its variables" \
         "V = restriction([kept(establish), kept(acquaint), replaced_a(introduce), replaced_a(befriend), kept(unfriend)])" "$(sf 6)"
check_eq "nudge, unguarded, strengthened is a step of (c), restricting under its invariant" \
         "V = restriction_given_invariant([kept(establish), kept(acquaint), kept(introduce), kept(befriend), kept(unfriend), replaced_c(nudge)], [nudge])" "$(sf 7)"
check_eq "a step of (a) in a contract whose unguarded poke has no atom naming both its roles: no simple unguarded classes shown" \
         "V = not_shown([no_simple_unguarded(poke), no_simple_unguarded(poke)])" "$(sf 8)"
check_eq "GSG is not shown to restrict its restriction: befriend requires less" \
         "V = not_shown([body_not_stronger(befriend, [not_required(1, atom(knows, [role(1)]))])])" "$(sf 9)"

# Clause (d) of prop:syntactic (GSC 745b9e3): a schema with a guarding agent
# role replaced by one with its name and a stronger body, guarding agent roles
# added that add and delete nothing, every binding admissible for the new
# schema admissible for the old, by the paper's sufficient condition after
# the Lemma Stronger body: every speech-act variable the old schema adds and
# requires nowhere signed, in the new one's constraint, by the agent of one
# of its guarding roles.  befriend with Carol, who knows both, among its
# guards, by (d); the same with Carol adding an atom, no stronger body; GSG
# with say(Alice? ; y), adding said(y) and requiring no atom with y, and say
# with Bob, who knows Alice, among its guards: no admissible binding shown,
# and shown with signed(Alice, y) in its constraint; and the base against
# the restriction by (d), a role missing.
BFG="sas(befriend, ['Alice', 'Bob', 'Carol'], [], [atom(friend, ['Alice', 'Bob']), atom(friend, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), not(atom(friend, ['Alice', 'Bob'])), atom(identity, ['Bob']), atom(knows, ['Bob', 'Alice']), not(atom(friend, ['Bob', 'Alice'])), atom(identity, ['Carol']), atom(knows, ['Carol', 'Alice']), atom(knows, ['Carol', 'Bob'])], true, ['Alice', 'Bob', 'Carol'])"
BFGH="sas(befriend, ['Alice', 'Bob', 'Carol'], [], [atom(friend, ['Alice', 'Bob']), atom(friend, ['Bob', 'Alice']), atom(vouched, ['Carol', 'Alice'])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), not(atom(friend, ['Alice', 'Bob'])), atom(identity, ['Bob']), atom(knows, ['Bob', 'Alice']), not(atom(friend, ['Bob', 'Alice'])), atom(identity, ['Carol']), atom(knows, ['Carol', 'Alice']), atom(knows, ['Carol', 'Bob'])], true, ['Alice', 'Bob', 'Carol'])"
SAY="sas(say, ['Alice'], [y], [atom(said, ['Alice', y])], [atom(identity, ['Alice'])], true, ['Alice'])"
SAYG="sas(say, ['Alice', 'Bob'], [y], [atom(said, ['Alice', y])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(knows, ['Bob', 'Alice'])], true, ['Alice', 'Bob'])"
SAYS="sas(say, ['Alice', 'Bob'], [y], [atom(said, ['Alice', y])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(knows, ['Bob', 'Alice'])], signed('Alice', y), ['Alice', 'Bob'])"
RS_D="[$EST, $ACQ, $INTRO, $BFG, $UF]"
RS_DH="[$EST, $ACQ, $INTRO, $BFGH, $UF]"
RS_SAY="[$EST, $ACQ, $INTRO, $BF, $UF, $SAY]"
RS_SAYG="[$EST, $ACQ, $INTRO, $BF, $UF, $SAYG]"
RS_SAYS="[$EST, $ACQ, $INTRO, $BF, $UF, $SAYS]"
out=$(run "restricts($RS_D, $RS_GSG, V)." "restricts($RS_DH, $RS_GSG, V)." "check($RS_SAY, V)." "restricts($RS_SAYG, $RS_SAY, V)." "restricts($RS_SAYS, $RS_SAY, V)." "restricts($RS_GSG, $RS_D, V).")
check_eq "befriend with Carol, who adds nothing, among its guards restricts GSG by (d)" \
         "V = restriction([kept(establish), kept(acquaint), kept(introduce), replaced_d(befriend), kept(unfriend)])" "$(sf 1)"
check_eq "an added guard that adds an atom is no step: the body is not stronger" \
         "V = not_shown([preds_not_in_base([vouched]), body_not_stronger(befriend, [extra_role(3)])])" "$(sf 2)"
check_eq "GSG with say is syntactically grassroots" "V = syntactically_grassroots" "$(sf 3)"
check_eq "say with a guard added and y signed by none of its guards: no binding shown admissible (d)" \
         "V = not_shown([bindings_not_admissible(say)])" "$(sf 4)"
check_eq "and with signed(Alice, y) in its constraint, Alice a guarding role of say, by (d)" \
         "V = restriction([kept(establish), kept(acquaint), kept(introduce), kept(befriend), kept(unfriend), replaced_d(say)])" "$(sf 5)"
check_eq "GSG is not shown to restrict its restriction by (d): Carol is no role of befriend" \
         "V = not_shown([body_not_stronger(befriend, [role_missing(3)])])" "$(sf 6)"

# The proposition asks of the contracts traceable provenance and volition, not
# certification (GSC 0a30d52): GSG without acquaint is not certified, its
# introductory act befriend obstructed, and befriend strengthened restricts it
# by (a).
out=$(run "check([$EST, $INTRO, $BF, $UF], V)." "restricts([$EST, $INTRO, $BFS, $UF], [$EST, $INTRO, $BF, $UF], V).")
check_eq "GSG without acquaint is not certified, befriend obstructed" "V = not_grassroots([obstructed(befriend, 1, atom(knows, [role(2)]), unobtainable), obstructed(befriend, 2, atom(knows, [role(1)]), unobtainable)])" "$(sf 1)"
check_eq "and befriend strengthened restricts it by (a), the two having traceable provenance and volition" \
         "V = restriction([kept(establish), kept(introduce), replaced_a(befriend), kept(unfriend)])" "$(sf 2)"
vt() { echo "sas(t, ['Alice'], [k], [atom(coin, ['Alice', $1(k)])], [atom(identity, ['Alice'])], $2, ['Alice'])"; }
out=$(run "stronger_body($(vt num 'gt(num(k), num(1))'), $(vt num 'gt(num(k), num(0))'), V)." "stronger_body($(vt num 'gt(num(k), num(0))'), $(vt num 'gt(num(k), num(1))'), V)." "stronger_body($(vt num 'gt(num(k), num(0))'), $(vt num 'ge(num(k), num(1))'), V)." "stronger_body($(vt real 'gt(real(k), num(0))'), $(vt real 'ge(real(k), num(1))'), V)." "stronger_body($(vt num 'and(gt(num(k), num(0)), le(num(k), num(9)))'), $(vt num 'le(num(k), num(9))'), V)." "stronger_body($BFS, $BF, V)." "stronger_body($INTRO_D, $INTRO, V).")
check_eq "k > 1 implies k > 0: a stronger body" "V = stronger" "$(sf 1)"
check_eq "k > 0 implies not k > 1" "V = not_stronger([constraint_not_implied(gt(num(k), num(1)))])" "$(sf 2)"
check_eq "a whole k > 0 implies k >= 1" "V = stronger" "$(sf 3)"
check_eq "a real k > 0 does not" "V = not_stronger([constraint_not_implied(ge(num(k), num(1)))])" "$(sf 4)"
check_eq "a conjunct of the weaker constraint that is a conjunct of the stronger is implied" "V = stronger" "$(sf 5)"
check_eq "befriend with an atom more in its body is stronger" "V = stronger" "$(sf 6)"
check_eq "introduce with its variable renamed is the same schema" "V = stronger" "$(sf 7)"

# --- a constant value, val(C) (def:numbers; GSC #14's yes, 2026-11-10 18:02 UTC) ---
# A constant value or utterance of any type but a number is written val(C):
# post(Alice? ; y) adds posted(y, val(news)) and asks that admits(item(y),
# val(post)), an item and a constant among a relation's arguments, which the
# relation, "among utterances and values", takes; GSG with sign and post is
# syntactically grassroots.  The same names written bare are variables left
# out of the head, refused as before.
SIGN="sas(sign, ['Alice'], [y], [atom(item, ['Alice', y])], [atom(identity, ['Alice'])], true, ['Alice'])"
POST="sas(post, ['Alice'], [y], [atom(posted, ['Alice', y, val(news)])], [atom(identity, ['Alice']), atom(item, ['Alice', y])], rel(admits, [item_of(y), val(post)]), ['Alice'])"
POSTB="sas(post, ['Alice'], [y], [atom(posted, ['Alice', y, news])], [atom(identity, ['Alice']), atom(item, ['Alice', y])], rel(admits, [item_of(y), post]), ['Alice'])"
out=$(run "as_read([$POST], R)." "check([$EST, $ACQ, $INTRO, $BF, $UF, $SIGN, $POST], V)." "check([$EST, $ACQ, $INTRO, $BF, $UF, $SIGN, $POSTB], V).")
check "val(C) is read as it is, in an atom and in a relation" \
      "R = [nschema(post, ['Alice'], [svar(y)], rel(admits, [item_of(svar(y)), val(post)]), [rs(guarded, [atom(posted, [svar(y), val(news)])], [], [atom(identity, []), atom(item, [svar(y)])], [])])]" "$out"
check_eq "GSG with sign and post, its constants written val, is syntactically grassroots" "V = syntactically_grassroots" "$(sf 1)"
check_eq "the same constants written bare are variables not in the head" "V = malformed([not_in_vars(post, posted), not_in_vars(post, constraint)])" "$(sf 2)"

# --- parametric contracts and their instances (GSC, Definition Parametric
# contract; GSC #14, 2026-11-10 18:02 UTC, GSC df5e454) ---------------------
# parametric(Params, D) is checked as D is; instantiate(Base, Bindings,
# Additions, D) renames each parameter P that a binding P = Q names to Q
# throughout the base, a predicate or a constant val(P), and puts each
# schema of Additions in the place of the base's of its name or after the
# base's; instance_faults/3 names a binding of no parameter, a name written
# that occurs in the base, a name written twice and a parameter bound twice.
# GnW, parametric in its six predicates of wards, is certified as GnW is
# (GnW.glp writes it parametric(...)); GSG, which names no parameters, has
# no instance;
# its instance with child for ward, parenting for guardian_of and parent_of
# for guarded_by is certified with child its ward mark; an addition named
# establish replaces the base's, and sign is put after the base's schemas.
GNWT=$(term "$GLP_DIR/programs/gsc/gnw_parametric.glp" gnw_parametric)   # GnW as GSC wrote it by hand until its adoption from the Calculus (2026-11-15), the tests' fixture; GnW.glp is printed from GnW.txt and is no parametric term
GNWP="$GNWT"   # GnW.glp's term is parametric(...) since GLP 829e65c3 (GSC #14)
GNWB="[ward = child, guardian_of = parenting, guarded_by = parent_of]"
EST2="sas(establish, ['Alice'], [], [atom(identity, ['Alice']), atom(person, ['Alice']), atom(welcomed, ['Alice'])], [not(atom(identity, ['Alice']))], true, ['Alice'])"
SIGNP="sas(sign, ['Alice'], [y], [atom(item, ['Alice', y])], [atom(identity, ['Alice']), atom(person, ['Alice'])], true, ['Alice'])"
VALP="parametric([val(bylaws_p)], [sas(adopt, ['Alice'], [], [atom(bylaws, ['Alice', val(bylaws_p)])], [atom(identity, ['Alice'])], true, ['Alice'])])"
out=$(run "check($GNWP, V)." "instantiate($GNWP, $GNWB, [], D), check(D?, V)." \
          "instance_faults($GNWP, $GNWB, F)." \
          "instance_faults($GNWP, [friend = x, ward = knows, creator = c, created = c, retired = r, retired = s], F)." \
          "instance_faults($GSGT, [ward = child], F)." \
          "instantiate($GNWP, $GNWB, [$EST2, $SIGNP], D)." \
          "instantiate($VALP, [bylaws_p = bylaws_mcs], [], D)." "as_read($VALP, R).")
check_eq "GnW parametric in its six predicates of wards is certified as GnW is" \
      "V = syntactically_grassroots_with_wards(acquaint, [ward], [guardianship(ward, guardian_of, guarded_by)], [relay(ward_acquaint, ward(1, ward, no_guardian), free(2)), relay(wards_acquaint, ward(1, ward, no_guardian), ward(2, ward, no_guardian))], [identity, person])" "$(sf 1)"
check_eq "its instance with child, parenting and parent_of is certified, child its ward mark" \
      "V = syntactically_grassroots_with_wards(acquaint, [child], [guardianship(child, parenting, parent_of)], [relay(ward_acquaint, ward(1, child, no_guardian), free(2)), relay(wards_acquaint, ward(1, child, no_guardian), ward(2, child, no_guardian))], [identity, person])" "$(sf 2)"
check "the instance's bindings have no fault" "F = []" "$out"
check "a binding of no parameter, a name occurring in the base, a name written twice and a parameter bound twice are faults" \
      "F = [not_a_parameter(friend), occurs(knows), written_twice(c), bound_twice(retired)]" "$out"
check "an instance of a contract that names no parameters is a fault" "F = [not_parametric]" "$out"
check "an addition named establish replaces the base's in its place" \
      "D = parametric([creator, created, retired], reflexive([friend, knows], [sas(establish, ['Alice'], [], [atom(identity, ['Alice']), atom(person, ['Alice']), atom(welcomed, ['Alice'])]" "$out"
check "and an addition of a new name comes after the base's schemas" \
      "atom(person, ['Alice'])], true, ['Alice'])])" "$(printf '%s\n' "$out" | grep 'sas(sign, ')"
check "a constant parameter val(bylaws_p) is written bylaws_mcs by the binding bylaws_p = bylaws_mcs" \
      "D = [sas(adopt, ['Alice'], [], [atom(bylaws, ['Alice', val(bylaws_mcs)])], [atom(identity, ['Alice'])], true, ['Alice'])]" "$out"
# "An instantiation of some of the parameters of a parametric contract is a
# parametric contract in the others ... and a contract that amends another may
# declare further parameters, among the predicates and constants of the schemas
# it adds" (GSC, Definition Parametric contract, f3aeec3): the instance keeps
# the parameters no binding writes, and those an addition declares after them;
# an instance writing all six is no parametric contract.
GNWALL="[ward = child, creator = creator, created = created, guardian_of = parenting, guarded_by = parent_of, retired = retired]"
NOTEB="parametric([badge], [sas(note, ['Alice'], [], [atom(noted, ['Alice'])], [atom(identity, ['Alice']), atom(person, ['Alice']), atom(badge, ['Alice'])], true, ['Alice'])])"
out3=$(run "instantiate($GNWP, [ward = child], [], D1)." "instantiate($GNWP, $GNWALL, [], D2), check(D2?, V2)." \
           "instantiate($GNWP, [ward = child], $NOTEB, D3)." "instantiate($GNWP, $GNWALL, $NOTEB, D4), check(D4?, V4).")
check "an instance writing ward alone is parametric in the other five" \
      "D1 = parametric([creator, created, guardian_of, guarded_by, retired], reflexive(" "$out3"
check "an instance writing all six, three as themselves, is no parametric contract and is certified" \
      "V2 = syntactically_grassroots_with_wards(acquaint, [child], [guardianship(child, parenting, parent_of)]" "$out3"
check_not "and its term declares no parameters" "D2 = parametric(" "$out3"
check "an addition declaring badge adds it after the unwritten ones" \
      "D3 = parametric([creator, created, guardian_of, guarded_by, retired, badge], reflexive(" "$out3"
check "an instance writing all six with that addition is parametric in badge alone, which supplies note" \
      "D4 = parametric([badge], reflexive(" "$out3"
check "and is certified" "V4 = syntactically_grassroots_with_wards(acquaint, [child]" "$out3"
# An instance may name the base's schemas its own way (GSC 22605d6), in its
# bindings beside the predicates': ward_acquaint = child_acquaint renames the
# relay act, and an addition named child_acquaint replaces it; a name taken
# from another schema of the base occurs in it, and a schema the base has not
# is no parameter.
GNWN="[ward = child, guardian_of = parenting, guarded_by = parent_of, ward_acquaint = child_acquaint, wards_acquaint = children_acquaint]"
CHA="sas(child_acquaint, ['Carol', 'Bob', 'Alice'], ['Alice'], [atom(knows, ['Carol', 'Bob']), atom(knows, ['Bob', 'Carol'])], [atom(identity, ['Carol']), atom(child, ['Carol']), atom(parent_of, ['Carol', 'Alice']), atom(identity, ['Bob']), atom(person, ['Bob'])], true, ['Carol', 'Bob'])"
out2=$(run "instantiate($GNWP, $GNWN, [], D), check(D?, V)." "instance_faults($GNWP, $GNWN, F)." \
           "instance_faults($GNWP, [ward_acquaint = befriend, nothing = x], F)." \
           "instantiate($GNWP, $GNWN, [$CHA], D).")
check "an instance naming the relay acts its own way is certified, the relay acts by the instance's names" \
      "V = syntactically_grassroots_with_wards(acquaint, [child], [guardianship(child, parenting, parent_of)], [relay(child_acquaint, ward(1, child, no_guardian), free(2)), relay(children_acquaint, ward(1, child, no_guardian), ward(2, child, no_guardian))], [identity, person])" "$out2"
check "its bindings of schemas have no fault" "F = []" "$out2"
check "a schema's name taken from another schema occurs in the base, and a schema the base has not is no parameter" \
      "F = [occurs(befriend), not_a_parameter(nothing)]" "$out2"
check "an addition bearing the instance's name for a schema replaces it in its place" \
      "sas(child_acquaint, ['Carol', 'Bob', 'Alice'], ['Alice'], [atom(knows, ['Carol', 'Bob']), atom(knows, ['Bob', 'Carol'])], [atom(identity, ['Carol']), atom(child, ['Carol']), atom(parent_of, ['Carol', 'Alice']), atom(identity, ['Bob']), atom(person, ['Bob'])], true, ['Carol', 'Bob']), sas(ward_befriend" "$out2"
check "as_read keeps a parametric contract's parameters" \
      "R = parametric([val(bylaws_p)], [schema(adopt, ['Alice'], [], [rs(guarded, [atom(bylaws, [val(bylaws_p)])], [], [atom(identity, [])], [])])])" "$out"
# An instance may write for a parameter that is not a mark a predicate with
# further value arguments (GSC 220151a, Definition Parametric contract), the
# binding extended(P, Q, Types): GO's officers each hold a role, so GnW's
# guardian_of and guarded_by are written officer_of and officer with a num.
# In each schema the atoms of such predicates over one set of agent variables
# share a fresh value variable, so the two records of one guardianship share
# it and each guardian has his own, bound by the quantifier binding one of
# its agents, or in Vars; an atom with a wildcard among its agents takes the
# wildcard.  The instance is certified with GnW, its guardianship the office
# (Theorem What the check preserves, clause 5).  A mark is no such parameter,
# nor a name the base has no atom of.
GNWX="[ward = org, extended(guardian_of, officer_of, [num]), extended(guarded_by, officer, [num])]"
out3=$(run "instance_faults($GNWP, $GNWX, F)." "instantiate($GNWP, $GNWX, [], D), check(D?, V)." \
           "instantiate($GNWP, $GNWX, [], D)." \
           "instance_faults($GNWP, [extended(ward, w2, [num]), extended(nothing, n2, [num])], F).")
check "an instance with officers holding a role has no fault" "F = []" "$out3"
check "it is certified with wards, its guardianship the office" \
      "V = syntactically_grassroots_with_wards(acquaint, [org], [guardianship(org, officer_of, officer)], [relay(ward_acquaint, ward(1, org, no_guardian), free(2)), relay(wards_acquaint, ward(1, org, no_guardian), ward(2, org, no_guardian))], [identity, person])" "$out3"
check "make_guardian: the new guardian's two records share his office, Alice's hers, and every Erin's is bound with Erin" \
      "sas(make_guardian, ['Bob', 'Alice', 'Carol', 'Erin'], [iv3, iv2], [atom(officer_of, ['Bob', 'Carol', num(iv3)]), atom(friend, ['Bob', 'Carol']), atom(knows, ['Bob', 'Carol']), atom(officer, ['Carol', 'Bob', num(iv3)])" "$out3"
check "the listed guardians' office is bound by their quantifier" \
      "forall(['Erin', iv1], atom(officer, ['Carol', 'Erin', num(iv1)]), true, and(atom(identity, ['Erin']), and(atom(person, ['Erin']), atom(officer_of, ['Erin', 'Carol', num(iv1)]))))], true, ['Bob', 'Alice', 'Erin'])" "$out3"
check "retire clears every office of the ward with the wildcard" \
      "not(atom(officer, ['Carol', '_', '_']))" "$out3"
check "end_guardian ends one office of Bob's" \
      "sas(end_guardian, ['Alice', 'Bob', 'Carol', 'Erin'], [iv2, iv3], [not(atom(officer_of, ['Bob', 'Carol', num(iv2)])), not(atom(officer, ['Carol', 'Bob', num(iv2)]))]" "$out3"
check "a mark written with a value argument, and a name the base has no atom of, are faults" \
      "F = [extended_mark(ward), extended_no_atom(nothing), not_a_parameter(nothing)]" "$out3"

# --- the author, the item and a condition on an utterance (GSC 6df39d4, def:numbers) ---
# "the author author(y), the first signer of y, in an equality with an agent
# role or agent variable, the item item(y), the utterance under the
# signatures of y, in an equality with another, and a decidable condition on
# that utterance that its type provides" (def:numbers), the term form
# author_of(y), item_of(y) and program(item_of(y)) (README.md, "Writing a
# contract").  No condition reads them, so each is taken as true: forward
# with its author named, or not named, has the verdict of forward with no
# constraint.  author_of and item_of elsewhere in a constraint, program on
# what is no item, and author_of or item_of of what is no speech-act variable
# are refused.
AU_SIGN="sas(sign, ['Alice'], [x], [atom(item, ['Alice', x])], [atom(identity, ['Alice']), not(atom(item, ['Alice', x]))], true, ['Alice'])"
au_fwd() { printf "%s, %s, sas(forward, ['Alice', 'Bob'], [x], [atom(item, ['Bob', sgn(x, 'Alice')])], [atom(identity, ['Alice']), atom(item, ['Alice', x]), atom(knows, ['Alice', 'Bob']), atom(identity, ['Bob'])], %s, ['Alice'])]" "$GKK_SCHEMAS" "$AU_SIGN" "$1"; }
AU_PAIR="$GKK_SCHEMAS, $AU_SIGN, sas(pair, ['Alice'], [x, y], [atom(paired, ['Alice', x, y])], [atom(identity, ['Alice']), atom(item, ['Alice', x]), atom(item, ['Alice', y]), not(atom(paired, ['Alice', x, y]))], and(eq(item_of(x), item_of(y)), program(item_of(x))), ['Alice'])]"
out=$(run "check($(au_fwd true), V)." \
          "check($(au_fwd "eq(author_of(x), 'Alice')"), V)." \
          "check($(au_fwd "ne(author_of(x), 'Bob')"), V)." \
          "check($(au_fwd "eq('Alice', author_of(x))"), V)." \
          "check($AU_PAIR, V)." \
          "check($(au_fwd "eq(author_of(x), author_of(x))"), V)." \
          "check($(au_fwd "eq(author_of('Bob'), 'Alice')"), V)." \
          "check($(au_fwd "program(x)"), V)." \
          "check($(au_fwd "eq(item_of(x), 'Bob')"), V)." \
          "check($(au_fwd "le(author_of(x), num(3))"), V)." \
          "check($(au_fwd "program(item_of('Bob'))"), V)." \
          "check($(au_fwd "eq(author_of(z), 'Alice')"), V).")
check_eq "forward with no constraint is syntactically grassroots" "V = syntactically_grassroots" "$(sf 1)"
check_eq "author(x) = Alice is taken as true: the same verdict" "V = syntactically_grassroots" "$(sf 2)"
check_eq "author(x) != Bob, its negation, is taken as true: the same verdict" "V = syntactically_grassroots" "$(sf 3)"
check_eq "Alice = author(x), the equality either way round" "V = syntactically_grassroots" "$(sf 4)"
check_eq "item(x) = item(y) and program(item(x)) are taken as true" "V = syntactically_grassroots" "$(sf 5)"
check_eq "author(x) = author(x), the author in an equality with no agent role or agent variable, is refused" \
         "V = malformed([constraint_not_numeric(forward, svar(x)), constraint_not_numeric(forward, svar(x))])" "$(sf 6)"
check_eq "the author of a role, no speech-act variable, is refused" \
         "V = malformed([signing_not_speech_act(forward, role(2))])" "$(sf 7)"
check_eq "program(x), a condition on a speech act and not on its item, is refused" \
         "V = malformed([constraint_not_numeric(forward, svar(x))])" "$(sf 8)"
check_eq "item(x) = Bob, the item in an equality with no item, is refused" \
         "V = malformed([constraint_not_numeric(forward, svar(x)), constraint_not_numeric(forward, role(2))])" "$(sf 9)"
check_eq "author(x) <= 3, the author in no equality, is refused" \
         "V = malformed([constraint_not_numeric(forward, svar(x))])" "$(sf 10)"
check_eq "program(item(Bob)), the item of a role, is refused" \
         "V = malformed([signing_not_speech_act(forward, role(2))])" "$(sf 11)"
check_eq "author(z), z not among the schema's variables, is a fault of the reading" \
         "V = malformed([not_in_vars(forward, constraint)])" "$(sf 12)"
check "as_read gives author(x) = Alice as author_of(svar(x)) = role(1)" \
      "nschema(forward, ['Alice', 'Bob'], [svar(x)], eq(author_of(svar(x)), role(1)), " "$(asread "$(au_fwd "eq(author_of(x), 'Alice')")")"
check "as_read gives item(x) = item(y) and program(item(x))" \
      "nschema(pair, ['Alice'], [svar(x), svar(y)], and(eq(item_of(svar(x)), item_of(svar(y))), program(item_of(svar(x)))), " "$(asread "$AU_PAIR")"
check "the notation prints author(x) != Bob" "author(x) != Bob guarded by Alice" "$(notation "$(au_fwd "ne(author_of(x), 'Bob')")")"
check "the notation prints item(x) = item(y), program(item(x))" "item(x) = item(y), program(item(x)) guarded by Alice" "$(notation "$AU_PAIR")"
out=$(run "compile_schema_in(t, $(au_fwd "eq(author_of(x), 'Alice')"), forward)." "compile_schema_in(t, $AU_PAIR, pair).")
check "the compiled form writes \\mathrm{author}(x) = \\Alice in the proviso" \
      '\text{provided}\mathrm{author}(x)=\Alice' "$(printf '%s' "$out" | squash)"
check "and \\mathrm{item}(x) = \\mathrm{item}(y) \\land \\mathrm{program}(\\mathrm{item}(x))" \
      '\text{provided}\mathrm{item}(x)=\mathrm{item}(y)\land\mathrm{program}(\mathrm{item}(x))' "$(printf '%s' "$out" | squash)"

# --- the item as an argument of an atom (GSC 4401dd6, def:numbers) ---------
# "an argument of an atom may be a value or a value variable, or the item
# item(y) of a speech-act variable y of the schema that an agent role
# requires, the utterance under the signatures of y, which names no agent"
# (def:numbers), item_of(y) in the term form and item_of(svar(y)) in the
# checker's.  An utterance has no base, so traceable provenance and volition
# do not concern it: keep, adding kept(Alice, item(x)) where Alice requires
# item(Alice, x), is certified, and so is install, GSA's GPD's, requiring and
# adding installed(Alice, item(y)) under program(item(y)).  "A binding sends
# item(y) to the utterance beta(y) carries": an introductory act forbidding
# seen(Alice, item(x)) is blocked by a schema adding seen(Alice, item(y)) at
# a binding not excused, and not by one adding seen(Alice, y), a speech act,
# which is no utterance.  Refused: item(x) where no agent role requires x
# (item_argument), the item of a role (signing_not_speech_act), and of a
# variable the schema does not list (not_in_vars).
AU_ARG="$GKK_SCHEMAS, $AU_SIGN, sas(keep, ['Alice'], [x], [atom(kept, ['Alice', item_of(x)])], [atom(identity, ['Alice']), atom(item, ['Alice', x])], true, ['Alice'])]"
AU_TWO="$GKK_SCHEMAS, $AU_SIGN, sas(keep, ['Alice', 'Bob'], [x], [atom(kept, ['Alice', item_of(x), 'Bob'])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), atom(identity, ['Bob']), atom(item, ['Bob', x])], true, ['Alice', 'Bob'])]"
AU_INST="$GKK_SCHEMAS, $AU_SIGN, sas(install, ['Alice'], [y], [atom(installed, ['Alice', item_of(y)])], [atom(identity, ['Alice']), atom(item, ['Alice', y]), not(atom(installed, ['Alice', item_of(y)]))], program(item_of(y)), ['Alice'])]"
AU_UNREQ="$GKK_SCHEMAS, sas(keep, ['Alice'], [x], [atom(item, ['Alice', x]), atom(kept, ['Alice', item_of(x)])], [atom(identity, ['Alice']), not(atom(item, ['Alice', x]))], true, ['Alice'])]"
AU_ROLE="$GKK_SCHEMAS, $AU_SIGN, sas(keep, ['Alice', 'Bob'], [x], [atom(kept, ['Alice', item_of('Bob')])], [atom(identity, ['Alice']), atom(item, ['Alice', x]), atom(knows, ['Alice', 'Bob']), atom(identity, ['Bob'])], true, ['Alice'])]"
AU_NOVAR="$GKK_SCHEMAS, $AU_SIGN, sas(keep, ['Alice'], [x], [atom(kept, ['Alice', item_of(z)])], [atom(identity, ['Alice']), atom(item, ['Alice', x])], true, ['Alice'])]"
AU_EST="sas(establish, ['Alice'], [], [atom(identity, ['Alice'])], [not(atom(identity, ['Alice']))], true, ['Alice'])"
AU_SIGN0="sas(sign, ['Alice'], [x], [atom(item, ['Alice', x])], [not(atom(item, ['Alice', x]))], true, ['Alice'])"
AU_MEET="sas(meet, ['Alice', 'Bob'], [x], [atom(knows, ['Alice', 'Bob']), atom(knows, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(item, ['Alice', x]), not(atom(seen, ['Alice', item_of(x)])), atom(identity, ['Bob'])], true, ['Alice', 'Bob'])"
AU_SHOWI="sas(show, ['Alice', 'Bob'], [y], [atom(seen, ['Alice', item_of(y)])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(item, ['Bob', y])], true, ['Bob'])"
AU_SHOWS="sas(show, ['Alice', 'Bob'], [y], [atom(seen, ['Alice', y])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(item, ['Bob', y])], true, ['Bob'])"
out=$(run "check($AU_ARG, V)." \
          "check($AU_TWO, V)." \
          "check($AU_INST, V)." \
          "check($AU_UNREQ, V)." \
          "check($AU_ROLE, V)." \
          "check($AU_NOVAR, V)." \
          "intro_acts([$AU_EST, $AU_SIGN0, $AU_MEET], V)." \
          "intro_acts([$AU_EST, $AU_SIGN0, $AU_MEET, $AU_SHOWI], V)." \
          "intro_acts([$AU_EST, $AU_SIGN0, $AU_MEET, $AU_SHOWS], V).")
check_eq "kept(Alice, item(x)), x required by Alice, is admitted, the item naming no agent" "V = syntactically_grassroots" "$(sf 1)"
check_eq "kept(Alice, item(x), Bob), x required by the agent role Bob, is admitted" "V = syntactically_grassroots" "$(sf 2)"
check_eq "installed(Alice, item(y)), required and added under program(item(y)), as GPD's install, is admitted" \
         "V = syntactically_grassroots" "$(sf 3)"
check_eq "kept(Alice, item(x)), x required by no agent role, is refused" "V = malformed([item_argument(keep, x)])" "$(sf 4)"
check_eq "kept(Alice, item(Bob)), the item of a role, is refused" "V = malformed([signing_not_speech_act(keep, role(2))])" "$(sf 5)"
check_eq "kept(Alice, item(z)), z not among the schema's variables, is a fault of the reading" \
         "V = malformed([not_in_vars(keep, kept)])" "$(sf 6)"
check_eq "meet, forbidding seen(Alice, item(x)), is unobstructed where no schema adds it" \
         "V = [intro_act(meet, unobstructed)]" "$(sf 7)"
check_eq "and blocked by show, adding seen(Alice, item(y)) at a binding not excused, y sent to x's utterance" \
         "V = [intro_act(meet, obstructed([obstructed(meet, 1, atom(seen, [item_of(svar(x))]), blocked_by(show, 1, atom(seen, [item_of(svar(y))])))]))]" "$(sf 8)"
check_eq "and not by show adding seen(Alice, y), a speech act, which no utterance matches" \
         "V = [intro_act(meet, unobstructed)]" "$(sf 9)"
check "as_read gives kept(Alice, item(x)) as atom(kept, [item_of(svar(x))])" \
      "schema(keep, ['Alice'], [svar(x)], [rs(guarded, [atom(kept, [item_of(svar(x))])], [], [atom(identity, []), atom(item, [svar(x)])], [])])" "$(asread "$AU_ARG")"
check "the notation prints installed(Alice, item(y))" "installed(Alice, item(y))" "$(notation "$AU_INST")"
out=$(run "compile_schema_in(t, $AU_ARG, keep)." "compile_contract(t, $AU_UNREQ).")
check "the compiled form writes \\mathit{\\detokenize{kept}}(\\mathrm{item}(x))" \
      '\cup\{\mathit{\detokenize{kept}}(\mathrm{item}(x))\}' "$(printf '%s' "$out" | squash)"
check "a contract with an item no agent role requires is not compiled, the fault named" \
      "as an argument of an atom, and no agent role requires" "$out"

# Environment predicates over agents (GSC a380dab): "A predicate other than an
# environment predicate (Appendix app:numbers) has traceable provenance in C if
# it belongs to such a set"; "A contract is syntactically grassroots if it has
# an unobstructed introductory act, the set of predicates occurring in it other
# than its environment predicates has traceable provenance, and it satisfies
# volition"; the appendix: "Provenance traces through none of its atoms,
# Volition takes no edge of a role graph from one".  GKK's schemas with note,
# whose guarding role Alice adds met(Alice, Bob), Bob a reading role named by
# nearby(Alice, Bob) at Alice, nearby an environment predicate; and meet, whose
# two guarding roles each require nearby of the other.
EB="${GKKT%]}"
NOTE_ENV="environment([nearby], $EB, sas(note, ['Alice', 'Bob'], ['Bob'], [atom(met, ['Alice', 'Bob'])], [atom(identity, ['Alice']), atom(nearby, ['Alice', 'Bob'])], true, ['Alice'])])"
NOTE_KNOWS="environment([nearby], $EB, sas(note, ['Alice', 'Bob'], ['Bob'], [atom(met, ['Alice', 'Bob'])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), atom(nearby, ['Alice', 'Bob'])], true, ['Alice'])])"
NOTE_PLAIN="$EB, sas(note, ['Alice', 'Bob'], ['Bob'], [atom(met, ['Alice', 'Bob'])], [atom(identity, ['Alice']), atom(nearby, ['Alice', 'Bob'])], true, ['Alice'])]"
MEET_ENV="environment([nearby], $EB, sas(meet, ['Alice', 'Bob'], [], [atom(met, ['Alice', 'Bob']), atom(met, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(nearby, ['Alice', 'Bob']), atom(identity, ['Bob']), atom(nearby, ['Bob', 'Alice'])], true, ['Alice', 'Bob'])])"
out=$(run "check($NOTE_ENV, V1)." "check($NOTE_KNOWS, V2)." "check($NOTE_PLAIN, V3)." "check($MEET_ENV, V4).")
check "an atom whose reading role only an environment atom names is untraceable: Provenance traces through no environment atom" \
      "V1 = not_grassroots([untraceable([met])])" "$out"
check "the same, an atom of knows naming the reading role: traceable" "V2 = syntactically_grassroots" "$out"
check "the same, nearby not an environment predicate: nearby, added by no schema and required by note, is not supplied, and the contract is refused (GSC, Section 3.2: a contract supplies what its acts require)" "V3 = malformed([unsupplied(note, nearby)])" "$out"
check "an environment predicate over agents, required at each guarding role, is not reported untraceable" "V4 = syntactically_grassroots" "$out"

# The search of an introduction with wards (wards/wards.glp, GLP dce4192, reported by Calculus #6, 2026-11-15): a mark that a role adds without iota is in no set M (def:kinds, clause 2), so it is left out before the sets are tried.  The instance of GnW with child for ward, nine more marks f1 to f9, each added by an act of a person, and two predicates pp and qq that no act adds, environment predicates of the instance since a contract supplies what its acts require (GSC, Section 3.2), which give every mark a guardianship candidate, is certified as the instance is, within the limit of run; the search over every set of the nine did not end within it.
FLAGS=""
for i in 1 2 3 4 5 6 7 8 9; do
  FLAGS="$FLAGS${FLAGS:+, }sas(flag$i, ['Alice'], [], [atom(f$i, ['Alice'])], [atom(identity, ['Alice']), atom(person, ['Alice']), not(atom(f$i, ['Alice']))], true, ['Alice'])"
done
NOTEPQ="sas(note, ['Alice', 'Bob'], [], [atom(met, ['Alice', 'Bob']), atom(met, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(person, ['Alice']), atom(knows, ['Alice', 'Bob']), atom(pp, ['Alice', 'Bob']), atom(identity, ['Bob']), atom(person, ['Bob']), atom(knows, ['Bob', 'Alice']), atom(qq, ['Bob', 'Alice'])], true, ['Alice', 'Bob'])"
out=$(run "instantiate($GNWP, $GNWB, environment([pp, qq], [$FLAGS, $NOTEPQ]), D), check(D?, V).")
check "an instance of GnW with nine marks no ward bears is certified with child its ward mark, the search leaving them out" \
      "V = syntactically_grassroots_with_wards(acquaint, [child], [guardianship(child, parenting, parent_of)]" "$out"
# Some schema adds each type in M (Definition Types, clause 2, GSC a3c95d9; Udi, 2026-11-15): rider, an environment predicate that no act adds and that ride requires at its reading role, is the type of no ward, though pp and qq, which no act adds, would give it a guardianship and no guarding role requires it.  Before the clause the search certified the instance with M = [child, rider] (as ORH's rider and driver were tried).
RIDE="sas(ride, ['Alice', 'Bob'], [], [atom(rode, ['Alice', 'Bob'])], [atom(identity, ['Alice']), atom(person, ['Alice']), atom(knows, ['Alice', 'Bob']), not(atom(rode, ['Alice', 'Bob'])), atom(identity, ['Bob']), atom(rider, ['Bob'])], true, ['Alice'])"
out=$(run "instantiate($GNWP, $GNWB, environment([pp, qq, rider], [$NOTEPQ, $RIDE]), D), check(D?, V).")
check "a type no act adds, an environment predicate, is no type of ward: the instance is certified with child alone" \
      "V = syntactically_grassroots_with_wards(acquaint, [child], [guardianship(child, parenting, parent_of)]" "$out"

# A signed term whose signer is no role of its schema (reported by Helper #1 for Calculus #6, 2026-11-15: check/2 failed, with no verdict): resign adds item(sgn(Item, Bob)) at Alice, Bob an agent variable holding no atom and no guard; the paper's Definition Speech-act schema has the signer an agent role, so the contract is malformed, the fault not_agent_role, and not_required as no role of the signer requires an atom with Item.
SGB="sas(establish, ['Alice'], [], [atom(identity, ['Alice'])], [not(atom(identity, ['Alice']))], true, ['Alice']), sas(acquaint, ['Alice', 'Bob'], [], [atom(knows, ['Alice', 'Bob']), atom(knows, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(identity, ['Bob'])], true, ['Alice', 'Bob']), sas(sign, ['Alice'], ['Item'], [atom(item, ['Alice', 'Item'])], [atom(identity, ['Alice']), not(atom(item, ['Alice', 'Item']))], true, ['Alice'])"
RESIGN="sas(resign, ['Alice', 'Bob'], ['Bob', 'Item'], [atom(item, ['Alice', sgn('Item', 'Bob')])], [atom(identity, ['Alice']), atom(item, ['Alice', 'Item'])], true, ['Alice'])"
out=$(run "check([$SGB], V1)." "check([$SGB, $RESIGN], V2).")
check "a contract whose items are signed by their role is certified" "V1 = syntactically_grassroots" "$out"
check "a signed term whose signer is no role of its schema is malformed, not a failure of check/2" \
      "V2 = malformed([signed(resign, 1, atom(item, [sgn('Item', 0)]), not_agent_role), signed(resign, 1, atom(item, [sgn('Item', 0)]), not_required)])" "$out"

# GKK, GSG and GnW as adopted from the Calculus (2026-11-15, GLP branch Calculus c475902): each NAME.glp is the full schemas, printed from NAME.txt by calculus/tools/adopt.py, and is certified.
AGKK=$(contract_term "$GLP_DIR/programs/gsc" GKK)
AGSG=$(contract_term "$GLP_DIR/programs/gsc" GSG)
AGNW=$(contract_term "$GLP_DIR/programs/gsc" GnW)
out=$(run "check($AGKK, V1)." "check($AGSG, V2)." "check($AGNW, V3).")
check "GKK as adopted is certified" "V1 = syntactically_grassroots" "$out"
check "GSG as adopted is certified" "V2 = syntactically_grassroots" "$out"
check "GnW as adopted is certified with wards, ward its mark, guardian and has_guardian its guardianship" \
      "V3 = syntactically_grassroots_with_wards(acquaint, [ward], [guardianship(ward, guardian, has_guardian)], [relay(ward_acquaint, ward(1, ward, no_guardian), free(2)), relay(wards_acquaint, ward(1, ward, no_guardian), ward(2, ward, no_guardian))], [identity, person])" "$out"

# GFP and GSN as adopted from the Calculus (2026-11-15, GLP branch Calculus c475902): each begins with the adopted GKK's schemas and is certified; an item and a message are speech acts with a name, a forwarded item is signed over, and a post is delivered once to each member.
AGFP=$(contract_term "$GLP_DIR/programs/gsc" GFP)
AGSN=$(contract_term "$GLP_DIR/programs/gsc" GSN)
check "GFP as adopted begins with the adopted GKK's schemas, knows reflexive" "${AGKK%])}" "$AGFP"
check "GSN as adopted begins with the adopted GKK's schemas, knows reflexive" "${AGKK%])}" "$AGSN"
check "GFP's forward adds the item signed over by the forwarder" "atom(item, ['Bob', sgn('Item', 'Alice')])" "$AGFP"
out=$(run "check($AGFP, V1)." "check($AGSN, V2).")
check "GFP as adopted is certified" "V1 = syntactically_grassroots" "$out"
check "GSN as adopted is certified" "V2 = syntactically_grassroots" "$out"

# A contract's term may declare its parameters, its environment predicates and its reflexive predicates together, parametric outermost, then environment, then reflexive (programs/self.glp, SDeclared and SBody; reported by GO #6 and Calculus #6, 2026-11-15: contract_named(gbank, environment([today], reflexive([knows], [...]))) did not type).  A file whose contract_named has such a term loads, the term is checked, and an instance of a parametric one keeps both declarations.
DECLF="$GLP_DIR/programs/gsc/zz_declared_fixture.glp"
printf 'procedure contract_named(Constant?, SDeclared).\ncontract_named(both, environment([today], reflexive([friend], %s))).\ncontract_named(all3, parametric([friend], environment([today], reflexive([friend], %s)))).\n' "$GSGT" "$GSGT" > "$DECLF"
DBOTH=$(term "$DECLF" both)
DALL3=$(term "$DECLF" all3)
rm -f "$DECLF"
check "a term declaring environment and reflexive predicates together is read from its file" "environment([today], reflexive([friend], [sas(establish, " "$DBOTH"
check "a parametric term declaring both is read from its file" "parametric([friend], environment([today], reflexive([friend], [sas(establish, " "$DALL3"
out=$(run "check($DBOTH, V1)." "instantiate($DALL3, [friend = pal], [], D), check(D?, V2)." "instantiate(parametric([friend], environment([today], $GSGT)), [friend = pal], [], E).")
check "a contract declaring both is certified" "V1 = syntactically_grassroots" "$out"
check "an instance of a parametric contract declaring both keeps both declarations" "D = environment([today], reflexive([pal], [sas(establish, " "$out"
check "and is certified" "V2 = syntactically_grassroots" "$out"
check "an instance of a parametric contract declaring environment predicates alone keeps them" "E = environment([today], [sas(establish, " "$out"

# A value variable over constants, const(X) (GSC #17, 2026-11-15; the appendix "Values in Speech-Act Schemas": "Which types the values have --- numbers, strings, dates --- is the realisation's; the contract is parametric in them, and a value variable of a schema has a type, which the schema's term form writes"; Section 3.2: "Speech-act schemas allow values of any type").  The adopted GKK with appoint, which adds role(Bob, Alice, Role) at Bob, Role the name of a role its appointers choose, and act_as, guarded by Bob, which requires role(Bob, Alice, val('Treasurer')): certified, the variable read as a value variable, num(X) in the atom and const(X) among the schema's variables, and printed by its name; written const(X) and num(X), or const(X) and real(X), or const(X) and as a multiplicity, it is of two types; it stands in an inequality of a constraint, and in an equality with a constant; in the matches of def:unobstructed it meets a constant value, so a schema of arity one adding tag(Alice, const('T')) supplies tag(Alice, val(member)) the introductory act requires, and one adding it at another's role blocks tag(Alice, val(banned)) the act forbids, where the same schemas written num('T') do neither; and a parametric contract's predicate is extended with a value argument of the type (extended(P, Q, [const])).
CKB="${GKKT%]}"
C_APPOINT="sas(appoint, ['Alice', 'Bob'], ['Role'], [atom(role, ['Bob', 'Alice', const('Role')])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(knows, ['Alice', 'Bob'])], true, ['Alice', 'Bob'])"
C_ACTAS="sas(act_as, ['Bob', 'Alice'], ['Alice'], [atom(acted, ['Bob', 'Alice'])], [atom(identity, ['Bob']), atom(knows, ['Bob', 'Alice']), atom(role, ['Bob', 'Alice', val('Treasurer')])], true, ['Bob'])"
c_two() { # c_two <type> ; appoint with Role written const(X) in one atom and <type>(X) in another
  printf '%s' "sas(appoint, ['Alice', 'Bob'], ['Role'], [atom(role, ['Bob', 'Alice', const('Role')]), atom(roled, ['Alice', 'Bob', $1('Role')])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(knows, ['Alice', 'Bob'])], true, ['Alice', 'Bob'])"
}
C_MULT="sas(appoint, ['Alice', 'Bob'], ['Role'], [times(const('Role'), atom(role, ['Bob', 'Alice']))], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(knows, ['Alice', 'Bob'])], true, ['Alice', 'Bob'])"
C_REAPPOINT="sas(reappoint, ['Alice', 'Bob'], ['Role', 'New'], [not(atom(role, ['Bob', 'Alice', const('Role')])), atom(role, ['Bob', 'Alice', const('New')])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(knows, ['Alice', 'Bob']), atom(role, ['Bob', 'Alice', const('Role')])], ne(const('Role'), const('New')), ['Alice', 'Bob'])"
C_TREASURE="sas(treasure, ['Alice', 'Bob'], ['Role'], [atom(treasurer, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(knows, ['Alice', 'Bob']), atom(role, ['Bob', 'Alice', const('Role')])], eq(const('Role'), val('Treasurer')), ['Alice', 'Bob'])"
out=$(run "check($CKB, $C_APPOINT, $C_ACTAS], V1)." "as_read($CKB, $C_APPOINT, $C_ACTAS], R)." \
          "check($CKB, $(c_two num)], V2)." "check($CKB, $(c_two real)], V3)." "check($CKB, $C_MULT], V4)." \
          "check($CKB, $C_APPOINT, $C_ACTAS, $C_REAPPOINT, $C_TREASURE], V5)." \
          "notation_contract($CKB, $C_APPOINT, $C_ACTAS, $C_REAPPOINT])." \
          "compile_schema_in(t, $CKB, $C_APPOINT, $C_ACTAS, $C_REAPPOINT], reappoint).")
check "a contract adding role with a variable over constants and requiring it with a constant is certified" "V1 = syntactically_grassroots" "$out"
check "the variable over constants is read as a value variable, const(X) among the schema's variables and num(X) in its atom" \
      "schema(appoint, ['Alice', 'Bob'], [const('Role')], [rs(guarded, [], [], [atom(identity, []), atom(knows, [role(2)])], []), rs(guarded, [atom(role, [role(1), num('Role')])], [], [atom(identity, [])], [])])" "$out"
check "the constant beside it is read as a constant value" "atom(role, [pvar('Alice'), val('Treasurer')])" "$out"
check "a variable written const(X) and num(X) is of two types" "V2 = malformed([value_type(appoint, 'Role')])" "$out"
check "a variable written const(X) and real(X) is of two types" "V3 = malformed([value_type(appoint, 'Role')])" "$out"
check "a variable written const(X) as a multiplicity is of two types" "V4 = malformed([value_type(appoint, 'Role')])" "$out"
check "variables over constants in an inequality of a constraint, and in an equality with a constant, are certified" "V5 = syntactically_grassroots" "$out"
check "the notation prints the variable over constants by its name" \
      "appoint:role(Bob,Alice,Role)<-identity(Alice),knows(Alice,Bob),identity(Bob)guardedbyAlice,Bob" "$(printf '%s' "$out" | sed 's/GLP>//' | squash)"
check "and the inequality of two" \
      "identity(Bob),role(Bob,Alice,Role),Role!=NewguardedbyAlice,Bob" "$(printf '%s' "$out" | sed 's/GLP>//' | squash)"
check "the compilation prints the variable over constants by its name" \
      'c'"'"'_{\Bob}:=(c_{\Bob}\setminus\{\mathit{\detokenize{role}}(\Alice,Role)\})\cup\{\mathit{\detokenize{role}}(\Alice,New)\}' "$(printf '%s' "$out" | sed 's/GLP>//' | squash)"
C_EST="sas(establish, ['Alice'], [], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Alice'])], [not(atom(identity, ['Alice']))], true, ['Alice'])"
c_supply() { # c_supply <type> ; acquaint requires tag(Alice, val(member)), which tag, of arity one, adds with a variable of the type
  printf '%s' "[$C_EST, sas(tag, ['Alice'], ['T'], [atom(tag, ['Alice', $1('T')])], [], true, ['Alice']), sas(acquaint, ['Alice', 'Bob'], [], [atom(knows, ['Alice', 'Bob']), atom(knows, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(tag, ['Alice', val(member)])], true, ['Alice', 'Bob'])]"
}
c_block() { # c_block <type> ; acquaint forbids tag(Alice, val(banned)), which tag adds at Alice with a variable of the type, at a binding with Carol anyone
  printf '%s' "[$C_EST, sas(acquaint, ['Alice', 'Bob'], [], [atom(knows, ['Alice', 'Bob']), atom(knows, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(identity, ['Bob']), not(atom(tag, ['Alice', val(banned)]))], true, ['Alice', 'Bob']), sas(tag, ['Carol', 'Alice'], ['T'], [atom(tag, ['Alice', $1('T')]), atom(tagged, ['Carol', 'Alice'])], [atom(identity, ['Carol']), atom(identity, ['Alice']), atom(knows, ['Carol', 'Alice'])], true, ['Carol', 'Alice'])]"
}
C_INTRO="[$C_EST, sas(tag, ['Alice'], ['T'], [atom(tag, ['Alice', const('T')])], [], true, ['Alice']), sas(acquaint, ['Alice', 'Bob'], ['T'], [atom(knows, ['Alice', 'Bob']), atom(knows, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(tag, ['Alice', const('T')])], true, ['Alice', 'Bob'])]"
out=$(run "check($(c_supply const), V1)." "check($(c_supply num), V2)." "check($(c_block const), V3)." "check($(c_block num), V4)." "check($C_INTRO, V5).")
check "a constant the introductory act requires is supplied by a schema of arity one adding it with a variable over constants" "V1 = syntactically_grassroots" "$out"
check "and not by one adding it with a variable over the whole numbers" \
      "V2 = not_grassroots([obstructed(acquaint, 1, atom(tag, [val(member)]), unobtainable)])" "$out"
check "a constant the introductory act forbids is blocked by a schema adding it with a variable over constants" \
      "V3 = not_grassroots([obstructed(acquaint, 1, atom(tag, [val(banned)]), blocked_by(tag, 2, atom(tag, [num('T')])))])" "$out"
check "and not by one adding it with a variable over the whole numbers" "V4 = syntactically_grassroots" "$out"
check "a variable over constants of the introductory act is a value its introduction chooses" "V5 = syntactically_grassroots" "$out"
GNWC="[ward = org, extended(guardian_of, officer_of, [const]), extended(guarded_by, officer, [const])]"
out=$(run "instance_faults($GNWP, $GNWC, F)." "instantiate($GNWP, $GNWC, [], D), check(D?, V)." "instantiate($GNWP, $GNWC, [], D).")
check "an instance of GnW with officers each holding a role, a variable over constants, has no fault" "F = []" "$out"
check "it is certified with wards, its guardianship the office" \
      "V = syntactically_grassroots_with_wards(acquaint, [org], [guardianship(org, officer_of, officer)]" "$out"
check "its atoms of the office carry the variable over constants" "atom(officer_of, ['Bob', 'Carol', const(iv" "$out"
# A contract supplies what its acts require (GSC, Section 3.2, the paragraph before Proposition Turing completeness): "the predicate of every atom that a role of a schema requires, the anchor of a quantifier among them, or that occurs in a safe formula of a body, is the predicate of an atom that some schema of the contract adds, an environment predicate, a predicate the contract declares reflexive (Section 8) or a parameter of it (Section 9) ... the checker refuses it".  GKK's three schemas with note(Alice), which adds noted(Alice) and requires besides identity one thing more: an atom of badge, which nothing adds, refused, unsupplied(note, badge); the same with badge an environment predicate, with an act award adding badge, with badge a parameter of the contract, and with self(Alice, Alice) required and self declared reflexive, each certified; a constant parameter val(badge) is no predicate; an atom forbidden is not required, a negated literal of the body, an atom negated in a safe formula of the body, under an odd number of its negations, and a negated literal of the conclusion of a quantified conjunct of the body, which a listed role forbids, alike (GSC #17, 2026-11-15: "occurs unnegated in a safe formula of a body"), an atom under two negations being unnegated; and a predicate only in a safe formula of the body, only the anchor of a quantifier of the body, and only the anchor of a quantified conjunct of the head, each refused, a conditional atom of a quantified conjunct of a head counting as added; the faults in the order of the schemas and of first occurrence, a predicate once a schema.
SUPK="sas(establish, ['Alice'], [], [atom(identity, ['Alice'])], [not(atom(identity, ['Alice']))], true, ['Alice']), sas(acquaint, ['Alice', 'Bob'], [], [atom(knows, ['Alice', 'Bob']), atom(knows, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(identity, ['Bob'])], true, ['Alice', 'Bob']), sas(introduce, ['Alice', 'Bob', 'Carol'], ['Carol'], [atom(knows, ['Bob', 'Carol'])], [atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), atom(knows, ['Alice', 'Carol']), atom(identity, ['Bob']), atom(knows, ['Bob', 'Alice'])], true, ['Alice', 'Bob'])"
supnote() { # supnote <body items after identity> [<head items after noted>] ; the act note
  echo "sas(note, ['Alice'], [], [atom(noted, ['Alice'])${2:+, $2}], [atom(identity, ['Alice']), $1], true, ['Alice'])"
}
SUPN=$(supnote "atom(badge, ['Alice'])")
SUPAWARD="sas(award, ['Alice'], [], [atom(badge, ['Alice'])], [atom(identity, ['Alice']), not(atom(badge, ['Alice']))], true, ['Alice'])"
SUPSELF=$(supnote "atom(self, ['Alice', 'Alice'])")
SUPTAG="sas(tag, ['Alice'], [x], [atom(tag, ['Alice', x])], [atom(identity, ['Alice']), not(atom(tag, ['Alice', x]))], true, ['Alice'])"
SUPSEEN="sas(look, ['Alice'], [x], [atom(looked, ['Alice'])], [atom(identity, ['Alice']), atom(seen, ['Alice', x])], true, ['Alice'])"
out=$(run "check([$SUPK], V0)." "check([$SUPK, $SUPN], V1)." "check(environment([badge], [$SUPK, $SUPN]), V2)." \
          "check([$SUPK, $SUPN, $SUPAWARD], V3)." "check([$SUPK, $SUPSELF], V4)." "check(reflexive([self], [$SUPK, $SUPSELF]), V5)." \
          "check(parametric([badge], [$SUPK, $SUPN]), V6)." "check(parametric([val(badge)], [$SUPK, $SUPN]), V7)." \
          "check([$SUPK, $(supnote "not(atom(badge, ['Alice']))")], V8)." \
          "check([$SUPK, $(supnote "or(atom(badge, ['Alice']), atom(knows, ['Alice', 'Alice']))")], V9)." \
          "check([$SUPK, $(supnote "exists([x], atom(tag, ['Alice', x]), true)")], V10)." \
          "check([$SUPK, $(supnote "atom(noted, ['Alice'])" "forall([x], atom(tag, ['Alice', x]), true, [atom(seen, ['Alice', x])])")], V11)." \
          "check([$SUPK, $SUPTAG, $(supnote "not(atom(noted, ['Alice']))" "forall([x], atom(tag, ['Alice', x]), true, [atom(seen, ['Alice', x])])"), $SUPSEEN], V12)." \
          "check([$SUPK, $SUPTAG, $SUPSEEN], V13)." \
          "check([$SUPK, $(supnote "and(not(atom(badge, ['Alice'])), atom(identity, ['Alice']))")], V15)." \
          "check([$SUPK, $(supnote "not(exists([x], atom(tag, ['Alice', x]), atom(badge, ['Alice'])))")], V16)." \
          "check([$SUPK, $(supnote "not(not(atom(badge, ['Alice'])))")], V17)." \
          "check([$SUPK, $SUPTAG, $(supnote "forall([x], atom(tag, ['Alice', x]), true, [not(atom(badge, [x]))])")], V18)." \
          "check([$SUPK, $SUPTAG, $(supnote "forall([x], atom(tag, ['Alice', x]), true, [atom(badge, [x])])")], V19)." \
          "check([$SUPK, $(supnote "atom(badge, ['Alice']), atom(pass, ['Alice']), atom(badge, ['Alice'])"), sas(more, ['Alice'], [], [atom(more, ['Alice'])], [atom(pass, ['Alice']), atom(ticket, ['Alice'])], true, ['Alice'])], V14).")
check "GKK's three schemas supply what they require" "V0 = syntactically_grassroots" "$out"
check "an act requiring an atom of a predicate nothing adds is refused, unsupplied(note, badge)" "V1 = malformed([unsupplied(note, badge)])" "$out"
check "the same with the predicate an environment predicate is certified" "V2 = syntactically_grassroots" "$out"
check "the same with an act adding the predicate is certified" "V3 = syntactically_grassroots" "$out"
check "a predicate required and added by nothing, not declared reflexive, is refused" "V4 = malformed([unsupplied(note, self)])" "$out"
check "the same declared reflexive is no fault" "V5 = syntactically_grassroots" "$out"
check "a predicate required and added by nothing, a parameter of a parametric contract, is no fault" "V6 = syntactically_grassroots" "$out"
check "a constant parameter of that name, val(badge), is no predicate, and the act is refused" "V7 = malformed([unsupplied(note, badge)])" "$out"
check "an atom forbidden, a negated literal of the body, is not required" "V8 = syntactically_grassroots" "$out"
check "an atom negated in a safe formula of a body is not required" "V15 = syntactically_grassroots" "$out"
check "nor is a quantifier negated there, its anchor and its condition" "V16 = syntactically_grassroots" "$out"
check "an atom under two negations is unnegated, and required" "V17 = malformed([unsupplied(note, badge)])" "$out"
check_not "what a listed role forbids, a negated literal of the conclusion of a quantified conjunct of the body, is not required" "unsupplied" "$(printf '%s\n' "$out" | grep -F 'V18 = ')"
check "what it requires there is" "V19 = malformed([unsupplied(note, badge)])" "$out"
check "a predicate only in a safe formula of a body, added by nothing, is refused" "V9 = malformed([unsupplied(note, badge)])" "$out"
check "a predicate only the anchor of a quantifier of a body, added by nothing, is refused" "V10 = malformed([unsupplied(note, tag)])" "$out"
check "a predicate only the anchor of a quantified conjunct of a head, added by nothing, is refused" "V11 = malformed([unsupplied(note, tag)])" "$out"
check_not "a conditional atom of a quantified conjunct of a head counts as added" "unsupplied" "$(printf '%s\n' "$out" | grep -F 'V12 = ')"
check "the conditional atom is what supplied it" "V13 = malformed([unsupplied(look, seen)])" "$out"
check "the faults are in the order of the schemas and of first occurrence, a predicate once a schema" \
      "V14 = malformed([unsupplied(note, badge), unsupplied(note, pass), unsupplied(more, pass), unsupplied(more, ticket)])" "$out"
out=$(run "compile_contract(t, [$SUPK, $SUPN]).")
check "a contract that does not supply what an act requires is not compiled, the fault named" \
      "requires an atom of" "$out"
out=$(run "compile_contract(t, environment([badge], [$SUPK, $SUPN]))." "compile_contract(t, parametric([badge], [$SUPK, $SUPN]))." \
          "compile_contract(t, environment([badge], reflexive([knows], [$SUPK, $SUPN])))." "compile_schema_in(t, environment([badge], [$SUPK, $SUPN]), note).")
check_not "compile_contract takes an environment predicate, a parameter and either around reflexive as supplying what an act requires, as check/2 does" \
      "requires an atom of" "$out"
check "a contract supplied by its environment is compiled" "begin{align" "$out"

# --- clause 1 of def:unobstructed: a schema of arity one forbidding another atom it adds
# Knowledge with the persons of the Calculus's item 29: acquaint requires
# person, which establish adds with identity, forbidding identity.  Clause 1
# admits establish for person: both have no arguments, no schema deletes or
# clears person, and every schema adding identity at a role adds person
# there.  A schema adding identity without person, or deleting person,
# leaves person unobtainable.
KPE="sas(establish, ['Alice'], [], [atom(identity, ['Alice']), atom(person, ['Alice'])], [not(atom(identity, ['Alice']))], true, ['Alice'])"
KPA="sas(acquaint, ['Alice', 'Bob'], [], [atom(knows, ['Alice', 'Bob']), atom(knows, ['Bob', 'Alice'])], [atom(person, ['Alice']), atom(person, ['Bob'])], true, ['Alice', 'Bob'])"
KPI="sas(introduce, ['Bob', 'Alice', 'Carol'], ['Carol'], [atom(knows, ['Bob', 'Carol'])], [atom(identity, ['Bob']), atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), atom(knows, ['Bob', 'Alice']), atom(knows, ['Alice', 'Carol'])], true, ['Alice', 'Bob'])"
KPX="sas(enter, ['Alice'], [], [atom(identity, ['Alice'])], [not(atom(identity, ['Alice']))], true, ['Alice'])"
KPR="sas(retire, ['Alice'], [], [not(atom(person, ['Alice']))], [atom(person, ['Alice'])], true, ['Alice'])"
out=$(run "check(reflexive([knows], [$KPE, $KPA, $KPI]), V1)." \
          "check(reflexive([knows], [$KPE, $KPA, $KPI, $KPX]), V2)." \
          "check(reflexive([knows], [$KPE, $KPA, $KPI, $KPR]), V3).")
check "person, added by establish with identity, which it forbids, is obtainable, by clause 1 of def:unobstructed" \
      "V1 = syntactically_grassroots" "$out"
check "a schema adding identity without person leaves person unobtainable" \
      "V2 = not_grassroots([obstructed(acquaint, 1, atom(person, []), unobtainable), obstructed(acquaint, 2, atom(person, []), unobtainable)])" "$out"
check "a schema deleting person leaves person unobtainable" \
      "V3 = not_grassroots([obstructed(acquaint, 1, atom(person, []), unobtainable), obstructed(acquaint, 2, atom(person, []), unobtainable)])" "$out"

# --- set variables (def:numbers and def:binding-numbers, the set variable;
# the Calculus's record, items 49 to 51): set(N) is the value variable N of a
# type Set(A), an atom with it standing for one atom per element of N, and
# size(N) its size |N|.  The conditions read N as a value variable over
# constants; Vars writes it set(N), an atom num(N).
SKE="sas(establish, ['Alice'], [], [atom(identity, ['Alice']), atom(person, ['Alice'])], [not(atom(identity, ['Alice']))], true, ['Alice'])"
SKA="sas(acquaint, ['Alice', 'Bob'], [], [atom(knows, ['Alice', 'Bob']), atom(knows, ['Bob', 'Alice'])], [atom(person, ['Alice']), atom(person, ['Bob'])], true, ['Alice', 'Bob'])"
SKI="sas(introduce, ['Bob', 'Alice', 'Carol'], ['Carol'], [atom(knows, ['Bob', 'Carol'])], [atom(identity, ['Bob']), atom(identity, ['Alice']), atom(knows, ['Alice', 'Bob']), atom(knows, ['Bob', 'Alice']), atom(knows, ['Alice', 'Carol'])], true, ['Alice', 'Bob'])"
SIS="sas(issue, ['Alice'], ['Type', 'N'], [atom(note, ['Alice', 'Alice', const('Type'), set('N')])], [atom(identity, ['Alice'])], true, ['Alice'])"
SPY="sas(pay, ['Alice', 'Bob', one('Carol', ['Alice', 'Bob'])], ['Carol', 'Type', 'N'], [not(atom(note, ['Alice', 'Carol', const('Type'), set('N')])), atom(note, ['Bob', 'Carol', const('Type'), set('N')]), atom(knows, ['Bob', 'Carol'])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(knows, ['Alice', 'Bob']), atom(note, ['Alice', 'Carol', const('Type'), set('N')])], true, ['Alice', 'Bob'])"
SPZ="sas(payn, ['Alice', 'Bob', one('Carol', ['Alice', 'Bob'])], ['Carol', 'Type', 'N', 'Sum'], [not(atom(note, ['Alice', 'Carol', const('Type'), set('N')])), atom(note, ['Bob', 'Carol', const('Type'), set('N')]), atom(knows, ['Bob', 'Carol'])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(knows, ['Alice', 'Bob']), atom(note, ['Alice', 'Carol', const('Type'), set('N')])], eq(size('N'), num('Sum')), ['Alice', 'Bob'])"
SPM="sas(paym, ['Alice', 'Bob', one('Carol', ['Alice', 'Bob'])], ['Carol', 'Type', 'N', 'M'], [not(atom(note, ['Alice', 'Carol', const('Type'), set('N')])), atom(note, ['Bob', 'Carol', const('Type'), set('N')]), atom(knows, ['Bob', 'Carol'])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(knows, ['Alice', 'Bob']), atom(note, ['Alice', 'Carol', const('Type'), set('M')])], true, ['Alice', 'Bob'])"
SPT="sas(payt, ['Alice', 'Bob'], ['N'], [atom(knows, ['Bob', 'Alice'])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(knows, ['Alice', 'Bob']), atom(token, ['Alice', set('N')]), times(num('N'), atom(mark, ['Alice']))], true, ['Alice', 'Bob'])"
SPC="sas(payc, ['Alice', 'Bob'], ['T', 'N'], [atom(knows, ['Bob', 'Alice']), atom(tag, ['Bob', const('T')])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(knows, ['Alice', 'Bob'])], eq(size('T'), num('N')), ['Alice', 'Bob'])"
SPD="sas(payd, ['Alice', 'Bob'], ['T'], [atom(knows, ['Bob', 'Alice']), atom(tag, ['Bob', const('T')]), atom(mark, ['Bob', set('T')])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(knows, ['Alice', 'Bob'])], true, ['Alice', 'Bob'])"
SBA="sas(acquaint, ['Alice', 'Bob'], ['B'], [atom(knows, ['Alice', 'Bob']), atom(knows, ['Bob', 'Alice'])], [atom(person, ['Alice']), atom(person, ['Bob']), atom(badge, ['Alice', set('B')])], true, ['Alice', 'Bob'])"
SBS="sas(badge, ['Alice'], ['X'], [atom(badge, ['Alice', const('X')])], [], true, ['Alice'])"
SBT="sas(badge, ['Alice'], ['X'], [atom(badge, ['Alice', set('X')])], [], true, ['Alice'])"
SG="reflexive([knows], [$SKE, $SKI, $SIS"
out=$(run "check($SG, $SKA, $SPY]), V1)." "check($SG, $SKA, $SPZ]), V2)." "check($SG, $SKA, $SPM]), V3)." \
          "check($SG, $SKA, $SPT]), V4)." "check($SG, $SKA, $SPC]), V5)." "check($SG, $SKA, $SPD]), V6)." \
          "check($SG, $SBA, $SBS]), V7)." "check($SG, $SBA, $SBT]), V8)." "check($SG, $SBA]), V9)." \
          "as_read($SG, $SKA, $SPZ]), R10)." "compile_schema_in(t, $SG, $SKA, $SPZ]), payn).")
check "a payment of a set of notes, required and deleted at the payer and added at the payee, is syntactically grassroots" "V1 = syntactically_grassroots" "$out"
check "a constraint on the size of the set is read, and no condition reads it" "V2 = syntactically_grassroots" "$out"
check "a set deleted is required with the same set variable" \
      "V3 = malformed([deleted_not_required(paym, 1, atom(note, [pvar('Carol'), num('Type'), num('N')]))])" "$out"
check "a set variable written as a multiplicity is of two types" "V4 = malformed([value_type(payt, 'N')])" "$out"
check "the size of a variable written const(X) is of two types" "V5 = malformed([value_type(payc, 'T')])" "$out"
check "a variable written set(X) and const(X) is of two types" "V6 = malformed([value_type(payd, 'T')])" "$out"
check "an atom of a set an introductory act requires is supplied by a schema of arity one adding one element" "V7 = syntactically_grassroots" "$out"
check "or adding a set" "V8 = syntactically_grassroots" "$out"
check "and is unsupplied where no schema adds it" "V9 = malformed([unsupplied(acquaint, badge)])" "$out"
check "the checker's form writes a set variable set(N) among the variables, num(N) in an atom, and its size fn(size, [num(N)])" \
      "nschema(payn, ['Alice', 'Bob', one('Carol', ['Alice', 'Bob'])], [pvar('Carol'), const('Type'), set('N'), num('Sum')], eq(fn(size, [num('N')]), num('Sum'))" "$out"
check "the compiler prints the size of a set |N|" "$(printf '|\nN\n|')" "$out"

# --- compound values (GSC, Def numbers and Def binding, branch
# compound-values-2026-11-25 46cbb4e; Calculus #11, 2026-11-25): a value
# f(t1, ..., tk) of a function symbol f, written val(f, [T1, ..., Tk]), each Ti
# a value, a value variable or a compound value; the reader writes it cmp(f,
# Args), a binding sends it to f(beta(t1), ..., beta(tk)), and it matches a
# value of the same f argument by argument.  A bond's note writes its
# maturity Day in the type, bond(Day).
SBI="sas(issue, ['Alice'], ['Day', 'N'], [atom(note, ['Alice', 'Alice', val(bond, [num('Day')]), set('N')])], [atom(identity, ['Alice'])], true, ['Alice'])"
SBP="sas(pay, ['Alice', 'Bob', one('Carol', ['Alice', 'Bob'])], ['Carol', 'Day', 'N'], [not(atom(note, ['Alice', 'Carol', val(bond, [num('Day')]), set('N')])), atom(note, ['Bob', 'Carol', val(bond, [num('Day')]), set('N')]), atom(knows, ['Bob', 'Carol'])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(knows, ['Alice', 'Bob']), atom(note, ['Alice', 'Carol', val(bond, [num('Day')]), set('N')])], true, ['Alice', 'Bob'])"
SBQ="sas(pay, ['Alice', 'Bob', one('Carol', ['Alice', 'Bob'])], ['Carol', 'N'], [not(atom(note, ['Alice', 'Carol', val(bond, ['Day']), set('N')])), atom(note, ['Bob', 'Carol', val(bond, ['Day']), set('N')]), atom(knows, ['Bob', 'Carol'])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(knows, ['Alice', 'Bob']), atom(note, ['Alice', 'Carol', val(bond, ['Day']), set('N')])], true, ['Alice', 'Bob'])"
SBG="reflexive([knows], [$SKE, $SKI, $SBI"
cgap_of() { gkk_with "sas(meet, ['Alice', 'Bob'], [x], [atom(met, ['Alice', 'Bob']), atom(met, ['Bob', 'Alice'])], [atom(identity, ['Alice']), not(atom(date, ['Alice', val(d, [num(x)])])), atom(identity, ['Bob'])], true, ['Alice', 'Bob']), sas(low, ['Alice'], [t], [atom(date, ['Alice', val($1, [num(t)])])], [atom(identity, ['Alice'])], true, ['Alice'])"; }
out=$(run "check($SBG, $SKA, $SBP]), V1)." "check($SBG, $SKA, $SBQ]), V2)." "as_read([$SBP], R3)." \
          "intro_acts($(cgap_of d), A)." "intro_acts($(cgap_of e), A)." \
          "compile_schema_in(t, $SBG, $SKA, $SBP]), pay).")
check "a payment of bonds, their maturity in the note's type bond(Day), is syntactically grassroots" "V1 = syntactically_grassroots" "$out"
check "a bare name in a compound value is a variable, refused where the head does not have it" "V2 = malformed([not_in_vars(pay, note)" "$out"
check "the reader writes val(bond, [num(Day)]) as the compound value cmp(bond, [num(Day)])" \
      "atom(note, [pvar('Carol'), cmp(bond, [num('Day')]), num('N')])" "$out"
check "date(d(t)) added at every t blocks date(d(x)): meet obstructed" "intro_act(meet, obstructed(" "$(printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^A = ' | sed -n 1p)"
check "date(e(t)) of another function symbol does not: meet unobstructed" "intro_act(meet, unobstructed)" "$(printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^A = ' | sed -n 2p)"
check "the compiler prints a compound value \\mathit{bond}(Day)" "$(printf '\\mathit{\nbond\n}(\nDay\n)')" "$out"
# A compound value is a value (Def numbers: f(v1, ..., vk) in V), so a value
# variable over constants, const(t), ranges over it too (Calculus #11 and
# vGLP #32, 2026-11-25: Notes' Type is a bond's bond(Day)): date(t) added at
# every constant t blocks date(d(x)); a whole t does not.
kgap_of() { gkk_with "sas(meet, ['Alice', 'Bob'], [x], [atom(met, ['Alice', 'Bob']), atom(met, ['Bob', 'Alice'])], [atom(identity, ['Alice']), not(atom(date, ['Alice', val(d, [num(x)])])), atom(identity, ['Bob'])], true, ['Alice', 'Bob']), sas(low, ['Alice'], [t], [atom(date, ['Alice', $1(t)])], [atom(identity, ['Alice'])], true, ['Alice'])"; }
out=$(run "intro_acts($(kgap_of const), A)." "intro_acts($(kgap_of num), A).")
check "a value variable over constants meets a compound value: meet obstructed" "intro_act(meet, obstructed(" "$(printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^A = ' | sed -n 1p)"
check "a whole value variable does not: meet unobstructed" "intro_act(meet, unobstructed)" "$(printf '%s\n' "$out" | sed -e 's/^\(GLP> \)*//' | grep '^A = ' | sed -n 2p)"
bond_notation=$(notation "$SBG, $SKA, $SBP])")
check "the notation prints a compound value bond(Day)" "bond(Day)" "$bond_notation"

# --- the Calculus's Definition "Syntax" on a term (syntax.glp, syntax/3) ----
SYE="sas(establish, ['Alice'], [], [atom(identity, ['Alice']), atom(person, ['Alice'])], [not(atom(identity, ['Alice']))], true, ['Alice'])"
SYP="atom(identity, ['Alice']), atom(identity, ['Bob']), atom(person, ['Alice']), atom(person, ['Bob'])"
SYA="sas(acquaint, ['Alice', 'Bob'], [], [atom(knows, ['Alice', 'Bob']), atom(knows, ['Bob', 'Alice'])], [$SYP], true, ['Alice', 'Bob'])"
SYF="sas(befriend, ['Alice', 'Bob'], [], [atom(friend, ['Alice', 'Bob']), atom(friend, ['Bob', 'Alice'])], [$SYP, atom(knows, ['Alice', 'Bob']), atom(knows, ['Bob', 'Alice'])], true, ['Alice', 'Bob'])"
SYC="sas(create, ['Wendy', 'Alice'], [], [atom(identity, ['Wendy']), atom(ward, ['Wendy']), atom(guardian, ['Alice', 'Wendy'])], [atom(identity, ['Alice']), atom(person, ['Alice']), not(atom(identity, ['Wendy']))], true, ['Alice'])"
SYI="sas(impose, ['Alice', 'Bob'], [], [atom(friend, ['Alice', 'Bob']), atom(friend, ['Bob', 'Alice'])], [$SYP], true, ['Alice'])"
SYR="sas(read, ['Alice', 'Bob'], [], [atom(seen, ['Alice'])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(knows, ['Alice', 'Bob'])], true, G)"
SYX="sas(ask, ['Alice', 'Bob'], [], [atom(asked, ['Alice']), atom(asked, ['Bob'])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(near, ['Alice', 'Bob'])], true, ['Alice'])"
SYL="sas(alone, ['Alice', 'Bob'], [], [atom(knows, ['Alice', 'Bob']), atom(seen, ['Bob'])], [$SYP], true, ['Alice', 'Bob'])"
SYA1="['Alice']"      # a variable, and no quote in the replacement: the bash of macOS, 3.2, keeps a backslash there (Code T50, 2026-12-29)
out=$(run "syntax([$SYE, $SYA], [], V1)." "syntax([$SYF], [], V2)." "syntax([$SYF], [[$SYE, $SYA]], V3)." \
          "syntax([$SYE, $SYA, $SYC], [], V4)." "syntax([$SYE, $SYA, $SYI], [], V5)." \
          "syntax([$SYE, $SYA, ${SYR/true, G/true, $SYA1}], [], V6)." "syntax([$SYE, $SYA, ${SYR/true, G/true, []}], [], V7)." \
          "syntax([$SYE, $SYA, $SYX], [], V8)." "syntax(environment([near], [$SYE, $SYA, $SYX]), [], V9)." "syntax([$SYE, $SYL], [], V10).")
check "syntax: Acquaint is introductory" "V1 = syntactically_grassroots" "$out"
check "syntax: Befriend, which requires knows, is not" "V2 = not_grassroots([no_introductory_act])" "$out"
check "syntax: a contract with it whose supercontract has Acquaint is syntactically grassroots" "V3 = syntactically_grassroots" "$out"
check "syntax: the ward that Create creates needs no guard of its own (W9)" "V4 = syntactically_grassroots" "$out"
check "syntax: Bob, whom Alice's act names nowhere in its body and does not create, has no guard (W9), and Alice is not given Bob (W7)" "V5 = not_grassroots([volition(impose, 1, 2), no_initiator(impose, [missing(1, [role(2)])])])" "$out"
check "syntax: with a guard, an agent may have no literal in the head" "V6 = syntactically_grassroots" "$out"
check "syntax: with no guard, each agent has one, and the act adds what the body has not (W5)" "V7 = not_grassroots([changes_nothing(read, 2), no_change(read)])" "$out"
check "syntax: a primitive body atom is an edge of the graph" "V8 = syntactically_grassroots" "$out"
check "syntax: a computable one is not" "V9 = not_grassroots([volition(ask, 1, 2), no_initiator(ask, [missing(1, [role(2)])])])" "$out"
check "syntax: an act whose head atom at Bob does not name Alice is not introductory" "V10 = not_grassroots([no_introductory_act])" "$out"

# compile_contract/4 compiles a contract on the verdict of syntax/3.
out=$(run "compile_contract(t, [$SYF], [[$SYE, $SYA]], V1)." "compile_contract(t, [$SYF], [], V2)." "compile_contract(t, [$SYE, $SYA, $SYC], [], V3).")
check "compile_contract/4: Befriend, with Acquaint in its supercontract, has the verdict of syntax/3" "V1 = syntactically_grassroots" "$out"
check "compile_contract/4: Befriend alone is refused" "V2 = not_grassroots([no_introductory_act])" "$out"
check "compile_contract/4: a contract that creates a ward has the verdict of syntax/3" "V3 = syntactically_grassroots" "$out"
check_eq "compile_contract/4 prints a display for each schema of the two, and none of the one refused" "4" "$(printf '%s' "$out" | grep -c 'begin{align')"
check_eq "compile_contract/4 prints the displays compile_contract/2 prints" \
         "$(run "compile_contract(t, [$SYE, $SYA])." | sed -e 's/^\(GLP> \)*//' | grep -v '^V = ')" \
         "$(run "compile_contract(t, [$SYE, $SYA], [], V)." | sed -e 's/^\(GLP> \)*//' | grep -v '^V = ')"
# W1, W4, W5, W7 and W8 at 48c7f75, and the declarations functional and derived
SYT="atom(identity, ['Alice'])"
SYB="atom(identity, ['Alice']), atom(identity, ['Bob']), atom(knows, ['Alice', 'Bob'])"
SYEA="$SYE, $SYA"
SYV1="sas(vote, ['Alice', 'Bob'], [n], [atom(voted, ['Alice', num(n)])], [$SYB], true, ['Alice'])"
SYV2="sas(tell, ['Alice', 'Bob', 'Carol'], [], [atom(told, ['Bob', 'Carol'])], [$SYB, atom(identity, ['Carol']), atom(knows, ['Bob', 'Carol'])], true, ['Alice'])"
SYV3="sas(rate, ['Alice', 'Bob'], [n, m], [atom(rated, ['Alice', num(n)])], [$SYB, atom(score, ['Alice', num(m)])], eq(num(n), plus(num(m), num(1))), [])"
SYV4="sas(count, ['Alice', 'Bob'], [n], [atom(asked, ['Alice']), atom(asked, ['Bob'])], [$SYB], ge(num(n), num(1)), [])"
SYV5="sas(date, ['Alice', 'Bob'], [d], [atom(dated, ['Alice', num(d)]), atom(dated, ['Bob', num(d)])], [$SYB, atom(today, ['Alice', num(d)]), not(atom(dated, ['Alice', '_'])) ], true, [])"
SYV6="sas(end, ['Alice', 'Bob'], [d], [not(atom(met, ['Alice', num(d)])), atom(ended, ['Bob'])], [$SYB, atom(met, ['Alice', num(d)])], true, [])"
SYV7="sas(renew, ['Alice', 'Bob'], [d, e], [not(atom(met, ['Alice', num(d)])), atom(met, ['Alice', num(e)]), atom(ended, ['Bob'])], [$SYB, atom(met, ['Alice', num(d)]), atom(next, ['Alice', num(e)])], true, [])"
SYV8="sas(note, ['Alice', 'Dave'], ['Dave'], [atom(noted, ['Alice', 'Dave'])], [$SYT, atom(near, ['Alice', 'Dave'])], true, ['Alice'])"
SYV9="sas(look, ['Alice'], [], [atom(noted, ['Alice'])], [$SYT, atom(near, ['Alice', '_'])], true, ['Alice'])"
SYVA="sas(put, ['Alice'], [], [atom(near, ['Alice'])], [$SYT], true, ['Alice'])"
SYVB="sas(judge, ['Alice'], [y, z], [atom(noted, ['Alice', z])], [$SYT, atom(item, ['Alice', y]), atom(judges, ['Alice', y, z]), not(atom(noted, ['Alice', z]))], true, [])"
SYVC="sas(most, ['Alice', 'Bob'], [v], [atom(chosen, ['Bob'])], [$SYB, not(atom(chosen, ['Bob']))], ge(cardinality(['X'], atom(vote, ['Alice', 'X']), true), num(v)), ['Alice'])"
SYVD="sas(most, ['Alice', 'Bob'], [v], [atom(chosen, ['Alice'])], [$SYB, not(atom(chosen, ['Alice']))], ge(cardinality(['X'], atom(vote, ['Bob', 'X']), true), num(v)), ['Alice'])"
SYVE="sas(two, ['Alice', 'Bob'], [d, e], [atom(paired, ['Alice']), atom(paired, ['Bob'])], [$SYB, atom(held, ['Alice', num(d)]), atom(held, ['Bob', num(e)]), not(atom(paired, ['Alice']))], eq(num(d), num(e)), [])"
SYCL="clause(beyond, ['X', 'Y'], [atom(points, ['X', 'Z']), atom(further, ['X', 'Z', 'Y'])])"
SYVF="sas(aim, ['Alice', 'Bob'], [], [atom(aimed, ['Alice', 'Bob'])], [$SYB, not(atom(beyond, ['Alice', 'Bob']))], true, ['Alice'])"
SYVG="sas(aim, ['Alice', 'Bob'], [], [atom(aimed, ['Alice', 'Bob'])], [$SYB, atom(beyond, ['Alice', '_'])], true, ['Alice'])"
SYVH="sas(aim, ['Alice', 'Bob'], [], [atom(aimed, ['Alice', 'Bob'])], [atom(identity, ['Alice']), atom(identity, ['Bob']), atom(beyond, ['Alice', 'Bob'])], true, ['Alice'])"
out=$(run "syntax([$SYEA, $SYV1], [], W1)." "syntax([$SYEA, $SYV2], [], W2)." "syntax([$SYEA, $SYV3], [], W3)." "syntax([$SYEA, $SYV4], [], W4)." \
          "syntax(environment([today], [$SYEA, $SYV5]), [], W5)." "syntax([$SYEA, $SYV6], [], W6)." "syntax([$SYEA, $SYV7], [], W7)." \
          "syntax(environment([near], [$SYEA, $SYV8]), [], W8)." "syntax(environment([near], [$SYEA, $SYV9]), [], W9)." "syntax(environment([near], [$SYEA, $SYVA]), [], W10)." \
          "syntax(environment([judges], [$SYEA, $SYVB]), [], W11)." "syntax(functional([judges], environment([judges], [$SYEA, $SYVB])), [], W12)." \
          "syntax([$SYEA, $SYVC], [], W13)." "syntax([$SYEA, $SYVD], [], W14)." "syntax([$SYEA, $SYVE], [], W15).")
check "syntax: a guard is given a value of the head (W7)" "W1 = syntactically_grassroots" "$out"
check "syntax: a guard is not given an agent that the body has at another role only (W7)" "W2 = not_grassroots([no_initiator(tell, [missing(1, [role(3)])])])" "$out"
check "syntax: with no guard an agent is given a sum of what it holds (W7), and an act with an agent that has no literal in the head fails W5" "W3 = not_grassroots([changes_nothing(rate, 2), no_change(rate)])" "$out"
check "syntax: with no guard, a value that no atom has is given to nobody (W7), and the act may change nothing (W5)" "W4 = not_grassroots([no_change(count), no_initiator(count, [missing(1, [num(n)]), missing(2, [role(1), num(n)])])])" "$out"
check "syntax: today is functional, and an atom that the body has not is new (W5)" "W5 = syntactically_grassroots" "$out"
check "syntax: an atom deleted and none added that has a common instance with it is a change (W5)" "W6 = syntactically_grassroots" "$out"
check "syntax: an atom deleted and one added that may be the same is none (W5)" "W7 = not_grassroots([no_change(renew)])" "$out"
check "syntax: an agent variable of the head is in a primitive atom of the body (W8)" "W8 = not_grassroots([no_initiator(note, [missing(1, [pvar('Dave')])]), no_provenance(note, 'Dave')])" "$out"
check "syntax: a computable atom has no anonymous variable (W4)" "W9 = not_grassroots([computable_wildcard(look, 1, atom(near, [any]))])" "$out"
check "syntax: the head has no computable atom (W1)" "W10 = not_grassroots([head_predicate(put, 1, atom(near, []))])" "$out"
check "syntax: a computed value of a predicate not declared functional is not given (W7)" "W11 = not_grassroots([no_initiator(judge, [missing(1, [svar(z)])])])" "$out"
check "syntax: that of one declared functional is" "W12 = syntactically_grassroots" "$out"
check "syntax: the bound of a count is given to the agent whose atoms are counted (W7)" "W13 = syntactically_grassroots" "$out"
check "syntax: and to no other" "W14 = not_grassroots([no_initiator(most, [missing(1, [num(v)])])])" "$out"
check "syntax: each of two equal variables gives the other (W7)" "W15 = syntactically_grassroots" "$out"
out=$(run "syntax(derived([$SYCL], environment([further], [$SYEA, $SYVF])), [], U1)." "syntax(derived([$SYCL], environment([further], [$SYEA, $SYVG])), [], U2)." \
          "syntax(derived([$SYCL], environment([further], [$SYEA, $SYVH])), [], U3)." \
          "syntax(derived([clause(beyond, ['X', 'X'], [atom(further, ['Y', 'X', '_'])])], environment([further], [$SYEA])), [], U4)." \
          "syntax(derived([clause(beyond, ['X', 'Y'], [atom(points, ['X', 'Y'])])], [$SYEA, $SYVG]), [], U5).")
check "syntax: a contract with a derived predicate" "U1 = syntactically_grassroots" "$out"
check "syntax: a derived atom has the anonymous variable only for a variable in a primitive atom of its clause (W4)" "U2 = not_grassroots([derived_wildcard(aim, 1, atom(beyond, [any]))])" "$out"
check "syntax: a derived atom is no primitive atom (W7, W9)" "U3 = not_grassroots([volition(aim, 1, 2), no_initiator(aim, [missing(1, [role(2)])])])" "$out"
check "syntax: the conditions of a clause" "U4 = not_grassroots([clause_repeated(beyond, 'X'), clause_agent(beyond, atom(further, ['Y', 'X', '_'])), clause_wildcard(beyond, atom(further, ['Y', 'X', '_'])), clause_unbound(beyond, 'Y')])" "$out"
check "syntax: the anonymous variable for one in a primitive atom of the clause (W4)" "U5 = syntactically_grassroots" "$out"

# W3 of a counted predicate, and W5 with an anonymous variable in the head, at 29b5f61
SYN="atom(identity, ['Alice']), atom(identity, ['Bob']), atom(identity, ['Carol']), atom(knows, ['Alice', 'Bob']), atom(knows, ['Alice', 'Carol'])"
SYZ="and(eq(size(s), num(n)), eq(size(t), num(m)))"
SYN1="sas(two_effects, ['Alice', 'Bob', 'Carol'], [k, s, n, t, m], [atom(coin, ['Bob', 'Carol', const(k), set(s)]), atom(coin, ['Bob', 'Carol', const(k), set(t)])], [$SYN], $SYZ, ['Alice'])"
SYN2="sas(two_kinds, ['Alice', 'Bob', 'Carol'], [s, n, t, m], [atom(coin, ['Bob', 'Carol', val(dollar), set(s)]), atom(coin, ['Bob', 'Carol', val(euro), set(t)])], [$SYN], $SYZ, ['Alice'])"
SYN3="sas(two_agents, ['Alice', 'Bob', 'Carol'], [k, s, n, t, m], [atom(coin, ['Bob', 'Alice', const(k), set(s)]), atom(coin, ['Carol', 'Alice', const(k), set(t)])], [$SYN], $SYZ, ['Alice'])"
SYN4="sas(two_issuers, ['Alice', 'Bob', 'Carol'], [k, s, n, t, m], [not(atom(coin, ['Alice', 'Bob', const(k), set(s)])), not(atom(coin, ['Alice', 'Carol', const(k), set(t)]))], [$SYN, atom(coin, ['Alice', 'Bob', const(k), set(s)]), atom(coin, ['Alice', 'Carol', const(k), set(t)])], $SYZ, ['Alice'])"
SYN5="sas(change, ['Alice', 'Bob', 'Carol'], [k, s, n, t, m], [not(atom(coin, ['Alice', 'Bob', const(k), set(s)])), atom(coin, ['Alice', 'Bob', const(k), set(t)])], [$SYN, atom(coin, ['Alice', 'Bob', const(k), set(s)])], $SYZ, ['Alice'])"
SYN6="sas(two_terms, ['Alice', 'Bob', 'Carol'], [k, s, n, t, m], [atom(coin, ['Bob', val(pair, [val(a), const(k)]), const(k), set(s)]), atom(coin, ['Bob', val(pair, [val(b), const(k)]), const(k), set(t)])], [$SYN], $SYZ, ['Alice'])"
SYN7="sas(two_places, ['Alice', 'Bob', 'Carol'], [k, s, n, t, m], [atom(coin, ['Bob', const(k), const(k), set(s)]), atom(coin, ['Bob', val(a), val(b), set(t)])], [$SYN], $SYZ, ['Alice'])"
out=$(run "syntax([$SYEA, $SYN1], [], N1)." "syntax([$SYEA, $SYN2], [], N2)." "syntax([$SYEA, $SYN3], [], N3)." "syntax([$SYEA, $SYN4], [], N4)." \
          "syntax([$SYEA, $SYN5], [], N5)." "syntax([$SYEA, $SYN6], [], N6)." "syntax([$SYEA, $SYN7], [], N7).")
check "syntax: an act pays an agent the coins of one kind in one effect (W3)" "N1 = not_grassroots([counted_twice(two_effects, 2, atom(coin, [role(3), num(k), num(s)]))])" "$out"
check "syntax: coins of two kinds are of two counts (W3)" "N2 = syntactically_grassroots" "$out"
check "syntax: so are those of two agents (W3)" "N3 = syntactically_grassroots" "$out"
check "syntax: two issuers may be one, so two ends of coins may be of one count (W3)" "N4 = not_grassroots([counted_twice(two_issuers, 1, atom(coin, [role(2), num(k), num(s)]))])" "$out"
check "syntax: an effect that ends coins and one that adds coins are no two of one sort (W3)" "N5 = syntactically_grassroots" "$out"
check "syntax: compound values with two different arguments have no common instance (W3)" "N6 = syntactically_grassroots" "$out"
check "syntax: one variable in two places has no common instance with two values (W3)" "N7 = syntactically_grassroots" "$out"
SYO1="sas(close, ['Alice', 'Bob'], [], [not(atom(met, ['Alice', '_'])), atom(met, ['Bob', val(a)])], [$SYB], true, [])"
SYO2="sas(close, ['Alice', 'Bob'], [], [not(atom(met, ['Alice', '_'])), atom(met, ['Bob', val(a)])], [$SYB, atom(met, ['Alice', '_'])], true, [])"
SYO3="sas(close, ['Alice', 'Bob'], [d], [not(atom(met, ['Alice', '_'])), atom(met, ['Alice', num(d)]), atom(met, ['Bob', val(a)])], [$SYB, atom(met, ['Alice', '_']), atom(next, ['Alice', num(d)])], true, [])"
SYO4="sas(close, ['Alice', 'Bob'], [d], [not(atom(met, ['Alice', '_'])), atom(met, ['Bob', val(a)])], [$SYB, atom(met, ['Alice', num(d)])], true, [])"
SYO5="sas(close, ['Alice', 'Bob'], [], [not(atom(met, ['Alice', '_'])), atom(seen, ['Alice'])], [$SYB], true, ['Alice'])"
SYO6="sas(forget, ['Alice'], [], [not(atom(met, ['Alice', '_']))], [$SYT], true, ['Alice'])"
out=$(run "syntax([$SYEA, $SYO1], [], O1)." "syntax([$SYEA, $SYO2], [], O2)." "syntax([$SYEA, $SYO3], [], O3)." "syntax([$SYEA, $SYO4], [], O4)." "syntax([$SYEA, $SYO5], [], O5)." "syntax([$SYEA, $SYO6], [], O6).")
check "syntax: an effect that ends any fact of a kind is no change where the body has none (W5)" "O1 = not_grassroots([no_change(close)])" "$out"
check "syntax: it is one where the body has the same atom (W5)" "O2 = syntactically_grassroots" "$out"
check "syntax: and none where the head adds an atom of that kind (W5)" "O3 = not_grassroots([no_change(close)])" "$out"
check "syntax: the atom of the body is the same, and no instance of it (W5)" "O4 = not_grassroots([no_change(close)])" "$out"
check "syntax: with a guard, the body need not have what an effect with any ends (W2)" "O5 = syntactically_grassroots" "$out"
check "syntax: an effect with any is a literal of the head, so a head may have it and no other" "O6 = syntactically_grassroots" "$out"
SYEND="sas(earn, ['Alice'], [s], [atom(coin, ['Alice', val(a), set(s)])], [$SYT], true, ['Alice'])"
SYEND2="sas(close, ['Alice', 'Bob'], [s], [not(atom(coin, ['Alice', '_', set(s)])), atom(met, ['Bob', val(a)])], [$SYB, atom(coin, ['Alice', '_', set(s)])], true, [])"
SYEND3="sas(close, ['Alice', 'Bob'], [s], [not(atom(coin, ['Alice', val(a), set(s)])), atom(met, ['Bob', val(a)])], [$SYB, atom(coin, ['Alice', val(a), set(s)])], true, [])"
SYEND4="sas(close, ['Alice', 'Bob'], [], [not(atom(coin, ['Alice', val(a), '_'])), atom(met, ['Bob', val(a)])], [$SYB, atom(coin, ['Alice', val(a), '_'])], true, [])"
SYEND5="sas(close, ['Alice', 'Bob'], [], [not(atom(met, ['Alice', 'Bob'])), atom(seen, ['Bob'])], [$SYB, atom(met, ['Alice', 'Bob'])], true, [])"
out=$(run "syntax(reflexive([met], [$SYEA, $SYO2]), [], P1)." "syntax([$SYEA, $SYEND2], [], P2)." "syntax([$SYEA, $SYEND3], [], P3)." "syntax([$SYEA, $SYEND, $SYEND4], [], P4)." "syntax(reflexive([met], [$SYEA, $SYEND5]), [], P5)." "syntax([$SYEA, $SYEND4], [], P6).")
check "syntax: an effect that ends any fact of a reflexive kind is no change (W5)" "P1 = not_grassroots([no_change(close)])" "$out"
check "syntax: nor is one that ends a number of coins of any kind (W5)" "P2 = not_grassroots([no_change(close)])" "$out"
check "syntax: one that ends a number of coins of one kind is (W5)" "P3 = syntactically_grassroots" "$out"
check "syntax: one that ends any number of coins is no change, coins being counted in another act (W5)" "P4 = not_grassroots([no_change(close)])" "$out"
check "syntax: one that ends a fact of a reflexive kind of two persons is (W5)" "P5 = syntactically_grassroots" "$out"
check "syntax: one that ends any fact of a kind that no act counts is (W5)" "P6 = syntactically_grassroots" "$out"

echo "=== $PASS passed, $FAIL failed ==="
[ "$FAIL" -eq 0 ]
