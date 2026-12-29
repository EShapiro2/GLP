#!/bin/bash
# A run of the cascade on a contract, recorded whole (claude.md "Code";
# Coordination 5.7, "The cascade"; Udi, 2026-10-17): from the contract's
# clauses and act schemas in its owner's directory through every tool of the
# cascade, each in this repository, to the canonical platform and its run.
#
#   bash cascade.sh <contract>            run, and write cascade/<NAME>/
#   bash cascade.sh <contract> --check    run into a scratch directory and compare
#                                         with cascade/<NAME>/
#   bash cascade.sh <contract> --record   run, write, and commit the record as one
#                                         commit tagged cascade/<NAME>/<date>
#                                         (a later run the same day: <date>-2, -3, ...)
#   bash cascade.sh <contract> <contract> ... [--check | --record]
#                                         the same on the composition of the
#                                         contracts, recorded in
#                                         cascade/<NAME>+<NAME>/ (vGLP 7c631b1,
#                                         Section 5.4, "The contract's words":
#                                         "The compiler takes one contract or
#                                         several"; compose.sh beside pragmas.sh)
#
# A contract's name and its owner are Udi's rulings, Coordination Appendix C,
# never read off a directory's name (Udi, 2026-10-18): a letter acronym NAME,
# which the checker takes in lower case, <contract>.  Each is two files the
# owner writes in its directory (claude.md "Code", the artefacts' discipline:
# GAI #5's task, Code_inbox.md 2026-10-20 12:38 UTC, Udi approving it, reported
# by GAI): NAME.txt, the contract, its lines beginning with % the meta-information
# and the rest the contract as the paper's box prints it; and NAME.glp, the act
# schemas in the term form programs/gsc reads, printed by
# contract_named(<contract>, C), the one source of the schemas.  vGLP keeps the
# plays with scripted persons for some, in directories under programs/vglp/cva/
# that keep their names, and an owner keeps them for its own, beside its
# program:
#
#   <contract>  NAME  owner       files in                  plays in
#   gkk         GKK   GSC         programs/gsc              programs/apps/gkk (GSC's, the app's plays)
#   gfp         GFP   GSC         programs/gsc              ---
#   gpd         GPD   GSA         programs/social/graph     ---
#   gas         GAS   GSA         programs/social/graph     ---
#   grv         GRV   GSA         programs/examples/rendezvous ---
#   gsv         GSV   GSA         programs/examples/rendezvous ---
#   gds         GDS   GSA         programs/examples/rendezvous ---
#   gpe         GPE   GSA         programs/social/graph     ---
#   gsg         GSG   GSC         programs/gsc              social_graph
#   gsn         GSN   GSC         programs/gsc              social_network
#   gnw         GnW   GSC         programs/gsc              ---
#   gsnp        GSNP  GAI         programs/gai              ---
#   gc, coins   Coins Currencies  programs/currencies/coins currency
#   gb, bonds   Bonds Currencies  programs/currencies/bonds ---
#   cssn        CSSN  CSSN        programs/cssn             programs/cssn (CSSN's, the village)
#   gsnw        GSNW  CSSN        programs/cssn             ---
#   gfwc        GFWC  GFWC        programs/federation       ---
#   gai         GAI   GAI         programs/gai              ---
#   gff         GFF   GFF         programs/gff              programs/apps/gff (GFF's, the app's plays)
#   agora       Agora Currencies  programs/currencies/agora ---
#   gdo         GDO   GRH         programs/lbm              ---
#   dgc         DGC   Currencies  programs/currencies/sovereign ---
#   gcc         GCC   Currencies  programs/currencies/gcc   ---
#   gdc         GDC   Currencies  programs/currencies/gdc   ---
#   gra         GRA   GRH         programs/lbm              ---
#   cb          CB    GO          programs/go               ---
#   cmb         CMB   GO          programs/go               ---
#   cnc         CnC   GO          programs/go               ---
#   gan         GAN   GO          programs/go               ---
#   gbcc        GBCC  GO          programs/go               ---
#   gbank       GBank GO          programs/go               ---
#   gcoop       GCoop GO          programs/go               ---
#   gcorp       GCorp GO          programs/go               ---
#   gdao        GDAO  GO          programs/go               ---
#   gldao       GLDAO GO          programs/go               ---
#   gng         GNG   GO          programs/go               ---
#   gnl         GNL   GO          programs/go               ---
#   gnm         GNM   GO          programs/go               ---
#   gno         GNO   GO          programs/go               ---
#   go          GO    GO          programs/go               ---
#   mcs         MCS   GO          programs/go               ---
#   orh         ORH   GO          programs/go               ---
#   sc          SC    GO          programs/go               ---
#   scb         SCB   GO          programs/go               ---
#   spllc       SPLLC GO          programs/go               ---
#   tc          TC    GO          programs/go               ---
#   wc          WC    GO          programs/go               ---
#   gdo_lb      GDO-LB GRH        programs/lbm              ---
#   gra_ss      GRA-SS GRH        programs/lbm              ---
#   sgsg        SGSG  SPM         programs/social/spm       ---
#   gff_ps      GFF-PS GFF        programs/gff              ---
#   gff_fr      GFF-FR GFF        programs/gff              ---
#   gff_fr_bc   GFF-FR-BC GFF     programs/gff              ---
#   gd          GD    GGGA        programs/ggga             ---
#   gd_s        GD-S  GGGA        programs/ggga             ---
#   gdo_l       GDO-L GFF         programs/gff              ---
#   dao         DAO   GCE         programs/gce/dao          ---
#   ldao        LDAO  GCE         programs/gce/ldao         ---
#   fdao        FDAO  GCE         programs/gce/fdao         ---
#   rec         Rec   GCE         programs/gce/rec          ---
#   stay        Stay  GCE         programs/gce/stay         ---
#   lib         Lib   GCE         programs/gce/lib          ---
#   joint       Joint GCE         programs/gce/joint        ---
#
# The steps, and the artefacts written to cascade/<NAME>/ at the repository
# root --- outside programs/, since every .glp and .vglp under a program's
# directory is a module of that program to the linker and to :emit, and a
# record is not a program:
#   1. NAME.txt and NAME.glp, copied as they stand at the run.
#   2. schemas.txt: the act schemas in GSC's notation (GSC, Definition "Act
#      schema", def:schema and Appendix D's definition:schema), printed from
#      the term by programs/gsc's notation_contract/1.
#   3. verdict.txt: the checker's verdict on the schemas, programs/gsc's
#      syntax/3 (the Calculus, Definition Syntax), or, for a composition and
#      for a contract not adopted, check/2 (GSC).
#   4. vmat.tex: the VMAT form, the volition-guarded multiagent atomic
#      transactions each schema compiles to, as programs/gsc's
#      compile_contract/4 prints them (GSC, Section 5.2; Section 8's worked
#      box), or its line saying why the contract is not compiled.
#   5. platform.vglp: the canonical CVA platform, as programs/vglp/cva/compiler's
#      compile/5 prints it (vGLP, Section 5.4, Definition "Compilation of the
#      Canonical Platform"), with the contract's pragmas, the words its app
#      shows, read from NAME.txt and from the NAME.txt of the contracts it
#      extends by programs/vglp/cva/compiler/pragmas.sh, each act the schema
#      its button names (vGLP, Section 5.4, "The contract's words"; GSC,
#      Section 2), or its lines saying why it is not compiled.
#   6. platform.glp: the platform compiled to GLP by the canonical compilation,
#      as the REPL's :emit writes it (vGLP, Definition "Canonical Compilation");
#      and interface.glp beside it, the platform's interface in sGLP's term
#      form, its types and volitional declarations as platform.vglp has them
#      and compiled(P, N) of each procedure of platform.glp, as
#      programs/sglp/cva/interface.sh prints them, the interface an owner's
#      simulation of the platform under sGLP is transformed against
#      (programs/sglp/transform.sh --interface; sGLP's task of 2026-10-18
#      20:50 UTC, item 1).
#   7. run.log: the run of the platform with scripted persons, the plays vGLP
#      or the owner keeps for it, each play's logs as the REPL prints
#      them; the plays run the platform.vglp committed there, which the run
#      requires to be the one this script printed.
# and manifest.md, the index of the directory, naming the contract, its owner,
# the paper's repository and commit, the GLP commit the tools were at, and
# what each step gave.
#
# A contract its owner has adopted from the Calculus (claude.md "Code", "The
# record of a contract adopted from the Calculus", Coordination #16,
# 2026-11-15; calculus/README.md, "Adopting a contract") is known by its
# NAME.txt having a line "Logic pragmas": the owner's % lines, the contract, the
# line "Logic pragmas" and its Logic pragmas, and where it has them the line
# "Interface pragmas" and its Interface pragmas.  Its NAME.glp is printed by
# calculus/tools/adopt.py NAME, contract_named(<contract>, Term), Term the full
# schemas, complete in itself.  Its record differs from the one above in step 2
# and adds four artefacts:
#   1. NAME.txt and NAME.glp, copied as they stand at the run; NAME.glp must be
#      what adopt.py prints from the NAME.txt beside it, its term the term.glp.txt
#      adopt.py prints, so that term.glp.txt is not kept beside it.
#   2. schemas.txt, full-contract.txt, full-pragmas.txt, flat.txt and
#      full-schemas.txt: as calculus/tools/adopt.py NAME prints them, run here on
#      a scratch copy of the adopted files (adopt.py --paths) so that it writes
#      nothing in the repository; notation_contract/1 is not run.
#   3 to 7 as above, on NAME.glp's term, the full schemas, with no other
#      contract's schemas added.
#
# A step that gives nothing --- a contract the checker refuses is not compiled,
# an uncompiled platform has no .glp and no run, a platform with no plays has no
# run --- writes no artefact for it, and the manifest says so; the script
# records what the tools print and bypasses nothing.  Exits 0 when every step
# ran and, with --check, every artefact in place is what the tools print now;
# 1 otherwise, the differing file or the failed step named; 2 on a bad
# argument or a contract with no NAME.txt or NAME.glp.  With --check, an
# artefact in the record that the run does not make, or one the run makes that
# the record lacks, is not as printed.
#
# TRANSITION (GAI #5's task, Code_inbox.md 2026-10-20 12:38 UTC, "Order"): an
# owner converts NAME.md to NAME.txt once this script reads the .txt; until
# then the script reads NAME.md where there is no NAME.txt and copies it into
# the record as NAME.md.  The fallback goes when the last owner has converted:
# the lines marked TRANSITION below.
#
# The suite's Section CAS runs --check on every recorded contract.

set -u
GLP_DIR="$(cd "$(dirname "$0")" && pwd)"
RT="$GLP_DIR/glp_runtime"

usage() { echo "usage: cascade.sh <contract> [<contract> ...] [--check | --record | --schemas]" >&2; exit 2; }
[ $# -ge 1 ] || usage
MODE=write
case "${!#}" in --check|--record|--schemas) MODE="${!#}"; set -- "${@:1:$#-1}" ;; esac
[ $# -ge 1 ] || usage
NAMES=("$@")
# A row's key is the contract's row and atom of calculus/NAMES.txt, its file name in lower case, a hyphen an underscore; FILE is its file name (the renaming of 2026-11-16, Udi).

# lookup <contract>: its NAME.txt and NAME.glp's name, FILE, its owner's
# directory, OWNER, its paper, PAPER, and its plays, PLAYDIR, PLAYAT and
# PLAYLIMIT.
lookup() {
PLAYAT=""          # the owner's plays, a directory of the repository, where it keeps them
PLAYLIMIT=600000   # the reductions the plays' REPL session may take
case "$1" in
    forwarding) FILE=Forwarding;  OWNER="programs/gsc";              PAPER="/Users/udi/Grassroots/GSC";  PLAYDIR="" ;;   # GSC's, extends GSG (GSC #13, 2026-11-07)
    programs) FILE=Programs;  OWNER="programs/social/graph";      PAPER="/Users/udi/Grassroots/GSA";  PLAYDIR="" ;;   # GSA's, extends GFP (GSA #2, 2026-11-07)
    appstore) FILE=AppStore;  OWNER="programs/social/graph";      PAPER="/Users/udi/Grassroots/GSA";  PLAYDIR="" ;;   # GSA's, extends GPD (GSA #2, 2026-11-07)
    rendezvous) FILE=Rendezvous;  OWNER="programs/examples/rendezvous"; PAPER="/Users/udi/Grassroots/GNA";  PLAYDIR="" ;;   # GSA's (GNA), extends GSV (GSA #2, 2026-11-07; on GSV, GSA #3, 2026-11-10)
    relay) FILE=Relay;  OWNER="programs/examples/rendezvous"; PAPER="/Users/udi/Grassroots/GNA";  PLAYDIR="" ;;   # GNA's, its name and owner approved by Udi (2026-12-13 05:33 UTC, PR 240)
    services) FILE=Services;  OWNER="programs/examples/rendezvous"; PAPER="/Users/udi/Grassroots/GNA";  PLAYDIR="" ;;   # GSA's (GNA), instantiates GnW (GSA #3, 2026-11-10)
    directory) FILE=Directory;  OWNER="programs/examples/rendezvous"; PAPER="/Users/udi/Grassroots/GNA";  PLAYDIR="" ;;   # GSA's (GNA), extends GSV (GSA #2, 2026-11-08; on GSV, GSA #3, 2026-11-10)
    encounters) FILE=Encounters;  OWNER="programs/social/graph";      PAPER="/Users/udi/Grassroots/GSA";  PLAYDIR="" ;;   # GSA's, extends GKK (GSA #2, 2026-11-07)
    knowledge) FILE=Knowledge;  OWNER="programs/gsc";              PAPER="/Users/udi/Grassroots/GSC";  PLAYDIR=""
          PLAYAT="programs/apps/gkk" ;;
    friendship) FILE=Friendship;  OWNER="programs/gsc";              PAPER="/Users/udi/Grassroots/GSC";  PLAYDIR="social_graph" ;;
    groups) FILE=Groups;  OWNER="programs/gsc";              PAPER="/Users/udi/Grassroots/GSC";  PLAYDIR="social_network"
          PLAYLIMIT=6000000 ;;   # the standing approvals' Requests take GSN's play past 600000 (vGLP f0acbc1; Code #12, 2026-10-20)
    guardians) FILE=Guardians;  OWNER="programs/gsc";              PAPER="/Users/udi/Grassroots/GSC";  PLAYDIR="" ;;   # GSC's, amends GSG (Udi, 2026-11-10, to GSC #14; GAI's programs/gai until 6415bff0)
    provenance_groups) FILE=Provenance-Groups; OWNER="programs/gai";              PAPER="/Users/udi/Grassroots/GAI";  PLAYDIR="" ;;
    coins) FILE=Coins; OWNER="programs/currencies/coins"; PAPER="/Users/udi/Grassroots/GC";   PLAYDIR="currency" ;;
    bonds) FILE=Bonds; OWNER="programs/currencies/bonds"; PAPER="/Users/udi/Grassroots/GB";   PLAYDIR="" ;;
    warded_groups) FILE=Warded-Groups; OWNER="programs/cssn";             PAPER="/Users/udi/Grassroots/CSSN"; PLAYDIR="" ;;   # CSSN's, parametric, the base CSSN instantiates (Udi, 2026-11-10, to GSC #14 and CSSN #14, its % Owner line)
    children) FILE=Children; OWNER="programs/cssn";             PAPER="/Users/udi/Grassroots/CSSN"; PLAYDIR=""
          PLAYAT="programs/cssn"; PLAYLIMIT=100000000 ;;
    gfwc) FILE=GFWC; OWNER="programs/federation";       PAPER="/Users/udi/Grassroots/GFWC"; PLAYDIR="" ;;
    ai_agents) FILE=AI-Agents;  OWNER="programs/gai";              PAPER="/Users/udi/Grassroots/GAI";  PLAYDIR="" ;;
    feeds) FILE=Feeds;  OWNER="programs/gff";              PAPER="/Users/udi/Grassroots/GFF";  PLAYDIR=""
          PLAYAT="programs/apps/gff"; PLAYLIMIT=30000000 ;;   # the five persons' play, the same limit as Section APPS's
    agora) FILE=Agora; OWNER="programs/currencies/agora"; PAPER="";                           PLAYDIR="" ;;
    overlay) FILE=Overlay;  OWNER="programs/lbm";              PAPER="/Users/udi/Grassroots/GRH";  PLAYDIR="" ;;
    denominated_currencies) FILE=Denominated-Currencies;  OWNER="programs/currencies/sovereign"; PAPER="/Users/udi/Grassroots/SGC"; PLAYDIR="" ;;
    community_bank) FILE=Community-Bank;  OWNER="programs/currencies/gcc";   PAPER="/Users/udi/Grassroots/GCC";  PLAYDIR="" ;;
    denominated_coins) FILE=Denominated-Coins;  OWNER="programs/currencies/gdc";   PAPER="/Users/udi/Grassroots/GCC";  PLAYDIR="" ;;
    auction) FILE=Auction;  OWNER="programs/lbm";              PAPER="/Users/udi/Grassroots/GRH";  PLAYDIR="" ;;
    short_feeds) FILE=Short-Feeds; OWNER="programs/gff";             PAPER="/Users/udi/Grassroots/GFF";  PLAYDIR="" ;;
    resilient_feeds) FILE=Resilient-Feeds; OWNER="programs/gff";             PAPER="/Users/udi/Grassroots/GFF";  PLAYDIR="" ;;
    backchannel_feeds) FILE=Backchannel-Feeds; OWNER="programs/gff";       PAPER="/Users/udi/Grassroots/GFF";  PLAYDIR="" ;;   # GFF's, extends GFF-FR (Udi, 2026-11-07; GFF #3)
    distrust) FILE=Distrust;   OWNER="programs/ggga";             PAPER="/Users/udi/Grassroots/SRC";  PLAYDIR="" ;;   # SRC, a paper of the GGGA project, prints GD (Udi, 2026-11-05; GGGA #3)
    separating_distrust) FILE=Separating-Distrust; OWNER="programs/ggga";             PAPER="/Users/udi/Grassroots/SRC";  PLAYDIR="" ;;
    labelled_overlay) FILE=Labelled-Overlay; OWNER="programs/gff";            PAPER="/Users/udi/Grassroots/GFF";  PLAYDIR="" ;;   # GFF's, extends GDO (Udi, 2026-11-05; GFF #3)
    dao) FILE=DAO;  OWNER="programs/gce/dao";         PAPER="";                            PLAYDIR="" ;;   # Nimrod Talmon's example contract, extends GKK (pull request 9; GCE, Grassroots Contract Examples, Nimrod Talmon's: Udi, 2026-11-09)
    liquid_dao) FILE=Liquid-DAO; OWNER="programs/gce/ldao";        PAPER="";                            PLAYDIR="" ;;   # Nimrod Talmon's example contract, extends DAO (pull request 9; GCE, Grassroots Contract Examples, Nimrod Talmon's: Udi, 2026-11-09)
    funded_dao) FILE=Funded-DAO; OWNER="programs/gce/fdao";        PAPER="";                            PLAYDIR="" ;;   # Nimrod Talmon's example contract, extends DAO and GB (pull request 9; GCE, Grassroots Contract Examples, Nimrod Talmon's: Udi, 2026-11-09)
    recommendations) FILE=Recommendations;  OWNER="programs/gce/rec";         PAPER="";                            PLAYDIR="" ;;   # Nimrod Talmon's example contract, extends GKK (pull request 9; GCE, Grassroots Contract Examples, Nimrod Talmon's: Udi, 2026-11-09)
    stays) FILE=Stays; OWNER="programs/gce/stay";        PAPER="";                            PLAYDIR="" ;;   # Nimrod Talmon's example contract, extends GB (pull request 9; GCE, Grassroots Contract Examples, Nimrod Talmon's: Udi, 2026-11-09)
    library) FILE=Library;  OWNER="programs/gce/lib";         PAPER="";                            PLAYDIR="" ;;   # Nimrod Talmon's example contract, extends GB (pull request 9; GCE, Grassroots Contract Examples, Nimrod Talmon's: Udi, 2026-11-09)
    joint_accounts) FILE=Joint-Accounts; OWNER="programs/gce/joint";       PAPER="";                            PLAYDIR="" ;;   # Nimrod Talmon's example contract, extends GC (pull request 9; GCE, Grassroots Contract Examples, Nimrod Talmon's: Udi, 2026-11-09)
    commercial_bank) FILE=Commercial-Bank; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;   # GO's twenty-three, each its % Owner line's (Udi, 2026-11-09, to GO #3); rows added 2026-11-12, the contracts having been checked and never recorded (Udi, 2026-11-12, to Code #28); Community Bank deleted 2026-11-24 (Udi)
    consumers_cooperative) FILE=Consumers-Cooperative; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;
    ads) FILE=Ads; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;
    backed_community_bank) FILE=Backed-Community-Bank; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;
    bank) FILE=Bank; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;
    cooperative) FILE=Cooperative; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;
    corporation) FILE=Corporation; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;
    cooperative_dao) FILE=Cooperative-DAO; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;
    liquid_cooperative) FILE=Liquid-Cooperative; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="liquid_cooperative"; PLAYLIMIT=90000000 ;;   # GO's plays of the delegated Join (GO #17, Grassroots-Audit #63)
    gigs) FILE=Gigs; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;
    lodging) FILE=Lodging; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;
    community_market) FILE=Community-Market; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;
    community_network) FILE=Community-Network; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;
    organisation) FILE=Organisation; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="organisation" ;;
    mutual_credit) FILE=Mutual-Credit; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;
    rides) FILE=Rides; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;
    notes) FILE=Notes; OWNER="programs/gsc"; PAPER="/Users/udi/Grassroots/GSC"; PLAYDIR="" ;;   # the notes, GSC's (the Calculus's publication of 2026-11-16)
    app) FILE=App; OWNER="programs/social/graph"; PAPER=""; PLAYDIR="" ;;   # GSA's (the Calculus's publication of 2026-11-16)
    constitution) FILE=Constitution; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;   # GO's (the Calculus's publication of 2026-11-16)
    shares) FILE=Shares; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;   # the shares, GO's (the Calculus's publication of 2026-11-16)
    shareholding_corporation) FILE=Shareholding-Corporation; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;
    central_bank) FILE=Central-Bank; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;
    single_person_company) FILE=Single-Person-Company; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="single_person_company" ;;
    trading_company) FILE=Trading-Company; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;
    workers_cooperative) FILE=Workers-Cooperative; OWNER="programs/go"; PAPER="/Users/udi/Grassroots/GO"; PLAYDIR="" ;;
    local_overlay) FILE=Local-Overlay; OWNER="programs/lbm"; PAPER="/Users/udi/Grassroots/GRH"; PLAYDIR="" ;;
    second_score_auction) FILE=Second-Score-Auction; OWNER="programs/lbm"; PAPER="/Users/udi/Grassroots/GRH"; PLAYDIR="" ;;
    secure_friendship) FILE=Secure-Friendship; OWNER="programs/social/spm"; PAPER="/Users/udi/Grassroots/SPM"; PLAYDIR="secure_friendship"; PLAYLIMIT=200000000 ;;   # SPM's, adopted from the Calculus (SPM #1, 2026-11-15); its play, play_replace (SPM #2, 2026-11-21)
    *) # A contract with no row yet: its file name from the key, each word capitalised and joined by a hyphen, found once under programs/ (Code, 2026-11-18, for the contracts not yet given a row).
       FILE=$(awk -F' [|] ' -v k="$1" '$4 == k { print $3; exit }' "$GLP_DIR/calculus/NAMES.txt" 2>/dev/null)   # the file name of NAMES.txt's row, "Lost-and-Found" for lost_and_found
       [ -n "$FILE" ] || FILE=$(echo "$1" | awk -F_ '{for(i=1;i<=NF;i++) $i=toupper(substr($i,1,1)) substr($i,2); print}' OFS=-)
       FOUND=$(cd "$GLP_DIR" && find programs -name "$FILE.txt" -not -path '*/cascade_emit/*' | head -2)
       if [ -n "$FOUND" ] && [ "$(echo "$FOUND" | wc -l)" -eq 1 ]; then
           OWNER=$(dirname "$FOUND"); PAPER=""; PLAYDIR=""
           return
       fi
       echo "cascade.sh: no contract named $1; the names are forwarding programs appstore rendezvous services directory encounters knowledge friendship groups guardians provenance_groups coins bonds warded_groups children gfwc ai_agents feeds agora overlay denominated_currencies denominated_coins auction short_feeds resilient_feeds backchannel_feeds distrust separating_distrust labelled_overlay dao liquid_dao funded_dao recommendations stays library joint_accounts community_bank commercial_bank consumers_cooperative ads backed_community_bank bank cooperative corporation cooperative_dao liquid_cooperative gigs lodging community_market community_network organisation mutual_credit rides notes app constitution shares shareholding_corporation central_bank single_person_company trading_company workers_cooperative local_overlay second_score_auction secure_friendship" >&2; exit 2 ;;
esac
}
# Each contract named: its files, NAME.txt (NAME.md where the owner has not
# yet converted it) and NAME.glp.
FILES=(); OWNERS=(); PAPERS=(); SRCS=(); CTXTS=()
for n in "${NAMES[@]}"; do
    lookup "$n"
    SRC="$GLP_DIR/$OWNER"
    CTXT="$FILE.txt"
    [ -f "$SRC/$CTXT" ] || CTXT="$FILE.md"   # TRANSITION: NAME.md until its owner converts it
    for f in "$CTXT" "$FILE.glp"; do
        [ -f "$SRC/$f" ] || { echo "cascade.sh: $OWNER/$f is missing; the contract is its owner's two files, $FILE.txt and $FILE.glp" >&2; exit 2; }
    done
    FILES+=("$FILE"); OWNERS+=("$OWNER"); PAPERS+=("$PAPER"); SRCS+=("$SRC"); CTXTS+=("$CTXT")
done
# Several contracts are their composition (vGLP 7c631b1, Section 5.4, "The
# contract's words": "The compiler takes one contract or several: of several it
# prints the platform of their composition, the union of their schemas and of
# their pragmas, which extends each"), recorded under the names joined by +,
# as cascade/GSN+GC, and named to the checker and the compiler by theirs joined
# by _, as gsn_gc; vGLP keeps no plays for a composition.
if [ ${#NAMES[@]} -eq 1 ]; then
    NAME="${NAMES[0]}"
    PLAYS=""; [ -n "$PLAYDIR" ] && PLAYS="$GLP_DIR/programs/vglp/cva/$PLAYDIR"
    [ -n "$PLAYAT" ] && PLAYS="$GLP_DIR/$PLAYAT"
else
    NAME=$(IFS=_; echo "${NAMES[*]}")
    FILE=$(IFS=+; echo "${FILES[*]}")
    PLAYS=""
fi
REC="$GLP_DIR/cascade/$FILE"

WORK=$(mktemp -d)
EMIT="$GLP_DIR/programs/tests/cascade_emit/$NAME"
trap 'rm -rf "$WORK" "$EMIT"' EXIT
# Every mode writes into the scratch directory; a run that gave every artefact
# replaces the record whole at the end, so a run that fails leaves the record
# as it was.
OUT="$WORK/out"
mkdir -p "$OUT" || exit 2

repl() {   # repl <input file> <output file>; the REPL's lines, prompts stripped
    (cd "$RT" && bin/glpc < "$1" 2>&1) | sed -e 's/^\(GLP> \)*//' > "$2"
}
say() { echo "$NAME: $*"; }
# prerr: pragmas.sh's refusal from $WORK/pr.err, its first line that names pragmas.sh, else its first line; under PRAGMAS_LINES the trace of every button line comes before it there, so the whole file goes to the standard error as well.
prerr() { [ -n "${PRAGMAS_LINES:-}" ] && cat "$WORK/pr.err" >&2; grep -m1 '^pragmas.sh:' "$WORK/pr.err" || head -1 "$WORK/pr.err"; }
STATUS=0
NOTE=()

# 1. The contract, as it stands.
# A contract's NAME.glp prints its term by contract_named(<name>, C); an
# instance of a parametric contract's prints instance_named(<name>, Base,
# Bindings, Additions) instead, only what the instance adds or replaces (GSC,
# Definition Parametric contract; GSC #14, Code_inbox 2026-11-10 18:02 UTC),
# and its term is formed from the base's by programs/gsc's instantiate/4, the
# base's term printed from the base's own row, the bindings first put to
# instance_faults/3.  A file cannot reach another's term (TGLP, a qualifier
# naming no sibling), so the two are brought together here.
# base_term <base>: the base's term, BT, and its file, BASEF.
base_term() {
local b="$1" sf="$FILE" so="$OWNER" sp="$PAPER" sd="$PLAYDIR" sa="$PLAYAT" sl="$PLAYLIMIT"
lookup "$b"
BASEF="$OWNER/$FILE.glp"
printf '%s\ncontract_named(%s, C).\n:quit\n' "$GLP_DIR/$OWNER/$FILE.glp" "$b" > "$WORK/b.in"
FILE="$sf"; OWNER="$so"; PAPER="$sp"; PLAYDIR="$sd"; PLAYAT="$sa"; PLAYLIMIT="$sl"
repl "$WORK/b.in" "$WORK/b.out"
BT=$(grep -E '^C = ' "$WORK/b.out" | head -1 | sed -e 's/^C = //')
if [ -z "$BT" ]; then
    say "the base $b's file, $BASEF, prints no contract_named($b, C)"
    exit 1
fi
}
# read_contract <name> <directory> <NAME>: the contract's term, CT, its
# reading, RD, and its introduction predicate, INTRO.
read_contract() {
local n="$1" src="$2" f="$3"
INSTANCE=""
if grep -q "^instance_named($n," "$src/$f.glp"; then
    printf '%s\ninstance_named(%s, B, Bs, A).\n:quit\n' "$src/$f.glp" "$n" > "$WORK/c.in"
    repl "$WORK/c.in" "$WORK/c.out"
    IB=$(grep -E '^B = ' "$WORK/c.out" | head -1 | sed -e 's/^B = //')
    IBS=$(grep -E '^Bs = ' "$WORK/c.out" | head -1 | sed -e 's/^Bs = //')
    IA=$(grep -E '^A = ' "$WORK/c.out" | head -1 | sed -e 's/^A = //')
    if [ -z "$IB" ] || [ -z "$IBS" ] || [ -z "$IA" ]; then
        say "$f.glp prints no instance_named($n, Base, Bindings, Additions)"
        grep -E '(Error|error|✗)' "$WORK/c.out" | head -10
        exit 1
    fi
    base_term "$IB"
    printf '%s\n:limit 10000000\ninstance_faults(%s, %s, F).\ninstantiate(%s, %s, %s, D).\n:quit\n' \
        "$GLP_DIR/programs/gsc/" "$BT" "$IBS" "$BT" "$IBS" "$IA" > "$WORK/x.in"
    repl "$WORK/x.in" "$WORK/x.out"
    IF=$(grep -E '^F = ' "$WORK/x.out" | head -1 | sed -e 's/^F = //')
    if [ "$IF" != "[]" ]; then
        say "the instance's bindings $IBS of $IB are refused: ${IF:-no answer}"
        exit 1
    fi
    CT=$(grep -E '^D = ' "$WORK/x.out" | head -1 | sed -e 's/^D = //')
    INSTANCE="$IB, $BASEF, under $IBS"
    say "an instance of $IB ($BASEF) under $IBS"
else
printf '%s\ncontract_named(%s, C).\n:quit\n' "$src/$f.glp" "$n" > "$WORK/c.in"
repl "$WORK/c.in" "$WORK/c.out"
CT=$(grep -E '^C = ' "$WORK/c.out" | head -1 | sed -e 's/^C = //')
fi
if [ -z "$CT" ]; then
    say "$f.glp prints no contract_named($n, C)"
    grep -E '(Error|error|✗)' "$WORK/c.out" | head -10
    exit 1
fi
# The contract as GSC's reader reads it, as_read/2 of programs/gsc, each schema of the clause syntax, sas/7, in the checker's form with its roles' names, and a schema in that form as it is: the compiler and pragmas.sh take this and keep no copy of the reader (vGLP, Section 5.4, "Speech-act schemas": "A compiler written in GLP takes such a contract ... written as speech-act schemas [GSC]"; vGLP #23, Code_inbox.md, 2026-11-05 14:20 UTC, 1).
printf '%s\n:limit 10000000\nas_read(%s, R).\n:quit\n' "$GLP_DIR/programs/gsc/" "$CT" > "$WORK/a.in"
repl "$WORK/a.in" "$WORK/a.out"
RD=$(grep -E '^R = ' "$WORK/a.out" | head -1 | sed -e 's/^R = //')
if [ -z "$RD" ]; then
    say "GSC's reader, as_read/2, gave no reading of the contract"
    grep -E '(Error|error|✗)' "$WORK/a.out" | head -10
    exit 1
fi
INTRO=no_introduction
if grep -q "^introduction_named($n," "$src/$f.glp"; then
    printf '%s\nintroduction_named(%s, I).\n:quit\n' "$src/$f.glp" "$n" > "$WORK/i.in"
    repl "$WORK/i.in" "$WORK/i.out"
    IT=$(grep -E '^I = ' "$WORK/i.out" | head -1 | sed -e 's/^I = //')
    [ -n "$IT" ] && INTRO="$IT"
fi
}
# adopted_print: an adopted contract's artefacts as calculus/tools/adopt.py
# prints them (calculus/README.md, "Adopting a contract"), into $OUT.  adopt.py
# finds the adopted contracts under programs/ and reads one not adopted from
# the branch Calculus of this clone; with --out it writes under a scratch
# directory, cascade/NAME/ and the owner's NAME.glp, so that the repository is
# not written (adopt.py at f4650ab of the Calculus's repository, Helper #7,
# 2026-11-15).
ADOPT_PRINTS="schemas.txt full-contract.txt full-pragmas.txt flat.txt full-schemas.txt"
adopted_print() {
    local A="$WORK/adopt"
    mkdir -p "$A" || exit 2
    if ! GLP_DIR="$GLP_DIR" python3 "$GLP_DIR/calculus/tools/adopt.py" "$FILE" --out "$A" > "$WORK/adopt.out" 2>&1; then
        say "calculus/tools/adopt.py $FILE failed: $(head -3 "$WORK/adopt.out")"
        exit 1
    fi
    if ! cmp -s "$A/$OWNER/$FILE.glp" "$SRC/$FILE.glp"; then
        say "$OWNER/$FILE.glp is not what calculus/tools/adopt.py $FILE prints from $OWNER/$FILE.txt; its owner runs it"
        diff "$SRC/$FILE.glp" "$A/$OWNER/$FILE.glp" | head -10
        exit 1
    fi
    for f in $ADOPT_PRINTS; do
        if [ ! -f "$A/cascade/$FILE/$f" ]; then
            say "calculus/tools/adopt.py $FILE printed no $f"
            exit 1
        fi
        cp "$A/cascade/$FILE/$f" "$OUT/$f"
    done
    say "adopted: $FILE.glp and $(echo $ADOPT_PRINTS | sed -e 's/ /, /g') as calculus/tools/adopt.py prints them"
}
ADOPTED=0
if [ ${#NAMES[@]} -eq 1 ]; then
    cp "$SRC/$CTXT" "$OUT/$CTXT"
    cp "$SRC/$FILE.glp" "$OUT/$FILE.glp"
    grep -qx 'Logic pragmas' "$SRC/$CTXT" && ADOPTED=1
    [ "$ADOPTED" = 1 ] && adopted_print
    read_contract "$NAME" "$SRC" "$FILE"
else
    # The composition: each contract read, with its pragmas, as when it is
    # compiled alone, and composed by programs/vglp/cva/compiler/compose.sh.
    # The third contract the contracts amend, where they amend one (vGLP
    # 668df7d, Section 5.4: "for two that amend a third the schemas of the
    # third that both keep together with the schemas each adds"): of the
    # contracts every one of them is written from, itself or through others
    # (pragmas.sh --from), the one that no other such contract is written
    # from; none where they share none, the composition then their union.
    PRAG="$GLP_DIR/programs/vglp/cva/compiler/pragmas.sh"
    : > "$WORK/common"
    for i in "${!NAMES[@]}"; do
        [ "${CTXTS[i]}" = "${FILES[i]}.txt" ] || { : > "$WORK/common"; break; }
        bash "$PRAG" --from "${SRCS[i]}/${CTXTS[i]}" > "$WORK/from.raw" 2> "$WORK/from.err" && sort "$WORK/from.raw" > "$WORK/from.$i" || { say "the contracts ${FILES[i]} is written from were not read: $(head -1 "$WORK/from.err")"; exit 1; }
        if [ "$i" -eq 0 ]; then cp "$WORK/from.$i" "$WORK/common"; else comm -12 "$WORK/common" "$WORK/from.$i" > "$WORK/common.t"; mv "$WORK/common.t" "$WORK/common"; fi
    done
    THIRD=()
    while IFS= read -r c; do
        near=1
        while IFS= read -r d; do
            [ "$d" = "$c" ] && continue
            bash "$PRAG" --from "$d" 2> /dev/null | grep -qxF "$c" && { near=0; break; }
        done < "$WORK/common"
        [ $near -eq 1 ] && THIRD+=("$c")
    done < "$WORK/common"
    if [ ${#THIRD[@]} -gt 1 ]; then
        say "the contracts amend no one third: each of $(for t in "${THIRD[@]}"; do basename "$t" .txt; done | tr '\n' ' ')is written from by all of them and from none of the others"
        exit 1
    fi
    BASEARGS=()
    if [ ${#THIRD[@]} -eq 1 ]; then
        TF=$(basename "${THIRD[0]}" .txt); TD=$(dirname "${THIRD[0]}")
        Tn=$(printf '%s' "$TF" | tr 'A-Z-' 'a-z_')
        [ -f "$TD/$TF.glp" ] || { say "the third contract the contracts amend, $TF, has no $TF.glp beside its $TF.txt"; exit 1; }
        read_contract "$Tn" "$TD" "$TF"
        if ! P=$(printf '%s\n' "$RD" > "$WORK/pr.rd" && bash "$PRAG" "${THIRD[0]}" "@$WORK/pr.rd" 2> "$WORK/pr.err"); then
            say "the pragmas of $TF, the third contract the contracts amend, were not read: $(prerr)"
            exit 1
        fi
        BASEARGS=(--base "$TF" "$RD" "$P")
        say "the third contract the composition is over: $TF"
    fi
    COMP=()
    for i in "${!NAMES[@]}"; do
        cp "${SRCS[i]}/${CTXTS[i]}" "$OUT/${CTXTS[i]}"
        cp "${SRCS[i]}/${FILES[i]}.glp" "$OUT/${FILES[i]}.glp"
        read_contract "${NAMES[i]}" "${SRCS[i]}" "${FILES[i]}"
        P=no_pragmas
        if [ "${CTXTS[i]}" = "${FILES[i]}.txt" ] && ! P=$(printf '%s\n' "$RD" > "$WORK/pr.rd" && bash "$GLP_DIR/programs/vglp/cva/compiler/pragmas.sh" "${SRCS[i]}/${CTXTS[i]}" "@$WORK/pr.rd" 2> "$WORK/pr.err"); then
            say "the pragmas of ${FILES[i]} were not read: $(prerr)"
            exit 1
        fi
        COMP+=("${FILES[i]}" "$RD" "$P" "$INTRO")
    done
    if ! bash "$GLP_DIR/programs/vglp/cva/compiler/compose.sh" ${BASEARGS[@]+"${BASEARGS[@]}"} "${COMP[@]}" > "$WORK/compose.out" 2> "$WORK/compose.err"; then
        say "the composition was refused: $(head -1 "$WORK/compose.err")"
        exit 1
    fi
    RD=$(sed -n 1p "$WORK/compose.out"); PR=$(sed -n 2p "$WORK/compose.out"); INTRO=$(sed -n 3p "$WORK/compose.out")
    CT="$RD"
    say "composition of ${FILES[*]}: $(printf '%s' "$RD" | grep -oE '\b[cnq]?schema\(' | wc -l | tr -d ' ') schemas"
fi

# 2. The schemas in GSC's notation, printed from the term by programs/gsc: a
# token to a line between its lines "%% notation begin" and "%% notation end",
# an empty line ending a line of the text (programs/gsc/notation.glp).  An
# adopted contract's schemas.txt is the Calculus's, printed by adopt.py above.
if [ "$ADOPTED" = 0 ]; then
printf '%s\n:limit 10000000\nnotation_contract(%s).\n:quit\n' "$GLP_DIR/programs/gsc/" "$CT" > "$WORK/n.in"
repl "$WORK/n.in" "$WORK/n.out"
perl -ne '
    chomp;
    if ($_ eq "%% notation begin") { $on = 1; next }
    if ($on && $_ eq "%% notation end") { $on = 0; $done = 1; next }
    next unless $on;
    if ($_ eq "") { print "$line\n"; $line = "" } else { $line .= $_ }
    END { exit($done ? 0 : 1) }
' "$WORK/n.out" > "$OUT/schemas.txt"
if [ $? -ne 0 ] || [ ! -s "$OUT/schemas.txt" ]; then
    say "the notation of the schemas was not printed"
    grep -E '(Error|error|✗)' "$WORK/n.out" | head -10
    exit 1
fi
# A schema is the clause tau: H <- B, gamma guarded by G, its first line
# "tau: H <-", H empty in a schema that adds and deletes nothing, and its body
# on the next line, indented (GSC, Section 3.2; programs/gsc/notation.glp).
say "schemas.txt: $(grep -cE '^[a-z_0-9]*: .* <-$' "$OUT/schemas.txt") schemas"
fi

# 3. The verdict, and 4. the VMAT form, from programs/gsc.
# Checked once: with --schemas by syntax/3; otherwise by compile_contract/4,
# which compiles the contract on that verdict and gives it back, the verdict and
# the displays being of one term (programs/gsc/self.glp).  The verdict is by the
# Calculus's Definition Syntax: its goal, the term with its functional and
# derived predicates and the terms of its supercontracts, is what
# calculus/tools/adopt.py --syntax-goal prints (Udi, 2026-12-29 14:03 UTC, "the
# code is ALWAYS aligned with the papers").  A composition of contracts, and a
# contract not adopted, have no such goal, and have the verdict of check/2.
GOAL=""
if [ "$ADOPTED" = 1 ]; then
    if ! GOAL=$(GLP_DIR="$GLP_DIR" python3 "$GLP_DIR/calculus/tools/adopt.py" --syntax-goal "$FILE" 2> "$WORK/goal.err") || [ -z "$GOAL" ]; then
        say "calculus/tools/adopt.py --syntax-goal $FILE failed: $(head -3 "$WORK/goal.err")"
        exit 1
    fi
fi
BYV="check/2"; BYC="compile_contract/3"
[ -n "$GOAL" ] && { BYV="syntax/3"; BYC="compile_contract/4"; }
if [ "$MODE" = "--schemas" ] && [ -n "$GOAL" ]; then
    printf '%s\n:limit 1000000000\nsyntax(%s, V).\n:quit\n' "$GLP_DIR/programs/gsc/" "$GOAL" > "$WORK/v.in"
elif [ -n "$GOAL" ]; then
    printf '%s\n:limit 1000000000\ncompile_contract(%s, %s, V).\n:quit\n' "$GLP_DIR/programs/gsc/" "$NAME" "$GOAL" > "$WORK/v.in"
elif [ "$MODE" = "--schemas" ]; then
    printf '%s\n:limit 1000000000\ncheck(%s, V).\n:quit\n' "$GLP_DIR/programs/gsc/" "$CT" > "$WORK/v.in"
else
    printf '%s\n:limit 1000000000\ncompile_contract(%s, %s, V).\n:quit\n' "$GLP_DIR/programs/gsc/" "$NAME" "$CT" > "$WORK/v.in"
fi
repl "$WORK/v.in" "$WORK/v.out"
VT=$(grep -E '^V = ' "$WORK/v.out" | head -1 | sed -e 's/^V = //')
if [ -z "$VT" ]; then
    say "the checker gave no verdict"
    grep -E '(Error|error|✗)' "$WORK/v.out" | head -10
    exit 1
fi
printf '%s\n' "$VT" > "$OUT/verdict.txt"
say "verdict: $VT"

# --schemas: the contract checked and its schemas printed, and nothing compiled
# (Udi, 2026-11-18, to the project: "for now no compilation, i want to know what
# all contracts are comiled to sas and pass checking"): the record holds the
# contract, its schemas, their notation and the verdict, with a manifest naming
# the run, and no VMAT form, platform or run.
if [ "$MODE" = "--schemas" ]; then
    {
        echo "# cascade/$FILE: the contract checked, nothing compiled"
        echo ""
        echo "Printed by \`cascade.sh $NAME --schemas\` at GLP $(git -C "$GLP_DIR" rev-parse --short=8 HEAD 2>/dev/null || echo unknown); the verdict: \`$VT\`."
        echo "No VMAT form, platform or run: the contract is not compiled."
    } > "$OUT/manifest.md"
    [ -f "$REC/relations.txt" ] && cp "$REC/relations.txt" "$OUT/relations.txt"
    rm -rf "$REC" && mkdir -p "$REC" && cp "$OUT"/* "$REC"/ || { say "the record could not be written"; exit 1; }
    say "written to cascade/$FILE: the schemas and the verdict, nothing compiled"
    exit 0
fi

cp "$WORK/v.out" "$WORK/m.out"
# What the compiler prints between the goal and its status line: the displays,
# a token to a line, or the lines of its refusal.
awk '/^Goal reduction limit set to/ { on = 1; next } /^→ / { on = 0 } /^$/ { next } /^V = / { next } on' "$WORK/m.out" > "$OUT/vmat.tex"
if [ ! -s "$OUT/vmat.tex" ]; then
    say "the compiler to VMAT printed nothing"
    grep -E '(Error|error|✗)' "$WORK/m.out" | head -10
    exit 1
fi
if grep -q '^% not compiled' "$OUT/vmat.tex"; then
    NOTE+=("VMAT: $(grep '^% not compiled' "$OUT/vmat.tex" | head -1)")
    say "VMAT form: not compiled"
else
    say "VMAT form: $(grep -c '^\\begin{align\*}$' "$OUT/vmat.tex") displays"
fi

# 5. The canonical platform, from programs/vglp/cva/compiler, with the
# contract's words, its pragmas.  A parametric contract has no realisation
# (GSC, Definition Parametric contract: "only an instantiation of every
# parameter of a parametric contract is realised, as a protocol and as an
# app"): it is checked and printed, and no platform is compiled, nor its
# pragmas read.
PARAMETRIC=0
case "$CT" in parametric\(*) PARAMETRIC=1 ;; esac
if [ "$PARAMETRIC" = 1 ]; then
    COMPILED=0
    NOTE+=("platform: a parametric contract has no realisation (GSC, Definition Parametric contract); its instances are compiled")
    say "platform: none, the contract parametric"
fi
if [ "$PARAMETRIC" = 0 ] && [ ${#NAMES[@]} -eq 1 ]; then
    PR=no_pragmas
    if [ "$CTXT" = "$FILE.txt" ] && ! PR=$(printf '%s\n' "$RD" > "$WORK/pr.rd" && bash "$GLP_DIR/programs/vglp/cva/compiler/pragmas.sh" "$SRC/$CTXT" "@$WORK/pr.rd" 2> "$WORK/pr.err"); then
        say "its pragmas were not read: $(prerr)"
        exit 1
    fi
fi
if [ "$PARAMETRIC" = 0 ]; then
# The values the developer gives, one atom a line in $FILE.values beside the contract, its owner's, as the contract's Vocabulary writes them (vGLP 922ac53, Section 5.4: "A platform is deployed when its developer compiles it, giving the compiler the values"; Code #33 with vGLP #30, 2026-11-17: NAME.values), passed as compile/6's sixth argument, as programs/vglp/cva/compile.sh passes them; with no such file compile/5, as before.
if [ -f "$SRC/$FILE.values" ]; then
    DV="dev(\"[$(grep -v '^[[:space:]]*$' "$SRC/$FILE.values" | paste -s -d, - | sed -e 's/,/, /g')]\")"
    printf '%s\n:limit 1000000000\ncompile(%s, %s, %s, %s, %s, %s).\n:quit\n' "$GLP_DIR/programs/vglp/cva/compiler/" "$NAME" "$RD" "$VT" "$INTRO" "$PR" "$DV" > "$WORK/p.in"
    cp "$SRC/$FILE.values" "$OUT/$FILE.values"
else
printf '%s\n:limit 1000000000\ncompile(%s, %s, %s, %s, %s).\n:quit\n' "$GLP_DIR/programs/vglp/cva/compiler/" "$NAME" "$RD" "$VT" "$INTRO" "$PR" > "$WORK/p.in"
fi
repl "$WORK/p.in" "$WORK/p.out"
awk '
    $0 == "%% compile begin" { on = 1; next }
    $0 == "%% compile end" && on { on = 0; done = 1; next }
    on { print }
    END { if (!done) exit 1 }
' "$WORK/p.out" > "$OUT/platform.vglp"
if [ $? -ne 0 ]; then
    say "the CVA compiler printed no module"
    grep -E '(Error|error|✗)' "$WORK/p.out" | head -10
    exit 1
fi
COMPILED=1
if grep -q '^%% not compiled' "$OUT/platform.vglp"; then
    COMPILED=0
    NOTE+=("platform: $(grep '^%% not compiled' "$OUT/platform.vglp" | head -1)")
    say "platform.vglp: not compiled"
else
    say "platform.vglp: $(wc -l < "$OUT/platform.vglp" | tr -d ' ') lines"
fi
fi

# 6. The platform compiled to GLP, by the REPL's :emit in a scratch directory
# under programs/tests, a container with no self.glp, so the scope is the root's.
RUN=0
if [ "$COMPILED" = 1 ]; then
    mkdir -p "$EMIT" && cp "$OUT/platform.vglp" "$EMIT/platform.vglp"
    printf ':emit %s\n:quit\n' "$EMIT" > "$WORK/e.in"
    repl "$WORK/e.in" "$WORK/e.out"
    if [ -f "$EMIT/platform.glp" ]; then
        cp "$EMIT/platform.glp" "$OUT/platform.glp"
        say "platform.glp: $(wc -l < "$OUT/platform.glp" | tr -d ' ') lines"
        if bash "$GLP_DIR/programs/sglp/cva/interface.sh" "$OUT/platform.vglp" "$OUT/platform.glp" "$FILE" \
                > "$OUT/interface.glp" 2> "$WORK/iface.err"; then
            say "interface.glp: $(grep -c '^  ' "$OUT/interface.glp") items"
        else
            say "the platform's interface in sGLP's term form was not printed"
            head -5 "$WORK/iface.err"
            exit 1
        fi
    else
        say "the canonical compilation wrote no platform.glp"
        grep -E '(Error|error|✗|skipped|failed)' "$WORK/e.out" | head -10
        exit 1
    fi
    rm -rf "$EMIT"

    # 7. The run with scripted persons: the plays vGLP keeps for the contract.
    if [ -n "$PLAYS" ] && [ -d "$PLAYS" ] && [ -f "$PLAYS/self.glp" ]; then
        if ! cmp -s "$OUT/platform.vglp" "$PLAYS/platform.vglp"; then
            say "the plays' platform.vglp in $PLAYS is not the one printed now; run its compile.sh first (programs/vglp/cva/compile.sh, or the owner's)"
            exit 1
        fi
        # One goal per play the plays export, a fresh variable per argument; a play with an input, as Children's play_four(Constant?, ...), which takes each person's answer, is not run, a fresh variable being no input.
        # A declaration may run over several lines.
        GOALS=$(perl -0777 -ne '
            while (/^exported procedure (play_[a-z0-9_]*)\((.*?)\)\.[ \t]*$/msg) {
            my ($p, $args) = ($1, $2); my $d = 0; my $n = 1; my $in = 0;
            for my $ch (split //, $args) { $d++ if $ch eq "("; $d-- if $ch eq ")"; $n++ if $ch eq "," && $d == 0; $in = 1 if $ch eq "?" && $d == 0 }
            next if $in;
            print "$p(", join(", ", map { "V$_" } 1 .. $n), ").\n";
            }
        ' "$PLAYS/self.glp")
        if [ -z "$GOALS" ]; then
            NOTE+=("run: $PLAYS/self.glp exports no play")
            say "run: no play exported by the plays"
        else
            { echo "$PLAYS/"; echo ":limit $PLAYLIMIT"; printf '%s\n' "$GOALS"; echo ':quit'; } > "$WORK/r.in"
            repl "$WORK/r.in" "$WORK/r.out"
            # The plays' logs as the REPL prints them, less the limit's acknowledgement;
            # an unbound tail is printed as the heap's variable name, X<n>, which is
            # the printer's and not the run's, so it is written as _.
            awk '/^✓ Loaded program/ { on = 1; next } /^Goodbye!/ { on = 0 } /^Goal reduction limit set to/ { next } on' "$WORK/r.out" \
                | perl -pe 's/\bX[0-9]+\b/_/g' > "$OUT/run.log"
            RUN=1
            say "run.log: $(printf '%s\n' "$GOALS" | wc -l | tr -d ' ') plays, $(wc -l < "$OUT/run.log" | tr -d ' ') lines"
            if grep -qE '^(Error|✗)' "$OUT/run.log"; then say "run.log holds an error"; STATUS=1; fi
        fi
    else
        NOTE+=("run: vGLP keeps no plays for $NAME")
        say "run: vGLP keeps no plays for $NAME"
    fi
fi

# The manifest.
GLP_COMMIT=$(git -C "$GLP_DIR" rev-parse --short=8 HEAD 2>/dev/null || echo unknown)
paper_line() {   # paper_line <paper directory>: its remote and its commit
    if [ -d "$1/.git" ]; then
        echo "\`$(git -C "$1" config --get remote.origin.url 2>/dev/null || echo unknown)\` at \`$(git -C "$1" rev-parse --short=8 HEAD 2>/dev/null || echo unknown)\`"
    else
        echo "\`$1 (not on this machine)\` at \`unknown\`"
    fi
}
{
    echo "# A run of the cascade on $FILE"
    echo ""
    if [ ${#NAMES[@]} -eq 1 ]; then
        echo "- Contract: \`$FILE\` (\`$NAME\` to the checker), its owner's two files \`$OWNER/$CTXT\` and \`$OWNER/$FILE.glp\`, copied here as they stood at \`$GLP_COMMIT\`."
        echo "- The paper: $(paper_line "$PAPER"), for the paper's own record."
        [ -n "$INSTANCE" ] && echo "- An instance of $INSTANCE: its term formed by programs/gsc's instantiate/4 from the base's, its file holding only what it adds or replaces (GSC, Definition Parametric contract)."
        [ "$PARAMETRIC" = 1 ] && echo "- Parametric: checked as written, with no realisation, so no platform is compiled (GSC, Definition Parametric contract)."
    else
        echo "- Contract: the composition of ${FILES[*]} (\`$NAME\` to the checker), the schemas and the pragmas of the third contract they amend that all keep with those each adds, their union where they share none or all extend it (vGLP, Section 5.4, \"The contract's words\"; GSC, Section 8), by programs/vglp/cva/compiler/compose.sh; each its owner's two files, copied here as they stood at \`$GLP_COMMIT\`:"
        for i in "${!NAMES[@]}"; do
            echo "  - \`${FILES[i]}\`: \`${OWNERS[i]}/${CTXTS[i]}\` and \`${OWNERS[i]}/${FILES[i]}.glp\`; the paper $(paper_line "${PAPERS[i]}")."
        done
    fi
    if [ "$ADOPTED" = 1 ]; then
    echo "- Adopted from the Calculus: \`$OWNER/$CTXT\` is the contract, its Logic pragmas and its Interface pragmas, and \`$OWNER/$FILE.glp\` the full schemas as calculus/tools/adopt.py prints them from it (claude.md \"Code\", \"The record of a contract adopted from the Calculus\"; calculus/README.md, \"Adopting a contract\")."
    echo "- Run on $(date -u '+%Y-%m-%d %H:%M UTC') by \`cascade.sh ${NAMES[*]}\`; the suite's Section CAS re-runs it and holds these files to what the tools print."
    echo "- Every source and every tool at this repository's \`$GLP_COMMIT\`; each artefact's source and tool:"
    echo ""
    echo "| Artefact | Source | Tool | What it holds |"
    echo "|---|---|---|---|"
    echo "| \`$CTXT\` | \`$OWNER/$CTXT\` | copied | the contract, its Logic pragmas and its Interface pragmas |"
    echo "| \`$FILE.glp\` | \`$OWNER/$CTXT\` | calculus/tools/adopt.py, copied from \`$OWNER/$FILE.glp\` | the full schemas, the term the checker reads |"
    echo "| \`schemas.txt\` | \`$CTXT\`'s Logic pragmas | calculus/tools/adopt.py | the speech-act schemas compiled from the Logic pragmas |"
    echo "| \`full-contract.txt\` | \`$CTXT\` and the contracts it is written from | calculus/tools/adopt.py | the full contract, each clause labelled by its origin |"
    echo "| \`full-pragmas.txt\` | the same | calculus/tools/adopt.py | the Logic pragmas' sentences, the relations applied |"
    echo "| \`flat.txt\` | the same | calculus/tools/adopt.py | the flat text, the relations applied |"
    echo "| \`full-schemas.txt\` | the same | calculus/tools/adopt.py | the schemas, the relations applied |"
    echo "| \`verdict.txt\` | \`$FILE.glp\` | programs/gsc, $BYV | the checker's verdict: \`$VT\` |"
    if grep -q '^% not compiled' "$OUT/vmat.tex"; then
        echo "| \`vmat.tex\` | \`$FILE.glp\` | programs/gsc, $BYC | the compiler to VMAT's refusal |"
    else
        echo "| \`vmat.tex\` | \`$FILE.glp\` | programs/gsc, $BYC | the VMAT form, $(grep -c '^\\begin{align\*}$' "$OUT/vmat.tex") displays, one per schema |"
    fi
    if [ "$COMPILED" = 1 ]; then
        echo "| \`platform.vglp\` | \`$FILE.glp\` read by programs/gsc's as_read/2, and \`$CTXT\`'s Interface pragmas | programs/vglp/cva/compiler, compile/5 and pragmas.sh | the canonical CVA platform, as printed |"
        echo "| \`platform.glp\` | \`platform.vglp\` | glp_runtime's :emit | the platform compiled to GLP, as emitted |"
        echo "| \`interface.glp\` | \`platform.vglp\` and \`platform.glp\` | programs/sglp/cva/interface.sh | the platform's interface in sGLP's term form |"
        if [ "$RUN" = 1 ]; then
            echo "| \`run.log\` | \`platform.vglp\` | ${PLAYS#$GLP_DIR/}, the plays with scripted persons, in the REPL | the plays' logs: $(printf '%s\n' "$GOALS" | sed -e 's/(.*//' | tr '\n' ' ')|"
        else
            echo "| (no run) | | | ${NOTE[${#NOTE[@]}-1]#run: } |"
        fi
    elif [ "$PARAMETRIC" = 1 ]; then
        echo "| (no platform) | | | a parametric contract, with no realisation |"
    else
        echo "| \`platform.vglp\` | \`$FILE.glp\` | programs/vglp/cva/compiler, compile/5 | the CVA compiler's refusal, and no platform.glp and no run |"
    fi
    else
    echo "- The tools: this repository at \`$GLP_COMMIT\` --- programs/gsc (the printer of the schemas' notation, notation_contract/1, the checker, $BYV, and the compiler to VMAT, $BYC), programs/vglp/cva/compiler (the compiler to the canonical CVA platform, compile/5, and its reader of the pragmas, pragmas.sh), glp_runtime's :emit (the canonical compilation to GLP)${PLAYS:+, ${PLAYS#$GLP_DIR/} (the plays with scripted persons)}."
    echo "- Run on $(date -u '+%Y-%m-%d %H:%M UTC') by \`cascade.sh ${NAMES[*]}\`; the suite's Section CAS re-runs it and holds these files to what the tools print."
    echo ""
    echo "| Artefact | What it holds |"
    echo "|---|---|"
    for i in "${!NAMES[@]}"; do
        echo "| \`${CTXTS[i]}\` | the contract${FILES[1]:+ ${FILES[i]}} |"
        echo "| \`${FILES[i]}.glp\` | the act schemas${FILES[1]:+ of ${FILES[i]}}, as terms |"
    done
    echo "| \`schemas.txt\` | the act schemas in GSC's notation, printed from the terms |"
    echo "| \`verdict.txt\` | the checker's verdict: \`$VT\` |"
    if grep -q '^% not compiled' "$OUT/vmat.tex"; then
        echo "| \`vmat.tex\` | the compiler to VMAT's refusal |"
    else
        echo "| \`vmat.tex\` | the VMAT form, $(grep -c '^\\begin{align\*}$' "$OUT/vmat.tex") displays, one per schema |"
    fi
    if [ "$COMPILED" = 1 ]; then
        echo "| \`platform.vglp\` | the canonical CVA platform, as printed |"
        echo "| \`platform.glp\` | the platform compiled to GLP, as emitted |"
        echo "| \`interface.glp\` | the platform's interface in sGLP's term form, as programs/sglp/cva/interface.sh prints it |"
        if [ "$RUN" = 1 ]; then
            echo "| \`run.log\` | the plays' logs: $(printf '%s\n' "$GOALS" | sed -e 's/(.*//' | tr '\n' ' ')|"
        else
            echo "| (no run) | ${NOTE[${#NOTE[@]}-1]#run: } |"
        fi
    elif [ "$PARAMETRIC" = 1 ]; then
        echo "| (no platform) | a parametric contract, with no realisation |"
    else
        echo "| \`platform.vglp\` | the CVA compiler's refusal, and no platform.glp and no run |"
    fi
    fi
    if [ ${#NOTE[@]} -gt 0 ]; then
        echo ""
        echo "What the tools refused or lacked:"
        for n in "${NOTE[@]}"; do echo "- $n"; done
    fi
} > "$OUT/manifest.md"

# --check: each artefact in place is what the tools print now.
if [ "$MODE" = "--check" ]; then
    [ -d "$REC" ] || { say "no record in cascade/$FILE"; exit 1; }
    # Every artefact the run made and every one in the record, the manifest
    # aside, which names the run.
    # relations.txt aside too: calculus/tools/adopt.py writes it into the record and adopt.py --check holds it.
    for f in $( (ls "$OUT"; ls "$REC") | grep -vx manifest.md | grep -vx relations.txt | sort -u); do
        if [ -f "$OUT/$f" ] || [ -f "$REC/$f" ]; then
            if [ -f "$OUT/$f" ] && [ -f "$REC/$f" ] && cmp -s "$OUT/$f" "$REC/$f"; then
                echo "$f: as printed"
            else
                echo "$f: NOT as printed"
                [ -f "$OUT/$f" ] && [ -f "$REC/$f" ] && diff "$REC/$f" "$OUT/$f" | head -10
                STATUS=1
            fi
        fi
    done
    exit $STATUS
fi

[ "$STATUS" = 0 ] || exit 1
# relations.txt in the record is adopt.py's and stays (Helper #12, 2026-11-16: a run deleted it).
[ -f "$REC/relations.txt" ] && cp "$REC/relations.txt" "$OUT/relations.txt"
rm -rf "$REC" && mkdir -p "$REC" && cp "$OUT"/* "$REC"/ || { say "the record could not be written"; exit 1; }
say "written to cascade/$FILE"

# --record: one commit, tagged.
if [ "$MODE" = "--record" ]; then
    # A second run on one day is tagged cascade/<NAME>/<date>-2, and so on.
    # The refs are packed first: on a disc that ignores case a loose tag
    # directory of another spelling, cascade/gai beside cascade/GAI, takes the
    # new tag in under its own name.
    git -C "$GLP_DIR" pack-refs --all
    TAG="cascade/$FILE/$(date -u '+%Y-%m-%d')"
    n=1; T="$TAG"
    while git -C "$GLP_DIR" rev-parse -q --verify "refs/tags/$T" > /dev/null; do
        n=$((n + 1)); T="$TAG-$n"
    done
    TAG="$T"
    git -C "$GLP_DIR" add "cascade/$FILE" \
        && git -C "$GLP_DIR" commit -q -m "A run of the cascade on $FILE, recorded whole ($TAG): the contract, the verdict $VT, the VMAT form, the platform and its run, by cascade.sh at $GLP_COMMIT" -- "cascade/$FILE" \
        && git -C "$GLP_DIR" tag "$TAG" \
        && say "recorded as $(git -C "$GLP_DIR" rev-parse --short=8 HEAD), tagged $TAG" \
        || { say "the record was not committed"; exit 1; }
fi
exit 0
