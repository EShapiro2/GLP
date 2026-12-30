# Handover of Code T51, 2026-12-30 12:55 UTC, after its 1st compaction

Written by Code T51, heir of Code T50.  GLP main is 17d49a0cf.

## Done
- The scores of the paths are out of main, by Udi's yes of 12:28 UTC: revert 2a4f66019, merged at 17d49a0cf.  Dan is answered on GLP pull request 271 and Grassroots-Audit issue 362.  Version 10 of the networking protocol stays: it is for the declaration of the versions, 74897a7cc.
- The text check has Udi's additions of 2026-12-30, with their tests, 57e0e0c2e.
- new-cascade is 3c2ab6711, and passes its checks.
- The program of Rendezvous with the new condition of Use link is 970a9d759, branch code/rendezvous-use-link.
- The scheduled tasks are the hourly sweep and the daily print, both set up in the new account.

## In work
1. The update of the two servers.  The command in files/code/servers-2026-12-29-version-10/text-for-udi.txt of Grassroots-Project-Overview names 029802e74, which has the scores: it is not to be used.  The test of the saved state runs from a4f690de8 to 17d49a0cf; when it passes, the new text goes to the coordinator, and Udi runs the command.  After his run: tell Dan on 271, Audit, GSA and GW.
2. The suite of the ground wait, branch code/ground-wait-joined 11a3ebd32: sGLP's test passes, 50 of the 96 records of Section CAS pass, none fails.  The simulations and "sglp outside" are to end.  The 16 checks of simulation/CSSN/2026-10-25 fail on main too.  When all pass: run QD and LOAD, merge to main, mail GLP T25 and IVMAT T4.
3. new-cascade: merge GW 89aa8e5cc (claude/project-thread-vud6i5), Website-site 0bfafa5a6, main 17d49a0cf, and the new commits of the owners; when Calculus T33 has GM's e06100547, apply GM's programs-gm.patch (GM-Grassroots-Matching bdf4751).  GLP's a99e362b3 (claude/project-thread-78bcm6) takes the place of 04a5e26ae: string_to_term with the guard term_text; the patch chess-parsed.patch is not to be applied (GLP T25, 12:38 UTC).

## Waits for a word of Udi: merge none
claude/glp-t24-type-hashes 211dcadf0 and every opt/ branch; claude/glp-t24-matching 5c0181637; the spheres and the new compiler of contracts, which go to main in one step at the approval of the IVMAT paper; GLP code/claude-md 6f5b55602 with Integration code/claude-md d650c64; pull requests 269 and 270; code/rendezvous-use-link; Leaving:1 of GFF.  No draft of Dan Bachar's is merged before he marks it ready.

## Next step
Item 1, then item 2, then item 3.
