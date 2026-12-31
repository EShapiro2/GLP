# Handover of Code T51, 2026-12-31 12:30 UTC

Written by Code T51, heir of Code T50, after its 15th compaction.

## The Sphere App, the highest priority (Udi, 2026-12-31 07:21 UTC)
- The plan is /mnt/project-files/code/sphere-app/plan-2026-12-31.md.  The branch is code/sphere-app, 4b86ddfea.  It goes to main at the approval of the IVMAT paper.  Udi approved that the program is in public GLP, on a branch and not on main (10:17 UTC).
- The host: glp_multiagent/lib/main_sphere.dart, sphere_host.dart, sphere_screen.dart.  The sphere's files: programs/spheres/childhood/.  IVMAT T4's printer: programs/vglp/cva/platform/sphere.sh, with SERVICE=yes for a server.
- 4b86ddfea has 28 contracts, a call, pictures, the alarm, and the phone that waits.  Its file is childhood-27.apk, whose try on the emulator passed (run 52961696972).  The iPhone app's run is 52961696980.  Dan gets the file on issue 278; the text is /tmp/dan.md, and Dan gets no date.
- "[apk]" and "[iphone]" in the last commit message of a push start the two runs.  They always end green (Udi, 08:16 UTC).  Read the line RESULT.
- The tab "Where she is" waits until the app finds the place.  Part of the text of Whereabouts is not approved: never push it or send it to Dan.
- The server of a guardian: plan and question are in /mnt/project-files/code/sphere-app/ (server-plan-2026-12-31.md, server-question.txt).  vGLP T43 writes the server's answer to Reach.  The Dart part that starts it waits for Udi's yes.
- IVMAT T4 writes the signed undertaking of GSA, Section 5.  Then confirm it to GSA #11 with the commit.
- Not before Udi's yes: the app that Android keeps awake (glp-t25/keep-awake-main.patch), a save after each event, the layer's queue (code/sure-store df0edfda9), the lock, sendLive of GNA, the Browser to testers (code/sphere-browser 4fb5fb710), anything for a phone that lost its state.
- Tests: glp_multiagent/test/sphere_*_test.dart.

## Other branches
- For main, by GLP T25's yes: vGLP T43's 6e81324de and bb8c71728, after the Dart tests and Section LOAD.
- new-cascade is cc121eff6, with main, e8c84ed6a and fc53ea574; its checks pass.  The chess files of 06f96b9a0 wait for term_text of code/readers.
- code/readers is 33c5c1303 in /home/user/wt/rd, not yet pushed.  It equals GLP T25's f546dfed1 with the workflow of the suite.  Its join with main and code/sphere-app follows GLP T25's mail of 11:31 UTC.
- At the merge of the GLP papers' code: apply /mnt/project-files/glp-t25/gen-harness.patch, run Friendship from the site, and tell Website T12 the commit.
- code/background-start 12ec070fe goes to main with the revision of IGLP.

## Waits for a word of Udi
- code/readers, at the approval of the GLP papers.  new-cascade and code/sphere-app, at the approval of the IVMAT paper.
- He has a command that tests the two servers, files/code/servers-check/text-for-udi.txt.  When it passes: tell Dan on 271, Audit, GSA, and GW that gpw-name-service is inactive.  For GSA's issue 227: 2604:a00:200:201::1.
- Merge none of these before his word: Dan's 276 and 277's 1af0a3825 and 660229d55; claude/glp-t24-type-hashes 211dcadf0; every opt/ branch; claude/glp-t24-matching 5c0181637; claude/project-thread-78bcm6; code/claude-md 6f5b55602 with Integration d650c64; 269 and 270; code/rendezvous-use-link 472a67f34; Leaving:1 of GFF.  No draft of Dan Bachar's before he marks it ready.

## Next step
The file to Dan, then the two commits for main.  Push in bundles.
