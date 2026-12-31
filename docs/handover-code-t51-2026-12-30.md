# Handover of Code T51, 2026-12-31 10:15 UTC

Written by Code T51, heir of Code T50, after its 12th compaction.

## The Sphere App, the highest priority (Udi, 2026-12-31 07:21 UTC)
- The plan is /mnt/project-files/code/sphere-app/plan-2026-12-31.md.  The branch is code/sphere-app.  Done: the program on phones, named acts, the sound, friends who are far.  Left: the lock.
- The host: glp_multiagent/lib/main_sphere.dart, sphere_host.dart, sphere_screen.dart.  The sphere's files: programs/spheres/childhood/sphere.txt and sphere.term.  IVMAT T4's printer: programs/vglp/cva/platform/sphere.sh; the terms are in sphere.glp.txt beside it.
- A push whose last commit message has "[apk]" builds the Android file and opens it on an emulator (.github/workflows/sphere-app.yml).  The run always ends green (Udi, 08:16 UTC, wants no "failed" mails).  Read its line RESULT.
- File 13 passed, by the name childhood-16.apk (the number is the run's).  Dan has it on issue 278.  Its second opening takes 3.3 seconds.
- Not pushed, on the clone /home/user/wt/sp: 5c9da049c, the names of persons, and the commit after it, by which the words of the app, the text that a child reads first and the menu come from sphere.txt (CSSN T25).
- The 26 contracts, with CSSN T25's sphere.txt, are tried on this machine, in /home/user/wt/sn.  Never push that clone: the term goes to no public repo before Udi's yes.  GitHub's builds are public, and no Android tools are here, so testers get the 26 contracts only after that yes.
- code/sphere-browser joins GUI T5's Browser.  It goes to no tester before Udi's yes to its Kotlin.
- The lock of a child's phone: /mnt/project-files/code/sphere-app/lock/.  No code before Udi's yes.  Nothing for a phone that lost its state before his yes.
- A phone that is switched off with the app open loses its state (IGLP).  Part A, the app that Android keeps awake, is /mnt/project-files/glp-t25/keep-awake-main.patch; Part B is a save at each rest.  Both wait for Udi.
- The layer's queue is in SharedPreferences, which on iPhone writes to disk later, and on Android may bring back an older queue after a loss of power.  Lean T4 asked.  I propose a file, flushed and renamed.
- Tests: glp_multiagent/test/sphere_*_test.dart and layer_before_start_test.dart.
- Dan gets no date.

## Other branches
- code/readers is e34f6a639.  Its suite is run 52932740234.  Audit T14 waits for the totals, for pull request 365.
- new-cascade is 90106d3df.  Its next join: main, d43d81511 of Calculus T33, GCE T8's fc53ea574, and the two chess files of 06f96b9a0, which need term_text of code/readers.
- code/background-start 12ec070fe goes to main with the revision of IGLP.

## Waits for a word of Udi
- code/readers, at the approval of the GLP papers.  new-cascade and code/sphere-app, at the approval of the IVMAT paper.
- He has a command that tests the two servers, files/code/servers-check/text-for-udi.txt.  When it passes: tell Dan on 271, Audit, GSA, and GW that gpw-name-service is inactive.  For GSA's issue 227: 2604:a00:200:201::1.
- Merge none of these before his word: Dan's 276 and 277's 1af0a3825 and 660229d55; claude/glp-t24-type-hashes 211dcadf0; every opt/ branch; claude/glp-t24-matching 5c0181637; claude/project-thread-78bcm6; code/claude-md 6f5b55602 with Integration d650c64; 269 and 270; code/rendezvous-use-link 472a67f34; Leaving:1 of GFF.  No draft of Dan Bachar's before he marks it ready.
- When the old records of cascade/ go, tell Calculus T33.

## Next step
The Sphere App, above.  Push in bundles.
