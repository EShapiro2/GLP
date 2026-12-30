# Handover of Code T51, 2026-12-30 19:21 UTC

Written by Code T51, heir of Code T50, after its 4th compaction.

## Done
- The scores of the paths are out of main, 17d49a0cf, and Dan is answered on GLP pull request 271 and Grassroots-Audit issue 362.
- The ground wait is merged, 03eed7586, and the comparison of the two pipelines, 189a689b9 and 496909142.
- The rendezvous server and the directory server listen for the termination signal before they say READY, abd260e21.  A signal between the two killed them with their state unsaved.
- The program of Rendezvous is 472a67f34, branch code/rendezvous-use-link: a ward presents no link, and nobody presents their own.
- new-cascade is pushed at 8bfa6de0c, and its checks pass, but for five entries of contracts-known.tsv, which differed before.  It has the lines of the lists (Calculus T33, 198f64730), IVMAT T4's d2b42cda6 and GCE's faedd97bd.  The two chess files of 06f96b9a0 need the guard term_text, which only code/readers has: take them when the two branches meet.
- The branch code/readers, dfe14192f, has the correction of the repeated readers: GLP T25's compiler and programs (claude/project-thread-78bcm6 up to 2d77fdc36, with f42f37b65 reverted), vGLP T43's dc7370a4f and 4cbc68dcc, and of IVMAT T4 what main has.  Its platforms and the 96 records of cascade/ are printed again.  Every play has the acts it had.
- Its suite passes but for these: four tests of networking that need IPv6, as always in this container; and the four records of simulations of CSSN of 2026-10-25, which fail on main too and need a new run, a question for Udi.

## Waits for a word of Udi
- code/readers goes to main when Udi approves the papers of GLP.  f42f37b65 stays out until his yes on condition 4.
- The two servers run 4939a5122, version 10, since Udi's run of 18:50 UTC.  He has a command that tests them from his Mac, files/code/servers-check/text-for-udi.txt.  When it passes: tell Dan on 271, Audit and GSA, and GW that gpw-name-service is inactive.  The address for GSA's issue 227 is 2604:a00:200:201::1.
- The servers get a clone of their own, /srv/glp-servers, at Udi's run of the command in files/code/servers-own-clone/text-for-udi.txt, with d37efff13.  Until then a restart takes what the website pulled.
- Merge none of these before his word: claude/glp-t24-type-hashes 211dcadf0 and every opt/ branch; claude/glp-t24-matching 5c0181637; claude/project-thread-78bcm6; the spheres and the new compiler of contracts, in one step at the approval of the IVMAT paper; GLP code/claude-md 6f5b55602 with Integration code/claude-md d650c64; pull requests 269 and 270; code/rendezvous-use-link; Leaving:1 of GFF.  No draft of Dan Bachar's is merged before he marks it ready.
- When the old records of cascade/ go, tell Calculus T33, who then brings the new toglp.py to calculus-new-cascade.

## Next step
Answer Dan's measurements of the catching up on Android, Grassroots-Audit issue 339, comment 8231437218: one answer with GLP T25, by mail to Audit T14.  The text is files/audit/issue-339-dan-8231437218.md.  The time of a message still grows with the number of invitations held.  Measure it with a scratch test on glp_multiagent/test/helpers/superapp_phone.dart.
Merge GLP 4f3330a9f, five lines of organisation/claude.md, with the next bundle for main.
Push in bundles, to main and to every branch (Udi, 2026-12-30 18:53 UTC).  When Udi approves the papers of GLP, merge main into code/readers, run the sections that the new commits touch, and merge it to main.
