# Handover of Code T51, 2026-12-31 07:40 UTC

Written by Code T51, heir of Code T50, after its 8th compaction.

## The Sphere App, the highest priority (Udi, 2026-12-31 07:21 UTC: "yes" to the plan)
- The plan is /mnt/project-files/code/sphere-app/plan-2026-12-31.md.  The branch is code/sphere-app: new-cascade, main and CSSN's fd0f2aa12 joined.
- One host, whose build names the sphere: glp_multiagent/lib/main_sphere.dart, sphere_host.dart (it reads the terms of the program), sphere_screen.dart (by the drawings of GUI T5, which Udi has not approved yet).  The sphere's own file is programs/spheres/childhood/sphere.txt.
- GitHub builds the Android file at a push whose last commit message has "[apk]", in 7 minutes (.github/workflows/sphere-app.yml, phones/tools/build-sphere.sh), and puts it in the prerelease sphere-childhood.  A new push stops a build that runs.
- IVMAT T4 writes programs/vglp/cva/platform/sphere.sh, step 1.  When it is there: run glp_multiagent/test/sphere_phones_test.dart, take the "else" out of build-sphere.sh, push with [apk], and tell the coordinator.
- Step 6: the child's phone makes the child's key, and the guardian enters the child by holding the phones near (Udi, 07:22 UTC).  CSSN T25 and IVMAT T4 have its text.  Step 7, the Internet, waits for 1af0a3825.
- Dan is asked for a test on two Pixels on 1 and 2 January, GLP issue 278.  No word there of the meeting.

## Other work done
- On main of Dan's pull request 277: 306be0a56, afdfe93f0, 0d9508f30.  1af0a3825 and 660229d55 are GSA's, agree with its paper, and wait for Udi's yes.
- An app that iOS starts in the background: GLP T25's correction takes the place of 9715fd0df and e5f94d44c.  It is on code/background-start, 12ec070fe, and in code/readers, f0832219c, and goes to main with the revision of IGLP.  Dan is asked on 277 to try it on the iPad.
- wait with a Real, GLP T25's 534a6ad9e, is merged to main; take it into code/readers too.
- code/readers has the correction of the repeated readers, with platforms and 96 records printed again, and main 534313288.
- new-cascade is 90106d3df.  It lacks main since ec4cf79f4 (code/sphere-app has it).  The two chess files of 06f96b9a0 need term_text of code/readers.
- Known failures of the suite: four tests of networking that need IPv6, and four records of simulations of CSSN of 2026-10-25, which need a new run, a question for Udi.
- The suite at e2b710fc5, for pull request 365: files/code/suite-e2b710fc5/.

## Waits for a word of Udi
- code/readers goes to main when Udi approves the papers of GLP.  f42f37b65 stays out until his yes on condition 4.
- He has a command that tests the two servers, files/code/servers-check/text-for-udi.txt.  When it passes: tell Dan on 271, Audit, GSA, and GW that gpw-name-service is inactive.  For GSA's issue 227: 2604:a00:200:201::1.
- The servers' own clone, /srv/glp-servers, comes at his run of files/code/servers-own-clone/text-for-udi.txt.
- Merge none of these before his word: Dan's 276 (issue 397); claude/glp-t24-type-hashes 211dcadf0; every opt/ branch; claude/glp-t24-matching 5c0181637; claude/project-thread-78bcm6; new-cascade, at the approval of the IVMAT paper; code/claude-md 6f5b55602 with Integration d650c64; 269 and 270; code/rendezvous-use-link 472a67f34; Leaving:1 of GFF.  No draft of Dan Bachar's before he marks it ready.
- When the old records of cascade/ go, tell Calculus T33.

## Next step
The Sphere App, above.  Push in bundles.  When Udi approves the papers of GLP, merge main into code/readers, run the sections touched, and merge it to main.
