# The figures of CSSN's paper

CSSN's paper copies these files into its own `figures/`.

## Figure 2: the village

`cssn-village.png` is drawn by `village.py` from the run of `play_village` (`../plays.glp`), one panel per agent: what each person requested and approved, and what the program wrote to them.  From the repository root:

```bash
python3 programs/cssn/figures/village.py cascade/Children/run.log
```

## Figure 3: the mini-app in the grassroots app

`cssn-app-1.png` to `cssn-app-6.png` are the six screens of Figure 3 (CSSN, Section 4.6, "In the Grassroots App"), in the scenario of four people, after GKK (CSSN #9 Cowork, Code_inbox.md, 2026-10-20 19:44 UTC, item 3), on the contract with any number of parents at ddc1f4cc (CSSN #10 Cowork, Code_inbox.md, 2026-10-24 17:29 UTC, item 3): Alice enters Carol and Bob enters Dave, each the child's creator; Alice and Bob come to know each other and befriend; Alice requests that Carol and Dave come to know each other, naming Bob, and Bob, Carol and Dave approve; Alice requests that Carol and Dave befriend, naming Bob, and the three approve; Carol ends the friendship with Dave; and Bob declares Dave of age.  Each run has one person at their phone, whose screen is taken, and the other three scripted by `../person.glp` (the roles `fig_alice` to `fig_dave`); a scripted Alice looks at Carol's phone, which the test hands her, to request the befriending once Carol and Dave have met, her own state not changing by the meeting.

The app is compiled from the contract (claude.md, "Sessions": "THE CONTRACT IS THE SOURCE OF ALL TRUTH RELATED TO THE APP"): vGLP's compiler prints into the platform (`../platform.vglp`) the two widget declarations, `Approval =::= approval_sentence.` and `Menu =::= social_menu(...)`, the latter carrying the pragmas of `../Children.txt` and of the contracts Children extends, Knowledge, Friendship, Groups and Guardians (vGLP, Section 5.4, "The contract's words"; Section 6.2, "The words a platform shows"), and the construct family (`glp_multiagent/lib/ui_runtime/named_widgets.dart` and `tab_screen.dart`) draws them: a tab for each list the pragmas name, Contacts, Friends, Groups and Children, each listing the atoms of its predicate in the person's state, a row showing the atoms naming its item; beside a row the button of an act that names one person, group or item beside its proposer, at each of its guarding roles, only where the act requires or deletes, at the viewer's role, the atom of that tab's predicate naming the row's item and the viewer's state meets the act's precondition there; at the top of the tab of its contract the button of each act that names two or more, one button for the schemas a button covers, Child acquaint for child_acquaint and child_acquaint_2 and Child join for child_join and child_join_2, which opens its form, its places picked from the rows, each named by its type, Peer, where no pragma names it (vGLP feda043, Section 6.2, "The words a platform shows"); Enter, a meeting schema, with a field for the child's key, CSSN's `<child>`; an approval question as the question of the role asked, "Alice asks that Carol and your child Dave befriend.", with yes and no, at the top of the tab of the act's contract; and the question a hello asks, "Alice asks to be your parent.", likewise.  Every word on the screens is the contract's, but yes and no, the platform's, and Peer, the type's name.

Each file is one phone's screen taken on the iOS Simulator, an iPhone 16e, 390 by 844 points at 3 pixels a point, its status bar at 9:41 with full signal, Wi-Fi and battery, in the light theme, set in Roboto.  The simulator's screenshot is the display alone, so it is framed as the phone, in a black bezel with rounded corners, 1080 by 2220 pixels on white, as the screens of the apps of GSC's contracts and GAI's are (`../../apps/*/screens/`).  From `glp_multiagent/`, under the Mac's run lock:

```bash
bash tool/sim_screens.sh
```

The script plays on the simulator the scenario of `glp_multiagent/test/apps_screens_test.dart` (`integration_test/apps_screens_test.dart`), the screens of the apps and these six, taking each person's acts by tapping on their phone's controls; at each screen the host takes the simulator's screenshot and `tool/sim_shot.py` frames it and writes it here.  The same scenario runs headless in the suite, `flutter test test/apps_screens_test.dart`: it takes every act and checks every screen, and writes nothing.

The six files here, and `cssn-village.png`, are of the contract before 2026-12-27, and the table says what they show.  They are to be retaken on the contract of this directory: `sim_screens.sh` for the six, `village.py` for the village.  In the new screens the tab of a guardian is Children for (1) and for (6), which has Of age in Dave's row; (1) has Child acquaint in Carol's row; Carol is not asked when Alice enters her; and Children of one guardian befriend, Child unfriend and the rest are by the names of `../Children.txt`.  The table is written again with the files.

| File | What it shows |
|---|---|
| `cssn-app-1.png` | (1) Alice's Children tab, after she and Bob come to know each other and befriend: Carol, her child, and in her row the acts of a parent of Carol, Resign, End parent, Parent unfriend, Child acquaint, Retire, Parent close and Child withdraw.  Retaken on the iOS Simulator at GLP main 8f1f1f57, 2026-11-16, as are the other five. |
| `cssn-app-2.png` | (2) Alice's Contacts tab after Carol and Dave come to know each other, as she composes her request, scrolled to Dave's row: above it the forms of Child unfriend and of Children of one parent befriend, with their pickers; in Dave's row Introduce, Befriend, Child acquaint, Children acquaint and Children befriend, and Children befriend's form open, Bob picked under Peer and Carol under child, with the button Children befriend. |
| `cssn-app-3.png` | (3) Bob's first tab, Contacts, badged: "Alice asks that Carol and your child Dave befriend.", under it "Contacts: Dave" and "Friends: Bob", and yes and no, at its top; below it his name, Acquaint, Create and Enter with their fields. |
| `cssn-app-4.png` | (4) Carol's first tab, Contacts, badged: "Alice asks that you and Dave befriend.", under it "Contacts: Dave" and "Friends: Bob", and yes and no, at its top; below it her name, Child create with Alice picked under Peer and its field name, and the rows of Dave, Bob and Alice, with no button. |
| `cssn-app-5.png` | (5) Carol's Friends while Dave is her friend: Dave with Child end and Child message, and Alice, her parent, with Child message alone, a ward not being offered the button to end a friendship with her guardian. |
| `cssn-app-6.png` | (6) Bob's Created tab after Carol ends her friendship with Dave: Dave, the child he created, with Of age, CSSN's "[Of age]". |
