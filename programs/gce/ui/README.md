# UI structures and UI styles (GCE)

An app's UI structure, its screens, what each shows and where each act is requested from, in the language of
the paper The Grassroots UI Layer, in the contract's own words, and checked against the contract: complete (every act a person may take is offered) and visible (every fact
shown).

- `Friendship.ui`: Friendship's UI structure, home first: everyone Alice knows on the start screen, befriending there in
  one tap with Make friends (a chain: Acquaint AND Befriend), and a screen for each person.
- `Friendship.style`: its UI style, how it is drawn, one sentence a line, by the names the UI structure uses: a typed value
  LONG or a SLIDER, a list A GRID and NEWEST FIRST or ALPHABETICAL, an action IN THE MENU or PRIMARY, a value
  DRAWN BY a drawing program or PICKED ON one (`tools/pictures.js`: chessboard, tens), the colors of the whole app.  Its checker
  refuses a UI style that loses an option the contract allows, such as a slider narrower than the values allowed.
- `Groups.ui`, `Groups.style` and `Groups.ui.json`: Groups (GSN's app, `programs/apps/gsn`), conversations first:
  the person's groups and contacts on the start screen, a chat with each contact, a screen for each group.
- `tools/reprint.sh` prints App, Friendship, Groups and Chess again (`--check`: compares); GCE's own contract
  (Chess) is read from its file under `programs/gce`, which its platform was printed from.
- `App.ui`, `App.style` and `App.ui.json`: the Grassroots App's own screens, home, from its contract App
  (`programs/social/graph/App.txt`, platform `cascade/App/platform.vglp`), laid out as a phone: the start screen
  the person's apps as icons, each started with a tap (`LIST Apps: ... STARTS App OPENS App`) and its sheet (invite
  a friend, send to a friend, remove) reached by holding it or from the app's share button; People, the Store and
  Settings landmarks, drawn as icons in a dock at the foot of the start screen (`LANDMARKS ARE ICONS.`).
- `Friendship.ui.json`: the UI structure and the UI style, compiled with the contract into what the app reads: each
  act by its schema, each place by its number in the act's request, the proposer's place the platform's.  Edit
  the `.ui` or the `.style` and print it again:
  `node tools/uic.js CONTRACT.json Friendship.ui cascade/Friendship/platform.vglp --style Friendship.style`.
  `bash tools/reprint.sh` prints App, Friendship and Groups again from the current contracts; `--check` only
  compares, and Section GCE of `test/run_all_tests.sh` runs it.

## A phone's home: STARTS, ICONS, A SHEET, UNDER, EMPTY AS

- `LIST L: "fact" STARTS X OPENS S` (UI structure): each item names a program by its place X, and a tap on the item
  starts that program (the device does: the super-app opens the app full screen, and Back on its start screen
  comes home); holding the item opens the screen S about it.
- `L ARE ICONS.` (UI style): the list drawn as a phone's icons, in rows of four, each with its mark and how many
  questions wait in it.  `LANDMARKS ARE ICONS.`: the landmarks in a dock at the foot of the start screen, with the
  device's own programs (System).
- `S IS A SHEET.`: the screen S drawn over the screen it was opened from, as a sheet from the bottom.
- `X IS UNDER "heading".`: the action X drawn as a row under that heading; actions are rows, those that end
  something last and red, and the one PRIMARY action is the screen's big button at its foot.
- `L ARE EMPTY AS "text".`: what an empty list says.
- `S IS MARKED "👥".`: the symbol of the screen S where it is drawn as an icon (a landmark among icons); with none,
  its initial.  An app's icon is its contract's symbol, from its `Look:` line, in its family's colour.
- An act that only removes facts, by the contract's effects, is drawn red and last, and taken on a second tap; no
  word of its label decides it.
- `f IS CALLED "words".` names a fact the screen shows.

## Important acts, the way to them, and THEN IT

- `X IS IMPORTANT.` (UI style; X a button, alone or `X ON Screen`): where X is placed and not offered now, the
  screen shows in its place what is in its way, read off the contract (the first fact it requires that does not
  hold, or that it forbids and holds, with the screen's names bound), and the way to it: the person's own acts
  whose effects bring that fact, searched backward three deep, the first one she can take now (on this screen,
  the start screen or a landmark) as a button, and the rest named ("then Install").  A fact no act of hers
  brings comes when another person takes the act that does.  In the `.ui.json`: `"important": true` on the
  action or chain, and at the top `effects` (each act's button and the predicates it adds to and ends for its
  proposer) and `addedBy` (each predicate, the acts that add it, `mine` when to the proposer), from which the
  app searches.  The checker refuses an IMPORTANT that names no button and warns when a fact an important act
  requires is added by no act.
- `..., THEN IT` (UI structure): once the act is done, the screen that a list on the start screen or a landmark
  opens about the fact the act added; the checker requires such a list.  In the `.ui.json`:
  `"then": "IT", "thenIt": {"screen", "pred", "of": "fact" | "value", "from"}`; the app opens `screen` about the
  newest fact `pred` of the person (`of: value`: about its value, a list `FROM pred`), back to `from`.
- `Name IS CALLED "label".` for a typed name labels its field: `places[k].look.label`.

## The tools (`tools/`, Node and Python 3, no Dart)

- `build.py CALC NAME OUT.json`: the contract as the tools read it, from a scratch copy of `calculus/` made as
  `calculus/tools/SAS-WRITING.txt` says (gr/, rev/, then `gcsas.py` and `toglp.py`).
  It has the acts of the contract and of each of its supercontracts, as a run of a contract does (the Calculus,
  Definition "Operational semantics", Runs); `--supercontracts CALC NAME` prints their names.
- `checks.py`: tests of `build.py` and `uic.js` on small contracts made up in it; Section GCE runs it.
- `ui.js`: the UI language's reader and the checker of the paper's two propositions; `emit.js` writes it.
- `mechanical.js OUT.json`: a UI structure any contract has, complete and visible.
- `uic.js CONTRACT.json NAME.ui cascade/NAME/platform.vglp [--style NAME.style]`: the compiler; it refuses a
  UI structure with errors or not complete, and a UI style that loses an option.  `platform.js` reads the platform's requests.
  It prints on stderr what the checkers warn of: an IMPORTANT act that needs a fact no act adds, and an act about a
  person that no screen about a person offers.  `reprint.sh` shows these lines.
- `mkapp.py . NAME dir`: an app directory for a contract's cascade platform, for the walk below.

The app draws a description in place of its tabs where it is given one
(`glp_multiagent/lib/ui_runtime/described.dart`).  To see Friendship's on two phones, its agents GLP's, from
`glp_multiagent/`:

    flutter run -d macos -t lib/main_described.dart

## Walking contracts' apps

`glp_multiagent/test/described_village_test.dart` walks contracts' apps drawn from descriptions, three persons
each, every agent GLP's, and compares at every step what the screens offer with what the platform's request
widget offers.  An app directory for a contract of the cascade is made by
`python3 programs/gce/ui/tools/mkapp.py . NAME dir` (under `programs/apps/_ui/`, not committed); the list of
apps and descriptions is given by `DV_LIST`.
