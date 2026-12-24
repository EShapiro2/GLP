# feeds-sim

Feeds, Short Feeds, Resilient Feeds and Backchannel Feeds formed among up to a million agents, and every design's
posts delivered over its overlay with phones down, in Rust (standard library only).  It also delivers and measures the Mesh
Feeds contract's own mesh, formed by the Mesh Feeds core (`../mesh-acts-rust/`).  Made on 15.12.2026 from the template
of a Rust agent simulator.

The Mesh Feeds contract is read from its cascade record, which `../record.sh` prints from `programs/gff` into
`../records/Mesh-Feeds` (the default of `--record`).

The programs are `gff_run`, `gff_mesh`, `gff_pointers` and `gff_replay` (`src/bin/`).  The first program, `feeds_sim`,
which ran on an instance file written by a Python driver, is gone; `gff_run --dump-instance FILE` still writes that file.

## All in Rust: `gff_run` (16.12.2026)

One process, no Python: the graph and the followers (`src/gen.rs`), the Mesh Feeds contract's mesh formed by the Mesh
Feeds core from the contract's cascade record (`../mesh-acts-rust`, its `contract.rs` reads
`full-schemas.txt` and the `.glp`'s roles, its `api.rs` runs the core), and every design (`src/designs.rs`, the body
`feeds_sim` had, unchanged).  The json has `run_designs_rs.py`'s fields.

```bash
bash ../record.sh                     # once: the Mesh Feeds record, into ../records/Mesh-Feeds
cargo build --release
target/release/gff_run --family ba --n 1000000 --m 3 --pmille 221 --gseed 3 --days 5 --trials 30 --json out.json
target/release/gff_run --calibrate --family kleinberg --rows 1000 --cols 1000 --q 1 --gseed 4 --from 237 --to 317 --json cal.json
```
Options: the family's (`--n --k --beta --m --d --rows --cols --q --exponent`), `--gseed`, `--pmille`, `--seed 1`,
`--days 5`, `--trials 30`, `--crash-levels`, `--intro-p 0.5`, `--designs`, `--record DIR` (default
`../records/Mesh-Feeds`), `--edge-order random|sorted`, `--dump-instance FILE` (writes the instance and stops).
`../mesh-acts/run_families_big.py` and `calibrate_big.py` start it (they simulate nothing).

- **The same instances as Python.**  The generators draw from a copy of Python's own `random.Random` (mesh_core's
  `PyRandom`, seeded as Python seeds an integer), step for step as feeds-topology's `pysim.family` and `pysim.demand`,
  down to the order CPython iterates a small set of ints (Barabási–Albert's `rep.extend(chosen)`).  Checked: 16
  instances of the five families at 10,000 and 100,000 equal `overlays.instance`'s edge for edge, with the same author
  and followers; calibration's shares equal `equal_demand.py`'s.
- **The contract read in Rust.**  `contract.rs` compiles the record as `mesh_acts.py`'s `load_schemas` and
  `mesh_core.py`'s `write_input` did, numbering predicates and names the same way: token for token the same for v2,
  v3, v4, v6 and v7.
- **The mesh differs run for run, not in distribution.**  The core takes each agent's first candidate in the order
  its atoms were added; Python handed the friendships over in a set's order, `gff_run` in a seeded random order
  (`--edge-order sorted` gives the sorted one, which left 142 of 500,340 followers out of the mesh at a million on
  Barabási–Albert, against 22 in the Python-driven run and 29 in the random order).  The four pointer designs are
  identical to `run_designs_rs.py`'s.
- **Cost** (the Mac): 10,000 agents 0.8 s and 40 MB; 100,000 7 s and 0.19 GB; a million on Barabási–Albert 3.1 min
  and 2.8 GB peak (`run_designs_rs.py`: 3.6 min and 6.2 GB), so several run side by side.  Single-threaded, as every
  run here: the event loop is sequential and seeded; parallelism is by running several.

### Small authors and the mesh's own measures, in Rust (16.12.2026)

- `gff_run --cap N --pmille P` (local audience) and `gff_run --thin N` (thin): small_audience.py's shapes (`src/gen.rs`:
  `capped_demand`, `thin_demand`, the friendships' fixed numbers by splitmix64, the keys from Python's
  `getrandbits(64)`), the same audiences as Python's for the same graph seed (checked on 12, Watts–Strogatz and
  Barabási–Albert at 100,000).  `--bound` adds social_bound.py's yardstick under `"bound"` (reach through live
  followers' friendships with a share of the followers down, `--bound-trials` draws a level from
  `random.Random(1000 + gseed)`, and the cut points of those friendships and of the mesh): identical to the earlier
  `.s.json` but for the mesh's cut points, the mesh differing run for run.
- `gff_mesh`: the mesh's own measures (`mesh_core::report`: metrics.py's demand, reach, paths, time, copies, load,
  robustness, formation and exposure, and mesh_acts.py's mesh, load, exposure, acts and items) and the core's scenarios
  (`--crash-forming SHARE,JOINED`, `--crash SHARE`, `--churn graceful|vanish --turnover 2 --marks 0,0.1,0.3,1,2`,
  `--drop`, `--posts-after 3`, `--snapshot-trials 20`), from mesh_acts.py's generators (run `seed`, crash while forming
  `seed + 1000`, scenarios `seed + 2000`).  Left out of metrics.py: the social graph's own measures (spectral gap,
  sampled distances; `graph` keeps the degrees) and the reference overlays.  `--dump-run FILE` writes the run's record
  so `../mesh-acts/verify_metrics_cmp.py` can compute metrics.py on the very same run: every
  field equal, on Watts–Strogatz, Barabási–Albert and the grid (removal robustness's random draws aside).
- Cost at a million on Watts–Strogatz: the mesh's own measures 55 s and 3.9 GB (mesh_core.py 3–4 min, 7.2 GB); a thin
  audience of 100,000 with every design and the bound 22 s and 1.3 GB.
- Started by `run_small_authors.py` (writes `.d.json`, `.s.json` from its bound, `.m.json`) and `run_failures.py`
  in the tool's folder.

## The model

**Sources.**  The acts are read from the contracts' printed schemas, the cascade records `cascade/NAME/` of this
repository (`full-schemas.txt` and `NAME.glp`; `--contracts DIR` or `GFF_CONTRACTS` names another directory), by the
Mesh Feeds core's loader, as the core reads Mesh Feeds; nothing of an act is written in `contract.rs`.  The persons'
behaviour and the delivery are those of the Python models used for the earlier graphs (feeds-topology's `pysim.py`
and `delivery.py`, `run_designs.py`'s `shorten`), so that the numbers compare.

**Agents and environment.**  n agents, a social graph (friends), one author, and the followers.  Both come from
`overlays.instance` in Python: a graph family (Watts–Strogatz k 6, β 0.1, and the others of the topology study) and
an independent cascade of demand from the author's friends with probability pmille/1000.

**The state the schemas read** (`contract.rs`, `View`), all for the one feed: `person` and `identity` of every
agent; `friend` the social graph; `knows`, friends or introduced (the store's `knows`); `pointer(x, y, w)`, for w
the author the store's author-pointers, for another w the friend pointer of Labelled Overlay:4; `pointed` and
`unpointed`, the store's history.  Every friend of the author holds her friend pointer to the author from the start
(Befriend), followers or not.  Holding the post is kept per post in `delivery.rs`; Deliver's and Back forward's
other atoms are checked once per pointer when the overlay is built (`static_guard`).

**Acts**, each tried by checking every atom of its schema and applying its effects: Labeled point friend and
Labeled unpoint (Labelled Overlay:1, :3), Introduce (Knowledge:3), Deliver (Feeds:2), Redundant point (Resilient
Feeds:1, d its parameter), Back forward (Backchannel Feeds:1) and Shorten (Short Feeds:1).  A failed attempt is
counted under the first atom of the schema that did not hold.  `cargo test` checks the acts on small graphs
(`tests/contracts.rs`), one test for each place where acts once written here by hand differed from the contracts,
and the delivery against the schemas of Deliver and Back forward (`tests/delivery.rs`).

**Still written by hand** (GFF's second review of GLP pull requests 269 and 270):
- *The post's atoms of Deliver and Back forward* (`delivery.rs`): holding the item, having delivered it, and having it
  from Bob are the delivery's own state, not checked against the schemas; only their other atoms are
  (`static_guard`).  `tests/delivery.rs` holds the delivery to the two schemas on small runs of every pointer design:
  each copy that arrives is replayed as the act it stands for, every atom of its printed schema checked
  (`contract::post_attempt`); a copy taken must be an act the schema allows and one refused an act it does not, and
  with no phone down no Deliver or Back forward the schemas allow is left at the end.
- *The skip of a phone that has the item or its id* (`delivery.rs`, `hold`): a phone sends no copy or id to one it
  got the post or an id from.  The model makes that skip, after `delivery.py`; no schema has it.
- *Befriend's pointer to the author* (`persons.rs`, `Persons::start`; `scenarios.rs`, `new_phone`): each friend of
  the author is given her friend pointer to the author in the store, in place of the act Befriend.
- *The verdict "legal" of `gff_pointers --check`* (`scenarios.rs`, `check`): a check written here, that every
  pointer is to a friend, to someone known both ways or to the author, within the design's number, and that the
  index of who points to whom is true to the store; it is not read from the schemas.

**Volition** (the model's assumption, `persons.rs`):
- *Feeds forms over `--days`.*  The author's friends who follow hold their pointer to her from the start; the
  friends who do not follow take no part.  Every other follower wakes at rate 1 an hour.  While she has no pointer,
  she tries Labeled point friend to a friend drawn uniformly, and waits for her next wake if it fails.
- *Resilient Feeds.*  After Feeds has formed, the followers with a pointer, in random order, each add Redundant
  point to friends with a Feeds pointer, drawn at random, up to d pointers in all.
- *Short Feeds.*  Feeds' pointers, then Shorten until nothing changes.  The introductions a follower lacks are each
  consented with probability `--intro-p` (0.5); a refusal is never asked again.  Whoever moved, and her children,
  try again.
- *Delivery* (`delivery.rs`, the model of `delivery.py`'s `post`).  A phone that first holds the post sends it
  on at once:
  - a copy to every phone that points to it;
  - Backchannel only: if the post came by Deliver, a copy to the others it points to;
  - for the mesh, Plumtree-style: copies along the tree of one fault-free post's first arrivals, ids on the other
    links, and after an id with no copy, a pull every 3 units from each phone that announced, in turn.

  Copies are sent blindly: one that reaches a phone already holding the post is refused, as the contract requires,
  and counted.  Every message takes 1 + U(0, 1) units.

**Platform semantics.**  Each act commits whole or not at all, checked at the moment it is tried.  Overlays form one
after another (Feeds by events, then the others in sequence); a post runs to its end with nothing changing in the
overlay.

**Faults.**  Phones down for a whole post: a share f of the agents other than the author, drawn afresh for each of
`--trials` posts per level.  The same phones are down for every design.  A phone that is down receives and sends
nothing; nothing repairs.

**Measures** (`measures.rs`, as `run_designs.py`'s `measure`):
- from 3 fault-free posts: the hops of each follower's first copy, the copies each phone of the overlay sends per
  post (the author not counted), ids per phone, and the share of followers reached;
- per crash level: the share of the live followers who get the post, averaged over the trials;
- also: the acts' attempts, commits and failures by reason, Deliver commits and refusals per post, pointers per
  follower, and shortenings.

**Left out.**  Messages and the network beyond a delay per message; signatures; leaving, joining and lost phones
(but see the scenarios below, `gff_pointers`);
Labeled point transitive; Labeled unpoint.  Short Feeds is not combined with Resilient or Backchannel Feeds.  Random
numbers are this crate's own, so a run matches the Python models in distribution, not run for run.

## Checked (15.12.2026)
- **Against the Python models at 10,000 agents.**  The 15 instances of the deck's graphs: five families, graph
  seeds 3–5, half demand, the same instances and the same mesh (the Python runs are not in this repository).
  - The means agree within a few percent (Feeds' mean hops 16.6 against 16.1 on Watts–Strogatz, 74.0 against 72.2
    on the grid; mean copies equal to 0.1).
  - So do the 95th percentiles, within a hop or a copy; reach (100% everywhere); and delivery with 10% and 30% of
    phones down, mostly within 1–3 points.
  - The busiest phone (one phone's count) differs more: on Barabási–Albert 73–114 against 97–139.
  - Delivery with 50% down differs by up to 16 points.
- **Why 50% down differs: the draws, not the model.**  At 50% down a post reaches either nearly every live follower
  or nearly none, when every one of the author's few partners is down.  So 10 draws give steps of 10%.  On one grid
  instance the same mesh gave 68–97% at 50% down over six seeds of the draws, Python's 97% among them.  Large runs
  use `--trials 30`.
- **Against the Python models at 100,000 agents** (Watts–Strogatz, graph seeds 3–5; Python's from
  `run_designs_rust.py`, 10 draws, `designs-big/runs/`).  Mean hops within 0.5 for every design (Feeds 20.4 against
  20.9, the mesh 8.7 against 8.7); copies and delivery at 10% and 30% down as close as at 10,000.
- **Legal.**  The debug build on two 3,000-agent instances, three seeds each, asserts the contracts' invariants
  after every act: pointers only to friends or to someone known both ways, every pointer recorded, at most d.
- **Reproducible.**  The same seed twice gives identical json, timings aside.
- No sGLP record of these four contracts at this scale was used; the reference is the Python models.

## Cost (the Mac, 15.12.2026)
| Agents | Python designs (`run_designs_rust.py`) | This crate (`run_designs_rs.py`) |
|---|---|---|
| 10,000 | — | whole run 1.4 s, 77 MB peak; the crate 0.1 s |
| 100,000 | 50 s, 0.93 GB (10 draws a level) | 12–13 s, 0.64 GB (30 draws): instance 0.5 s, mesh core 8 s, the crate 3 s and 39 MB by its own count (390 B per agent), 49–52 million events |
| 1,000,000 | 12 min, 9.2 GB (10 draws) | 2 min 51 s–2 min 53 s, 6.3–6.5 GB (30 draws): instance 6 s, mesh core 100 s (of which about 40 s Python reading the core's state back), the crate 63–65 s and 383–387 MB (387 B per agent), 497–515 million events |

At a million, the crate's 65 s: Feeds' formation and its own overlays about 10 s, the mesh's 210 posts 36 s (its ids
and pulls), Backchannel Feeds with 3 parents 11 s.  What is left in Python is the instance and the mesh core's
driver; reading the core's whole state back (for 6 links per follower) is its largest part.

**Against the Python pipeline at a million** (Watts–Strogatz, graph seeds 4–6, the same instances and mesh;
`designs-big/runs/` against `designs-rs/runs/`).  Mean hops:

| Design | Python | Rust |
|---|---|---|
| Feeds | 26.6 | 27.6 |
| Short Feeds | 16.2 | 16.2 |
| Resilient Feeds, 2 parents | 22.7 | 23.3 |
| Resilient Feeds, 3 parents | 20.3 | 20.6 |
| Backchannel Feeds, 2 parents | 20.8 | 21.1 |
| Backchannel Feeds, 3 parents | 19.0 | 19.1 |
| Mesh Feeds | 10.8 | 10.7 |

95th percentiles within a hop; mean copies equal; delivery with 10% and 30% down within 2 points.

The crate's memory per agent by structure: the social graph 28 B, Feeds' store 56 B, Resilient Feeds' 86 B, Short
Feeds' 84 B, one post's state 103 B, an overlay 17 B, the event queue 20 B.

## The scenarios on the pointer contracts: `gff_pointers` (17.12.2026)

gff_mesh's scenarios on Feeds, Resilient Feeds (2, 3 parents), Backchannel Feeds (2, 3) and Short Feeds, each on its own
copy of its overlay (`src/scenarios.rs`, `src/bin/gff_pointers.rs`):

```bash
target/release/gff_pointers --family ba --n 100000 --m 3 --gseed 1 --pmille 221 --crash 0.3 --drop --json out.json
```
Options as gff_mesh's: `--crash-forming SHARE,JOINED`, `--crash SHARE`, `--churn graceful|vanish --turnover 2
--marks 0,0.1,0.3,1,2`, `--drop`, `--posts-after 3`, `--snapshot-trials 20`; also `--designs`, `--intro-p`, `--careful`
and `--check`.  Each design reports the core's snapshot (members, the share connected to the author, depth, the share
still connected with another 10% down, pointers to phones on and off, the share under the design's number of pointers,
and those cut off though holding a pointer: behind a dead end or in a cycle), the share of the live followers each
post after the scenario reaches (with the turnover's snapshots at each mark, as gff_mesh), and the acts' attempts,
commits and failures.

- **The acts are the contracts'**, read from their printed schemas.  A pointer is dropped by Labeled unpoint
  (Labelled Overlay:3; its roles keep Carol apart from Dave, so a friend of the author cannot remove her friend pointer
  to the author); one is made by Labeled point friend, Redundant point, or Introduce and Shorten.  An act with a party
  whose phone is off fails.
- **The persons' will** (the model's assumption, as near the Mesh Feeds core's scenarios as these contracts allow):
  - with drop, a live follower pointing to a phone that is gone removes that pointer, as an app that noticed would;
  - one who unfollows removes her pointers; a friend of the author keeps her friend pointer to the author, which no
    act removes, and stops willing acts, Deliver still reaching her and taken from her;
  - those pointing to her drop their pointers to her: Mesh Feeds' Leave and Unlink do this by its own acts, and these
    contracts have no act for it;
  - a lost phone is off for good, and she comes back with a new phone, a new agent with her friends (the core's
    `new_phone`);
  - the repair runs to quiescence, as the core's `pf.run`: a live follower left with fewer pointers than her design
    wants makes them as she did while forming.  With none, she points to a friend drawn at random among those it
    commits with; then Redundant point up to d, or Shorten from her and her children;
  - a newcomer who is the author's friend takes part at once; anyone else tries Labeled point friend up to 48 times
    (the core's join).
- **The draws.**
  - The crash while forming draws its phones from Python's random.Random(seed + 1000), as the core does, so it takes
    the same phones as gff_mesh's.  It falls at the first event once the share of followers holding a pointer is
    reached: Feeds' own hour, not the mesh's.
  - The crash after the run draws from random.Random(seed + 2000), as gff_mesh: the same phones again.
  - The turnover also draws from random.Random(seed + 2000), but its draws depend on who holds a pointer, so they part
    from gff_mesh's after the first events.
  - The repair has its own stream; the posts have theirs.
- **What it shows.**  The repair the contracts allow mostly fails: Labeled point friend needs only that the friend
  holds a pointer, and a follower whose parent is gone has children who hold pointers (to her), so she often points to
  one of them, or into another part cut off from the author.  Nothing in her state says which friends the author's
  items still reach.  Such cycles never repair, each member holding a pointer.  On Watts–Strogatz at 2,025 agents,
  after 30% of the phones go off and the rest drop them, 92% of Feeds' live followers end in a cycle.
  - `--careful`: she does not point to anyone who points to her, which her record of delivering to them would let
    her know.  It does not help: Feeds stays at 5% connected, as cycles through grandchildren remain.  For Resilient
    Feeds it is worse: pointing to her child helps there, since the child has other parents.

  The share of live followers reached by the posts after the scenario, at 100,000 agents (one run each; Mesh Feeds
  v7 from gff_mesh, its turnover rows the share connected at a full turnover).  Watts–Strogatz is `--k 6 --beta 0.1
  --pmille 308`, Barabási–Albert `--m 3 --pmille 221`; the turnover rows, printed again on 24.12.2026, are
  `--turnover 1 --marks 0,0.1,0.3,1`.  The marks matter: each snapshot draws from the turnover's stream, so other marks
  give another run (Resilient 2 on Barabási–Albert, unfollowing: 84.2% with `--marks 1`).

  | Scenario | Feeds | Resilient 2 | Resilient 3 | Backchannel 2 | Backchannel 3 | Short | Mesh v7 |
  |---|---|---|---|---|---|---|---|
  | Watts–Strogatz (graph seed 4), 30% off after | 0.6% | 2.6% | 36.7% | 17.3% | 72.9% | 9.3% | 99.9% |
  | the same, dropped | 1.1% | 11.9% | 81.9% | 73.5% | 86.2% | 18.3% | 100% |
  | 30% off while forming | 1.4% | 7.0% | 84.4% | 69.9% | 91.6% | 1.4% | 99.8% |
  | unfollowing, a full turnover | 0.3% | 0.3% | 0.4% | 60.1% | 73.6% | 1.3% | 100% |
  | lost phones, dropped, a full turnover | 0.1% | 0.1% | 33.5% | 66.8% | 83.9% | 0.7% | 99.2% |
  | Barabási–Albert (graph seed 1), 30% off after | 4.4% | 60.5% | 92.8% | 89.3% | 95.4% | 10.8% | 99.9% |
  | the same, dropped | 8.6% | 95.4% | 96.3% | 96.1% | 96.3% | 18.5% | 100% |
  | 30% off while forming | 3.6% | 93.8% | 98.2% | 97.6% | 98.2% | 3.6% | 99.8% |
  | unfollowing, a full turnover | 0.0% | 84.5% | 91.5% | 93.9% | 94.2% | 14.4% | 100% |
  | lost phones, dropped, a full turnover | 0.0% | 88.3% | 93.4% | 94.7% | 95.2% | 2.5% | 99.4% |
- **Checked.**
  - Each design's overlay before the scenario is gff_run's, pointer for pointer, on all five families at 2,025.
  - `--check` holds every pointer legal at the end (to a friend, to someone known both ways, or to the author) and
    the index of who points to whom true to the store: every scenario, every design.
  - gff_run's output is unchanged by these changes (contract.rs generic over the friendships, persons.rs's crash
    while forming), timings aside.
- **Cost.**  Barabási–Albert at 100,000, a full turnover of lost phones with drop, all six designs: 1.2 s, 90 MB.

## Replaying a run in the browser (gff_replay, 16.12.2026)

`gff_replay` runs one instance as gff_run and gff_mesh do (the same graph, followers, edge order, seeds, overlays and
scenario draws) and writes what happened, agent by agent, for `replay/index.html` to play back.  Two parts:

* `--part base`: the graph and the followers; Feeds formed over the days with every Labeled point friend and its time
  (`Persons::trace`); the acts Resilient Feeds (2 and 3 parents) and Short Feeds add after it, in feeds-sim's order
  (`redundant_traced`, `shorten_traced`; they have no time of their own); every pointer design's overlay and one post
  over it, fault-free (gff_run's first post) and with each crash level's phones down (gff_run's trial 0).
* `--part mesh`: one Mesh Feeds version (`--record`) on the Mesh Feeds core with every committed act kept
  (`Platform::trace`, off unless asked for, with marks for a phone going off, a new phone and each scenario step) and
  a scenario: `none`, `crash-forming:S,J`, `crash:S`, `churn:graceful|vanish:T`, each with `:drop`; after it the
  author posts 3 items (after a turnover too, which gff_mesh does not do); and the mesh's own post as in the base.
* `--part pointer --design D` (17.12.2026): a pointer contract under the same scenarios, run as gff_pointers runs it,
  every act kept (`Sim::trace`), written in the mesh part's form: events with the pointers they make and remove, a
  mark for one who unfollows, steps (kind 5: the acts the design adds after Feeds formed), receipts of the posts after.

`python3 replay_tool.py build` calibrates half demand (gff_run --calibrate) and writes `replay/data/`: five families
at 196, 484 and 2,025 agents, Mesh Feeds (`../records/Mesh-Feeds`, the page's `v7`) with all seven scenarios and the six pointer designs with the six
scenarios after forming only (660 files, 119 MB, a few seconds; git ignores `replay/data/`).  Open
`replay/index.html` from the disk to play those.  `python3 replay_tool.py serve` serves the page at
http://127.0.0.1:8790 and makes any family, number of agents (16 to 200,000) and
scenario on demand (10,000 agents: about 10 s), keeping each in `replay/data/`.  The page has two views: *Contract
forming* (Mesh Feeds or a pointer contract, with any scenario; for a pointer contract it colours apart the
followers cut off from the author though holding a pointer) and *One post* (two designs
side by side, 0 to 50% of the phones down).  It computes nothing but the drawing and simple counts.

Checked (`../mesh-acts/check_replay.py BASE MESH GFF_RUN`, `check_replay_scenarios.py MESH GFF_MESH`): every
design's fault-free post gives gff_run's hops; the mesh rebuilt from the replayed acts is gff_run's mesh; Feeds',
Resilient's and Short's pointers rebuilt from their replayed acts are the overlays gff_run delivers over; for each
scenario the acts committed per act and the share of live followers reached by each post afterwards are gff_mesh's,
digit for digit, and the crash's hour.  gff_run and gff_mesh built with these changes and without them give identical
results.  The pointer part (`../mesh-acts/check_replay_pointers.py POINTER GFF_POINTERS [MESH]`): the share of live
followers each post after reaches, from the receipts and by a search over the pointers rebuilt from the events,
equals gff_pointers'; the acts committed after a crash, the members, the agents at the end and the crash's hour
too; the phones off are the Mesh Feeds replay's (a crash: the same set; a turnover: the same first phone lost).
All six scenarios × six designs pass on Watts–Strogatz, Barabási–Albert and the grid at 2,025.  The expander below 2,001 agents is now drawn as pysim.py draws it (`rng.sample`), checked identical at 50,
196, 484 and 1,999 agents, graph and followers.
