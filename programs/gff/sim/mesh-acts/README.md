# mesh-acts

A Python model of a contract on Feeds at the level of its acts, for sizes sGLP cannot reach (10,000 agents in about a minute).
It reads every act from the contract's printed schemas, so none of them is written by hand, and it imitates how vGLP's platform takes acts that no one chooses: proposals, votes, refusals held until the refuser is ready, and yields between attempts that collide.
Written for the Mesh Feeds draft on 7.12.2026 by Yuval Lande with Claude Code.

The model itself is explained in the comment at the top of `mesh_acts.py`. The part that imitates vGLP is the class `Platform`.
Its Rust port is `../mesh-acts-rust` (the Mesh Feeds core), which `../feeds-sim` runs at up to a million agents; this folder also holds the scripts that start those runs.

## Files
- `mesh_acts.py`: one run, on a generated graph or on an sGLP run's graph. It prints the overlay's measures (`topology/metrics.py`) and, per act, the attempts that committed, were refused or yielded, the reasons for refusals and the mesh's shape, and the load per post: the copies each phone sent and the offers it made (committed and refused), for the author, the busiest other phone and the 99th percentile. `--json` writes it all.
- `run_mesh_matrix.py`: runs Feeds and Mesh Feeds (and other records, `--record`) on the 10,000-agent equal-demand instances, several at a time, and writes `table.md`. `acts_by_cell.py`: per instance and version, each act per follower, Deliver per item while the mesh forms and once it is formed, and the main refusal reasons.
- `run_failures.py`: Mesh Feeds under leaving and phones off on the equal-demand instances: turnover by unfollowing or by lost phones, with or without partners dropping the dead links, and crashes after and while the mesh forms, each run's json and a `table.md`. It runs feeds-sim's `gff_mesh`; `--engine python` runs `mesh_acts.py` instead.
- `calibrate_big.py`: half demand for every family at 100,000 and a million agents (feeds-sim's `gff_run --calibrate`).
- `run_families_big.py`: every design on every family at 100,000 and a million agents (feeds-sim's `gff_run`), on `calibrate_big.py`'s instances.
- `run_small_authors.py`: the small-author study (Watts–Strogatz, 100 followers to half, at 100,000 and a million, 30 days): feeds-sim's `gff_run --cap/--thin --bound` and `gff_mesh`.
- `check_replay.py`, `check_replay_scenarios.py`, `check_replay_pointers.py`: check feeds-sim's `gff_replay` against `gff_run`, `gff_mesh` and `gff_pointers` on the same instance. `verify_metrics_cmp.py`: `topology/metrics.py` on a run that `gff_mesh --dump-run` wrote, to compare with `gff_mesh`'s own measures.
- `topology/pysim.py` and `topology/metrics.py`: the graphs, the demand and the measures, from the feeds-topology study (Feeds' own Python model and its measures); `GFF_TOPOLOGY` names another copy.
- `data/calibration.json`: the equal-demand instances at 10,000 agents (family, graph seed, pmille per cell), from the feeds-topology study, 6.12.2026.

## Needs
- Python 3, standard library only.
- The Mesh Feeds record: `bash ../record.sh` prints it from `programs/gff` into `../records/Mesh-Feeds`, the default of every script here (`GFF_RECORD` or `--record` names another).
- For the large runs, feeds-sim built: `cd ../feeds-sim && cargo build --release`.

## Use
Run from this folder.

One run on a 10,000-agent graph (about a minute):
```bash
python3 mesh_acts.py ../records/Mesh-Feeds --family ws --n 10000 --k 6 --beta 0.1 --pmille 304 --gseed 3 --seed 1 --json out.json
```
Families: `grid --rows --cols`, `kleinberg --rows --cols --q --exponent`, `ws --n --k --beta`, `ba --n --m`, `expander --n --d`, as `pysim.py` draws them. Leaving and phones off: `--churn graceful|vanish` (after the run, followers leave one at a time, by Unfollow or with the phone lost, the person coming back with a new phone, and others join, `--turnover` times the followers, measured at `--marks`), `--crash F` (a share F of the phones off for good after the run, then `--posts-after` posts), `--crash-forming F J` (off once a share J of the followers has joined), `--drop` (a phone that goes off is dropped at once by its partners, Labeled unpoint). A phone that is off proposes and answers nothing; an attempt that needs it is held for good, its proposer going on. Other options: `--days` (5), `--items` (3), `--pick first|random`, `--author-hub` (the agent with the most friends is the author, and the followers are drawn from it as `pysim.py` does), `--removal-trials`, `--quiet`.

Replaying an sGLP run (its graph, and with `--replay` its own follows and posts), to check the model against it:
```bash
python3 mesh_acts.py <record dir> --from-sglp <sGLP run.log> --replay --seed 1
```

The comparison on the equal-demand instances (five families at half demand, graph seeds 3 to 5, Feeds and Mesh Feeds), at 8 at a time and about 180 MB of memory each:
```bash
python3 run_mesh_matrix.py matrix/ --jobs 8
python3 acts_by_cell.py matrix/ --md matrix/acts.md
```
A run whose json is already in `matrix/` is not run again: delete a version's jsons to redo it. `--cells`, `--gseeds`, `--seeds` and `--versions` choose a part, `--days`, `--items` and `--pick` are passed to every run, and `--table-only` only rebuilds the table. The cells are named `<family>_d25`, `_d50` and `_d75` for a quarter, half and three quarters of the agents following. For Feeds the table's load is `metrics.py`'s children per phone, since each child takes one copy from its parent.

The runs of Section 5 of the GFF paper (git ignores the outputs named here: `out.json`, `cal.json`, `matrix/`, `runs/`, `small/`, `failures/`):
```bash
python3 calibrate_big.py cal.json                         # half demand at 100,000 and a million
python3 run_families_big.py cal.json runs/                 # Table: every design at a million; growth with ws at 10^4-10^6
python3 run_small_authors.py small/                        # small audiences
python3 run_failures.py failures/                          # leaving and lost phones (Mesh Feeds)
../feeds-sim/target/release/gff_pointers ...               # the same scenarios on the pointer contracts
```

## A new version of the contract
1. Print it through the cascade into a records directory (`programs/gff/cascade-drafts.sh <dir> <contract>`).
2. Run it: `python3 mesh_acts.py <dir>/<File> ...`, or in the matrix `--record v8=<dir>/<File> --versions feeds,mesh,v8` (the name may not contain `-`).

What is specific to Mesh Feeds and needs changing for a contract with other acts or predicates:
- `mesh_acts.py` takes the people's own acts as Feeds' `follow(Alice, Bob, Dave)` and `post(Alice, Item)`, and reads joining and receipts from `pointer` and `item_from` atoms (`simulate`, `on_commit`). Where Follow needs `knows(Alice, Dave)`, the friend followed through first introduces the author (`Platform.will_follow`), as in `mesh-acts-rust`.
- `Schema.binders` binds the request predicates first (`link_request`, `walk_request`, `item`, `follows`, `left`). This only makes the search for candidates faster.
- `run_mesh_matrix.py` counts the acts in `MEMBERSHIP` as building the mesh and those in `DELIVERY` as delivering; a new act name must be added there to be counted in the table (`acts_by_cell.py` lists every act anyway).
- Mesh Feeds' Unfollow ends a state of no one (`asked_link(Alice, _, Dave)`), so `State.remove`, here and in `mesh-acts-rust`, ends every tuple that matches one with a wildcard. Another contract's removals with `_` work the same way.

## How far to trust it
Checked against the sGLP runs on 16 agents of an earlier version of Mesh Feeds by replaying their follows and posts: Follow 13 committed and 28 refused (sGLP 13 and 27), Deliver 18 committed (18), Grant 26 (27), Ask refused 18 (19).

It counts every collision as a yield, where vGLP sometimes lets the younger attempt wait, so its yields are 2 to 3 times sGLP's and are an upper bound. It has more splices and fewer passes than sGLP. Not modelled: message timing, people's approvals, and building the graph (it is there from the start). The same seeds always give the same run.
