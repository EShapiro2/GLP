# The simulators of the GFF paper's evaluation

The programs behind Section 5 ("Evaluation") of the Grassroots Feeds and Followers paper.  They compare Mesh Feeds
with Feeds and its extensions with pointers (Short Feeds, Resilient Feeds and Backchannel Feeds with d = 2 and 3) at
10,000 to a million persons.  They are to replace `programs/gff/paths`, the earlier path study on Kleinberg's grid,
which stays until the paper's new Sections 4 and 5 are in its repository, and is removed then in a pull request of its own.

| Folder | What | Language |
|---|---|---|
| `mesh-acts-rust/` | the Mesh Feeds core: the act-level model of a contract, every act read from the contract's printed schemas, its platform taking acts no person wills as vGLP's does | Rust, standard library only |
| `feeds-sim/` | the graphs and the followers, Feeds and its extensions formed by their acts, the mesh formed on the core, every design's items delivered with machines down, and the scenarios of leaving and lost machines; one process up to a million persons | Rust, standard library only, on `mesh-acts-rust` |
| `mesh-acts/` | the same act-level model in Python (10,000 persons), and the scripts that start the large runs | Python 3, standard library |

Each folder's README says what it models, what was checked and what it costs.

## The contract

The simulators read Mesh Feeds from its cascade record (`full-schemas.txt` and `Mesh-Feeds.glp`), never from a copy:

```bash
bash programs/gff/sim/record.sh        # runs programs/gff/cascade-drafts.sh on mesh_feeds, into programs/gff/sim/records/
```

`records/` is not committed.  Until GLP pull request #269 (Mesh Feeds) is merged, `programs/gff/cascade-drafts.sh`
and `programs/gff/Mesh-Feeds.glp`, which `record.sh` needs, are on its branch only: run `record.sh` from a checkout
that has them, or print the record there and pass it with `--record`.  `--record DIR` or `GFF_RECORD` names another record.  Feeds and its extensions with
pointers are read the same way from their records in `cascade/` (Labelled-Overlay, Feeds, Short-Feeds,
Resilient-Feeds, Backchannel-Feeds), committed on main; `--contracts DIR` or `GFF_CONTRACTS` names another directory.

## Building and a first run

```bash
cd programs/gff/sim
(cd mesh-acts-rust && cargo build --release)
(cd feeds-sim && cargo build --release)
feeds-sim/target/release/gff_run --family ws --n 10000 --k 6 --beta 0.1 --pmille 305 --gseed 3 --days 5 --trials 10 --json out.json
(cd mesh-acts && python3 mesh_acts.py ../records/Mesh-Feeds --family ws --n 2000 --k 6 --beta 0.1 --pmille 308 --gseed 4 --seed 1)
```

## Section 5, table by table

| Section 5 | Program | Started by |
|---|---|---|
| 5.1 Setup: half demand per graph | `gff_run --calibrate` | `mesh-acts/calibrate_big.py` |
| 5.2 Table "designs" (a million persons, five families) and Table "growth" (10^4 to 10^6) | `gff_run` | `mesh-acts/run_families_big.py` |
| 5.3 Small audiences, and the bound of the friendships among followers | `gff_run --cap/--thin --bound`, `gff_mesh` | `mesh-acts/run_small_authors.py` |
| 5.4 Table "scenarios": Mesh Feeds | `gff_mesh --crash/--crash-forming/--churn [--drop]` | `mesh-acts/run_failures.py` |
| 5.4 Table "scenarios": the contracts with pointers | `gff_pointers` | by hand, with the same options |
| The act-level model at 10,000 persons, against sGLP's runs of 16 | `mesh-acts/mesh_acts.py` | `mesh-acts/run_mesh_matrix.py` |

`gff_replay` and `feeds-sim/replay/index.html` play a run back in the browser, agent by agent (`feeds-sim/replay_tool.py`).

The same seed gives the same run, timings aside.  Every program is single-threaded; the scripts run several at once.
