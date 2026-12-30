# mesh-acts-rust

The act-level model of Mesh Feeds (`../mesh-acts/mesh_acts.py`) with its simulation in Rust, so that a run of a million agents takes minutes instead of hours.
Every run is the same run, json for json, as the Python model's.
Written 14.12.2026 by Yuval Lande with Claude Code.  `../feeds-sim` uses it as a library (`api.rs`): its `gff_run`, `gff_mesh` and `gff_replay` form the mesh on this core from the Mesh Feeds record that `../record.sh` prints.

## What is where
- `src/`, the Rust crate `mesh_core` (standard library only): a library and two programs.

### The crate's modules, from the bottom up
| Module | What it holds | Python it follows |
|---|---|---|
| `hash` | a fast deterministic hash for the tables | |
| `rng` | Python's `random.Random` exactly (Mersenne Twister, `random`, `_randbelow`, `shuffle`, `sample`, `expovariate`), `round`, and `sum` of floats (compensated from 3.12, `PySum`) | `random.py`, `_randommodule.c` |
| `schema` | values, atoms, schemas, item names, and `Vocab` | `Atom`, `Schema` |
| `state` | each agent's atoms, per predicate in insertion order | `State` |
| `matching` | an atom or a schema against the state; `Key`, an attempt | `match_tuple`, `holds`, `part_fails`, `candidates` |
| `platform` | vGLP's platform, phones off, and the counts and records a run keeps | `Platform`, `on_commit` |
| `simulate` | a run: the graph, the persons' events or a replay, crashes while forming | `simulate` |
| `measures` | what the scenarios measure | `snapshot`, `post_and_measure`, `stats_delta`, `deliver_graph`, `bfs` |
| `scenarios` | leaving, joining, phones off after the run | `churn`, `crash_after`, `drop_links_to`, `new_phone`, `Pool` |
| `json` | the json written | |

Program: `src/bin/dump_contract.rs` (the record as `contract::load` compiles it).  The core was first run by a Python driver, `mesh_core.py`, not in this repository; `../feeds-sim` (`gff_run`, `gff_mesh`, `gff_replay`) now runs it through `api.rs`.  Each Rust function's comment names the Python function it follows.

### Reusing it
- **A new version of Mesh Feeds:** nothing to change. The core reads every act from the printed schemas, as `mesh_acts.py` does: pass its record with `--record`. It was checked on five versions of the contract on the way to the one in `programs/gff`.
- **A contract with other predicates or acts:** `schema::Vocab` is the one place that names Feeds' and Mesh Feeds' predicates (knows, friend, pointer, item, item_from, follows, left, asking, link_request, owes) and willed acts (Post, Follow, Unfollow, Labeled unpoint). A predicate the contract lacks is `None`; a measure that reads it finds nothing, and a scenario that needs a missing act says so. The run's own events (who follows through whom, who posts) are in `simulate::simulate`.
- **The introduction to the author:** where the record's Follow needs `knows(Alice,Dave)` (Mesh Following:1 since 28.12.2026), the friend she follows through first introduces the author to her, if he knows him (Introduce, Knowledge:3; `Platform::will_follow`), as the plays of Mesh Feeds do. Both persons are taken to approve, and it is not counted among the acts. A record whose Follow does not need it runs as before.
- **A new scenario:** a function in `scenarios.rs` with the platform's API (`will` an act by its roles' names, `run` to quiescence, `set_off`, `add_agent`), a measure in `measures.rs`, and a line in `../feeds-sim`'s `gff_mesh`.
- **Limits:** at most 63 predicates, 5 variables in an act no one wills (`KEYV`), 8 in any act, atoms of at most four arguments, and agent numbers below 2³⁰.

## Use
```bash
cargo build --release
target/release/dump_contract ../records/Mesh-Feeds 3      # the record as the core compiles it
```
`cargo test` checks that Unfollow's `~asked_link(Alice,_,Dave)` removes every such atom (`tests/unfollow.rs`), and that a friend who knows the author, and only such a friend, introduces him (`tests/introduce.rs`).  Runs are made through `../feeds-sim` (`gff_run`, `gff_mesh`, `gff_replay`).  Half demand at a million on Watts–Strogatz: with graph seed 3 the cascade dies near the author (almost no followers at pmille 304–330). Seeds 4–6 give 45–47% at 304 and 55% at 316, so seed 4 at 308 is about half.

## Checked
Through the Python driver, comparing jsons field by field (the jsons are not in this repository). Each case below equals the Python model's json (wall time aside), and where stdout was compared, its stdout too:
- **Main run, Mesh Feeds as in `programs/gff`:** Watts–Strogatz 10k and 200k; Barabási–Albert 3k with `--pick random`; grid 3k; Kleinberg 3k; expander 3k with 5 items; Watts–Strogatz 5k with `--author-hub`.
- **Other versions:** four earlier versions of the contract.
- **Scenarios:** crash while forming with `--drop` and `--pick random`; a crash with no drop; lost phones with `--drop`; lost phones on Kleinberg; unfollowing with `--drop` and random pick over two turnovers; unfollowing with a crash; all three scenarios in one run.
- **sGLP:** an earlier version replayed from an sGLP run (`--from-sglp --replay`), and Mesh Feeds on an sGLP run's graph with generated events.

Compare runs made under the same Python: from 3.12 on, Python sums floats with compensation, and the core follows the Python they run under.

## Cost (14.12.2026, the Mac)
| Agents | Lean Python | Rust core + fast metrics |
|---|---|---|
| 10,000, whole run | 45 s (the original model 68 s) | 2.6 s |
| 200,000, whole run | 496 s | 25 s: 14 s simulating, 9 s `metrics.compute` |
| 1,000,000, the core alone | 1–2 h, 11–14 GB (estimated) | 53–59 s, 3.1–3.5 GB |
| 1,000,000, whole run | — | 2 min 39 s and 6.8 GB at Python's peak: 82 s simulating (52 s in the core, 23 s reading its output back), 62 s `metrics.compute`; with `metrics.py` as it is, 32 minutes |

The core's memory at a million, by its own count, is 2.3 KB per agent:
- Follow attempts, 541 B (every hourly retry kept, with its time);
- held attempts, 437 B (9.6 million of them);
- the social graph's atoms, 350 B;
- candidates, 249 B;
- the per-predicate tables, 239 B;
- the contract's other atoms, 171 B;
- who learned, 137 B.

## Next, if it is kept
- Carry over the own-bounds copy's changes (a bound per member, numbers bound at a voter, `--mix`, `--changes`, per-class measures).
- At a million, Python's share is now mostly reading the core's state back for `mesh_shape` and `exposure_of`, and `metrics.compute`'s own loops. Computing those in Rust would take the rest.
- Smaller still: drop the Follow attempts' times (no measure reads them), and keep a refusal that can never be lifted as one bit with the candidate rather than as a table entry.
