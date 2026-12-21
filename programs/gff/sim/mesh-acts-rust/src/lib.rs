//! mesh_core: the act-level model of a contract on Feeds (mesh_acts.py), in Rust.
//!
//! The model reads every act from the contract's printed schemas and imitates how vGLP's platform takes the acts no
//! one wills; see mesh_acts.py's header for the model itself.  This crate holds the simulation: the main run and the
//! scenarios after it (leaving and joining, phones off), and the measures those scenarios take.  It is driven by
//! ../feeds-sim (`api.rs`), which builds the graph and the demand and takes the measures.
//!
//! The modules, from the bottom up:
//! - `hash`, `rng`: hashing, and Python's random generator and float sum, exactly;
//! - `schema`: values, atoms, schemas, item names, and the contract's vocabulary (`Vocab`: the one place that names
//!   Feeds' and Mesh Feeds' predicates and willed acts);
//! - `state`: each agent's atoms; `matching`: an atom or a schema against the state;
//! - `platform`: vGLP's platform and the counts and records it keeps;
//! - `simulate`: a run; `measures`, `scenarios`: what happens and is measured after it;
//! - `report`: the mesh's own measures; `api`: a main run, as feeds-sim starts one; `contract`: the record read;
//! - `json`: the json written.
//!
//! Every rule follows a function of mesh_acts.py, named in its comment, so that a run here is the same run, event
//! for event, as the Python model's.  Yuval Lande, with Claude Code, 14.12.2026.  Standard library only.

pub mod api;
pub mod contract;
pub mod hash;
pub mod json;
pub mod matching;
pub mod measures;
pub mod platform;
pub mod report;
pub mod rng;
pub mod scenarios;
pub mod schema;
pub mod simulate;
pub mod state;
