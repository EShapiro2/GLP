//! A simulator of a contract among many agents, standard library only.  Modules, from the general to the
//! contract's own:
//!
//! | module     | what it holds                                                                  | per contract   |
//! |------------|--------------------------------------------------------------------------------|----------------|
//! | `hash`     | a fast deterministic hash for maps and sets                                    | kept           |
//! | `rng`      | a seeded generator with independent streams                                    | kept           |
//! | `json`     | the results writer, and `summary` of a list of counts                          | kept           |
//! | `engine`   | the event queue in integer ticks and the run loop                              | kept           |
//! | `graph`    | a fixed graph of the environment (who knows whom): generators, an edge reader  | kept           |
//! | `store`    | each agent's local state: atoms of the contract's predicates                   | kept           |
//! | `rel`      | compact forms for a predicate that dominates memory or time                    | kept           |
//! | `tally`    | attempts, commits and failures of each act, by reason                          | kept           |
//! | `contract` | Feeds, Resilient, Backchannel and Short Feeds: predicates, acts               | this crate's   |
//! | `persons`  | who forms which pointer when: Feeds' formation, redundant pointers, shortening | this crate's   |
//! | `delivery` | one post over an overlay: Deliver, Back forward, Plumtree's ids and pulls      | this crate's   |
//! | `world`    | the state the engine runs while Feeds forms                                    | this crate's   |
//! | `measures` | hops, copies and reach with phones down, per design                            | this crate's   |
//! | `scenarios`| leaving, joining and phones off after the overlays formed, per pointer design  | this crate's   |
//!
//! The programs are in `src/bin/`: `gff_run` builds an instance (graph, author, followers, and the Mesh Feeds
//! contract's mesh), forms each design's overlay, measures it, and writes the results as json; `gff_mesh`,
//! `gff_pointers` and `gff_replay` as their headers say.

pub mod cli;
pub mod contract;
pub mod delivery;
pub mod designs;
pub mod engine;
pub mod gen;
pub mod graph;
pub mod hash;
pub mod json;
pub mod measures;
pub mod persons;
pub mod rel;
pub mod rng;
pub mod scenarios;
pub mod store;
pub mod tally;
pub mod world;
