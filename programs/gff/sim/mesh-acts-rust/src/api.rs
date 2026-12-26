//! A run of the contract started from Rust alone (16.12.2026): the contract read from its record (`contract`), the
//! graph and the followers given, the persons' events generated from `random.Random(seed)`, as mesh_core.py starts
//! a main run with no scenarios after it; what comes back is the mesh, each phone's partners.

use crate::contract;
use crate::platform::Platform;
use crate::rng::PyRandom;
use crate::schema::Vocab;
use crate::simulate::{befriend_all, simulate, CrashForming, Graph, Persons, Run, RunConfig};
use crate::state::State;

pub const HOUR: f64 = 3600.0;
pub const DAY: f64 = 86400.0;

pub struct Mesh {
    /// Each agent's partners in the mesh (agents numbered from 1); the author's are his friends who point to him.
    /// `members` lists the author first, then every other agent with a Dave-pointer, in increasing order.
    pub partners: Vec<Vec<u32>>,
    pub members: Vec<u32>,
    pub joined: usize,
    pub events: u64,
    pub seconds: f64,
}

/// A main run, as mesh_core.py starts one: the platform, the graph and the run's record, for the measures and the
/// scenarios after it.  `crash`: phones off for good once a share of the followers has joined (--crash-forming).
pub fn main_run(record: &str, n: usize, edges: &[(u32, u32)], author: u32, followers: Vec<u32>, days: f64, items: usize,
                seed: u64, crash: Option<CrashForming>) -> (Platform, Graph, Run) {
    let (c, ids) = contract::load(record, items);
    let voc = Vocab::new(&c.preds, &c.schemas);
    let mut pf = Platform::new(c.schemas, voc, State::new(n), PyRandom::seed(seed), c.names, false, author);
    befriend_all(&mut pf, edges);
    let g = Graph::new(n, edges);
    let cfg = RunConfig { start: 0.0, horizon: days * DAY, hour: HOUR, day: DAY, followers,
                          persons: Persons::Generated { items: ids }, crash };
    let run = simulate(&mut pf, &g, cfg);
    (pf, g, run)
}

/// A main run that keeps every committed act (Platform::trace), for gff_replay; the run is the same as main_run's.
pub fn traced_run(record: &str, n: usize, edges: &[(u32, u32)], author: u32, followers: Vec<u32>, days: f64, items: usize,
                  seed: u64, crash: Option<CrashForming>) -> (Platform, Graph, Run) {
    let (c, ids) = contract::load(record, items);
    let voc = Vocab::new(&c.preds, &c.schemas);
    let mut pf = Platform::new(c.schemas, voc, State::new(n), PyRandom::seed(seed), c.names, false, author);
    pf.trace = Some(Vec::new());
    befriend_all(&mut pf, edges);
    let g = Graph::new(n, edges);
    let cfg = RunConfig { start: 0.0, horizon: days * DAY, hour: HOUR, day: DAY, followers,
                          persons: Persons::Generated { items: ids }, crash };
    let run = simulate(&mut pf, &g, cfg);
    (pf, g, run)
}

/// Each agent's partners in the mesh and its members, from the platform's state at the end (form_mesh's reading).
pub fn mesh_of(pf: &Platform, n: usize, author: u32) -> (Vec<Vec<u32>>, Vec<u32>) {
    let pointer = pf.voc.pointer;
    let mut partners: Vec<Vec<u32>> = vec![Vec::new(); n + 1];
    let mut member = vec![false; n + 1];
    member[author as usize] = true;
    for u in 1..=n as u32 {
        if u == author {
            continue;
        }
        for t in pf.st.tuples(u, pointer) {
            if t[1] == author && t[0] != u {
                member[u as usize] = true;
                if t[0] == author {
                    partners[author as usize].push(u);
                } else {
                    partners[u as usize].push(t[0]);
                }
            }
        }
    }
    for p in partners.iter_mut() {
        p.sort_unstable();
        p.dedup();
    }
    let mut members = vec![author];
    members.extend((1..=n as u32).filter(|&u| u != author && member[u as usize]));
    (partners, members)
}

/// edges: undirected, agents 1..=n, each pair once; followers increasing.
pub fn form_mesh(record: &str, n: usize, edges: &[(u32, u32)], author: u32, followers: Vec<u32>, days: f64, items: usize,
                 seed: u64) -> Mesh {
    let t0 = std::time::Instant::now();
    let (pf, g, run) = main_run(record, n, edges, author, followers, days, items, seed, None);
    drop(g);
    let pointer = pf.voc.pointer;
    let mut partners: Vec<Vec<u32>> = vec![Vec::new(); n + 1];
    let mut member = vec![false; n + 1];
    member[author as usize] = true;
    for u in 1..=n as u32 {
        if u == author {
            continue;
        }
        for t in pf.st.tuples(u, pointer) {
            if t[1] == author && t[0] != u {
                member[u as usize] = true;
                if t[0] == author {
                    partners[author as usize].push(u);
                } else {
                    partners[u as usize].push(t[0]);
                }
            }
        }
    }
    for p in partners.iter_mut() {
        p.sort_unstable();
        p.dedup();
    }
    let mut members = vec![author];
    members.extend((1..=n as u32).filter(|&u| u != author && member[u as usize]));
    Mesh { partners, members, joined: pf.rec.n_join(), events: run.events, seconds: t0.elapsed().as_secs_f64() }
}
