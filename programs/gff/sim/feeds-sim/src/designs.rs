//! Every design on one instance (16.12.2026, moved here from main.rs unchanged, so that `feeds_sim` and `gff_run`
//! share it): Feeds formed over the days, the redundant and shortened overlays, the mesh delivered Plumtree-style,
//! each measured with phones down.

use std::collections::BTreeMap;
use std::time::Instant;

use crate::contract::PREDS;
use crate::delivery::{Csr, Overlay, Post};
use crate::engine::{run, Queue};
use crate::graph::Graph;
use crate::json::J;
use crate::measures::{measure, Setup};
use crate::persons::{redundant, shorten, Persons, DAY};
use crate::rng::Rng;
use crate::store::Store;
use crate::world::World;

/// Agents numbered from 0.  `mesh`: each phone's partners and the members (the author first), if the mesh is run.
pub struct Instance {
    pub n: usize,
    pub author: u32,
    pub followers: Vec<u32>,
    pub g: Graph,
    pub mesh: Option<(Csr, Vec<u32>)>,
}

pub struct Params {
    pub seed: u64,
    pub days: f64,
    pub trials: usize,
    pub p_intro: f64,
    pub levels: Vec<(String, f64)>,
    pub designs: Vec<String>,
    pub options: J,
}

/// The results' fields, in feeds_sim's json order, and the total seconds and the memory by count.
pub fn run_designs(inst: &Instance, p: &Params) -> (Vec<(&'static str, J)>, f64, usize) {
    let t0 = Instant::now();
    let (seed, days, trials, p_intro, levels, designs) = (p.seed, p.days, p.trials, p.p_intro, &p.levels, &p.designs);
    let n = inst.n;
    let mut secs: Vec<(String, J)> = vec![("read".into(), 0.0f64.into())];
    let mut mem: Vec<(&str, usize)> = vec![("social graph", inst.g.bytes())];

    // Feeds' pointers, formed over the days
    let t = Instant::now();
    let mut follower = vec![false; n];
    for &f in &inst.followers {
        follower[f as usize] = true;
    }
    let persons = Persons::new(seed, inst.author, follower);
    let mut w = World::new(Store::new(n, PREDS.len()), &inst.g, persons);
    let mut q = Queue::new();
    w.persons.start(&mut w.st, &inst.g, &mut q);
    let formation_events = run(&mut w, &mut q, (days * DAY as f64) as u64);
    mem.push(("Feeds' store", w.st.bytes()));
    mem.push(("event queue", q.bytes()));
    drop(q);
    let feeds_st = std::mem::replace(&mut w.st, Store::new(0, PREDS.len()));
    let mut tally = w.tally;
    let joined = inst.followers.iter().filter(|&&a| feeds_st.count_at(a, 0) > 0).count();
    secs.push(("feeds_formation".into(), t.elapsed().as_secs_f64().into()));

    let setup = Setup { n, author: inst.author, followers: &inst.followers, levels: &levels, trials, seed };
    let mut post = Post::new(n);
    let mut out_designs = Vec::new();
    let mut extra: Vec<(&str, J)> = Vec::new();
    let mut ppf = Vec::new();
    let mut events = formation_events;
    let mut redundant_cache: BTreeMap<usize, Store> = BTreeMap::new();
    for (di, d) in designs.iter().enumerate() {
        let t = Instant::now();
        let ov = if d == "feeds" {
            Overlay::from_pointers(&feeds_st, &inst.g, inst.author, false)
        } else if let Some(k) = d.strip_prefix("resilient_d").or_else(|| d.strip_prefix("backchannel_d")) {
            let dd: usize = k.parse().expect("d");
            let st = redundant_cache.entry(dd).or_insert_with(|| redundant(&feeds_st, &inst.g, inst.author, dd, seed, &mut tally));
            let ov = Overlay::from_pointers(st, &inst.g, inst.author, d.starts_with("backchannel"));
            if d.starts_with("resilient") {
                let fm: Vec<u32> = inst.followers.iter().copied().filter(|&a| st.count_at(a, 0) > 0).collect();
                let tot: usize = fm.iter().map(|&a| st.count_at(a, 0)).sum();
                ppf.push((format!("d{}", dd), J::F(tot as f64 / fm.len().max(1) as f64)));
            }
            ov
        } else if let Some(pp) = d.strip_prefix("short_p") {
            let p = if pp == "50" { p_intro } else { pp.parse::<f64>().expect("p") / 100.0 };
            let (st, k) = shorten(&feeds_st, &inst.g, inst.author, p, seed, &mut tally);
            extra.push(("shortenings", k.into()));
            mem.push(("Short Feeds' store", st.bytes()));
            Overlay::from_pointers(&st, &inst.g, inst.author, false)
        } else if d == "mesh" {
            let (links, keys) = inst.mesh.as_ref().expect("the instance has no mesh");
            let others: Vec<&u32> = keys.iter().filter(|&&u| u != inst.author).collect();
            let tot: usize = others.iter().map(|&&u| links.of(u).len()).sum();
            extra.push(("mesh_links_mean", J::F(tot as f64 / others.len().max(1) as f64)));
            Overlay::plumtree(links, keys, n, inst.author, &mut Rng::stream(seed, 40))
        } else {
            panic!("unknown design {}", d)
        };
        let built = t.elapsed().as_secs_f64();
        let (j, ev) = measure(&setup, &ov, di as u64, &mut post);
        events += ev;
        out_designs.push((d.clone(), j));
        secs.push((d.clone(), J::obj(vec![("build", built.into()), ("measure", (t.elapsed().as_secs_f64() - built).into())])));
        if di == 0 {
            mem.push(("an overlay", ov.bytes()));
        }
    }
    mem.push(("one post's state", post.bytes()));
    if let Some(st) = redundant_cache.values().last() {
        mem.push(("Resilient Feeds' store", st.bytes()));
    }
    let total = t0.elapsed().as_secs_f64();
    secs.push(("total".into(), total.into()));

    let mut kv = vec![
        ("options", p.options.clone()),
        ("n", n.into()),
        ("followers", inst.followers.len().into()),
        ("feeds_joined", joined.into()),
        ("events", events.into()),
        ("acts", tally.json()),
        ("designs", J::O(out_designs)),
        ("pointers_per_follower", J::O(ppf)),
    ];
    kv.extend(extra);
    let _mtot: usize = mem.iter().map(|x| x.1).sum();
    kv.push(("memory_bytes_per_agent", J::O(mem.iter().map(|(k, b)| (k.to_string(), J::F(*b as f64 / n as f64))).collect())));
    kv.push(("seconds", J::O(secs)));
    (kv, total, mtot_of(&mem))
}

fn mtot_of(mem: &[(&str, usize)]) -> usize {
    mem.iter().map(|x| x.1).sum()
}
