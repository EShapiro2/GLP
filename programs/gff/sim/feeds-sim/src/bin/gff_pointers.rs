//! gff_mesh's scenarios on the four pointer contracts, all in Rust (17.12.2026): the graph and the followers (gen.rs,
//! as gff_run and gff_mesh), Feeds formed over the days (persons.rs, with --crash-forming its phones going off as
//! gff_mesh's do), each pointer design's overlay built from it as gff_run builds it, and then on each design's own
//! copy the scenario after the run (scenarios.rs): phones off, unfollowing, lost phones, with the repair the persons
//! make by the contracts' acts.  Measured as gff_mesh measures the mesh: the snapshot over the live followers and
//! the share of them each post after reaches.
//!
//! usage: gff_pointers --family F [family options] --gseed G (--pmille P | --cap N --pmille P | --thin N)
//!                     [--seed 1] [--days 5] [--intro-p 0.5] [--designs feeds,resilient_d2,...]
//!                     [--crash-forming SHARE,JOINED] [--crash SHARE] [--churn graceful|vanish] [--turnover 2]
//!                     [--marks 0,0.1,0.3,1,2] [--drop] [--careful] [--posts-after 3] [--snapshot-trials 20] [--check]
//!                     [--json out.json]

use std::time::Instant;

use feeds_sim::cli::{build, rss_mb, Opts};
use feeds_sim::contract::PREDS;
use feeds_sim::engine::{run, Queue};
use feeds_sim::graph::Graph;
use feeds_sim::json::J;
use feeds_sim::persons::{redundant, shorten, CrashForming, Persons, DAY, HOUR};
use feeds_sim::scenarios::{check, churn, crash_after, ChurnConfig, Design, Sim};
use feeds_sim::store::Store;
use feeds_sim::world::World;
use mesh_core::rng::PyRandom;

const DESIGNS: &str = "feeds,resilient_d2,resilient_d3,backchannel_d2,backchannel_d3,short_p50";

fn main() {
    let o = Opts::parse(&["drop", "check", "careful"], include_str!("gff_pointers.rs"));
    feeds_sim::contract::init(o.str("contracts"));
    let t0 = Instant::now();
    let b = build(&o);
    let n = b.n;
    let seed: u64 = o.get("seed", 1);
    let days: f64 = o.get("days", 5.0);
    let p_intro: f64 = o.get("intro-p", 0.5);
    let drop_links = o.has("drop");
    let trials: usize = o.get("snapshot-trials", 20);
    let posts_after: usize = o.get("posts-after", 3);
    let author = b.author - 1;
    let followers: Vec<u32> = b.followers.iter().map(|&u| u - 1).collect();
    let mut e0: Vec<(u32, u32)> = b.edges.iter().map(|&(u, v)| (u - 1, v - 1)).collect();
    let g = Graph::from_edges(n, &mut e0);
    drop(e0);
    let mut follower = vec![false; n];
    for &f in &followers {
        follower[f as usize] = true;
    }

    // Feeds formed as gff_run forms it, the phones going off while forming with --crash-forming
    let mut persons = Persons::new(seed, author, follower.clone());
    if let Some(s) = o.str("crash-forming") {
        let v: Vec<f64> = s.split(',').map(|x| x.parse().expect("--crash-forming SHARE,JOINED")).collect();
        persons.crash = Some(CrashForming { share: v[0], joined: v[1], rng: PyRandom::seed(seed + 1000), drop: drop_links,
                                             careful: o.has("careful") });
    }
    let mut w = World::new(Store::new(n, PREDS.len()), &g, persons);
    let mut q = Queue::new();
    w.persons.start(&mut w.st, &g, &mut q);
    run(&mut w, &mut q, (days * DAY as f64) as u64);
    drop(q);
    let feeds_st = std::mem::replace(&mut w.st, Store::new(0, PREDS.len()));
    let joined = (0..n as u32).filter(|&a| follower[a as usize] && feeds_st.count_at(a, 0) > 0).count();
    let off0 = if w.persons.off.is_empty() { vec![false; n] } else { w.persons.off.clone() };
    let crashed = w.persons.crashed.as_ref().map(|c| J::obj(vec![
        ("hour", J::F(c.t as f64 / HOUR as f64)), ("joined", J::F(c.joined)), ("off", c.gone.len().into()),
        ("dropped", c.dropped.len().into())]));
    let t_feeds = t0.elapsed().as_secs_f64();

    let designs: Vec<String> = o.str("designs").unwrap_or(DESIGNS).split(',').map(String::from).collect();
    let marks: Vec<f64> = o.str("marks").unwrap_or("0,0.1,0.3,1,2").split(',').map(|x| x.parse().expect("--marks")).collect();
    let mut out_designs = Vec::new();
    let mut all_ok = true;
    for (di, d) in designs.iter().enumerate() {
        let t = Instant::now();
        let design = Design::from_name(d, p_intro);
        let di_global = ["feeds", "resilient_d2", "resilient_d3", "backchannel_d2", "backchannel_d3", "short_p50"]
            .iter().position(|x| x == d).unwrap_or(di) as u64;
        let mut s = Sim::new(design, di_global, &feeds_st, &g, author, &follower, off0.clone(), seed, false);
        s.careful = o.has("careful");
        let mut kv: Vec<(&str, J)> = vec![("members_at_start", s.live_followers().len().into())];
        if o.has("check") && !o.has("crash-forming") {
            // the overlay before the scenario is gff_run's: the same pointers at every agent
            let mut tally = feeds_sim::tally::Tally::new(feeds_sim::contract::ACTS);
            let reference = match design {
                Design::Feeds => feeds_st.clone(),
                Design::Resilient(k) | Design::Backchannel(k) => redundant(&feeds_st, &g, author, k, seed, &mut tally),
                Design::Short(p) => shorten(&feeds_st, &g, author, p, seed, &mut tally).0,
            };
            let same = (0..n as u32).all(|a| {
                let mut x: Vec<u32> = s.st.find(a, 0).map(|t| t[0]).collect();
                let mut y: Vec<u32> = reference.find(a, 0).map(|t| t[0]).collect();
                x.sort_unstable();
                y.sort_unstable();
                x == y
            });
            all_ok &= same;
            kv.push(("overlay_as_gff_run", J::Bool(same)));
        }
        let mut erng = PyRandom::seed(seed + 2000);
        if o.has("crash-forming") {
            kv.push(("crash_forming", J::obj(vec![("snapshot", s.snapshot(&mut erng, trials)),
                                                  ("delivery", s.post_and_measure(posts_after, false))])));
        }
        if let Some(frac) = o.opt::<f64>("crash") {
            kv.push(("crash", crash_after(&mut s, &mut erng, frac, posts_after, trials, drop_links)));
        }
        if let Some(mode) = o.str("churn") {
            let cfg = ChurnConfig { vanish: mode == "vanish", turnover: o.get("turnover", 2.0), marks: marks.clone(),
                                    trials, drop: drop_links };
            let (snaps, n0, agents) = churn(&mut s, &mut erng, &cfg);
            let snaps = J::O(snaps.into_iter().map(|(i, j)| {
                let m = marks[i];
                (if m.fract() == 0.0 { format!("{}", m as i64) } else { format!("{}", m) }, j)
            }).collect());
            let after = s.post_and_measure(posts_after, false);
            kv.push(("churn", J::obj(vec![("mode", J::S(mode.to_string())), ("drop", J::Bool(drop_links)),
                                          ("initial_members", n0.into()), ("agents_at_end", agents.into()),
                                          ("snapshots", snaps), ("delivery_after", after)])));
        }
        if o.has("check") {
            let ok = check(&s);
            all_ok &= ok;
            kv.push(("legal", J::Bool(ok)));
        }
        kv.push(("acts", s.tally.json()));
        kv.push(("seconds", J::F(t.elapsed().as_secs_f64())));
        out_designs.push((d.clone(), J::obj(kv)));
    }
    let total = t0.elapsed().as_secs_f64();
    let f = &b.fam;
    let num = |x: Option<usize>| x.map_or(J::Null, |v| v.into());
    let args = J::obj(vec![
        ("family", J::S(f.family.clone())), ("n", num(f.n)), ("k", num(f.k)), ("m", num(f.m)), ("d", num(f.d)),
        ("rows", num(f.rows)), ("cols", num(f.cols)), ("q", num(f.q)), ("beta", f.beta.map_or(J::Null, J::F)),
        ("exponent", J::F(f.exponent)), ("pmille", (b.pmille as usize).into()), ("gseed", (b.gseed as usize).into()),
        ("seed", (seed as usize).into()), ("days", J::F(days)), ("intro_p", J::F(p_intro)),
        ("crash_forming", o.str("crash-forming").map_or(J::Null, |s| J::S(s.into()))),
        ("crash", o.opt::<f64>("crash").map_or(J::Null, J::F)), ("churn", o.str("churn").map_or(J::Null, |s| J::S(s.into()))),
        ("turnover", J::F(o.get("turnover", 2.0))), ("drop", J::Bool(drop_links)),
        ("careful", J::Bool(o.has("careful"))), ("posts_after", posts_after.into()), ("snapshot_trials", trials.into()),
    ]);
    let j = J::obj(vec![
        ("args", args), ("n", n.into()), ("followers", followers.len().into()), ("feeds_joined", joined.into()),
        ("crashed_forming", crashed.unwrap_or(J::Null)), ("designs", J::O(out_designs)),
        ("stages", J::obj(vec![("feeds", J::F(t_feeds)), ("total", J::F(total)), ("rss_mb", J::F(rss_mb()))])),
        ("engine", J::S("gff_pointers (all Rust)".into())),
    ]);
    let text = j.to_string() + "\n";
    match o.str("json") {
        Some(path) => std::fs::write(path, text).unwrap_or_else(|e| panic!("{}: {}", path, e)),
        None => print!("{}", text),
    }
    eprintln!("gff_pointers: {} n {} g{}: {} followers, Feeds joined {}; {:.1} s{}", f.family, n, b.gseed, followers.len(),
              joined, total, if o.has("check") { if all_ok { ", legal" } else { ", NOT LEGAL" } } else { "" });
}
