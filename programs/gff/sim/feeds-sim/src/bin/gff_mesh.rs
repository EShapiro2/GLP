//! The Mesh Feeds contract's mesh on one instance with its own measures and the scenarios after the run, all in Rust
//! (16.12.2026): the graph and the followers (gen.rs, also --cap and --thin), the main run on the Mesh Feeds core from
//! the contract's record, the measures mesh_core.py's json has (mesh_core's report.rs: metrics, mesh, acts, load,
//! exposure, items, platform), and the core's scenarios (crash while forming, crash after the run, unfollowing or
//! lost phones).  It replaces mesh_core.py and small_audience.py's `mesh`.
//!
//! usage: gff_mesh --family F [family options] --gseed G (--pmille P | --cap N --pmille P | --thin N) [--record DIR]
//!                 [--seed 1] [--days 5] [--items 3] [--removal-trials 100] [--edge-order random|sorted]
//!                 [--crash-forming SHARE,JOINED] [--crash SHARE] [--churn graceful|vanish] [--turnover 2]
//!                 [--marks 0,0.1,0.3,1,2] [--drop] [--posts-after 3] [--snapshot-trials 20] [--json out.json]

use std::time::Instant;

use feeds_sim::cli::{build, rss_mb, Opts};
use mesh_core::api::main_run;
use mesh_core::json::J;
use mesh_core::measures::{post_and_measure, snapshot};
use mesh_core::report::{report, Input};
use mesh_core::rng::{PyRandom, PySum};
use mesh_core::scenarios::{churn, crash_after, ChurnConfig};
use mesh_core::simulate::CrashForming;

fn main() {
    let o = Opts::parse(&["drop"], include_str!("gff_mesh.rs"));
    let t0 = Instant::now();
    let b = build(&o);
    let n = b.n;
    let seed: u64 = o.get("seed", 1);
    let days: f64 = o.get("days", 5.0);
    let items: usize = o.get("items", 3);
    let record = feeds_sim::cli::record(&o);
    let drop_links = o.has("drop");
    let t_instance = t0.elapsed().as_secs_f64();
    let mut follower = vec![false; n + 1];
    for &u in &b.followers {
        follower[u as usize] = true;
    }
    let mut order = b.edges.clone();
    if o.str("edge-order").unwrap_or("random") == "random" {
        PyRandom::seed(seed.wrapping_add(7_000_000)).shuffle(&mut order);
    }
    // mesh_acts.py's generators: the run's random.Random(seed), the crash while forming's seed + 1000, the scenarios'
    // seed + 2000
    let crash = o.str("crash-forming").map(|s| {
        let v: Vec<f64> = s.split(',').map(|x| x.parse().expect("--crash-forming SHARE,JOINED")).collect();
        CrashForming { share: v[0], joined: v[1], rng: PyRandom::seed(seed + 1000), drop: drop_links }
    });
    let (mut pf, mut g, run) = main_run(&record, n, &order, b.author, b.followers.clone(), days, items, seed, crash);
    drop(order);
    let t_run = t0.elapsed().as_secs_f64();
    let rss_run = rss_mb();
    let horizon = days * 86400.0;
    let inp = Input { n, author: b.author, follower: &follower, adj: &b.adj, edges: b.edges.len(), start: 0.0, horizon,
                      removal_trials: o.get("removal-trials", 100), seed };
    let mut kv: Vec<(&str, J)> = report(&pf, &run, &inp);
    if let Some(path) = o.str("dump-run") {
        // the run's record as metrics.py's compute reads it (to check report.rs against metrics.py on the same run)
        let a = b.author;
        let par = |u: u32| mesh_core::simulate::parents(&pf, u);
        let mut t = String::new();
        let jl = |v: &[u32]| format!("[{}]", v.iter().map(|x| x.to_string()).collect::<Vec<_>>().join(","));
        t.push_str(&format!("{{\"n\":{},\"author\":{},\"start\":0.0,\"horizon\":{:?},\"followers\":{},", n, a, horizon, jl(&b.followers)));
        t.push_str(&format!("\"edges\":[{}],", b.edges.iter().map(|(u, v)| format!("[{},{}]", u, v)).collect::<Vec<_>>().join(",")));
        t.push_str(&format!("\"parents\":{{{}}},", (1..=n as u32).filter(|&u| u != a).filter_map(|u| {
            let ps = par(u);
            if ps.is_empty() { None } else { Some(format!("\"{}\":{}", u, jl(&ps))) }
        }).collect::<Vec<_>>().join(",")));
        t.push_str(&format!("\"receipts\":[{}],", pf.rec.receipts.iter().map(|&(u, it, fr, tt)| format!("[{},\"{}\",{},{:?}]", u, pf.names.show(it), fr, tt)).collect::<Vec<_>>().join(",")));
        t.push_str(&format!("\"join\":[{}],", pf.rec.join.iter().map(|&(u, tt)| format!("[{},{:?}]", u, tt)).collect::<Vec<_>>().join(",")));
        t.push_str(&format!("\"attempts\":[{}],", run.attempts.iter().map(|&(u, bb, tt)| format!("[{},{},{:?}]", u, bb, tt)).collect::<Vec<_>>().join(",")));
        t.push_str(&format!("\"refused\":[{}],", (1..=n).filter(|&u| run.refused.get(u).copied().unwrap_or(0) > 0).map(|u| format!("[{},{}]", u, run.refused[u])).collect::<Vec<_>>().join(",")));
        t.push_str(&format!("\"posted\":[{}],", run.posted.iter().map(|&(it, tt)| format!("[\"{}\",{:?}]", pf.names.show(it), tt)).collect::<Vec<_>>().join(",")));
        t.push_str(&format!("\"copies\":[{}]}}", (1..=n as u32).flat_map(|u| mesh_core::simulate::copies(&pf, u).into_iter().map(move |(it, k)| (u, it, k))).map(|(u, it, k)| format!("[{},\"{}\",{}]", u, pf.names.show(it), k)).collect::<Vec<_>>().join(",")));
        std::fs::write(path, t).unwrap();
    }
    let t_measures = t0.elapsed().as_secs_f64();

    let sum = PySum { compensated: false };
    let mut erng = PyRandom::seed(seed + 2000);
    let trials: usize = o.get("snapshot-trials", 20);
    let posts_after: usize = o.get("posts-after", 3);
    if o.has("crash-forming") {
        let c = match run.crashed {
            Some((h, j, off)) => J::obj(vec![("hour", J::F(h)), ("joined", J::F(j)), ("off", off.into())]),
            None => J::Null,
        };
        let s = snapshot(&pf, n, &mut erng, trials, &sum);
        let d = post_and_measure(&mut pf, n, posts_after, horizon, "after_run", &sum);
        kv.push(("crash_forming", J::obj(vec![("crash", c), ("snapshot", s), ("delivery", d)])));
    }
    if let Some(frac) = o.opt::<f64>("crash") {
        kv.push(("crash", crash_after(&mut pf, n, &mut erng, frac, posts_after, horizon, trials, drop_links, &sum)));
    }
    if let Some(mode) = o.str("churn") {
        let marks_s = o.str("marks").unwrap_or("0,0.1,0.3,1,2").to_string();
        let marks: Vec<f64> = marks_s.split(',').map(|x| x.parse().expect("--marks")).collect();
        let cfg = ChurnConfig { vanish: mode == "vanish", turnover: o.get("turnover", 2.0), marks: marks.clone(), trials,
                                drop: drop_links };
        let (snaps, n0, agents) = churn(&mut pf, &mut g, n, &mut erng, &cfg, horizon, &sum);
        let snaps = J::O(snaps.into_iter().map(|(i, j)| {
            let m = marks[i];
            (if m.fract() == 0.0 { format!("{}", m as i64) } else { format!("{}", m) }, j)
        }).collect());
        kv.push(("churn", J::obj(vec![("mode", J::S(mode.to_string())), ("drop", J::Bool(drop_links)),
                                      ("initial_members", n0.into()), ("agents_at_end", agents.into()),
                                      ("snapshots", snaps)])));
    }
    let total = t0.elapsed().as_secs_f64();
    let f = &b.fam;
    let num = |x: Option<usize>| x.map_or(J::Null, |v| v.into());
    let args = J::obj(vec![
        ("record", J::S(record)), ("family", J::S(f.family.clone())), ("n", num(f.n)), ("k", num(f.k)), ("m", num(f.m)),
        ("d", num(f.d)), ("rows", num(f.rows)), ("cols", num(f.cols)), ("q", num(f.q)),
        ("beta", f.beta.map_or(J::Null, J::F)), ("exponent", J::F(f.exponent)), ("pmille", (b.pmille as usize).into()),
        ("gseed", (b.gseed as usize).into()), ("seed", (seed as usize).into()), ("days", J::F(days)),
        ("items", items.into()), ("removal_trials", o.get::<usize>("removal-trials", 100).into()),
        ("cap", num(o.opt("cap"))), ("thin", num(o.opt("thin"))),
        ("crash_forming", o.str("crash-forming").map_or(J::Null, |s| J::S(s.into()))),
        ("crash", o.opt::<f64>("crash").map_or(J::Null, J::F)), ("churn", o.str("churn").map_or(J::Null, |s| J::S(s.into()))),
        ("drop", J::Bool(drop_links)), ("json", o.str("json").map_or(J::Null, |s| J::S(s.into()))),
    ]);
    let audience = b.audience.to_string();
    let mut out: Vec<(&str, J)> = vec![("args", args)];
    out.extend(kv);
    out.push(("stages", J::obj(vec![("instance", J::F(t_instance)), ("run", J::F(t_run - t_instance)),
                                    ("measures", J::F(t_measures - t_run)), ("scenarios", J::F(total - t_measures)),
                                    ("total", J::F(total)), ("rss_mb_after_run", J::F(rss_run)),
                                    ("rss_mb_at_end", J::F(rss_mb()))])));
    out.push(("engine", J::S("gff_mesh (all Rust)".into())));
    let mut text = String::new();
    J::obj(out).write(&mut text);
    // the audience as gen built it (feeds_sim's json type), spliced in before the closing brace
    text.pop();
    text.push_str(&format!(",\"audience\":{}}}\n", audience));
    match o.str("json") {
        Some(path) => std::fs::write(path, text).unwrap_or_else(|e| panic!("{}: {}", path, e)),
        None => print!("{}", text),
    }
    eprintln!("gff_mesh: {} n {} g{}: {} followers, {} joined; run {:.1} s, measures {:.1} s, scenarios {:.1} s; {:.0} MB after the run",
              f.family, n, b.gseed, b.followers.len(), pf.rec.n_join(), t_run - t_instance, t_measures - t_run,
              total - t_measures, rss_run);
}
