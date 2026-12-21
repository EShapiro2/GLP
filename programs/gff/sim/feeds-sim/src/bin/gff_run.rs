//! Every design on one instance, all in Rust (16.12.2026): the graph and the followers (gen.rs, Python's draws for the
//! same graph seed and pmille), the Mesh Feeds contract's mesh formed by the Mesh Feeds core from the contract's
//! record, and every design formed, delivered and measured (designs.rs).  It replaces run_designs_rs.py and its
//! Python instance and driver, and small_audience.py's `designs` and social_bound.py; the json has their fields.
//!
//! usage: gff_run --family F [--n N --k K --beta B --m M --d D --rows R --cols C --q Q --exponent X]
//!                --gseed G (--pmille P | --cap N --pmille P | --thin N) [--seed 1] [--days 5] [--trials 30]
//!                [--crash-levels 0.1,0.2,0.3,0.4,0.5] [--intro-p 0.5] [--designs ...] [--record DIR]
//!                [--edge-order random|sorted] [--bound] [--bound-trials 30] [--json out.json]
//!        gff_run --calibrate --family F ... --gseed G [--target 0.5] [--from 1 --to 1000] [--json out.json]
//!        gff_run ... --dump-instance FILE      (the instance, as run_designs_rs.py writes it, and stop)
//!
//! --cap N: a local audience (the cascade at --pmille stopped at N followers); --thin N: a thin one (the cascade as bond
//! percolation, N to 1.25 N followers); small_audience.py's shapes.  --bound: social_bound.py's yardstick, written
//! under "bound": the live followers joined to the author through live followers' friendships with a share of the
//! followers down, and the cut points of those friendships and of the mesh.

use std::time::Instant;

use feeds_sim::cli::{build, rss_mb, Opts};
use feeds_sim::delivery::Csr;
use feeds_sim::designs::{run_designs, Instance, Params};
use feeds_sim::gen::{adjacency, demand, family, Family};
use feeds_sim::graph::Graph;
use feeds_sim::json::J;
use mesh_core::api::form_mesh;
use mesh_core::rng::PyRandom;

/// social_bound.py's cut_vertices: for each follower, the followers its removal cuts off from the author (iterative
/// Tarjan from the author over nb, agents from 1).  The counts do not depend on the order of the search.
fn cut_vertices(nb: &[Vec<u32>], author: u32, nf: usize) -> J {
    let n = nb.len();
    let (mut idx, mut low, mut size) = (vec![u32::MAX; n], vec![0u32; n], vec![0u64; n]);
    let mut cut = vec![0u64; n];
    let mut is_cut = vec![false; n];
    idx[author as usize] = 0;
    size[author as usize] = 1;
    let mut cnt = 1u32;
    let mut stack: Vec<(u32, u32, usize)> = vec![(author, u32::MAX, 0)];
    while let Some(top) = stack.last_mut() {
        let (u, p) = (top.0, top.1);
        if top.2 < nb[u as usize].len() {
            let v = nb[u as usize][top.2];
            top.2 += 1;
            if v == p {
                continue;
            }
            if idx[v as usize] != u32::MAX {
                low[u as usize] = low[u as usize].min(idx[v as usize]);
            } else {
                idx[v as usize] = cnt;
                low[v as usize] = cnt;
                size[v as usize] = 1;
                cnt += 1;
                stack.push((v, u, 0));
            }
        } else {
            stack.pop();
            if p != u32::MAX {
                low[p as usize] = low[p as usize].min(low[u as usize]);
                size[p as usize] += size[u as usize];
                if low[u as usize] >= idx[p as usize] && p != author {
                    cut[p as usize] += size[u as usize];
                    is_cut[p as usize] = true;
                }
            }
        }
    }
    let mut top: Vec<u64> = (0..n).filter(|&u| is_cut[u]).map(|u| cut[u]).collect();
    top.sort_unstable_by(|a, b| b.cmp(a));
    J::obj(vec![
        ("largest_share", J::F(top.first().map_or(0.0, |&x| x as f64 / nf as f64))),
        ("top10", J::A(top.iter().take(10).map(|&x| (x as usize).into()).collect())),
        ("cut_vertices", top.len().into()),
        ("cutting_off_1pct", top.iter().filter(|&&x| x as f64 >= 0.01 * nf as f64).count().into()),
    ])
}

fn calibrate(o: &Opts, t0: Instant) {
    // the graph once, then pysim.demand's cascade for every pmille from..to, from the same generator state
    let gseed: u64 = o.opt("gseed").expect("--gseed");
    let fam = Family {
        family: o.str("family").expect("--family").to_string(), n: o.opt("n"), k: o.opt("k"), m: o.opt("m"),
        d: o.opt("d"), rows: o.opt("rows"), cols: o.opt("cols"), q: o.opt("q"), beta: o.opt("beta"),
        exponent: o.get("exponent", 2.0),
    };
    let mut grng = PyRandom::seed(gseed);
    let (n, edges) = family(&fam, &mut grng);
    let adj = adjacency(n, &edges);
    let target: f64 = o.get("target", 0.5);
    let (from, to): (u64, u64) = (o.get("from", 1), o.get("to", 1000));
    let mut shares = Vec::new();
    let mut best: Option<(f64, u64, f64)> = None;
    for p in from..=to {
        let mut r = grng.clone();
        let (_, fol) = demand(n, &adj, p, &mut r);
        let sh = fol.iter().filter(|&&x| x).count() as f64 / n as f64;
        shares.push((p.to_string(), J::F(sh)));
        let key = (sh - target).abs();
        if best.map_or(true, |(k, _, _)| key < k) {
            best = Some((key, p, sh));
        }
    }
    let (_, p, sh) = best.unwrap();
    let j = J::obj(vec![("family", J::S(fam.family.clone())), ("n", n.into()), ("graph_seed", (gseed as usize).into()),
                        ("target", J::F(target)), ("pmille", (p as usize).into()), ("share", J::F(sh)),
                        ("seconds", J::F(t0.elapsed().as_secs_f64())), ("shares", J::O(shares))]);
    let text = j.to_string() + "\n";
    match o.str("json") {
        Some(path) => std::fs::write(path, text).unwrap(),
        None => print!("{}", text),
    }
    eprintln!("gff_run calibrate: {} n {} g{}: pmille {} share {:.4}", fam.family, n, gseed, p, sh);
}

fn main() {
    let o = Opts::parse(&["calibrate", "bound"], include_str!("gff_run.rs"));
    feeds_sim::contract::init(o.str("contracts"));
    let t0 = Instant::now();
    if o.has("calibrate") {
        return calibrate(&o, t0);
    }
    let b = build(&o);
    let t_graph = t0.elapsed().as_secs_f64();
    if let Some(path) = o.str("dump-instance") {
        let mut t = format!("n {} author {}\nfollowers {} {}\nedges {}\n", b.n, b.author, b.followers.len(),
                            b.followers.iter().map(|x| x.to_string()).collect::<Vec<_>>().join(" "), b.edges.len());
        for (u, v) in &b.edges {
            t.push_str(&format!("{} {}\n", u, v));
        }
        std::fs::write(path, t).unwrap();
        return;
    }
    let n = b.n;
    let t_instance = t0.elapsed().as_secs_f64();
    let seed: u64 = o.get("seed", 1);
    let days: f64 = o.get("days", 5.0);
    let record = feeds_sim::cli::record(&o);
    let rss_graph = rss_mb();

    // the mesh, formed by the Mesh Feeds core from the contract.  The core takes each agent's first candidate in the
    // order its atoms were added, so the friendships go in a seeded random order (Python handed them over in a set's
    // order, which is as good as random); a sorted order would have everyone ask the lowest-numbered first.
    let mut order = b.edges.clone();
    if o.str("edge-order").unwrap_or("random") == "random" {
        PyRandom::seed(seed.wrapping_add(7_000_000)).shuffle(&mut order);
    }
    let mesh = form_mesh(&record, n, &order, b.author, b.followers.clone(), days, 3, seed);
    drop(order);
    let rss_mesh = rss_mb();
    let t_mesh = t0.elapsed().as_secs_f64();

    // social_bound.py: the followers' own friendships under phones down, their cut points, and the mesh's
    let bound = if o.has("bound") {
        let mut fol = vec![false; n + 1];
        for &u in &b.followers {
            fol[u as usize] = true;
        }
        let mut nb: Vec<Vec<u32>> = vec![Vec::new(); n + 1];
        for &u in &b.followers {
            nb[u as usize] = b.adj[u as usize].iter().copied().filter(|&v| fol[v as usize] || v == b.author).collect();
        }
        nb[b.author as usize] = b.adj[b.author as usize].iter().copied().filter(|&v| fol[v as usize]).collect();
        let trials: usize = o.get("bound-trials", 30);
        let mut rng = PyRandom::seed(1000 + b.gseed);
        let mut reached = Vec::new();
        let nf = b.followers.len();
        for f in [0.1, 0.2, 0.3, 0.4, 0.5] {
            let mut acc = 0.0;
            for _ in 0..trials {
                let mut dead = vec![false; n + 1];
                let mut nd = 0usize;
                for &u in &b.followers {
                    if rng.random() < f {
                        dead[u as usize] = true;
                        nd += 1;
                    }
                }
                let mut seen = vec![false; n + 1];
                seen[b.author as usize] = true;
                let mut st = vec![b.author];
                let mut k = 0usize;
                while let Some(u) = st.pop() {
                    for &v in &nb[u as usize] {
                        if !seen[v as usize] && !dead[v as usize] {
                            seen[v as usize] = true;
                            k += 1;
                            st.push(v);
                        }
                    }
                }
                let live = nf - nd;
                acc += if live > 0 { k as f64 / live as f64 } else { 1.0 };
            }
            reached.push((format!("{}", f), J::F(acc / trials as f64)));
        }
        let cut = cut_vertices(&nb, b.author, nf);
        let afriends = nb[b.author as usize].len();
        drop(nb);
        let mut g: Vec<Vec<u32>> = vec![Vec::new(); n + 1];
        for &u in &mesh.members {
            for &v in &mesh.partners[u as usize] {
                g[u as usize].push(v);
                g[v as usize].push(u);
            }
        }
        let mesh_partners_of_author = g[b.author as usize].len();
        let mesh_cut = cut_vertices(&g, b.author, nf);
        Some(J::obj(vec![("followers", nf.into()), ("reached", J::O(reached)), ("cut", cut),
                         ("author_friends_following", afriends.into()), ("mesh_cut", mesh_cut),
                         ("mesh_partners_of_author", mesh_partners_of_author.into())]))
    } else {
        None
    };

    let mut pairs = Vec::new();
    for &u in &mesh.members {
        for &v in &mesh.partners[u as usize] {
            pairs.push((u - 1, v - 1));
        }
    }
    let keys: Vec<u32> = mesh.members.iter().map(|&u| u - 1).collect();
    let csr = Csr::from_pairs(n, &pairs);
    drop(pairs);
    let (mesh_joined, mesh_events, mesh_secs) = (mesh.joined, mesh.events, mesh.seconds);
    drop(mesh);

    // every design, as feeds_sim runs them
    let levels_s = o.str("crash-levels").unwrap_or("0.1,0.2,0.3,0.4,0.5").to_string();
    let args = b.args(&o, vec![("seed", (seed as usize).into()), ("days", J::F(days)),
                               ("trials", o.get::<usize>("trials", 30).into()), ("crash_levels", J::S(levels_s.clone())),
                               ("record", J::S(record.clone())),
                               ("json", o.str("json").map_or(J::Null, |s| J::S(s.into())))]);
    let (author0, gseed, pmille, family) = (b.author - 1, b.gseed, b.pmille, b.fam.family.clone());
    let followers0: Vec<u32> = b.followers.iter().map(|&u| u - 1).collect();
    let audience = b.audience;
    drop(b.adj);
    let mut e0: Vec<(u32, u32)> = b.edges.iter().map(|&(u, v)| (u - 1, v - 1)).collect();
    drop(b.edges);
    let g = Graph::from_edges(n, &mut e0);
    drop(e0);
    let inst = Instance { n, author: author0, followers: followers0, g, mesh: Some((csr, keys)) };
    let levels: Vec<(String, f64)> = levels_s.split(',').filter(|s| !s.is_empty())
        .map(|s| (s.to_string(), s.parse().expect("a crash level"))).collect();
    let designs: Vec<String> = o.str("designs")
        .unwrap_or("feeds,resilient_d2,resilient_d3,backchannel_d2,backchannel_d3,short_p50,mesh")
        .split(',').map(String::from).collect();
    let p = Params { seed, days, trials: o.get("trials", 30), p_intro: o.get("intro-p", 0.5), levels, designs,
                     options: o.json() };
    let (mut kv, _, mtot) = run_designs(&inst, &p);
    let rss_designs = rss_mb();
    let total = t0.elapsed().as_secs_f64();
    let peak = rss_graph.max(rss_mesh).max(rss_designs);
    kv.push(("args", args));
    kv.push(("audience", audience));
    if let Some(bd) = bound {
        kv.push(("bound", bd));
    }
    kv.push(("rust_core", J::obj(vec![("core_seconds", J::F(mesh_secs)), ("events", (mesh_events as usize).into()),
                                      ("mesh_joined", mesh_joined.into())])));
    kv.push(("stages", J::obj(vec![
        ("instance", J::F(t_instance)), ("graph", J::F(t_graph)), ("mesh_core", J::F(t_mesh - t_instance)),
        ("feeds_sim", J::F(total - t_mesh)), ("total", J::F(total)),
        ("rss_mb_after_instance", J::F(rss_graph)), ("rss_mb_after_mesh", J::F(rss_mesh)),
        ("rss_mb_after_designs", J::F(rss_designs)), ("peak_mb", J::F(peak)),
    ])));
    kv.push(("engine", J::S("gff_run (all Rust)".into())));
    let text = J::obj(kv).to_string() + "\n";
    match o.str("json") {
        Some(path) => std::fs::write(path, text).unwrap_or_else(|e| panic!("{}: {}", path, e)),
        None => print!("{}", text),
    }
    eprintln!("gff_run: {} n {} g{} pmille {}: {} followers, mesh joined {}; instance {:.1} s, mesh {:.1} s, designs {:.1} s, \
               total {:.1} s; memory {:.0} MB at most seen (designs by count {:.0} MB)",
              family, n, gseed, pmille, inst.followers.len(), mesh_joined, t_instance, t_mesh - t_instance,
              total - t_mesh, total, peak, mtot as f64 / 1e6);
}
