//! The main run's measures in Rust (16.12.2026), in place of metrics.py's `compute` and mesh_acts.py's `mesh_shape`,
//! `load_of`, `exposure_of` and `acts_table`, with the same names and definitions, so that a json from `gff_mesh`
//! reads as mesh_core.py's.  Left out: metrics.py's social-graph measures (spectral gap, sampled distances), which
//! describe the graph and not the run, and its reference overlays (the capped greedy trees); `graph` keeps the
//! degrees.  The random draws (robustness) are this module's own, so a run matches mesh_core.py's in distribution.

use std::collections::VecDeque;

use crate::json::J;
use crate::platform::{Platform, ATTEMPTS, COMMITTED, LINK, REFUSED, UNANSWERED, YIELDED};
use crate::rng::PyRandom;
use crate::simulate::{copies, parents, Run};

/// metrics.py's `stats`: count, mean, median, p90, p99, min, max of the finite values.
pub fn stats_f(mut xs: Vec<f64>) -> J {
    xs.retain(|x| x.is_finite());
    if xs.is_empty() {
        return J::obj(vec![("count", 0usize.into())]);
    }
    xs.sort_by(|a, b| a.partial_cmp(b).unwrap());
    let k = xs.len();
    let q = |p: f64| xs[((p * (k - 1) as f64 + 0.5).floor() as usize).min(k - 1)];
    let mean = xs.iter().sum::<f64>() / k as f64;
    J::obj(vec![("count", k.into()), ("mean", J::F(mean)), ("median", J::F(q(0.5))), ("p90", J::F(q(0.9))),
                ("p99", J::F(q(0.99))), ("min", J::F(xs[0])), ("max", J::F(xs[k - 1]))])
}

/// The same for counts, written as integers where metrics.py's would be.
pub fn stats_u(xs: Vec<u64>) -> J {
    if xs.is_empty() {
        return J::obj(vec![("count", 0usize.into())]);
    }
    let mut xs = xs;
    xs.sort_unstable();
    let k = xs.len();
    let q = |p: f64| xs[((p * (k - 1) as f64 + 0.5).floor() as usize).min(k - 1)] as usize;
    let mean = xs.iter().sum::<u64>() as f64 / k as f64;
    J::obj(vec![("count", k.into()), ("mean", J::F(mean)), ("median", q(0.5).into()), ("p90", q(0.9).into()),
                ("p99", q(0.99).into()), ("min", (xs[0] as usize).into()), ("max", (xs[k - 1] as usize).into())])
}

fn gini(xs: &[u64]) -> f64 {
    let mut s: Vec<u64> = xs.to_vec();
    s.sort_unstable();
    let k = s.len();
    let tot: u64 = s.iter().sum();
    if k == 0 || tot == 0 {
        return 0.0;
    }
    let cum: f64 = s.iter().enumerate().map(|(i, &x)| (i + 1) as f64 * x as f64).sum();
    2.0 * cum / (k as f64 * tot as f64) - (k as f64 + 1.0) / k as f64
}

/// Breadth-first distances from src over adj (agents from 1), only through `allowed` if given; -1 unreached.
fn bfs(adj: &[Vec<u32>], src: u32, allowed: Option<&[bool]>) -> Vec<i32> {
    let mut d = vec![-1i32; adj.len()];
    d[src as usize] = 0;
    let mut q = VecDeque::from([src]);
    while let Some(u) = q.pop_front() {
        for &v in &adj[u as usize] {
            if d[v as usize] < 0 && allowed.map_or(true, |a| a[v as usize]) {
                d[v as usize] = d[u as usize] + 1;
                q.push_back(v);
            }
        }
    }
    d
}

/// metrics.py's `overlay_depths`: hops to the author through each agent's pointers, the least over its parents.
fn overlay_depths(author: u32, children: &[Vec<u32>], dead: Option<&[bool]>) -> Vec<i32> {
    let mut d = vec![-1i32; children.len()];
    if dead.map_or(false, |x| x[author as usize]) {
        return d;
    }
    d[author as usize] = 0;
    let mut q = VecDeque::from([author]);
    while let Some(u) = q.pop_front() {
        for &c in &children[u as usize] {
            if d[c as usize] < 0 && !dead.map_or(false, |x| x[c as usize]) {
                d[c as usize] = d[u as usize] + 1;
                q.push_back(c);
            }
        }
    }
    d
}

pub struct Input<'a> {
    pub n: usize,
    pub author: u32,
    /// follower[u], agents from 1
    pub follower: &'a [bool],
    /// the social graph's neighbour lists, agents from 1
    pub adj: &'a [Vec<u32>],
    pub edges: usize,
    pub start: f64,
    pub horizon: f64,
    pub removal_trials: usize,
    pub seed: u64,
}

/// `metrics`, `mesh`, `load`, `exposure`, `acts`, `items` and `platform`, as mesh_core.py's json has them.
pub fn report(pf: &Platform, run: &Run, x: &Input) -> Vec<(&'static str, J)> {
    let (n, a) = (x.n, x.author);
    let d_list: Vec<u32> = (1..=n as u32).filter(|&u| x.follower[u as usize]).collect();
    let nd = d_list.len().max(1) as f64;
    let mut members = x.follower.to_vec();
    members[a as usize] = true;
    let par: Vec<Vec<u32>> = (0..=n as u32).map(|u| if u == 0 || u == a { Vec::new() } else { parents(pf, u) }).collect();
    let mut children: Vec<Vec<u32>> = vec![Vec::new(); n + 1];
    for (u, ps) in par.iter().enumerate() {
        for &p in ps {
            children[p as usize].push(u as u32);
        }
    }

    // demand
    let dist_g = bfs(x.adj, a, None);
    let best = bfs(x.adj, a, Some(&members));
    let mut clus = 0.0;
    for &u in &d_list {
        let fs: Vec<u32> = x.adj[u as usize].iter().copied().filter(|&v| x.follower[v as usize]).collect();
        if fs.len() >= 2 {
            let mut tri = 0u64;
            for &v in &fs {
                for &w in &x.adj[v as usize] {
                    if x.follower[w as usize] && fs.binary_search(&w).is_ok() {
                        tri += 1;
                    }
                }
            }
            let k = fs.len() as f64;
            clus += (2 * (tri / 2)) as f64 / (k * (k - 1.0));
        }
    }
    let inf = |d: i32| if d < 0 { f64::INFINITY } else { d as f64 };
    let demand = J::obj(vec![
        ("followers", d_list.len().into()), ("share", J::F(d_list.len() as f64 / n as f64)),
        ("author_degree", x.adj[a as usize].len().into()),
        ("connected_through_followers", J::F(d_list.iter().filter(|&&u| best[u as usize] >= 0).count() as f64 / nd)),
        ("clustering_among_followers", J::F(if d_list.is_empty() { 0.0 } else { clus / d_list.len() as f64 })),
        ("social_distance", stats_f(d_list.iter().map(|&u| inf(dist_g[u as usize])).collect())),
        ("best_tree_depth", stats_f(d_list.iter().map(|&u| inf(best[u as usize])).collect())),
    ]);

    // M1 reach
    let depth = overlay_depths(a, &children, None);
    let posted: Vec<(u32, f64)> = {
        let mut p = run.posted.clone();
        p.sort_by(|x, y| x.1.partial_cmp(&y.1).unwrap());
        p
    };
    let mut got = std::collections::HashSet::new();
    let mut sender = std::collections::HashMap::new();
    let mut arrive = Vec::new();
    for &(u, it, from, t) in &pf.rec.receipts {
        got.insert((u, it));
        sender.insert((u, it), from);
        if x.follower[u as usize] {
            if let Some(&(_, tp)) = posted.iter().find(|p| p.0 == it) {
                arrive.push((t - tp) / 3600.0);
            }
        }
    }
    let holding = J::O(posted.iter().map(|&(it, _)| (pf.names.show(it), J::F(
        d_list.iter().filter(|&&u| got.contains(&(u, it))).count() as f64 / nd))).collect());
    let all_items = if posted.is_empty() { J::Null } else {
        J::F(d_list.iter().filter(|&&u| posted.iter().all(|&(it, _)| got.contains(&(u, it)))).count() as f64 / nd)
    };
    let reach = J::obj(vec![
        ("following", J::F(d_list.iter().filter(|&&u| !par[u as usize].is_empty()).count() as f64 / nd)),
        ("connected", J::F(d_list.iter().filter(|&&u| depth[u as usize] >= 0).count() as f64 / nd)),
        ("holding_each_item", holding), ("holding_all_items", all_items), ("items_posted", posted.len().into()),
    ]);

    // M2 paths
    let mut hops_by_item = Vec::new();
    for &(it, _) in &posted {
        // item_hops: hops by the senders back to the author
        let mut hops = vec![-1i64; n + 1];
        hops[a as usize] = 0;
        let mut hs = Vec::new();
        for &u in &d_list {
            let mut chain = Vec::new();
            let mut cur = u;
            let mut val = -1i64;
            loop {
                if hops[cur as usize] >= 0 {
                    val = hops[cur as usize];
                    break;
                }
                match sender.get(&(cur, it)) {
                    Some(&s) if !chain.contains(&cur) => {
                        chain.push(cur);
                        cur = s;
                    }
                    _ => break,
                }
            }
            if val >= 0 {
                for (k, &c) in chain.iter().rev().enumerate() {
                    hops[c as usize] = val + 1 + k as i64;
                }
            }
            if hops[u as usize] >= 0 {
                hs.push(hops[u as usize] as u64);
            }
        }
        hops_by_item.push((pf.names.show(it), stats_u(hs)));
    }
    let dep: Vec<u64> = d_list.iter().filter(|&&u| depth[u as usize] >= 0).map(|&u| depth[u as usize] as u64).collect();
    let direct = d_list.iter().filter(|&&u| par[u as usize].contains(&a)).count() as f64 / nd;
    let paths = J::obj(vec![
        ("overlay_depth", stats_u(dep)),
        ("hops_by_item", J::O(hops_by_item)),
        ("stretch_over_social_graph", stats_f(d_list.iter().filter(|&&u| depth[u as usize] >= 0 && dist_g[u as usize] > 0)
            .map(|&u| depth[u as usize] as f64 / dist_g[u as usize] as f64).collect())),
        ("stretch_over_best_tree", stats_f(d_list.iter().filter(|&&u| depth[u as usize] >= 0 && best[u as usize] > 0)
            .map(|&u| depth[u as usize] as f64 / best[u as usize] as f64).collect())),
        ("direct_to_author", J::F(direct)),
    ]);

    // M3 time
    let mut join = vec![f64::NAN; n + 1];
    for &(u, t) in &pf.rec.join {
        join[u as usize] = t;
    }
    let mut joins: Vec<f64> = d_list.iter().filter(|&&u| !join[u as usize].is_nan())
        .map(|&u| (join[u as usize] - x.start).max(0.0)).collect();
    joins.sort_by(|p, q| p.partial_cmp(q).unwrap());
    let at_share = |p: f64| if joins.is_empty() { J::Null } else {
        let k = ((p * joins.len() as f64).ceil() as i64 - 1).max(0) as usize;
        J::F(joins[k] / 3600.0)
    };
    let time = J::obj(vec![
        ("arrival_hours_after_post", stats_f(arrive)),
        ("join_hour", stats_f(joins.iter().map(|t| t / 3600.0).collect())),
        ("start_hour", J::F(x.start / 3600.0)), ("graph_built_hour", J::Null),
        ("hour_50pct_of_eventual", at_share(0.5)), ("hour_90pct_of_eventual", at_share(0.9)),
        ("hour_99pct_of_eventual", at_share(0.99)), ("horizon_hours", J::F(x.horizon / 3600.0)),
    ]);

    // M4 copies
    let mut cps = Vec::new();
    let mut dup = 0u64;
    for u in 1..=n as u32 {
        for (_, k) in copies(pf, u) {
            if x.follower[u as usize] {
                cps.push(k as u64);
            }
            if k > 1 {
                dup += (k - 1) as u64;
            }
        }
    }

    // M5 fan-out
    let fan: Vec<u64> = (1..=n as u32).filter(|&u| members[u as usize]).map(|u| children[u as usize].len() as u64).collect();
    let mut sends = fan.clone();
    sends.sort_unstable_by(|p, q| q.cmp(p));
    let top = ((0.01 * sends.len() as f64).ceil() as usize).max(1);
    let tot_sends: u64 = sends.iter().sum();
    let load_m = J::obj(vec![
        ("author_children", children[a as usize].len().into()), ("children", stats_u(fan.clone())), ("gini", J::F(gini(&fan))),
        ("followers_relaying", J::F(d_list.iter().filter(|&&u| !children[u as usize].is_empty()).count() as f64 / nd)),
        ("top1pct_share_of_sends", J::F(sends[..top.min(sends.len())].iter().sum::<u64>() as f64 / tot_sends.max(1) as f64)),
        ("idle_relaying", (1..=n as u32).filter(|&u| u != a && !x.follower[u as usize] && !children[u as usize].is_empty()).count().into()),
    ]);

    // M7 robustness, M9 cut off
    let others: Vec<u32> = (1..=n as u32).filter(|&u| u != a).collect();
    let base: Vec<u32> = d_list.iter().copied().filter(|&u| depth[u as usize] >= 0).collect();
    let mut rng = PyRandom::seed(x.seed.wrapping_add(5_000_000));
    let mut by_fan: Vec<u32> = others.clone();
    by_fan.sort_by_key(|&u| std::cmp::Reverse(children[u as usize].len()));     // stable: ties by number
    let mut rob = Vec::new();
    for f in [0.01, 0.05, 0.1, 0.2] {
        let k = ((f * others.len() as f64).round() as usize).max(1).min(others.len());
        let mut acc = Vec::new();
        let mut dead = vec![false; n + 1];
        for _ in 0..x.removal_trials {
            let s = rng.sample(&others, k);
            for &u in &s {
                dead[u as usize] = true;
            }
            let dd = overlay_depths(a, &children, Some(&dead));
            let rem: Vec<&u32> = base.iter().filter(|&&u| !dead[u as usize]).collect();
            if !rem.is_empty() {
                acc.push(rem.iter().filter(|&&&u| dd[u as usize] >= 0).count() as f64 / rem.len() as f64);
            }
            for &u in &s {
                dead[u as usize] = false;
            }
        }
        for &u in &by_fan[..k] {
            dead[u as usize] = true;
        }
        let dd = overlay_depths(a, &children, Some(&dead));
        let rem: Vec<&u32> = base.iter().filter(|&&u| !dead[u as usize]).collect();
        let targeted = if rem.is_empty() { J::Null } else {
            J::F(rem.iter().filter(|&&&u| dd[u as usize] >= 0).count() as f64 / rem.len() as f64)
        };
        let random = if acc.is_empty() { J::Null } else { J::F(acc.iter().sum::<f64>() / acc.len() as f64) };
        rob.push((format!("{}", f), J::obj(vec![("random", random), ("targeted", targeted)])));
    }
    let robustness = J::obj(vec![
        ("still_connected_after_removal", J::O(rob)),
        ("two_or_more_parents", J::F(d_list.iter().filter(|&&u| par[u as usize].len() >= 2).count() as f64 / nd)),
        ("cut_off", J::F(d_list.iter().filter(|&&u| !par[u as usize].is_empty() && depth[u as usize] < 0).count() as f64 / nd)),
    ]);

    // M10 formation, M12 exposure (metrics.py's)
    let mut att: Vec<Vec<u32>> = vec![Vec::new(); n + 1];
    for &(u, b, _) in &run.attempts {
        att[u as usize].push(b);
    }
    let acts_attempts = J::O(pf.stats.order.iter().map(|&si| (pf.sch[si].name.clone(), (pf.stats.counts[si][ATTEMPTS] as usize).into())).collect());
    let formation = J::obj(vec![
        ("attempts_per_follower", stats_u(d_list.iter().map(|&u| att[u as usize].len() as u64).collect())),
        ("refused_per_follower", stats_u(d_list.iter().map(|&u| run.refused.get(u as usize).copied().unwrap_or(0) as u64).collect())),
        ("attempts_total", run.attempts.len().into()), ("acts", acts_attempts),
        ("last_join_hour", joins.last().map_or(J::Null, |t| J::F(t / 3600.0))),
    ]);
    let exposed: Vec<u64> = d_list.iter().map(|&u| {
        let mut s: Vec<u32> = att[u as usize].clone();
        s.extend(&par[u as usize]);
        s.sort_unstable();
        s.dedup();
        s.len() as u64
    }).collect();
    let exposure_m = J::obj(vec![("people_who_learned", stats_u(exposed)), ("author_learns", J::F(direct))]);

    let deg: Vec<u64> = (1..=n).map(|u| x.adj[u].len() as u64).collect();
    let graph = J::obj(vec![("n", n.into()), ("edges", x.edges.into()), ("degree", stats_u(deg))]);
    let metrics = J::obj(vec![("graph", graph), ("demand", demand), ("reach", reach), ("paths", paths), ("time", time),
                              ("copies", stats_u(cps)), ("load", load_m), ("robustness", robustness),
                              ("formation", formation), ("exposure", exposure_m)]);

    // mesh_shape
    let voc = &pf.voc;
    let dave = |u: u32| -> Vec<u32> { pf.st.tuples(u, voc.pointer).iter().filter(|t| t[1] == a && t[0] != u).map(|t| t[0]).collect() };
    let mut degm = vec![0u64; n + 1];
    let mut links = 0u64;
    let mut between_friends = 0u64;
    let mut member_cnt = 0usize;
    let mut beyond = Vec::new();
    let mut open_req = 0u64;
    for &u in &d_list {
        let pu = dave(u);
        if pu.iter().any(|&v| v != a) {
            member_cnt += 1;
        }
        for &v in &pu {
            if v != a && u < v && pf.st.tuples(v, voc.pointer).iter().any(|t| t[0] == u && t[1] == a) {
                links += 1;
                degm[u as usize] += 1;
                degm[v as usize] += 1;
                if pf.st.tuples(u, voc.friend).iter().any(|t| t[0] == v) {
                    between_friends += 1;
                }
            }
        }
        let fr: Vec<u32> = pf.st.tuples(u, voc.friend).iter().map(|t| t[0]).collect();
        beyond.push(pf.st.tuples(u, voc.knows).iter().filter(|t| t[0] != a && !fr.contains(&t[0])).count() as u64);
        if let Some(p) = voc.asking {
            open_req += pf.st.tuples(u, p).iter().filter(|t| {
                let last = t.iter().rposition(|&z| z != crate::schema::PAD).map(|i| t[i]);
                last == Some(a)
            }).count() as u64;
        }
    }
    let mut held = 0u64;
    if let Some(p) = voc.link_request {
        for u in 1..=n as u32 {
            held += pf.st.tuples(u, p).iter().filter(|t| t[1] == a).count() as u64;
        }
    }
    let mut hist: Vec<(u64, u64)> = Vec::new();
    for &u in &d_list {
        match hist.iter_mut().find(|h| h.0 == degm[u as usize]) {
            Some(h) => h.1 += 1,
            None => hist.push((degm[u as usize], 1)),
        }
    }
    hist.sort_unstable();
    let receipts = pf.rec.receipts.iter().filter(|r| x.follower[r.0 as usize]).count();
    let si = |name: &str| pf.sch.iter().position(|s| s.name == name);
    let att_of = |name: &str| si(name).map_or(0, |i| pf.stats.counts[i][ATTEMPTS]);
    let mesh = J::obj(vec![
        ("followers", d_list.len().into()), ("in_mesh", member_cnt.into()), ("links", (links as usize).into()),
        ("links_between_friends", (between_friends as usize).into()),
        ("links_per_follower_hist", J::O(hist.iter().map(|&(k, c)| (k.to_string(), (c as usize).into())).collect())),
        ("links_per_follower_mean", J::F(d_list.iter().map(|&u| degm[u as usize]).sum::<u64>() as f64 / nd)),
        ("requests_open_at_end", (open_req as usize).into()), ("requests_held_at_end", (held as usize).into()),
        ("known_beyond_friends_mean", J::F(beyond.iter().sum::<u64>() as f64 / beyond.len().max(1) as f64)),
        ("known_beyond_friends_max", (beyond.iter().copied().max().unwrap_or(0) as usize).into()),
        ("receipts", receipts.into()),
        ("deliver_attempts_per_receipt", J::F((att_of("deliver") + att_of("deliver_from_the_author")) as f64 / receipts.max(1) as f64)),
        ("duplicate_copies", (dup as usize).into()),
    ]);

    // load_of
    let nf = d_list.len().max(1) as f64;
    let mut per = Vec::new();
    for &(it, _) in &run.posted {
        let mut cp: Vec<(u32, u32)> = Vec::new();
        let mut of: Vec<(u32, u32)> = Vec::new();
        for (&(u, i), &(c, r)) in pf.giver.iter() {
            if i == it {
                cp.push((u, c));
                of.push((u, c + r));
            }
        }
        let get = |v: &[(u32, u32)]| v.iter().find(|e| e.0 == a).map_or(0, |e| e.1);
        let mut oth: Vec<u32> = cp.iter().filter(|e| e.0 != a && e.1 > 0).map(|e| e.1).collect();
        let mut otho: Vec<u32> = of.iter().filter(|e| e.0 != a && e.1 > 0).map(|e| e.1).collect();
        oth.sort_unstable();
        otho.sort_unstable();
        let q = |xs: &[u32]| if xs.is_empty() { 0 } else { xs[((0.99 * xs.len() as f64) as usize).min(xs.len() - 1)] };
        per.push(vec![
            ("author_copies", get(&cp) as f64), ("author_offers", get(&of) as f64),
            ("busiest_copies", *oth.last().unwrap_or(&0) as f64), ("busiest_offers", *otho.last().unwrap_or(&0) as f64),
            ("p99_copies", q(&oth) as f64), ("p99_offers", q(&otho) as f64),
            ("copies_per_follower", cp.iter().filter(|e| e.0 != a).map(|e| e.1 as f64).sum::<f64>() / nf),
            ("offers_per_follower", of.iter().filter(|e| e.0 != a).map(|e| e.1 as f64).sum::<f64>() / nf),
        ]);
    }
    let items_j: Vec<J> = run.posted.iter().zip(per.iter()).map(|(&(it, _), p)| {
        let mut kv = vec![("item".to_string(), J::S(pf.names.show(it)))];
        kv.extend(p.iter().map(|(k, v)| (k.to_string(), J::F(*v))));
        J::O(kv)
    }).collect();
    let keys = ["author_copies", "author_offers", "busiest_copies", "busiest_offers", "p99_copies", "p99_offers",
                "copies_per_follower", "offers_per_follower"];
    let agg = |f: &dyn Fn(&[f64]) -> f64| if per.is_empty() { J::O(vec![]) } else {
        J::O(keys.iter().enumerate().map(|(i, k)| (k.to_string(), J::F(f(&per.iter().map(|p| p[i].1).collect::<Vec<_>>())))).collect())
    };
    let load = J::obj(vec![("items", J::A(items_j)),
                           ("mean", agg(&|v: &[f64]| v.iter().sum::<f64>() / v.len() as f64)),
                           ("max", agg(&|v: &[f64]| v.iter().cloned().fold(f64::MIN, f64::max)))]);

    // exposure_of
    let link_bit = pf.act_order.iter().position(|&x| x == LINK).map(|i| 1u32 << i);
    let (mut tot, mut now, mut former, mut other) = (Vec::new(), Vec::new(), Vec::new(), Vec::new());
    let mut by_act: Vec<(String, f64)> = Vec::new();
    for &u in &d_list {
        let cur: Vec<u32> = dave(u).into_iter().filter(|&v| v != a).collect();
        let (told, ever): (Vec<(u32, u32)>, Vec<u32>) = match pf.told.get(&u) {
            Some((_, parties)) => (parties.clone(), parties.iter().filter(|p| link_bit.map_or(false, |b| p.1 & b != 0)).map(|p| p.0).collect()),
            None => (Vec::new(), Vec::new()),
        };
        tot.push(told.len() as f64);
        now.push(cur.iter().filter(|v| told.iter().any(|p| p.0 == **v)).count() as f64);
        former.push(ever.iter().filter(|v| !cur.contains(v)).count() as f64);
        other.push(told.iter().filter(|p| !ever.contains(&p.0) && !cur.contains(&p.0)).count() as f64);
        for (i, &act) in pf.act_order.iter().enumerate() {
            if act == LINK {
                continue;
            }
            let c = told.iter().filter(|p| p.1 & (1 << i) != 0 && !ever.contains(&p.0) && !cur.contains(&p.0)).count() as f64;
            if c > 0.0 {
                let nm = pf.sch[act as usize].name.clone();
                match by_act.iter_mut().find(|e| e.0 == nm) {
                    Some(e) => e.1 += c,
                    None => by_act.push((nm, c)),
                }
            }
        }
    }
    by_act.sort_by(|p, q| q.1.partial_cmp(&p.1).unwrap());
    let m = |v: &[f64]| v.iter().sum::<f64>() / v.len().max(1) as f64;
    let mut ts = tot.clone();
    ts.sort_by(|p, q| p.partial_cmp(q).unwrap());
    let exposure = J::obj(vec![
        ("people_who_learned_mean", J::F(m(&tot))),
        ("p90", J::F(if ts.is_empty() { 0.0 } else { ts[(0.9 * ts.len() as f64) as usize] })),
        ("max", J::F(ts.last().copied().unwrap_or(0.0))),
        ("current_partners", J::F(m(&now))), ("former_partners", J::F(m(&former))), ("others", J::F(m(&other))),
        ("others_by_act", J::O(by_act.into_iter().map(|(k, v)| (k, J::F(v / nf))).collect())),
    ]);

    // acts_table
    let mut rows: Vec<(u64, J)> = pf.stats.order.iter().map(|&i| {
        let c = pf.stats.counts[i];
        (c[ATTEMPTS], J::obj(vec![("act", J::S(pf.sch[i].name.clone())), ("attempts", (c[ATTEMPTS] as usize).into()),
                                   ("committed", (c[COMMITTED] as usize).into()), ("refused", (c[REFUSED] as usize).into()),
                                   ("yielded", (c[YIELDED] as usize).into()), ("unanswered", (c[UNANSWERED] as usize).into())]))
    }).collect();
    rows.sort_by(|p, q| q.0.cmp(&p.0));
    let acts = J::A(rows.into_iter().map(|r| r.1).collect());

    let items = J::O(posted.iter().map(|&(it, tp)| (pf.names.show(it), J::obj(vec![
        ("posted_hour", J::F(tp / 3600.0)),
        ("joined_by_then", J::F(pf.rec.join.iter().filter(|j| j.1 <= tp).count() as f64 / nf)),
    ]))).collect());
    let platform = J::obj(vec![("rounds", (pf.rounds as usize).into()), ("max_rounds_at_one_instant", (pf.max_rounds as usize).into()),
                               ("events", (run.events as usize).into()), ("core_wall_s", J::F(run.wall))]);
    vec![("metrics", metrics), ("mesh", mesh), ("acts", acts), ("load", load), ("exposure", exposure), ("items", items),
         ("platform", platform)]
}
