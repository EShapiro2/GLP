//! Measures taken during a scenario (mesh_acts.py's `deliver_graph`, `bfs`, `snapshot`, `post_and_measure`,
//! `stats_delta`).  The measures of the main run (metrics.py's, mesh_shape, load_of, exposure_of) stay in Python.

use crate::json::J;
use crate::platform::{Platform, Stats, COMMITTED, REFUSED, UNANSWERED};
use crate::rng::{mean_count, py_round, PyRandom, PySum};
use crate::schema::PAD;

/// Whom each agent can give the author's items to: the other end of each Dave-link (a Dave-pointer each way,
/// Deliver), and from the author each friend who points to him (Deliver from the author).
pub fn deliver_graph(pf: &Platform, n: usize) -> Vec<Vec<u32>> {
    let (a, pointer, friend) = (pf.author, pf.voc.pointer, pf.voc.friend);
    let mut out = vec![Vec::new(); n + 1];
    for u in 1..=n as u32 {
        for t in pf.st.tuples(u, pointer) {
            let (v, d) = (t[0], t[1]);
            if d != a || v == u {
                continue;
            }
            if v == a {
                if pf.st.has(a, friend, &[u, PAD, PAD]) {
                    out[a as usize].push(u);
                }
            } else if pf.st.has(v, pointer, &[u, a, PAD]) {
                out[u as usize].push(v);
            }
        }
    }
    out
}

/// Hops from src over out, not through dead agents (src itself always at 0); -1 where not reached.
pub fn bfs(out: &[Vec<u32>], src: u32, dead: &[bool]) -> Vec<i32> {
    let mut depth = vec![-1i32; out.len()];
    depth[src as usize] = 0;
    let mut q = vec![src];
    let mut i = 0;
    while i < q.len() {
        let u = q[i];
        i += 1;
        for &v in &out[u as usize] {
            if depth[v as usize] < 0 && !dead[v as usize] {
                depth[v as usize] = depth[u as usize] + 1;
                q.push(v);
            }
        }
    }
    depth
}

/// Over the followers whose phones are on: the share the author's items reach over the links as they stand, their
/// depth, the share still reached with a random 10% of the other phones off as well, live and dead links, and the
/// requests and debts left waiting on phones that are off or on people who left.
pub fn snapshot(pf: &Platform, n: usize, rng: &mut PyRandom, trials: usize, sum: &PySum) -> J {
    const K: usize = 6;
    let a = pf.author;
    let off: Vec<bool> = (0..=n as u32).map(|u| u != 0 && pf.is_off(u)).collect();
    let fol: Vec<u32> = (1..=n as u32).filter(|&u| u != a && !off[u as usize] && pf.follows(u)).collect();
    let mut in_f = vec![false; n + 1];
    for &u in &fol {
        in_f[u as usize] = true;
    }
    let out = deliver_graph(pf, n);
    let depth = bfs(&out, a, &off);
    let con: Vec<u32> = fol.iter().cloned().filter(|&u| depth[u as usize] >= 0).collect();
    let live: Vec<u64> = fol.iter().map(|&u| out[u as usize].iter().filter(|&&v| !off[v as usize]).count() as u64).collect();
    let dead: Vec<u64> = fol.iter().map(|&u| out[u as usize].iter().filter(|&&v| off[v as usize]).count() as u64).collect();
    let mut from_author = vec![false; n + 1];
    for &u in &out[a as usize] {
        from_author[u as usize] = true;
    }
    let others: Vec<u32> = (1..=n as u32).filter(|&u| u != a && !off[u as usize]).collect();
    let k10 = py_round(0.1 * others.len() as f64);
    let mut acc = Vec::with_capacity(trials);
    for _ in 0..trials {
        let mut d10 = off.clone();
        for u in rng.sample(&others, k10) {
            d10[u as usize] = true;
        }
        let dd = bfs(&out, a, &d10);
        let rem: Vec<u32> = con.iter().cloned().filter(|&u| !d10[u as usize]).collect();
        acc.push(rem.iter().filter(|&&u| dd[u as usize] >= 0).count() as f64 / rem.len().max(1) as f64);
    }
    let (mut held_off, mut held_left) = (0u64, 0u64);
    for u in 1..=n as u32 {
        for t in pf.st.tuples_opt(u, pf.voc.link_request) {
            if t[1] == a && in_f[t[0] as usize] {
                if off[u as usize] {
                    held_off += 1;
                } else if !pf.follows(u) {
                    held_left += 1;
                }
            }
        }
    }
    let owed_off: u64 = (1..=n as u32)
        .filter(|&u| off[u as usize])
        .map(|u| pf.st.tuples_opt(u, pf.voc.owes).iter().filter(|t| t[1] == a && in_f[t[0] as usize]).count() as u64)
        .sum();
    let left_linked = (1..=n as u32)
        .filter(|&u| {
            u != a && !off[u as usize] && pf.voc.left.map_or(false, |l| pf.st.has(u, l, &[a, PAD, PAD]))
                && !pf.follows(u) && !out[u as usize].is_empty()
        })
        .count();
    let asking = fol.iter().filter(|&&u| pf.st.tuples_opt(u, pf.voc.asking).iter().any(|t| last(t) == a)).count();
    let ds: Vec<u64> = con.iter().map(|&u| depth[u as usize] as u64).collect();
    let nf = fol.len().max(1) as f64;
    J::obj(vec![
        ("members", fol.len().into()),
        ("connected", (con.len() as f64 / nf).into()),
        ("depth_mean", mean_count(ds.iter().cloned()).into()),
        ("depth_max", (*ds.iter().max().unwrap_or(&0)).into()),
        ("robust_random10", sum.mean(&acc).into()),
        ("live_links_mean", mean_count(live.iter().cloned()).into()),
        ("dead_links_mean", mean_count(dead.iter().cloned()).into()),
        ("underfilled", (live.iter().filter(|&&l| (l as usize) < K - 1).count() as f64 / nf).into()),
        ("no_live_link", (fol.iter().zip(&live).filter(|(&u, &l)| l == 0 && !from_author[u as usize]).count() as f64 / nf).into()),
        ("asking", asking.into()),
        ("requests_waiting_on_a_phone_off", held_off.into()),
        ("requests_held_by_leavers", held_left.into()),
        ("introductions_owed_by_a_phone_off", owed_off.into()),
        ("leavers_still_linked", left_linked.into()),
    ])
}

/// A tuple's last real argument (Python's t[-1]).
fn last(t: &[u32; 3]) -> u32 {
    *t.iter().rev().find(|&&v| v != PAD).unwrap()
}

/// The author posts POSTS items, each run to quiescence: the share of the followers whose phones are on who hold
/// it, and the hops of the copy each got first.
pub fn post_and_measure(pf: &mut Platform, n: usize, posts: usize, t: f64, tag: &str, sum: &PySum) -> J {
    let a = pf.author;
    let fol: Vec<u32> = (1..=n as u32).filter(|&u| u != a && !pf.is_off(u) && pf.follows(u)).collect();
    let mut res = Vec::new();
    let mut acc: Vec<(f64, f64, u64)> = Vec::new();
    for i in 0..posts {
        let name = format!("{}{}", tag, i + 1);
        let it = pf.names.id(&name);
        let post = pf.voc.post;
        pf.mark(crate::platform::TR_STEP, vec![3, i as u32 + 1]);
        pf.will(post, &[("Alice", a), ("Item", it)], t);
        pf.run(t);
        let mut giver = vec![u32::MAX; pf.agents() + 1];
        for &(x, j, g, _) in &pf.rec.receipts {
            if j == it {
                giver[x as usize] = g;
            }
        }
        let mut hops: Vec<u64> = Vec::new();
        for &u in &fol {
            let (mut h, mut v) = (0u64, u);
            let mut seen = crate::hash::FSet::default();
            while (v as usize) < giver.len() && giver[v as usize] != u32::MAX && !seen.contains(&v) {
                seen.insert(v);
                v = giver[v as usize];
                h += 1;
            }
            if v == a && giver[u as usize] != u32::MAX {
                hops.push(h);
            }
        }
        let item = pf.voc.item;
        let got = fol.iter().filter(|&&u| item.map_or(false, |p| pf.st.has(u, p, &[it, a, PAD]))).count();
        let delivered = got as f64 / fol.len().max(1) as f64;
        let hm = mean_count(hops.iter().cloned());
        let hx = *hops.iter().max().unwrap_or(&0);
        acc.push((delivered, hm, hx));
        res.push(J::obj(vec![("item", J::S(name)), ("delivered", delivered.into()), ("hops_mean", hm.into()), ("hops_max", hx.into())]));
    }
    let np = acc.len().max(1) as f64;
    J::obj(vec![
        ("followers_on", fol.len().into()),
        ("delivered", (sum.sum(acc.iter().map(|r| r.0)) / np).into()),
        ("hops_mean", (sum.sum(acc.iter().map(|r| r.1)) / np).into()),
        ("hops_max", (acc.iter().map(|r| r.2).max().unwrap_or(0)).into()),
        ("posts", J::A(res)),
    ])
}

/// Per act, the committed, refused and unanswered attempts since `before`, per event.
pub fn stats_delta(pf: &Platform, before: &Stats, events: usize) -> J {
    let ev = events.max(1) as f64;
    let mut out = Vec::new();
    for &si in &pf.stats.order {
        let v = pf.stats.counts[si];
        let b = before.counts[si];
        let d: Vec<f64> = [COMMITTED, REFUSED, UNANSWERED].iter().map(|&f| (v[f] - b[f]) as f64 / ev).collect();
        if d.iter().any(|&x| x != 0.0) {
            out.push((pf.sch[si].name.clone(), J::obj(vec![("committed", d[0].into()), ("refused", d[1].into()), ("unanswered", d[2].into())])));
        }
    }
    J::O(out)
}
