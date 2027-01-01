//! The social graphs and the demand of the topology study, in Rust (16.12.2026): feeds-topology's pysim.py
//! `family` (g_grid, g_kleinberg, g_ws, g_ba, g_expander) and `demand`, drawn from Python's own generator
//! (mesh_core's PyRandom, seeded as `random.Random(gseed)`), step for step, so that a graph seed and a pmille give the
//! graph and the followers overlays.instance gives in Python.  Agents are numbered from 1 here, as in Python.

use mesh_core::rng::PyRandom;
use std::collections::VecDeque;

pub struct Family {
    pub family: String,
    pub n: Option<usize>,
    pub k: Option<usize>,
    pub m: Option<usize>,
    pub d: Option<usize>,
    pub rows: Option<usize>,
    pub cols: Option<usize>,
    pub q: Option<usize>,
    pub beta: Option<f64>,
    pub exponent: f64,
}

fn norm(u: u32, v: u32) -> (u32, u32) {
    if u < v { (u, v) } else { (v, u) }
}

/// A set of undirected edges, as Python's set of (min, max) pairs: only membership matters to the generators.
fn dedup(mut es: Vec<(u32, u32)>) -> Vec<(u32, u32)> {
    es.sort_unstable();
    es.dedup();
    es
}

pub fn g_grid(r: usize, c: usize) -> (usize, Vec<(u32, u32)>) {
    let n = r * c;
    let mut es = Vec::with_capacity(2 * n);
    for i in 1..=n {
        if i % c != 0 {
            es.push((i as u32, i as u32 + 1));
        }
        if i + c <= n {
            es.push((i as u32, (i + c) as u32));
        }
    }
    (n, dedup(es))
}

pub fn g_kleinberg(r: usize, c: usize, q: usize, x: f64, rng: &mut PyRandom) -> (usize, Vec<(u32, u32)>) {
    let (n, mut es) = g_grid(r, c);
    let dmax = (r - 1) + (c - 1);
    let ws: Vec<f64> = (1..=dmax).map(|d| 4.0 * d as f64 * (d as f64).powf(-x)).collect();
    let tot: f64 = ws.iter().fold(0.0, |a, b| a + b);         // Python 3.9's sum: left to right
    let mut cum = Vec::with_capacity(dmax);
    let mut s = 0.0;
    for w in &ws {
        s += w;
        cum.push(s / tot);
    }
    for u in 1..=n {
        let (ur, uc) = ((u - 1) / c, (u - 1) % c);
        for _ in 0..q {
            let v;
            loop {
                let p = rng.random();
                let (mut lo, mut hi) = (0usize, cum.len() - 1);
                while lo < hi {
                    let mid = (lo + hi) / 2;
                    if cum[mid] < p {
                        lo = mid + 1;
                    } else {
                        hi = mid;
                    }
                }
                let d = (lo + 1) as i64;
                let k = rng.randbelow((4 * d) as usize) as i64;
                let (side, t) = (k / d, k % d);
                let (dr, dc) = [(d - t, t), (-t, d - t), (t - d, -t), (t, t - d)][side as usize];
                let (vr, vc) = (ur as i64 + dr, uc as i64 + dc);
                if 0 <= vr && vr < r as i64 && 0 <= vc && vc < c as i64 {
                    v = (vr as usize * c + vc as usize + 1) as u32;
                    break;
                }
            }
            if v != u as u32 {
                es.push(norm(u as u32, v));
            }
        }
    }
    (n, dedup(es))
}

pub fn g_ws(n: usize, k: usize, beta: f64, rng: &mut PyRandom) -> (usize, Vec<(u32, u32)>) {
    let mut adj: Vec<Vec<u32>> = vec![Vec::new(); n + 1];
    let add = |adj: &mut Vec<Vec<u32>>, a: u32, b: u32| {
        if !adj[a as usize].contains(&b) {
            adj[a as usize].push(b);
        }
    };
    for u in 1..=n {
        for j in 1..=k / 2 {
            let v = ((u - 1 + j) % n + 1) as u32;
            add(&mut adj, u as u32, v);
            add(&mut adj, v, u as u32);
        }
    }
    for j in 1..=k / 2 {
        for u in 1..=n {
            let v = ((u - 1 + j) % n + 1) as u32;
            if rng.random() < beta && adj[u].contains(&v) {
                if adj[u].len() >= n - 1 {
                    continue;
                }
                let w = loop {
                    let w = rng.randint(1, n as u64) as u32;
                    if w != u as u32 && !adj[u].contains(&w) {
                        break w;
                    }
                };
                adj[u].retain(|&x| x != v);
                adj[v as usize].retain(|&x| x != u as u32);
                add(&mut adj, u as u32, w);
                add(&mut adj, w, u as u32);
            }
        }
    }
    let mut es = Vec::new();
    for u in 1..=n {
        for &v in &adj[u] {
            es.push(norm(u as u32, v));
        }
    }
    (n, dedup(es))
}

/// A CPython set of at most 4 small positive ints (8 slots, as a new set has): adds as set_add_entry does with
/// hash(i) = i, and iterates in slot order, which is the order Python's `rep.extend(chosen)` sees.
struct SmallSet {
    t: [u32; 8],
    len: usize,
}

impl SmallSet {
    fn new() -> Self {
        SmallSet { t: [0; 8], len: 0 }
    }
    fn add(&mut self, v: u32) {
        let mask = 7usize;
        let mut perturb = v as usize;
        let mut i = v as usize & mask;
        loop {
            // with 8 slots CPython's linear probes never apply (i + 9 > mask): one slot, then perturb
            if self.t[i] == 0 {
                self.t[i] = v;
                self.len += 1;
                return;
            }
            if self.t[i] == v {
                return;
            }
            perturb >>= 5;
            i = (i.wrapping_mul(5).wrapping_add(1).wrapping_add(perturb)) & mask;
        }
    }
    fn iter(&self) -> impl Iterator<Item = u32> + '_ {
        self.t.iter().copied().filter(|&x| x != 0)
    }
}

pub fn g_ba(n: usize, m: usize, rng: &mut PyRandom) -> (usize, Vec<(u32, u32)>) {
    assert!(m <= 4, "the set order is written for m <= 4");
    let mut es = Vec::with_capacity(n * m);
    let mut rep: Vec<u32> = Vec::with_capacity(2 * n * m);
    let targets: Vec<u32> = (2..m as u32 + 2).collect();
    for &t in &targets {
        es.push((1, t));
    }
    rep.extend(&targets);
    rep.extend(std::iter::repeat(1).take(m));
    for i in m + 2..=n {
        let mut chosen = SmallSet::new();
        while chosen.len < m {
            chosen.add(rep[rng.randbelow(rep.len())]);
        }
        for t in chosen.iter() {
            es.push(norm(i as u32, t));
        }
        rep.extend(chosen.iter());
        rep.extend(std::iter::repeat(i as u32).take(m));
    }
    (n, dedup(es))
}

pub fn g_expander(n: usize, d: usize, rng: &mut PyRandom) -> (usize, Vec<(u32, u32)>) {
    let mut es = Vec::with_capacity(n * d);
    for u in 1..=n as u32 {
        if n <= 2000 {
            // pysim.py: rng.sample([v for v in range(1, n + 1) if v != u], d)
            let pop: Vec<u32> = (1..=n as u32).filter(|&v| v != u).collect();
            for v in rng.sample(&pop, d) {
                es.push(norm(u, v));
            }
            continue;
        }
        let mut others: Vec<u32> = Vec::with_capacity(d);
        while others.len() < d {
            let v = rng.randint(1, n as u64) as u32;
            if v != u && !others.contains(&v) {
                others.push(v);
            }
        }
        for v in others {
            es.push(norm(u, v));
        }
    }
    (n, dedup(es))
}

/// pysim.family: the graph a family's parameters and the generator give.
pub fn family(f: &Family, rng: &mut PyRandom) -> (usize, Vec<(u32, u32)>) {
    let need = |o: Option<usize>, k: &str| o.unwrap_or_else(|| panic!("--{} is needed for {}", k, f.family));
    match f.family.as_str() {
        "grid" => g_grid(need(f.rows, "rows"), need(f.cols, "cols")),
        "kleinberg" => g_kleinberg(need(f.rows, "rows"), need(f.cols, "cols"), need(f.q, "q"), f.exponent, rng),
        "ws" => g_ws(need(f.n, "n"), need(f.k, "k"), f.beta.expect("--beta is needed for ws"), rng),
        "ba" => g_ba(need(f.n, "n"), need(f.m, "m"), rng),
        "expander" => g_expander(need(f.n, "n"), need(f.d, "d"), rng),
        x => panic!("unknown family {}", x),
    }
}

/// Neighbour lists, each sorted (agents from 1; index 0 unused).
pub fn adjacency(n: usize, edges: &[(u32, u32)]) -> Vec<Vec<u32>> {
    let mut adj: Vec<Vec<u32>> = vec![Vec::new(); n + 1];
    for &(u, v) in edges {
        adj[u as usize].push(v);
        adj[v as usize].push(u);
    }
    for a in adj.iter_mut() {
        a.sort_unstable();
    }
    adj
}

/// pysim.demand: the author drawn, his friends and an independent cascade from them with probability pmille/1000.
/// Returns the author and whether each agent follows (index 0 unused; the author not a follower).
pub fn demand(n: usize, adj: &[Vec<u32>], pmille: u64, rng: &mut PyRandom) -> (u32, Vec<bool>) {
    let author = rng.randint(1, n as u64) as u32;
    let mut active = vec![false; n + 1];
    active[author as usize] = true;
    for &f in &adj[author as usize] {
        active[f as usize] = true;
    }
    let mut dq: VecDeque<u32> = adj[author as usize].iter().copied().collect();
    while let Some(u) = dq.pop_front() {
        for &v in &adj[u as usize] {
            if !active[v as usize] && rng.randint(1, 1000) <= pmille {
                active[v as usize] = true;
                dq.push_back(v);
            }
        }
    }
    active[author as usize] = false;
    (author, active)
}

// ---------------------------------------------------------------------------------------------------------------
// Small audiences (small_audience.py, 15.12.2026), in Rust

/// small_audience.py's capped_demand: pysim.demand, draw for draw, stopped once `cap` agents other than the author
/// follow (the author's friends always do).  A local audience: the author's neighbourhood, dense.
pub fn capped_demand(n: usize, adj: &[Vec<u32>], pmille: u64, rng: &mut PyRandom, cap: usize) -> (u32, Vec<bool>) {
    let author = rng.randint(1, n as u64) as u32;
    let mut active = vec![false; n + 1];
    active[author as usize] = true;
    let mut cnt = 0usize;
    for &f in &adj[author as usize] {
        if !active[f as usize] {
            active[f as usize] = true;
            cnt += 1;
        }
    }
    let mut dq: VecDeque<u32> = adj[author as usize].iter().copied().collect();
    while cnt < cap {
        let Some(u) = dq.pop_front() else { break };
        for &v in &adj[u as usize] {
            if !active[v as usize] && rng.randint(1, 1000) <= pmille {
                active[v as usize] = true;
                cnt += 1;
                dq.push_back(v);
                if cnt >= cap {
                    break;
                }
            }
        }
    }
    active[author as usize] = false;
    (author, active)
}

/// A fixed uniform number in [0, 1) for the directed friendship u -> v (splitmix64 of key, u, v), as small_audience.py.
fn fixed_u(key: u64, u: u32, v: u32) -> f64 {
    let mut z = key ^ ((u as u64) << 32) ^ v as u64;
    z = z.wrapping_add(0x9E37_79B9_7F4A_7C15);
    z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
    z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
    z ^= z >> 31;
    z as f64 / 18446744073709551616.0
}

/// small_audience.py's thin_cascade: the cascade with probability p as bond percolation; the followers (the author's
/// friends and those reached), the breadth-first growth stopped once more than `cap` follow.
fn thin_cascade(n: usize, adj: &[Vec<u32>], author: u32, p: f64, key: u64, cap: usize) -> Vec<bool> {
    let mut active = vec![false; n + 1];
    active[author as usize] = true;
    let mut cnt = 0usize;
    for &f in &adj[author as usize] {
        if !active[f as usize] {
            active[f as usize] = true;
            cnt += 1;
        }
    }
    let mut dq: VecDeque<u32> = adj[author as usize].iter().copied().collect();
    while cnt < cap {
        let Some(u) = dq.pop_front() else { break };
        for &v in &adj[u as usize] {
            if !active[v as usize] && fixed_u(key, u, v) < p {
                active[v as usize] = true;
                cnt += 1;
                dq.push_back(v);
            }
        }
    }
    active[author as usize] = false;
    active
}

fn count(x: &[bool]) -> usize {
    x.iter().filter(|&&b| b).count()
}

pub struct Thin {
    pub p: f64,
    pub followers: usize,
    pub followers_just_below: usize,
    pub keys_tried: usize,
    pub overshoots: Vec<usize>,
}

/// small_audience.py's thin_demand: target to 1.25 target followers, thin.  For one draw of the friendships' numbers
/// (a key), the smallest p whose cascade reaches target (30 steps of bisection); keys are drawn until the cascade's
/// jump lands within the slack.  The author is drawn as pysim.demand draws her.
pub fn thin_demand(n: usize, adj: &[Vec<u32>], rng: &mut PyRandom, target: usize) -> (u32, Vec<bool>, Thin) {
    let slack = 1.25;
    let author = rng.randint(1, n as u64) as u32;
    let mut tried: Vec<(f64, usize)> = Vec::new();
    for _ in 0..400 {
        let key = rng.getrandbits64();
        let (mut lo, mut hi) = (0.0f64, 1.0f64);
        for _ in 0..30 {
            let mid = (lo + hi) / 2.0;
            if count(&thin_cascade(n, adj, author, mid, key, target)) >= target {
                hi = mid;
            } else {
                lo = mid;
            }
        }
        let c = count(&thin_cascade(n, adj, author, hi, key, (slack * target as f64) as usize + 1));
        tried.push((hi, c));
        if c as f64 <= slack * target as f64 {
            let fol = thin_cascade(n, adj, author, hi, key, n);
            let below = count(&thin_cascade(n, adj, author, lo, key, n));
            let k = tried.len();
            let info = Thin { p: hi, followers: count(&fol), followers_just_below: below, keys_tried: k,
                              overshoots: tried[..k - 1].iter().map(|t| t.1).collect() };
            return (author, fol, info);
        }
    }
    panic!("thin audience: no key of 400 gives {} to {} followers; tried {:?}", target, (slack * target as f64) as usize,
           &tried[..tried.len().min(20)]);
}
