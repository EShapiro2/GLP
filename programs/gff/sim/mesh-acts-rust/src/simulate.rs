//! A run (mesh_acts.py's `simulate`): the social graph as Befriend leaves it, the persons' events (each follower
//! wakes at rate 1 per hour and, while she does not follow, asks to Follow through a friend drawn at random, who
//! first introduces the author to her where the friend knows the author and Follow needs it; the
//! author posts a day apart on average; or an sGLP run's own follows and posts, replayed), the platform run to
//! quiescence after each, and phones going off while the mesh forms.

use std::cmp::{Ordering, Reverse};
use std::collections::BinaryHeap;

use crate::platform::Platform;
use crate::rng::{py_round, PyRandom};
use crate::scenarios::drop_links_to;
use crate::schema::{Tup, PAD};

/// The social graph, each agent's friends in increasing order (`adj` in simulate, `adjs` in main).
pub struct Graph {
    pub adj: Vec<Vec<u32>>,
}

impl Graph {
    pub fn new(n: usize, edges: &[(u32, u32)]) -> Self {
        let mut adj: Vec<Vec<u32>> = vec![Vec::new(); n + 1];
        for &(u, v) in edges {
            adj[u as usize].push(v);
            adj[v as usize].push(u);
        }
        for a in adj.iter_mut() {
            a.sort_unstable();
            let k = a.len();
            a.dedup();
            assert_eq!(k, a.len(), "an edge given twice");
            a.shrink_to_fit();
        }
        Graph { adj }
    }

    pub fn friends(&self, x: u32) -> &[u32] {
        &self.adj[x as usize]
    }

    pub fn befriend(&mut self, x: u32, y: u32) {
        for (a, b) in [(x, y), (y, x)] {
            while self.adj.len() <= a as usize {
                self.adj.push(Vec::new());
            }
            let v = &mut self.adj[a as usize];
            if let Err(p) = v.binary_search(&b) {
                v.insert(p, b);
            }
        }
    }
}

/// Load the social graph into the state, as Befriend with Labelled Overlay:4 leaves it: knows, friend and the
/// friend pointer both ways, edges in the order given (the Python set's own order, which fixes the atoms' order).
pub fn befriend_all(pf: &mut Platform, edges: &[(u32, u32)]) {
    let (knows, friend, pointer) = (pf.voc.knows, pf.voc.friend, pf.voc.pointer);
    for &(u, v) in edges {
        for (x, y) in [(u, v), (v, u)] {
            pf.st.add(x, knows, [y, PAD, PAD]);
            pf.st.add(x, friend, [y, PAD, PAD]);
            pf.st.add(x, pointer, [y, y, PAD]);
        }
    }
    pf.st.shrink();
}

/// The persons' events: generated (followers waking, `items` posts), or replayed from an sGLP run.
pub enum Persons {
    Generated { items: Vec<u32> },
    Replay { follows: Vec<(f64, u32, u32)>, posts: Vec<(u32, f64)> },
}

/// Phones going off once a share of the followers has joined (--crash-forming), with their own generator.
pub struct CrashForming {
    pub share: f64,
    pub joined: f64,
    pub rng: PyRandom,
    pub drop: bool,
}

pub struct RunConfig {
    pub start: f64,
    pub horizon: f64,
    pub hour: f64,
    pub day: f64,
    /// The followers (roles), in increasing order; they wake when the events are generated.
    pub followers: Vec<u32>,
    pub persons: Persons,
    pub crash: Option<CrashForming>,
}

/// What a run records beyond the platform's own record.
pub struct Run {
    pub events: u64,
    /// Each follower's Follow attempts (time, the friend asked), followers in the order of their first attempt.
    pub attempt_order: Vec<u32>,
    pub attempts: Vec<(u32, u32, f64)>,
    pub refused_order: Vec<u32>,
    pub refused: Vec<u32>,
    pub posted: Vec<(u32, f64)>,
    /// --crash-forming: (hour, share of the followers joined, phones off).
    pub crashed: Option<(f64, f64, usize)>,
    pub wall: f64,
}

#[derive(PartialEq)]
struct Event {
    t: f64,
    seq: u64,
    kind: Kind,
}

#[derive(PartialEq)]
enum Kind {
    Wake(u32),
    Follow(u32, u32),
    Post(u32),
}

impl Eq for Event {}
impl PartialOrd for Event {
    fn partial_cmp(&self, o: &Self) -> Option<Ordering> {
        Some(self.cmp(o))
    }
}
impl Ord for Event {
    fn cmp(&self, o: &Self) -> Ordering {
        self.t.total_cmp(&o.t).then(self.seq.cmp(&o.seq))
    }
}

pub fn simulate(pf: &mut Platform, g: &Graph, mut cfg: RunConfig) -> Run {
    let t0 = std::time::Instant::now();
    let n = pf.agents();
    let author = pf.author;
    for &f in g.friends(author) {
        pf.rec.join(f, 0.0); // the friend pointer to the author (Labelled Overlay:4)
    }
    let mut ev: BinaryHeap<Reverse<Event>> = BinaryHeap::new();
    let mut seq = 0u64;
    let mut push = |ev: &mut BinaryHeap<Reverse<Event>>, t: f64, kind: Kind| {
        ev.push(Reverse(Event { t, seq, kind }));
        seq += 1;
    };
    match &cfg.persons {
        Persons::Generated { items } => {
            for &u in &cfg.followers {
                let t = cfg.start + pf.rng.expovariate(1.0 / cfg.hour);
                push(&mut ev, t, Kind::Wake(u));
            }
            let mut t = cfg.start;
            for &it in items {
                t += pf.rng.expovariate(1.0 / cfg.day);
                push(&mut ev, t, Kind::Post(it));
            }
        }
        Persons::Replay { follows, posts } => {
            for &(t, u, b) in follows {
                push(&mut ev, t, Kind::Follow(u, b));
            }
            for &(it, t) in posts {
                push(&mut ev, t, Kind::Post(it));
            }
        }
    }
    let n_fol = cfg.followers.len();
    let post = pf.voc.post;
    let mut run = Run {
        events: 0, attempt_order: Vec::new(), attempts: Vec::new(), refused_order: Vec::new(),
        refused: vec![0; n + 1], posted: Vec::new(), crashed: None, wall: 0.0,
    };
    let mut n_att = vec![0u32; n + 1];
    let mut following = vec![false; n + 1];
    while let Some(Reverse(e)) = ev.pop() {
        if e.t > cfg.horizon {
            break;
        }
        let t = e.t;
        run.events += 1;
        if let Some(c) = cfg.crash.as_mut() {
            if run.crashed.is_none() && pf.rec.n_join() as f64 >= c.joined * n_fol as f64 {
                let others: Vec<u32> = (1..=n as u32).filter(|&u| u != author).collect();
                let k = py_round(c.share * others.len() as f64);
                let mut gone = c.rng.sample(&others, k);
                for &x in &gone {
                    pf.set_off(x);
                }
                if c.drop {
                    gone.sort_unstable();
                    for &y in &gone {
                        drop_links_to(pf, y, t);
                    }
                    pf.run(t);
                }
                run.crashed = Some((t / cfg.hour, pf.rec.n_join() as f64 / n_fol.max(1) as f64, pf.n_off));
            }
        }
        let who = match e.kind {
            Kind::Wake(u) | Kind::Follow(u, _) => Some(u),
            Kind::Post(_) => None,
        };
        if who.map_or(false, |u| pf.is_off(u)) {
            continue;
        }
        match e.kind {
            Kind::Post(it) => {
                pf.will(post, &[("Alice", author), ("Item", it)], t);
                run.posted.push((it, t));
            }
            Kind::Wake(u) | Kind::Follow(u, _) => {
                if following[u as usize] {
                    continue;
                }
                let bb = match e.kind {
                    Kind::Follow(_, b) => b,
                    _ => {
                        let fr = g.friends(u);
                        if fr.is_empty() {
                            continue;
                        }
                        fr[pf.rng.randbelow(fr.len())]
                    }
                };
                if n_att[u as usize] == 0 {
                    run.attempt_order.push(u);
                }
                n_att[u as usize] += 1;
                run.attempts.push((u, bb, t));
                if pf.will_follow(u, bb, t) {
                    following[u as usize] = true;
                } else {
                    if run.refused[u as usize] == 0 {
                        run.refused_order.push(u);
                    }
                    run.refused[u as usize] += 1;
                    if let Kind::Wake(_) = e.kind {
                        let t2 = t + pf.rng.expovariate(1.0 / cfg.hour);
                        push(&mut ev, t2, Kind::Wake(u));
                    }
                }
            }
        }
        pf.run(t);
    }
    run.wall = t0.elapsed().as_secs_f64();
    run
}

/// The Dave-pointers of x to the author's mesh, as parents for metrics.py (the author's friend pointer included).
pub fn parents(pf: &Platform, u: u32) -> Vec<u32> {
    let mut ps: Vec<u32> =
        pf.st.tuples(u, pf.voc.pointer).iter().filter(|t: &&Tup| t[1] == pf.author && t[0] != u).map(|t| t[0]).collect();
    ps.sort_unstable();
    ps
}

/// The copies x holds of each of the author's items, items in the order first received.
pub fn copies(pf: &Platform, u: u32) -> Vec<(u32, u32)> {
    let mut c: Vec<(u32, u32)> = Vec::new();
    for t in pf.st.tuples(u, pf.voc.item_from) {
        if t[1] == pf.author {
            match c.iter_mut().find(|e| e.0 == t[0]) {
                Some(e) => e.1 += 1,
                None => c.push((t[0], 1)),
            }
        }
    }
    c
}
