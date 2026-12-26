//! THE PERSONS: who wants which act, when, choosing what.  These are the model's assumptions, not the contracts';
//! they are the Python models' (feeds-topology's pysim.py and delivery.py, run_designs.py's shorten), so the
//! designs compare with the earlier runs.  Each kind of decision has its own random stream.
//!
//! Feeds' formation (an event run, `Ev`):
//!   * every friend of the author holds her friend pointer to the author from the start (Labelled Overlay:4,
//!     Befriend), followers or not: the friends who do not follow will no act, but the acts no person wills
//!     (Deliver, Redundant point, Shorten, Back forward) are taken for them as for anyone, as the platform takes them;
//!   * every other follower wakes at rate 1 per hour and, while she has no pointer, tries Labeled point friend to a
//!     friend drawn uniformly; it commits if that friend has a pointer at that moment, else she waits for her next
//!     wake.  Nothing after the horizon (--days).
//! Resilient Feeds (`redundant`): after Feeds' formation, the followers with a pointer, in a random order, each add
//! Redundant point to friends with a Feeds pointer, drawn at random, up to d pointers in all.
//! Short Feeds (`shorten`): Feeds' pointers, then Shorten to a fixpoint: a follower whose pointer is to Bob, who
//! points to Carol, asks for the introductions she lacks (Carol to her and her to Carol, each consented with
//! probability p, a refusal never asked again) and re-points to Carol; whoever moved, and her children, try again.
//! Backchannel Feeds has Resilient Feeds' pointers; its clause acts at delivery (delivery.rs).

use std::collections::VecDeque;

use crate::args;
use crate::contract::{self as c, INTRODUCE, POINTER, POINT_FRIEND, REDUNDANT, SHORTEN};
use crate::engine::{Queue, Tick};
use crate::graph::Graph;
use crate::rng::Rng;
use crate::store::{Store, NO};
use crate::tally::Tally;
use mesh_core::rng::{py_round, PyRandom};

pub const SECOND: Tick = 1000;
pub const HOUR: Tick = 3600 * SECOND;
pub const DAY: Tick = 24 * HOUR;

#[derive(PartialEq, Eq, PartialOrd, Ord, Clone, Copy, Debug)]
pub enum Ev {
    /// a may try to point to a friend
    Wake(u32),
}

/// Phones going off for good while Feeds forms, once a share of the followers holds a pointer (gff_mesh's
/// --crash-forming, the same draw: Python's random.Random(seed + 1000) samples the agents other than the author,
/// numbered from 1).  With `drop`, the live followers pointing to a phone off remove that pointer (Labeled unpoint)
/// and, having none, try again at their next wake.
pub struct CrashForming {
    pub share: f64,
    pub joined: f64,
    pub rng: PyRandom,
    pub drop: bool,
    /// the careful repair (scenarios.rs): no pointer to one who points to her
    pub careful: bool,
}

/// What the crash did: its time, the share of the followers then holding a pointer, the phones off, and the
/// pointers dropped (a, the phone off).
pub struct Crashed {
    pub t: Tick,
    pub joined: f64,
    pub gone: Vec<u32>,
    pub dropped: Vec<(u32, u32)>,
}

pub struct Persons {
    /// For a replay: each Labeled point friend committed, (time, a, b); None unless asked for.
    pub trace: Option<Vec<(Tick, u32, u32)>>,
    pub author: u32,
    pub follower: Vec<bool>,
    when: Rng,
    who: Rng,
    /// While forming: phones off (empty unless `crash` is set), followers holding a pointer, and the crash.
    pub crash: Option<CrashForming>,
    pub crashed: Option<Crashed>,
    pub off: Vec<bool>,
    joined: usize,
    n_fol: usize,
}

impl Persons {
    pub fn new(seed: u64, author: u32, follower: Vec<bool>) -> Persons {
        let n_fol = follower.iter().filter(|&&f| f).count();
        Persons { trace: None, author, follower, when: Rng::stream(seed, 10), who: Rng::stream(seed, 11), crash: None,
                  crashed: None, off: Vec::new(), joined: 0, n_fol }
    }

    /// The crash, at the first event once the share is reached (as the Mesh Feeds core checks it).
    fn maybe_crash(&mut self, st: &mut Store, g: &Graph, q: &mut Queue<Ev>) {
        let c = match self.crash.as_mut() {
            Some(c) if self.crashed.is_none() => c,
            _ => return,
        };
        if (self.joined as f64) < c.joined * self.n_fol as f64 {
            return;
        }
        let n = self.follower.len();
        let a1 = self.author + 1;
        let others: Vec<u32> = (1..=n as u32).filter(|&u| u != a1).collect();
        let k = py_round(c.share * others.len() as f64);
        let gone: Vec<u32> = c.rng.sample(&others, k).into_iter().map(|u| u - 1).collect();
        let drop = c.drop;
        self.off = vec![false; n];
        for &x in &gone {
            self.off[x as usize] = true;
        }
        let mut dropped = Vec::new();
        if drop {
            for a in 0..n as u32 {
                if self.off[a as usize] {
                    continue;
                }
                let dead: Vec<u32> = st.find(a, POINTER).map(|x| x[0]).filter(|&x| self.off[x as usize]).collect();
                for &x in &dead {
                    if c::unpoint(st, g, self.author, a, x).is_ok() {
                        dropped.push((a, x));
                    }
                }
                if !dead.is_empty() && self.follower[a as usize] && !c::has_pointer(st, a) {
                    let t = self.wait();
                    q.after(t, Ev::Wake(a));
                }
            }
        }
        let joined = self.joined as f64 / self.n_fol.max(1) as f64;
        self.crashed = Some(Crashed { t: q.now, joined, gone, dropped });
    }

    fn wait(&mut self) -> Tick {
        self.when.expo(1.0 / HOUR as f64) as Tick
    }

    pub fn start(&mut self, st: &mut Store, g: &Graph, q: &mut Queue<Ev>) {
        // Befriend's pointer(Alice, Bob, Bob), labelled by the author, for each of her friends
        for &f in g.of(self.author) {
            st.add(f, POINTER, args!(self.author));
            if self.follower[f as usize] {
                self.joined += 1;
                if let Some(tr) = self.trace.as_mut() {
                    tr.push((0, f, self.author));
                }
            }
        }
        for a in 0..self.follower.len() as u32 {
            if self.follower[a as usize] && !c::has_pointer(st, a) {
                let t = self.wait();
                q.after(t, Ev::Wake(a));
            }
        }
    }

    pub fn handle(&mut self, ev: Ev, st: &mut Store, g: &Graph, tally: &mut Tally, q: &mut Queue<Ev>) {
        if self.crash.is_some() {
            self.maybe_crash(st, g, q);
        }
        match ev {
            Ev::Wake(a) => {
                if c::has_pointer(st, a) || (!self.off.is_empty() && self.off[a as usize]) {
                    return;
                }
                let b = match self.who.choose(g.of(a)) {
                    Some(&b) => b,
                    None => return,
                };
                let out = if !self.off.is_empty() && self.off[b as usize] {
                    Err("b's phone is off")
                } else if self.crash.as_ref().map_or(false, |c| c.careful) && st.has(b, POINTER, args!(a)) {
                    Err("b points to a")
                } else {
                    c::point_friend(st, g, self.author, a, b)
                };
                if tally.record(POINT_FRIEND, out).is_err() {
                    let t = self.wait();
                    q.after(t, Ev::Wake(a));
                } else {
                    self.joined += 1;
                    if let Some(tr) = self.trace.as_mut() {
                        tr.push((q.now, a, b));
                    }
                }
                debug_assert!(c::invariant(st, g, a, 1));
            }
        }
    }
}

/// Resilient Feeds' redundant pointers on a copy of Feeds' store, up to d per follower.
pub fn redundant(feeds: &Store, g: &Graph, author: u32, d: usize, seed: u64, tally: &mut Tally) -> Store {
    redundant_traced(feeds, g, author, d, seed, tally, &mut None)
}

/// For a replay: the acts committed in order, (kind, a, b, c): 1 Redundant point a to b; 2 Introduce, x (a) comes
/// to know y (b), c = 1 with consent, 0 refused; 3 Shorten, a from b to c.
pub type StepTrace = Option<Vec<(u8, u32, u32, u32)>>;

pub fn redundant_traced(feeds: &Store, g: &Graph, author: u32, d: usize, seed: u64, tally: &mut Tally, tr: &mut StepTrace)
    -> Store {
    let mut st = feeds.clone();
    let mut rng = Rng::stream(seed, 20 + d as u64);
    let mut order: Vec<u32> = (0..st.agents() as u32).filter(|&a| c::has_pointer(feeds, a)).collect();
    rng.shuffle(&mut order);
    let mut cand = Vec::new();
    for &a in &order {
        cand.clear();
        cand.extend(g.of(a).iter().copied().filter(|&b| c::has_pointer(feeds, b) && !st.has(a, POINTER, args!(b))));
        rng.shuffle(&mut cand);
        for &b in cand.iter().take(d - 1) {
            if tally.record(REDUNDANT, c::redundant_point(&mut st, g, author, d, a, b)).is_ok() {
                if let Some(t) = tr.as_mut() {
                    t.push((1, a, b, 0));
                }
            }
        }
        debug_assert!(c::invariant(&st, g, a, d));
    }
    st
}

/// Short Feeds: Shorten to a fixpoint on a copy of Feeds' store; returns it and the number of shortenings.
pub fn shorten(feeds: &Store, g: &Graph, author: u32, p: f64, seed: u64, tally: &mut Tally) -> (Store, u64) {
    shorten_traced(feeds, g, author, p, seed, tally, &mut None)
}

pub fn shorten_traced(feeds: &Store, g: &Graph, author: u32, p: f64, seed: u64, tally: &mut Tally, tr: &mut StepTrace)
    -> (Store, u64) {
    let mut st = feeds.clone();
    let n = st.agents();
    let mut rng = Rng::stream(seed, 30);
    let mut par = vec![NO; n];
    let mut children: Vec<Vec<u32>> = vec![Vec::new(); n];
    for a in 0..n as u32 {
        if let Some(x) = st.find(a, POINTER).next() {
            par[a as usize] = x[0];
            children[x[0] as usize].push(a);
        }
    }
    let mut movers: Vec<u32> = (0..n as u32).filter(|&a| par[a as usize] != NO && par[a as usize] != author).collect();
    rng.shuffle(&mut movers);
    let mut queued = vec![false; n];
    for &a in &movers {
        queued[a as usize] = true;
    }
    let mut work: VecDeque<u32> = movers.into_iter().collect();
    let mut shortened = 0;
    while let Some(a) = work.pop_front() {
        queued[a as usize] = false;
        let b = par[a as usize];
        if b == author {
            continue;
        }
        let cc = par[b as usize];
        let mut ok = true;
        for (x, y) in [(a, cc), (cc, a)] {
            if g.has(x, y) || st.has(x, c::KNOWS, args!(y)) {
                continue;
            }
            if p <= 0.0 || st.has(x, c::REFUSED, args!(y)) {
                ok = false;
                break;
            }
            let consent = p >= 1.0 || rng.chance(p);
            // Bob (b), who points to Carol and is pointed to by Alice, introduces them
            let r = tally.record(INTRODUCE, c::introduce(&mut st, g, author, b, x, y, consent));
            if let Some(t) = tr.as_mut() {
                if r.is_ok() || !consent {
                    t.push((2, x, y, consent as u32));
                }
            }
            if r.is_err() {
                ok = false;
                break;
            }
        }
        if !ok || tally.record(SHORTEN, c::shorten(&mut st, g, author, a, b, cc)).is_err() {
            continue;
        }
        if let Some(t) = tr.as_mut() {
            t.push((3, a, b, cc));
        }
        debug_assert!(c::invariant(&st, g, a, 1));
        let kids = &mut children[b as usize];
        let i = kids.iter().position(|&x| x == a).expect("a child of b");
        kids.swap_remove(i);
        children[cc as usize].push(a);
        par[a as usize] = cc;
        shortened += 1;
        if !queued[a as usize] {
            queued[a as usize] = true;
            work.push_back(a);
        }
        let mut ks = children[a as usize].clone();
        ks.sort_unstable();
        for x in ks {
            if !queued[x as usize] {
                queued[x as usize] = true;
                work.push_back(x);
            }
        }
    }
    (st, shortened)
}
