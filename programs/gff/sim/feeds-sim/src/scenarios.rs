//! Leaving, joining and phones off after the overlays formed, for the four pointer contracts (17.12.2026): the
//! scenarios gff_mesh runs on the Mesh Feeds contract, here on Feeds, Resilient Feeds, Backchannel Feeds and Short
//! Feeds, each on its own copy of its overlay, with the same draws where the draws do not depend on the overlay.
//!
//! The acts are the contracts' own (contract.rs): Labeled unpoint (Labelled Overlay:3) to drop a pointer, Labeled
//! point friend, Redundant point, Introduce and Shorten to make one.  What the persons want is the model's
//! assumption, kept as close to the Mesh Feeds core's scenarios (`mesh_core::scenarios`) as these contracts allow:
//!   * A phone off takes no part, and an act with a party whose phone is off fails.
//!   * Drop: each live follower pointing to a phone that is gone removes that pointer (Labeled unpoint), as an app
//!     that noticed would (the core's `drop_links_to`).
//!   * Unfollowing (graceful): she removes her pointers (Labeled unpoint).  A friend of the author cannot remove
//!     her friend pointer to the author (Labeled unpoint's roles keep Carol apart from Dave, and Labeled unpoint
//!     self needs that they are not friends): she keeps it and stops willing acts, as the author's friends who do
//!     not follow (counted as "Stops taking part"); Deliver, which no one wills, still goes to her and from her to
//!     those who point to her.  Those pointing to her learn she
//!     left and drop their pointers to her (the Mesh Feeds contract's Leave and Unlink do this by its own acts;
//!     these contracts have no act for it, so it is the persons' will).
//!   * Lost phone (vanish): her phone is off for good (with drop, those pointing to it drop it); she comes back
//!     with a new phone, a new agent with her friends, who does not follow (the core's `new_phone`).
//!   * Repair, to quiescence (the core's `pf.run`): every live follower left with fewer pointers than her design
//!     wants makes them as she did while forming.  With none, Labeled point friend to a friend drawn at random among
//!     those it can commit with; one who finds none waits, and tries again when a friend of hers gets a pointer.
//!     Resilient and Backchannel Feeds then add Redundant point up to d; Short Feeds then shortens (Shorten, with
//!     the introductions it needs) from her and her children, as `persons::shorten` does.
//!     Nothing stops a follower from pointing to her own child, or to one further down: the contracts allow it,
//!     and a follower cannot see her descendants.  Such a cycle is cut off from the author and never repairs, its
//!     members holding pointers; `snapshot` counts it as not connected.
//!   * Joining: someone who does not hold a pointer, with a friend who does and whose phone is on, follows: a friend
//!     of the author takes part at once (her pointer is the friendship's), anyone else tries Labeled point friend to
//!     friends drawn at random, up to 48 tries (the core's `churn`).
//!
//! The draws: the phones off after the run and the turnover's from Python's random.Random(seed + 2000), as gff_mesh;
//! the crash after the run therefore takes the very phones gff_mesh's takes.  The turnover's draws depend on who
//! holds a pointer, so they part from gff_mesh's after the first event.  The repair's own choices: this crate's
//! stream (seed, 60 + design index); the posts': (seed, 7_000_000 + design index * 100 + post).

use std::collections::VecDeque;

use crate::args;
use crate::contract::{self as c, INTRODUCE, POINTER, POINT_FRIEND, REDUNDANT, SCEN_ACTS, SHORTEN, STOP, UNPOINT};
use crate::delivery::{post, Overlay, Post, UNIT};
use crate::graph::{Friends, Graph};
use crate::json::J;
use crate::rng::Rng;
use crate::store::Store;
use crate::tally::Tally;
use mesh_core::rng::{py_round, PyRandom};
use mesh_core::scenarios::Pool;

/// The social graph of a scenario: it grows when a person comes back with a new phone.
pub struct Social {
    adj: Vec<Vec<u32>>,
}

impl Social {
    pub fn from_graph(g: &Graph) -> Social {
        Social { adj: (0..g.n() as u32).map(|u| g.of(u).to_vec()).collect() }
    }

    pub fn n(&self) -> usize {
        self.adj.len()
    }

    /// A new agent with x's friends (a new phone of x's person); returns it.  Lists stay sorted: it is the
    /// largest number yet.
    pub fn new_phone(&mut self, x: u32) -> u32 {
        let new = self.adj.len() as u32;
        let fr = self.adj[x as usize].clone();
        for &f in &fr {
            self.adj[f as usize].push(new);
        }
        self.adj.push(fr);
        new
    }
}

impl Friends for Social {
    fn of(&self, u: u32) -> &[u32] {
        &self.adj[u as usize]
    }
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Design {
    Feeds,
    Resilient(usize),
    Backchannel(usize),
    Short(f64),
}

impl Design {
    /// gff_run's names: feeds, resilient_d2, backchannel_d3, short_p50 (p the introductions' consent).
    pub fn from_name(d: &str, p_intro: f64) -> Design {
        if d == "feeds" {
            Design::Feeds
        } else if let Some(k) = d.strip_prefix("resilient_d") {
            Design::Resilient(k.parse().expect("d"))
        } else if let Some(k) = d.strip_prefix("backchannel_d") {
            Design::Backchannel(k.parse().expect("d"))
        } else if let Some(pp) = d.strip_prefix("short_p") {
            Design::Short(if pp == "50" { p_intro } else { pp.parse::<f64>().expect("p") / 100.0 })
        } else {
            panic!("not a pointer design: {}", d)
        }
    }

    /// The pointers a follower wants.
    pub fn wants(&self) -> usize {
        match *self {
            Design::Resilient(d) | Design::Backchannel(d) => d,
            _ => 1,
        }
    }

    fn redundant(&self) -> Option<usize> {
        match *self {
            Design::Resilient(d) | Design::Backchannel(d) => Some(d),
            _ => None,
        }
    }
}

/// An entry of a scenario's trace: `act` an index in SCEN_ACTS (6 a friend of the author taking part), -1 a phone
/// off [x], -2 a new phone [new, old], -4 she unfollows [x], -3 a step [kind, k] (1 phones off, 2 the repair, 3 a post, 4 a turnover
/// event, 5 the design's own acts after Feeds formed); links: pointers removed (false) and made (true).
pub struct TrEv {
    pub act: i32,
    pub parties: Vec<u32>,
    pub links: Vec<(u32, u32, bool)>,
}

pub const TAKES_PART: i32 = 6;

/// One post after the scenario, for a replay: who holds it, when (units), from whom.
pub struct PostRec {
    pub arr: Vec<(u32, f64, u32)>,
}

pub struct Sim {
    pub design: Design,
    pub st: Store,
    pub g: Social,
    pub author: u32,
    pub follower: Vec<bool>,
    /// has held a pointer since she last followed (the core's `follows`)
    pub joined: Vec<bool>,
    pub off: Vec<bool>,
    /// who points to each phone
    pub kids: Vec<Vec<u32>>,
    pub tally: Tally,
    rng: Rng,
    srng: Rng,
    pub trace: Option<Vec<TrEv>>,
    pub posts: Vec<PostRec>,
    /// The careful repair: a follower does not point to anyone who points to her (she has delivered to them, and
    /// Deliver's record, delivered, is hers).  Off: anyone with a pointer.
    pub careful: bool,
    /// a mark per agent for the work queues, all false between uses (each is cleared as it leaves its queue)
    scratch: Vec<bool>,
    seed: u64,
    di: u64,
}

impl Sim {
    /// The design's overlay built from Feeds' pointers as gff_run builds it (`persons::redundant`, `persons::shorten`,
    /// the same streams), the phones in `off` taking no part.  With none off it is gff_run's overlay.
    pub fn new(design: Design, di: u64, feeds: &Store, g: &Graph, author: u32, follower: &[bool], off: Vec<bool>,
               seed: u64, trace: bool) -> Sim {
        let n = g.n();
        let st = feeds.clone();
        let joined: Vec<bool> = (0..n as u32).map(|a| a != author && follower[a as usize] && c::has_pointer(feeds, a)).collect();
        let mut s = Sim {
            design, st, g: Social::from_graph(g), author, follower: follower.to_vec(), joined, off,
            kids: vec![Vec::new(); n], tally: Tally::new(SCEN_ACTS), rng: Rng::stream(seed, 60 + di),
            srng: Rng::stream(seed, 30), trace: if trace { Some(Vec::new()) } else { None }, posts: Vec::new(), careful: false, scratch: vec![false; n], seed, di,
        };
        for a in 0..n as u32 {
            let ps: Vec<u32> = s.st.find(a, POINTER).map(|x| x[0]).collect();
            for b in ps {
                s.kids[b as usize].push(a);
            }
        }
        match design {
            Design::Feeds => {}
            Design::Resilient(d) | Design::Backchannel(d) => {
                s.step(5, 0);
                s.build_redundant(feeds, d);
            }
            Design::Short(_) => {
                s.step(5, 0);
                let mut movers: Vec<u32> = (0..n as u32)
                    .filter(|&a| s.par(a).map_or(false, |b| b != author)).collect();
                s.srng.shuffle(&mut movers);
                s.shorten_from(movers);
            }
        }
        s
    }

    pub fn agents(&self) -> usize {
        self.st.agents()
    }

    fn on(&self, x: u32) -> bool {
        !self.off[x as usize]
    }

    fn count(&self, a: u32) -> usize {
        self.st.count_at(a, POINTER)
    }

    fn par(&self, a: u32) -> Option<u32> {
        self.st.find(a, POINTER).next().map(|x| x[0])
    }

    fn log(&mut self, act: i32, parties: Vec<u32>, links: Vec<(u32, u32, bool)>) {
        if let Some(t) = self.trace.as_mut() {
            t.push(TrEv { act, parties, links });
        }
    }

    pub fn step(&mut self, kind: u32, k: u32) {
        self.log(-3, vec![kind, k], Vec::new());
    }

    fn linked(&mut self, a: u32, b: u32) {
        self.kids[b as usize].push(a);
        self.joined[a as usize] = true;
    }

    fn unlinked(&mut self, a: u32, b: u32) {
        let k = &mut self.kids[b as usize];
        if let Some(i) = k.iter().position(|&x| x == a) {
            k.swap_remove(i);
        }
    }

    /// Resilient Feeds' pass as `persons::redundant_traced`, with the phones off left out.
    fn build_redundant(&mut self, feeds: &Store, d: usize) {
        let n = self.agents();
        let mut rng = Rng::stream(self.seed, 20 + d as u64);
        let mut order: Vec<u32> = (0..n as u32).filter(|&a| c::has_pointer(feeds, a) && self.on(a)).collect();
        rng.shuffle(&mut order);
        let mut cand = Vec::new();
        for &a in &order {
            cand.clear();
            cand.extend(self.g.of(a).iter().copied()
                .filter(|&b| c::has_pointer(feeds, b) && !self.st.has(a, POINTER, args!(b)) && self.on(b)));
            rng.shuffle(&mut cand);
            for &b in cand.iter().take(d - 1) {
                if self.tally.record(REDUNDANT, c::redundant_point(&mut self.st, &self.g, self.author, d, a, b)).is_ok() {
                    self.linked(a, b);
                    self.log(REDUNDANT as i32, vec![a, b], vec![(a, b, true)]);
                }
            }
        }
    }

    /// Shorten to a fixpoint from `work`, as `persons::shorten_traced` (whoever moved, and her children, try
    /// again), the phones off taking no part.
    fn shorten_from(&mut self, start: Vec<u32>) {
        let p = match self.design {
            Design::Short(p) => p,
            _ => return,
        };
        let author = self.author;
        let mut queued = std::mem::take(&mut self.scratch);
        let mut work: VecDeque<u32> = VecDeque::new();
        for a in start {
            if !queued[a as usize] {
                queued[a as usize] = true;
                work.push_back(a);
            }
        }
        while let Some(a) = work.pop_front() {
            queued[a as usize] = false;
            let b = match self.par(a) {
                Some(b) => b,
                None => continue,
            };
            if b == author || !self.on(a) || !self.on(b) {
                continue;
            }
            let cc = match self.par(b) {
                Some(cc) => cc,
                None => continue,
            };
            if !self.on(cc) || cc == a {
                continue;
            }
            let mut ok = true;
            for (x, y) in [(a, cc), (cc, a)] {
                if self.g.has(x, y) || self.st.has(x, c::KNOWS, args!(y)) {
                    continue;
                }
                if p <= 0.0 || self.st.has(x, c::REFUSED, args!(y)) {
                    ok = false;
                    break;
                }
                let consent = p >= 1.0 || self.srng.chance(p);
                let r = self.tally.record(INTRODUCE, c::introduce(&mut self.st, &self.g, author, b, x, y, consent));
                if r.is_ok() || !consent {
                    self.log(INTRODUCE as i32, vec![x, y, consent as u32], Vec::new());
                }
                if r.is_err() {
                    ok = false;
                    break;
                }
            }
            if !ok || self.tally.record(SHORTEN, c::shorten(&mut self.st, &self.g, author, a, b, cc)).is_err() {
                continue;
            }
            self.unlinked(a, b);
            self.linked(a, cc);
            self.log(SHORTEN as i32, vec![a, b, cc], vec![(a, b, false), (a, cc, true)]);
            if !queued[a as usize] {
                queued[a as usize] = true;
                work.push_back(a);
            }
            let mut ks = self.kids[a as usize].clone();
            ks.sort_unstable();
            for x in ks {
                if !queued[x as usize] {
                    queued[x as usize] = true;
                    work.push_back(x);
                }
            }
        }
        self.scratch = queued;
    }

    pub fn set_off(&mut self, x: u32) {
        if !self.off[x as usize] {
            self.off[x as usize] = true;
            self.log(-1, vec![x], Vec::new());
        }
    }

    /// Each live follower pointing to x drops that pointer (Labeled unpoint); returns who did.
    pub fn drop_links_to(&mut self, x: u32) -> Vec<u32> {
        let mut ks = self.kids[x as usize].clone();
        ks.sort_unstable();
        let mut out = Vec::new();
        for a in ks {
            if !self.on(a) {
                continue;
            }
            if self.tally.record(UNPOINT, c::unpoint(&mut self.st, &self.g, self.author, a, x)).is_ok() {
                self.unlinked(a, x);
                self.log(UNPOINT as i32, vec![a, x], vec![(a, x, false)]);
                out.push(a);
            }
        }
        out
    }

    /// x unfollows: she removes her pointers (a friend of the author stops taking part), and those pointing to
    /// her drop theirs.  Returns those who dropped one.
    pub fn leave(&mut self, x: u32) -> Vec<u32> {
        self.log(-4, vec![x], Vec::new());
        let mut ps: Vec<u32> = self.st.find(x, POINTER).map(|t| t[0]).collect();
        ps.sort_unstable();
        for b in ps {
            if self.tally.record(UNPOINT, c::unpoint(&mut self.st, &self.g, self.author, x, b)).is_ok() {
                self.log(UNPOINT as i32, vec![x, b], vec![(x, b, false)]);
                self.unlinked(x, b);
            } else {
                // her friend pointer to the author, which no act removes while they are friends: she keeps it,
                // and Deliver, which no one wills, still reaches her and is taken from her
                self.tally.record(STOP, Ok(())).ok();
                self.log(STOP as i32, vec![x], Vec::new());
            }
        }
        self.follower[x as usize] = false;
        self.joined[x as usize] = false;
        self.drop_links_to(x)
    }

    /// x's person comes back with a new phone, who does not follow; returns it.
    pub fn new_phone(&mut self, x: u32) -> u32 {
        let new = self.g.new_phone(x);
        let id = self.st.add_agent();
        debug_assert_eq!(id, new);
        self.follower.push(false);
        self.joined.push(false);
        self.off.push(false);
        self.kids.push(Vec::new());
        self.scratch.push(false);
        self.log(-2, vec![new, x], Vec::new());
        // Befriend gives a friend of the author her friend pointer to the author (Labelled Overlay:4)
        if self.g.has(new, self.author) {
            let au = self.author;
            self.st.add(new, POINTER, args!(au));
            self.kids[au as usize].push(new);
        }
        new
    }

    fn wants(&self, a: u32) -> bool {
        a != self.author && self.follower[a as usize] && self.on(a) && self.count(a) < self.design.wants()
    }

    /// One who holds a pointer already (a friend of the author, her friend pointer) takes part.
    fn take_part(&mut self, a: u32) {
        self.joined[a as usize] = true;
        let ps: Vec<(u32, u32, bool)> = self.st.find(a, POINTER).map(|x| (a, x[0], true)).collect();
        self.log(TAKES_PART, vec![a], ps);
    }

    /// Labeled point friend to a friend drawn at random among those it commits with; false if none.
    fn point_some_friend(&mut self, a: u32) -> bool {
        let mut fr = self.g.of(a).to_vec();
        self.rng.shuffle(&mut fr);
        for b in fr {
            let out = if !self.on(b) {
                Err("b's phone is off")
            } else if self.careful && self.st.has(b, POINTER, args!(a)) {
                Err("b points to a")
            } else {
                c::point_friend(&mut self.st, &self.g, self.author, a, b)
            };
            if self.tally.record(POINT_FRIEND, out).is_ok() {
                self.linked(a, b);
                self.log(POINT_FRIEND as i32, vec![a, b], vec![(a, b, true)]);
                return true;
            }
        }
        false
    }

    /// Redundant point to live friends with a pointer, drawn at random, up to d.
    fn add_redundant(&mut self, a: u32, d: usize) {
        if self.count(a) == 0 || self.count(a) >= d {
            return;
        }
        let mut cand: Vec<u32> = self.g.of(a).iter().copied()
            .filter(|&b| self.on(b) && c::has_pointer(&self.st, b) && !self.st.has(a, POINTER, args!(b))
                && !(self.careful && self.st.has(b, POINTER, args!(a)))).collect();
        self.rng.shuffle(&mut cand);
        for b in cand {
            if self.count(a) >= d {
                break;
            }
            if self.tally.record(REDUNDANT, c::redundant_point(&mut self.st, &self.g, self.author, d, a, b)).is_ok() {
                self.linked(a, b);
                self.log(REDUNDANT as i32, vec![a, b], vec![(a, b, true)]);
            }
        }
    }

    /// The repair to quiescence, from those who lost a pointer (see the module's head).
    pub fn settle(&mut self, start: Vec<u32>) {
        let mut inq = std::mem::take(&mut self.scratch);
        let mut work: VecDeque<u32> = VecDeque::new();
        for a in start {
            if !inq[a as usize] {
                inq[a as usize] = true;
                work.push_back(a);
            }
        }
        let mut moved = Vec::new();
        while let Some(a) = work.pop_front() {
            inq[a as usize] = false;
            if !self.wants(a) {
                continue;
            }
            let had = self.count(a);
            if had == 0 && !self.point_some_friend(a) {
                continue;
            }
            if let Some(d) = self.design.redundant() {
                self.add_redundant(a, d);
            }
            if had == 0 {
                moved.push(a);
                let fr = self.g.of(a).to_vec();
                for f in fr {
                    if !inq[f as usize] && self.wants(f) && self.count(f) == 0 {
                        inq[f as usize] = true;
                        work.push_back(f);
                    }
                }
            }
        }
        self.scratch = inq;
        if let Design::Short(_) = self.design {
            let mut w = Vec::new();
            for &a in &moved {
                w.push(a);
                let mut ks = self.kids[a as usize].clone();
                ks.sort_unstable();
                w.extend(ks);
            }
            self.shorten_from(w);
        }
    }

    /// w follows (the core's join: a friend of the author takes part, anyone else tries Labeled point friend up to
    /// 48 times, friends drawn by `erng`); then the design's own pointers, and the repair her pointer allows.
    pub fn join(&mut self, w: u32, erng: &mut PyRandom) -> bool {
        self.follower[w as usize] = true;
        let mut ok = false;
        if self.count(w) > 0 {
            self.take_part(w);
            ok = true;
        } else {
            let fr = self.g.of(w).to_vec();
            for _ in 0..48 {
                let b = fr[erng.randbelow(fr.len())];
                let out = if !self.on(b) { Err("b's phone is off") } else { c::point_friend(&mut self.st, &self.g, self.author, w, b) };
                if self.tally.record(POINT_FRIEND, out).is_ok() {
                    self.linked(w, b);
                    self.log(POINT_FRIEND as i32, vec![w, b], vec![(w, b, true)]);
                    ok = true;
                    break;
                }
            }
        }
        if !ok {
            self.follower[w as usize] = false;
            return false;
        }
        if let Some(d) = self.design.redundant() {
            self.add_redundant(w, d);
        }
        let orphans: Vec<u32> = self.g.of(w).iter().copied().filter(|&f| self.wants(f) && self.count(f) == 0).collect();
        self.settle(orphans);
        self.shorten_from(vec![w]);
        true
    }

    /// The live followers: following, holding a pointer since, phone on.
    pub fn live_followers(&self) -> Vec<u32> {
        (0..self.agents() as u32)
            .filter(|&u| u != self.author && self.follower[u as usize] && self.joined[u as usize] && self.on(u))
            .collect()
    }

    fn overlay(&self) -> Overlay {
        Overlay::from_pointers(&self.st, &self.g, self.author, matches!(self.design, Design::Backchannel(_)))
    }

    /// Hops from the author over Deliver (from each phone to those pointing to it), not through phones off or in
    /// `dead`; -1 where not reached.
    fn depths(&self, dead: Option<&[bool]>) -> Vec<i32> {
        let n = self.agents();
        let mut depth = vec![-1i32; n];
        depth[self.author as usize] = 0;
        let mut q = vec![self.author];
        let mut i = 0;
        while i < q.len() {
            let u = q[i];
            i += 1;
            for &v in &self.kids[u as usize] {
                if depth[v as usize] < 0 && self.on(v) && dead.map_or(true, |d| !d[v as usize]) {
                    depth[v as usize] = depth[u as usize] + 1;
                    q.push(v);
                }
            }
        }
        depth
    }

    /// The core's `snapshot` for pointers: over the live followers, the share the author's items reach over the
    /// pointers as they stand, their depth, the share still reached with a random 10% of the other live phones off as
    /// well (`trials` draws from `erng`, as the core draws them), pointers to phones on and off, the share with no
    /// pointer to a phone on, and those who unfollowed while someone still points to them.
    pub fn snapshot(&self, erng: &mut PyRandom, trials: usize) -> J {
        let n = self.agents();
        let fol = self.live_followers();
        let depth = self.depths(None);
        let con: Vec<u32> = fol.iter().copied().filter(|&u| depth[u as usize] >= 0).collect();
        let live: Vec<u64> = fol.iter().map(|&u| self.st.find(u, POINTER).filter(|x| self.on(x[0])).count() as u64).collect();
        let dead: Vec<u64> = fol.iter().map(|&u| self.st.find(u, POINTER).filter(|x| !self.on(x[0])).count() as u64).collect();
        let others: Vec<u32> = (0..n as u32).filter(|&u| u != self.author && self.on(u)).map(|u| u + 1).collect();
        let k10 = py_round(0.1 * others.len() as f64);
        let mut acc = Vec::with_capacity(trials);
        for _ in 0..trials {
            let mut d10 = vec![false; n];
            for u in erng.sample(&others, k10) {
                d10[(u - 1) as usize] = true;
            }
            let dd = self.depths(Some(&d10));
            let rem: Vec<u32> = con.iter().copied().filter(|&u| !d10[u as usize]).collect();
            acc.push(rem.iter().filter(|&&u| dd[u as usize] >= 0).count() as f64 / rem.len().max(1) as f64);
        }
        let left_linked = (0..n as u32)
            .filter(|&u| u != self.author && self.on(u) && !self.follower[u as usize]
                && self.kids[u as usize].iter().any(|&k| self.on(k)))
            .count();
        let (behind, cycles) = self.cut_off(&depth, &fol);
        let ds: Vec<u64> = con.iter().map(|&u| depth[u as usize] as u64).collect();
        let nf = fol.len().max(1) as f64;
        let mean = |v: &[u64]| if v.is_empty() { 0.0 } else { v.iter().sum::<u64>() as f64 / v.len() as f64 };
        J::obj(vec![
            ("members", fol.len().into()),
            ("connected", (con.len() as f64 / nf).into()),
            ("depth_mean", mean(&ds).into()),
            ("depth_max", (*ds.iter().max().unwrap_or(&0)).into()),
            ("robust_random10", (acc.iter().sum::<f64>() / acc.len().max(1) as f64).into()),
            ("live_links_mean", mean(&live).into()),
            ("dead_links_mean", mean(&dead).into()),
            ("underfilled", (live.iter().filter(|&&l| (l as usize) < self.design.wants()).count() as f64 / nf).into()),
            ("no_live_link", (live.iter().filter(|&&l| l == 0).count() as f64 / nf).into()),
            ("cut_off_behind_a_dead_end", (behind as f64 / nf).into()),
            ("cut_off_in_a_cycle", (cycles as f64 / nf).into()),
            ("leavers_still_linked", left_linked.into()),
        ])
    }

    /// The live followers the author's items do not reach though they hold a pointer to a phone on: those whose
    /// pointers lead, through such followers, to a dead end (a phone off, or one on with no pointer to a phone on),
    /// and the rest, whose pointers only go round among themselves (a cycle the contracts allow and nothing repairs,
    /// each of them holding a pointer).
    fn cut_off(&self, depth: &[i32], fol: &[u32]) -> (usize, usize) {
        let n = self.agents();
        let live_ptr = |u: u32| self.st.find(u, POINTER).any(|x| self.on(x[0]));
        let stray = |u: u32| u != self.author && self.on(u) && depth[u as usize] < 0;
        let mut behind = vec![false; n];
        let mut q: Vec<u32> = (0..n as u32).filter(|&u| u != self.author && (!self.on(u) || (stray(u) && !live_ptr(u))))
            .collect();
        for &u in &q {
            behind[u as usize] = true;
        }
        let mut i = 0;
        while i < q.len() {
            let u = q[i];
            i += 1;
            for &k in &self.kids[u as usize] {
                if !behind[k as usize] && stray(k) {
                    behind[k as usize] = true;
                    q.push(k);
                }
            }
        }
        let pointing: Vec<u32> = fol.iter().copied().filter(|&u| depth[u as usize] < 0 && live_ptr(u)).collect();
        let b = pointing.iter().filter(|&&u| behind[u as usize]).count();
        (b, pointing.len() - b)
    }

    /// The author posts `posts` items over the overlay as it stands, the phones off down (the core's
    /// `post_and_measure`): the share of the live followers who get each, and the hops of each one's first copy.
    pub fn post_and_measure(&mut self, posts: usize, keep: bool) -> J {
        let fol = self.live_followers();
        let ov = self.overlay();
        let n = self.agents();
        let mut p = Post::new(n);
        let mut res = Vec::new();
        let (mut sd, mut sh, mut hx) = (0.0, 0.0, 0u64);
        for i in 0..posts {
            self.step(3, i as u32 + 1);
            let mut rng = Rng::stream(self.seed, 7_000_000 + self.di * 100 + i as u64);
            post(&ov, &self.off, &mut p, &mut rng);
            let hops: Vec<u64> = fol.iter().filter(|&&u| p.holds(u)).map(|&u| p.hops[u as usize] as u64).collect();
            let delivered = hops.len() as f64 / fol.len().max(1) as f64;
            let hm = if hops.is_empty() { 0.0 } else { hops.iter().sum::<u64>() as f64 / hops.len() as f64 };
            let hmax = *hops.iter().max().unwrap_or(&0);
            sd += delivered;
            sh += hm;
            hx = hx.max(hmax);
            res.push(J::obj(vec![("item", J::S(format!("after{}", i + 1))), ("delivered", delivered.into()),
                                 ("hops_mean", hm.into()), ("hops_max", hmax.into()),
                                 ("copies", (p.copies.iter().map(|&x| x as u64).sum::<u64>()).into()),
                                 ("refused_receiver_holds", p.dups.into())]));
            if keep {
                let arr = (0..n as u32).filter(|&v| p.holds(v) && v != self.author)
                    .map(|v| (v, p.arr[v as usize] as f64 / UNIT as f64, p.from[v as usize])).collect();
                self.posts.push(PostRec { arr });
            }
        }
        let np = posts.max(1) as f64;
        J::obj(vec![
            ("followers_on", fol.len().into()),
            ("delivered", (sd / np).into()),
            ("hops_mean", (sh / np).into()),
            ("hops_max", hx.into()),
            ("posts", J::A(res)),
        ])
    }

    /// The acts committed (and tried) since `before`, per event.
    pub fn acts_since(&self, before: &[(u64, u64)], events: usize) -> J {
        let ev = events.max(1) as f64;
        let now = self.tally_counts();
        J::O(SCEN_ACTS.iter().enumerate().filter_map(|(i, name)| {
            let (a, cm) = (now[i].0 - before[i].0, now[i].1 - before[i].1);
            if a == 0 {
                None
            } else {
                Some((name.to_string(), J::obj(vec![("committed", (cm as f64 / ev).into()),
                                                   ("failed", ((a - cm) as f64 / ev).into())])))
            }
        }).collect())
    }

    pub fn tally_counts(&self) -> Vec<(u64, u64)> {
        (0..SCEN_ACTS.len()).map(|i| (self.tally.attempts(i), self.tally.commits(i))).collect()
    }
}

/// gff_mesh's crash after the run on a pointer design: a share of the phones other than the author's off (the same
/// draw), with drop those pointing to them drop the pointers, the repair, and then the author posts.
pub fn crash_after(s: &mut Sim, erng: &mut PyRandom, frac: f64, posts: usize, trials: usize, drop: bool) -> J {
    let n = s.agents();
    let a1 = s.author + 1;
    let others: Vec<u32> = (1..=n as u32).filter(|&u| u != a1).collect();
    let mut gone: Vec<u32> = erng.sample(&others, py_round(frac * others.len() as f64)).into_iter().map(|u| u - 1).collect();
    s.step(1, 0);
    for &x in &gone {
        s.set_off(x);
    }
    let before = s.tally_counts();
    let mut droppers = Vec::new();
    if drop {
        gone.sort_unstable();
        for &x in &gone {
            droppers.extend(s.drop_links_to(x));
        }
    }
    s.step(2, 0);
    s.settle(droppers);
    let snap = s.snapshot(erng, trials);
    let acts = s.acts_since(&before, 1);
    let delivery = s.post_and_measure(posts, true);
    J::obj(vec![("share_off", frac.into()), ("drop", J::Bool(drop)), ("snapshot", snap), ("delivery", delivery),
                ("acts", acts)])
}

pub struct ChurnConfig {
    pub vanish: bool,
    pub turnover: f64,
    pub marks: Vec<f64>,
    pub trials: usize,
    pub drop: bool,
}

/// The core's `churn` on a pointer design: one event at a time, a follower holding a pointer, drawn at random,
/// leaves (unfollows, or loses her phone), the repair runs, and then someone who holds no pointer and has a friend
/// who does follows.  Snapshots when as many have left as each mark times the followers.  Returns the snapshots by
/// mark index, the members at the start and the agents at the end.
pub fn churn(s: &mut Sim, erng: &mut PyRandom, c: &ChurnConfig) -> (Vec<(usize, J)>, usize, usize) {
    let a = s.author;
    let n = s.agents();
    let mut members = Pool::new((0..n as u32).filter(|&u| u != a && s.joined[u as usize] && s.on(u)));
    let mut outside = Pool::new((0..n as u32).filter(|&u| u != a && !s.joined[u as usize] && s.on(u)));
    let n0 = members.len();
    let total = (c.turnover * n0 as f64) as usize;
    let mut want: Vec<(usize, usize)> = Vec::new();
    for (i, &f) in c.marks.iter().enumerate() {
        if f <= c.turnover {
            let e = py_round(f * n0 as f64);
            want.retain(|w| w.0 != e);
            want.push((e, i));
        }
    }
    let mut snaps: Vec<(usize, J)> = Vec::new();
    let mut failed = 0usize;
    let before = s.tally_counts();
    for e in 0..=total {
        if let Some(&(_, i)) = want.iter().find(|w| w.0 == e) {
            let mut kv = match s.snapshot(erng, c.trials) {
                J::O(kv) => kv,
                _ => unreachable!(),
            };
            kv.push(("failed_joins_per_event".into(), if e > 0 { J::F(failed as f64 / e as f64) } else { J::Null }));
            kv.push(("acts_per_event".into(), if e > 0 { s.acts_since(&before, e) } else { J::Null }));
            snaps.retain(|x| x.0 != i);
            snaps.push((i, J::O(kv)));
        }
        if e == total || members.is_empty() {
            break;
        }
        s.step(4, e as u32 + 1);
        let x = members.choice(erng);
        members.remove(x);
        if c.vanish {
            s.set_off(x);
            let droppers = if c.drop { s.drop_links_to(x) } else { Vec::new() };
            let new = s.new_phone(x);
            outside.add(new);
            s.settle(droppers);
        } else {
            let droppers = s.leave(x);
            outside.add(x);
            s.settle(droppers);
        }
        let mut w = None;
        if !outside.is_empty() {
            for _ in 0..1000 {
                let cand = outside.choice(erng);
                if s.g.of(cand).iter().any(|&f| s.joined[f as usize] && s.on(f)) {
                    w = Some(cand);
                    break;
                }
            }
        }
        let w = match w {
            Some(w) => w,
            None => continue,
        };
        if s.join(w, erng) {
            outside.remove(w);
            members.add(w);
        } else {
            failed += 1;
        }
    }
    (snaps, n0, s.agents())
}

/// Nothing pointing anywhere it should not: pointers only to friends or to someone known both ways, at most what
/// the design allows, and the index of who points to whom true to the store.
pub fn check(s: &Sim) -> bool {
    let n = s.agents();
    let mut ok = true;
    for a in 0..n as u32 {
        ok &= s.st.count_at(a, POINTER) <= s.design.wants();
        ok &= s.st.find(a, POINTER).all(|x| c::know_each_other(&s.st, &s.g, a, x[0]) || x[0] == s.author);
        for x in s.st.find(a, POINTER) {
            ok &= s.kids[x[0] as usize].contains(&a);
        }
        ok &= s.kids[a as usize].iter().all(|&k| s.st.has(k, POINTER, args!(a)));
    }
    ok
}
