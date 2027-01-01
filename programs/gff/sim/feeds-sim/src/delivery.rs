//! Delivery of one post over a design's overlay, event by event, with phones down: Deliver (Feeds:2), Back
//! forward (Backchannel Feeds:1), and for the mesh Plumtree's ids and pulls.  The persons act at once: a phone that
//! first holds the post sends it on immediately.  The model is feeds-topology's delivery.py `post` (no message
//! loss, no retransmission, no quota):
//!   * a phone that first holds the post sends a copy to every phone that points to it (Deliver; the mesh: its tree
//!     links), except phones it got the post or an id from;
//!   * a Backchannel phone that got the post by Deliver sends it to the other phones it points to (Back forward);
//!   * the mesh's phones send an id on their other links; a phone with an id but no copy waits TAU, pulls from the
//!     first that announced, then the next after another TAU, until it holds the post;
//!   * copies are sent blindly, so one can reach a phone that holds the post already: the contract refuses that
//!     Deliver (the receiver must lack the item) and it is counted as a duplicate; every copy sent is counted;
//!   * every message takes 1 + U(0, 1) time units; a phone that is down receives and sends nothing.
//! Time is integer ticks, a million to the unit.

use std::cmp::Reverse;
use std::collections::BinaryHeap;

use crate::contract::{self, POINTER};
use crate::graph::Friends;
use crate::engine::{run, Model, Queue, Tick};
use crate::rng::Rng;
use crate::store::{Store, NO};

pub const UNIT: Tick = 1_000_000;
pub const TAU: Tick = 3 * UNIT;
const NEVER: Tick = Tick::MAX;

/// Lists per agent in one array (compressed rows).
#[derive(Default)]
pub struct Csr {
    off: Vec<u32>,
    adj: Vec<u32>,
}

impl Csr {
    /// From (row, value) pairs over rows 0..n; each row keeps its pairs' order.
    pub fn from_pairs(n: usize, pairs: &[(u32, u32)]) -> Csr {
        let mut off = vec![0u32; n + 1];
        for &(r, _) in pairs {
            off[r as usize + 1] += 1;
        }
        for i in 0..n {
            off[i + 1] += off[i];
        }
        let mut fill = off.clone();
        let mut adj = vec![0u32; pairs.len()];
        for &(r, v) in pairs {
            adj[fill[r as usize] as usize] = v;
            fill[r as usize] += 1;
        }
        Csr { off, adj }
    }

    pub fn empty(n: usize) -> Csr {
        Csr { off: vec![0; n + 1], adj: Vec::new() }
    }

    pub fn of(&self, u: u32) -> &[u32] {
        &self.adj[self.off[u as usize] as usize..self.off[u as usize + 1] as usize]
    }

    pub fn total(&self) -> usize {
        self.adj.len()
    }

    pub fn bytes(&self) -> usize {
        (self.off.capacity() + self.adj.capacity()) * 4
    }
}

pub struct Overlay {
    pub author: u32,
    /// who gets a copy from each phone
    pub down: Csr,
    /// Backchannel: whom each phone points to (Back forward); else empty
    pub up: Csr,
    /// the mesh: whom each phone sends an id to; else empty
    pub lazy: Csr,
    /// the phones in the overlay, the author not among them
    pub members: Vec<u32>,
}

impl Overlay {
    /// From the author-pointers in a store: Deliver goes from each pointed-to phone to the phone pointing to it,
    /// and Back forward (with `back`) from a phone to the others it points to, each where its schema's atoms
    /// other than the post's state hold (`contract::static_guard`); the post's state is the delivery's.
    pub fn from_pointers<G: Friends + ?Sized>(st: &Store, g: &G, author: u32, back: bool) -> Overlay {
        let n = st.agents();
        let k = contract::contracts();
        let (mut down, mut up, mut members) = (Vec::new(), Vec::new(), Vec::new());
        for a in 0..n as u32 {
            let mut any = false;
            for x in st.find(a, POINTER) {
                if contract::static_guard(&k.deliver, st, g, author, &[("Alice", a), ("Bob", x[0]), ("Carol", author)]) {
                    down.push((x[0], a));
                }
                if back && contract::static_guard(&k.back_forward, st, g, author,
                                                  &[("Alice", a), ("Carol", x[0]), ("Dave", author)]) {
                    up.push((a, x[0]));
                }
                any = true;
            }
            if any && a != author {
                members.push(a);
            }
        }
        Overlay { author, down: Csr::from_pairs(n, &down), up: Csr::from_pairs(n, &up), lazy: Csr::empty(n), members }
    }

    /// The mesh delivered Plumtree-style: a copy along the first-arrival tree of one fault-free post, an id on every
    /// other link.  `links`: each phone's partners (the author's: those linked to her); `keys`: the phones in the
    /// mesh, the author among them.
    pub fn plumtree(links: &Csr, keys: &[u32], n: usize, author: u32, rng: &mut Rng) -> Overlay {
        let sender = first_arrival(links, n, author, rng);
        let mut tree = Vec::new();
        for v in 0..n as u32 {
            let u = sender[v as usize];
            if u != NO {
                tree.push((u, v));
                tree.push((v, u));
            }
        }
        tree.sort_unstable();
        tree.dedup();
        let down = Csr::from_pairs(n, &tree);
        let mut lazy = Vec::new();
        let members: Vec<u32> = keys.iter().copied().filter(|&u| u != author).collect();
        for u in 0..n as u32 {
            for &w in links.of(u) {
                if down.of(u).binary_search(&w).is_err() {
                    lazy.push((u, w));
                }
            }
        }
        Overlay { author, down, up: Csr::empty(n), lazy: Csr::from_pairs(n, &lazy), members }
    }

    pub fn bytes(&self) -> usize {
        self.down.bytes() + self.up.bytes() + self.lazy.bytes() + self.members.capacity() * 4
    }
}

/// Dijkstra from src, each hop taking 1 + U(0, 1) units: the sender of each phone's first copy (NO if none).
pub fn first_arrival(out: &Csr, n: usize, src: u32, rng: &mut Rng) -> Vec<u32> {
    let mut t = vec![NEVER; n];
    let mut sender = vec![NO; n];
    let mut done = vec![false; n];
    let mut pq = BinaryHeap::new();
    t[src as usize] = 0;
    pq.push(Reverse((0u64, src)));
    while let Some(Reverse((tu, u))) = pq.pop() {
        if done[u as usize] {
            continue;
        }
        done[u as usize] = true;
        for &v in out.of(u) {
            if done[v as usize] {
                continue;
            }
            let tv = tu + UNIT + rng.below(UNIT as usize) as Tick;
            if tv < t[v as usize] {
                t[v as usize] = tv;
                sender[v as usize] = u;
                pq.push(Reverse((tv, v)));
            }
        }
    }
    sender
}

/// The kinds of a copy: Deliver, Back forward, a pull's answer.
pub const COPY: u8 = 0;
pub const BACK: u8 = 1;
pub const PCOPY: u8 = 2;

#[derive(PartialEq, Eq, PartialOrd, Ord, Clone, Copy, Debug)]
pub enum Msg {
    /// a copy (Deliver, Back forward, or a pull's answer) from u to v, at hops h
    Copy(u8, u32, u32, u32),
    /// an id from u to v
    Id(u32, u32),
    /// v's wait after an id ends
    Timer(u32),
    /// u asks v, which announced, for a copy
    Pull(u32, u32),
}

/// One post's state, kept between posts and reset where it was touched.
pub struct Post {
    pub arr: Vec<Tick>,
    pub hops: Vec<u32>,
    /// who sent each phone its first copy (for a replay)
    pub from: Vec<u32>,
    known: Vec<Vec<u32>>,
    pub copies: Vec<u32>,
    pub ids: Vec<u32>,
    pulls: Vec<u32>,
    ann: Vec<Vec<u32>>,
    tried: Vec<u32>,
    timer_on: Vec<bool>,
    dirty: Vec<bool>,
    touched: Vec<u32>,
    pub dups: u64,
    pub delivered: u64,
    pub back_forwarded: u64,
    /// if Some, every copy that arrives, in order: (kind, sender, receiver, taken); a copy to a phone that holds the
    /// post is not taken.  For checking a delivery against the schemas (tests/delivery.rs).
    pub log: Option<Vec<(u8, u32, u32, bool)>>,
}

impl Post {
    pub fn new(n: usize) -> Post {
        Post {
            arr: vec![NEVER; n], hops: vec![0; n], from: vec![NO; n], known: vec![Vec::new(); n], copies: vec![0; n], ids: vec![0; n],
            pulls: vec![0; n], ann: vec![Vec::new(); n], tried: vec![0; n], timer_on: vec![false; n],
            dirty: vec![false; n], touched: Vec::new(), dups: 0, delivered: 0, back_forwarded: 0, log: None,
        }
    }

    fn touch(&mut self, v: u32) {
        if !self.dirty[v as usize] {
            self.dirty[v as usize] = true;
            self.touched.push(v);
        }
    }

    pub fn reset(&mut self) {
        for &v in &self.touched {
            let i = v as usize;
            self.arr[i] = NEVER;
            self.hops[i] = 0;
            self.from[i] = NO;
            self.known[i].clear();
            self.copies[i] = 0;
            self.ids[i] = 0;
            self.pulls[i] = 0;
            self.ann[i].clear();
            self.tried[i] = 0;
            self.timer_on[i] = false;
            self.dirty[i] = false;
        }
        self.touched.clear();
        self.dups = 0;
        self.delivered = 0;
        self.back_forwarded = 0;
        if let Some(l) = self.log.as_mut() {
            l.clear();
        }
    }

    pub fn holds(&self, v: u32) -> bool {
        self.arr[v as usize] != NEVER
    }

    pub fn bytes(&self) -> usize {
        let n = self.arr.len();
        n * (8 + 4 + 4 + 24 + 4 + 4 + 4 + 24 + 4 + 1 + 1)
            + self.known.iter().chain(self.ann.iter()).map(|v| v.capacity() * 4).sum::<usize>()
    }
}

struct Run<'a> {
    ov: &'a Overlay,
    down_phone: &'a [bool],
    p: &'a mut Post,
    rng: &'a mut Rng,
}

impl<'a> Run<'a> {
    fn send(&mut self, q: &mut Queue<Msg>, m: Msg) {
        let (u, v) = match m {
            Msg::Copy(_, u, v, _) | Msg::Id(u, v) | Msg::Pull(u, v) => (u, v),
            Msg::Timer(_) => unreachable!(),
        };
        self.p.touch(u);
        match m {
            Msg::Id(..) => self.p.ids[u as usize] += 1,
            Msg::Pull(..) => self.p.pulls[u as usize] += 1,
            _ => self.p.copies[u as usize] += 1,
        }
        if self.down_phone[v as usize] {
            return;
        }
        let d = UNIT + self.rng.below(UNIT as usize) as Tick;
        q.after(d, m);
    }

    /// v first holds the post, from u at hops h, by `via`; she sends it on at once.
    fn hold(&mut self, q: &mut Queue<Msg>, u: u32, v: u32, h: u32, via: Option<u8>) {
        self.p.touch(v);
        self.p.arr[v as usize] = q.now;
        self.p.hops[v as usize] = h;
        self.p.from[v as usize] = u;
        self.p.known[v as usize].push(u);
        let ov = self.ov;
        for &w in ov.down.of(v) {
            if !self.p.known[v as usize].contains(&w) {
                self.send(q, Msg::Copy(COPY, v, w, h + 1));
            }
        }
        if via == Some(COPY) {
            for &w in ov.up.of(v) {
                if !self.p.known[v as usize].contains(&w) {
                    self.p.back_forwarded += 1;
                    self.send(q, Msg::Copy(BACK, v, w, h + 1));
                }
            }
        }
        for &w in ov.lazy.of(v) {
            if !self.p.known[v as usize].contains(&w) {
                self.send(q, Msg::Id(v, w));
            }
        }
    }
}

impl<'a> Model for Run<'a> {
    type Event = Msg;

    fn handle(&mut self, m: Msg, q: &mut Queue<Msg>) {
        match m {
            Msg::Copy(kind, u, v, h) => {
                // Deliver / Back forward / a pull's answer: the receiver must lack the item
                let took = !self.p.holds(v);
                if let Some(l) = self.p.log.as_mut() {
                    l.push((kind, u, v, took));
                }
                if self.p.holds(v) {
                    self.p.dups += 1;
                    self.p.known[v as usize].push(u);
                    return;
                }
                if kind != BACK {
                    self.p.delivered += 1;
                }
                self.hold(q, u, v, h, Some(kind));
            }
            Msg::Id(u, v) => {
                self.p.touch(v);
                self.p.known[v as usize].push(u);
                if self.p.holds(v) {
                    return;
                }
                self.p.ann[v as usize].push(u);
                if !self.p.timer_on[v as usize] {
                    self.p.timer_on[v as usize] = true;
                    q.after(TAU, Msg::Timer(v));
                }
            }
            Msg::Timer(v) => {
                if self.p.holds(v) {
                    return;
                }
                let i = self.p.tried[v as usize] as usize;
                if i < self.p.ann[v as usize].len() {
                    self.p.tried[v as usize] += 1;
                    let w = self.p.ann[v as usize][i];
                    self.send(q, Msg::Pull(v, w));
                    q.after(TAU, Msg::Timer(v));
                } else {
                    self.p.timer_on[v as usize] = false;
                }
            }
            Msg::Pull(u, v) => {
                let h = self.p.hops[v as usize] + 1;
                self.send(q, Msg::Copy(PCOPY, v, u, h));
            }
        }
    }
}

/// Delivers one post from the author over `ov`, the phones marked in `down_phone` down; the result is left in `p`.
pub fn post(ov: &Overlay, down_phone: &[bool], p: &mut Post, rng: &mut Rng) -> u64 {
    p.reset();
    let mut q = Queue::new();
    let a = ov.author;
    let mut r = Run { ov, down_phone, p, rng };
    r.hold(&mut q, a, a, 0, None);
    run(&mut r, &mut q, Tick::MAX)
}
