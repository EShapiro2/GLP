//! The platform (mesh_acts.py's `Platform`): how vGLP takes the acts no one wills, and the counts and records a run
//! keeps.  An agent proposes an act whenever its own part holds, binding the other roles from its own atoms; the
//! other parties vote yes if their part holds, and the act commits only on all yes.  An agent runs one attempt at a
//! time, its first candidate (or one at random); a refused attempt is held until each refuser could accept it;
//! attempts that share an agent collide, the younger yielding (and proposed again next round).  The platform runs
//! in rounds until no agent has a candidate.

use std::collections::BTreeSet;

use crate::hash::{FMap, FSet};
use crate::matching::{candidates, part_fails, Key};
use crate::rng::PyRandom;
use crate::schema::{tup_of, Arg, Bind, Names, Schema, Vocab, NONE, PAD};
use crate::state::State;

/// In `dirty`: every predicate of the agent may have changed.
const ALL: u64 = u64::MAX;
/// In `parked`: several refusers, listed in `many`.
const MANY: u32 = u32::MAX - 2;
/// The act 'link' of who-learned (both ends of every link made).
pub const LINK: u16 = u16::MAX;

pub const ATTEMPTS: usize = 0;
pub const COMMITTED: usize = 1;
pub const REFUSED: usize = 2;
pub const YIELDED: usize = 3;
pub const UNANSWERED: usize = 4;

/// Per act: attempts, committed, refused, yielded, unanswered; and the acts in the order first counted.
#[derive(Clone)]
pub struct Stats {
    pub counts: Vec<[u64; 5]>,
    pub order: Vec<usize>,
}

impl Stats {
    fn add(&mut self, si: usize, f: usize) {
        if self.counts[si] == [0; 5] && !self.order.contains(&si) {
            self.order.push(si);
        }
        self.counts[si][f] += 1;
    }
}

/// The run record the platform keeps as acts commit (simulate's on_commit): when each follower joined (its first
/// Dave-pointer), and each receipt of an item (from whom, when), in the order they happened.
pub struct Record {
    joined: Vec<bool>,
    pub join: Vec<(u32, f64)>,
    got: FSet<(u32, u32)>,
    pub receipts: Vec<(u32, u32, u32, f64)>,
}

impl Record {
    pub fn join(&mut self, x: u32, t: f64) {
        if !self.joined[x as usize] {
            self.joined[x as usize] = true;
            self.join.push((x, t));
        }
    }
    pub fn n_join(&self) -> usize {
        self.join.len()
    }
}

/// One committed act, for a replay (16.12.2026, gff_replay): when, which schema, its proposer and the other parties in
/// the schema's order, and the mesh links it made (true) or ended (false), as (holder, partner) of a Dave-pointer to
/// the author.  Kept only when `Platform::trace` is Some; it changes nothing in the run.
/// Marks in the trace that are not acts (their `act`): a phone going off (parties [x]), a new phone for an agent
/// (parties [new, old]), and the start of a scenario's step (parties [kind, k]: 1 phones off after the run, 2 the
/// platform settling after it, 3 the author posting item k, 4 turnover event k).  Their time is NaN: the run's own
/// time is not at hand where they happen.
pub const TR_OFF: u16 = u16::MAX;
pub const TR_NEW: u16 = u16::MAX - 1;
pub const TR_STEP: u16 = u16::MAX - 2;

pub struct TraceEv {
    pub t: f64,
    pub act: u16,
    pub parties: Vec<u32>,
    pub links: Vec<(u32, u32, bool)>,
}

pub struct Platform {
    pub trace: Option<Vec<TraceEv>>,
    /// With a trace: for each receipt (rec.receipts), the trace entry of the act that gave it.
    pub receipt_trace: Vec<u32>,
    pub sch: Vec<Schema>,
    pub voc: Vocab,
    pub st: State,
    pub rng: PyRandom,
    pub names: Names,
    pub pick_random: bool,
    pub author: u32,
    auto: Vec<usize>,
    by_pred: Vec<Vec<u8>>,
    cands: Vec<Vec<(u8, Vec<Key>)>>,
    dirty_mask: Vec<u64>,
    dirty_list: Vec<u32>,
    active: BTreeSet<u32>,
    pub parked: FMap<Key, u32>,
    many: FMap<Key, Vec<u32>>,
    pub waiting: FMap<u32, Vec<Key>>,
    lock_epoch: Vec<u64>,
    epoch: u64,
    /// Phones that are off: they propose and answer nothing; an attempt that needs one is held for good.
    offline: Vec<bool>,
    pub n_off: usize,
    pub stats: Stats,
    /// (act, item) -> attempts, committed, refused, yielded
    pub item_stats: FMap<(u32, u32), [u64; 4]>,
    /// (initiator, item) -> committed, refused
    pub giver: FMap<(u32, u32), (u32, u32)>,
    /// Who learned that Alice follows: Alice -> (acts in first-told order, [(party, bit mask of acts)]).
    pub told: FMap<u32, (Vec<u16>, Vec<(u32, u32)>)>,
    pub act_order: Vec<u16>,
    act_bit: FMap<u16, u32>,
    /// Refusals: (act, role, failing atoms) -> count, in the order first seen.
    reasons_at: FMap<(u32, u32, u64), usize>,
    pub reasons: Vec<((u32, u32, u64), u64)>,
    pub rounds: u64,
    pub max_rounds: u64,
    pub rec: Record,
}

impl Platform {
    pub fn new(sch: Vec<Schema>, voc: Vocab, st: State, rng: PyRandom, names: Names, pick_random: bool, author: u32) -> Self {
        let n = st.agents();
        let auto: Vec<usize> = (0..sch.len()).filter(|&i| !sch[i].guarded).collect();
        let mut by_pred = vec![Vec::new(); 64];
        for (i, &si) in auto.iter().enumerate() {
            for (p, v) in by_pred.iter_mut().enumerate() {
                if sch[si].own_preds & (1 << p) != 0 {
                    v.push(i as u8);
                }
            }
        }
        let nsch = sch.len();
        Platform {
            trace: None,
            receipt_trace: Vec::new(),
            sch, voc, st, rng, names, pick_random, author, auto, by_pred,
            cands: (0..=n).map(|_| Vec::new()).collect(),
            dirty_mask: vec![0; n + 1],
            dirty_list: Vec::new(),
            active: BTreeSet::new(),
            parked: FMap::default(),
            many: FMap::default(),
            waiting: FMap::default(),
            lock_epoch: vec![0; n + 1],
            epoch: 0,
            offline: vec![false; n + 1],
            n_off: 0,
            stats: Stats { counts: vec![[0; 5]; nsch], order: Vec::new() },
            item_stats: FMap::default(),
            giver: FMap::default(),
            told: FMap::default(),
            act_order: Vec::new(),
            act_bit: FMap::default(),
            reasons_at: FMap::default(),
            reasons: Vec::new(),
            rounds: 0,
            max_rounds: 0,
            rec: Record { joined: vec![false; n + 1], join: Vec::new(), got: FSet::default(), receipts: Vec::new() },
        }
    }

    pub fn agents(&self) -> usize {
        self.st.agents()
    }

    /// A new agent with an empty state (a person's new phone).
    pub fn add_agent(&mut self) -> u32 {
        let x = self.st.add_agent();
        self.cands.push(Vec::new());
        self.dirty_mask.push(0);
        self.lock_epoch.push(0);
        self.offline.push(false);
        self.rec.joined.push(false);
        x
    }

    #[inline]
    pub fn is_off(&self, x: u32) -> bool {
        self.offline[x as usize]
    }

    pub fn set_off(&mut self, x: u32) {
        if !self.offline[x as usize] {
            self.offline[x as usize] = true;
            self.n_off += 1;
            self.mark(TR_OFF, vec![x]);
        }
    }

    /// A mark in the trace, if one is kept (TR_OFF, TR_NEW, TR_STEP).
    pub fn mark(&mut self, act: u16, parties: Vec<u32>) {
        if let Some(tr) = self.trace.as_mut() {
            tr.push(TraceEv { t: f64::NAN, act, parties, links: Vec::new() });
        }
    }

    pub fn has(&self, x: u32, p: usize, t: [u32; 3]) -> bool {
        self.st.has(x, p, &t)
    }

    pub fn follows(&self, x: u32) -> bool {
        self.st.has(x, self.voc.follows, &[self.author, crate::schema::PAD, crate::schema::PAD])
    }

    fn item_stat(&mut self, si: usize, it: u32, f: usize) {
        self.item_stats.entry((si as u32, it)).or_insert([0; 4])[f] += 1;
    }

    /// Apply an act's effects; returns each agent changed with the predicates changed (a bit mask).
    fn apply(&mut self, si: usize, b: &Bind) -> Vec<(u32, u64)> {
        let mut changed: Vec<(u32, u64)> = Vec::new();
        let mut note = |x: u32, p: usize| match changed.iter_mut().find(|c| c.0 == x) {
            Some(c) => c.1 |= 1 << p,
            None => changed.push((x, 1 << p)),
        };
        let sc = &self.sch[si];
        for a in &sc.removes {
            let x = b[a.first];
            self.st.remove(x, a.pred, &tup_of(&a.rest, b));
            note(x, a.pred);
        }
        for a in &sc.adds {
            let x = b[a.first];
            self.st.add(x, a.pred, tup_of(&a.rest, b));
            note(x, a.pred);
        }
        changed
    }

    /// simulate's on_commit: a follower joins with her first Dave-pointer; a receipt of the author's item.
    fn on_commit(&mut self, si: usize, b: &Bind, t: f64) {
        let (pointer, item_from, author) = (self.voc.pointer, self.voc.item_from, self.author);
        let sc = &self.sch[si];
        if let Some(tr) = self.trace.as_mut() {
            let parties: Vec<u32> = std::iter::once(sc.init).chain(sc.participants.iter().cloned()).map(|r| b[r]).collect();
            let mut links = Vec::new();
            for (made, atoms) in [(false, &sc.removes), (true, &sc.adds)] {
                for a in atoms.iter() {
                    if a.pred == pointer && a.rest[1].val(b) == author {
                        links.push((b[a.first], a.rest[0].val(b), made));
                    }
                }
            }
            tr.push(TraceEv { t, act: si as u16, parties, links });
        }
        for a in &sc.adds {
            if a.pred == pointer && a.rest[1].val(b) == author {
                self.rec.join(b[a.first], t);
            }
            if a.pred == item_from && a.rest[1].val(b) == author {
                let (x, it) = (b[a.first], a.rest[0].val(b));
                if self.rec.got.insert((x, it)) {
                    self.rec.receipts.push((x, it, a.rest[2].val(b), t));
                    if let Some(tr) = self.trace.as_ref() {
                        self.receipt_trace.push(tr.len() as u32 - 1);
                    }
                }
            }
        }
    }

    /// Agents whose state changed: recompute their candidates for the acts that read what changed, and release the
    /// attempts they refused that they would now accept.
    fn touch(&mut self, changed: &[(u32, u64)]) {
        for &(y, mask) in changed {
            let d = &mut self.dirty_mask[y as usize];
            if *d == 0 {
                self.dirty_list.push(y);
            }
            *d = if mask == ALL || *d == ALL { ALL } else { *d | mask };
            let w = match self.waiting.remove(&y) {
                Some(w) => w,
                None => continue,
            };
            let mut keep = Vec::with_capacity(w.len());
            for k in w {
                let b = k.binding();
                let sc = &self.sch[k.sc as usize];
                let role = std::iter::once(sc.init).chain(sc.participants.iter().cloned()).find(|&r| b[r] == y).unwrap();
                if part_fails(&self.st, sc, role, &b) != 0 {
                    keep.push(k);
                    continue;
                }
                let gone = match self.parked.get(&k) {
                    None => false,
                    Some(&MANY) => {
                        let rs = self.many.get_mut(&k).unwrap();
                        rs.retain(|&r| r != y);
                        rs.is_empty()
                    }
                    Some(&r) => r == y,
                };
                if gone {
                    self.parked.remove(&k);
                    self.many.remove(&k);
                    self.active.insert(b[sc.init]);
                }
            }
            if !keep.is_empty() {
                self.waiting.insert(y, keep);
            }
        }
    }

    /// Every predicate of these agents may have changed (a new phone and its friends).
    pub fn touch_all(&mut self, xs: &[u32]) {
        let ch: Vec<(u32, u64)> = xs.iter().map(|&x| (x, ALL)).collect();
        self.touch(&ch);
    }

    fn refresh(&mut self) {
        let list = std::mem::take(&mut self.dirty_list);
        for &x in &list {
            let mask = std::mem::replace(&mut self.dirty_mask[x as usize], 0);
            let mut idxs: Vec<u8> = Vec::new();
            if mask == ALL {
                idxs.extend(0..self.auto.len() as u8);
            } else {
                for (p, v) in self.by_pred.iter().enumerate() {
                    if mask & (1 << p) != 0 {
                        for &i in v {
                            if !idxs.contains(&i) {
                                idxs.push(i);
                            }
                        }
                    }
                }
            }
            let mut cx = std::mem::take(&mut self.cands[x as usize]);
            for i in idxs {
                let si = self.auto[i as usize];
                let ks = self.keys_of(si, x);
                match (cx.binary_search_by_key(&i, |e| e.0), ks.is_empty()) {
                    (Ok(p), false) => cx[p].1 = ks,
                    (Ok(p), true) => {
                        cx.remove(p);
                    }
                    (Err(p), false) => cx.insert(p, (i, ks)),
                    (Err(_), true) => {}
                }
            }
            if !cx.is_empty() {
                self.active.insert(x);
            }
            self.cands[x as usize] = cx;
        }
        let mut list = list;
        list.clear();
        self.dirty_list = list;
    }

    /// x's candidates for one act, each once, in the order found.
    fn keys_of(&self, si: usize, x: u32) -> Vec<Key> {
        let sc = &self.sch[si];
        let mut ks: Vec<Key> = Vec::new();
        let mut seen: Option<FSet<Key>> = None;
        for b in candidates(&self.st, sc, x) {
            let k = Key::of(si, sc, &b);
            let dup = match &seen {
                Some(s) => s.contains(&k),
                None => ks.contains(&k),
            };
            if dup {
                continue;
            }
            ks.push(k);
            if let Some(s) = &mut seen {
                s.insert(k);
            } else if ks.len() > 32 {
                seen = Some(ks.iter().cloned().collect());
            }
        }
        ks
    }

    fn choose(&mut self, x: u32) -> Option<Key> {
        if self.is_off(x) {
            return None;
        }
        let cx = &self.cands[x as usize];
        if !self.pick_random {
            return cx.iter().flat_map(|(_, ks)| ks.iter()).find(|k| !self.parked.contains_key(k)).cloned();
        }
        let free: Vec<Key> =
            cx.iter().flat_map(|(_, ks)| ks.iter()).filter(|k| !self.parked.contains_key(k)).cloned().collect();
        if free.is_empty() {
            return None;
        }
        let j = self.rng.randbelow(free.len());
        Some(free[j])
    }

    fn add_told(&mut self, al: u32, y: u32, act: u16) {
        let bit = match self.act_bit.get(&act) {
            Some(&b) => b,
            None => {
                let b = 1u32 << self.act_order.len();
                self.act_bit.insert(act, b);
                self.act_order.push(act);
                b
            }
        };
        let e = self.told.entry(al).or_insert_with(|| (Vec::new(), Vec::new()));
        if !e.0.contains(&act) {
            e.0.push(act);
        }
        match e.1.iter_mut().find(|p| p.0 == y) {
            Some(p) => p.1 |= bit,
            None => e.1.push((y, bit)),
        }
    }

    /// Every other party of a decided attempt of an act with an Alice and no item learns that Alice follows.
    fn tell(&mut self, si: usize, b: &Bind) {
        let sc = &self.sch[si];
        let al = match sc.alice_var {
            Some(v) => b[v],
            None => return,
        };
        if al == NONE || sc.item_var.map_or(false, |v| b[v] != NONE) {
            return;
        }
        let ys: Vec<u32> = sc.tell_vars.iter().map(|&r| b[r]).collect();
        for y in ys {
            if y != NONE && y != al && y != self.author {
                self.add_told(al, y, si as u16);
            }
        }
    }

    /// Both ends of a link made learn of each other.
    fn tell_links(&mut self, si: usize, b: &Bind) {
        let mut pairs = Vec::new();
        for a in &self.sch[si].adds {
            if a.pred == self.voc.pointer && a.rest[1].val(b) == self.author {
                let (x, y) = (b[a.first], a.rest[0].val(b));
                pairs.push((x, y));
                pairs.push((y, x));
            }
        }
        for (u, v) in pairs {
            if v != self.author && u != v {
                self.add_told(u, v, LINK);
            }
        }
    }

    fn refusal(&mut self, si: usize, r: usize, mask: u64) {
        let rk = (si as u32, r as u32, mask);
        match self.reasons_at.get(&rk) {
            Some(&i) => self.reasons[i].1 += 1,
            None => {
                self.reasons_at.insert(rk, self.reasons.len());
                self.reasons.push((rk, 1));
            }
        }
    }

    fn hold(&mut self, k: Key, refusers: Vec<u32>) {
        if refusers.len() == 1 {
            self.parked.insert(k, refusers[0]);
            self.many.remove(&k);
        } else {
            self.parked.insert(k, MANY);
            self.many.insert(k, refusers);
        }
    }

    /// Run the platform to quiescence at time t; returns the rounds it took.
    pub fn run(&mut self, t: f64) -> u64 {
        let mut n = 0;
        loop {
            self.refresh();
            let mut props: Vec<Key> = Vec::new();
            let mut idle: Vec<u32> = Vec::new();
            let act: Vec<u32> = self.active.iter().cloned().collect();
            for x in act {
                match self.choose(x) {
                    Some(k) => props.push(k),
                    None => idle.push(x),
                }
            }
            for x in idle {
                self.active.remove(&x);
            }
            if props.is_empty() {
                break;
            }
            n += 1;
            self.rng.shuffle(&mut props);
            self.epoch += 1;
            let ep = self.epoch;
            let mut go: Vec<Key> = Vec::new();
            for k in props {
                let si = k.sc as usize;
                let b = k.binding();
                self.stats.add(si, ATTEMPTS);
                let it = self.sch[si].item_var.map(|v| b[v]);
                if let Some(it) = it {
                    self.item_stat(si, it, 0);
                }
                let sc = &self.sch[si];
                let ls: Vec<u32> = std::iter::once(b[sc.init]).chain(sc.participants.iter().map(|&r| b[r])).collect();
                if ls.iter().any(|&y| self.lock_epoch[y as usize] == ep) {
                    self.stats.add(si, YIELDED);
                    if let Some(it) = it {
                        self.item_stat(si, it, 3);
                    }
                    continue;
                }
                for y in ls {
                    self.lock_epoch[y as usize] = ep;
                }
                go.push(k);
            }
            for k in go {
                self.decide(k, t);
            }
        }
        self.rounds += n;
        self.max_rounds = self.max_rounds.max(n);
        n
    }

    /// An attempt that did not yield: put to its parties' votes.
    fn decide(&mut self, k: Key, t: f64) {
        let si = k.sc as usize;
        let b = k.binding();
        let sc = &self.sch[si];
        let mut off: Vec<u32> = Vec::new();
        for &r in &sc.participants {
            if self.offline[b[r] as usize] && !off.contains(&b[r]) {
                off.push(b[r]);
            }
        }
        if !off.is_empty() {
            self.stats.add(si, UNANSWERED);
            self.hold(k, off);
            return;
        }
        let mut bad: Vec<(usize, u64)> = Vec::new();
        for &r in &sc.participants {
            let m = part_fails(&self.st, sc, r, &b);
            if m != 0 {
                bad.push((r, m));
            }
        }
        self.tell(si, &b);
        if let Some(iv) = self.sch[si].item_var {
            let it = b[iv];
            self.item_stat(si, it, if bad.is_empty() { 1 } else { 2 });
            let g = self.giver.entry((b[self.sch[si].init], it)).or_insert((0, 0));
            if bad.is_empty() {
                g.0 += 1
            } else {
                g.1 += 1
            }
        }
        if bad.is_empty() {
            self.stats.add(si, COMMITTED);
            self.tell_links(si, &b);
            let changed = self.apply(si, &b);
            self.on_commit(si, &b, t);
            self.touch(&changed);
            return;
        }
        self.stats.add(si, REFUSED);
        let mut refusers: Vec<u32> = Vec::new();
        for &(r, m) in &bad {
            self.refusal(si, r, m);
            let y = b[r];
            if !refusers.contains(&y) {
                refusers.push(y);
            }
            // a refuser whose failing atom can never change back would never be ready: not put on waiting
            let part = self.sch[si].part(r);
            if (0..part.len()).any(|i| m & (1 << i) != 0 && part[i].never) {
                continue;
            }
            self.waiting.entry(y).or_default().push(k);
        }
        self.hold(k, refusers);
    }

    /// An act of will, committed or refused at once (only its proposer guards it).
    pub fn willed(&mut self, si: usize, b: &Bind, t: f64) -> bool {
        self.stats.add(si, ATTEMPTS);
        let sc = &self.sch[si];
        if self.offline[b[sc.init] as usize] || sc.participants.iter().any(|&r| self.offline[b[r] as usize]) {
            self.stats.add(si, UNANSWERED);
            return false;
        }
        self.tell(si, b);
        let sc = &self.sch[si];
        let refused = part_fails(&self.st, sc, sc.init, b) != 0
            || sc.participants.iter().any(|&r| part_fails(&self.st, sc, r, b) != 0);
        if refused {
            self.stats.add(si, REFUSED);
            return false;
        }
        self.stats.add(si, COMMITTED);
        let changed = self.apply(si, b);
        self.touch(&changed);
        self.on_commit(si, b, t);
        true
    }

    /// A willed act by its roles' names: willed("follow", [("Alice", u), ("Bob", f), ("Dave", author)], t).
    pub fn will(&mut self, si: usize, roles: &[(&str, u32)], t: f64) -> bool {
        let mut b = [NONE; crate::schema::MAXV];
        for &(r, v) in roles {
            b[self.sch[si].need_var(r)] = v;
        }
        self.willed(si, &b, t)
    }

    /// Whether Follow needs that Alice knows Dave (Mesh Following:1 since 2026-12-28; the versions before it do not).
    fn follow_needs_the_author_known(&self) -> bool {
        let sc = &self.sch[self.voc.follow];
        let (alice, dave) = (sc.need_var("Alice"), sc.need_var("Dave"));
        sc.part(alice).iter().any(|a| {
            a.pred == self.voc.knows && !a.neg && matches!(a.rest.first(), Some(Arg::Var(v)) if *v as usize == dave)
        })
    }

    /// Bob introduces the author to Alice before she follows, as the plays of Mesh Feeds do (Introduce, Knowledge:3:
    /// Alice and Bob know each other, and Bob knows the author).  Only where Follow needs it, so that a record of an
    /// earlier version gives the run it gave.  Both persons are taken to approve; it is not counted among the acts.
    fn introduce_author(&mut self, alice: u32, bob: u32) {
        let (knows, a) = (self.voc.knows, self.author);
        let kn = |x: u32, y: u32| self.st.has(x, knows, &[y, PAD, PAD]);
        if self.is_off(alice) || self.is_off(bob) || alice == a || kn(alice, a)
            || !(kn(bob, a) && kn(alice, bob) && kn(bob, alice)) || !self.follow_needs_the_author_known() {
            return;
        }
        self.st.add(alice, knows, [a, PAD, PAD]);
        self.touch(&[(alice, 1 << knows)]);
    }

    /// Alice proposes to follow the author through Bob, who first introduces the author to her.
    pub fn will_follow(&mut self, alice: u32, bob: u32, t: f64) -> bool {
        self.introduce_author(alice, bob);
        self.will(self.voc.follow, &[("Alice", alice), ("Bob", bob), ("Dave", self.author)], t)
    }

    /// Bytes held by the platform's own tables (capacities), for the memory report.
    pub fn bytes(&self) -> Vec<(&'static str, usize)> {
        use std::mem::size_of;
        fn map<K, V>(cap: usize) -> usize {
            cap * (size_of::<K>() + size_of::<V>() + 1)
        }
        let n = self.agents();
        vec![
            ("candidates", self.cands.iter().map(|v| v.capacity() * size_of::<(u8, Vec<Key>)>()
                + v.iter().map(|e| e.1.capacity() * size_of::<Key>()).sum::<usize>()).sum()),
            ("held attempts (parked)", map::<Key, u32>(self.parked.capacity()) + map::<Key, Vec<u32>>(self.many.capacity())),
            ("waiting", map::<u32, Vec<Key>>(self.waiting.capacity())
                + self.waiting.values().map(|v| v.capacity() * size_of::<Key>()).sum::<usize>()),
            ("who learned", map::<u32, (Vec<u16>, Vec<(u32, u32)>)>(self.told.capacity())
                + self.told.values().map(|e| e.0.capacity() * 2 + e.1.capacity() * 8).sum::<usize>()),
            ("item stats + giver", map::<(u32, u32), [u64; 4]>(self.item_stats.capacity())
                + map::<(u32, u32), (u32, u32)>(self.giver.capacity())),
            ("record: join, receipts", self.rec.join.capacity() * 16 + self.rec.receipts.capacity() * 24
                + map::<(u32, u32), ()>(self.rec.got.capacity())),
            ("per-agent arrays", n * (8 + 8 + 1 + 1 + 24)),
        ]
    }
}
