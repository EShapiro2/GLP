//! Leaving, joining and phones off after the run (mesh_acts.py's `drop_links_to`, `new_phone`, `Pool`, `churn`,
//! `crash_after`): the settings of feeds-topology's churn.py and delivery.py, on the contract's own acts.

use crate::json::J;
use crate::measures::{post_and_measure, snapshot, stats_delta};
use crate::platform::{Platform, TR_NEW, TR_STEP};
use crate::rng::{py_round, PyRandom, PySum};
use crate::schema::PAD;
use crate::simulate::Graph;

/// Each partner of x whose phone is on drops her Dave-pointer to x by her own will (Labeled unpoint), as an app
/// that noticed x is gone would.  Returns how many did.
pub fn drop_links_to(pf: &mut Platform, x: u32, t: f64) -> usize {
    let si = pf.voc.labeled_unpoint.expect("--drop needs the act Labeled unpoint");
    let (a, pointer) = (pf.author, pf.voc.pointer);
    let partners: Vec<u32> = pf.st.tuples(x, pointer).iter().filter(|t| t[1] == a).map(|t| t[0]).collect();
    let mut n = 0;
    for v in partners {
        if v != a && !pf.is_off(v) && pf.st.has(v, pointer, &[x, a, PAD]) {
            n += pf.will(si, &[("Alice", v), ("Carol", x), ("Dave", a)], t) as usize;
        }
    }
    n
}

/// x's person comes back with a new phone: a new agent with x's friends (friend pointers both ways, as at the
/// start), who does not follow; x's old phone stays off, and the links to it stay as they were.
pub fn new_phone(pf: &mut Platform, g: &mut Graph, x: u32) -> u32 {
    let new = pf.add_agent();
    let friends: Vec<u32> = g.friends(x).to_vec();
    let (knows, friend, pointer) = (pf.voc.knows, pf.voc.friend, pf.voc.pointer);
    for &f in &friends {
        g.befriend(f, new);
        for (u, v) in [(new, f), (f, new)] {
            pf.st.add(u, knows, [v, PAD, PAD]);
            pf.st.add(u, friend, [v, PAD, PAD]);
            pf.st.add(u, pointer, [v, v, PAD]);
        }
    }
    let mut touched = vec![new];
    touched.extend(friends);
    pf.touch_all(&touched);
    pf.mark(TR_NEW, vec![new, x]);
    new
}

/// A set with random choice and removal in constant time (churn.py's Pool): the same draws as Python's.
pub struct Pool {
    items: Vec<u32>,
    pos: Vec<u32>,
}

impl Pool {
    pub fn new(xs: impl IntoIterator<Item = u32>) -> Pool {
        let mut p = Pool { items: Vec::new(), pos: Vec::new() };
        for x in xs {
            p.add(x);
        }
        p
    }
    pub fn add(&mut self, x: u32) {
        while self.pos.len() <= x as usize {
            self.pos.push(u32::MAX);
        }
        if self.pos[x as usize] == u32::MAX {
            self.pos[x as usize] = self.items.len() as u32;
            self.items.push(x);
        }
    }
    pub fn remove(&mut self, x: u32) {
        let i = self.pos[x as usize] as usize;
        self.pos[x as usize] = u32::MAX;
        let last = self.items.pop().unwrap();
        if i < self.items.len() {
            self.items[i] = last;
            self.pos[last as usize] = i as u32;
        }
    }
    pub fn choice(&self, rng: &mut PyRandom) -> u32 {
        self.items[rng.randbelow(self.items.len())]
    }
    pub fn len(&self) -> usize {
        self.items.len()
    }
    pub fn is_empty(&self) -> bool {
        self.items.is_empty()
    }
}

pub struct ChurnConfig {
    /// graceful: she unfollows, and Leave and Unlink take her links; vanish: her phone is off for good and she comes
    /// back with a new one.
    pub vanish: bool,
    pub turnover: f64,
    pub marks: Vec<f64>,
    pub trials: usize,
    pub drop: bool,
}

/// churn.py's turnover on the contract: one event at a time, a follower drawn at random leaves, and then someone
/// who does not follow and has a friend who does follows, through friends drawn at random, up to 48 tries; the
/// platform runs to quiescence after each.  Measured when as many have left as each mark times the followers.
/// Returns the snapshots by mark (the mark's index in `marks`) and the agents at the end.
pub fn churn(pf: &mut Platform, g: &mut Graph, n: usize, rng: &mut PyRandom, c: &ChurnConfig, t: f64, sum: &PySum)
    -> (Vec<(usize, J)>, usize, usize) {
    let a = pf.author;
    let mut members = Pool::new((1..=n as u32).filter(|&u| u != a && pf.follows(u)));
    let mut outside = Pool::new((1..=n as u32).filter(|&u| u != a && !pf.follows(u)));
    let n0 = members.len();
    let total = (c.turnover * n0 as f64) as usize;
    let mut want: Vec<(usize, usize)> = Vec::new(); // (event, mark index), the later mark winning a shared event
    for (i, &f) in c.marks.iter().enumerate() {
        if f <= c.turnover {
            let e = py_round(f * n0 as f64);
            want.retain(|w| w.0 != e);
            want.push((e, i));
        }
    }
    let mut snaps: Vec<(usize, J)> = Vec::new();
    let mut failed = 0usize;
    let before = pf.stats.clone();
    let (unfollow, follow) = (pf.voc.unfollow, pf.voc.follow);
    for e in 0..=total {
        if let Some(&(_, i)) = want.iter().find(|w| w.0 == e) {
            let sn = snapshot(pf, pf.agents(), rng, c.trials, sum);
            let mut kv = match sn {
                J::O(kv) => kv,
                _ => unreachable!(),
            };
            kv.push(("failed_joins_per_event".into(), if e > 0 { J::F(failed as f64 / e as f64) } else { J::Null }));
            kv.push(("acts_per_event".into(), if e > 0 { stats_delta(pf, &before, e) } else { J::Null }));
            snaps.retain(|s| s.0 != i);
            snaps.push((i, J::O(kv)));
        }
        if e == total || members.is_empty() {
            break;
        }
        pf.mark(TR_STEP, vec![4, e as u32 + 1]);
        let x = members.choice(rng);
        members.remove(x);
        if c.vanish {
            pf.set_off(x);
            if c.drop {
                crate::scenarios::drop_links_to(pf, x, t);
            }
            let new = new_phone(pf, g, x);
            outside.add(new);
        } else {
            let si = unfollow.expect("--churn graceful needs the act Unfollow");
            pf.will(si, &[("Alice", x), ("Dave", a)], t);
            outside.add(x);
        }
        pf.run(t);
        let mut w = None;
        if !outside.is_empty() {
            for _ in 0..1000 {
                let cand = outside.choice(rng);
                if g.friends(cand).iter().any(|&f| pf.follows(f) && !pf.is_off(f)) {
                    w = Some(cand);
                    break;
                }
            }
        }
        let w = match w {
            Some(w) => w,
            None => continue,
        };
        let fr: Vec<u32> = g.friends(w).to_vec();
        let mut ok = false;
        for _ in 0..48 {
            let b = fr[rng.randbelow(fr.len())];
            if pf.will(follow, &[("Alice", w), ("Bob", b), ("Dave", a)], t) {
                ok = true;
                break;
            }
        }
        pf.run(t);
        if ok {
            outside.remove(w);
            members.add(w);
        } else {
            failed += 1;
        }
    }
    (snaps, n0, pf.agents())
}

/// delivery.py's crash: a share of the phones other than the author's go off after the mesh has formed, and stay
/// off (their partners dropping them at once with --drop); the author then posts.
pub fn crash_after(pf: &mut Platform, n: usize, rng: &mut PyRandom, frac: f64, posts: usize, t: f64, trials: usize,
                   drop: bool, sum: &PySum) -> J {
    let a = pf.author;
    let others: Vec<u32> = (1..=n as u32).filter(|&u| u != a).collect();
    let mut gone = rng.sample(&others, py_round(frac * others.len() as f64));
    pf.mark(TR_STEP, vec![1, 0]);
    for &x in &gone {
        pf.set_off(x);
    }
    let before = pf.stats.clone();
    if drop {
        gone.sort_unstable();
        for &x in &gone {
            drop_links_to(pf, x, t);
        }
    }
    pf.mark(TR_STEP, vec![2, 0]);
    pf.run(t);
    let snap = snapshot(pf, n, rng, trials, sum);
    let delivery = post_and_measure(pf, n, posts, t, "after_crash", sum);
    J::obj(vec![
        ("share_off", frac.into()),
        ("drop", J::Bool(drop)),
        ("snapshot", snap),
        ("delivery", delivery),
        ("acts", stats_delta(pf, &before, 1)),
    ])
}
