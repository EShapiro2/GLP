//! What the run reports for each design, as run_designs.py's `measure` does:
//!   * from 3 fault-free posts: the hops of each follower's first copy (followers reached), the copies each phone in
//!     the overlay sends per post (the author not counted), ids per phone per post, and the share of followers
//!     reached;
//!   * for each crash level, `trials` posts with that share of the phones other than the author's down (the same
//!     phones for every design: drawn from the level's and trial's own stream), the share of the live followers
//!     who get the post by the end.  Nothing repairs during a post.

use crate::delivery::{post, Overlay, Post};
use crate::json::{int_list, J};
use crate::rng::Rng;

pub struct Setup<'a> {
    pub n: usize,
    pub author: u32,
    pub followers: &'a [u32],
    pub levels: &'a [(String, f64)],
    pub trials: usize,
    pub seed: u64,
}

/// The phones down in trial `i` of crash level `li`: a share f of the agents other than the author.
pub fn crashed(s: &Setup, li: usize, f: f64, i: usize, mask: &mut Vec<bool>) {
    mask.iter_mut().for_each(|x| *x = false);
    let k = (f * (s.n - 1) as f64).round() as usize;
    let mut rng = Rng::stream(s.seed, 1_000_000 + (li as u64) * 10_000 + i as u64);
    for j in rng.sample(s.n - 1, k) {
        let a = if (j as u32) < s.author { j as u32 } else { j as u32 + 1 };
        mask[a as usize] = true;
    }
}

pub fn measure(s: &Setup, ov: &Overlay, design: u64, p: &mut Post) -> (J, u64) {
    let mut rng = Rng::stream(s.seed, 100 + design);
    let mut mask = vec![false; s.n];
    let (mut hops, mut copies) = (Vec::new(), Vec::new());
    let (mut ids, mut reached) = (0.0, 0.0);
    let mut events = 0;
    // the copies are the followers' (a friend of the author who does not follow may relay, Deliver being taken
    // for her as for anyone)
    let mut fol = vec![false; s.n];
    for &u in s.followers {
        fol[u as usize] = true;
    }
    let (mut dups, mut delivered, mut back) = (0u64, 0u64, 0u64);
    for _ in 0..3 {
        events += post(ov, &mask, p, &mut rng);
        let mut got = 0;
        for &u in s.followers {
            if p.holds(u) {
                hops.push(p.hops[u as usize]);
                got += 1;
            }
        }
        copies.extend(ov.members.iter().filter(|&&u| fol[u as usize]).map(|&u| p.copies[u as usize]));
        ids += ov.members.iter().map(|&u| p.ids[u as usize] as u64).sum::<u64>() as f64 / ov.members.len().max(1) as f64;
        reached += got as f64 / s.followers.len() as f64;
        dups += p.dups;
        delivered += p.delivered;
        back += p.back_forwarded;
    }
    let mut by_level = Vec::new();
    for (li, (name, f)) in s.levels.iter().enumerate() {
        let mut acc = 0.0;
        for i in 0..s.trials {
            crashed(s, li, *f, i, &mut mask);
            events += post(ov, &mask, p, &mut rng);
            let live: Vec<u32> = s.followers.iter().copied().filter(|&u| !mask[u as usize]).collect();
            let got = live.iter().filter(|&&u| p.holds(u)).count();
            acc += got as f64 / live.len().max(1) as f64;
        }
        by_level.push((name.clone(), J::F(acc / s.trials.max(1) as f64)));
    }
    let j = J::obj(vec![
        ("hops", int_list(&hops)),
        ("copies", int_list(&copies)),
        ("ids_per_follower", (ids / 3.0).into()),
        ("reached", (reached / 3.0).into()),
        ("members", ov.members.len().into()),
        ("delivered", J::O(by_level)),
        ("fault_free_per_post", J::obj(vec![
            ("deliver_committed", (delivered as f64 / 3.0).into()),
            ("back_forward_sent", (back as f64 / 3.0).into()),
            ("refused_receiver_holds", (dups as f64 / 3.0).into()),
        ])),
    ]);
    (j, events)
}
