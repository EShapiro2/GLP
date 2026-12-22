//! The delivery held to the schemas of Deliver (Feeds:2) and Back forward (Backchannel Feeds:1) on a small run
//! (GFF's second review of GLP pull requests 269 and 270).  delivery.rs keeps the post's state its own way and checks
//! only the atoms of the two schemas that are not about the item (`static_guard`); here every copy it lets arrive is
//! replayed, in order, as the act it stands for, with every atom of the act's printed schema checked against the
//! store and the post's atoms (`contract::post_attempt`):
//!   * a copy the delivery takes is an act whose schema holds, and one it refuses (the receiver holds the post) is
//!     one whose schema does not;
//!   * with no phone down, when the delivery ends no Deliver or Back forward is left that the schemas allow, so the
//!     delivery's skip of a phone that sent it the post loses no act.

use feeds_sim::contract::{self as c, PostAtoms, ACTS, POINTER, PREDS};
use feeds_sim::delivery::{post, Overlay, Post, BACK, COPY};
use feeds_sim::engine::{run, Queue};
use feeds_sim::graph::Graph;
use feeds_sim::persons::{redundant, shorten, Persons, DAY};
use feeds_sim::rng::Rng;
use feeds_sim::store::Store;
use feeds_sim::tally::Tally;
use feeds_sim::world::World;

const N: usize = 300;
const AUTHOR: u32 = 0;

/// A Watts–Strogatz graph of N agents, every other agent a follower, and Feeds formed over two days as gff_run
/// forms it (designs.rs).
fn feeds(seed: u64) -> (Graph, Store) {
    let g = Graph::watts_strogatz(N, 6, 0.1, &mut Rng::new(seed));
    let mut fr = Rng::new(seed + 1);
    let follower: Vec<bool> = (0..N).map(|a| a != AUTHOR as usize && fr.chance(0.5)).collect();
    let persons = Persons::new(seed, AUTHOR, follower);
    let mut w = World::new(Store::new(N, PREDS.len()), &g, persons);
    let mut q = Queue::new();
    w.persons.start(&mut w.st, &g, &mut q);
    run(&mut w, &mut q, 2 * DAY);
    let st = std::mem::replace(&mut w.st, Store::new(0, PREDS.len()));
    (g, st)
}

/// The one the sender of a Back forward got the post from by Deliver (Back forward's Bob).
fn source(p: &PostAtoms, a: u32) -> Option<u32> {
    p.item_from.range((a, 0)..=(a, u32::MAX)).next().map(|&(_, y)| y)
}

/// Delivers one post over the overlay of `st` with the phones in `down` down, replays every copy against the
/// schemas, and returns the post's atoms at the end.
fn replay(name: &str, g: &Graph, st: &Store, back: bool, down: &[bool], seed: u64) -> PostAtoms {
    let k = c::contracts();
    let ov = Overlay::from_pointers(st, g, AUTHOR, back);
    let mut p = Post::new(N);
    p.log = Some(Vec::new());
    post(&ov, down, &mut p, &mut Rng::new(seed));
    let log = p.log.take().unwrap();
    assert!(!log.is_empty(), "{}: no copy arrived", name);
    let mut atoms = PostAtoms::posted(AUTHOR);
    let (mut taken, mut backs) = (0, 0);
    for &(kind, u, v, took) in &log {
        let r = match kind {
            COPY => c::post_attempt(&k.deliver, st, g, AUTHOR, &mut atoms, &[("Alice", v), ("Bob", u), ("Carol", AUTHOR)]),
            BACK => {
                backs += 1;
                let b = source(&atoms, u).unwrap_or_else(|| panic!("{}: {} back-forwards a post she got by no Deliver", name, u));
                c::post_attempt(&k.back_forward, st, g, AUTHOR, &mut atoms,
                                &[("Alice", u), ("Bob", b), ("Carol", v), ("Dave", AUTHOR)])
            }
            _ => panic!("{}: a pull's answer on a pointer overlay", name),
        };
        assert_eq!(r.is_ok(), took, "{}: the copy from {} to {} ({}), taken {}, and the schema says {:?}",
                   name, u, v, if kind == COPY { "Deliver" } else { "Back forward" }, took, r);
        taken += took as usize;
    }
    assert_eq!(back, backs > 0, "{}: Back forward taken {} times", name, backs);
    // every phone holding the post holds it by an act the schemas allow, and only those
    let holders: Vec<u32> = (0..N as u32).filter(|&v| p.holds(v)).collect();
    assert_eq!(holders.len(), taken + 1, "{}: holders and acts taken", name);
    assert!(holders.iter().all(|v| atoms.item.contains(v)) && atoms.item.len() == holders.len(), "{}: item", name);
    atoms
}

/// With no phone down: no Deliver and no Back forward the schemas allow is left when the delivery ends.
fn quiescent(name: &str, g: &Graph, st: &Store, back: bool, atoms: &PostAtoms) {
    let k = c::contracts();
    for a in 0..N as u32 {
        for x in st.find(a, POINTER) {
            let r = c::post_check(&k.deliver, st, g, AUTHOR, atoms, &[("Alice", a), ("Bob", x[0]), ("Carol", AUTHOR)]);
            assert!(r.is_err(), "{}: Deliver from {} to {} is left", name, x[0], a);
            if back {
                if let Some(b) = source(atoms, a) {
                    let r = c::post_check(&k.back_forward, st, g, AUTHOR, atoms,
                                          &[("Alice", a), ("Bob", b), ("Carol", x[0]), ("Dave", AUTHOR)]);
                    assert!(r.is_err(), "{}: Back forward from {} to {} is left", name, a, x[0]);
                }
            }
        }
    }
}

/// Each pointer design: Feeds, Resilient Feeds (d 2, 3), Backchannel Feeds (d 2, 3) and Short Feeds.
fn designs(g: &Graph, feeds_st: &Store, seed: u64) -> Vec<(String, Store, bool)> {
    let mut tally = Tally::new(ACTS);
    let mut v = vec![("feeds".to_string(), feeds_st.clone(), false)];
    for d in [2, 3] {
        let st = redundant(feeds_st, g, AUTHOR, d, seed, &mut tally);
        v.push((format!("resilient_d{}", d), st.clone(), false));
        v.push((format!("backchannel_d{}", d), st, true));
    }
    v.push(("short_p50".to_string(), shorten(feeds_st, g, AUTHOR, 0.5, seed, &mut tally).0, false));
    v
}

#[test]
fn delivery_holds_to_the_schemas_with_no_phone_down() {
    for seed in [1, 2, 3] {
        let (g, feeds_st) = feeds(seed);
        for (name, st, back) in designs(&g, &feeds_st, seed) {
            let name = format!("{} seed {}", name, seed);
            let atoms = replay(&name, &g, &st, back, &vec![false; N], seed + 10);
            quiescent(&name, &g, &st, back, &atoms);
        }
    }
}

#[test]
fn delivery_holds_to_the_schemas_with_phones_down() {
    for seed in [4, 5] {
        let (g, feeds_st) = feeds(seed);
        let mut r = Rng::new(seed + 20);
        let down: Vec<bool> = (0..N).map(|a| a != AUTHOR as usize && r.chance(0.2)).collect();
        for (name, st, back) in designs(&g, &feeds_st, seed) {
            replay(&format!("{} seed {}, a fifth of the phones down", name, seed), &g, &st, back, &down, seed + 10);
        }
    }
}
