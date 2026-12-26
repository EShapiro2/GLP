//! The acts as the printed schemas of cascade/ have them, on small graphs: one test for each place where the acts
//! once written by hand in contract.rs differed from the contracts (GFF's review of GLP pull request 270, item 3).

use feeds_sim::contract::{self as c, POINTED, POINTER};
use feeds_sim::delivery::Overlay;
use feeds_sim::engine::Queue;
use feeds_sim::graph::Graph;
use feeds_sim::persons::Persons;
use feeds_sim::store::Store;
use feeds_sim::{args, contract::PREDS};

fn graph(n: usize, edges: &[(u32, u32)]) -> Graph {
    let mut e = edges.to_vec();
    Graph::from_edges(n, &mut e)
}

/// The author (0) and her friends' friend pointers, as persons.rs starts every run.
fn start(g: &Graph, followers: &[u32]) -> Store {
    let n = g.n();
    let mut f = vec![false; n];
    for &x in followers {
        f[x as usize] = true;
    }
    let mut st = Store::new(n, PREDS.len());
    let mut p = Persons::new(1, 0, f);
    let mut q = Queue::new();
    p.start(&mut st, g, &mut q);
    st
}

/// 1. Labeled point friend records no `pointed` (Labelled Overlay:1 has no such effect), so Shorten may later move
/// Alice to someone she once pointed to by Labeled point friend.
#[test]
fn point_friend_records_no_pointed() {
    // 0 the author; 1 her friend; 2 a friend of 1; 3 a friend of 1 and of 2
    let g = graph(4, &mut vec![(0, 1), (1, 2), (1, 3), (2, 3)]);
    let mut st = start(&g, &[1, 2, 3]);
    assert_eq!(c::point_friend(&mut st, &g, 0, 3, 1), Ok(()));
    assert!(!st.has(3, POINTED, args!(1)), "Labeled point friend recorded pointed");
    assert_eq!(c::unpoint(&mut st, &g, 0, 3, 1), Ok(()));
    assert_eq!(c::point_friend(&mut st, &g, 0, 2, 1), Ok(()));
    assert_eq!(c::point_friend(&mut st, &g, 0, 3, 2), Ok(()));
    // 3 to 2 to 1: Shorten moves 3 to 1, whom she pointed to before by Labeled point friend
    assert_eq!(c::shorten(&mut st, &g, 0, 3, 2, 1), Ok(()));
    assert!(st.has(3, POINTER, args!(1)) && !st.has(3, POINTER, args!(2)));
}

/// 2. Every friend of the author has her friend pointer to the author (Labelled Overlay:4), following or not, and
/// a follower may point to such a friend.
#[test]
fn every_friend_of_the_author_has_a_pointer() {
    // 0 the author; 1 and 2 her friends, 2 not following; 3 a friend of 2 only
    let g = graph(4, &mut vec![(0, 1), (0, 2), (2, 3)]);
    let mut st = start(&g, &[1, 3]);
    assert!(st.has(1, POINTER, args!(0)) && st.has(2, POINTER, args!(0)));
    assert_eq!(c::point_friend(&mut st, &g, 0, 3, 2), Ok(()));
    // and the friend pointer to the author is not Labeled unpoint's to remove (Carol is not Dave)
    assert!(c::unpoint(&mut st, &g, 0, 2, 0).is_err());
    assert!(st.has(2, POINTER, args!(0)));
}

/// 3. Introduce needs that the introducer knows both (Knowledge:3: Alice knows Bob, Bob knows Alice, Alice knows
/// Carol).
#[test]
fn introduce_needs_an_introducer_who_knows_both() {
    // 1 knows 2 and 3; 4 knows 2 only
    let g = graph(5, &mut vec![(1, 2), (1, 3), (4, 2)]);
    let mut st = start(&g, &[]);
    assert_eq!(c::introduce(&mut st, &g, 0, 4, 2, 3, true), Err("knows(Alice,Carol)"));
    assert!(!st.has(2, c::KNOWS, args!(3)));
    assert_eq!(c::introduce(&mut st, &g, 0, 1, 2, 3, true), Ok(()));
    assert!(st.has(2, c::KNOWS, args!(3)));
}

/// 4. Deliver needs that Bob knows Alice (Feeds:2): a pointer to one who does not know her carries no item.
#[test]
fn deliver_needs_bob_to_know_alice() {
    // 0 the author; 1 her friend; 2 knows 1 one way only (1 was introduced to 2, not 2 to 1)
    let g = graph(3, &mut vec![(0, 1)]);
    let mut st = start(&g, &[1, 2]);
    st.add(2, c::KNOWS, args!(1));
    st.add(2, POINTER, args!(1)); // a pointer no act of these contracts would make
    let k = c::contracts();
    assert!(!c::static_guard(&k.deliver, &st, &g, 0, &[("Alice", 2), ("Bob", 1), ("Carol", 0)]));
    let ov = Overlay::from_pointers(&st, &g, 0, false);
    assert!(!ov.down.of(1).contains(&2), "Deliver from 1 to 2 though 1 does not know 2");
    st.add(1, c::KNOWS, args!(2));
    let ov = Overlay::from_pointers(&st, &g, 0, false);
    assert!(ov.down.of(1).contains(&2));
}

/// 5. Labeled unpoint is the printed schemas' two acts: Labeled unpoint removes any author-pointer but one to the
/// author, Labeled unpoint self (not loaded: no friend of the author leaves the friendship here) the rest.
#[test]
fn labeled_unpoint_is_the_printed_act() {
    let g = graph(3, &mut vec![(0, 1), (1, 2)]);
    let mut st = start(&g, &[1, 2]);
    assert_eq!(c::point_friend(&mut st, &g, 0, 2, 1), Ok(()));
    assert_eq!(c::unpoint(&mut st, &g, 0, 2, 1), Ok(()));
    assert!(!st.has(2, POINTER, args!(1)));
    assert_eq!(c::unpoint(&mut st, &g, 0, 2, 1), Err("pointer(Alice,Carol,Dave)"));
    assert_eq!(c::unpoint(&mut st, &g, 0, 1, 0), Err("two roles one person"));
}

/// Redundant point reads d from the record's parameter and counts the friend pointer to the author among them.
#[test]
fn redundant_point_counts_every_author_pointer() {
    // 0 the author; 1, 2 her friends; 3 a friend of 1 and 2
    let g = graph(4, &mut vec![(0, 1), (0, 2), (1, 3), (2, 3), (1, 2)]);
    let mut st = start(&g, &[1, 2, 3]);
    // 1 holds her friend pointer to 0: with d = 2 she may add one more, with d = 2 not a third
    assert_eq!(c::redundant_point(&mut st, &g, 0, 2, 1, 2), Ok(()));
    assert!(st.has(1, POINTED, args!(2)), "Redundant point records that Alice pointed to Bob");
    assert_eq!(c::point_friend(&mut st, &g, 0, 3, 1), Ok(()));
    // 1 holds two author-pointers now (0 and 2): d = 2 allows no third, d = 3 does
    assert_eq!(c::redundant_point(&mut st, &g, 0, 2, 1, 3), Err("pointer(Alice,<2,Carol)"));
    assert_eq!(c::redundant_point(&mut st, &g, 0, 3, 1, 3), Ok(()));
}
