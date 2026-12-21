//! THE CONTRACTS: Feeds and the three that extend it, Resilient Feeds, Backchannel Feeds and Short Feeds, for one
//! feed (its author's).  Read from the clauses in GLP's `programs/gff/` (Feeds.txt, Resilient-Feeds.txt,
//! Backchannel-Feeds.txt, Short-Feeds.txt) and Feeds' full contract (`cascade/Feeds/full-contract.txt`, Labelled
//! Overlay and Knowledge).  Every pointer here is labelled by the one author, so the label is left out.
//!
//! Predicates (held at the first agent named):
//!   pointer(b) at a      a has an author-pointer to b.  Friends of the author hold one to the author by the
//!                        definition of pointers between friends; here only those who follow (see persons.rs).
//!   knows(c) at a        a came to know c by an introduction (Knowledge:3); friends know each other already.
//!   refused(c) at a      a declined to be introduced to c (the persons' memory, so as not to ask again).
//!   pointed(b) at a      a has pointed to b (Short Feeds' history: no pointer to b again after a dropped it).
//!   dropped(b) at a      a has dropped its pointer to b.
//! Holding an item is kept per post, apart from the store (delivery.rs): one item at a time, a tick per agent.
//!
//! Acts:
//!   Labeled point friend (Labelled Overlay:1)   a, with no pointer to her friend b, adds one, if b has a pointer.
//!   Redundant point (Resilient Feeds:1)         a, who has pointers, fewer than d, adds one to her friend b, who
//!                                               has a pointer.
//!   Shorten (Short Feeds:1)                     a replaces her pointer to b by one to c, if a and c know each other
//!                                               and b has a pointer to c; a never had a pointer to c and never
//!                                               dropped one to b.
//!   Introduce (Knowledge:3)                     with x's consent, x comes to know y (one way; Shorten needs both).
//!   Deliver (Feeds:2)                           a receives the item from b, to whom she points; a lacks the item.
//!   Back forward (Backchannel Feeds:1)          a, who got the item by Deliver from b and points to b and c,
//!                                               forwards it to c; c lacks the item.
//! Deliver and Back forward are checked in delivery.rs, where the item is held.

use crate::args;
use crate::graph::Friends;
use crate::store::Store;
use crate::tally::Outcome;

pub const POINTER: u16 = 0;
pub const KNOWS: u16 = 1;
pub const REFUSED: u16 = 2;
pub const POINTED: u16 = 3;
pub const DROPPED: u16 = 4;
pub const PREDS: &[&str] = &["pointer", "knows", "refused", "pointed", "dropped"];

pub const POINT_FRIEND: usize = 0;
pub const REDUNDANT: usize = 1;
pub const SHORTEN: usize = 2;
pub const INTRODUCE: usize = 3;
pub const ACTS: &[&str] = &["Labeled point friend", "Redundant point", "Shorten", "Introduce"];
/// The scenarios' acts (scenarios.rs): the four above, Labeled unpoint, and a follower who stops taking part.
pub const UNPOINT: usize = 4;
pub const STOP: usize = 5;
pub const SCEN_ACTS: &[&str] =
    &["Labeled point friend", "Redundant point", "Shorten", "Introduce", "Labeled unpoint", "Stops taking part"];

/// a has an author-pointer.  The author has none: the author-pointers to the author are her friends'.
pub fn has_pointer(st: &Store, a: u32) -> bool {
    st.count_at(a, POINTER) > 0
}

/// Labelled Overlay:1, Labeled point friend: Alice (a), who has no pointer to her friend Bob (b), adds one, if Bob
/// has a pointer.
pub fn point_friend<G: Friends + ?Sized>(st: &mut Store, g: &G, a: u32, b: u32) -> Outcome {
    if a == b || !g.has(a, b) {
        return Err("not friends");
    }
    if st.has(a, POINTER, args!(b)) {
        return Err("already points to b");
    }
    if !has_pointer(st, b) {
        return Err("b has no pointer");
    }
    st.add(a, POINTER, args!(b));
    st.add(a, POINTED, args!(b));
    Ok(())
}

/// Resilient Feeds:1, Redundant point: Alice (a), who has pointers to at least one person and to fewer than d,
/// adds one to her friend Bob (b), who has a pointer.
pub fn redundant_point<G: Friends + ?Sized>(st: &mut Store, g: &G, d: usize, a: u32, b: u32) -> Outcome {
    let k = st.count_at(a, POINTER);
    if k == 0 {
        return Err("a has no pointer");
    }
    if k >= d {
        return Err("a has d pointers");
    }
    if a == b || !g.has(a, b) {
        return Err("not friends");
    }
    if st.has(a, POINTER, args!(b)) || st.has(a, POINTED, args!(b)) {
        return Err("a has pointed to b");
    }
    if !has_pointer(st, b) {
        return Err("b has no pointer");
    }
    st.add(a, POINTER, args!(b));
    st.add(a, POINTED, args!(b));
    Ok(())
}

/// Labelled Overlay:3, Labeled unpoint: Alice (a), who has a pointer to Carol (c), may remove it, unless Carol is
/// the author and her friend (that pointer is the friendship's).  Short Feeds' history is not touched: its
/// `dropped` is Shorten's alone.
pub fn unpoint<G: Friends + ?Sized>(st: &mut Store, g: &G, author: u32, a: u32, c: u32) -> Outcome {
    if !st.has(a, POINTER, args!(c)) {
        return Err("a has no pointer to c");
    }
    if c == author && g.has(a, c) {
        return Err("the pointer to the author is her friend's");
    }
    st.remove(a, POINTER, args!(c));
    Ok(())
}

/// Alice and Carol know each other: friends, or each introduced to the other.
pub fn know_each_other<G: Friends + ?Sized>(st: &Store, g: &G, a: u32, c: u32) -> bool {
    g.has(a, c) || (st.has(a, KNOWS, args!(c)) && st.has(c, KNOWS, args!(a)))
}

/// Knowledge:3, Introduce, as Short Feeds uses it: x comes to know y, with x's consent (given or refused by the
/// persons).  Bob, who knows both, introduces; he is not recorded.
pub fn introduce(st: &mut Store, x: u32, y: u32, consent: bool) -> Outcome {
    if st.has(x, KNOWS, args!(y)) {
        return Err("already knows");
    }
    if !consent {
        st.add(x, REFUSED, args!(y));
        return Err("no consent");
    }
    st.add(x, KNOWS, args!(y));
    Ok(())
}

/// Short Feeds:1, Shorten: Alice (a) replaces her pointer to Bob (b) by one to Carol (c), provided Alice and Carol
/// know each other and Bob has a pointer to Carol; its logic pragma adds that a has no pointer to c, never pointed
/// to c, and never dropped a pointer to b.
pub fn shorten<G: Friends + ?Sized>(st: &mut Store, g: &G, a: u32, b: u32, c: u32) -> Outcome {
    if !st.has(a, POINTER, args!(b)) {
        return Err("a has no pointer to b");
    }
    if !st.has(b, POINTER, args!(c)) {
        return Err("b has no pointer to c");
    }
    if !know_each_other(st, g, a, c) {
        return Err("a and c do not know each other");
    }
    if st.has(a, POINTER, args!(c)) || st.has(a, POINTED, args!(c)) {
        return Err("a has pointed to c");
    }
    if st.has(a, DROPPED, args!(b)) {
        return Err("a has dropped b");
    }
    st.remove(a, POINTER, args!(b));
    st.add(a, POINTER, args!(c));
    st.add(a, POINTED, args!(c));
    st.add(a, DROPPED, args!(b));
    Ok(())
}

/// The invariants, checked in debug builds after acts: at most `max_pointers` pointers; every pointer recorded as
/// pointed; every pointer to a friend or to someone known both ways.
pub fn invariant<G: Friends + ?Sized>(st: &Store, g: &G, a: u32, max_pointers: usize) -> bool {
    st.count_at(a, POINTER) <= max_pointers
        && st.find(a, POINTER).all(|x| st.has(a, POINTED, args!(x[0])))
        && st.find(a, POINTER).all(|x| know_each_other(st, g, a, x[0]))
}
