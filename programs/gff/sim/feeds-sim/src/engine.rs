//! A discrete-event engine: a queue of timed events, handled in time order, ties in the order they were
//! scheduled, until the horizon or until nothing is left.  Time is an integer number of ticks (a millisecond,
//! say), so ordering never meets a float's rounding.
//!
//! A model implements `Model`: its own event type and what each event does.  Events carry agent numbers and small
//! values only (keep the enum to 16 bytes or so: the queue holds millions of them at scale).

use std::cmp::Reverse;
use std::collections::BinaryHeap;

pub type Tick = u64;

pub struct Queue<E> {
    heap: BinaryHeap<Reverse<(Tick, u64, E)>>,
    seq: u64,
    pub now: Tick,
}

impl<E: Ord> Queue<E> {
    pub fn new() -> Self {
        Queue { heap: BinaryHeap::new(), seq: 0, now: 0 }
    }

    /// Schedules `ev` at `at` (not before now).
    pub fn at(&mut self, at: Tick, ev: E) {
        let at = at.max(self.now);
        self.heap.push(Reverse((at, self.seq, ev)));
        self.seq += 1;
    }

    /// Schedules `ev` after a delay in ticks.
    pub fn after(&mut self, delay: Tick, ev: E) {
        self.at(self.now.saturating_add(delay), ev);
    }

    pub fn len(&self) -> usize {
        self.heap.len()
    }

    pub fn bytes(&self) -> usize {
        self.heap.capacity() * std::mem::size_of::<Reverse<(Tick, u64, E)>>()
    }
}

pub trait Model {
    type Event: Ord;
    fn handle(&mut self, ev: Self::Event, q: &mut Queue<Self::Event>);
}

/// Runs to the horizon or until the queue is empty; returns the number of events handled.
pub fn run<M: Model>(m: &mut M, q: &mut Queue<M::Event>, horizon: Tick) -> u64 {
    let mut handled = 0;
    while let Some(Reverse((t, s, ev))) = q.heap.pop() {
        if t > horizon {
            q.heap.push(Reverse((t, s, ev)));       // left for a later run, in its place
            q.now = horizon;
            break;
        }
        q.now = t;
        m.handle(ev, q);
        handled += 1;
    }
    handled
}
