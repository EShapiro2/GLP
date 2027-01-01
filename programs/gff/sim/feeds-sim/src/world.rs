//! The world the engine runs while Feeds forms: the agents' local states, the social graph, the tally and the
//! persons.  The environment does nothing on its own while the overlays form (no joining, leaving or crashes);
//! phones down are drawn per post (measures.rs).

use crate::contract::ACTS;
use crate::engine::{Model, Queue};
use crate::graph::Graph;
use crate::persons::{Ev, Persons};
use crate::store::Store;
use crate::tally::Tally;

pub struct World<'g> {
    pub st: Store,
    pub g: &'g Graph,
    pub tally: Tally,
    pub persons: Persons,
}

impl<'g> World<'g> {
    pub fn new(st: Store, g: &'g Graph, persons: Persons) -> Self {
        World { st, g, tally: Tally::new(ACTS), persons }
    }
}

impl<'g> Model for World<'g> {
    type Event = Ev;

    fn handle(&mut self, ev: Ev, q: &mut Queue<Ev>) {
        self.persons.handle(ev, &mut self.st, self.g, &mut self.tally, q);
    }
}
