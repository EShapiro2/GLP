//! What happened to each act: attempts, commits, and failures by reason.  Every act function returns
//! `Result<(), &'static str>`, the error naming the precondition that failed or the participant that refused,
//! and `Tally::record` counts it.  The json lists acts in the contract's order and reasons in sorted order.

use std::collections::BTreeMap;

use crate::json::J;

pub type Outcome = Result<(), &'static str>;

pub struct Tally {
    names: &'static [&'static str],
    attempts: Vec<u64>,
    commits: Vec<u64>,
    failed: Vec<BTreeMap<&'static str, u64>>,
}

impl Tally {
    pub fn new(names: &'static [&'static str]) -> Tally {
        let k = names.len();
        Tally { names, attempts: vec![0; k], commits: vec![0; k], failed: (0..k).map(|_| BTreeMap::new()).collect() }
    }

    /// Counts the outcome of an attempt of act `act` and passes it on.
    pub fn record(&mut self, act: usize, out: Outcome) -> Outcome {
        self.attempts[act] += 1;
        match out {
            Ok(()) => self.commits[act] += 1,
            Err(why) => *self.failed[act].entry(why).or_insert(0) += 1,
        }
        out
    }

    pub fn attempts(&self, act: usize) -> u64 {
        self.attempts[act]
    }

    pub fn commits(&self, act: usize) -> u64 {
        self.commits[act]
    }

    pub fn json(&self) -> J {
        J::O(self.names.iter().enumerate().map(|(i, name)| {
            let failed = J::O(self.failed[i].iter().map(|(k, v)| (k.to_string(), (*v).into())).collect());
            (name.to_string(), J::obj(vec![
                ("attempts", self.attempts[i].into()),
                ("commits", self.commits[i].into()),
                ("failed", failed),
            ]))
        }).collect())
    }
}
