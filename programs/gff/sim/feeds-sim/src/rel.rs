//! Compact forms for one predicate that dominates memory or time, instead of its atoms in the general store: a
//! relation between agents that changes during the run (follows, points to, linked with).
//!
//! `Rel`: many values per agent, a short list each (24 bytes per agent plus 4 per pair).  For a relation with at
//! most one value per agent (a parent, a chosen relay) use `One`: 4 bytes per agent, `NONE` when absent.

pub const NONE: u32 = u32::MAX;

pub struct Rel {
    out: Vec<Vec<u32>>,
    pairs: usize,
}

impl Rel {
    pub fn new(n: usize) -> Rel {
        Rel { out: (0..n).map(|_| Vec::new()).collect(), pairs: 0 }
    }

    pub fn of(&self, a: u32) -> &[u32] {
        &self.out[a as usize]
    }

    pub fn has(&self, a: u32, b: u32) -> bool {
        self.out[a as usize].contains(&b)
    }

    /// Adds (a, b); false if it was there.
    pub fn add(&mut self, a: u32, b: u32) -> bool {
        let v = &mut self.out[a as usize];
        if v.contains(&b) {
            return false;
        }
        v.push(b);
        self.pairs += 1;
        true
    }

    /// Removes (a, b), keeping the order of the rest; false if it was not there.
    pub fn remove(&mut self, a: u32, b: u32) -> bool {
        let v = &mut self.out[a as usize];
        match v.iter().position(|&x| x == b) {
            Some(i) => {
                v.remove(i);
                self.pairs -= 1;
                true
            }
            None => false,
        }
    }

    pub fn pairs(&self) -> usize {
        self.pairs
    }

    pub fn add_agent(&mut self) -> u32 {
        self.out.push(Vec::new());
        (self.out.len() - 1) as u32
    }

    pub fn bytes(&self) -> usize {
        self.out.capacity() * std::mem::size_of::<Vec<u32>>() + self.out.iter().map(|v| v.capacity() * 4).sum::<usize>()
    }
}

pub struct One {
    v: Vec<u32>,
}

impl One {
    pub fn new(n: usize) -> One {
        One { v: vec![NONE; n] }
    }
    pub fn get(&self, a: u32) -> Option<u32> {
        let x = self.v[a as usize];
        if x == NONE { None } else { Some(x) }
    }
    pub fn set(&mut self, a: u32, b: u32) {
        self.v[a as usize] = b;
    }
    pub fn clear(&mut self, a: u32) {
        self.v[a as usize] = NONE;
    }
    pub fn bytes(&self) -> usize {
        self.v.capacity() * 4
    }
}
