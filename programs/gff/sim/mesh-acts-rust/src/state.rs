//! The state (mesh_acts.py's `State`): for each agent, each predicate's tuples in insertion order, as the platform
//! keeps an agent's atoms.  Order matters: an agent proposes its first candidate, bound in the order of its atoms.

use crate::hash::{FMap, FSet};
use crate::schema::{Tup, NONE};

/// A table longer than this also gets a hash index (a hub's knows), kept out of line in `big`.
const BIG: usize = 24;

pub struct State {
    s: Vec<Vec<(u8, Vec<Tup>)>>,
    big: FMap<(u32, u8), FSet<Tup>>,
}

impl State {
    /// Agents 1..=n (0 unused).
    pub fn new(n: usize) -> Self {
        State { s: (0..=n).map(|_| Vec::new()).collect(), big: FMap::default() }
    }

    pub fn agents(&self) -> usize {
        self.s.len() - 1
    }

    pub fn add_agent(&mut self) -> u32 {
        self.s.push(Vec::new());
        self.agents() as u32
    }

    #[inline]
    pub fn tuples(&self, x: u32, p: usize) -> &[Tup] {
        if let Some(v) = self.s.get(x as usize) {
            for (q, o) in v {
                if *q as usize == p {
                    return o;
                }
            }
        }
        &[]
    }

    /// Like `tuples`, for a predicate the contract may not have.
    pub fn tuples_opt(&self, x: u32, p: Option<usize>) -> &[Tup] {
        match p {
            Some(p) => self.tuples(x, p),
            None => &[],
        }
    }

    #[inline]
    pub fn has(&self, x: u32, p: usize, t: &Tup) -> bool {
        let tt = self.tuples(x, p);
        if tt.len() > BIG {
            self.big[&(x, p as u8)].contains(t)
        } else {
            tt.iter().any(|y| y == t)
        }
    }

    pub fn add(&mut self, x: u32, p: usize, t: Tup) {
        if self.has(x, p, &t) {
            return;
        }
        let v = &mut self.s[x as usize];
        let o = match v.iter().position(|e| e.0 as usize == p) {
            Some(i) => &mut v[i].1,
            None => {
                v.push((p as u8, Vec::new()));
                &mut v.last_mut().unwrap().1
            }
        };
        o.push(t);
        if o.len() > BIG {
            let k = (x, p as u8);
            if o.len() == BIG + 1 {
                self.big.insert(k, o.iter().cloned().collect());
            } else {
                self.big.get_mut(&k).unwrap().insert(t);
            }
        }
    }

    /// Remove t; with a wildcard (NONE) in it, as Unfollow's ~asked_link(Alice,_,Dave), every tuple that matches.
    /// No tuple held has NONE: an act is taken with every variable bound, and no act adds an atom with a wildcard.
    pub fn remove(&mut self, x: u32, p: usize, t: &Tup) {
        if t.contains(&NONE) {
            let all: Vec<Tup> = self.tuples(x, p).iter().cloned()
                .filter(|y| y.iter().zip(t).all(|(a, b)| *b == NONE || a == b)).collect();
            for y in &all {
                self.remove(x, p, y);
            }
            return;
        }
        if !self.has(x, p, t) {
            return;
        }
        let v = &mut self.s[x as usize];
        let i = v.iter().position(|e| e.0 as usize == p).unwrap();
        let o = &mut v[i].1;
        let was = o.len();
        let j = o.iter().position(|y| y == t).unwrap();
        o.remove(j);
        if was > BIG {
            let k = (x, p as u8);
            if was == BIG + 1 {
                self.big.remove(&k);
            } else {
                self.big.get_mut(&k).unwrap().remove(t);
            }
        }
    }

    /// Give back the room the tables grew into (after the social graph is loaded).
    pub fn shrink(&mut self) {
        for v in self.s.iter_mut() {
            v.shrink_to_fit();
            for (_, o) in v.iter_mut() {
                o.shrink_to_fit();
            }
        }
    }

    /// Bytes held, by predicate (capacities), and the number of atoms: for the memory report.
    pub fn bytes(&self, preds: usize) -> (usize, Vec<usize>, usize) {
        let mut tables = 0;
        let mut by = vec![0; preds];
        let mut atoms = 0;
        for v in &self.s {
            tables += v.capacity() * std::mem::size_of::<(u8, Vec<Tup>)>();
            for (p, o) in v {
                by[*p as usize] += o.capacity() * std::mem::size_of::<Tup>();
                atoms += o.len();
            }
        }
        (tables, by, atoms)
    }
}
