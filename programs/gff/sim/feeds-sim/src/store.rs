//! Each agent's local state: the atoms of the contract's predicates that the agent holds, as the contract defines
//! local states.  An atom is a predicate and up to `ARITY` arguments (agent numbers, or small values), 16 bytes.
//! An agent's atoms are a short list, scanned linearly: right while an agent holds tens of atoms.  A predicate of
//! which an agent may hold hundreds or more deserves its own index (a sorted `Vec` per agent, or a `Rel`).
//!
//! Set semantics: an atom is held at most once.  Results never depend on the order of an agent's atoms beyond
//! what the same sequence of operations gives, so runs stay reproducible.

pub const ARITY: usize = 3;
pub const NO: u32 = u32::MAX;

pub type Pred = u16;
pub type Args = [u32; ARITY];

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct Atom {
    pub pred: Pred,
    pub args: Args,
}

/// `args!(b)`, `args!(b, item)`: arguments, the unused ones `NO`.
#[macro_export]
macro_rules! args {
    ($a:expr) => { [$a, $crate::store::NO, $crate::store::NO] };
    ($a:expr, $b:expr) => { [$a, $b, $crate::store::NO] };
    ($a:expr, $b:expr, $c:expr) => { [$a, $b, $c] };
}

#[derive(Clone)]
pub struct Store {
    at: Vec<Vec<Atom>>,
    per_pred: Vec<u64>,
}

impl Store {
    pub fn new(agents: usize, preds: usize) -> Store {
        Store { at: (0..agents).map(|_| Vec::new()).collect(), per_pred: vec![0; preds] }
    }

    pub fn agents(&self) -> usize {
        self.at.len()
    }

    pub fn add_agent(&mut self) -> u32 {
        self.at.push(Vec::new());
        (self.at.len() - 1) as u32
    }

    pub fn has(&self, a: u32, pred: Pred, args: Args) -> bool {
        self.at[a as usize].iter().any(|x| x.pred == pred && x.args == args)
    }

    /// Adds the atom at agent a; false if a held it already.
    pub fn add(&mut self, a: u32, pred: Pred, args: Args) -> bool {
        if self.has(a, pred, args) {
            return false;
        }
        self.at[a as usize].push(Atom { pred, args });
        self.per_pred[pred as usize] += 1;
        true
    }

    /// Removes the atom at agent a; false if a did not hold it.
    pub fn remove(&mut self, a: u32, pred: Pred, args: Args) -> bool {
        let v = &mut self.at[a as usize];
        match v.iter().position(|x| x.pred == pred && x.args == args) {
            Some(i) => {
                v.swap_remove(i);
                self.per_pred[pred as usize] -= 1;
                true
            }
            None => false,
        }
    }

    /// The arguments of agent a's atoms of `pred`.
    pub fn find(&self, a: u32, pred: Pred) -> impl Iterator<Item = &Args> + '_ {
        self.at[a as usize].iter().filter(move |x| x.pred == pred).map(|x| &x.args)
    }

    /// How many atoms of `pred` agent a holds.
    pub fn count_at(&self, a: u32, pred: Pred) -> usize {
        self.find(a, pred).count()
    }

    /// How many atoms of `pred` all agents hold together.
    pub fn count(&self, pred: Pred) -> u64 {
        self.per_pred[pred as usize]
    }

    /// Removes every atom of agent a (an agent that leaves or loses its phone); returns them.
    pub fn clear(&mut self, a: u32) -> Vec<Atom> {
        let v = std::mem::take(&mut self.at[a as usize]);
        for x in &v {
            self.per_pred[x.pred as usize] -= 1;
        }
        v
    }

    pub fn bytes(&self) -> usize {
        self.at.capacity() * std::mem::size_of::<Vec<Atom>>()
            + self.at.iter().map(|v| v.capacity() * std::mem::size_of::<Atom>()).sum::<usize>()
    }
}
