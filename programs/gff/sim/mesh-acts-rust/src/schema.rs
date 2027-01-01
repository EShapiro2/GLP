//! Values, atoms and the schemas of a contract's acts, as the driver compiles them from the cascade record's
//! `full-schemas.txt` (mesh_acts.py's `Atom` and `Schema`), and the contract's vocabulary: which predicates and
//! acts the run and its measures name.

/// A value is a u32: an agent's number, a small integer constant as itself, or a name (an item) as
/// `STR_BASE + i`, i its index in `Names`.  `NONE` is Python's None: a wildcard's or an unbound variable's value.
pub const NONE: u32 = u32::MAX;
/// The unused places of a tuple with fewer than three arguments.
pub const PAD: u32 = u32::MAX - 1;
pub const STR_BASE: u32 = 1 << 30;
/// The most variables of any act, and of an act no one wills (its key holds them all).
pub const MAXV: usize = 8;
pub const KEYV: usize = 5;

/// An atom's arguments after the first.
pub type Tup = [u32; 3];
/// A binding: a value per variable of the schema, NONE where unbound.
pub type Bind = [u32; MAXV];

#[derive(Clone, Copy, Debug)]
pub enum Arg {
    Wild,
    Var(u8),
    Const(u32),
}

impl Arg {
    #[inline]
    pub fn val(&self, b: &Bind) -> u32 {
        match *self {
            Arg::Wild => NONE,
            Arg::Var(i) => b[i as usize],
            Arg::Const(c) => c,
        }
    }
}

pub struct Atom {
    pub pred: usize,
    pub neg: bool,
    /// The variable of its first argument (the agent whose state holds it).
    pub first: usize,
    pub rest: Vec<Arg>,
    /// A count, as in pointer(Alice,<5,Dave): (its place in rest, op 0 < 1 <= 2 >= 3 >, the bound).
    pub count: Option<(usize, u8, u32)>,
    pub ground: bool,
    /// A refusal for it can never be lifted (no act ever changes it back): see Platform::run.
    pub never: bool,
}

impl Atom {
    pub fn holds_count(&self, cnt: u32) -> bool {
        let (_, op, k) = self.count.unwrap();
        match op {
            0 => cnt < k,
            1 => cnt <= k,
            2 => cnt >= k,
            _ => cnt > k,
        }
    }
}

#[inline]
pub fn tup_of(rest: &[Arg], b: &Bind) -> Tup {
    let mut t = [PAD; 3];
    for (i, a) in rest.iter().enumerate() {
        t[i] = a.val(b);
    }
    t
}

pub struct Schema {
    pub name: String,
    /// Guarded by someone: taken only by will (Post, Follow, Unfollow, Labeled unpoint), never by the platform.
    pub guarded: bool,
    pub vars: Vec<String>,
    /// The first role, who proposes it, and the other roles touched, who vote (as variables).
    pub init: usize,
    pub participants: Vec<usize>,
    pub item_var: Option<usize>,
    pub alice_var: Option<usize>,
    /// The roles, in order, other than Alice and Dave: those who learn that Alice follows (Platform::tell).
    pub tell_vars: Vec<usize>,
    /// Pairs of roles that must name different agents.
    pub apart: Vec<(usize, usize)>,
    pub removes: Vec<Atom>,
    pub adds: Vec<Atom>,
    /// The proposer's own atoms that bind variables, in the order they bind, and those that only check.
    pub binders: Vec<Atom>,
    pub checks: Vec<Atom>,
    /// Each role's part: the atoms of its state the act needs.
    pub parts: Vec<(usize, Vec<Atom>)>,
    /// The predicates the proposer's own part reads, as a bit mask.
    pub own_preds: u64,
}

impl Schema {
    pub fn part(&self, r: usize) -> &[Atom] {
        for (rr, atoms) in &self.parts {
            if *rr == r {
                return atoms;
            }
        }
        &[]
    }

    pub fn var(&self, name: &str) -> Option<usize> {
        self.vars.iter().position(|v| v == name)
    }

    pub fn need_var(&self, name: &str) -> usize {
        self.var(name).unwrap_or_else(|| panic!("{}: no variable {}", self.name, name))
    }
}

/// The names (items) a run uses, as values from STR_BASE on.
pub struct Names {
    pub names: Vec<String>,
}

impl Names {
    pub fn id(&mut self, s: &str) -> u32 {
        match self.names.iter().position(|x| x == s) {
            Some(i) => STR_BASE + i as u32,
            None => {
                self.names.push(s.to_string());
                STR_BASE + self.names.len() as u32 - 1
            }
        }
    }
    /// A value as the driver reads it back: a name, or the number.
    pub fn show(&self, v: u32) -> String {
        if v >= STR_BASE && v != NONE && v != PAD {
            self.names[(v - STR_BASE) as usize].clone()
        } else {
            v.to_string()
        }
    }
}

/// What the run and its measures name in the contract: Feeds' and Mesh Feeds' predicates and willed acts.  This is
/// the one place to change for a contract with other names (README, "A new contract").  A predicate or act the
/// contract does not have is None: a measure that reads it finds nothing, and a scenario that needs it refuses.
pub struct Vocab {
    pub knows: usize,
    pub friend: usize,
    pub pointer: usize,
    pub item: Option<usize>,
    pub item_from: usize,
    pub follows: usize,
    pub left: Option<usize>,
    pub asking: Option<usize>,
    pub link_request: Option<usize>,
    pub owes: Option<usize>,
    pub post: usize,
    pub follow: usize,
    pub unfollow: Option<usize>,
    pub labeled_unpoint: Option<usize>,
}

impl Vocab {
    pub fn new(preds: &[String], sch: &[Schema]) -> Self {
        let p = |s: &str| preds.iter().position(|x| x == s);
        let need = |s: &str| p(s).unwrap_or_else(|| panic!("the contract has no predicate {}", s));
        let a = |s: &str| sch.iter().position(|x| x.name == s);
        Vocab {
            knows: need("knows"),
            friend: need("friend"),
            pointer: need("pointer"),
            item: p("item"),
            item_from: need("item_from"),
            follows: need("follows"),
            left: p("left"),
            asking: p("asking"),
            link_request: p("link_request"),
            owes: p("owes"),
            post: a("post").expect("the contract has no act Post"),
            follow: a("follow").expect("the contract has no act Follow"),
            unfollow: a("unfollow"),
            labeled_unpoint: a("labeled_unpoint"),
        }
    }
}
