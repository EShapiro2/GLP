//! Matching a schema against the state (mesh_acts.py's `match_tuple`, `holds`, `part_fails`, `distinct_ok`,
//! `candidates`), and the keys that name an attempt.

use crate::schema::{tup_of, Arg, Atom, Bind, Schema, Tup, KEYV, MAXV, NONE};
use crate::state::State;

/// Extend binding b so that the atom's arguments match tuple t; None if they do not.
#[inline]
pub fn match_tuple(rest: &[Arg], t: &Tup, b: &Bind) -> Option<Bind> {
    let mut nb = *b;
    for (i, a) in rest.iter().enumerate() {
        let v = t[i];
        match *a {
            Arg::Wild => {}
            Arg::Var(j) => {
                let w = nb[j as usize];
                if w == NONE {
                    nb[j as usize] = v;
                } else if w != v {
                    return None;
                }
            }
            Arg::Const(c) => {
                if c != v {
                    return None;
                }
            }
        }
    }
    Some(nb)
}

/// Whether the atom holds in its first argument's state under binding b.  A count ignores the sign, as in Python.
pub fn holds(st: &State, a: &Atom, b: &Bind) -> bool {
    let x = b[a.first];
    if let Some((ci, _, _)) = a.count {
        let mut cnt: u32 = 0;
        'tup: for t in st.tuples(x, a.pred) {
            for (j, arg) in a.rest.iter().enumerate() {
                if j == ci || matches!(arg, Arg::Wild) {
                    continue;
                }
                if t[j] != arg.val(b) {
                    continue 'tup;
                }
            }
            cnt += 1;
        }
        return a.holds_count(cnt);
    }
    let r = if a.ground {
        st.has(x, a.pred, &tup_of(&a.rest, b))
    } else {
        st.tuples(x, a.pred).iter().any(|t| match_tuple(&a.rest, t, b).is_some())
    };
    r != a.neg
}

/// The atoms of role r's part that do not hold, as a bit mask of their places in the part.
pub fn part_fails(st: &State, sc: &Schema, r: usize, b: &Bind) -> u64 {
    let mut m = 0;
    for (i, a) in sc.part(r).iter().enumerate() {
        if !holds(st, a, b) {
            m |= 1 << i;
        }
    }
    m
}

#[inline]
pub fn distinct_ok(sc: &Schema, b: &Bind) -> bool {
    sc.apart.iter().all(|&(r, r2)| {
        let v = b[r];
        v == NONE || v != b[r2]
    })
}

/// The bindings under which x, as the schema's first role, may propose it: its own part holds.
pub fn candidates(st: &State, sc: &Schema, x: u32) -> Vec<Bind> {
    let mut b0 = [NONE; MAXV];
    b0[sc.init] = x;
    let mut bs = vec![b0];
    for a in &sc.binders {
        let tt = st.tuples(x, a.pred);
        if tt.is_empty() {
            return Vec::new();
        }
        let mut nbs = Vec::new();
        for b in &bs {
            for t in tt {
                if let Some(nb) = match_tuple(&a.rest, t, b) {
                    nbs.push(nb);
                }
            }
        }
        bs = nbs;
        if bs.is_empty() {
            return bs;
        }
    }
    bs.retain(|b| {
        b[..sc.vars.len()].iter().all(|&v| v != NONE) && distinct_ok(sc, b) && sc.checks.iter().all(|a| holds(st, a, b))
    });
    bs
}

/// An attempt of an act no one wills: the schema and every variable's value.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct Key {
    pub sc: u8,
    pub v: [u32; KEYV],
}

impl Key {
    pub fn of(si: usize, sc: &Schema, b: &Bind) -> Key {
        let mut v = [NONE; KEYV];
        v[..sc.vars.len()].copy_from_slice(&b[..sc.vars.len()]);
        Key { sc: si as u8, v }
    }

    pub fn binding(&self) -> Bind {
        let mut b = [NONE; MAXV];
        b[..KEYV].copy_from_slice(&self.v);
        b
    }
}
