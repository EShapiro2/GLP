//! The rules of chess, FIDE's Laws of Chess, over positions and moves as
//! text: the one source of the chess logic package (`../chess`, the functions
//! of the contract Chess) and of the chess-board UI package (`../chess-board`,
//! which offers only the moves these rules allow).  Integers only, so every
//! device computes the same.
//!
//! A square is 0..63, its file the square mod 8 (a = 0) and its rank the
//! square div 8 (rank 1 = 0): a1 = 0, h8 = 63.  A cell holds 0 if empty, else
//! a piece, its colour times 10 plus its kind: colour 1 white, 2 black; kind 1
//! pawn, 2 knight, 3 bishop, 4 rook, 5 queen, 6 king.  A position is the text
//!
//! `pos([C0, ..., C63], Side, cas(WK, WQ, BK, BQ), EnPassant, HalfMoves, Keys, Plies)`
//!
//! the side to move 1 or 2, the castling rights each 1 or 0, the en passant
//! square or -1, the half-moves since the last capture or pawn move, the
//! earlier positions since then, each `key(Cells, Side, cas(..), EnPassant)`,
//! for repetition, and the moves made in the game.  A move is the text
//! `mv(From, To, Promotion)`, the promotion a kind or 0.  A text that is no
//! position, or no move, is read as none: no move is legal, the position
//! after a move is the position given, and side, mate and the draws are 0.
//!
//! Division truncates and the remainder is never negative, as in GLP.
#![no_std]
extern crate alloc;

use alloc::boxed::Box;
use alloc::string::String;
use alloc::vec::Vec;
use core::fmt::Write;

// ------------------------------------------------------------------ terms

enum Term {
    Int(i64),
    Struct(String, Vec<Term>),
    List(Vec<Term>, Option<Box<Term>>),
    Other,
}

struct Reader<'a> {
    s: &'a [u8],
    i: usize,
}

impl<'a> Reader<'a> {
    fn ws(&mut self) {
        while self.i < self.s.len() && (self.s[self.i] as char).is_ascii_whitespace() {
            self.i += 1;
        }
    }
    fn peek(&mut self) -> Option<u8> {
        self.ws();
        self.s.get(self.i).copied()
    }
    fn eat(&mut self, c: u8) -> bool {
        if self.peek() == Some(c) {
            self.i += 1;
            true
        } else {
            false
        }
    }
    fn term(&mut self, depth: usize) -> Option<Term> {
        if depth > 64 {
            return None;
        }
        let c = self.peek()?;
        if c == b'[' {
            self.i += 1;
            let mut xs = Vec::new();
            if self.eat(b']') {
                return Some(Term::List(xs, None));
            }
            loop {
                xs.push(self.term(depth + 1)?);
                if self.eat(b',') {
                    continue;
                }
                if self.eat(b'|') {
                    let t = self.term(depth + 1)?;
                    if !self.eat(b']') {
                        return None;
                    }
                    return Some(Term::List(xs, Some(Box::new(t))));
                }
                if self.eat(b']') {
                    return Some(Term::List(xs, None));
                }
                return None;
            }
        }
        if c == b'-' || c.is_ascii_digit() {
            let start = self.i;
            if c == b'-' {
                self.i += 1;
            }
            let ds = self.i;
            while self.i < self.s.len() && self.s[self.i].is_ascii_digit() {
                self.i += 1;
            }
            if self.i == ds {
                return None;
            }
            if self.i < self.s.len() && (self.s[self.i] == b'.' || self.s[self.i] == b'e' || self.s[self.i] == b'E') {
                // a real, or something else: read past it, as no integer
                while self.i < self.s.len() && (self.s[self.i].is_ascii_alphanumeric() || self.s[self.i] == b'.' || self.s[self.i] == b'-' || self.s[self.i] == b'+') {
                    self.i += 1;
                }
                return Some(Term::Other);
            }
            let txt = core::str::from_utf8(&self.s[start..self.i]).ok()?;
            return Some(match txt.parse::<i64>() {
                Ok(v) => Term::Int(v),
                Err(_) => Term::Other,
            });
        }
        if c.is_ascii_alphabetic() || c == b'_' {
            let start = self.i;
            while self.i < self.s.len() && (self.s[self.i].is_ascii_alphanumeric() || self.s[self.i] == b'_') {
                self.i += 1;
            }
            let name = String::from(core::str::from_utf8(&self.s[start..self.i]).ok()?);
            if self.i < self.s.len() && self.s[self.i] == b'(' {
                self.i += 1;
                let mut args = Vec::new();
                loop {
                    args.push(self.term(depth + 1)?);
                    if self.eat(b',') {
                        continue;
                    }
                    if self.eat(b')') {
                        break;
                    }
                    return None;
                }
                if c.is_ascii_lowercase() {
                    return Some(Term::Struct(name, args));
                }
                return None;
            }
            return Some(if c.is_ascii_lowercase() { Term::Struct(name, Vec::new()) } else { Term::Other });
        }
        if c == b'\'' || c == b'"' {
            self.i += 1;
            while self.i < self.s.len() && self.s[self.i] != c {
                if self.s[self.i] == b'\\' {
                    self.i += 1;
                }
                self.i += 1;
            }
            if self.i >= self.s.len() {
                return None;
            }
            self.i += 1;
            return Some(Term::Other);
        }
        None
    }
}

fn read(s: &str) -> Option<Term> {
    let mut r = Reader { s: s.as_bytes(), i: 0 };
    let t = r.term(0)?;
    if r.peek().is_some() {
        return None;
    }
    Some(t)
}

fn int(t: &Term) -> Option<i64> {
    if let Term::Int(v) = t { Some(*v) } else { None }
}

fn ints(t: &Term) -> Option<Vec<i64>> {
    match t {
        Term::List(xs, None) => xs.iter().map(int).collect(),
        _ => None,
    }
}

fn cas(t: &Term) -> Option<[i64; 4]> {
    match t {
        Term::Struct(n, a) if n == "cas" && a.len() == 4 => Some([int(&a[0])?, int(&a[1])?, int(&a[2])?, int(&a[3])?]),
        _ => None,
    }
}

// ------------------------------------------------------------------ positions and moves

#[derive(Clone, PartialEq, Eq)]
pub struct Key {
    pub cells: Vec<i64>,
    pub side: i64,
    pub cas: [i64; 4],
    pub ep: i64,
}

#[derive(Clone, PartialEq, Eq)]
pub struct Position {
    pub cells: Vec<i64>,
    pub side: i64,
    pub cas: [i64; 4],
    pub ep: i64,
    pub half: i64,
    pub keys: Vec<Key>,
    pub plies: i64,
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub struct Move {
    pub from: i64,
    pub to: i64,
    pub promotion: i64,
}

/// The position a text is, or none.
pub fn position(s: &str) -> Option<Position> {
    match read(s)? {
        Term::Struct(n, a) if n == "pos" && a.len() == 7 => {
            let keys = match &a[5] {
                Term::List(ks, None) => ks
                    .iter()
                    .map(|k| match k {
                        Term::Struct(n, b) if n == "key" && b.len() == 4 => {
                            Some(Key { cells: ints(&b[0])?, side: int(&b[1])?, cas: cas(&b[2])?, ep: int(&b[3])? })
                        }
                        _ => None,
                    })
                    .collect::<Option<Vec<_>>>()?,
                _ => return None,
            };
            let cells = ints(&a[0])?;
            if cells.len() > 64 {
                return None;
            }
            Some(Position {
                cells,
                side: int(&a[1])?,
                cas: cas(&a[2])?,
                ep: int(&a[3])?,
                half: int(&a[4])?,
                keys,
                plies: int(&a[6])?,
            })
        }
        _ => None,
    }
}

/// The move a text is, or none.
pub fn move_of(s: &str) -> Option<Move> {
    match read(s)? {
        Term::Struct(n, a) if n == "mv" && a.len() == 3 => {
            Some(Move { from: int(&a[0])?, to: int(&a[1])?, promotion: int(&a[2])? })
        }
        _ => None,
    }
}

fn write_cells(o: &mut String, cs: &[i64]) {
    o.push('[');
    for (i, c) in cs.iter().enumerate() {
        if i > 0 {
            o.push_str(", ");
        }
        let _ = write!(o, "{}", c);
    }
    o.push(']');
}

fn write_cas(o: &mut String, c: &[i64; 4]) {
    let _ = write!(o, "cas({}, {}, {}, {})", c[0], c[1], c[2], c[3]);
}

/// The text of a position, as GLP's term_to_string prints its term.
pub fn text_of(p: &Position) -> String {
    let mut o = String::with_capacity(256 + p.keys.len() * 256);
    o.push_str("pos(");
    write_cells(&mut o, &p.cells);
    let _ = write!(o, ", {}, ", p.side);
    write_cas(&mut o, &p.cas);
    let _ = write!(o, ", {}, {}, [", p.ep, p.half);
    for (i, k) in p.keys.iter().enumerate() {
        if i > 0 {
            o.push_str(", ");
        }
        o.push_str("key(");
        write_cells(&mut o, &k.cells);
        let _ = write!(o, ", {}, ", k.side);
        write_cas(&mut o, &k.cas);
        let _ = write!(o, ", {})", k.ep);
    }
    let _ = write!(o, "], {})", p.plies);
    o
}

/// The text of a move.
pub fn move_text(m: &Move) -> String {
    let mut o = String::new();
    let _ = write!(o, "mv({}, {}, {})", m.from, m.to, m.promotion);
    o
}

// ------------------------------------------------------------------ arithmetic, as GLP's

fn div(a: i64, b: i64) -> i64 {
    a.wrapping_div(b)
}
fn md(a: i64, b: i64) -> i64 {
    a.rem_euclid(b)
}

fn cell(b: &[i64], i: i64) -> i64 {
    if i >= 0 && (i as usize) < b.len() { b[i as usize] } else { 0 }
}

fn set(b: &mut [i64], i: i64, v: i64) {
    if i >= 0 && (i as usize) < b.len() {
        b[i as usize] = v;
    }
}

// ------------------------------------------------------------------ the first position

pub fn first() -> Position {
    let mut cells = Vec::with_capacity(64);
    cells.extend_from_slice(&[14, 12, 13, 15, 16, 13, 12, 14]);
    cells.extend_from_slice(&[11; 8]);
    cells.extend_from_slice(&[0; 32]);
    cells.extend_from_slice(&[21; 8]);
    cells.extend_from_slice(&[24, 22, 23, 25, 26, 23, 22, 24]);
    Position { cells, side: 1, cas: [1, 1, 1, 1], ep: -1, half: 0, keys: Vec::new(), plies: 0 }
}

// ------------------------------------------------------------------ attack

fn sgn(x: i64) -> i64 {
    if x > 0 { 1 } else if x < 0 { -1 } else { 0 }
}

/// The squares strictly between F and T, on one line, are empty.
fn path(b: &[i64], f: i64, df: i64, dr: i64, t: i64) -> bool {
    let d = 8 * sgn(dr) + sgn(df);
    let mut s = f + d;
    let mut steps = 0;
    while s != t {
        if s < 0 || s as usize >= b.len().max(64) || steps > 64 || cell(b, s) != 0 {
            return false;
        }
        s += d;
        steps += 1;
    }
    true
}

/// The piece P on F attacks T.
fn attacks(b: &[i64], f: i64, t: i64, p: i64) -> bool {
    let df = md(t, 8) - md(f, 8);
    let dr = div(t, 8) - div(f, 8);
    let (k, c) = (md(p, 10), div(p, 10));
    let diag = df.abs() == dr.abs() && df != 0;
    let line = (df == 0 && dr != 0) || (dr == 0 && df != 0);
    match k {
        1 => df.abs() == 1 && dr == 3 - 2 * c,
        2 => df.abs() * dr.abs() == 2,
        3 => diag && path(b, f, df, dr, t),
        4 => line && path(b, f, df, dr, t),
        5 => (diag || line) && path(b, f, df, dr, t),
        6 => df.abs() <= 1 && dr.abs() <= 1,
        _ => false,
    }
}

/// A piece of colour C attacks the square Sq.
fn attacked(b: &[i64], sq: i64, c: i64) -> bool {
    (0..b.len()).any(|i| div(b[i], 10) == c && attacks(b, i as i64, sq, b[i]))
}

/// The king of colour Side is attacked.
fn in_check(b: &[i64], side: i64) -> bool {
    let k = 10 * side + 6;
    let s = b.iter().position(|&x| x == k).map(|i| i as i64).unwrap_or(-1);
    attacked(b, s, 3 - side)
}

// ------------------------------------------------------------------ legality

fn pshape(side: i64, q: i64, f: i64, t: i64, b: &[i64], ep: i64) -> bool {
    let df = md(t, 8) - md(f, 8);
    let dr = div(t, 8) - div(f, 8);
    if q == 0 && df == 0 && dr == 3 - 2 * side {
        return true;
    }
    if q == 0 && df == 0 && dr == 6 - 4 * side && div(f, 8) == 5 * side - 4 {
        return cell(b, f + 24 - 16 * side) == 0;
    }
    if df.abs() == 1 && dr == 3 - 2 * side && q != 0 {
        return true;
    }
    q == 0 && df.abs() == 1 && dr == 3 - 2 * side && t == ep
}

fn prom(side: i64, t: i64, pr: i64) -> bool {
    let last = div(t, 8) == 14 - 7 * side;
    (last && (2..=5).contains(&pr)) || (!last && pr == 0)
}

fn castle(side: i64, f: i64, t: i64, q: i64, b: &[i64], cas: &[i64; 4]) -> bool {
    if q != 0 {
        return false;
    }
    let ok = |x: i64, y: i64, r: i64, r0: i64, a1: bool, a2: bool| x == 0 && y == 0 && r == r0 && !a1 && !a2;
    match (side, f, t) {
        (1, 4, 6) if cas[0] == 1 => ok(cell(b, 5), 0, cell(b, 7), 14, attacked(b, 4, 2), attacked(b, 5, 2)),
        (1, 4, 2) if cas[1] == 1 => ok(cell(b, 3), cell(b, 1), cell(b, 0), 14, attacked(b, 4, 2), attacked(b, 3, 2)),
        (2, 60, 62) if cas[2] == 1 => ok(cell(b, 61), 0, cell(b, 63), 24, attacked(b, 60, 1), attacked(b, 61, 1)),
        (2, 60, 58) if cas[3] == 1 => ok(cell(b, 59), cell(b, 57), cell(b, 56), 24, attacked(b, 60, 1), attacked(b, 59, 1)),
        _ => false,
    }
}

fn pseudo(k: i64, p: i64, q: i64, m: &Move, b: &[i64], side: i64, cas: &[i64; 4], ep: i64) -> bool {
    let (f, t, pr) = (m.from, m.to, m.promotion);
    match k {
        2..=5 if pr == 0 => attacks(b, f, t, p),
        6 if pr == 0 && (t - f).abs() != 2 => attacks(b, f, t, p),
        6 if pr == 0 => castle(side, f, t, q, b, cas),
        1 => pshape(side, q, f, t, b, ep) && prom(side, t, pr),
        _ => false,
    }
}

/// The move is legal on the position.
pub fn legal(m: &Move, p: &Position) -> bool {
    let (f, t) = (m.from, m.to);
    if !(0..=63).contains(&f) || !(0..=63).contains(&t) || f == t {
        return false;
    }
    let b = &p.cells;
    let (pc, q) = (cell(b, f), cell(b, t));
    if div(pc, 10) != p.side || div(q, 10) == p.side {
        return false;
    }
    if !pseudo(md(pc, 10), pc, q, m, b, p.side, &p.cas, p.ep) {
        return false;
    }
    let mut buf = [0i64; 64];
    let b2 = &mut buf[..b.len()];
    move_board(b, m, p.ep, b2) && !in_check(b2, p.side)
}

// ------------------------------------------------------------------ the move made

/// The cells after the move, into [b2], of the length of [b]; false where
/// the promotion is a negative kind.
fn move_board(b: &[i64], m: &Move, ep: i64, b2: &mut [i64]) -> bool {
    let (f, t, pr) = (m.from, m.to, m.promotion);
    if pr < 0 {
        return false;
    }
    let p = cell(b, f);
    let (k, c) = (md(p, 10), div(p, 10));
    let placed = if pr == 0 { p } else { 10 * div(p, 10) + pr };
    b2.copy_from_slice(b);
    set(b2, f, 0);
    set(b2, t, placed);
    if k == 1 && t == ep && md(f, 8) != md(t, 8) {
        set(b2, t - 24 + 16 * c, 0);
    } else if k == 6 && t - f == 2 {
        set(b2, f + 3, 0);
        set(b2, f + 1, 10 * c + 4);
    } else if k == 6 && f - t == 2 {
        set(b2, f - 4, 0);
        set(b2, f - 1, 10 * c + 4);
    }
    true
}

fn kp(x: i64, f: i64, t: i64, k: i64, r: i64) -> i64 {
    if f == k || f == r || t == k || t == r { 0 } else { x }
}

/// The position after the move, made as given (its legality is asked apart);
/// none where the move names no square of the position or a negative kind.
pub fn after(m: &Move, p: &Position) -> Option<Position> {
    let (f, t) = (m.from, m.to);
    if f < 0 || t < 0 {
        return None;
    }
    let b = &p.cells;
    let (pc, q) = (cell(b, f), cell(b, t));
    let mut cells = p.cells.clone();
    if !move_board(b, m, p.ep, &mut cells) {
        return None;
    }
    let c = &p.cas;
    let cas = [kp(c[0], f, t, 4, 7), kp(c[1], f, t, 4, 0), kp(c[2], f, t, 60, 63), kp(c[3], f, t, 60, 56)];
    let ep = if md(pc, 10) == 1 && (t - f).abs() == 16 { div(f + t, 2) } else { -1 };
    let irreversible = md(pc, 10) == 1 || q != 0;
    let (half, keys) = if irreversible {
        (0, Vec::new())
    } else {
        let mut ks = Vec::with_capacity(p.keys.len() + 1);
        ks.push(Key { cells: p.cells.clone(), side: p.side, cas: p.cas, ep: p.ep });
        ks.extend(p.keys.iter().cloned());
        (p.half + 1, ks)
    };
    Some(Position { cells, side: 3 - p.side, cas, ep, half, keys, plies: p.plies + 1 })
}

// ------------------------------------------------------------------ mate and draw

/// The side to move has a legal move.
pub fn has_move(p: &Position) -> bool {
    for f in 0..64 {
        if div(cell(&p.cells, f), 10) != p.side {
            continue;
        }
        for t in 0..64 {
            if legal(&Move { from: f, to: t, promotion: 0 }, p) || legal(&Move { from: f, to: t, promotion: 5 }, p) {
                return true;
            }
        }
    }
    false
}

/// The side to move is checkmated.
pub fn mate(p: &Position) -> bool {
    in_check(&p.cells, p.side) && !has_move(p)
}

fn reps(p: &Position) -> usize {
    let k = Key { cells: p.cells.clone(), side: p.side, cas: p.cas, ep: p.ep };
    p.keys.iter().filter(|x| **x == k).count()
}

/// A draw the player to move may claim: the position the third time
/// (Article 9.2), or fifty moves by each player with no capture and no pawn
/// move (9.3).
pub fn draw(p: &Position) -> bool {
    reps(p) >= 2 || p.half >= 100
}

fn insufficient(b: &[i64]) -> bool {
    let (mut n, mut m) = (0, 0);
    for &x in b {
        if x == 0 || md(x, 10) == 6 {
            continue;
        }
        n += 1;
        if (2..=3).contains(&md(x, 10)) {
            m += 1;
        }
    }
    n == 0 || (n == 1 && m == 1)
}

/// A draw that ends the game with no claim, unless the position is mate
/// (Article 5.1.1): stalemate (5.2.1); a dead position, here the kings alone
/// or with one knight or one bishop (5.2.2); the position the fifth time and
/// seventy-five moves by each player with no capture and no pawn move (9.6).
pub fn autodraw(p: &Position) -> bool {
    if mate(p) {
        return false;
    }
    let stale = !in_check(&p.cells, p.side) && !has_move(p);
    stale || insufficient(&p.cells) || reps(p) >= 4 || p.half >= 150
}

/// Some legal move on the position gives the position whose text is [c]:
/// a pawn to the last rank tries each promotion, queen, rook, bishop and
/// knight.
pub fn follows(p: &Position, c: &str) -> bool {
    for f in 0..64 {
        let x = cell(&p.cells, f);
        if div(x, 10) != p.side {
            continue;
        }
        for t in 0..64 {
            let kinds: &[i64] = if md(x, 10) == 1 && (t < 8 || t > 55) { &[5, 4, 3, 2] } else { &[0] };
            for &k in kinds {
                let m = Move { from: f, to: t, promotion: k };
                if legal(&m, p) {
                    if let Some(n) = after(&m, p) {
                        if text_of(&n) == c {
                            return true;
                        }
                    }
                }
            }
        }
    }
    false
}

/// The squares the piece on F may go to (any promotion).
pub fn targets(p: &Position, f: i64) -> Vec<i64> {
    (0..64)
        .filter(|&t| [0, 5, 4, 3, 2].iter().any(|&k| legal(&Move { from: f, to: t, promotion: k }, p)))
        .collect()
}
