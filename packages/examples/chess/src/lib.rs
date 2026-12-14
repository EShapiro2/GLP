//! The logic package of chess: the types Position and Move and the eight
//! functions the contract Chess declares (programs/gce/chess/Chess.txt,
//! "Functions"), computed by the rules of `../chess-rules`, the same rules the
//! chess-board UI package offers moves by.  A text that is no position or no
//! move is read as none: 0 for an integer, and the position given for the
//! position after a move.
#![no_std]
extern crate alloc;

use chess_rules as rules;
use gpm_rt::{text, Out};

fn give(s: &str) -> i64 {
    let mut o = Out::new(s.len());
    o.push(s);
    o.give()
}

fn on(p: i32, l: i32, f: fn(&rules::Position) -> i64) -> i64 {
    rules::position(text(p, l)).map(|x| f(&x)).unwrap_or(0)
}

/// The first position.
#[no_mangle]
pub extern "C" fn first() -> i64 {
    give(&rules::text_of(&rules::first()))
}

/// 1 where the move is legal on the position, else 0.
#[no_mangle]
pub extern "C" fn legal(mp: i32, ml: i32, bp: i32, bl: i32) -> i64 {
    match (rules::move_of(text(mp, ml)), rules::position(text(bp, bl))) {
        (Some(m), Some(b)) => rules::legal(&m, &b) as i64,
        _ => 0,
    }
}

/// The position after the move; the position given where either is none.
#[no_mangle]
pub extern "C" fn after(mp: i32, ml: i32, bp: i32, bl: i32) -> i64 {
    let b = text(bp, bl);
    match (rules::move_of(text(mp, ml)), rules::position(b)) {
        (Some(m), Some(p)) => match rules::after(&m, &p) {
            Some(n) => give(&rules::text_of(&n)),
            None => give(b),
        },
        _ => give(b),
    }
}

/// The side to move: 1 white, 2 black.
#[no_mangle]
pub extern "C" fn side(p: i32, l: i32) -> i64 {
    on(p, l, |x| x.side)
}

/// 1 where the side to move is checkmated.
#[no_mangle]
pub extern "C" fn mate(p: i32, l: i32) -> i64 {
    on(p, l, |x| rules::mate(x) as i64)
}

/// 1 where the side to move may claim a draw.
#[no_mangle]
pub extern "C" fn draw(p: i32, l: i32) -> i64 {
    on(p, l, |x| rules::draw(x) as i64)
}

/// 1 where the game ends in a draw with no claim.
#[no_mangle]
pub extern "C" fn autodraw(p: i32, l: i32) -> i64 {
    on(p, l, |x| rules::autodraw(x) as i64)
}

/// 1 where more than one move was made in the game.
#[no_mangle]
pub extern "C" fn mature(p: i32, l: i32) -> i64 {
    on(p, l, |x| (x.plies > 1) as i64)
}

/// 1 where some legal move on the second position gives the first.
#[no_mangle]
pub extern "C" fn follows(cp: i32, cl: i32, bp: i32, bl: i32) -> i64 {
    match rules::position(text(bp, bl)) {
        Some(b) => rules::follows(&b, text(cp, cl)) as i64,
        None => 0,
    }
}

/// The moves made in the game.
#[no_mangle]
pub extern "C" fn plies(p: i32, l: i32) -> i64 {
    on(p, l, |x| x.plies)
}
