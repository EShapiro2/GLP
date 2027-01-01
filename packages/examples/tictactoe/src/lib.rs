//! The logic package of tic-tac-toe: the type Board and the five functions
//! the contract Tic-Tac-Toe declares (programs/gce/tictactoe).
//!
//! A board is nine characters, row by row: `.` an empty cell, `x` and `o` the
//! marks.  A cell is a number from 0 to 8.  A side is 1 for X, who moves
//! first, and 2 for O.  The winner of a board is 1 or 2 when that side fills
//! a line, 3 when the board is full with no line, and 0 otherwise.
#![no_std]

use gpm_rt::{text, Out};

const LINES: [[usize; 3]; 8] =
    [[0, 1, 2], [3, 4, 5], [6, 7, 8], [0, 3, 6], [1, 4, 7], [2, 5, 8], [0, 4, 8], [2, 4, 6]];

/// The board, or none if the text is not one.
fn board(p: i32, l: i32) -> Option<[u8; 9]> {
    let s = text(p, l).as_bytes();
    if s.len() != 9 || s.iter().any(|c| !matches!(c, b'.' | b'x' | b'o')) {
        return None;
    }
    let mut b = [0u8; 9];
    b.copy_from_slice(s);
    Some(b)
}

fn count(b: &[u8; 9], m: u8) -> usize {
    b.iter().filter(|&&c| c == m).count()
}

fn win(b: &[u8; 9]) -> i64 {
    for l in LINES {
        if b[l[0]] != b'.' && b[l[0]] == b[l[1]] && b[l[1]] == b[l[2]] {
            return if b[l[0]] == b'x' { 1 } else { 2 };
        }
    }
    if count(b, b'.') == 0 { 3 } else { 0 }
}

fn turn_of(b: &[u8; 9]) -> i64 {
    if count(b, b'x') == count(b, b'o') { 1 } else { 2 }
}

/// The empty board.
#[no_mangle]
pub extern "C" fn empty() -> i64 {
    let mut o = Out::new(9);
    o.push(".........");
    o.give()
}

/// The side to move of a board: 1 or 2; 0 for text that is no board.
#[no_mangle]
pub extern "C" fn turn(p: i32, l: i32) -> i64 {
    match board(p, l) {
        Some(b) => turn_of(&b),
        None => 0,
    }
}

/// 1 if marking the cell on the board is legal: the cell is on the board and
/// empty, and no one has won; 0 otherwise.
#[no_mangle]
pub extern "C" fn legal(c: i64, p: i32, l: i32) -> i64 {
    match board(p, l) {
        Some(b) if (0..9).contains(&c) && b[c as usize] == b'.' && win(&b) == 0 => 1,
        _ => 0,
    }
}

/// The board after the side to move marks the cell; the board itself where
/// the mark is not legal.
#[no_mangle]
pub extern "C" fn after(c: i64, p: i32, l: i32) -> i64 {
    let mut o = Out::new(9);
    match board(p, l) {
        Some(mut b) => {
            if legal(c, p, l) == 1 {
                b[c as usize] = if turn_of(&b) == 1 { b'x' } else { b'o' };
            }
            o.push(unsafe { core::str::from_utf8_unchecked(&b) });
        }
        None => o.push(text(p, l)),
    }
    o.give()
}

/// The winner of a board: 1 or 2, 3 for a draw, 0 while the game goes on.
#[no_mangle]
pub extern "C" fn winner(p: i32, l: i32) -> i64 {
    match board(p, l) {
        Some(b) => win(&b),
        None => 0,
    }
}
