//! A UI package for chess: it draws a position of the chess logic package as
//! a board, white at the bottom, with a line above it saying who is to move
//! or how the game ended; and it picks a move with taps, the piece and then
//! its square, offering only the moves the rules allow (the rules of
//! `../chess-rules`, the chess logic package's own).  A pawn reaching the
//! last rank asks one tap more: the queen on that square and the knight, the
//! rook and the bishop on the three squares behind it on its file; the piece
//! tapped is the one it becomes.  The contract still decides: the board only
//! offers.
//!
//! The selection is the text "" (nothing tapped), "F" (the piece on F
//! tapped) or "F:T" (a pawn from F to the last rank at T, its piece to come).
#![no_std]
extern crate alloc;

use alloc::string::String;
use alloc::vec::Vec;
use chess_rules::{self as rules, Move, Position};
use core::fmt::Write;
use gpm_rt::{text, Out};

const LIGHT: &str = "#f0d9b5";
const DARK: &str = "#b58863";
const ON: &str = "#f6e27a";
const HINT: &str = "#b9d98a";
const INK: &str = "#222222";

fn glyph(cell: i64) -> &'static str {
    match cell {
        11 => "♙", 12 => "♘", 13 => "♗", 14 => "♖", 15 => "♕", 16 => "♔",
        21 => "♟", 22 => "♞", 23 => "♝", 24 => "♜", 25 => "♛", 26 => "♚",
        0 => "",
        _ => "?",
    }
}

enum Sel {
    None,
    Piece(i64),
    Promotion(i64, i64),
}

fn selection(s: &str) -> Sel {
    let mut parts = s.split(':').map(|x| x.parse::<i64>().ok());
    match (parts.next().flatten(), parts.next().flatten()) {
        (Some(f), Some(t)) => Sel::Promotion(f, t),
        (Some(f), None) => Sel::Piece(f),
        _ => Sel::None,
    }
}

/// The square from the last rank towards the middle: down from rank 8, up from rank 1.
fn inward(t: i64) -> i64 {
    if t > 55 { -8 } else if t < 8 { 8 } else { 0 }
}

/// The pieces offered a pawn promoted on T: square and kind.
fn offered(t: i64) -> [(i64, i64); 4] {
    let d = inward(t);
    [(t, 5), (t + d, 2), (t + 2 * d, 4), (t + 3 * d, 3)]
}

fn promotes(p: &Position, f: i64, t: i64) -> bool {
    let x = p.cells.get(f as usize).copied().unwrap_or(0);
    x % 10 == 1 && (t < 8 || t > 55)
}

fn legal(p: &Position, f: i64, t: i64, k: i64) -> bool {
    rules::legal(&Move { from: f, to: t, promotion: k }, p)
}

/// Who is to move, at which move; or, the game over on the board, how.
fn caption(p: &Position) -> String {
    let mut o = String::new();
    if rules::mate(p) {
        o.push_str(if p.side == 1 { "Checkmate: Black wins" } else { "Checkmate: White wins" });
    } else if rules::autodraw(p) {
        o.push_str("Drawn");
    } else if p.side == 1 || p.side == 2 {
        let _ = write!(o, "{} to move · move {}", if p.side == 1 { "White" } else { "Black" }, p.plies / 2 + 1);
    }
    o
}

struct Geometry {
    size: i64,
    top: i64,
}

fn geometry(w: i32, h: i32) -> Geometry {
    let (w, h) = (w as i64, h as i64);
    let top = if h >= w + 24 { 32 } else { 0 };
    Geometry { size: (w.min(h - top) / 8).max(1), top }
}

fn rect(o: &mut Out, x: i64, y: i64, s: i64, fill: &str) {
    o.push("{\"op\":\"rect\",\"x\":");
    o.int(x);
    o.push(",\"y\":");
    o.int(y);
    o.push(",\"w\":");
    o.int(s);
    o.push(",\"h\":");
    o.int(s);
    o.push(",\"fill\":\"");
    o.push(fill);
    o.push("\"}");
}

fn label(o: &mut Out, x: i64, y: i64, size: i64, t: &str) {
    label_in(o, x, y, size, INK, t)
}

/// The line above the board in the ink of the screen it is on: light on a dark screen (the UI style's
/// `COLOR IS NIGHT.`), dark otherwise.  The pieces keep their own ink, on the board's own squares.
fn caption_ink(settings: &str) -> &'static str {
    if settings.lines().any(|l| l.trim().trim_end_matches('.') == "COLOR IS NIGHT") {
        "#e8eaed"
    } else {
        INK
    }
}

fn label_in(o: &mut Out, x: i64, y: i64, size: i64, ink: &str, t: &str) {
    o.push("{\"op\":\"text\",\"x\":");
    o.int(x);
    o.push(",\"y\":");
    o.int(y);
    o.push(",\"size\":");
    o.int(size);
    o.push(",\"fill\":\"");
    o.push(ink);
    o.push("\",\"text\":\"");
    o.push(t);
    o.push("\"}");
}

#[no_mangle]
pub extern "C" fn ui_draw(vp: i32, vl: i32, sp: i32, sl: i32, cp: i32, cl: i32, w: i32, h: i32) -> i64 {
    let mut o = Out::new(32768);
    let g = geometry(w, h);
    let p = rules::position(text(vp, vl));
    let sel = selection(text(sp, sl));
    let (from, hints): (i64, Vec<i64>) = match (&p, &sel) {
        (Some(p), Sel::Piece(f)) => (*f, rules::targets(p, *f)),
        (_, Sel::Promotion(f, _)) => (*f, Vec::new()),
        _ => (-1, Vec::new()),
    };
    let offer: Option<[(i64, i64); 4]> = match &sel {
        Sel::Promotion(_, t) => Some(offered(*t)),
        _ => None,
    };
    o.push("[");
    let mut first = true;
    let mut sep = |o: &mut Out| {
        if !first {
            o.push(",");
        }
        first = false;
    };
    if g.top > 0 {
        if let Some(p) = &p {
            let c = caption(p);
            if !c.is_empty() {
                sep(&mut o);
                label_in(&mut o, g.size * 4, g.top / 2, 18, caption_ink(text(cp, cl)), &c);
            }
        }
    }
    for sq in 0..64i64 {
        let (file, rank) = (sq % 8, sq / 8);
        let (x, y) = (file * g.size, g.top + (7 - rank) * g.size);
        let side = p.as_ref().map(|p| p.side).unwrap_or(1);
        let chosen = offer.and_then(|of| of.iter().find(|(s, _)| *s == sq).map(|(_, k)| side * 10 + k));
        let fill = if chosen.is_some() || hints.contains(&sq) {
            HINT
        } else if sq == from {
            ON
        } else if (file + rank) % 2 == 0 {
            DARK
        } else {
            LIGHT
        };
        sep(&mut o);
        rect(&mut o, x, y, g.size, fill);
        let cell = chosen.unwrap_or_else(|| p.as_ref().and_then(|p| p.cells.get(sq as usize).copied()).unwrap_or(0));
        let gl = glyph(cell);
        if !gl.is_empty() {
            sep(&mut o);
            label(&mut o, x + g.size / 2, y + g.size / 2, g.size * 3 / 4, gl);
        }
    }
    o.push("]");
    o.give()
}

/// A tap: the piece of the side to move, then a square it may go to, then,
/// for a pawn to the last rank, the piece it becomes.  A tap that gives no
/// move starts again from itself.
#[no_mangle]
pub extern "C" fn ui_tap(vp: i32, vl: i32, sp: i32, sl: i32, _cp: i32, _cl: i32, w: i32, h: i32, x: i32, y: i32) -> i64 {
    let mut o = Out::new(64);
    let p = match rules::position(text(vp, vl)) {
        Some(p) => p,
        None => return o.give(),
    };
    let g = geometry(w, h);
    let (x, y) = (x as i64, y as i64 - g.top);
    if x < 0 || y < 0 || x >= 8 * g.size || y >= 8 * g.size {
        return o.give();
    }
    let sq = (7 - y / g.size) * 8 + x / g.size;
    let own = |s: i64| p.cells.get(s as usize).map(|&c| c != 0 && c / 10 == p.side).unwrap_or(false);
    let pick = |o: &mut Out, f: i64, t: i64, k: i64| {
        o.push("pick:");
        o.push(&rules::move_text(&Move { from: f, to: t, promotion: k }));
    };
    let again = |o: &mut Out| {
        o.push("sel:");
        if own(sq) {
            o.int(sq);
        }
    };
    match selection(text(sp, sl)) {
        Sel::Piece(f) if sq != f => {
            if promotes(&p, f, sq) && legal(&p, f, sq, 5) {
                o.push("sel:");
                o.int(f);
                o.push(":");
                o.int(sq);
            } else if !promotes(&p, f, sq) && legal(&p, f, sq, 0) {
                pick(&mut o, f, sq, 0);
            } else {
                again(&mut o);
            }
        }
        Sel::Promotion(f, t) => match offered(t).iter().find(|(s, _)| *s == sq) {
            Some((_, k)) if legal(&p, f, t, *k) => pick(&mut o, f, t, *k),
            _ => again(&mut o),
        },
        Sel::Piece(_) => o.push("sel:"),
        Sel::None => again(&mut o),
    }
    o.give()
}
