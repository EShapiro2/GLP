//! A UI package for tic-tac-toe: it draws a board of the logic package
//! tictactoe and picks a cell with one tap.  It decides nothing: whether the
//! cell may be marked is the contract's to say, by the logic package.
#![no_std]

use gpm_rt::{text, Out};

const GRID: &str = "#3b3b3b";
const PAPER: &str = "#fafafa";
const NIGHT_GRID: &str = "#c8c8c8";
const NIGHT_PAPER: &str = "#1e1e1e";
const GHOST: &str = "#e9b3b3";
const X: &str = "#d94f4f";
const O: &str = "#3f7fd9";

fn op(o: &mut Out, first: &mut bool) {
    if !*first {
        o.push(",");
    }
    *first = false;
}

fn num(o: &mut Out, k: &str, v: i64) {
    o.push(",\"");
    o.push(k);
    o.push("\":");
    o.int(v);
}

fn rect(o: &mut Out, f: &mut bool, x: i64, y: i64, w: i64, h: i64, fill: &str) {
    op(o, f);
    o.push("{\"op\":\"rect\"");
    num(o, "x", x);
    num(o, "y", y);
    num(o, "w", w);
    num(o, "h", h);
    o.push(",\"fill\":\"");
    o.push(fill);
    o.push("\"}");
}

fn line(o: &mut Out, f: &mut bool, x1: i64, y1: i64, x2: i64, y2: i64, stroke: &str, w: i64) {
    op(o, f);
    o.push("{\"op\":\"line\"");
    num(o, "x1", x1);
    num(o, "y1", y1);
    num(o, "x2", x2);
    num(o, "y2", y2);
    o.push(",\"stroke\":\"");
    o.push(stroke);
    o.push("\"");
    num(o, "width", w);
    o.push("}");
}

fn circle(o: &mut Out, f: &mut bool, x: i64, y: i64, r: i64, fill: &str) {
    op(o, f);
    o.push("{\"op\":\"circle\"");
    num(o, "x", x);
    num(o, "y", y);
    num(o, "r", r);
    o.push(",\"fill\":\"");
    o.push(fill);
    o.push("\"}");
}

/// The board: a grid, red crosses for X, blue rings for O, and the cell the
/// person has chosen, the selection, marked faintly; in the night colors where
/// the settings, the app's UI style, say COLOR IS NIGHT.
#[no_mangle]
pub extern "C" fn ui_draw(vp: i32, vl: i32, sp: i32, sl: i32, cp: i32, cl: i32, w: i32, h: i32) -> i64 {
    let b = text(vp, vl).as_bytes();
    let night = text(cp, cl).lines().any(|l| l.trim() == "COLOR IS NIGHT.");
    let (paper, grid) = if night { (NIGHT_PAPER, NIGHT_GRID) } else { (PAPER, GRID) };
    let chosen: i64 = text(sp, sl).parse().unwrap_or(-1);
    let size = (w.min(h) as i64 / 3).max(1);
    let mut o = Out::new(4096);
    let mut f = true;
    o.push("[");
    rect(&mut o, &mut f, 0, 0, size * 3, size * 3, paper);
    let t = (size / 25).max(1);
    for i in 1..3 {
        line(&mut o, &mut f, i * size, t, i * size, size * 3 - t, grid, t);
        line(&mut o, &mut f, t, i * size, size * 3 - t, i * size, grid, t);
    }
    if b.len() == 9 {
        for c in 0..9usize {
            let (x, y) = ((c % 3) as i64 * size, (c / 3) as i64 * size);
            let m = size / 4;
            match b[c] {
                b'x' => {
                    line(&mut o, &mut f, x + m, y + m, x + size - m, y + size - m, X, t * 3);
                    line(&mut o, &mut f, x + size - m, y + m, x + m, y + size - m, X, t * 3);
                }
                b'o' => {
                    circle(&mut o, &mut f, x + size / 2, y + size / 2, size / 2 - m, O);
                    circle(&mut o, &mut f, x + size / 2, y + size / 2, size / 2 - m - t * 3, paper);
                }
                _ if c as i64 == chosen => {
                    line(&mut o, &mut f, x + m, y + m, x + size - m, y + size - m, GHOST, t * 3);
                    line(&mut o, &mut f, x + size - m, y + m, x + m, y + size - m, GHOST, t * 3);
                }
                _ => {}
            }
        }
    }
    o.push("]");
    o.give()
}

/// A tap on an empty cell picks it; a tap elsewhere does nothing.
#[no_mangle]
pub extern "C" fn ui_tap(vp: i32, vl: i32, _sp: i32, _sl: i32, _cp: i32, _cl: i32, w: i32, h: i32, x: i32, y: i32) -> i64 {
    let b = text(vp, vl).as_bytes();
    let size = (w.min(h) / 3).max(1);
    let mut o = Out::new(16);
    if x < 0 || y < 0 || x >= size * 3 || y >= size * 3 || b.len() != 9 {
        return o.give();
    }
    let c = (y / size) * 3 + x / size;
    if b[c as usize] == b'.' {
        o.push("pick:");
        o.int(c as i64);
    }
    o.give()
}
