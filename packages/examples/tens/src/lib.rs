//! A UI package for an amount: ten coins, worth 10 to 100, those up to the
//! amount lit; a tap on a coin picks its worth.  A UI style names it:
//! `Sum IS PICKED ON tens.`  Any other amount is typed in the box the screen
//! keeps beside it.
#![no_std]

use gpm_rt::{text, Out};

const ON: &str = "#f6e27a";
const OFF: &str = "#e6e6e6";
const INK: &str = "#222222";

fn amount(p: i32, l: i32) -> i64 {
    text(p, l).trim().parse::<i64>().unwrap_or(0)
}

fn coin(w: i32) -> i64 {
    (w as i64 / 10).max(1)
}

#[no_mangle]
pub extern "C" fn ui_draw(vp: i32, vl: i32, _sp: i32, _sl: i32, _cp: i32, _cl: i32, w: i32, _h: i32) -> i64 {
    let n = amount(vp, vl);
    let s = coin(w);
    let mut o = Out::new(4096);
    o.push("[");
    for i in 1..=10i64 {
        if i > 1 {
            o.push(",");
        }
        let (cx, r) = ((i - 1) * s + s / 2, (s / 2 - 2).max(1));
        o.push("{\"op\":\"circle\",\"x\":");
        o.int(cx);
        o.push(",\"y\":");
        o.int(s / 2);
        o.push(",\"r\":");
        o.int(r);
        o.push(",\"fill\":\"");
        o.push(if 10 * i <= n { ON } else { OFF });
        o.push("\"},{\"op\":\"text\",\"x\":");
        o.int(cx);
        o.push(",\"y\":");
        o.int(s / 2);
        o.push(",\"size\":");
        o.int((s / 3).max(8));
        o.push(",\"fill\":\"");
        o.push(INK);
        o.push("\",\"text\":\"");
        o.int(10 * i);
        o.push("\"}");
    }
    o.push("]");
    o.give()
}

#[no_mangle]
pub extern "C" fn ui_tap(_vp: i32, _vl: i32, _sp: i32, _sl: i32, _cp: i32, _cl: i32, w: i32, _h: i32, x: i32, y: i32) -> i64 {
    let s = coin(w);
    let mut o = Out::new(16);
    let i = x as i64 / s;
    if x >= 0 && y >= 0 && (y as i64) < s && i < 10 {
        o.push("pick:");
        o.int(10 * (i + 1));
    }
    o.give()
}
