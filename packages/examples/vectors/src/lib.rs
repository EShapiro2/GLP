//! A logic package with one kind, `Vector`, whose values are text: integers
//! separated by commas ("3,4"), and three functions on it.  Integers only in
//! the kind, so that its values print the same everywhere; reals only where
//! a function's result is a measure (the norm).
#![no_std]

use gpm_rt::{text, Out};

fn parse(s: &str, out: &mut [i64; 64]) -> usize {
    let mut n = 0;
    if s.is_empty() {
        return 0;
    }
    for part in s.split(',') {
        if n == 64 {
            core::arch::wasm32::unreachable();
        }
        out[n] = match part.parse::<i64>() {
            Ok(v) => v,
            Err(_) => core::arch::wasm32::unreachable(),
        };
        n += 1;
    }
    n
}

fn print(v: &[i64]) -> i64 {
    let mut o = Out::new(64);
    for (i, x) in v.iter().enumerate() {
        if i > 0 {
            o.push(",");
        }
        o.int(*x);
    }
    o.give()
}

/// The Euclidean norm of a vector.
#[no_mangle]
pub extern "C" fn norm(p: i32, l: i32) -> f64 {
    let mut a = [0i64; 64];
    let n = parse(text(p, l), &mut a);
    let mut s = 0f64;
    for x in &a[..n] {
        s += (*x as f64) * (*x as f64);
    }
    libm::sqrt(s)
}

/// The dot product of two vectors of one length.
#[no_mangle]
pub extern "C" fn dot(p: i32, l: i32, q: i32, m: i32) -> i64 {
    let (mut a, mut b) = ([0i64; 64], [0i64; 64]);
    let n = parse(text(p, l), &mut a);
    if parse(text(q, m), &mut b) != n {
        core::arch::wasm32::unreachable();
    }
    let mut s = 0i64;
    for i in 0..n {
        s = s.wrapping_add(a[i].wrapping_mul(b[i]));
    }
    s
}

/// A vector times an integer.
#[no_mangle]
pub extern "C" fn scale(p: i32, l: i32, k: i64) -> i64 {
    let mut a = [0i64; 64];
    let n = parse(text(p, l), &mut a);
    for x in &mut a[..n] {
        *x = x.wrapping_mul(k);
    }
    print(&a[..n])
}

/// The sum of two vectors of one length.
#[no_mangle]
pub extern "C" fn add(p: i32, l: i32, q: i32, m: i32) -> i64 {
    let (mut a, mut b) = ([0i64; 64], [0i64; 64]);
    let n = parse(text(p, l), &mut a);
    if parse(text(q, m), &mut b) != n {
        core::arch::wasm32::unreachable();
    }
    for i in 0..n {
        a[i] = a[i].wrapping_add(b[i]);
    }
    print(&a[..n])
}
