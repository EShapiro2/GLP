//! The package side of the GLP package ABI (packages/lib/src/profile.dart).
//!
//! Every call of a package runs in a fresh instance, so a bump allocator that
//! never frees is enough: the instance is thrown away after the call.
#![no_std]

use core::cell::UnsafeCell;

const HEAP_SIZE: usize = 4 << 20;

struct Heap {
    bytes: UnsafeCell<[u8; HEAP_SIZE]>,
    next: UnsafeCell<usize>,
}

// One thread: a WebAssembly instance has no other.
unsafe impl Sync for Heap {}

static HEAP: Heap = Heap { bytes: UnsafeCell::new([0; HEAP_SIZE]), next: UnsafeCell::new(0) };

/// `len` bytes of fresh memory, 8-aligned; traps when the heap is full.
pub fn alloc(len: usize) -> *mut u8 {
    unsafe {
        let next = &mut *HEAP.next.get();
        let start = (*next + 7) & !7;
        if start + len > HEAP_SIZE {
            core::arch::wasm32::unreachable();
        }
        *next = start + len;
        (HEAP.bytes.get() as *mut u8).add(start)
    }
}

/// The host places a text parameter here.
#[no_mangle]
pub extern "C" fn gpm_alloc(len: i32) -> i32 {
    alloc(len as usize) as i32
}

/// The text the host placed at `ptr`, `len` bytes; the host checks UTF-8.
pub fn text<'a>(ptr: i32, len: i32) -> &'a str {
    unsafe {
        let s = core::slice::from_raw_parts(ptr as *const u8, len as usize);
        core::str::from_utf8_unchecked(s)
    }
}

/// A text result, packed as the ABI has it: address times 2^32 plus length.
pub fn give(s: &str) -> i64 {
    let p = alloc(s.len());
    unsafe { core::ptr::copy_nonoverlapping(s.as_ptr(), p, s.len()) };
    ((p as u32 as i64) << 32) | (s.len() as i64)
}

/// A growable text in the package heap.
pub struct Out {
    buf: *mut u8,
    len: usize,
    cap: usize,
}

impl Out {
    pub fn new(cap: usize) -> Out {
        Out { buf: alloc(cap), len: 0, cap }
    }
    pub fn push(&mut self, s: &str) {
        if self.len + s.len() > self.cap {
            let cap = (self.cap * 2).max(self.len + s.len());
            let nb = alloc(cap);
            unsafe { core::ptr::copy_nonoverlapping(self.buf, nb, self.len) };
            self.buf = nb;
            self.cap = cap;
        }
        unsafe { core::ptr::copy_nonoverlapping(s.as_ptr(), self.buf.add(self.len), s.len()) };
        self.len += s.len();
    }
    pub fn int(&mut self, mut n: i64) {
        if n == 0 {
            self.push("0");
            return;
        }
        let mut d = [0u8; 20];
        let mut i = 20;
        let neg = n < 0;
        while n != 0 {
            i -= 1;
            d[i] = b'0' + (n % 10).unsigned_abs() as u8;
            n /= 10;
        }
        if neg {
            self.push("-");
        }
        self.push(unsafe { core::str::from_utf8_unchecked(&d[i..]) });
    }
    pub fn as_str(&self) -> &str {
        unsafe { core::str::from_utf8_unchecked(core::slice::from_raw_parts(self.buf, self.len)) }
    }
    pub fn give(&self) -> i64 {
        ((self.buf as u32 as i64) << 32) | (self.len as i64)
    }
}

/// With the feature `alloc`, the heap is also Rust's global allocator, so that
/// a package may use `alloc` (vectors, strings, a JSON parser); nothing is
/// freed, the instance being thrown away after the call.
#[cfg(feature = "alloc")]
mod global {
    use core::alloc::{GlobalAlloc, Layout};
    struct Bump;
    unsafe impl GlobalAlloc for Bump {
        unsafe fn alloc(&self, l: Layout) -> *mut u8 {
            let next = &mut *super::HEAP.next.get();
            let start = (*next + l.align() - 1) & !(l.align() - 1);
            if start + l.size() > super::HEAP_SIZE {
                return core::ptr::null_mut();
            }
            *next = start + l.size();
            (super::HEAP.bytes.get() as *mut u8).add(start)
        }
        unsafe fn dealloc(&self, _: *mut u8, _: Layout) {}
    }
    #[global_allocator]
    static A: Bump = Bump;
}

#[cfg(target_arch = "wasm32")]
#[panic_handler]
fn panic(_: &core::panic::PanicInfo) -> ! {
    core::arch::wasm32::unreachable()
}
