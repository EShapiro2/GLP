//! A logic package of one function, `sinsq(x) = sin(x * x)`, on reals.
//!
//! A logic package imports nothing: `sin` comes from `libm`, compiled into the
//! package, so that every agent computes it with the same instructions.
#![no_std]

#[panic_handler]
fn panic(_: &core::panic::PanicInfo) -> ! {
    core::arch::wasm32::unreachable()
}

#[no_mangle]
pub extern "C" fn sinsq(x: f64) -> f64 {
    libm::sin(x * x)
}
