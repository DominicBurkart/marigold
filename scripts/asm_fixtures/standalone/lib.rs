#![no_std]
#![crate_type = "lib"]
include!("marigold_fns.rs");
#[no_mangle]
#[inline(never)]
pub extern "C" fn call(x: u32) -> usize { greet(x) }
