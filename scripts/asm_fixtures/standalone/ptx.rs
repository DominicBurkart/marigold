#![no_std]
#![feature(abi_ptx)]
#[no_mangle]
pub extern "C" fn count(v: *const u32, n: usize) -> u32 {
    let mut s = 0u32;
    let mut i = 0;
    while i < n { let x = unsafe { *v.add(i) }; if x % 3 == 0 { s = s.wrapping_add(x); } i += 1; }
    s
}
#[panic_handler] fn p(_: &core::panic::PanicInfo) -> ! { loop {} }
