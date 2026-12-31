#![no_std]
use core::arch::asm;
#[no_mangle]
pub unsafe fn f(p: *mut u32) { asm!("lock; inc dword ptr [{0}]", in(reg) p); }
#[no_mangle]
pub unsafe fn g(p: *mut u32) { asm!("lock", "inc dword ptr [{0}]", in(reg) p); }
#[no_mangle]
pub unsafe fn h(p: *mut u8) { asm!("rep stosb", in("rcx") 5u64, in("rdi") p, in("al") 0u8); }
#[no_mangle]
pub unsafe fn k(p: *mut u32) { asm!("lock inc dword ptr [{0}]", in(reg) p); }
#[no_mangle]
pub unsafe fn m(p: *mut u32) { asm!("xacquire lock inc dword ptr [{0}]", in(reg) p); }
