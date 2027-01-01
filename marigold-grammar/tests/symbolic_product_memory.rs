use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::Cell;

use marigold_grammar::complexity::{SizeBindings, Symbolic};
use num_bigint::BigUint;

struct Tracking;

thread_local! {
    static LIVE: Cell<isize> = const { Cell::new(0) };
    static PEAK: Cell<isize> = const { Cell::new(0) };
}

fn track(change: isize) {
    let _ = LIVE.try_with(|live| {
        live.set(live.get() + change);
        let _ = PEAK.try_with(|peak| peak.set(peak.get().max(live.get())));
    });
}

unsafe impl GlobalAlloc for Tracking {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        track(layout.size() as isize);
        System.alloc(layout)
    }
    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        track(-(layout.size() as isize));
        System.dealloc(ptr, layout)
    }
    unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
        track(new_size as isize - layout.size() as isize);
        System.realloc(ptr, layout, new_size)
    }
}

#[global_allocator]
static GLOBAL: Tracking = Tracking;

fn peak_bytes(f: impl FnOnce()) -> isize {
    let before = LIVE.with(Cell::get);
    PEAK.with(|peak| peak.set(before));
    f();
    PEAK.with(Cell::get) - before
}

fn large_parts(count: usize) -> Symbolic {
    vec!["2^524000"; count].join(" * ").parse().unwrap()
}

fn assert_peak_does_not_grow_with_the_parts(evaluate: fn(&Symbolic) -> Option<BigUint>) {
    let peak = |count: usize| {
        let product = large_parts(count);
        peak_bytes(|| assert_eq!(evaluate(&product), None))
    };
    let (few, many) = (peak(4), peak(64));
    assert!(
        many < 2 * few,
        "peak heap was {few} bytes for 4 parts and {many} bytes for 64"
    );
}

#[test]
fn evaluating_a_product_past_the_cap_does_not_hold_its_parts() {
    assert_peak_does_not_grow_with_the_parts(Symbolic::try_evaluate);
}

#[test]
fn bounding_a_product_past_the_cap_does_not_hold_its_parts() {
    assert_peak_does_not_grow_with_the_parts(|product| {
        product.upper_bound_with(&SizeBindings::new())
    });
}
