fn square(x: u32) -> u32 { x * x }
evens = range(0, 50).filter(is_even)
evens.map(square).return
fn is_even(x: u32) -> bool { x % 2 == 0 }
