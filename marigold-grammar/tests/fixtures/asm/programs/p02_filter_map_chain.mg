fn is_even(x: i32) -> bool { x % 2 == 0 }
fn square(x: i32) -> i32 { x * x }
fn plus_one(x: i32) -> i32 { x + 1 }
range(0, 100).filter(is_even).map(square).map(plus_one).return
