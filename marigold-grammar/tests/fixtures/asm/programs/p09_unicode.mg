fn greet(x: u32) -> usize { let s = "héllo→日本🙂"; s.chars().count() + s.len() + x as usize }
range(0, 5).map(greet).return
