fn add(acc: u32, item: u32) -> u32 { acc + item }
range(0, 100).fold(0, add).return
