fn parse_small(x: u32) -> Option<u32> { if x < 50 { Some(x * 2) } else { None } }
range(0, 100).filter_map(parse_small).return
