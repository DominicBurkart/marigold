fn compare(a: &u32, b: &u32) -> std::cmp::Ordering { b.cmp(a) }
range(0, 1000).keep_first_n(5, compare).return
