program!("knapsack" => u32);

#[cfg(test)]
mod tests {
    use super::*;
    use crate::block_on;

    const ITEMS: &[(usize, u32)] = &include!("../data/knapsack/items.rs");
    const CAPACITY: usize = include!("../data/knapsack/capacity.rs");

    fn best_subset(items: &[(usize, u32)], capacity: usize) -> u32 {
        (0u32..1 << items.len())
            .filter_map(|mask| {
                let chosen = items.iter().enumerate().filter(|(i, _)| mask >> i & 1 == 1);
                let (weight, value) =
                    chosen.fold((0, 0), |(w, v), (_, item)| (w + item.0, v + item.1));
                (weight <= capacity).then_some(value)
            })
            .max()
            .unwrap()
    }

    #[test]
    fn matches_the_best_of_every_subset() {
        assert_eq!(block_on(run()), vec![best_subset(ITEMS, CAPACITY)]);
    }

    #[test]
    fn instance_depends_on_the_first_item_the_last_item_and_the_whole_capacity() {
        let best = best_subset(ITEMS, CAPACITY);
        assert!(best > best_subset(&ITEMS[1..], CAPACITY));
        assert!(best > best_subset(&ITEMS[..ITEMS.len() - 1], CAPACITY));
        assert!(best > best_subset(ITEMS, CAPACITY - 1));
    }
}
