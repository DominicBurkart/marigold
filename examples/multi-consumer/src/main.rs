use marigold::m;
use marigold::marigold_impl::StreamExt;
use std::collections::HashSet;

fn is_odd(i: i32) -> bool {
    i % 2 == 1
}

fn is_even(i: i32) -> bool {
    i % 2 == 0
}

async fn pipeline() -> Vec<i32> {
    m!(
        fn doubled_plus_ten(i: i32) -> i32 {
            (i * 2) + 10
        }

        digits = range(0, 10)

        digits
            .filter(is_even)
            .return

        odd_digits = digits
            .filter(is_odd)

        odd_digits
            .map(doubled_plus_ten)
            .return
    )
    .await
    .collect::<Vec<i32>>()
    .await
}

async fn run() {
    let small_even_number_set = pipeline().await.into_iter().collect::<HashSet<i32>>();

    assert_eq!(
        small_even_number_set,
        [0, 2, 4, 6, 8, 12, 16, 20, 24, 28]
            .into_iter()
            .collect::<HashSet<i32>>()
    );

    println!("result: {:?}", small_even_number_set);
}

#[cfg(all(feature = "tokio", not(feature = "async-std")))]
#[tokio::main]
async fn main() {
    run().await
}

#[cfg(all(feature = "async-std", not(feature = "tokio")))]
#[async_std::main]
async fn main() {
    run().await
}

// When both features are enabled, tokio takes precedence
#[cfg(all(feature = "tokio", feature = "async-std"))]
#[tokio::main]
async fn main() {
    run().await
}

#[cfg(not(any(feature = "async-std", feature = "tokio")))]
#[tokio::main(flavor = "current_thread")]
async fn main() {
    run().await
}

#[cfg(test)]
mod tests {
    use super::*;
    use proptest::prelude::*;

    proptest! {
        /// The two consumers split `digits` with these predicates. Only
        /// non-negative values are drawn, as `range` yields here: `is_odd` is
        /// false for negative odd numbers.
        #[test]
        fn predicates_partition_non_negative_integers(i in 0..=i32::MAX) {
            prop_assert_eq!(is_even(i), i.rem_euclid(2) == 0);
            prop_assert_ne!(is_even(i), is_odd(i));
        }
    }

    /// `run` compares a `HashSet`, which would hide an item delivered twice.
    #[tokio::test]
    async fn each_consumer_sees_every_item_exactly_once() {
        let mut items = pipeline().await;
        items.sort_unstable();
        assert_eq!(items, [0, 2, 4, 6, 8, 12, 16, 20, 24, 28]);
    }

    #[cfg(all(feature = "async-std", not(feature = "tokio")))]
    #[async_std::test]
    async fn multi_consumer() {
        run().await;
    }

    #[cfg(not(all(feature = "async-std", not(feature = "tokio"))))]
    #[tokio::test]
    async fn multi_consumer() {
        run().await;
    }
}
