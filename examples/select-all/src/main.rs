use marigold::m;
use marigold::marigold_impl::StreamExt;
use std::collections::HashSet;

async fn pipeline() -> Vec<i32> {
    m!(
        select_all(
            range(0, 10),
            range(10, 20),
            range(20, 30),
            range(20, 30)
        ).return
    )
    .await
    .collect::<Vec<i32>>()
    .await
}

async fn run() {
    let ints_with_duplicates = pipeline().await;

    assert_eq!(ints_with_duplicates.len(), 40);

    assert_eq!(
        ints_with_duplicates.into_iter().collect::<HashSet<i32>>(),
        (0..30).collect::<HashSet<i32>>()
    );
    println!("run complete");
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

    /// `select_all` may interleave its inputs, but must keep each input's own
    /// order, and the range listed twice must yield each of its items twice.
    #[tokio::test]
    async fn keeps_multiplicity_and_per_source_order() {
        let items = pipeline().await;
        let from = |source: std::ops::Range<i32>| {
            items
                .iter()
                .copied()
                .filter(|i| source.contains(i))
                .collect::<Vec<_>>()
        };

        assert_eq!(from(0..10), (0..10).collect::<Vec<_>>());
        assert_eq!(from(10..20), (10..20).collect::<Vec<_>>());

        // Two interleaved copies of 20..30: not ordered as a whole, so count.
        let mut duplicated = from(20..30);
        duplicated.sort_unstable();
        assert_eq!(
            duplicated,
            (20..30).flat_map(|i| [i, i]).collect::<Vec<_>>()
        );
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
