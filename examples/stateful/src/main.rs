use marigold::m;
use marigold::marigold_impl::StreamExt;

async fn fold_u8() {
    let sum_of_ints = m!(
        fn add(acc: u8, item: u8) -> u8 {
            acc + item
        }

        range(0, 5)
            .fold(0, add)
            .return
    )
    .await
    .collect::<Vec<u8>>()
    .await;

    assert_eq!(sum_of_ints, vec![10]);

    println!("fold_u8 complete");
}

async fn fold_struct() {
    assert_eq!(
        m!(
            struct Meow {
                volume: u32
            }

            fn make_accumulator() -> Meow {
                Meow {volume: 10}
            }

            fn accumulate(meow: Meow, item: u32) -> Meow {
                Meow {
                    volume: meow.volume + item
                }
            }

            fn unwrap_meow(meow: Meow) -> u32 {
                meow.volume
            }

            range(0, 5)
                .fold(make_accumulator, accumulate)
                .map(unwrap_meow)
                .return
        )
        .await
        .collect::<Vec<u32>>()
        .await,
        vec![20]
    );

    println!("fold_struct complete")
}

async fn run_all() {
    fold_u8().await;
    fold_struct().await;
    println!("all ran");
}

#[cfg(all(feature = "tokio", not(feature = "async-std")))]
#[tokio::main]
async fn main() {
    run_all().await;
}

#[cfg(all(feature = "async-std", not(feature = "tokio")))]
#[async_std::main]
async fn main() {
    run_all().await;
}

// When both features are enabled, tokio takes precedence
#[cfg(all(feature = "tokio", feature = "async-std"))]
#[tokio::main]
async fn main() {
    run_all().await;
}

#[cfg(not(any(feature = "async-std", feature = "tokio")))]
#[tokio::main(flavor = "current_thread")]
async fn main() {
    run_all().await;
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The example only folds with addition, which gives the same result in
    /// any order. Appending digits shows that state is threaded through the
    /// items in stream order.
    #[tokio::test]
    async fn struct_fold_visits_items_in_stream_order() {
        let digits = m!(
            struct Digits {
                value: u32
            }

            fn start() -> Digits {
                Digits { value: 9 }
            }

            fn append(acc: Digits, item: u32) -> Digits {
                Digits { value: acc.value * 10 + item }
            }

            fn value(acc: Digits) -> u32 {
                acc.value
            }

            range(1, =5)
                .fold(start, append)
                .map(value)
                .return
        )
        .await
        .collect::<Vec<u32>>()
        .await;

        assert_eq!(digits, vec![912345]);
    }

    /// Folding an empty stream still emits one item: the initial state.
    #[tokio::test]
    async fn fold_of_empty_stream_emits_initial_value() {
        let sum = m!(
            fn add(acc: u8, item: u8) -> u8 {
                acc + item
            }

            range(0, 0)
                .fold(7, add)
                .return
        )
        .await
        .collect::<Vec<u8>>()
        .await;

        assert_eq!(sum, vec![7]);
    }

    #[cfg(all(feature = "async-std", not(feature = "tokio")))]
    #[async_std::test]
    async fn stateful() {
        run_all().await;
    }

    #[cfg(not(all(feature = "async-std", not(feature = "tokio"))))]
    #[tokio::test]
    async fn stateful() {
        run_all().await;
    }
}
