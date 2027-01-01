use async_trait::async_trait;
use futures::stream::Stream;
use futures::stream::StreamExt;
use itertools::Permutations;
use tracing::instrument;

#[async_trait]
pub trait Permutable<T: Clone> {
    async fn permutations(
        self,
        k: usize,
    ) -> futures::stream::Iter<Permutations<std::vec::IntoIter<T>>>;

    async fn permutations_with_replacement(
        self,
        k: usize,
    ) -> futures::stream::Iter<CartesianPower<T>>;
}

/// This is a glue trait to allow streams to use Permutable in itertools.
/// The current implementation eagerly consumes the parent stream.
#[async_trait]
impl<T, SInput> Permutable<T> for SInput
where
    SInput: Stream<Item = T> + Send,
    T: Clone + Send + std::fmt::Debug,
{
    #[instrument(skip(self))]
    async fn permutations(
        self,
        k: usize,
    ) -> futures::stream::Iter<Permutations<std::vec::IntoIter<T>>> {
        use itertools::Itertools;

        let permutations_iterable = self.collect::<Vec<_>>().await.into_iter().permutations(k);
        futures::stream::iter(permutations_iterable)
    }

    #[instrument(skip(self))]
    async fn permutations_with_replacement(
        self,
        k: usize,
    ) -> futures::stream::Iter<CartesianPower<T>> {
        let items = self.collect::<Vec<_>>().await;
        futures::stream::iter(CartesianPower::new(items, k))
    }
}

#[derive(Clone, Debug)]
pub struct CartesianPower<T> {
    items: Vec<T>,
    indices: Vec<usize>,
    current: Vec<T>,
    done: bool,
}

impl<T: Clone> CartesianPower<T> {
    fn new(items: Vec<T>, k: usize) -> Self {
        let done = k > 0 && items.is_empty();
        let current = match items.first() {
            Some(first) => vec![first.clone(); k],
            None => Vec::new(),
        };
        let indices = vec![0; current.len()];
        Self {
            items,
            indices,
            current,
            done,
        }
    }
}

impl<T: Clone> Iterator for CartesianPower<T> {
    type Item = Vec<T>;

    fn next(&mut self) -> Option<Vec<T>> {
        if self.done {
            return None;
        }
        let output = self.current.clone();
        for (index, slot) in self.indices.iter_mut().zip(&mut self.current).rev() {
            *index += 1;
            if let Some(item) = self.items.get(*index) {
                slot.clone_from(item);
                return Some(output);
            }
            *index = 0;
            slot.clone_from(&self.items[0]);
        }
        self.done = true;
        Some(output)
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        if self.done {
            return (0, Some(0));
        }
        let n = self.items.len();
        self.indices
            .iter()
            .try_fold(0usize, |rest, &index| {
                rest.checked_mul(n)?.checked_add(n - 1 - index)
            })
            .and_then(|rest| rest.checked_add(1))
            .map_or((usize::MAX, None), |len| (len, Some(len)))
    }
}

impl<T: Clone> std::iter::FusedIterator for CartesianPower<T> {}

#[cfg(test)]
mod tests {
    use super::Permutable;
    use futures::stream::Stream;
    use futures::stream::StreamExt;

    #[tokio::test]
    async fn permutations_basic() {
        assert_eq!(
            futures::stream::iter(vec![1, 2, 3])
                .permutations(2)
                .await
                .collect::<Vec<_>>()
                .await,
            vec![
                vec![1, 2],
                vec![1, 3],
                vec![2, 1],
                vec![2, 3],
                vec![3, 1],
                vec![3, 2]
            ]
        );
    }

    #[tokio::test]
    async fn permutations_with_replacement_basic() {
        assert_eq!(
            futures::stream::iter(vec![0, 1, 2])
                .permutations_with_replacement(2)
                .await
                .collect::<Vec<_>>()
                .await,
            vec![
                vec![0, 0],
                vec![0, 1],
                vec![0, 2],
                vec![1, 0],
                vec![1, 1],
                vec![1, 2],
                vec![2, 0],
                vec![2, 1],
                vec![2, 2],
            ]
        );
    }

    #[tokio::test]
    async fn permutations_k_zero() {
        // k=0 yields exactly one permutation: the empty sequence
        let result: Vec<Vec<i32>> = futures::stream::iter(vec![1, 2, 3])
            .permutations(0)
            .await
            .collect::<Vec<_>>()
            .await;
        assert_eq!(result, vec![Vec::<i32>::new()]);
    }

    #[tokio::test]
    async fn permutations_k_exceeds_length() {
        // k > len yields nothing
        let result: Vec<Vec<i32>> = futures::stream::iter(vec![1, 2])
            .permutations(5)
            .await
            .collect::<Vec<_>>()
            .await;
        assert!(result.is_empty());
    }

    #[tokio::test]
    async fn permutations_empty_stream() {
        let result: Vec<Vec<i32>> = futures::stream::iter(Vec::<i32>::new())
            .permutations(2)
            .await
            .collect::<Vec<_>>()
            .await;
        assert!(result.is_empty());
    }

    #[tokio::test]
    async fn permutations_count() {
        // P(4,2) = 4!/(4-2)! = 12
        let result: Vec<Vec<i32>> = futures::stream::iter(vec![1, 2, 3, 4])
            .permutations(2)
            .await
            .collect::<Vec<_>>()
            .await;
        assert_eq!(result.len(), 12);
    }

    #[tokio::test]
    async fn permutations_count_and_distinctness_over_small_inputs() {
        for n in 0usize..=5 {
            for k in 0usize..=6 {
                let result: Vec<Vec<usize>> = futures::stream::iter(0..n)
                    .permutations(k)
                    .await
                    .collect::<Vec<_>>()
                    .await;
                let expected = if k > n {
                    0
                } else {
                    (n - k + 1..=n).product::<usize>()
                };
                assert_eq!(result.len(), expected, "n={n} k={k}");
                let distinct: std::collections::HashSet<_> = result.iter().cloned().collect();
                assert_eq!(distinct.len(), result.len(), "n={n} k={k}");
                assert!(result.iter().all(|p| p.len() == k));
            }
        }
    }

    #[tokio::test]
    async fn permutations_of_repeated_items_are_not_distinct() {
        let result: Vec<Vec<i32>> = futures::stream::iter(vec![1, 1])
            .permutations(2)
            .await
            .collect::<Vec<_>>()
            .await;
        assert_eq!(result, vec![vec![1, 1], vec![1, 1]]);
    }

    #[tokio::test]
    async fn permutations_with_replacement_empty_stream() {
        let result: Vec<Vec<i32>> = futures::stream::iter(Vec::<i32>::new())
            .permutations_with_replacement(2)
            .await
            .collect::<Vec<_>>()
            .await;
        assert!(result.is_empty());
    }

    fn power<T: Clone + Send + std::fmt::Debug + 'static>(
        items: Vec<T>,
        k: usize,
    ) -> impl futures::stream::Stream<Item = Vec<T>> + Unpin {
        futures::executor::block_on(futures::stream::iter(items).permutations_with_replacement(k))
    }

    fn reference<T: Clone>(items: &[T], k: usize) -> Vec<Vec<T>> {
        let n = items.len();
        (0..n.pow(k as u32))
            .map(|mut rank| {
                let mut digits = vec![0; k];
                for digit in digits.iter_mut().rev() {
                    *digit = rank % n;
                    rank /= n;
                }
                digits.into_iter().map(|d| items[d].clone()).collect()
            })
            .collect()
    }

    proptest::proptest! {
        #[test]
        fn permutations_with_replacement_matches_reference(
            items in proptest::collection::vec(0u8..4, 0..6),
            k in 0usize..6,
        ) {
            let expected = reference(&items, k);
            let mut stream = power(items, k);
            for (emitted, item) in expected.iter().enumerate() {
                let remaining = expected.len() - emitted;
                proptest::prop_assert_eq!(stream.size_hint(), (remaining, Some(remaining)));
                let next = futures::executor::block_on(stream.next());
                proptest::prop_assert_eq!(next.as_ref(), Some(item));
            }
            for _ in 0..3 {
                proptest::prop_assert_eq!(stream.size_hint(), (0, Some(0)));
                proptest::prop_assert_eq!(futures::executor::block_on(stream.next()), None);
            }
        }
    }

    #[test]
    fn permutations_with_replacement_of_owned_items() {
        let items = vec!["a".to_string(), "b".to_string()];
        let result = futures::executor::block_on(power(items.clone(), 3).collect::<Vec<_>>());
        assert_eq!(result, reference(&items, 3));
    }

    #[test]
    fn permutations_with_replacement_size_hint_overflow() {
        let stream = power(vec![0u8, 1], usize::BITS as usize);
        assert_eq!(stream.size_hint(), (usize::MAX, None));
    }
}
