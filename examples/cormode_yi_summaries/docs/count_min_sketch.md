# count_min_sketch

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround. The stream builds the sketch; the frequency query
  runs in the test. A second stream checked against a one-row relation,
  [#499][i499] E4, removes it if a stream that ends in `fold` may serve as
  the relation.
- Source: Cormode and Muthukrishnan (2005),
  <https://doi.org/10.1016/j.jalgor.2003.12.001>, section 3 for the
  structure and update, section 4.1 and Theorem 1 for the point query;
  section 3.4 of Cormode and Yi (2020). The implementer read the authors'
  copy of the paper and not the book.
- Computes: a sketch of 4 rows of 64 counters over the keys of
  `programs/count_min_sketch/events.csv`. `frequency` estimates a key's
  count from it: never below the true count, and above it by more than
  epsilon n with probability at most delta (epsilon = e/64, delta =
  e^-4). That probability is over the
  choice of hash pairs. The program fixes one choice; the tests draw 128
  others.
- Output: one `[[u32; 64]; 4]`.
- Canonical: n items in, one sketch out, time O(n d), space d w counters;
  here d = 4 and w = 64.
- Analyzer, with the input bound to `n`: `$n` items in, 1 out, time `O(n)`,
  exact `O(2n)`. The four row updates inside `add` are not counted
  ([#416][i416]). Space is reported as `O(1)`, exact `O(2)`: the 256
  counters do not appear ([#501][i501]).

## Program

```text
read_file("events.csv", csv, struct=Event)
    .ok_or_panic()
    .fold(empty, add)
    .return
```

`add` adds one to one counter in each row; row j's counter for a key is
chosen by that row's hash. `frequency` returns the least of a key's four
counters. Each counter holds the key's count plus the counts of the keys
that share it, so no counter is below the true count.

The paper sets the width w to e / epsilon, rounded up, and the depth d to
ln(1 / delta), rounded up. Read backwards, w = 64 and d = 4 give epsilon =
e / 64, about 4.2 percent, and delta = e^-4, about 1.8 percent.

The paper asks for hash functions drawn from a pairwise-independent family
and does not fix one. The program uses the multiply-add family
((a x + b) mod p) mod w with the prime p = 2^31 - 1 and one pair (a, b)
per row, held in `rows`. The four pairs are drawn by `seeded_pairs` in
the test file from a SplitMix64 generator with seed 2005: for each row, a
is 1 plus the next output modulo p - 1, and b is the next output modulo
p. A test asserts that the literals in `rows` are those eight numbers.
The family's guarantee holds for keys below p, and two keys that differ
by p would share every counter, so `cell` panics on a key at or above p.

`add_with` and `frequency_with` take the pairs as an argument so that the
tests can run the same sketch under other draws. No stage calls them; the
stream calls `add`, which passes `rows()`.

## Where the rules come from

The array, the update, the point query, the relations between w, d,
epsilon and delta, and the guarantee are from sections 3 and 4.1 and
Theorem 1 of the paper, which the implementer read in the authors' copy.
The hash family is the implementer's choice.

## The workaround

As for `bloom_filter`: the query needs the sketch and a key, and a
function in a stream sees one item. The program ends at the sketch, and
`frequency` is a function of the program that only the test calls. The
bench times updates only.

With [#499][i499] E4, `keys.fold_each(sketch, start, read)` would answer
one query per key of a second file, if a named stream that ends in `fold`
may serve as the relation.

## Differences

- w, d and the hash pairs are literals. They are parameters of the
  sketch, not the instance.
- The four row updates are a loop in `add`. With `flatten`
  ([#502][i502] S5) each event could become four (row, cell) items and the
  analyzer would count 4n.
- The paper's updates carry a quantity; here every event adds one.
- A counter is a `u32` and is not checked: after 2^32 events it would
  overflow.
- The range and inner-product queries of the paper are not implemented.

## Instance

`events.csv` has one column, `key`, and 10,000 rows, written by
`generated_keys` in `tests/count_min_sketch.rs`: `skewed_keys` in
`tests/common/mod.rs` with seed 2005. It has 1,183 distinct keys. Epsilon
n is 425; the largest overestimate of any key is 151, so no key is beyond
the bound.

## Tests

`tests/count_min_sketch.rs`, built with the `io` feature.

- The oracle is the exact count of every key, in a hash map.
  `no_key_of_the_instance_is_underestimated` checks the first guarantee.
  `share_of_keys_overestimated_by_more_than_epsilon_n_is_at_most_delta`
  is a sanity check on this file and not the theorem: with the hashes
  fixed, the theorem bounds only the expected share of keys beyond
  epsilon n. Here no key is beyond it, so the test would pass for any
  delta.
- `share_of_overestimates_beyond_epsilon_n_over_128_draws_of_the_hashes_is_at_most_delta`
  is the theorem's statement: it builds the sketch of the file under 128
  draws of the four pairs and counts, over every key and draw, the
  estimates beyond epsilon n. 1 of 151,424 is, against the 1.8 percent
  allowed. The theorem's bound comes from Markov's inequality and is far
  from tight, so this test would also pass for a much worse sketch.
- `mean_excess_of_one_row_over_128_draws_is_within_a_twentieth_of_the_rest_of_the_stream_over_w`
  measures the quantity the proof starts from. In one row, a key's
  counter exceeds its count by the counts of the keys that share its
  cell, and under a pairwise-independent family the mean of that excess
  is about (n - count) / w. Over the 128 draws and every key the
  measured mean is 0.98 of that figure; the test requires it within
  5 percent.
- `frequency_is_the_least_cell_whichever_row_holds_it` gives `frequency`
  four sketches built by hand, each with a different row holding the
  least cell.
- The counters are checked by a second route: the test adds each key's
  exact count to the cells its own copy of the hash pairs and prime
  selects, in 128-bit arithmetic, and compares all 256 cells.
  `sketch_of_the_instance_holds_the_cell_sums_of_the_exact_counts` and
  `holds_the_cell_sums_and_never_underestimates_on_random_files` use it.
  It pins the constants; it shares the definition of a cell with the
  program.
- `sketch_of_two_files_joined_is_the_cell_wise_sum` checks that the sketch
  is linear, on random files.
- `a_key_never_added_is_estimated_by_its_least_cell` is worked by hand and
  also runs a header-only file.
- `the_largest_key_below_the_prime_is_counted` and
  `a_key_at_or_above_the_prime_panics_and_does_not_alias_a_smaller_key`
  cover the key range.
- `hash_parameters_are_below_the_prime_and_multipliers_are_not_zero`
  checks the pairs of 1,000 draws.
  `hash_pairs_of_the_program_are_the_ones_drawn_from_the_committed_seed`
  ties the program's literals to the draw from seed 2005.
- `stream_builds_the_sketch_and_the_test_queries_it_workaround_issue_499_e4`
  pins the stage counts: the stream ends at the fold.
- `four_row_updates_per_event_are_counted_as_one_step_gap_issue_416` and
  `space_for_four_rows_of_64_cells_is_reported_as_constant_gap_issue_501`
  pin the exact time and the space.

## Bench

`count_min_sketch` in `cormode_yi_summaries_bench` pushes 10,000 events per run.
Local Criterion median on 2026-12-25: 1.90 ms per run, 190 ns per event (`cargo
bench -p cormode_yi_summaries --bench cormode_yi_summaries_bench --features
tokio,io`, AMD Ryzen AI 7 350, load average between 5 and 10 from other jobs, so
read it as an upper bound).

## Mutants

These mutants were chosen by hand; they are not a mutation-coverage figure. Each
was applied to the program, run with `cargo test -p cormode_yi_summaries
--all-features --test count_min_sketch --no-fail-fast` and reverted. The whole
list was last run on 2026-12-25. The current tests kill all of them.

- `% 2147483647 % 64` changed to `% 2147483646 % 64`: killed by
  `holds_the_cell_sums_and_never_underestimates_on_random_files`,
  `mean_excess_of_one_row_over_128_draws_is_within_a_twentieth_of_the_rest_of_the_stream_over_w`,
  `sketch_of_the_instance_holds_the_cell_sums_of_the_exact_counts`.
- `% 2147483647 % 64` changed to `% 2147483647 % 32`: killed by
  `holds_the_cell_sums_and_never_underestimates_on_random_files`,
  `mean_excess_of_one_row_over_128_draws_is_within_a_twentieth_of_the_rest_of_the_stream_over_w`,
  `sketch_of_the_instance_holds_the_cell_sums_of_the_exact_counts`.
- `+= 1;` changed to `+= 2;`: killed by
  `a_key_never_added_is_estimated_by_its_least_cell`,
  `holds_the_cell_sums_and_never_underestimates_on_random_files`,
  `mean_excess_of_one_row_over_128_draws_is_within_a_twentieth_of_the_rest_of_the_stream_over_w`,
  `sketch_of_the_instance_holds_the_cell_sums_of_the_exact_counts`,
  `the_largest_key_below_the_prime_is_counted`.
- `.min().unwrap_or(0)` changed to `.max().unwrap_or(0)`: killed by
  `frequency_is_the_least_cell_whichever_row_holds_it`,
  `share_of_keys_overestimated_by_more_than_epsilon_n_is_at_most_delta`,
  `share_of_overestimates_beyond_epsilon_n_over_128_draws_of_the_hashes_is_at_most_delta`.
- `key < 2147483647,` changed to `key <= 2147483647,`: killed by
  `a_key_at_or_above_the_prime_panics_and_does_not_alias_a_smaller_key`.
- `2024644923` changed to `2024644924`: killed by
  `hash_pairs_of_the_program_are_the_ones_drawn_from_the_committed_seed`,
  `holds_the_cell_sums_and_never_underestimates_on_random_files`,
  `sketch_of_the_instance_holds_the_cell_sums_of_the_exact_counts`.
- `offset: 2064632288` changed to `offset: 2064632289`: killed by
  `hash_pairs_of_the_program_are_the_ones_drawn_from_the_committed_seed`,
  `holds_the_cell_sums_and_never_underestimates_on_random_files`,
  `sketch_of_the_instance_holds_the_cell_sums_of_the_exact_counts`.
- `multiplier: 449837311` changed to `multiplier: 449837312`: killed by
  `hash_pairs_of_the_program_are_the_ones_drawn_from_the_committed_seed`,
  `holds_the_cell_sums_and_never_underestimates_on_random_files`,
  `sketch_of_the_instance_holds_the_cell_sums_of_the_exact_counts`.
- `[[0; 64]; 4]` changed to `[[1; 64]; 4]`: killed by
  `a_key_never_added_is_estimated_by_its_least_cell`,
  `holds_the_cell_sums_and_never_underestimates_on_random_files`,
  `sketch_of_the_instance_holds_the_cell_sums_of_the_exact_counts`,
  `sketch_of_two_files_joined_is_the_cell_wise_sum`,
  `the_largest_key_below_the_prime_is_counted`.
- `% 2147483647 % 64` changed to `% 64`: killed by
  `holds_the_cell_sums_and_never_underestimates_on_random_files`,
  `mean_excess_of_one_row_over_128_draws_is_within_a_twentieth_of_the_rest_of_the_stream_over_w`,
  `share_of_keys_overestimated_by_more_than_epsilon_n_is_at_most_delta`,
  `share_of_overestimates_beyond_epsilon_n_over_128_draws_of_the_hashes_is_at_most_delta`,
  `sketch_of_the_instance_holds_the_cell_sums_of_the_exact_counts`.
- `add_with(rows(), sketch, event)` changed to `add_with([rows()[0]; 4],
  sketch, event)`: killed by
  `a_key_never_added_is_estimated_by_its_least_cell`,
  `holds_the_cell_sums_and_never_underestimates_on_random_files`,
  `no_key_of_the_instance_is_underestimated`,
  `share_of_keys_overestimated_by_more_than_epsilon_n_is_at_most_delta`,
  `sketch_of_the_instance_holds_the_cell_sums_of_the_exact_counts`,
  `the_largest_key_below_the_prime_is_counted`.
- `frequency_with(rows(), sketch, key)` changed to `frequency_with([rows()[0];
  4], sketch, key)`: killed by
  `a_key_never_added_is_estimated_by_its_least_cell`,
  `holds_the_cell_sums_and_never_underestimates_on_random_files`,
  `no_key_of_the_instance_is_underestimated`,
  `share_of_keys_overestimated_by_more_than_epsilon_n_is_at_most_delta`,
  `the_largest_key_below_the_prime_is_counted`.
- `sketch.iter().zip(rows).map` changed to
  `sketch.iter().zip(rows).skip(1).map`: killed by
  `frequency_is_the_least_cell_whichever_row_holds_it`.

## Missing abstractions

- A stream checked against the one-item result of another stream's fold
  ([#499][i499] E4, with the clarification in `docs/bloom_filter.md`).
- Space set by literals is not reported ([#501][i501]).
- Work inside a function is counted as one step ([#416][i416]).

[i416]: https://github.com/DominicBurkart/marigold/issues/416
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i501]: https://github.com/DominicBurkart/marigold/issues/501
[i502]: https://github.com/DominicBurkart/marigold/issues/502
