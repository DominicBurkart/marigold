# unique_everseen

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: gap report. `scan`, [#502][i502] S1, removes it. So does `fold_by`,
  [#502][i502] S2, with a position and a sort, and `all_of`, one of the forms in
  [#499][i499] E4, at quadratic cost. "The gap" below compares them.
- Recipe: `unique_everseen`, under the heading "Data pipelines" of the
  [Itertools Recipes][recipes] code block.
- The recipe emits each item whose key has not occurred before, in arrival
  order.
- The nearest program that runs computes less: the set of keys that occur in
  `programs/unique_everseen/readings.csv`, and how many there are. It does
  not emit the first occurrences and it loses their order.
- Output: one `Seen`. Bit k of `keys` is set when key k occurred;
  `distinct` is the number of keys. Keys are 0 to 63; a larger key in the
  file is a panic, not a wrong answer.
- Canonical, for the recipe: n items in, at most min(n, K) out for K
  possible keys, time O(n) expected, space O(min(n, K)).
- Analyzer, with the input bound to `n`: `$n` items in, 1 out, time
  `O(n)`, space `O(1)`, exact `O(2)`.

## The gap

The recipe needs state that every item is checked against, and it emits
while it reads. Today a stage either emits per item and has no state
(`map`, `filter`, `filter_map`) or has state and emits once at the end
(`fold`). No pipeline emits the first occurrences.

- With `scan` ([#502][i502] S1) and a `filter_map`, the state is the set of
  keys seen and each item is emitted or not as it arrives. This keeps
  arrival order and is the recipe's own method.
- With `fold_by` ([#502][i502] S2), a fold per key that keeps the first
  item gives one item per key, in key order. [#502][i502] says under "Not
  proposed" that this is how `distinct_by` would be written. Arrival order
  then needs a position in the item ([#499][i499] E7) and a sort.
- With `all_of` ([#499][i499] E4), an item is kept when no earlier row of
  the same stream has its key. No new state, n * n work.

## Nearest program

```text
read_file("readings.csv", csv, struct=Reading)
    .ok_or_panic()
    .fold(nothing_seen, remember)
    .return
```

`remember` is one fold step: it sets the key's bit and counts the key if
the bit was clear. `bit_of` turns one key into its bit. The space is
constant only because there are at most 64 keys, one per bit of `keys`.

## A bounded field is not checked when it is read

The key is declared as `value: uint[0, 63]`. That declaration picks the
field's Rust type, `u8`, and generates the constants `Reading::VALUE_MIN`,
`VALUE_MAX` and `VALUE_CARDINALITY`. It does not check the rows that
`read_file` reads: a row `64` or `200` passes `ok_or_panic()` and reaches
the fold with that value. Only a value that does not fit a `u8`, 256 or
more, fails when its row is read. The three out-of-range tests below pin
this in a debug and in a release build. [#517][i517] tracks it.

So the program checks the key itself. `bit_of` shifts with `checked_shl`
and panics when the key is 64 or more. A plain `1u64 << reading.value`
would be wrong: in a debug build it panics on key 64 with an overflow
message, and in a release build the shift amount is masked to six bits,
so key 64 sets bit 0 and is counted as key 0 with no error.

## Instance

`readings.csv` has one column, `value`, and 20,000 rows drawn from the 21
multiples of 3 from 0 to 60 with seed 11 by `generated_values` in
`tests/unique_everseen.rs`.

## Tests

`tests/unique_everseen.rs`, built with the `io` feature.

- The oracle walks the values and keeps those that a set had not seen. That
  is the recipe's output; `summary_of` reduces it to what the program can
  return.
- `returns_the_set_of_keys_of_the_instance` compares the program with the
  reduced oracle on the instance.
- `example_quoted_from_the_python_documentation_as_a_set` checks the oracle
  against the example in the recipe's code block,
  `unique_everseen('AAAABBBCCDAABBB') → A B C D` (quoted from the Python
  documentation), and the program against the set of those four letters.
- `matches_a_set_on_random_files` runs the program on random files of 0 to
  40 rows with `run_in`.
- `sees_nothing_in_an_empty_file` runs it on a file that holds only the
  header, and `keeps_the_lowest_and_the_highest_key_apart` on the keys 63,
  0 and 63.
- `panics_on_key_64_which_the_declared_bound_does_not_reject` and
  `panics_on_key_255_which_the_declared_bound_does_not_reject` expect the
  panic from `bit_of`.
  `key_256_is_rejected_when_its_row_is_read_because_the_field_is_a_u8`
  expects the parse error from `ok_or_panic()`. Together they pin where
  each out-of-range key is caught. They pass in a debug build and with
  `cargo test --release`.
- `returns_one_summary_where_the_recipe_emits_each_first_occurrence_gap_issue_502`
  pins what the analyzer reports: one item out, where the recipe emits up to
  min(n, K).

## Bench

`unique_everseen` in `python_itertools_recipes_bench` pushes 20,000 readings per
run. Local Criterion median on 2026-12-25: 1.85 ms per run, 93 ns per reading
(`cargo bench -p python_itertools_recipes --bench python_itertools_recipes_bench
--features tokio,io`, AMD Ryzen AI 7 350, load average about 15 from other jobs,
so read it as an upper bound).

## Mutants

Each was applied to the program, run with `cargo test -p
python_itertools_recipes --all-features --test unique_everseen --no-fail-fast`
and reverted. All were killed.

- `keys: seen.keys | bit` changed to `keys: bit`: killed by
  `example_quoted_from_the_python_documentation_as_a_set`,
  `keeps_the_lowest_and_the_highest_key_apart`, `matches_a_set_on_random_files`,
  `returns_the_set_of_keys_of_the_instance`.
- `== 0) as u32` changed to `!= 0) as u32`: killed by
  `example_quoted_from_the_python_documentation_as_a_set`,
  `keeps_the_lowest_and_the_highest_key_apart`, `matches_a_set_on_random_files`,
  `returns_the_set_of_keys_of_the_instance`.
- `u32::from(reading.value)` changed to `u32::from(reading.value / 2)`: killed
  by `example_quoted_from_the_python_documentation_as_a_set`,
  `keeps_the_lowest_and_the_highest_key_apart`, `matches_a_set_on_random_files`,
  `panics_on_key_64_which_the_declared_bound_does_not_reject`,
  `returns_the_set_of_keys_of_the_instance`.
- `keys: 0, distinct: 0` changed to `keys: 1, distinct: 0`: killed by
  `example_quoted_from_the_python_documentation_as_a_set`,
  `keeps_the_lowest_and_the_highest_key_apart`, `matches_a_set_on_random_files`,
  `returns_the_set_of_keys_of_the_instance`, `sees_nothing_in_an_empty_file`.
- `u32::from(reading.value)` changed to `u32::from(reading.value) % 64`: killed
  by `panics_on_key_255_which_the_declared_bound_does_not_reject`,
  `panics_on_key_64_which_the_declared_bound_does_not_reject`.
- `None => panic!("key {} does not fit the 64 bits of keys", reading.value)`
  changed to `None => 0`: killed by
  `panics_on_key_255_which_the_declared_bound_does_not_reject`,
  `panics_on_key_64_which_the_declared_bound_does_not_reject`.
- `uint[0, 63]` changed to `u32`: killed by
  `key_256_is_rejected_when_its_row_is_read_because_the_field_is_a_u8`.

[recipes]: https://docs.python.org/3.15/library/itertools.html#itertools-recipes
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i502]: https://github.com/DominicBurkart/marigold/issues/502
[i517]: https://github.com/DominicBurkart/marigold/issues/517
