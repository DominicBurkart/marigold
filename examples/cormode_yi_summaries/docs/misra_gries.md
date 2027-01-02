# misra_gries

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: program.
- Source: Misra and Gries (1982), <https://doi.org/10.1016/0167-6423(82)90012-0>;
  section 3.2 of Cormode and Yi (2020). Neither the paper nor the book was
  read; see "Where the rules come from".
- Computes: 16 counters over the keys of `programs/misra_gries/events.csv`.
  A counter never exceeds its key's true count, and falls short of it by at
  most one seventeenth of the stream.
- Output: one `[Counter; 16]`. A slot with `count` 0 is free; its `key` is
  0 or the last key it held.
- Canonical: n items in, one summary out. Time O(n) with a hash table,
  O(n k) with the scan of k counters used here. Space O(k), k = 16.
- Analyzer, with the input bound to `n`: `$n` items in, 1 out, time `O(n)`,
  exact `O(2n)`. The factor 16 inside `observe` is not counted
  ([#416][i416]). Space is reported as `O(1)`, exact `O(2)`: the 16 counters
  do not appear ([#501][i501]).

## Program

```text
read_file("events.csv", csv, struct=Event)
    .ok_or_panic()
    .fold(empty, observe)
    .return
```

`observe` handles one event with three cases. If the key holds a counter,
the counter rises by one. Otherwise, if a slot is free, the key takes it
with a count of one. Otherwise every counter falls by one and the event is
not stored; a counter that reaches zero is free again.

A freed slot keeps its key. If that key arrives again before another key
takes the slot, the first case applies and the slot counts it from zero,
so a key never holds two slots.

The third case removes 17 arrivals at once: one from each of the 16
counters, and the event itself. Call it a round. The stream has room for
at most n/17 rounds, and a key loses at most one count per round, which
gives both guarantees: a stored count is at most the true count and at
least the true count less the number of rounds, and a key that occurs more
than n/17 times cannot be absent.

## Where the rules come from

The three cases and the two guarantees are the algorithm as generally
known. The argument above is the implementer's. That the paper states them
in this form is UNVERIFIED, as is the O(n) cost with a hash table in the
header: the paper was not read (see the README, "Which sources were
read"). Nothing follows the book's presentation; the book was not read
either.

## Differences

- k is fixed at 16 by the array length. A program has no scalar parameter.
- The summary is one item. `flatten` ([#502][i502] S5) followed by a
  `filter` would emit the live counters as items.
- The answer to "how often did this key occur" is the `count` field of
  the key's counter in the output, so the output holds every answer the
  summary can give and the program is not marked as a workaround. A stream
  of query keys checked against the summary would need [#499][i499] E4.
- `count` is a `u32` and is not checked: after 2^32 events it would
  overflow.

## Instance

`events.csv` has one column, `key`, and 10,000 rows. It is written by
`generated_keys` in `tests/misra_gries.rs`: `skewed_keys` in
`tests/common/mod.rs` with seed 1982 and widths up to 11 bits; the README
describes it. The file has 1,212 distinct keys; key 0 occurs 1,614 times
and key 1 873 times, and only these two pass n/17, which is 588.

## Tests

`tests/misra_gries.rs`, built with the `io` feature.

- The oracle is the exact count of every key, in a hash map.
- `undercounts_each_key_of_the_instance_by_no_more_than_the_bound` checks,
  for every key of the file, stored <= true and true - stored <= rounds,
  where rounds is (n - sum of the counters) / 17, and that this division
  has no remainder.
- `keeps_every_key_of_the_instance_above_one_seventeenth_of_the_stream`
  checks that both heavy keys hold a counter.
- `a_seventeenth_distinct_key_decrements_every_counter` is a sequence
  worked by hand: 16 distinct keys, three repeats, a seventeenth key, two
  more events.
- `a_key_whose_counter_fell_to_zero_is_counted_again_in_the_slot_it_had`
  is worked by hand too: 16 keys, a seventeenth that empties every
  counter, then key 5 again, which must be counted in slot 4 and nowhere
  else. It pins the slot layout, which the bounds do not.
- `an_empty_file_gives_an_empty_summary` runs a header-only file.
- `undercounts_by_no_more_than_the_rounds_of_decrements_on_random_files`
  and `counts_up_to_sixteen_distinct_keys_exactly_on_random_files` run the
  program on random files with `run_in`.
- `analyzer_reports_linear_time_and_one_summary` asserts the counts and
  the time class.
- `scan_of_sixteen_counters_per_event_is_counted_as_one_step_gap_issue_416`
  pins the exact time.
- `space_for_sixteen_counters_is_reported_as_constant_gap_issue_501` pins
  the space class and the exact space.

## Bench

`misra_gries` in `cormode_yi_summaries_bench` pushes 10,000 events per run.
Local Criterion median on 2026-12-25: 1.18 ms per run, 118 ns per event (`cargo
bench -p cormode_yi_summaries --bench cormode_yi_summaries_bench --features
tokio,io`, AMD Ryzen AI 7 350, load average between 5 and 10 from other jobs, so
read it as an upper bound).

## Mutants

These mutants were chosen by hand; they are not a mutation-coverage figure. Each
was applied to the program, run with `cargo test -p cormode_yi_summaries
--all-features --test misra_gries --no-fail-fast` and reverted. The whole list
was last run on 2026-12-25. The current tests kill all of them.

- `(Some(slot), _) => next[slot].count += 1` changed to `(Some(slot), _) =>
  next[slot].count += 2`: killed by
  `a_key_whose_counter_fell_to_zero_is_counted_again_in_the_slot_it_had`,
  `a_seventeenth_distinct_key_decrements_every_counter`,
  `counts_up_to_sixteen_distinct_keys_exactly_on_random_files`,
  `undercounts_by_no_more_than_the_rounds_of_decrements_on_random_files`,
  `undercounts_each_key_of_the_instance_by_no_more_than_the_bound`.
- `Counter { key: event.key, count: 1 }` changed to `Counter { key: event.key,
  count: 2 }`: killed by
  `a_key_whose_counter_fell_to_zero_is_counted_again_in_the_slot_it_had`,
  `a_seventeenth_distinct_key_decrements_every_counter`,
  `counts_up_to_sixteen_distinct_keys_exactly_on_random_files`,
  `undercounts_by_no_more_than_the_rounds_of_decrements_on_random_files`,
  `undercounts_each_key_of_the_instance_by_no_more_than_the_bound`.
- `position(|c| c.count == 0)` changed to `position(|c| c.count == 1)`: killed
  by `a_key_whose_counter_fell_to_zero_is_counted_again_in_the_slot_it_had`,
  `a_seventeenth_distinct_key_decrements_every_counter`,
  `counts_up_to_sixteen_distinct_keys_exactly_on_random_files`,
  `keeps_every_key_of_the_instance_above_one_seventeenth_of_the_stream`,
  `undercounts_by_no_more_than_the_rounds_of_decrements_on_random_files`,
  `undercounts_each_key_of_the_instance_by_no_more_than_the_bound`.
- `(None, None) => next.iter_mut().for_each(|c| c.count -= 1)` changed to
  `(None, None) => ()`: killed by
  `a_key_whose_counter_fell_to_zero_is_counted_again_in_the_slot_it_had`,
  `a_seventeenth_distinct_key_decrements_every_counter`,
  `keeps_every_key_of_the_instance_above_one_seventeenth_of_the_stream`,
  `undercounts_by_no_more_than_the_rounds_of_decrements_on_random_files`,
  `undercounts_each_key_of_the_instance_by_no_more_than_the_bound`.
- `(None, Some(slot)) => next[slot] = Counter { key: event.key, count: 1 }`
  changed to `(None, Some(slot)) => next[slot] = Counter { key: 0, count: 1
  }`: killed by
  `a_key_whose_counter_fell_to_zero_is_counted_again_in_the_slot_it_had`,
  `a_seventeenth_distinct_key_decrements_every_counter`,
  `counts_up_to_sixteen_distinct_keys_exactly_on_random_files`,
  `keeps_every_key_of_the_instance_above_one_seventeenth_of_the_stream`,
  `undercounts_by_no_more_than_the_rounds_of_decrements_on_random_files`,
  `undercounts_each_key_of_the_instance_by_no_more_than_the_bound`.
- `.ok_or_panic().fold(empty, observe)` changed to `.ok().fold(empty,
  observe)`: killed by `analyzer_reports_linear_time_and_one_summary`.
- `(None, None) => next.iter_mut().for_each(|c| c.count -= 1),` changed to
  `(None, None) => { next.iter_mut().for_each(|c| c.count -= 1); if let
  Some(slot) = next.iter().position(|c| c.count == 0) { next[slot] = Counter {
  key: event.key, count: 1 }; } }`: killed by
  `a_key_whose_counter_fell_to_zero_is_counted_again_in_the_slot_it_had`,
  `a_seventeenth_distinct_key_decrements_every_counter`,
  `undercounts_by_no_more_than_the_rounds_of_decrements_on_random_files`,
  `undercounts_each_key_of_the_instance_by_no_more_than_the_bound`.
- `position(|c| c.key == event.key)` changed to `position(|c| c.count > 0 &&
  c.key == event.key)`: killed by
  `a_key_whose_counter_fell_to_zero_is_counted_again_in_the_slot_it_had`.

## Missing abstractions

- Space set by a literal or a type is not reported ([#501][i501]).
- Work inside a function is counted as one step ([#416][i416]).

[i416]: https://github.com/DominicBurkart/marigold/issues/416
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i501]: https://github.com/DominicBurkart/marigold/issues/501
[i502]: https://github.com/DominicBurkart/marigold/issues/502
