# space_saving

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: program.
- Source: Metwally, Agrawal and El Abbadi (2004),
  <https://doi.org/10.1007/978-3-540-30570-5_27>; section 3.3 of Cormode
  and Yi (2020), which was not read. The implementer read the authors'
  extended version, a UCSB technical report with the same title, sections
  3 and 4, and not the proceedings paper itself.
- Computes: 16 counters over the keys of
  `programs/space_saving/events.csv`. A counter is never below its key's
  true count, and its `error` field bounds how far above it can be.
- Output: one `[Counter; 16]`. A slot with `count` 0 is free.
- Canonical: n items in, one summary out. Time O(n) with the paper's linked
  structure, O(n k) with the scan of k counters used here. Space O(k),
  k = 16.
- Analyzer, with the input bound to `n`: `$n` items in, 1 out, time `O(n)`,
  exact `O(2n)`. The factor 16 inside `observe` is not counted
  ([#416][i416]). Space is reported as `O(1)`, exact `O(2)`
  ([#501][i501]).

## Program

```text
read_file("events.csv", csv, struct=Event)
    .ok_or_panic()
    .fold(empty, observe)
    .return
```

`observe` handles one event. If the key holds a counter, the counter rises
by one. Otherwise the key replaces the counter with the least count: the
new count is that least count plus one, and `error` records the least
count, which is how many of the new count may belong to other keys. A free
slot has count 0 and key 0, so it is the least and is filled first, with
error 0.

Among equal least counters the lowest slot is replaced. Any choice keeps
the guarantees; this one makes the output a function of the input.

What follows from the rule, and what the tests assert:

- the counters always sum to n, since every event adds one to one counter;
- so the least counter is at most n/16;
- for a key that holds a counter, count - error <= true <= count;
- a key that occurs more often than the least count holds a counter.

## Where the rules come from

The rule and the `error` field are section 3.1 of the technical report,
which the implementer read: a monitored key's counter rises by one, and
an unmonitored key replaces the key with the least counter, takes that
count plus one and records that count as its error. The four properties
are section 3.2 of the report: the counters sum to the stream length
(Lemma 1), the least counter is at most n over the number of counters
(Lemma 2), a key's error is
at most the least counter and its count is at least its true count
(Lemma 3), and a key that occurs more often than the least counter is
monitored (Theorem 1). The report's linked structure, which makes an
update constant time, and its frequent-element and top-k queries
(sections 4.1 and 4.2) are in the report too; the program implements
neither. Nothing is quoted.

Whether the proceedings paper cited above numbers these results the same
way is UNVERIFIED: only the technical report was read. Nothing follows
the book's presentation; the book was not read.

## Differences

- k is fixed at 16 by the array length.
- The summary is one item; `flatten` ([#502][i502] S5) would emit the
  counters as items, and `keep_first_n` could then order them.
- The paper's subject includes answering top-k queries from the counters.
  Every answer is a field of the returned counters, so the program is not
  marked as a workaround; ordering them is left to the caller.
- `count` is a `u32` and is not checked: after 2^32 events it would
  overflow.

## Instance

`events.csv` has one column, `key`, and 10,000 rows, written by
`generated_keys` in `tests/space_saving.rs`: `skewed_keys` in
`tests/common/mod.rs` with seed 2004. It has 1,168 distinct keys; key 0
occurs 1,667 times and key 1 855 times, and only these two pass n/16,
which is 625. At the end of the file the least counter is 534.

## Tests

`tests/space_saving.rs`, built with the `io` feature.

- The oracle is the exact count of every key, in a hash map.
- `overcounts_each_monitored_key_of_the_instance_by_no_more_than_its_error`
  asserts the four properties above on the file.
- `monitors_every_key_of_the_instance_above_one_sixteenth_of_the_stream`
  checks that both heavy keys hold a counter.
- `a_new_key_replaces_the_least_counter_in_the_lowest_slot` and
  `a_monitored_key_is_incremented_in_place` are sequences worked by hand.
- `an_empty_file_gives_an_empty_summary` runs a header-only file.
- `keeps_its_guarantees_on_random_files` asserts the four properties on
  random files with `run_in`.
- `analyzer_reports_linear_time_and_one_summary`,
  `scan_of_sixteen_counters_per_event_is_counted_as_one_step_gap_issue_416`
  and `space_for_sixteen_counters_is_reported_as_constant_gap_issue_501`
  pin the analyzer's report.

## Bench

`space_saving` in `cormode_yi_summaries_bench` pushes 10,000 events per run.
Local Criterion median on 2026-12-25: 1.25 ms per run, 125 ns per event (`cargo
bench -p cormode_yi_summaries --bench cormode_yi_summaries_bench --features
tokio,io`, AMD Ryzen AI 7 350, load average between 5 and 10 from other jobs, so
read it as an upper bound).

## Mutants

These mutants were chosen by hand; they are not a mutation-coverage figure. Each
was applied to the program, run with `cargo test -p cormode_yi_summaries
--all-features --test space_saving --no-fail-fast` and reverted. The whole list
was last run on 2026-12-25. The current tests kill all but 1, which is
equivalent and marked so.

- `next[slot].count += 1` changed to `next[slot].count += 2`: killed by
  `a_monitored_key_is_incremented_in_place`,
  `keeps_its_guarantees_on_random_files`,
  `overcounts_each_monitored_key_of_the_instance_by_no_more_than_its_error`.
- `count: least + 1` changed to `count: least`: killed by
  `a_monitored_key_is_incremented_in_place`,
  `a_new_key_replaces_the_least_counter_in_the_lowest_slot`,
  `keeps_its_guarantees_on_random_files`,
  `overcounts_each_monitored_key_of_the_instance_by_no_more_than_its_error`.
- `error: least }` changed to `error: 0 }`: killed by
  `a_new_key_replaces_the_least_counter_in_the_lowest_slot`,
  `keeps_its_guarantees_on_random_files`,
  `overcounts_each_monitored_key_of_the_instance_by_no_more_than_its_error`.
- `.min().unwrap_or(0)` changed to `.max().unwrap_or(0)`: killed by
  `a_monitored_key_is_incremented_in_place`,
  `a_new_key_replaces_the_least_counter_in_the_lowest_slot`,
  `keeps_its_guarantees_on_random_files`,
  `monitors_every_key_of_the_instance_above_one_sixteenth_of_the_stream`,
  `overcounts_each_monitored_key_of_the_instance_by_no_more_than_its_error`.
- `c.count == least` changed to `c.count >= least`: killed by
  `a_monitored_key_is_incremented_in_place`,
  `a_new_key_replaces_the_least_counter_in_the_lowest_slot`,
  `keeps_its_guarantees_on_random_files`,
  `monitors_every_key_of_the_instance_above_one_sixteenth_of_the_stream`,
  `overcounts_each_monitored_key_of_the_instance_by_no_more_than_its_error`.
- `count: least + 1, error: least` changed to `count: 1, error: 0`: killed by
  `a_new_key_replaces_the_least_counter_in_the_lowest_slot`,
  `keeps_its_guarantees_on_random_files`,
  `overcounts_each_monitored_key_of_the_instance_by_no_more_than_its_error`.
- `let evicted = counters.iter().position(` changed to `let evicted =
  counters.iter().rposition(`: killed by
  `a_monitored_key_is_incremented_in_place`,
  `a_new_key_replaces_the_least_counter_in_the_lowest_slot`.
- `error: least }` changed to `error: least + 1 }`: killed by
  `a_monitored_key_is_incremented_in_place`,
  `a_new_key_replaces_the_least_counter_in_the_lowest_slot`,
  `keeps_its_guarantees_on_random_files`.
- `position(|c| c.key == event.key)` changed to `position(|c| c.count > 0 &&
  c.key == event.key)`: equivalent, so no test can kill it. A slot has count 0
  only while it has never been filled, and then its key is 0. The guard
  therefore matters only for an event with key 0 while no filled slot holds
  key 0. Without the guard that event raises the first unfilled slot to count
  1 with error 0. With it, the event replaces the least counter, which is the
  same slot, by key 0, count 1, error 0. A filled slot with key 0 always comes
  before every unfilled slot, because slots fill in order, so it is found
  first either way.

## Missing abstractions

- Space set by a literal or a type is not reported ([#501][i501]).
- Work inside a function is counted as one step ([#416][i416]).

[i416]: https://github.com/DominicBurkart/marigold/issues/416
[i501]: https://github.com/DominicBurkart/marigold/issues/501
[i502]: https://github.com/DominicBurkart/marigold/issues/502
