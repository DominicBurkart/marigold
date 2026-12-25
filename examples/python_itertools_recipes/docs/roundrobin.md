# roundrobin

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: gap report. The program does not produce round-robin order. An
  ordered merge would, and no issue proposes one: [#502][i502] lists
  `interleave` under "Not proposed", so the gap is recorded there and
  stays. Tests carry that issue's number.
- Recipe: `roundrobin`, under the heading "Data pipelines" of the
  [Itertools Recipes][recipes] code block. The source credits the algorithm
  to George Sakkis.
- The recipe takes the first item of every input, then the second item of
  every input that still has one, and so on until no input has any left.
- The nearest program that runs computes less: the entries of `a.csv`,
  `b.csv` and `c.csv` in `programs/roundrobin/`, each labelled with the
  round it would be taken in and the source it comes from. It emits them
  in whatever order the files are read. The number of inputs is fixed at
  three by the program text.
- Output: one `Turn` per entry, in no fixed order. Sorting the output by
  `round` and then by `source` gives round-robin order; that sort is the
  caller's work, and in this crate it happens in the test.
- Canonical: n items in total, time O(n), space O(s) for s inputs.
- Analyzer: the three files count as one input ([#521][i521]). With that
  input bound to `n`: `$n` items, time `O(n)`, space `O(1)`.

## The gap

`select_all` is the only way to read several inputs into one stream, and it
promises no order. No stage takes one item from each input in turn, and no
stage that could sort the merged stream builds after `select_all`. So the
round-robin order comes from two places outside the pipeline:

- The `position` and `source` columns of the data files, which the generator
  writes. `to_turn` copies them into `round` and `source`. The program never
  checks them: on a file whose columns are wrong, the labels are wrong.
  `enumerate` ([#499][i499] E7) would number the rows of each file, but the
  merge would still be unordered.
- A sort by `(round, source)` that the caller does.

[#502][i502] proposes `chain` (S6), which gives one input after another
and not one item from each, and lists `interleave` under "Not proposed".

Sorting inside the program does not build. `keep_first_n(12000,
round_order)` after the merge, with a literal at least as large as the
total row count, fails because no stage other than `map`, `filter` and
`filter_map` builds after `select_all`: `keep_first_n`, `fold` and
`combinations` require a stream that is `Send`, and the merged stream is
not, with any runtime feature ([#504][i504]).

One sorting form does build: with all three inputs in one file,
`.combinations(1).map(only).keep_first_n(12000, round_order)`. It is not
shipped or tested here. It moves the merge into the data file and holds
every row ([#501][i501]), so it is further from the recipe than the
program above.

## Nearest program

```text
select_all(
    read_file("a.csv", csv, struct=Entry).ok_or_panic(),
    read_file("b.csv", csv, struct=Entry).ok_or_panic(),
    read_file("c.csv", csv, struct=Entry).ok_or_panic()
).map(to_turn).return
```

`to_turn` relabels one entry. Nothing in the pipeline compares two entries
or two inputs.

## Instance

`a.csv`, `b.csv` and `c.csv` have the columns `source`, `position` and
`value`, and 6,000, 1,000 and 5,000 rows, drawn from -1000 to 1000 with seed
10 by `generated_sources` in `tests/roundrobin.rs`. The lengths differ, as
in the recipe's example. The test helper that reads the files asserts that
`source` is the file's index and `position` the row number from 0.

## Features

Run this program with `tokio,io`, the supported set. With `io,async-std`
and without `tokio` it can hang: `select_all` spawns its inputs on a Tokio
runtime that nothing drives ([#526][i526]). That pair was not run here.

## Tests

`tests/roundrobin.rs`, built with the `io` feature.

- The oracle keeps one queue per input and takes the front of each in
  turn until all are empty. It returns the whole `Turn` for each item
  taken: round, source and value.
- Every comparison first sorts the program's output by `(round, source)`,
  because the program's own order is not fixed. No test asserts the order
  the program emits in.
- `labels_every_entry_of_the_instance_with_its_round_and_source` compares
  the sorted output with the oracle's turns on the instance, labels
  included.
- `example_quoted_from_the_python_documentation_after_sorting_by_label`
  does the same for the example in the recipe's code block,
  `roundrobin('ABC', 'D', 'EF') → A D E B F C` (quoted from the Python
  documentation).
- `labels_match_queues_on_random_files` does the same for random inputs of
  0 to 6 rows each with `run_in`.
- `emits_nothing_for_three_empty_files` runs the program on three files
  that hold only a header.
- `merge_is_one_input_of_size_n_and_its_order_is_not_analyzed_gap_issue_502`
  pins what the analyzer reports, and that binding a size to the second
  file fails with `UnknownInput`.

## Bench

`roundrobin` in `python_itertools_recipes_bench` pushes 12,000 entries per run.
Local Criterion median on 2026-12-24: 5.37 ms per run, 448 ns per entry (`cargo
bench -p python_itertools_recipes --bench python_itertools_recipes_bench
--features tokio,io`, AMD Ryzen AI 7 350, load average about 20 from other jobs,
so read it as an upper bound).

## Mutants

Each was applied to the program, run with `cargo test -p
python_itertools_recipes --all-features --test roundrobin --no-fail-fast` and
reverted. All were killed.

- `round: entry.position` changed to `round: entry.source`: killed by
  `example_quoted_from_the_python_documentation_after_sorting_by_label`,
  `labels_every_entry_of_the_instance_with_its_round_and_source`,
  `labels_match_queues_on_random_files`.
- `source: entry.source` changed to `source: 0`: killed by
  `example_quoted_from_the_python_documentation_after_sorting_by_label`,
  `labels_every_entry_of_the_instance_with_its_round_and_source`,
  `labels_match_queues_on_random_files`.
- `value: entry.value` changed to `value: entry.value + 1`: killed by
  `example_quoted_from_the_python_documentation_after_sorting_by_label`,
  `labels_every_entry_of_the_instance_with_its_round_and_source`,
  `labels_match_queues_on_random_files`.
- `"b.csv"` changed to `"a.csv"`: killed by
  `example_quoted_from_the_python_documentation_after_sorting_by_label`,
  `labels_every_entry_of_the_instance_with_its_round_and_source`,
  `labels_match_queues_on_random_files`.
- `read_file("c.csv", csv, struct=Entry).ok_or_panic()` removed: killed by
  `example_quoted_from_the_python_documentation_after_sorting_by_label`,
  `labels_every_entry_of_the_instance_with_its_round_and_source`,
  `labels_match_queues_on_random_files`.
- `round: entry.position` changed to `round: entry.position + 1`: killed by
  `example_quoted_from_the_python_documentation_after_sorting_by_label`,
  `labels_every_entry_of_the_instance_with_its_round_and_source`,
  `labels_match_queues_on_random_files`.
- `source: entry.source` changed to `source: entry.source + 1`: killed by
  `example_quoted_from_the_python_documentation_after_sorting_by_label`,
  `labels_every_entry_of_the_instance_with_its_round_and_source`,
  `labels_match_queues_on_random_files`.

[recipes]: https://docs.python.org/3.15/library/itertools.html#itertools-recipes
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i501]: https://github.com/DominicBurkart/marigold/issues/501
[i502]: https://github.com/DominicBurkart/marigold/issues/502
[i504]: https://github.com/DominicBurkart/marigold/issues/504
[i521]: https://github.com/DominicBurkart/marigold/issues/521
[i526]: https://github.com/DominicBurkart/marigold/issues/526
