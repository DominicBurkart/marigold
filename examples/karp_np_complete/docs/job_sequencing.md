# job_sequencing

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 19, Job sequencing. Reference: Richard M. Karp,
  "Reducibility among combinatorial problems", in Complexity of Computer
  Computations, 1972, and
  [Single-machine scheduling][scheduling].
- Question decided: one machine runs the 8 jobs in
  `programs/job_sequencing/jobs.csv` one after another, starting at time 0.
  Each job has a running time, a deadline and a penalty, and a job that
  finishes after its deadline costs its penalty. Is there an order of the
  jobs whose penalties add up to at most the budget?
- Output: one item, the job ids in such an order, when the answer is yes; no
  item when it is no. Of all orders within the budget the lexicographically
  lowest is returned.
- Canonical candidate count for a search over orders: n!. Here n = 8, so
  40,320. A search over subsets of on-time jobs has 2^n candidates, which
  is fewer; see "Why orders and not subsets" below.
- Analyzer, with the input bound to `n`: `P($n, 8)` items after
  `permutations(8)`, time class `O(n!/(n-8)!)`. That equals n! only at
  n = 8, because the job count is a literal in the program text. The
  subset form proposed in
  [#499](https://github.com/DominicBurkart/marigold/issues/499) (E1, E4,
  E7) would report `2^$n`.

## Program

```text
read_file("jobs.csv", csv, struct=Job)
    .ok_or_panic()
    .permutations(8)
    .filter(within_budget)
    .map(ids)
    .keep_first_n(1, lowest_ids)
    .return
```

The search space is the stream: every order of the 8 jobs is one item, which
is the permutation in Karp's statement. `within_budget` judges one order: it
folds `after` over the jobs, which advances the clock by each job's time and
adds the penalty of each job that finishes late, and compares the total with
the budget. `Progress` is the state of that fold. `keep_first_n` keeps one
witness; `lowest_ids` is a total order when ids are distinct, so the witness
does not depend on the build.

A job that finishes exactly on its deadline is on time. A late job still
takes its running time, so it delays every job after it.

### Why orders and not subsets

This program searches orders because that is what Marigold 0.3.0 can
express over a file input: an item of `permutations(8)` holds the 8 rows
themselves, so one function can judge it with no data from outside the
candidate, and the analyzer gets a symbolic count.

A search over subsets is asymptotically better. A candidate is the set of
jobs that must be on time. Run those jobs by increasing deadline; the set
is feasible when each of them meets its deadline, and the jobs left out pay
their penalties at the end. That is 2^n candidates with one pass over the
n jobs each, against n! orders with the same pass. Today a subset search
is `range(0, 2).permutations_with_replacement(n)` with the jobs in a
function, as in `subset_sum`, which the analyzer reads as a constant.

[#499](https://github.com/DominicBurkart/marigold/issues/499) E1, E4, E7
give the subset form over a file: `subsets()` (E1) picks the on-time jobs
by position, `fold_each` (E4) walks the jobs, stored in deadline order, and
keeps the running clock and penalty for each candidate, and `enumerate`
(E7) gives each row the position a subset refers to. This program should be
rewritten in that form once they exist. It then needs no orderings.

## Instance

`jobs.csv` has one row per job: `id`, `time`, `deadline`, `penalty` and
`budget`. Ids are the row numbers from 0. The budget belongs to the instance
and not to a job, so it is repeated on every row and the program reads it
from the first job of each candidate.

The program and the oracle both read the file.
`instance_has_eight_jobs_and_one_budget` checks the row count, that times,
deadlines and penalties are positive and that every row carries the same
budget. The budget is 8, the least total penalty any order can reach, so the
answer is yes and would be no with a budget of 7. 192 of the 40,320 orders
are within the budget.

The jobs were generated for this example. A seeded pseudo-random search drew
8 jobs with times 2 to 9, deadlines 4 to 30 and penalties 1 to 9 until it
found a set whose least penalty is at least 5 and whose lowest order within
that penalty does not start with job 0. That script is not in the
repository. The instance comes from no benchmark library, textbook or paper.

The number of jobs is fixed at 8 in the program text, because `permutations`
takes a literal and the candidate type is `[Job; 8]`. With fewer than 8 rows
the stream has no candidate and the program returns nothing. With more than
8 rows it would order 8 of the jobs and ignore the others, which is a
different question.

## Tests

`tests/job_sequencing.rs`, built with the `io` feature.

- The oracle does not enumerate orders. `least_penalty_by_deadline_table`
  computes the least total penalty of a set of jobs from a given start time:
  it takes the jobs by increasing deadline and keeps a table from each
  finish time to the largest sum of penalties of jobs that can all be on
  time and end then. `first_order_by_deadline_table` builds the lowest order
  one position at a time: it takes the lowest waiting job after which the
  table says the remaining jobs can still stay within the budget.
- `deadline_table_agrees_with_trying_every_order_of_five_jobs` checks the
  table itself against all 120 orders of random sets of 5 jobs, including
  jobs with a time, deadline or penalty of 0 and start times above 0.
- `returns_the_first_order_that_the_deadline_table_finds` compares the
  program with the oracle on the instance and asserts that the answer is
  yes.
- `instance_rows_are_the_pinned_jobs` compares every row of `jobs.csv` with
  rows written out in the test, so any change to the instance fails a test.
- `returns_the_pinned_witness` compares the output with an order written out
  in the test. The test file keeps its own copies of that order, of the
  budget, of the job count and of the candidate count.
- `witness_is_an_order_of_all_jobs_within_the_budget` checks that the
  witness names each job once and recomputes its penalty with a plain loop.
- `instance_budget_is_the_least_penalty_any_order_pays` and
  `answers_no_when_the_budget_is_one_lower` show that the budget is tight:
  the second runs the program on the same jobs with a budget of 7.
- `a_job_that_ends_on_its_deadline_is_on_time` and
  `a_late_job_still_delays_the_jobs_after_it` run the program on hand-made
  instances for the two rules named in the test names.
- `seven_jobs_give_no_candidate_and_no_answer` pins the limit described
  under Instance.
- `matches_the_deadline_table_on_random_instances` writes 48 instances of 8
  jobs to a temporary directory and runs the program on each with `run_in`.
  Times are 1 to 6, deadlines 1 to 24, penalties 0 to 9 and budgets 0 to 24,
  so the cases include both answers. They come from proptest's deterministic
  generator, so every run sees the same cases.
- `candidate_count_is_p_n_8_because_the_job_count_is_a_literal_gap_issue_499`
  binds the input size to `n` and asserts that the analyzer reports
  `P($n, 8)` after `permutations(8)`, that it evaluates to 8! = 40,320 for
  the instance, and that the time class is `OPermutational(8)`.

## Bench

`job_sequencing` in `karp_np_complete_bench` pushes 40,320 candidates per
run. Local Criterion median on 2026-12-25: 2.22 ms per run, 55 ns per
candidate (`cargo bench --bench karp_np_complete_bench --features tokio,io`,
AMD Ryzen AI 7 350). The 1-minute load average was below 20 during the run,
between 9 and 14.

## Mutants

Each was applied to the program or the instance, run with
`cargo test -p karp_np_complete --all-features --test job_sequencing
--no-fail-fast` and reverted. "The instance tests" below are
`returns_the_first_order_that_the_deadline_table_finds`,
`returns_the_pinned_witness` and
`witness_is_an_order_of_all_jobs_within_the_budget`.

Killed by the instance tests, the random test and both hand-made tests:

- `finish >= job.deadline` in `after`
- `let finish = progress.elapsed;` in `after` (also
  `answers_no_when_the_budget_is_one_lower`)
- `progress.penalty + 1` in `after` (also
  `answers_no_when_the_budget_is_one_lower`)
- `Progress { elapsed: 1, penalty: 0 }` in `total_penalty`
- `< order[0].budget` in `within_budget`
- `job.id + 1` in `ids`
- `a.cmp(b)` in `lowest_ids` (not
  `witness_is_an_order_of_all_jobs_within_the_budget`, since the highest
  order is also within the budget)

Killed by the instance tests, the random test and one hand-made test:

- an on-time job leaves `elapsed` unchanged in `after`: also
  `a_job_that_ends_on_its_deadline_is_on_time` and
  `answers_no_when_the_budget_is_one_lower`
- a late job leaves `elapsed` unchanged in `after`: also
  `a_late_job_still_delays_the_jobs_after_it`
- `combinations(8)` in place of `permutations(8)`: also
  `a_late_job_still_delays_the_jobs_after_it` and the analyzer test

Killed by the instance tests, the random test, both hand-made tests and
the analyzer test:

- `filter(within_budget)` removed
- `keep_first_n(2, lowest_ids)`

Killed only by the analyzer test, because the witness is unchanged:

- `ok()` in place of `ok_or_panic()`

Killed by `instance_rows_are_the_pinned_jobs`:

- a budget of 9 on the last row of `jobs.csv` (also
  `instance_has_eight_jobs_and_one_budget`)
- job 6 given a deadline of 9 in `jobs.csv`
- job 7 given a penalty of 3 in `jobs.csv`

The last two pass every other test: the oracle reads the same file, and
neither change moves the lowest order within the budget or the least
penalty.

Survivor:

- `order[7].budget` in `within_budget` is equivalent on a valid instance,
  where every row carries the same budget.

## Missing abstractions

Each entry names the extension proposed in
[#499](https://github.com/DominicBurkart/marigold/issues/499) that would
remove the workaround.

- The search is over orders, with the job count as a literal in
  `permutations(8)`, because a subset search cannot read a file today.
  #499 E1, E4, E7 give the subset form described above, with a count of
  `2^$n`.
- A function used in a stream sees one item and nothing else. The budget is
  therefore a column repeated on every row. E4 would read it from a one-row
  stream with `all_of(limits, within)`.
- Rows have no position, so the file carries an `id` column for the witness
  to name. E7 (`enumerate`) would supply it.
- `keep_first_n(1, lowest_ids)` reads all 40,320 orders after the first one
  within the budget. E5 (`take(1)`) would stop at the first witness.

[scheduling]: https://en.wikipedia.org/wiki/Single-machine_scheduling
