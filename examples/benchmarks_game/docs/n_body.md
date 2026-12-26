# n_body

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: gap report. The stream is a step counter and the step function
  holds the integrator. `scan`
  ([#502](https://github.com/DominicBurkart/marigold/issues/502), S1)
  would change what the program returns but not this shape. `repeat`
  would change the shape and is under "Not proposed" in #502: see "Gap".
- Source: the Benchmarks Game task
  [n-body](https://benchmarksgame-team.pages.debian.net/benchmarksgame/description/nbody.html),
  section "How to implement". See also
  [N-body simulation](https://en.wikipedia.org/wiki/N-body_simulation) and
  [Semi-implicit Euler method](https://en.wikipedia.org/wiki/Semi-implicit_Euler_method).
- Computes: the motion of the Sun, Jupiter, Saturn, Uranus and Neptune
  under gravity for 10,000 steps of 0.01 years, and the energy of the
  system after the last step.
- Output: one `f64`, the energy.
- Canonical: S steps, each with b \* (b - 1) / 2 pairs of bodies, so
  O(S \* b^2) time and O(b) space. Here S = 10,000 and b = 5.
- Analyzer: 10,000 items into the fold and 1 out, as it should be. Time
  class `O(1)`, because the range is a literal
  ([#415](https://github.com/DominicBurkart/marigold/issues/415)). The
  loop over the pairs of bodies is in a function, which the analyzer does
  not count
  ([#416](https://github.com/DominicBurkart/marigold/issues/416)).

## Program

```text
range(0, 10000)
    .fold(initial, advance)
    .map(energy)
    .return
```

One item is one time step, and `advance` is one fold step. It first changes
every velocity: for each pair of bodies, each is pulled towards the other
by the other's mass over the squared distance, for the length of the time
step. Then it moves every body by its new velocity for the same time. This
order, velocities first and positions with the new velocities, is what
keeps the energy close to its starting value over many steps.

`initial` builds the system. The four planets have given positions,
velocities per day and masses in solar masses. The Sun starts at the
origin, with the velocity that makes the total momentum zero. `energy` is
the sum of the kinetic energies less, for each pair, the product of the
masses over their distance.

## Gap

- The stream is a step counter: its items carry no data, and `advance`
  ignores its item. The work of a step, ten pairs of bodies, is a loop
  inside `advance`. This is the shape #498 lists as defect 1, and the
  language has no other for it: each step needs the state the step before
  produced, so the steps cannot be data.
- What would make it a pipeline is a stream of five bodies and a pipeline
  for one step: `cross(bodies, bodies)` (#502, S9) for the pairs, `fold_by`
  (#502, S2) to sum the pulls on each body, and `repeat(10000, one_step)`
  to feed the result to the next step. #502 lists `repeat` under "Not proposed",
  because it is a loop at stream level, which
  [#499](https://github.com/DominicBurkart/marigold/issues/499) rejects.
  So the gap stays.
- `scan` (#502, S1) changes the output only: `range(0, 10000).scan(initial,
  advance).map(energy)` returns the energy after every step. The counter
  and the loop in `advance` remain. See "Departures from the task".
- A `struct` with an `f64` field does not compile
  ([#519](https://github.com/DominicBurkart/marigold/issues/519)). `Body`
  holds each of its seven numbers as the bit pattern of an `f64` in a `u64`
  field, and `body`, `position`, `velocity` and `mass` convert. With #519
  fixed the fields are `f64` and those four functions go.
- The state is `[Body; 5]`, a bare array, because a `struct` field cannot
  be an array
  ([#499](https://github.com/DominicBurkart/marigold/issues/499), E8).

## Departures from the task

The task prints the energy at the start and at the end. This program
returns the end only, and the test calls `energy(initial())` for the
start. The method is the task's.

## Constants

The description page gives the method by pointing at one of the site's
programs. The time step, the 28 starting numbers (three coordinates, three
daily velocities and a mass for each of four planets), the solar mass
(4 pi squared) and the 365.24 days of a year are those of the site's
n-body programs. They were written from memory. No program page was
opened to copy or to compare them, so what validates them is the
published output alone:

- With these constants the program gives both published energies to nine
  decimals, -0.169075164 at the start and -0.169087605 after 1,000 steps.
- That fixes each number only in part.
  `published_energies_do_not_reach_the_last_digits_of_any_constant`
  changes one number at a time in the test's own copy of the computation.
  A change in the last place of the `f64`, or a relative change of 1e-9,
  leaves both published energies as they are, for every one of the 28. The
  largest relative change that goes unnoticed differs by number: the
  energies fix 8 significant digits of the best-determined ones (x, vy
  and the mass of Jupiter, x and vy of Saturn) and only 2 or 3 of the
  worst (z and vz of the two outer planets). The test pins the count for
  each.
- So every digit beyond those is UNVERIFIED, and so is each constant's
  agreement with the site's program pages. Someone allowed to read those
  pages should compare the 28 numbers once; see "Program pages" in the
  README.

The unpublished research notes for #503 name the page the description
means as
[n-body Java #2](https://benchmarksgame-team.pages.debian.net/benchmarksgame/program/nbody-javavm-2.html),
contributed by Mark C. Lewis and modified slightly by Chad Whipkey. The
description page itself links an address ending `nbody-java-2.html`.
Neither was opened here; the address and the credit are UNVERIFIED. The
site's programs are under its Revised BSD licence, which is in
`LICENSE-BSD-3-Clause` in this directory. This program is meant to
implement the method of that program as remembered: its integrator,
constants and order of updates. It is covered by the notice, and the
README lists the file.

The test file writes the constants with 18 significant digits. Clippy
rejects a float literal with more digits than an `f64` holds, so the
program writes the shortest literal that gives the same `f64`, and the
test checks that the program starts from the same numbers.

## Instance

The steps are generated by the stream. There is no input file. The site
publishes the two energies for 1,000 steps; 10,000 steps are run to reach
the item count a bench needs.

## Tests

`tests/n_body.rs`.

- `energies_at_the_start_and_after_1000_steps_are_the_published_ones` folds
  the program's `advance` over 1,000 steps and compares the energies, to
  nine decimals, with the two the site publishes, -0.169075164 and
  -0.169087605
  (<https://benchmarksgame-team.pages.debian.net/benchmarksgame/download/nbody-output.txt>).
- The oracle keeps positions, velocities and masses in separate vectors. It
  computes each body's acceleration as a sum over all the other bodies,
  where the program visits each pair once and updates both ends.
  `one_step_matches_accelerations_summed_per_body` compares the states over
  200 steps, and `a_step_matches_the_reference_from_random_states` after
  one step from random states, from a fixed seed.
- `stepping_back_recovers_the_start` runs the program for 500 steps and
  then the oracle's inverse step 500 times: positions back by the
  velocities, then velocities back by the accelerations. It must arrive at
  the starting system. A step that moved positions before velocities, or
  with the old velocities, would not be undone by it.
- `momentum_stays_zero_and_energy_stays_close` checks, over 2,000 steps,
  that the total momentum stays zero and that the largest change of the
  energy from the start is between 0.00001 and 0.0001.
- `run_returns_the_energy_after_ten_thousand_steps` compares the run with
  the oracle after 10,000 steps.
- `two_bodies_at_rest_fall_towards_each_other` works one step of two bodies
  by hand.
- `start_is_the_documented_system_with_no_net_momentum`,
  `constants_are_the_documented_ones` and
  `a_body_keeps_the_seven_numbers_it_was_made_from` cover the start and the
  conversions.
- `step_count_is_exact_but_classes_are_constant_gap_issue_415` pins the
  analyzer's counts and classes, including the one item that leaves the
  fold.
- `pair_loop_in_a_function_is_not_counted_gap_issue_416` pins the gap: the
  analyzer's whole report for this program equals its report for a fold of
  the same length whose step does nothing.
- `published_energies_do_not_reach_the_last_digits_of_any_constant` is
  described under "Constants".

Tolerances, set 10 to 50 times above the largest difference seen, where
one was measured:

- State against the oracle over 200 steps, 1e-13 (seen 3.6e-15), and after
  one step from a random state, 1e-9, where two bodies may be as close
  as 1 unit of length and a mass as large as 40. The oracle sums
  accelerations per body where the program updates both ends of a pair,
  so the two round differently.
- Stepping back 500 steps, 1e-12 (seen 3.2e-14).
- Energy against the oracle, 1e-14 over 2,000 steps (seen 3.3e-16) and
  1e-13 after 10,000 (seen 1.9e-15).
- Total momentum, 1e-14 (seen 7.4e-16).
- Energy drift over 2,000 steps, between 1e-5 and 1e-4 (seen 6.6e-5).
  This is the method's own error, not rounding.
- The two-body case by hand, 1e-15: one rounding of numbers near 0.01.
- Where the program is compared with its own functions, or the start with
  the oracle's start, the comparison is exact.

## Bench

`n_body` in `benchmarks_game_bench` pushes 10,000 steps per run. Local
Criterion median on 2026-12-25: 0.83 ms per run, 83 ns per step (`cargo
bench -p benchmarks_game --bench benchmarks_game_bench --features tokio,io`,
AMD Ryzen AI 7 350). The machine was running other jobs at a load average of
about 16, so read this as an upper bound. A step is ten pairs of bodies and
a copy of the 280-byte state
([#524](https://github.com/DominicBurkart/marigold/issues/524)). This is not
a Benchmarks Game measurement: the site measures 50,000,000 steps on its own
machine.

## Mutants

Each of the 17 mutants was applied to the program, run with the command
below under `timeout 120` and restored by writing the file again. Every run
rebuilt the crate. Run on 2026-12-25. All were killed, on a suite whose
random tests have fixed seeds. After each killed mutant are the tests that
failed.

```sh
timeout 120 cargo test -p benchmarks_game --all-features --no-fail-fast \
    --test n_body
```

- time step 0.02: `a_step_matches_the_reference_from_random_states`,
  `constants_are_the_documented_ones`,
  `energies_at_the_start_and_after_1000_steps_are_the_published_ones`,
  `momentum_stays_zero_and_energy_stays_close`,
  `one_step_matches_accelerations_summed_per_body`,
  `run_returns_the_energy_after_ten_thousand_steps`,
  `stepping_back_recovers_the_start`,
  `two_bodies_at_rest_fall_towards_each_other`
- first body of a pair is pushed away:
  `a_step_matches_the_reference_from_random_states`,
  `energies_at_the_start_and_after_1000_steps_are_the_published_ones`,
  `momentum_stays_zero_and_energy_stays_close`,
  `one_step_matches_accelerations_summed_per_body`,
  `run_returns_the_energy_after_ten_thousand_steps`,
  `stepping_back_recovers_the_start`,
  `two_bodies_at_rest_fall_towards_each_other`
- pull divided by the squared distance only:
  `a_step_matches_the_reference_from_random_states`,
  `energies_at_the_start_and_after_1000_steps_are_the_published_ones`,
  `momentum_stays_zero_and_energy_stays_close`,
  `one_step_matches_accelerations_summed_per_body`,
  `run_returns_the_energy_after_ten_thousand_steps`,
  `stepping_back_recovers_the_start`,
  `two_bodies_at_rest_fall_towards_each_other`
- position moved with the old velocity:
  `a_step_matches_the_reference_from_random_states`,
  `energies_at_the_start_and_after_1000_steps_are_the_published_ones`,
  `momentum_stays_zero_and_energy_stays_close`,
  `one_step_matches_accelerations_summed_per_body`,
  `run_returns_the_energy_after_ten_thousand_steps`,
  `stepping_back_recovers_the_start`,
  `two_bodies_at_rest_fall_towards_each_other`
- a pair skipped: `a_step_matches_the_reference_from_random_states`,
  `energies_at_the_start_and_after_1000_steps_are_the_published_ones`,
  `momentum_stays_zero_and_energy_stays_close`,
  `one_step_matches_accelerations_summed_per_body`,
  `run_returns_the_energy_after_ten_thousand_steps`,
  `stepping_back_recovers_the_start`,
  `two_bodies_at_rest_fall_towards_each_other`
- potential energy added: `a_step_matches_the_reference_from_random_states`,
  `energies_at_the_start_and_after_1000_steps_are_the_published_ones`,
  `momentum_stays_zero_and_energy_stays_close`,
  `run_returns_the_energy_after_ten_thousand_steps`,
  `two_bodies_at_rest_fall_towards_each_other`
- kinetic energy doubled: `a_step_matches_the_reference_from_random_states`,
  `energies_at_the_start_and_after_1000_steps_are_the_published_ones`,
  `momentum_stays_zero_and_energy_stays_close`,
  `run_returns_the_energy_after_ten_thousand_steps`
- sun's velocity not negated:
  `energies_at_the_start_and_after_1000_steps_are_the_published_ones`,
  `momentum_stays_zero_and_energy_stays_close`,
  `one_step_matches_accelerations_summed_per_body`,
  `run_returns_the_energy_after_ten_thousand_steps`,
  `start_is_the_documented_system_with_no_net_momentum`,
  `stepping_back_recovers_the_start`
- 365.25 days per year: `constants_are_the_documented_ones`,
  `energies_at_the_start_and_after_1000_steps_are_the_published_ones`,
  `one_step_matches_accelerations_summed_per_body`,
  `run_returns_the_energy_after_ten_thousand_steps`,
  `start_is_the_documented_system_with_no_net_momentum`,
  `stepping_back_recovers_the_start`
- `range(0, 9999)`: `pair_loop_in_a_function_is_not_counted_gap_issue_416`,
  `run_returns_the_energy_after_ten_thousand_steps`,
  `step_count_is_exact_but_classes_are_constant_gap_issue_415`
- second body pulled by its own mass:
  `a_step_matches_the_reference_from_random_states`,
  `energies_at_the_start_and_after_1000_steps_are_the_published_ones`,
  `momentum_stays_zero_and_energy_stays_close`,
  `one_step_matches_accelerations_summed_per_body`,
  `run_returns_the_energy_after_ten_thousand_steps`,
  `stepping_back_recovers_the_start`,
  `two_bodies_at_rest_fall_towards_each_other`
- last digit of one coordinate changed:
  `start_is_the_documented_system_with_no_net_momentum`
- mass not carried to the next state:
  `energies_at_the_start_and_after_1000_steps_are_the_published_ones`,
  `momentum_stays_zero_and_energy_stays_close`,
  `one_step_matches_accelerations_summed_per_body`,
  `run_returns_the_energy_after_ten_thousand_steps`,
  `stepping_back_recovers_the_start`,
  `two_bodies_at_rest_fall_towards_each_other`
- Sun's offset omits z momentum:
  `energies_at_the_start_and_after_1000_steps_are_the_published_ones`,
  `momentum_stays_zero_and_energy_stays_close`,
  `one_step_matches_accelerations_summed_per_body`,
  `run_returns_the_energy_after_ten_thousand_steps`,
  `start_is_the_documented_system_with_no_net_momentum`,
  `stepping_back_recovers_the_start`
- `squared + 1e-10` under the root in the pull:
  `one_step_matches_accelerations_summed_per_body`,
  `stepping_back_recovers_the_start`,
  `two_bodies_at_rest_fall_towards_each_other`
- `squared + 1e-12` in the potential energy:
  `two_bodies_at_rest_fall_towards_each_other`
- potential pairs start at `first + 2`:
  `a_step_matches_the_reference_from_random_states`,
  `energies_at_the_start_and_after_1000_steps_are_the_published_ones`,
  `momentum_stays_zero_and_energy_stays_close`,
  `run_returns_the_energy_after_ten_thousand_steps`,
  `two_bodies_at_rest_fall_towards_each_other`

## Missing abstractions

- `repeat` (#502, "Not proposed"), with `cross` and `fold_by` (#502, S9
  and S2), as above.
- `scan`, as above
  ([#502](https://github.com/DominicBurkart/marigold/issues/502), S1).
- `f64` fields
  ([#519](https://github.com/DominicBurkart/marigold/issues/519)) and array
  fields ([#499](https://github.com/DominicBurkart/marigold/issues/499),
  E8), as above.
- A size the program can name (#499, E10), so that the analyzer reports
  O(n) in the number of steps where it reports a constant.
