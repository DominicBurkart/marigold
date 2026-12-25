# reno_congestion_window

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: gap report. The window has a state after every event, and the
  program returns only the state after the last one. `scan`
  ([#502](https://github.com/DominicBurkart/marigold/issues/502) S1)
  would return every state.
- Source: [RFC 5681](https://doi.org/10.17487/RFC5681), "TCP congestion
  control", section 3.1 (slow start and congestion avoidance, equations 2 to
  4, and the reaction to a timeout) and section 3.2 (fast retransmit and
  fast recovery, steps 1 to 6). See also
  [TCP congestion control][wikipedia].
- Computes: the congestion window (`cwnd`) and the slow start threshold
  (`ssthresh`) of a TCP sender after the events in
  `programs/reno_congestion_window/events.csv`.
- Output: one item, a `Window`, the state after the last event.
- Canonical: n events in, one state out, O(n) time, O(1) space.
- Analyzer, with the input bound to `n`: `$n` items in, 1 after the fold,
  time class `O(n)`, space class `O(1)`. It matches.

## Program

```text
read_file("events.csv", csv, struct=Event)
    .ok_or_panic()
    .fold(initial_window, react)
    .return
```

One item is one event at the sender: an acknowledgement of new data, a
duplicate acknowledgement or a retransmission timeout. A duplicate and a
timeout carry the flight size, the bytes sent and not yet acknowledged.

The fold state is a `Window` with five fields: `cwnd`; `ssthresh`;
`duplicate_acks`, which counts duplicates up to three and stays at three
during fast recovery; `recovering`, true during fast recovery; and
`timed_out`, true from a timeout until new data is acknowledged. `react`
applies one transition:

- `on_new_ack`. Below the threshold the window grows by the bytes
  acknowledged, at most one segment (equation 2). Otherwise it grows by one
  segment squared over the window, at least one byte (equation 3 and its
  implementation note). In fast recovery it is set back to the threshold
  (step 6).
- `on_duplicate_ack`. The first two change nothing but the count (step 1).
  The third sets the threshold to half the flight size, at least two
  segments (equation 4), and the window to the threshold plus three
  segments (steps 2 and 3). Each further one adds a segment (step 4).
- `on_timeout`. The threshold is set by equation 4 and the window to the
  loss window, one segment. A second timeout before any new data is acknowledged leaves the
  threshold alone.

The segment size is 1,460 bytes, so the initial window is three segments
(the middle case of the three in section 3.1). The initial threshold is the
largest `u32`.

## Scope and choices

The program is the window arithmetic of the sender. It sends nothing, so it
does not retransmit, does not apply limited transmit (the sending half of
step 1) and has no SACK. The flight size is a column of the data.

Where the RFC leaves a choice, the program takes these:

- When the window equals the threshold, congestion avoidance is used.
- Congestion avoidance uses equation 3 on every acknowledgement, not the
  byte counting that the RFC recommends, which needs one more state field.
- The RFC holds the threshold when the segment that timed out had already
  been retransmitted by the timer. The data has no segment identity, so the
  program holds it for a timeout that follows a timeout with no
  acknowledgement of new data between them.
- Duplicate acknowledgements after a timeout are counted like any others,
  from 0, and the third starts fast recovery and sets the threshold by
  equation 4. The last paragraph of section 3.1 says the RFC does not
  specify this case. Such a fast recovery acknowledges no new data, so a
  timeout that follows it leaves in place the threshold that the third
  duplicate set.

`cwnd` is a `u32` and nothing caps it. About 2.9 million duplicates in a
row in fast recovery, or as many full-sized acknowledgements before the
first loss, overflow it: the addition panics in a debug build and wraps in
a release build. The RFC allows a sender to
limit the inflation in fast recovery (the first note under step 4); the
program does not.

## Instance

`events.csv` has the columns `kind`, `acked_bytes` and `flight_size` and
10,000 rows. `kind` is read into the `enum` `Kind` from the strings
`new_ack`, `duplicate_ack` and `timeout`. `generated_events` in the test
writes runs of events from a fixed seed: runs of 1 to 30 acknowledgements of
one segment, two segments or part of one; runs of 1 to 7 duplicates; and
single or double timeouts. It is not a simulation of a connection: the
flight size is drawn at random, between 1 and 41 segments.

## Tests

`tests/reno_congestion_window.rs`. The test file holds its own segment
size, and `segment_size_is_the_documented_one` asserts that the program's
`smss` returns the same.

Three checks are built in three ways.

- Hand-worked traces. `hand_worked_traces` lists six short runs of events.
  Each step carries the state we derived by hand from the RFC, as literal
  byte counts, and the section, equation or step of RFC 5681 that fixes it.
  `every_step_of_the_hand_worked_traces_gives_the_state_derived_from_rfc_5681`
  runs the program on every prefix of every trace and compares all five
  fields of the state. Nothing in these expected values is computed, so
  they do not share code or structure with the program.
- Rules. `broken_rule` takes a list of events and the state after each, and
  returns the first rule of the RFC that a step breaks: `cwnd` at least the
  loss window and exactly the loss window after a timeout; `ssthresh` at
  least two segments, changed only by a loss, and then to equation 4;
  growth of exactly the bytes acknowledged, at most a segment, while `cwnd`
  is below `ssthresh`; growth by equation 3 otherwise; no change on the
  first two duplicates; `ssthresh` plus three segments on the third; one
  segment per further duplicate; `cwnd` equal to `ssthresh` when recovery
  ends; and fast recovery lasting from the third duplicate in a row to the
  next event of another kind.
  `random_events_break_no_rule_of_rfc_5681` checks every step of random
  runs of 0 to 40 events, and
  `the_first_events_of_the_instance_break_no_rule` the first 400 events of
  the instance.
- A sender that tracks sequence numbers, `SequenceSender`. It keeps the
  lowest unacknowledged sequence number, the number of duplicates of it,
  and the set of sequence numbers the timer has resent. It reads fast
  recovery off the duplicate count, computes the inflated window in one
  step as `ssthresh` plus the count in segments, and holds the threshold
  when the timer fires for a sequence number already in the set. It works
  in `u64`.
  `window_after_the_instance_matches_the_sequence_number_sender` compares
  the state after the whole instance.
  `prefixes_spread_over_the_instance_match_the_sequence_number_sender`
  compares the state after every 23rd event and after every timeout, more
  than 450 prefixes.
  `matches_the_sequence_number_sender_after_every_random_event` compares
  after every event of random runs.

`hand_worked_traces_break_no_rule_and_match_the_sequence_number_sender`
holds the rules and the sender to the hand-worked states, so a mistake in
either shows up there and not only against the program.

The other tests:

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator in this file writes.
- Sixteen tests work one rule each by hand, from
  `starts_with_three_segments_and_no_threshold` to
  `timeout_ends_fast_recovery`.
  `the_duplicate_count_stays_at_three_during_fast_recovery` pins the
  returned count, and
  `duplicate_acks_between_two_timeouts_do_not_release_the_threshold` the
  case of a timeout, three duplicates and a second timeout.
- `folds_n_events_into_one_window_in_linear_time` asserts the analyzer's
  counts and classes.

Both random tests draw from a fixed seed. The RFC has no test vectors, and
none is pinned.

### What the tests cannot check

The four choices under "Scope and choices" are places where the RFC allows
more than one behaviour or specifies none. We wrote the hand-worked traces,
the rules and the sequence-number sender, and they take the same choices as
the program. The tests therefore show that the program does what this page
says, not that these choices are the only correct ones. A sender that used
slow start at `cwnd == ssthresh`, byte counting in congestion avoidance, or
another treatment of duplicates after a timeout would also follow RFC 5681
and would fail these tests.

Three of the four are readings of the RFC. The fourth, the hold rule, is an
approximation forced by the data: there are no segments, so "the segment
the timer already resent" is taken to be "no new data acknowledged since
the last timeout". The rules are silent on it: they accept a timeout that
keeps the threshold and one that sets it by equation 4. Only the
hand-worked traces, the sequence-number sender and two of the sixteen
tests, `a_repeated_timeout_holds_the_threshold_until_new_data_is_acknowledged`
and `duplicate_acks_between_two_timeouts_do_not_release_the_threshold`,
check it. The sequence-number sender makes the same assumption when it
turns a new acknowledgement into an advance of the lowest unacknowledged
number.

## Bench

`reno_congestion_window` in `rfc_series_bench` pushes 10,000 events per run. Local
Criterion median on 2026-12-25: 1.27 ms per run, 127 ns per event (`cargo
bench -p rfc_series --bench rfc_series_bench --features tokio,io`, AMD
Ryzen AI 7 350). The machine was running other jobs at a load average of
10 to 12, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored
by writing the file again. Every run rebuilt the crate. All were killed.
After each mutant are the tests that failed.

```sh
cargo test -p rfc_series --all-features --no-fail-fast \
    --test reno_congestion_window
```

- slow start at cwnd == ssthresh:
  `congestion_avoidance_adds_a_segment_squared_over_the_window`,
  `congestion_avoidance_adds_at_least_one_byte`,
  `every_step_of_the_hand_worked_traces_gives_the_state_derived_from_rfc_5681`,
  `matches_the_sequence_number_sender_after_every_random_event`,
  `prefixes_spread_over_the_instance_match_the_sequence_number_sender`,
  `random_events_break_no_rule_of_rfc_5681`,
  `the_first_events_of_the_instance_break_no_rule`,
  `window_after_the_instance_matches_the_sequence_number_sender`
- slow start ignores bytes acknowledged:
  `every_step_of_the_hand_worked_traces_gives_the_state_derived_from_rfc_5681`,
  `matches_the_sequence_number_sender_after_every_random_event`,
  `prefixes_spread_over_the_instance_match_the_sequence_number_sender`,
  `random_events_break_no_rule_of_rfc_5681`,
  `slow_start_adds_no_more_than_the_bytes_acknowledged`,
  `the_first_events_of_the_instance_break_no_rule`
- no one-byte minimum: `congestion_avoidance_adds_at_least_one_byte`,
  `every_step_of_the_hand_worked_traces_gives_the_state_derived_from_rfc_5681`
- fast retransmit on the fourth duplicate:
  `congestion_avoidance_adds_a_segment_squared_over_the_window`,
  `congestion_avoidance_adds_at_least_one_byte`,
  `duplicate_acks_between_two_timeouts_do_not_release_the_threshold`,
  `each_further_duplicate_ack_inflates_by_one_segment_and_a_new_ack_deflates`,
  `every_step_of_the_hand_worked_traces_gives_the_state_derived_from_rfc_5681`,
  `matches_the_sequence_number_sender_after_every_random_event`,
  `prefixes_spread_over_the_instance_match_the_sequence_number_sender`,
  `random_events_break_no_rule_of_rfc_5681`,
  `the_duplicate_count_stays_at_three_during_fast_recovery`,
  `the_first_events_of_the_instance_break_no_rule`,
  `third_duplicate_ack_halves_the_flight_and_inflates_by_three_segments`,
  `threshold_is_never_below_two_segments`,
  `window_after_the_instance_matches_the_sequence_number_sender`
- inflate by two segments:
  `each_further_duplicate_ack_inflates_by_one_segment_and_a_new_ack_deflates`,
  `every_step_of_the_hand_worked_traces_gives_the_state_derived_from_rfc_5681`,
  `matches_the_sequence_number_sender_after_every_random_event`,
  `prefixes_spread_over_the_instance_match_the_sequence_number_sender`,
  `random_events_break_no_rule_of_rfc_5681`,
  `the_first_events_of_the_instance_break_no_rule`,
  `third_duplicate_ack_halves_the_flight_and_inflates_by_three_segments`
- no two-segment floor:
  `every_step_of_the_hand_worked_traces_gives_the_state_derived_from_rfc_5681`,
  `matches_the_sequence_number_sender_after_every_random_event`,
  `prefixes_spread_over_the_instance_match_the_sequence_number_sender`,
  `random_events_break_no_rule_of_rfc_5681`,
  `threshold_is_never_below_two_segments`
- repeated timeout lowers ssthresh:
  `a_repeated_timeout_holds_the_threshold_until_new_data_is_acknowledged`,
  `duplicate_acks_between_two_timeouts_do_not_release_the_threshold`,
  `every_step_of_the_hand_worked_traces_gives_the_state_derived_from_rfc_5681`,
  `matches_the_sequence_number_sender_after_every_random_event`,
  `prefixes_spread_over_the_instance_match_the_sequence_number_sender`
- timeout restarts at three segments:
  `duplicate_acks_between_two_timeouts_do_not_release_the_threshold`,
  `every_step_of_the_hand_worked_traces_gives_the_state_derived_from_rfc_5681`,
  `matches_the_sequence_number_sender_after_every_random_event`,
  `prefixes_spread_over_the_instance_match_the_sequence_number_sender`,
  `random_events_break_no_rule_of_rfc_5681`, `timeout_ends_fast_recovery`,
  `timeout_restarts_from_one_segment_with_half_the_flight_as_threshold`
- no deflation: `congestion_avoidance_adds_a_segment_squared_over_the_window`,
  `congestion_avoidance_adds_at_least_one_byte`,
  `each_further_duplicate_ack_inflates_by_one_segment_and_a_new_ack_deflates`,
  `every_step_of_the_hand_worked_traces_gives_the_state_derived_from_rfc_5681`,
  `matches_the_sequence_number_sender_after_every_random_event`,
  `prefixes_spread_over_the_instance_match_the_sequence_number_sender`,
  `random_events_break_no_rule_of_rfc_5681`,
  `the_first_events_of_the_instance_break_no_rule`,
  `window_after_the_instance_matches_the_sequence_number_sender`
- new ack keeps timed_out:
  `a_repeated_timeout_holds_the_threshold_until_new_data_is_acknowledged`,
  `every_step_of_the_hand_worked_traces_gives_the_state_derived_from_rfc_5681`,
  `matches_the_sequence_number_sender_after_every_random_event`,
  `prefixes_spread_over_the_instance_match_the_sequence_number_sender`,
  `window_after_the_instance_matches_the_sequence_number_sender`
- no inflation in recovery:
  `each_further_duplicate_ack_inflates_by_one_segment_and_a_new_ack_deflates`,
  `every_step_of_the_hand_worked_traces_gives_the_state_derived_from_rfc_5681`,
  `matches_the_sequence_number_sender_after_every_random_event`,
  `prefixes_spread_over_the_instance_match_the_sequence_number_sender`,
  `random_events_break_no_rule_of_rfc_5681`,
  `the_first_events_of_the_instance_break_no_rule`
- new ack keeps the duplicate count: `a_new_ack_resets_the_duplicate_count`,
  `each_further_duplicate_ack_inflates_by_one_segment_and_a_new_ack_deflates`,
  `every_step_of_the_hand_worked_traces_gives_the_state_derived_from_rfc_5681`,
  `matches_the_sequence_number_sender_after_every_random_event`,
  `prefixes_spread_over_the_instance_match_the_sequence_number_sender`,
  `random_events_break_no_rule_of_rfc_5681`,
  `the_first_events_of_the_instance_break_no_rule`,
  `window_after_the_instance_matches_the_sequence_number_sender`
- third duplicate clears timed_out:
  `duplicate_acks_between_two_timeouts_do_not_release_the_threshold`,
  `every_step_of_the_hand_worked_traces_gives_the_state_derived_from_rfc_5681`,
  `matches_the_sequence_number_sender_after_every_random_event`,
  `prefixes_spread_over_the_instance_match_the_sequence_number_sender`
- duplicate count 0 on entering recovery:
  `every_step_of_the_hand_worked_traces_gives_the_state_derived_from_rfc_5681`,
  `matches_the_sequence_number_sender_after_every_random_event`,
  `prefixes_spread_over_the_instance_match_the_sequence_number_sender`,
  `the_duplicate_count_stays_at_three_during_fast_recovery`
- timeout keeps the duplicate count:
  `every_step_of_the_hand_worked_traces_gives_the_state_derived_from_rfc_5681`,
  `matches_the_sequence_number_sender_after_every_random_event`,
  `prefixes_spread_over_the_instance_match_the_sequence_number_sender`,
  `random_events_break_no_rule_of_rfc_5681`, `timeout_ends_fast_recovery`

## Missing abstractions

- The familiar picture of this algorithm is the window after every event.
  `fold` returns only the last state. `scan`
  ([#502](https://github.com/DominicBurkart/marigold/issues/502), S1) would
  return all of them with the same two functions.
- One window per connection needs a fold per key (#502, S2).

[wikipedia]: https://en.wikipedia.org/wiki/TCP_congestion_control
