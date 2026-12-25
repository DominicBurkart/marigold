# single_rate_three_color_marker

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: gap report. The meter gives every packet a colour, and the
  program returns only the three counts and the final buckets. `scan`
  ([#502](https://github.com/DominicBurkart/marigold/issues/502) S1)
  would return every state.
- Source: [RFC 2697](https://doi.org/10.17487/RFC2697), "A single rate
  three color marker", section 3 (metering), colour-blind mode. See also
  [Token bucket](https://en.wikipedia.org/wiki/Token_bucket).
- Computes: how many of the packets in
  `programs/single_rate_three_color_marker/packets.csv` a meter with two
  token buckets marks green, yellow and red.
- Output: one item, a `Meter`: the three counts and the tokens left in each
  bucket after the last packet.
- Canonical: n packets in, one state out, O(n) time, O(1) space.
- Analyzer, with the input bound to `n`: `$n` items in, 1 after the fold,
  time class `O(n)`, space class `O(1)`. It matches.

## Program

```text
read_file("packets.csv", csv, struct=Packet)
    .ok_or_panic()
    .fold(full_buckets, meter_packet)
    .return
```

One item is one packet: its arrival time and its size. The meter has a
committed bucket and an excess bucket, which start full. Tokens arrive at
the committed information rate, one at a time; each goes to the committed
bucket if that has room, else to the excess bucket if that has room, else
nowhere. A packet is green if the committed bucket holds at least its size
in tokens, which it then spends; else yellow on the same test against the
excess bucket; else red, spending nothing.

`meter_packet` handles one packet in two steps. `refill` adds the tokens
that arrived since the previous packet: all that fit go to the committed
bucket and the rest, as far as they fit, to the excess bucket. That is what
adding them one at a time gives, because nothing is spent between two
packets. `mark` chooses the colour.

The rate is 125,000 bytes per second, the committed burst size 4,000 bytes
and the excess burst size 8,000 bytes. They are constants, written as
functions in the program.

## Choices

- A token arrives every 8 µs and arrival times are in microseconds, so the
  time since the last packet is not always a whole number of tokens.
  `partial_token` carries the remainder, in millionths of a token, to the
  next packet. No token is lost or invented.
- A token that arrives at the same instant as a packet counts for that
  packet.
- Only the colour-blind mode is implemented. The colour-aware mode needs a
  colour column.
- Packets must be in arrival order. An earlier time after a later one makes
  the subtraction in `refill` overflow, which panics in a debug build and
  wraps in a release build.

## Instance

`packets.csv` has the columns `arrival_micros` and `size_bytes` and 10,000
rows, written by `generated_packets` from a fixed seed. Sizes are 64 to
1,500 bytes. Most gaps are under 5 ms, about a quarter are zero and one in
ten is an idle period of 40 to 200 ms, which lets the excess bucket refill.
Each colour is given to at least 500 packets.

## Tests

`tests/single_rate_three_color_marker.rs`. The test file holds its own
copies of the rate and the two burst sizes. The oracle uses those, and
`rate_and_burst_sizes_are_the_documented_ones` asserts that the program's
three functions return the same values.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator in this file writes.
- The oracle follows the definition literally: it steps through every token
  arrival up to each packet, millions of them for the instance, and adds
  one token at a time. It has no remainder to carry.
- `meter_after_the_instance_matches_the_tick_by_tick_meter` compares the
  program with the oracle on the instance, and
  `every_prefix_of_the_first_packets_matches_the_tick_by_tick_meter` on each
  of its first 201 prefixes.
- `green_volume_of_the_tick_by_tick_meter_stays_within_burst_plus_rate`
  checks the oracle itself against the bound that follows from the
  definition: the green bytes cannot exceed the committed burst size plus
  the tokens earned.
- Seven tests work one rule each by hand, from
  `tokens_arrive_at_exactly_125_000_a_second` to
  `neither_bucket_grows_past_its_burst_size`. The first empties both
  buckets and sends packets 1 µs before and exactly when enough tokens have
  arrived, after two different waits, so a rate one byte per second higher or lower
  changes a colour.
- `matches_the_tick_by_tick_meter_on_random_packets` runs the program on
  random inputs of 0 to 40 packets with `run_in`, from a fixed seed,
  including packets larger than either bucket.
- `folds_n_packets_into_one_meter_in_linear_time` asserts the analyzer's
  counts and classes.

The RFC has no test vectors, and none is pinned.

## Bench

`single_rate_three_color_marker` in `rfc_series_bench` pushes 10,000 packets per run. Local
Criterion median on 2026-12-25: 1.19 ms per run, 119 ns per packet (`cargo
bench -p rfc_series --bench rfc_series_bench --features tokio,io`, AMD
Ryzen AI 7 350). The machine was running other jobs at a load average of
10 to 12, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored
by writing the file again. Every run rebuilt the crate. All were killed.
After each mutant are the tests that failed.

```sh
cargo test -p rfc_series --all-features --no-fail-fast \
    --test single_rate_three_color_marker
```

- green needs more than B tokens:
  `matches_the_tick_by_tick_meter_on_random_packets`,
  `meter_after_the_instance_matches_the_tick_by_tick_meter`,
  `one_token_arrives_every_eight_microseconds`,
  `the_committed_bucket_fills_before_the_excess_bucket`,
  `tokens_arrive_at_exactly_125_000_a_second`
- yellow needs more than B tokens:
  `the_committed_bucket_fills_before_the_excess_bucket`,
  `tokens_arrive_at_exactly_125_000_a_second`
- fraction of a token dropped:
  `every_prefix_of_the_first_packets_matches_the_tick_by_tick_meter`,
  `matches_the_tick_by_tick_meter_on_random_packets`,
  `meter_after_the_instance_matches_the_tick_by_tick_meter`,
  `one_token_arrives_every_eight_microseconds`
- excess bucket refilled with all tokens:
  `every_prefix_of_the_first_packets_matches_the_tick_by_tick_meter`,
  `matches_the_tick_by_tick_meter_on_random_packets`,
  `meter_after_the_instance_matches_the_tick_by_tick_meter`,
  `the_committed_bucket_fills_before_the_excess_bucket`,
  `tokens_arrive_at_exactly_125_000_a_second`
- mark before refill:
  `every_prefix_of_the_first_packets_matches_the_tick_by_tick_meter`,
  `matches_the_tick_by_tick_meter_on_random_packets`,
  `meter_after_the_instance_matches_the_tick_by_tick_meter`,
  `neither_bucket_grows_past_its_burst_size`,
  `one_token_arrives_every_eight_microseconds`,
  `the_committed_bucket_fills_before_the_excess_bucket`,
  `tokens_arrive_at_exactly_125_000_a_second`
- green counted as yellow:
  `a_packet_needs_the_whole_of_its_size_in_one_bucket`,
  `both_buckets_start_full`,
  `every_prefix_of_the_first_packets_matches_the_tick_by_tick_meter`,
  `matches_the_tick_by_tick_meter_on_random_packets`,
  `meter_after_the_instance_matches_the_tick_by_tick_meter`,
  `one_token_arrives_every_eight_microseconds`,
  `tokens_arrive_at_exactly_125_000_a_second`
- yellow spends committed tokens:
  `a_packet_needs_the_whole_of_its_size_in_one_bucket`,
  `both_buckets_start_full`,
  `every_prefix_of_the_first_packets_matches_the_tick_by_tick_meter`,
  `matches_the_tick_by_tick_meter_on_random_packets`,
  `meter_after_the_instance_matches_the_tick_by_tick_meter`,
  `one_token_arrives_every_eight_microseconds`,
  `the_committed_bucket_fills_before_the_excess_bucket`,
  `tokens_arrive_at_exactly_125_000_a_second`
- excess bucket starts empty:
  `a_packet_needs_the_whole_of_its_size_in_one_bucket`,
  `a_red_packet_takes_no_tokens`, `both_buckets_start_full`,
  `every_prefix_of_the_first_packets_matches_the_tick_by_tick_meter`,
  `matches_the_tick_by_tick_meter_on_random_packets`,
  `meter_after_the_instance_matches_the_tick_by_tick_meter`,
  `one_token_arrives_every_eight_microseconds`,
  `tokens_arrive_at_exactly_125_000_a_second`
- rate 125,001:
  `every_prefix_of_the_first_packets_matches_the_tick_by_tick_meter`,
  `matches_the_tick_by_tick_meter_on_random_packets`,
  `meter_after_the_instance_matches_the_tick_by_tick_meter`,
  `rate_and_burst_sizes_are_the_documented_ones`,
  `tokens_arrive_at_exactly_125_000_a_second`
- rate 124,999:
  `every_prefix_of_the_first_packets_matches_the_tick_by_tick_meter`,
  `matches_the_tick_by_tick_meter_on_random_packets`,
  `meter_after_the_instance_matches_the_tick_by_tick_meter`,
  `one_token_arrives_every_eight_microseconds`,
  `rate_and_burst_sizes_are_the_documented_ones`,
  `the_committed_bucket_fills_before_the_excess_bucket`,
  `tokens_arrive_at_exactly_125_000_a_second`

## Missing abstractions

- A marker emits each packet with its colour. `fold` returns only the last
  state, so the program returns counts. `scan`
  ([#502](https://github.com/DominicBurkart/marigold/issues/502), S1)
  followed by a `map` would return the colours.
- One meter per flow needs a fold per key (#502, S2). Its space would be
  one meter per flow, a bound in a parameter that the analyzer cannot state
  today ([#501](https://github.com/DominicBurkart/marigold/issues/501)).
  This program has one meter, so its O(1) is the canonical figure.
