# slip_encode

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround.
  [#502](https://github.com/DominicBurkart/marigold/issues/502) S6
  (`chain`) would supply the closing END that the program omits. The
  escape needs a stage that turns one item into one or two. S5 (`flatten`)
  of the same issue, followed by `filter_map`, covers it.
- Source: [RFC 1055](https://doi.org/10.17487/RFC1055), "Nonstandard for
  transmission of IP datagrams over serial lines: SLIP", the section
  "Protocol". See also
  [SLIP](https://en.wikipedia.org/wiki/Serial_Line_Internet_Protocol).
- Computes: what a SLIP sender puts on the line for the packet whose octets
  are in `programs/slip_encode/octets.csv`, short of the END octet that
  closes the frame.
- Output: one `Sent` per octet of the packet, in order. A `Sent` holds one
  or two octets and says how many.
- Canonical: n octets in, between n + 1 and 2n + 1 octets out, O(n) time,
  O(1) space.
- Analyzer, with the input bound to `n`: `$n` items at every stage, time
  class `O(n)`, space class `O(1)`. The time and space match. The count is
  of `Sent` items, not of octets on the line: see "Workaround".

## Program

```text
read_file("octets.csv", csv, struct=Octet)
    .ok_or_panic()
    .map(escape)
    .return
```

One item is one octet of the packet. The protocol has two special octets,
END (192) and ESC (219). `escape` sends an octet equal to END as ESC then
220, an octet equal to ESC as ESC then 221, and every other octet as
itself. After the last octet of the packet a sender transmits END. The
program does not: see "Workaround".

## Workaround

The protocol does two things that no stage expresses today.

- An octet becomes one or two octets. No stage turns one item into a
  number of items that depends on the item, so `escape` returns a
  fixed-size `Sent` with a `length` field, and the stream carries n of
  those where the line carries between n and 2n octets. With `flatten`
  (#502, S5) the stream would be `map(encode).flatten().filter_map(present)`,
  where `encode` returns `[Option<u8>; 2]` and `present` returns its
  argument: at most 2n octets, with no `length` field.
- END follows the last octet. No stage appends one stream to another in
  order (`select_all` interleaves), so the program does not send END. With
  S6, `chain(packet, end_marker)` would.

The test supplies both: it lays the `Sent` items out as octets and appends
END before handing them to a receiver.

The RFC also mentions sending END before the packet, to flush line noise.
The program follows the base protocol, which does not.

## Instance

`octets.csv` has one column, `value`, and 15,000 rows, written by
`generated_octets` from a fixed seed. One octet in ten is END, one in ten
ESC, and one in ten each of 220 and 221, which must pass unchanged.

## Tests

`tests/slip_encode.rs`.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator in this file writes.
- The oracle is the other half of the protocol, a receiver: it reads
  octets up to END and undoes the two escapes. It rejects an END inside the
  frame and an ESC followed by anything but 220 or 221.
- `a_receiver_recovers_the_instance_from_what_is_sent` checks that the
  receiver gets the packet back, and that the frame has one octet per
  packet octet, one more per special octet, and END.
- `the_two_special_octets_are_sent_as_two_octets` pins the mapping for the
  two special octets, their neighbours and the two escape codes.
- `an_empty_packet_sends_no_items` covers the empty input, and
  `special_octets_are_the_documented_ones` holds the program's END and ESC
  to the test file's own copies.
- `a_receiver_recovers_random_packets` runs the program on random packets
  of 0 to 80 octets with `run_in`, and checks the frame length against n +
  1 and 2n + 1.
- `frame_octet_count_is_reported_as_n_items_gap_issue_502`
  pins what the analyzer reports, `$n` items, where the canonical count is
  a range of octets. The name carries #502 because S5 of that issue is the
  missing stage.

## Bench

`slip_encode` in `rfc_series_bench` pushes 15,000 octets per run. Local
Criterion median on 2026-12-25: 2.27 ms per run, 151 ns per octet (`cargo
bench -p rfc_series --bench rfc_series_bench --features tokio,io`, AMD
Ryzen AI 7 350). The machine was running other jobs at a load average of
10 to 12, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored
by writing the file again. Every run rebuilt the crate. All were killed.
After each mutant are the tests that failed.

```sh
cargo test -p rfc_series --all-features --no-fail-fast \
    --test slip_encode
```

- END escaped as ESC: `a_receiver_recovers_random_packets`,
  `a_receiver_recovers_the_instance_from_what_is_sent`,
  `the_two_special_octets_are_sent_as_two_octets`
- ESC not escaped: `a_receiver_recovers_random_packets`,
  `a_receiver_recovers_the_instance_from_what_is_sent`,
  `the_two_special_octets_are_sent_as_two_octets`
- END is 193: `a_receiver_recovers_random_packets`,
  `a_receiver_recovers_the_instance_from_what_is_sent`,
  `special_octets_are_the_documented_ones`,
  `the_two_special_octets_are_sent_as_two_octets`
- escape length 1: `a_receiver_recovers_random_packets`,
  `a_receiver_recovers_the_instance_from_what_is_sent`,
  `the_two_special_octets_are_sent_as_two_octets`
- plain octet replaced: `a_receiver_recovers_random_packets`,
  `a_receiver_recovers_the_instance_from_what_is_sent`,
  `the_two_special_octets_are_sent_as_two_octets`

## Missing abstractions

- `chain`, as above
  ([#502](https://github.com/DominicBurkart/marigold/issues/502), S6).
- `flatten`, as above
  ([#502](https://github.com/DominicBurkart/marigold/issues/502), S5). The
  analyzer would then report the count as at most 2n.
- `read_file` reads CSV only, so each octet is a row of text. A raw byte
  input is listed in #502 under "Not proposed".
