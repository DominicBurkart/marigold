# Algorithms from the RFC series

Each program in `programs/` implements one algorithm that an RFC defines,
written as a standalone `.marigold` file. The [RFC series][rfc-index]
([Wikipedia][rfc-wikipedia]) is the source: one RFC per program. The purpose
is the one stated in [#503][i503] and [#498][i498]: show what Marigold can
express, check the analyzer against canonical complexity, and give CI benches
that react to regressions in Marigold internals.

These examples are not affiliated with or endorsed by the IETF, the IETF
Trust or the RFC Editor. Every member comes from the RFC named beside it.
Five of those RFCs (1055, 1071, 1624, 1950 and 2697) are in the RFC Editor's
Legacy stream and did not come from an IETF working group, which is why the
directory is named for the series.

## The nine members

All nine have a program. A tenth member would add a table row, a
reference and the count in `tests/layout.rs`.

| Program                          | Status     | Removed by          | Source                             |
| -------------------------------- | ---------- | ------------------- | ---------------------------------- |
| `internet_checksum`              | program    |                     | [RFC 1071][r1071], section 1       |
| `incremental_checksum_update`    | program    |                     | [RFC 1624][r1624], section 3       |
| `adler32`                        | program    |                     | [RFC 1950][r1950], section 2.2     |
| `retransmission_timeout`         | gap report | [#502][i502] S1     | [RFC 6298][r6298], sections 2, 3   |
| `reno_congestion_window`         | gap report | [#502][i502] S1     | [RFC 5681][r5681], section 3       |
| `single_rate_three_color_marker` | gap report | [#502][i502] S1     | [RFC 2697][r2697], section 3       |
| `interarrival_jitter`            | gap report | [#502][i502] S1     | [RFC 3550][r3550], section 6.4.1   |
| `slip_encode`                    | workaround | [#502][i502] S5, S6 | [RFC 1055][r1055], "Protocol"      |
| `longest_prefix_match`           | workaround | [#499][i499] E4     | [RFC 1812][r1812], section 5.2.4.3 |

The statuses are the ones [#503][i503] defines. A program computes what its
RFC defines. A workaround runs, but its data file or a constant in the
program does part of the job. A gap report is the nearest program that runs:
the four here are state machines written as a `fold`, which returns the
state after the last item where the algorithm has a state after every item.

What each computes, and where a Wikipedia article covers it:

- `internet_checksum`: the 16-bit one's complement checksum of a run of
  octets ([Internet checksum][w-checksum]).
- `incremental_checksum_update`: the new header checksum after one 16-bit
  field changes, without summing the header again.
- `adler32`: the checksum of the zlib format ([Adler-32][w-adler]).
- `retransmission_timeout`: TCP's retransmission timeout from round-trip
  time samples, leaving out samples from retransmitted segments
  ([Karn's algorithm][w-karn]). Gap report: it returns the timer after the
  last sample only.
- `reno_congestion_window`: TCP's congestion window and slow start
  threshold after a run of acknowledgements and timeouts
  ([TCP congestion control][w-reno]). Gap report: it returns the window
  after the last event only.
- `single_rate_three_color_marker`: the count of green, yellow and red
  packets from a meter with two [token buckets][w-bucket]. Gap report: it
  returns the three counts and not a colour per packet.
- `interarrival_jitter`: the jitter estimate an RTP receiver reports. Gap
  report: it returns the estimate after the last packet only.
- `slip_encode`: the octets that frame one packet for a serial line
  ([Serial Line Internet Protocol][w-slip]). It is a workaround: see
  `docs/slip_encode.md`.
- `longest_prefix_match`: the route a router chooses for one destination
  ([Longest prefix match][w-lpm]). Workaround: the destination is a
  constant in the program.

## Layout

Each program has these files:

| File                       | Holds                                    |
| -------------------------- | ---------------------------------------- |
| `programs/<name>.marigold` | the program                              |
| `programs/<name>/`         | data the program reads with `read_file`  |
| `tests/<name>.rs`          | generator, oracle and tests              |
| `docs/<name>.md`           | documentation of the program             |

`build.rs` calls the helper crate `examples/collection_build`, which every
collection uses. It finds every `programs/*.marigold` and generates a module
`rfc_series::<name>` with the program's `struct`s, `enum`s and `fn`s as
public items, `run()`, `run_in(dir)`, `SOURCE` and `INSTANCE_DIR`, and a
Criterion benchmark named `<name>` in `rfc_series_bench`. The helper's
documentation and the README of `examples/karp_np_complete` describe the
generated code.

The helper takes the item type of a program from its last `map`, `fold`
or `filter_map`, after which only `filter` and `keep_first_n` may follow. A
stream that is `read_file` followed by `ok` or `ok_or_panic`, and then only
by `filter` or `keep_first_n`, has the item type of the file's `struct`.

The benches measure single-future code, not the codegen of the runtime
feature they are built with. `build.rs` always emits the default,
single-future codegen, so `--features tokio` changes the runtime a stream
runs on and not the generated code. [#498][i498] asks each example crate's
README to say which codegen its benches measure.

The bench runs locally with the command under "Running". CI does not run it
yet: a separate pull request under [#503][i503] wires the bench of every
collection into `.github/workflows/bench.yaml`.

Every program here reads a file, so every program's test file starts with
`#![cfg(feature = "io")]`; without `io` only `tests/layout.rs` runs.
`tests/common/mod.rs` holds what the test files share: the generator's random
numbers, the check of an instance file, the fixed-seed Proptest configuration
and the analyzer call. `tests/layout.rs`
calls the helper's `assert_layout`, which fails if the table above does not
list nine programs, or if a program is not in it or lacks its test or
documentation file.

## Writing a program

1. The program implements the algorithm its RFC defines. `docs/<name>.md`
   states what it computes and points to the RFC by section or equation
   number.
2. The stream carries the data: one item per octet, sample, packet, event or
   route. A function handles one item or one fold step. No function loops
   over the input.
3. Where the language cannot express that, write the closest stream-native
   form, name the missing abstraction in `docs/<name>.md` and link the issue. Do
   not move the algorithm into a step function.
4. Items and state are Marigold `struct`s with named fields.
5. The instance is a file in `programs/<name>/` that the program reads. The
   generator in `tests/<name>.rs` writes it from a fixed seed, and the test
   `instance_file_is_what_the_generator_writes` fails if the two differ, so
   the oracle can take the generator's values without parsing the file. To write the files again
   after changing a generator, run only that test, with
   `RFC_SERIES_WRITE_INSTANCES=1 cargo test -p rfc_series --all-features
   instance_file_is_what_the_generator_writes`. With the whole suite, other
   tests read a file while it is being written and fail.
6. The analyzer test binds the input size to `n` with
   `marigold_analyze_with_sizes` and asserts the canonical item counts and
   classes. Where the analyzer cannot express them, the test pins what it
   reports, is named for the gap and carries the issue number. Where no
   issue covers the gap, the name says so and `docs/<name>.md` describes the
   missing form.
7. One run pushes at least 10,000 items through the stream and takes less
   than 100 ms. `docs/<name>.md` records the item count and the time per
   item.
8. The oracle is Rust, lives in `tests/<name>.rs` and uses a different
   method from the program. It is ours, not a library. One exception to
   that: `tests/adler32.rs` also compares
   with the `adler2` crate, because RFC 1950 prints no test value and a
   second implementation is the only check on a misreading that the program
   and our own oracle share. A test file holds its own copy of every
   constant (segment size, rates, the destination address) and asserts that
   the program's value equals it; it never computes an expected value from
   a constant it imported from the program.
9. Proptest runs the program on random instances with `run_in`, from a
   fixed seed (`common::seeded`), so every run draws the same cases and a
   mutant (rule 12) fails the same tests on every run. A rule is not left to a random
   test alone: it also has a case worked by hand.
10. A published value is pinned, that is asserted as a literal, only from RFC 1071 section 3, RFC 1624
    section 4 and RFC 1812 section 5.2.4.3. The test that uses it names the
    RFC and the section. Every other expected value comes from an oracle or
    is worked by hand in the test. Values from errata are not pinned.
11. Docs are in our own words. They cite section numbers and quote nothing.
    No code, table or listing is copied from an RFC.
12. Mutate the program, see a test fail, restore it, and list the mutants
    and the tests that killed them in `docs/<name>.md`. Restore by writing
    the file again, so that it gets a new modification time. A restore that
    keeps the old time (`cp -p`, an editor's undo) leaves cargo with the
    mutant's binary. Each mutant run must print cargo's `Compiling
    rfc_series` line, and the unmutated suite runs once after the last
    mutant.

## Language notes

Found while writing these programs, beyond the notes in the README of
`examples/karp_np_complete`:

- A stream returns its fold state only once, at the end. The four programs
  that track a state per item (`retransmission_timeout`,
  `reno_congestion_window`, `single_rate_three_color_marker` and
  `interarrival_jitter`) therefore return the final state, not the state
  after each item. `scan` in [#502][i502] (S1) would return every state.
- No stage turns one item into a number of items that depends on the item.
  `combinations`, `permutations` and `permutations_with_replacement` emit
  more items than they read, but the count comes from the stream's length
  and a literal. `slip_encode` needs one or two octets per octet and works
  around the gap. `flatten` in [#502][i502] (S5) followed by `filter_map`
  covers it: each octet becomes two optional octets, and the absent one is
  dropped.
- No stage appends one stream to another in order: `select_all` reads
  several streams and interleaves them. `slip_encode` works around this
  too. `chain` in [#502][i502] (S6) would cover it.
- No stage lets a function see one item of a stream together with the rows
  of a second stream. A program can read several files, and `select_all`
  merges them into one stream, but a function still sees one item at a
  time. So `longest_prefix_match` looks up one destination that is written
  in the program. `fold_each` in [#499][i499] (E4) would let it
  fold each destination of a second file over the routes.
- `keep_first_n` does not compile on a stream that comes from `read_file`:
  it requires a stream that is `Sync`, and a file stream is not.
  `marigold check` accepts the program all the same. `longest_prefix_match`
  uses `fold` for that reason. [#504][i504] tracks it; see
  `docs/longest_prefix_match.md`.
- A CSV column may be a Marigold `enum` with string values
  (`reno_congestion_window`) or a `bool` written as `true` or `false`
  (`retransmission_timeout`).

## Running

```sh
cargo test -p rfc_series --all-features
cargo bench -p rfc_series --features tokio,io
```

## References

RFC Editor. (n.d.). *RFC index*. Retrieved December 24, 2026, from
<https://www.rfc-editor.org/rfc-index/>

Allman, M., Paxson, V., & Blanton, E. (2009). *TCP congestion control* (RFC
5681). RFC Editor. <https://doi.org/10.17487/RFC5681>

Baker, F. (Ed.). (1995). *Requirements for IP version 4 routers* (RFC 1812).
RFC Editor. <https://doi.org/10.17487/RFC1812>

Braden, R. T., Borman, D. A., & Partridge, C. (1988). *Computing the
Internet checksum* (RFC 1071). RFC Editor.
<https://doi.org/10.17487/RFC1071>

Deutsch, P., & Gailly, J.-L. (1996). *ZLIB compressed data format
specification version 3.3* (RFC 1950). RFC Editor.
<https://doi.org/10.17487/RFC1950>

Heinanen, J., & Guerin, R. (1999). *A single rate three color marker* (RFC
2697). RFC Editor. <https://doi.org/10.17487/RFC2697>

Paxson, V., Allman, M., Chu, J., & Sargent, M. (2011). *Computing TCP's
retransmission timer* (RFC 6298). RFC Editor.
<https://doi.org/10.17487/RFC6298>

Rijsinghani, A. (Ed.). (1994). *Computation of the Internet checksum via
incremental update* (RFC 1624). RFC Editor.
<https://doi.org/10.17487/RFC1624>

Romkey, J. L. (1988). *Nonstandard for transmission of IP datagrams over
serial lines: SLIP* (RFC 1055). RFC Editor.
<https://doi.org/10.17487/RFC1055>

Schulzrinne, H., Casner, S., Frederick, R., & Jacobson, V. (2003). *RTP: A
transport protocol for real-time applications* (RFC 3550). RFC Editor.
<https://doi.org/10.17487/RFC3550>

[rfc-index]: https://www.rfc-editor.org/rfc-index/
[rfc-wikipedia]: https://en.wikipedia.org/wiki/Request_for_Comments
[r1055]: https://doi.org/10.17487/RFC1055
[r1071]: https://doi.org/10.17487/RFC1071
[r1624]: https://doi.org/10.17487/RFC1624
[r1812]: https://doi.org/10.17487/RFC1812
[r1950]: https://doi.org/10.17487/RFC1950
[r2697]: https://doi.org/10.17487/RFC2697
[r3550]: https://doi.org/10.17487/RFC3550
[r5681]: https://doi.org/10.17487/RFC5681
[r6298]: https://doi.org/10.17487/RFC6298
[w-adler]: https://en.wikipedia.org/wiki/Adler-32
[w-bucket]: https://en.wikipedia.org/wiki/Token_bucket
[w-checksum]: https://en.wikipedia.org/wiki/Internet_checksum
[w-karn]: https://en.wikipedia.org/wiki/Karn%27s_algorithm
[w-lpm]: https://en.wikipedia.org/wiki/Longest_prefix_match
[w-reno]: https://en.wikipedia.org/wiki/TCP_congestion_control
[w-slip]: https://en.wikipedia.org/wiki/Serial_Line_Internet_Protocol
[i498]: https://github.com/DominicBurkart/marigold/issues/498
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i502]: https://github.com/DominicBurkart/marigold/issues/502
[i503]: https://github.com/DominicBurkart/marigold/issues/503
[i504]: https://github.com/DominicBurkart/marigold/issues/504
