# break_repeating_key_xor

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: gap report. The program finds the length of the key and does
  not find the key.
  [#502](https://github.com/DominicBurkart/marigold/issues/502) S2
  (`fold_by`) and S3 (`chunks`), and
  [#499](https://github.com/DominicBurkart/marigold/issues/499) E4
  (`fold_each`) and E7 (`enumerate`), are what the rest needs. Cutting
  the ciphertext at 39 widths is declined: #502 lists a stage width taken
  from a value under "Not proposed". See "What is
  missing".
- Source: [Cryptopals challenge 6](https://cryptopals.com/sets/1/challenges/6).
  No standard defines this; see
  [Vigenère cipher](https://en.wikipedia.org/wiki/Vigen%C3%A8re_cipher)
  and [Hamming distance](https://en.wikipedia.org/wiki/Hamming_distance).
- Computes: the likeliest length, from 2 to 40 bytes, of the repeating
  key that encrypted the ciphertext from which
  `programs/break_repeating_key_xor/block_pairs.csv` was cut.
- Output: one `KeySize`: whether anything was found, the size, and the
  bits and bytes its distances add up to.
- Canonical, for the whole exercise on m ciphertext bytes with S
  candidate sizes: `O(S * m)` to choose the size and `O(256 * m)` to
  search each key position, `O(S)` space; the output is the key.
- Analyzer, with the input bound to `n`: `$n` block pairs through the
  first `map`, one item after the `fold`; time class `O(n)`, space class
  `O(1)`. Here n is the number of block pairs, 10,440 in the instance,
  and the bytes compared per pair are inside a function
  ([#416](https://github.com/DominicBurkart/marigold/issues/416)). That
  is the cost of choosing the size, parts 1 and 2 below.
  The 41 totals of the fold state are reported as constant space
  ([#501](https://github.com/DominicBurkart/marigold/issues/501)).

The generator does one job for the program: for each size from 2 to 40
it cuts the ciphertext into blocks of that size and writes every pair of
neighbouring whole blocks on a row.

This is a classroom exercise on a cipher that was never meant to hold.
The ciphertext is prose generated for this directory under a key written
for it. See the README.

## What the exercise asks, and what this program does

The exercise has four parts.

1. For each candidate key size, cut the ciphertext into blocks of that
   size and measure how many bits differ between neighbouring blocks,
   per byte. Blocks one key length apart were combined with the same key
   bytes, so the key cancels and the distance is that of text against
   text, which is low.
2. Take the size with the lowest distance.
3. Deal the ciphertext into as many columns as the key has bytes. Each
   column was encrypted with one byte.
4. Find each column's byte as `single_byte_xor_cipher` does, and put the
   bytes together.

The program does the measuring of part 1 and all of part 2. The cutting
of part 1 is done by the generator. Parts 3 and 4 are not done: the
program does not recover the key or the plaintext.

## Program

```text
read_file("block_pairs.csv", csv, struct=BlockPair)
    .ok_or_panic()
    .map(distance)
    .fold(no_distances, add_distance)
    .map(likeliest)
    .return
```

One item is a pair of neighbouring ciphertext blocks of one candidate
size. `distance` counts the bits in which the two differ. The fold state
is an array of 41 totals indexed by size, of which entries 0 and 1 are
never used, and `add_distance` adds a pair's bits and
bytes to the total of its size. `likeliest` compares totals as bits per
byte, by cross-multiplying, so no division or floating point is involved.

A multiple of the key length cancels the key just as well, so the lowest
distance alone often names twice or three times the length. `likeliest`
therefore returns the smallest size whose distance per byte is within one
sixteenth of the lowest. The margin is a choice that the tests pin; it is
not derived.

## What is missing

- **Cutting the ciphertext.** Every candidate size needs its own cut of
  the same bytes. `chunks(w)` (#502, S3) with `windows(2)` (S4) cuts for
  one width fixed in the program text. Trying 39 widths needs 39 streams
  or a width that is a value, and neither exists or is proposed. So the
  generator writes, for each size, every pair of neighbouring whole
  blocks. The program checks that a pair's blocks have the length its
  row claims and nothing else about the file.
- **A total per size.** `fold_by(size_of, no_total, add)` (#502, S2) is
  the stage for it. The program keeps an array of 41 totals as one fold
  state instead, which is moved for every item
  ([#524](https://github.com/DominicBurkart/marigold/issues/524)) and
  ties the range of sizes to the array's length. `add_distance` refuses a
  size outside 2 to 40 before it indexes the array.
- **Using the size.** Parts 3 and 4 start from the size that this stream
  returns. A program has one returning stream, and nothing passes a
  stream's result to another as a parameter. `fold_each` (#499, E4) over
  the one-row result would pass it, giving each ciphertext byte its
  column, position modulo size, with `enumerate` (E7).
- **A key search per column.** With the columns known it is
  `fold_by(column, ...)` over byte counts, then the 256 keys scored
  against each column's counts, the search of `single_byte_xor_cipher`
  once per column. It needs S2 and E4 together.

## Instance

`block_pairs.csv` has three columns, `size`, `first` and `second`, and
10,440 rows. The ciphertext is 3,200 bytes of generated prose under the
17-byte key "low tide at seven". For each size from 2 to 40 the generator
writes every pair of neighbouring whole blocks, as hexadecimal.

## Tests

`tests/break_repeating_key_xor.rs`.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator writes.
- The oracle uses a different statistic and no blocks: for each size it
  deals the ciphertext into columns and computes the index of
  coincidence, the chance that two bytes of a column are equal. It takes
  the smallest size that reaches three quarters of the highest index.
- `finds_the_length_of_the_key_of_the_instance` checks that the program
  returns 17, and `the_index_of_coincidence_finds_the_same_length` that
  the oracle does.
- `distance_counts_the_bits_in_which_two_blocks_differ` gives the program
  single pairs worked by hand: equal blocks, complementary blocks, two
  words that differ in one letter, and a pair with bits set on both
  sides.
- `distances_of_one_size_are_added_and_the_least_per_octet_wins` and
  `the_smallest_size_within_a_sixteenth_of_the_least_distance_is_chosen`
  are worked by hand. The second has a case just inside the margin, one
  just outside and one where a size and its double are equal.
- `finds_random_key_lengths_as_the_index_of_coincidence_does` is a
  proptest: random keys of 2 to 13 bytes over 1,600 bytes of generated
  prose, with `run_in`, checked against the planted length and the
  oracle.
- `an_empty_file_reports_that_nothing_was_found`,
  `a_size_past_forty_cannot_hold_its_blocks_and_is_refused`,
  `a_distance_for_size_forty_one_is_refused_before_it_indexes_the_totals`,
  `a_size_of_one_is_refused`, `a_block_shorter_than_its_size_is_refused`,
  `blocks_of_different_lengths_are_refused` and
  `a_letter_past_f_is_refused` cover the input. A `string_80` field holds
  at most 40 bytes of hexadecimal, so a size past 40 fails the length
  check first; the second of these tests calls `add_distance` directly to
  reach the range check.
- `pushes_at_least_ten_thousand_block_pairs` asserts the item count.
- `forty_one_totals_are_reported_as_constant_space_gap_issue_501` pins
  the analyzer's report.

Not tested, because the program does not do it: recovering the key.

## Bench

`break_repeating_key_xor` in `cryptopals_bench` pushes 10,440 block pairs
per run. Local Criterion median on 2026-12-25: 4.61 ms per run, 441 ns per
block pair (`cargo bench -p cryptopals --bench cryptopals_bench --features
tokio,io`, AMD Ryzen AI 7 350). The machine was running other jobs at a load
average of about 14, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored by
writing the file again. Every run rebuilt the crate. All were killed. After
each mutant are the tests that failed.

```sh
cargo test -p cryptopals --all-features --no-fail-fast \
    --test break_repeating_key_xor
```

- distance counts differing octets:
  `distance_counts_the_bits_in_which_two_blocks_differ`,
  `distances_of_one_size_are_added_and_the_least_per_octet_wins`,
  `finds_random_key_lengths_as_the_index_of_coincidence_does`,
  `finds_the_length_of_the_key_of_the_instance`,
  `the_smallest_size_within_a_sixteenth_of_the_least_distance_is_chosen`
- distance counts bits both have:
  `distance_counts_the_bits_in_which_two_blocks_differ`,
  `distances_of_one_size_are_added_and_the_least_per_octet_wins`,
  `finds_random_key_lengths_as_the_index_of_coincidence_does`,
  `finds_the_length_of_the_key_of_the_instance`,
  `the_smallest_size_within_a_sixteenth_of_the_least_distance_is_chosen`
- upper-case digits ten too low:
  `distance_counts_the_bits_in_which_two_blocks_differ`
- block length check removed:
  `a_block_shorter_than_its_size_is_refused`,
  `a_size_past_forty_cannot_hold_its_blocks_and_is_refused`,
  `blocks_of_different_lengths_are_refused`
- second block length not checked:
  `blocks_of_different_lengths_are_refused`
- size range check removed:
  `a_distance_for_size_forty_one_is_refused_before_it_indexes_the_totals`,
  `a_size_of_one_is_refused`
- size 1 accepted:
  `a_size_of_one_is_refused`
- totals keep the last distance only:
  `distances_of_one_size_are_added_and_the_least_per_octet_wins`,
  `finds_random_key_lengths_as_the_index_of_coincidence_does`,
  `finds_the_length_of_the_key_of_the_instance`
- distance not normalised by length:
  `the_smallest_size_within_a_sixteenth_of_the_least_distance_is_chosen`
- greatest distance chosen:
  `distances_of_one_size_are_added_and_the_least_per_octet_wins`,
  `finds_random_key_lengths_as_the_index_of_coincidence_does`,
  `finds_the_length_of_the_key_of_the_instance`,
  `the_smallest_size_within_a_sixteenth_of_the_least_distance_is_chosen`
- no margin: the least distance alone:
  `finds_random_key_lengths_as_the_index_of_coincidence_does`,
  `the_smallest_size_within_a_sixteenth_of_the_least_distance_is_chosen`
- margin of an eighth:
  `finds_random_key_lengths_as_the_index_of_coincidence_does`,
  `finds_the_length_of_the_key_of_the_instance`,
  `the_smallest_size_within_a_sixteenth_of_the_least_distance_is_chosen`
- a found size is marked not found:
  `distance_counts_the_bits_in_which_two_blocks_differ`,
  `distances_of_one_size_are_added_and_the_least_per_octet_wins`,
  `finds_the_length_of_the_key_of_the_instance`,
  `the_smallest_size_within_a_sixteenth_of_the_least_distance_is_chosen`

Not in the list: reading the two digits of an octet in the other order.
It changes no output, because exchanging the halves of both octets does
not change how many bits differ.

## Missing abstractions

- `chunks` and `windows` with a width that is not fixed in the program
  text; #502 lists this under "Not proposed", and see "What is missing".
- `fold_by` (#502, S2), `fold_each` and `enumerate` (#499, E4 and E7), as
  above.
- A named size for the 41 totals (#499, E10), so that the state is
  reported as O(S) and not constant (#501).
- Array fields read from CSV as hexadecimal (#499, E8) have a fixed
  length, so they would not hold blocks of 2 to 40 bytes.
