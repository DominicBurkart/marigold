# incremental_checksum_update

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Source: [RFC 1624](https://doi.org/10.17487/RFC1624), "Computation of the
  Internet checksum via incremental update", section 3, equation 3.
- Computes: for each row of
  `programs/incremental_checksum_update/rewrites.csv`, the checksum of a
  header after one of its 16-bit fields changes, from the old checksum, the
  old field and the new field. The other words of the header are not read.
- Output: one `u16` per row, in row order.
- Canonical: O(1) per rewrite, so n values out in O(n) time and O(1) space.
- Analyzer, with the input bound to `n`: `$n` items at every stage, time
  class `O(n)`, space class `O(1)`. It matches.

## Program

```text
read_file("rewrites.csv", csv, struct=Rewrite)
    .ok_or_panic()
    .map(update)
    .return
```

One item is one rewrite. `update` is equation 3: complement the old
checksum, add the complement of the old field, add the new field, and
complement the result. `add` is one's complement addition of two words: the
carry out of bit 15 is added back at bit 0. It is written with
`overflowing_add`, which returns the low 16 bits and whether a carry left
them.

Equation 3 exists because the older form (equation 2 of the RFC, from RFC
1141) gives `0xffff` where a checksum computed from scratch gives `0x0000`.
RFC 1624 section 4 works one such case.

## Errata

The RFC Editor lists three technical errata for section 3 of RFC 1624, all
held for document update: <https://www.rfc-editor.org/errata/rfc1624>.

- Erratum 4782 reports that an unchanged field under a checksum of 0 gives
  `0xffff`. Erratum 5864 answers that this comes from dropping a carry, and
  that with every carry folded back the result is `0x0000`. The program
  folds every carry.
  `an_unchanged_field_under_a_zero_checksum_matches_the_checksum_from_scratch`
  covers the case with a header of our own.
- Erratum 5864 also asks that the carry rule be stated.
  `an_update_with_a_carry_in_both_additions_matches_the_checksum_from_scratch`
  covers a rewrite where each of the two additions carries.

- Erratum 5865 proposes text for machines whose words are wider than 16
  bits. The program adds in `u16`, so the case does not arise.

Neither test takes a value from an erratum. Both compare the update with
the checksum that the oracle computes from scratch over the whole header.

One case stays outside equation 3: a header whose words are all zero after
the change. Its checksum from scratch is `0xffff` and equation 3 gives
`0x0000`. The instance keeps the first header word non-zero, as the version
field of an IP header is.

## Instance

`rewrites.csv` has the columns `checksum`, `old_field` and `new_field` and
10,000 rows. `generated_changes` in the test builds, from a fixed seed,
10,000 headers of nine words, picks a field and a new value for each, and
writes the header's checksum with the two field values. One row in eight
leaves the field unchanged, one in eight makes the new checksum 0, and one
header in sixteen starts with a checksum of 0.

## Tests

`tests/incremental_checksum_update.rs`.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator in this file writes.
- The oracle keeps the whole header, replaces the field and computes the
  checksum from scratch, by adding the words in a `u64` and reducing modulo
  65,535 once.
- `every_update_equals_the_checksum_recomputed_from_scratch` compares the
  program's 10,000 outputs with the oracle's.
- `instance_covers_unchanged_fields_and_zero_checksums` checks that the
  instance holds the boundary cases.
- `rfc_1624_section_4_example_gives_zero_not_ffff` pins the example of RFC
  1624 section 4: checksum `0xDD2F`, field `0x5555` changed to `0x3285`,
  new checksum `0x0000`.
- The two tests named under "Errata".
- `matches_recomputation_on_random_headers` runs the program on random
  batches of 0 to 24 rewrites with `run_in`.
- `updates_n_rewrites_in_linear_time` asserts the analyzer's counts and
  classes.

## Bench

`incremental_checksum_update` in `rfc_series_bench` pushes 10,000 rewrites per run. Local
Criterion median on 2026-12-25: 1.98 ms per run, 198 ns per rewrite (`cargo
bench -p rfc_series --bench rfc_series_bench --features tokio,io`, AMD
Ryzen AI 7 350). The machine was running other jobs at a load average of
10 to 12, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored
by writing the file again. Every run rebuilt the crate. All were killed.
After each mutant are the tests that failed.

```sh
cargo test -p rfc_series --all-features --no-fail-fast \
    --test incremental_checksum_update
```

- RFC 1141 Eqn. 2 form:
  `an_unchanged_field_under_a_zero_checksum_matches_the_checksum_from_scratch`,
  `every_update_equals_the_checksum_recomputed_from_scratch`,
  `rfc_1624_section_4_example_gives_zero_not_ffff`
- carry dropped:
  `an_unchanged_field_under_a_zero_checksum_matches_the_checksum_from_scratch`,
  `an_update_with_a_carry_in_both_additions_matches_the_checksum_from_scratch`,
  `every_update_equals_the_checksum_recomputed_from_scratch`,
  `matches_recomputation_on_random_headers`
- old field not complemented:
  `an_unchanged_field_under_a_zero_checksum_matches_the_checksum_from_scratch`,
  `an_update_with_a_carry_in_both_additions_matches_the_checksum_from_scratch`,
  `every_update_equals_the_checksum_recomputed_from_scratch`,
  `matches_recomputation_on_random_headers`,
  `rfc_1624_section_4_example_gives_zero_not_ffff`
- old and new swapped:
  `an_update_with_a_carry_in_both_additions_matches_the_checksum_from_scratch`,
  `every_update_equals_the_checksum_recomputed_from_scratch`,
  `matches_recomputation_on_random_headers`,
  `rfc_1624_section_4_example_gives_zero_not_ffff`

## Missing abstractions

None for this program: a stateless `map` is the whole algorithm.
