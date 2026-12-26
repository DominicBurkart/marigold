# Programs of the Computer Language Benchmarks Game

Each program in `programs/` is named for one of the ten tasks listed by
[The Computer Language Benchmarks Game][bg] ([Wikipedia][bg-wikipedia]). It
computes what that task defines, or the nearest thing Marigold 0.3.0 can
express, at a small size and with the differences listed under "Departures
and workarounds", and is a standalone `.marigold` file. The purpose is the
one stated in [#503][i503] and [#498][i498]: show what Marigold can express,
check the
analyzer against canonical complexity, and give CI benches that react to
regressions in Marigold internals.

These examples are not affiliated with, endorsed by or submitted to the
Benchmarks Game. None of them is a Benchmarks Game program: none has been
submitted or measured there, and several would not qualify, because the
site asks that a contributed program use the algorithm the task describes
and they change it. The times in `docs/` are not Benchmarks Game
measurements: they are local medians on small workloads, recorded to watch
Marigold itself. All ten members are tasks on the site's list.

## The ten members

All ten have a program, a test file and a doc. The status column uses the
terms of [#503][i503], applied strictly:

- program: written as the task describes;
- workaround: it runs, but a data file, a constant or a narrower scope
  does a job the language cannot, and its doc names the issue that would
  remove that;
- gap report: the language cannot express the task as a stream, or not at
  the task's cost, and no open proposal would change that. The member is
  a doc page, the nearest program that does run, and a test that pins what
  the analyzer reports, named for the gap.

| Program              | Status     | Issue that would remove it      |
| -------------------- | ---------- | ------------------------------- |
| `fannkuch_redux`     | program    | none needed                     |
| `n_body`             | gap report | none: #502 "Not proposed"       |
| `spectral_norm`      | gap report | none; #524 records the cost     |
| `mandelbrot`         | workaround | #502 S3                         |
| `fasta`              | workaround | #502 S1 and S6                  |
| `k_nucleotide`       | workaround | #502 S4 and S2                  |
| `reverse_complement` | workaround | #504, #499 E7 and #502 S12      |
| `binary_trees`       | gap report | none: #502 "Not proposed"       |
| `pidigits`           | gap report | none: #502 "Not proposed"       |
| `regex_redux`        | gap report | none: #502 "Not proposed"       |

The issues are [#502][i502], [#499][i499], [#504][i504] and [#524][i524].
What stands in, in each program that is not written as its task describes:

- `n_body`: a step counter with the integrator in the step function.
  `repeat` would remove it.
- `spectral_norm`: a fold that copies its three vectors for every term.
- `mandelbrot`: the test packs the bits.
- `fasta`: the generator is jumped, not stepped.
- `k_nucleotide`: five named keys, no hash table.
- `reverse_complement`: a sort for the reversal, behind `combinations(1)`,
  on a `position` column, for at most 30,000 bases.
- `binary_trees`: node records, no tree. Heap values would remove it.
- `pidigits`: 9 digits in 128 bits. Growing integers would remove it.
- `regex_redux`: the nine counts by a window, no substitutions. Text and a
  regex engine would remove it.

The statuses are those of the list in [#503][i503]. One row names an
issue that list does not: the list gives #504 and #499 E7 for
`reverse_complement`, and this table adds #502 S12 (`sort_by`), which
would remove the limit of 30,000 bases. Where a member has both a part an
issue would remove and a part that stays, the status follows what the
program delivers: `mandelbrot` and `reverse_complement` give the task's
result item by item with the stream doing the work, and are workarounds;
in `n_body` and `spectral_norm` the part that stays is the shape or the
cost of the whole program, and they are gap reports.

Each task is defined by its description page on the site. The background
reference is the one that page names, where it names one.

- fannkuch-redux: [description][d-fannkuch]. Background: Anderson and Rettig
  (1994). See also [Pancake sorting][w-pancake].
- n-body: [description][d-nbody]. See also
  [N-body simulation][w-nbody] and
  [Semi-implicit Euler method][w-euler].
- spectral-norm: [description][d-spectral]. Background: MathWorld,
  [Hundred-Dollar, Hundred-Digit Challenge Problems][mw-hundred] and
  [Spectral Norm][mw-spectral]. See also [Matrix norm][w-norm] and
  [Power iteration][w-power].
- mandelbrot: [description][d-mandelbrot]. Background: MathWorld,
  [Mandelbrot Set][mw-mandelbrot]. See also [Mandelbrot set][w-mandelbrot]
  and [Netpbm][w-netpbm].
- fasta: [description][d-fasta]. See also [FASTA format][w-fasta] and
  [Linear congruential generator][w-lcg].
- k-nucleotide: [description][d-knucleotide]. See also [k-mer][w-kmer].
- reverse-complement: [description][d-revcomp]. See also
  [Complementarity][w-complement].
- binary-trees: [description][d-binarytrees].
- pidigits: [description][d-pidigits]. Background: Gibbons (2006) and
  MathWorld, [Pi Digits][mw-pi]. See also [Spigot algorithm][w-spigot].
- regex-redux: [description][d-regexredux].

## Departures and workarounds

What each program does differently from its task. Each doc has the detail.

- `fannkuch_redux` uses the task's method at n = 8 and returns a record
  where the task prints two lines.
- `mandelbrot` classifies each pixel and returns pixels. It does not pack
  them into the bitmap the task writes; the test does.
- `n_body` returns the energy after the last step only; the task also
  prints it at the start. Its stream is a step counter, and the ten pair
  interactions of a step are a loop in the step function.
- `spectral_norm` uses the task's method and gets the task's answer, but
  it copies its three vectors for every term, so it costs O(k \* N^3) where
  the task costs O(k \* N^2). It streams one item per term of each matrix
  product and decodes the term's place from a flat index.
- `fasta` jumps the random number generator to each base's position. The
  task says to step it once per base.
- `k_nucleotide` counts every base and every pair, and the five sequences
  the task names for lengths 3, 4, 6, 12 and 18. The task counts every
  sequence of those lengths in a hash table.
- `reverse_complement` sorts where the task reverses, so it costs
  O(n log n), holds the whole input, and accepts at most 3 sequences of
  10,000 bases.
- `binary_trees` streams one record per node of the trees the task builds
  for N = 10 and counts them. It builds no tree and allocates nothing.
- `pidigits` gives 9 digits, which is as far as 128-bit integers reach.
  The task gives any number.
- `regex_redux` counts the matches of the task's nine patterns with a
  rolling window. It has no regex engine and does none of the task's five
  substitutions.
- No program reads or writes FASTA text or a bitmap file. Inputs are CSV
  files with one base per row, and outputs are stream items; the tests do
  the formatting.

## Bench exceptions

`pidigits` pushes 27 items per run and cannot be scaled to 10,000: a
twenty-eighth term overflows 128 bits, and there is one pi, so there is no
batch of instances. `build.rs` still generates a bench entry for it; that
entry takes about a microsecond and is not a measurement of the task. See
`docs/pidigits.md`.

Every other program pushes at least 10,000 items per run and takes less
than 100 ms.

## Licence notice

The crate's own files are under Apache-2.0 OR MIT, like the rest of the
repository. Some constants are those of programs published on the
Benchmarks Game site under its Revised BSD licence, which is in
[`LICENSE-BSD-3-Clause`](LICENSE-BSD-3-Clause) with its copyright notice.
The crate's manifest therefore declares
`(Apache-2.0 OR MIT) AND BSD-3-Clause`. If one of these examples is bundled
into something that is distributed, that notice goes into its third-party
notices.

The files that hold such constants:

- `programs/fasta.marigold` and `tests/common/mod.rs`: the 287-base repeated
  sequence, the two probability tables and, in the test file, the three
  sequence headers.
- `programs/n_body.marigold` and `tests/n_body.rs`: the positions,
  velocities and masses of the five bodies, the time step, the solar mass
  and the length of
  the year.
- `programs/reverse_complement/bases.csv`,
  `programs/regex_redux/bases.csv` and `programs/k_nucleotide/three.csv`:
  generated by the tests from the constants above. The first two contain
  the repeated sequence.

Those constants were written from memory of the site's programs. No
program page was opened to copy or to compare them. `docs/fasta.md` and
`docs/n_body.md` each have a section "Constants" that says what the
published outputs prove about them and what stays UNVERIFIED, and name
the program pages and contributors as the unpublished research notes for
issue #503 give them. `docs/mandelbrot.md` and `docs/spectral_norm.md` also
name a program page, for two numbers and for the number of rounds. Those are
treated as
facts about the task and not as copied material, so their files are not in
the list above. Constants that are on the description pages (the generator
constants, the five sequences that `k_nucleotide` counts, the complement
table, the nine patterns that `regex_redux` counts) are cited to those
pages in the docs.

### Program pages

The intellectual-property review for this collection ([#503][i503]) bars
whoever writes these files from opening the site's program pages, so that
no program is ported. A constant known only from those pages is therefore
checked against the published outputs, and what the outputs do not prove
is marked UNVERIFIED. Comparing those constants with the pages is open
work under #503, for someone that review allows to read them.

No program, input file or output file from the site is in this directory.
Every input is written by a generator in `tests/`. Where a test compares
with a file the site publishes, it holds the file's length and SHA-256
digest, or a value of a few digits, and the file's address, which the
failing assertion prints.
Agreeing with a published output at a small size is a test of ours. It does
not make a program conform to the task.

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
`benchmarks_game::<name>` with the program's `struct`s, `enum`s and `fn`s as
public items, `run()`, `run_in(dir)`, `SOURCE` and `INSTANCE_DIR`, and a
Criterion benchmark named `<name>` in `benchmarks_game_bench`. The helper's
documentation and the README of `examples/karp_np_complete` describe the
generated code.

The benches do not exercise the codegen of the runtime feature they are
built with: `build.rs` always emits the default, single-future codegen.
[#498][i498] lists exercising that codegen as open work for the example
crates ("Both crates" in its checklist).

The bench runs locally with the command under "Running". CI does not run it
yet: a separate pull request under [#503][i503] wires the bench of every
collection into `.github/workflows/bench.yaml`.

`k_nucleotide`, `reverse_complement` and `regex_redux` read a file, so their
test files start with `#![cfg(feature = "io")]`. `tests/common/mod.rs` holds
what the test files share: the test suite's own fasta generator, which steps
the random number generator once per base, the check of an instance file, the
SHA-256 helper, the fixed-seed Proptest configuration and the analyzer call.
`tests/layout.rs` calls the helper's `assert_layout`, which fails if a program
is not in the member table or lacks its test or documentation file, or if that
table does not list ten members.

## Writing a program

1. The program computes what the task's description page defines, at a
   small size. `docs/<name>.md` states what it computes, points to the page
   by section heading, and has a section "Departures from the task". A gap
   report also has a section "Gap" or "What the language lacks" and says
   what the program does not do.
2. The stream carries the data: one item per pixel, permutation, time step,
   term or base. A function handles one item or one fold step. No function
   loops over the input.
3. Where the language cannot express that, write the closest stream-native
   form, name the missing abstraction in `docs/<name>.md` and link the
   issue. Do not move the algorithm into a step function. `n_body` is the
   documented exception: its doc says why no other form exists.
4. Items and state are Marigold `struct`s with named fields. `n_body` and
   `spectral_norm` cannot follow this fully; see "Language notes".
5. An input file is written from fixed constants by a generator in
   `tests/<name>.rs`, which takes its sequences from the fasta generator in
   `tests/common/mod.rs`. The test
   `instance_file_is_what_the_generator_writes` fails if the file and the
   generator differ. To write the files again after changing a generator,
   run only that test:
   `BENCHMARKS_GAME_WRITE_INSTANCES=1 cargo test -p benchmarks_game
   --all-features instance_file_is_what_the_generator_writes`. With the
   whole suite, other tests read a file while it is being written and
   fail.
6. The analyzer test asserts the canonical item counts and classes. Where
   the analyzer cannot express them, the test pins what it reports, is named
   for the gap and carries the issue number.
7. One run pushes at least 10,000 items through the stream and takes less
   than 100 ms. `docs/<name>.md` records the item count and the time per
   item. A program that cannot is listed under "Bench exceptions".
8. The oracle is Rust, lives in `tests/` and uses a different method from
   the program. A test file holds its own copy of every constant and asserts
   that the program's value equals it.
9. A value the site publishes is asserted only as a literal of a few digits
   or as a length and SHA-256 digest. The test file holds the address of
   the published file in a constant and passes it to the assertion as its
   message. No published file is copied.
10. Random tests use a fixed seed (`common::seeded`) and write no regression
    files. A rule is not left to a random test alone: it also has a case
    worked by hand.
11. Docs are in our own words. They cite a page by section heading and
    reproduce no other text.
12. Mutate the program, see a test fail, restore it, and list the mutants
    and the tests that killed them in `docs/<name>.md`. Restore by writing
    the file again, so that it gets a new modification time; otherwise
    cargo keeps the mutant's binary. A mutant that survives or does not end
    is recorded with the reason.

## Language notes

Found while writing these programs, beyond the notes in the README of
`examples/karp_np_complete`:

- A `struct` with an `f64` field does not compile ([#519][i519]). `n_body`
  stores each number of a body as the bit pattern of an `f64` in a `u64`
  field and converts in functions. `spectral_norm` keeps its vectors in a
  bare array.
- A `struct` field cannot be an array ([#499][i499], E8). `spectral_norm`
  therefore holds its three vectors as `[[f64; 100]; 3]`, addressed by slot
  number, `n_body` holds its bodies as a bare `[Body; 5]`, and
  `k_nucleotide` has one named field per counter.
- A stream returns its fold state once, at the end. `n_body` cannot return
  the energy after each step, and `fasta` cannot carry the generator's seed
  from base to base and still emit a base per item. `scan` in
  [#502][i502] (S1) would cover the first, and the second for one sequence
  at a time.
- No source yields every pair drawn from two different ranges, or every
  triple from three. `spectral_norm` decodes a flat index. `cross` in
  [#502][i502] (S9) would cover it. `mandelbrot` gets its square grid from
  `permutations_with_replacement(2)`, which works because both sides are the
  same range.
- No stage reverses a stream or a run of it. `keep_first_n` with a count
  as large as the input returns everything in descending order of its
  comparison, which stands in. It does not compile on a stream that comes
  from `read_file` ([#504][i504]), but it does after `combinations(1)`,
  which collects the rows. `reverse_complement` uses both. `keep_first_n`
  drops what exceeds its count without an error, so the program checks its
  input against limits whose product is the count. `sort_by` in
  [#502][i502] (S12) would sort all of its input and need no count. #502
  lists `reverse_each` under "Not proposed".
- A fold passes its state by value. A step that changes one number of a
  large state still moves all of it, for every item: `spectral_norm` pays
  87 ns per term for a 2,400-byte state, against 7 ns when the same state
  is behind a `Box`. 0.3.0 accepts a boxed state, because it does not
  check that a fold state is `Copy`; the examples do not use one, because
  [#499][i499] (I5) makes values fixed-size and `Copy`. [#524][i524]
  records this cost and asks for a decision among three options, one of
  which is a fold step that updates its state in place. None is chosen
  yet.
- An `i128` field works. `pidigits` uses three.
- A CSV column may be a `char` (`reverse_complement`) or a Marigold `enum`
  with string values (`k_nucleotide`).
- Clippy lints the bodies of program functions, because `build.rs` copies
  them into the crate. It rejects a float literal with more digits than an
  `f64` holds, so `n_body` writes the shortest literal for each published
  constant and its test checks that the two are the same number.

## Running

```sh
cargo test -p benchmarks_game --all-features
cargo bench -p benchmarks_game --features tokio,io
```

## References

Gouy, I. (n.d.). *The Computer Language Benchmarks Game*. Retrieved December
25, 2026, from <https://benchmarksgame-team.pages.debian.net/benchmarksgame/>

Anderson, K. R., & Rettig, D. (1994). Performing Lisp analysis of the
FANNKUCH benchmark. *ACM SIGPLAN Lisp Pointers, VII*(4), 2–12.
<https://doi.org/10.1145/382109.382124>

Gibbons, J. (2006). Unbounded spigot algorithms for the digits of pi. *The
American Mathematical Monthly, 113*(4), 318–328.
<https://doi.org/10.1080/00029890.2006.11920310>

[bg]: https://benchmarksgame-team.pages.debian.net/benchmarksgame/index.html
[bg-wikipedia]: https://en.wikipedia.org/wiki/The_Computer_Language_Benchmarks_Game
[d-fannkuch]: https://benchmarksgame-team.pages.debian.net/benchmarksgame/description/fannkuchredux.html
[d-nbody]: https://benchmarksgame-team.pages.debian.net/benchmarksgame/description/nbody.html
[d-spectral]: https://benchmarksgame-team.pages.debian.net/benchmarksgame/description/spectralnorm.html
[d-mandelbrot]: https://benchmarksgame-team.pages.debian.net/benchmarksgame/description/mandelbrot.html
[d-fasta]: https://benchmarksgame-team.pages.debian.net/benchmarksgame/description/fasta.html
[d-knucleotide]: https://benchmarksgame-team.pages.debian.net/benchmarksgame/description/knucleotide.html
[d-revcomp]: https://benchmarksgame-team.pages.debian.net/benchmarksgame/description/revcomp.html
[d-binarytrees]: https://benchmarksgame-team.pages.debian.net/benchmarksgame/description/binarytrees.html
[d-pidigits]: https://benchmarksgame-team.pages.debian.net/benchmarksgame/description/pidigits.html
[d-regexredux]: https://benchmarksgame-team.pages.debian.net/benchmarksgame/description/regexredux.html
[mw-hundred]: https://mathworld.wolfram.com/Hundred-DollarHundred-DigitChallengeProblems.html
[mw-spectral]: https://mathworld.wolfram.com/SpectralNorm.html
[mw-mandelbrot]: https://mathworld.wolfram.com/MandelbrotSet.html
[mw-pi]: https://mathworld.wolfram.com/PiDigits.html
[w-pancake]: https://en.wikipedia.org/wiki/Pancake_sorting
[w-nbody]: https://en.wikipedia.org/wiki/N-body_simulation
[w-euler]: https://en.wikipedia.org/wiki/Semi-implicit_Euler_method
[w-norm]: https://en.wikipedia.org/wiki/Matrix_norm
[w-power]: https://en.wikipedia.org/wiki/Power_iteration
[w-mandelbrot]: https://en.wikipedia.org/wiki/Mandelbrot_set
[w-netpbm]: https://en.wikipedia.org/wiki/Netpbm
[w-fasta]: https://en.wikipedia.org/wiki/FASTA_format
[w-lcg]: https://en.wikipedia.org/wiki/Linear_congruential_generator
[w-kmer]: https://en.wikipedia.org/wiki/K-mer
[w-complement]: https://en.wikipedia.org/wiki/Complementarity_(molecular_biology)
[w-spigot]: https://en.wikipedia.org/wiki/Spigot_algorithm
[i498]: https://github.com/DominicBurkart/marigold/issues/498
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i502]: https://github.com/DominicBurkart/marigold/issues/502
[i503]: https://github.com/DominicBurkart/marigold/issues/503
[i504]: https://github.com/DominicBurkart/marigold/issues/504
[i519]: https://github.com/DominicBurkart/marigold/issues/519
[i524]: https://github.com/DominicBurkart/marigold/issues/524
