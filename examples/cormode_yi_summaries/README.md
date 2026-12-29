# Summaries from Cormode and Yi

Ten stream summaries that [#503][i503] draws from Graham Cormode and Ke Yi's
book [*Small Summaries for Big Data*][book] (Cambridge University Press,
2020), each written as a standalone `.marigold` file in `programs/`. A summary
is a small state, fixed in size or growing slowly with the stream, updated
once per stream item, that answers a question about the whole stream
approximately: how many items, how many distinct keys, which keys are
frequent, which value sits at a rank.

The collection is part of [#503][i503] and has the three purposes [#498][i498]
gives: a regression corpus for the analyzer and the CI benches, examples of
Marigold written as stream pipelines, and a way to find language gaps. Its
main analyzer finding is space: every summary exists to hold a small state,
and the analyzer reports that state as `O(1)` whatever its size
([#501][i501]).

This collection is not affiliated with or endorsed by Graham Cormode, Ke Yi
or Cambridge University Press. The choice of these ten, their order and their
count are this repository's, not the book's. Nine are the subjects of sections
of Part I of the book, which has 21 sections, 2.1 to 4.4; see the [publisher's
contents page][toc]. `exponential_histogram` is not in Part I. The contents
page lists no section by that name and the book was not read, so that the
book describes it, and where, is UNVERIFIED, and this README gives no section
number for it. The book is only where the ten appear
together; no text, pseudocode, figure, table or example of the book is
reproduced here.

## The ten summaries

A summary is implemented when `programs/<program>.marigold` exists. "Section"
is the section of the book, with the number the [publisher's contents
page][toc] gives, and is blank where that page does not show it. "Paper" is
the primary paper [#503][i503] lists for the member; the full references are
at the end.

| Program                 | Status     | Removed by                                 | Section | Paper |
| ----------------------- | ---------- | ------------------------------------------ | ------- | ----- |
| `morris_counter`        | workaround | [#499][i499] E8 or [#502][i502] S2         | 2.1     | [Morris (1978)][morris] |
| `random_sample`         | workaround | [#499][i499] E7 or E8                      | 2.2     | [Vitter (1985)][vitter] |
| `k_minimum_values`      | program    |                                            | 2.5     | [Bar-Yossef et al. (2002)][baryossef], [Beyer et al. (2007)][beyer] |
| `hyperloglog`           | program    |                                            | 2.6     | [Flajolet et al. (2007)][flajolet] |
| `bloom_filter`          | workaround | [#499][i499] E4, see below                 | 2.7     | [Bloom (1970)][bloom] |
| `misra_gries`           | program    |                                            | 3.2     | [Misra and Gries (1982)][misra] |
| `space_saving`          | program    |                                            | 3.3     | [Metwally et al. (2004)][metwally] |
| `count_min_sketch`      | workaround | [#499][i499] E4, see below                 | 3.4     | [Cormode and Muthukrishnan (2005)][cm] |
| `greenwald_khanna`      | workaround | none; [#502][i502] "Not proposed"          | 4.2     | [Greenwald and Khanna (2001)][gk] |
| `exponential_histogram` | workaround | [#502][i502] S1, and [#499][i499] E7 or E8 |         | [Datar et al. (2002)][datar] |

Status follows the definitions in [#503][i503]. A "program" is the algorithm
with nothing standing in for a missing language feature. A "workaround" runs,
but a column of its data file, a constant or a narrower scope does a job the
language cannot; its page has a section "The workaround".

E4 removes the two workarounds it is listed for only if a named stream that
ends in `fold` may serve as its relation, which [#499][i499] does not say.

What stands in for the language in the other four workarounds:

- `morris_counter` is one counter with its own 64-bit generator. It shows the
  rule and not the memory saving, which needs many counters sharing a
  generator.
- `random_sample` reads each arrival's position from a column of its data
  file.
- `greenwald_khanna` keeps its summary in 128 slots. The true size of the
  summary grows with the stream, so 128 is a cap and not a bound, and no
  proposed feature removes it. The rules are the paper's, including its
  merge condition; "Where the rules come from" on its page lists three
  departures, one of which leaves the paper's space bound unproved for this
  program.
- `exponential_histogram` answers for one window, the last, where the
  algorithm answers after every arrival. It also reads each tick's arrival
  position from a `time` column, as `random_sample` does.

Four things are not counted as workarounds, and why:

- Returning the summary as one item. The summary, or the sample, is the
  algorithm's result as a whole.
- A query whose answer is a field of the returned summary, such as a key's
  counter in `misra_gries`. Where the query is a function of the program that
  no stage can call (`maybe_contains`, `frequency`), the member is a
  workaround.
- A function that takes a seed or the hash parameters as an argument so that
  the tests can vary them: `offer_with` in `random_sample`, `add_with` and
  `frequency_with` in `count_min_sketch`. No stage calls them. The stage
  calls a wrapper that passes the committed value.
- The literals that size a summary (16 counters, 64 hashes, 256 registers).
  The algorithm fixes them before the stream starts too, so a literal changes
  nothing the algorithm does. A program has no scalar parameter to hold
  them.

### Which sources were read

The implementer did not read the book: the section numbers come from the
publisher's contents page. No implementation's code was read. Of the eleven
papers under "References" six were read, each in a copy its authors or an
institution host openly:

| Paper | Copy read | Used for |
| ----- | --------- | -------- |
| Flajolet et al. (2007) | authors' copy | `hyperloglog` |
| Cormode and Muthukrishnan (2005) | authors' copy | `count_min_sketch` |
| Vitter (1985) | institution-hosted scan | `random_sample` |
| Greenwald and Khanna (2001) | authors' copy | `greenwald_khanna` |
| Datar et al. (2002) | course-hosted copy of the journal version | `exponential_histogram` |
| Metwally et al. (2004) | the authors' technical report, an extended version, not the proceedings paper | `space_saving` |

Five were not read: Morris (1978), Bloom (1970), Misra and Gries (1982),
Bar-Yossef et al. (2002) and Beyer et al. (2007). The publishers' pages
were not readable, and no copy hosted by the authors was looked for.
The four programs that rest on them (`morris_counter`, `bloom_filter`,
`misra_gries`, `k_minimum_values`) are written from the algorithms'
definitions as generally known. What their pages state about accuracy is
derived on the page or named as general knowledge, and the tests check it.
Whether the papers state the rules in the same form is marked UNVERIFIED under
"Where the rules come from" on each of those pages. For `space_saving`, only
the numbering of the results in the proceedings paper is UNVERIFIED.

Two statements on pages whose papers were read are the implementer's and not
the paper's: the one-sixth error bound of `exponential_histogram`, and the
inserted delta of `greenwald_khanna`, for which the paper's space bound is
not proved.

Background: [Streaming algorithm][wiki-streaming] on Wikipedia. Articles on
single members, where one was found:
[approximate counting][wiki-morris], [reservoir sampling][wiki-reservoir],
[count-distinct problem][wiki-kmv] (for `k_minimum_values`),
[HyperLogLog][wiki-hll], [Bloom filter][wiki-bloom], [Misra–Gries
summary][wiki-mg], [count–min sketch][wiki-cm].

## Layout

Adding a summary adds these files and one row to the table above. A change of
status edits the row and the Status line of the program's page.

| File                       | Holds                                     |
| -------------------------- | ----------------------------------------- |
| `programs/<name>.marigold` | the program                               |
| `programs/<name>/`         | data the program reads with `read_file`   |
| `tests/<name>.rs`          | generator, oracle, run and analyzer tests |
| `docs/<name>.md`           | documentation of the program              |

`build.rs` is one call of the helper in `examples/collection_build`, which
finds every `programs/*.marigold` and generates a module
`cormode_yi_summaries::<name>` with the program's structs and functions as
public items, `run()`, `run_in(dir)`, `SOURCE` and `INSTANCE_DIR`, and a
Criterion benchmark named `<name>` in `cormode_yi_summaries_bench`. The
helper's documentation describes the generated code in full. `src/lib.rs`
and the bench file have the same text as the ones in
`examples/karp_np_complete`.

The bench measures the default codegen whatever feature it is built with:
the helper always emits the single-future code, so `--features tokio` changes
the runtime the stream runs on and not the generated code. Under Cargo
resolver 2, `m!` also emits the single-future code with `tokio` or
`async-std` on ([#523][p523]), so the bench measures the code that `m!` users
get.

`tests/layout.rs` fails if a program is not in the table above or lacks its
test or documentation file. It also fails if `finalise` or `splitmix64` in a
program differs from the text in `shared/prelude.marigold`; see "Hashing".
`tests/common/mod.rs` holds what the test files
share: a SplitMix64 generator with its own copy of the constants, the
instance generators, CSV helpers, the proptest configuration and a summary of
the analyzer's report. Most instances come from `skewed_keys`, which draws a
width of 0 bits up to a given number and then a key of that width, so small
keys are frequent and a few keys are heavy.

Markdown here is wrapped at 80 columns. Test names, URLs and table rows are
not broken.

## Rules for a program

1. The program implements the summary of its name. `docs/<name>.md` states
   what it computes, which source each rule comes from and where it differs.
   "Where the rules come from" holds departures from the source's rules;
   "Differences" holds fixed parameters and limits of scope.
2. The stream carries the data, one item per event, reading or tick. A
   function handles one item or one fold step. No function loops over the
   input. A step function may loop over the summary, whose size is a literal;
   the analyzer cannot see that loop, and the page of a program with such a
   loop per item links [#416][i416].
3. Where the language cannot express the algorithm, the program is the
   closest stream-native form, and its page names the missing stage and links
   the issue. The algorithm does not move into a function.
4. State is a `struct` with named fields, or a fixed-size array of such
   structs or of scalars. A struct cannot hold an array ([#499][i499] E8).
5. A state whose slots can fill panics when they do and never drops an
   entry: the tuples of `greenwald_khanna`, the buckets of
   `exponential_histogram`, the exponent of `morris_counter`. A test checks
   each panic. A program that would misread an input value panics on it:
   `count_min_sketch` on a key at or above its prime, and
   `exponential_histogram` on a bit other than 0 or 1 or a 1 that is not
   later than the 1 before it. Two things are not checked. `random_sample`
   trusts its `position` column. The `u32` counters of `misra_gries`,
   `space_saving` and `count_min_sketch` would overflow after 2^32 events.
6. Every input file is written by the generator in the program's test file,
   from a fixed seed. `committed_instance_is_what_the_generator_writes`
   fails when the file and the generator disagree. To write the files again:

   ```sh
   CORMODE_YI_SUMMARIES_WRITE_INSTANCES=1 \
       cargo test -p cormode_yi_summaries --all-features
   ```

7. The oracle is Rust, lives in `tests/<name>.rs` and is the exact answer,
   computed directly: a count, a hash map, a set, a sort or the whole window.
   `random_sample` has no single answer; its oracle is the uniform
   distribution. A guarantee that always holds is asserted on the instance
   and, by proptest with `run_in`, on random files. A guarantee that holds
   with a probability is asserted on the instance, and as a mean over many
   seeds where the program's functions take one. A stated standard error is
   measured as a standard deviation over seeds, not only used as a tolerance.
   Each page gives the tolerance and where it comes from, and no test allows
   more than its page states.
8. Tests keep their own copies of every constant: seeds, sizes, the hash
   constants. Proptest runs from a fixed seed and writes no regression file.
9. No expected value comes from the book, a paper or another implementation.
   What is taken from a source is listed under "Credits".
10. The analyzer test binds the input size to `n` and asserts the item
    counts and the time class. A second test pins the space the analyzer
    reports and is named for [#501][i501]. On a page, "Canonical" is the
    algorithm's textbook cost, and "exact" is the analyzer's figure before
    constants are dropped.
11. One run pushes at least 10,000 items through the stream and takes less
    than 100 ms, because the generated benchmark uses the default sample
    size. `docs/<name>.md` records the count and the time per item, from the
    local Criterion median, with the date and the command.
12. Mutate the program, see a test fail, restore it, and list the mutants in
    `docs/<name>.md`.

## Hashing

Six programs need a hash or a random draw. Five use SplitMix64:
`k_minimum_values`, `hyperloglog`, `bloom_filter`, `random_sample` and
`morris_counter`. Each carries the `next` function of [Sebastiano Vigna's
`splitmix.c`][splitmix] in its own text: the same statements and constants,
with the generator's state passed in or computed from an output number in
place of the file's stored state. The file says its author has dedicated it
to the public domain and grants permission to use, copy, modify and
distribute it; it asks for no notice. It describes the generator as a
fixed-increment version of Java 8's SplittableRandom. A program cannot import
a function from a sibling file, so the eight lines are repeated;
[#502][i502] lists that under "Not proposed". `shared/prelude.marigold` holds
the one text of `finalise` and `splitmix64`, no program reads it, and
`tests/layout.rs` fails when a program's copy differs from it.
`morris_counter` has `finalise` only. `count_min_sketch` uses a
multiply-add hash modulo a prime instead.

The accuracy figures of `k_minimum_values`, `hyperloglog` and `bloom_filter`
assume hash values that are uniformly random, and those of `morris_counter`
and `random_sample` assume independent uniform draws. SplitMix64 stands in
for both and is not proved to be either; the tests measure the figures under
many seeds.

No program uses Rust's `DefaultHasher`, whose output may change between
releases. The hash is not cryptographic: someone who knows the seed can
choose keys that defeat the summaries that hash keys.

## Running

```sh
cargo test -p cormode_yi_summaries --all-features
cargo bench -p cormode_yi_summaries \
    --bench cormode_yi_summaries_bench --features tokio,io
```

Every program reads a file, so without `io` nothing but the layout test is
built. The bench is not run by CI yet: a separate pull request under
[#503][i503] adds the benches of every collection to the bench workflow.

## Credits

The programs, tests and data files are original work under this repository's
licence. Taken from sources, as facts with a citation:

- the names of the algorithms, which are the names in common use;
- the section numbers of the book, from the publisher's contents page;
- the HyperLogLog algorithm, its constants, its small-range correction and
  its standard error, from Flajolet et al. (2007), Figure 3 and section 4;
- the Count-Min structure, update, point query, parameter relations and
  guarantee, from Cormode and Muthukrishnan (2005), sections 3 and 4.1 and
  Theorem 1;
- Algorithm R and its credit to Alan Waterman, from Vitter (1985),
  section 2;
- the Greenwald-Khanna tuple, bands, insert and compress rules and space
  bound, from Greenwald and Khanna (2001), sections 2.1 to 2.3 and Figures
  2 and 3;
- the exponential histogram's buckets, merge rule, estimate and bucket
  bound, from Datar et al. (2002), section 2 and Theorem 1;
- the SpaceSaving rule and its four properties, from the technical report
  of Metwally et al., sections 3.1 and 3.2;
- the SplitMix64 `next` function, from Vigna's file.

## References

The collection's source:

Cormode, G., & Yi, K. (2020). *Small summaries for big data*. Cambridge
University Press. <https://doi.org/10.1017/9781108769938>

The members' papers. Fields were checked against the Crossref record of each
DOI; the volume numbers and editors of the two Springer proceedings were not
in the records and are left out. The year of Metwally et al. is the record's,
2004, though the proceedings are those of ICDT 2005.

- Bar-Yossef, Z., Jayram, T. S., Kumar, R., Sivakumar, D., & Trevisan, L.
  (2002). Counting distinct elements in a data stream. In *Randomization and
  approximation techniques in computer science* (Lecture Notes in Computer
  Science, pp. 1–10). Springer. <https://doi.org/10.1007/3-540-45726-7_1>
- Beyer, K., Haas, P. J., Reinwald, B., Sismanis, Y., & Gemulla, R. (2007).
  On synopses for distinct-value estimation under multiset operations. In
  *Proceedings of the 2007 ACM SIGMOD International Conference on Management
  of Data* (pp. 199–210). ACM. <https://doi.org/10.1145/1247480.1247504>
- Bloom, B. H. (1970). Space/time trade-offs in hash coding with allowable
  errors. *Communications of the ACM, 13*(7), 422–426.
  <https://doi.org/10.1145/362686.362692>
- Cormode, G., & Muthukrishnan, S. (2005). An improved data stream summary:
  The count-min sketch and its applications. *Journal of Algorithms, 55*(1),
  58–75. <https://doi.org/10.1016/j.jalgor.2003.12.001>
- Datar, M., Gionis, A., Indyk, P., & Motwani, R. (2002). Maintaining stream
  statistics over sliding windows. *SIAM Journal on Computing, 31*(6),
  1794–1813. <https://doi.org/10.1137/S0097539701398363>
- Flajolet, P., Fusy, É., Gandouet, O., & Meunier, F. (2007). HyperLogLog:
  The analysis of a near-optimal cardinality estimation algorithm. *Discrete
  Mathematics & Theoretical Computer Science, DMTCS Proceedings vol. AH*,
  127–146. <https://doi.org/10.46298/dmtcs.3545>
- Greenwald, M., & Khanna, S. (2001). Space-efficient online computation of
  quantile summaries. In *Proceedings of the 2001 ACM SIGMOD International
  Conference on Management of Data* (pp. 58–66). ACM.
  <https://doi.org/10.1145/375663.375670>
- Metwally, A., Agrawal, D., & El Abbadi, A. (2004). Efficient computation
  of frequent and top-k elements in data streams. In *Database theory – ICDT
  2005* (Lecture Notes in Computer Science, pp. 398–412). Springer.
  <https://doi.org/10.1007/978-3-540-30570-5_27>
- Misra, J., & Gries, D. (1982). Finding repeated elements. *Science of
  Computer Programming, 2*(2), 143–152.
  <https://doi.org/10.1016/0167-6423(82)90012-0>
- Morris, R. (1978). Counting large numbers of events in small registers.
  *Communications of the ACM, 21*(10), 840–842.
  <https://doi.org/10.1145/359619.359627>
- Vitter, J. S. (1985). Random sampling with a reservoir. *ACM Transactions
  on Mathematical Software, 11*(1), 37–57. <https://doi.org/10.1145/3147.3165>

[book]: https://doi.org/10.1017/9781108769938
[toc]: https://assets.cambridge.org/97811084/77444/toc/9781108477444_toc.pdf
[morris]: https://doi.org/10.1145/359619.359627
[vitter]: https://doi.org/10.1145/3147.3165
[baryossef]: https://doi.org/10.1007/3-540-45726-7_1
[beyer]: https://doi.org/10.1145/1247480.1247504
[flajolet]: https://doi.org/10.46298/dmtcs.3545
[bloom]: https://doi.org/10.1145/362686.362692
[misra]: https://doi.org/10.1016/0167-6423(82)90012-0
[metwally]: https://doi.org/10.1007/978-3-540-30570-5_27
[cm]: https://doi.org/10.1016/j.jalgor.2003.12.001
[gk]: https://doi.org/10.1145/375663.375670
[datar]: https://doi.org/10.1137/S0097539701398363
[splitmix]: https://prng.di.unimi.it/splitmix.c
[wiki-streaming]: https://en.wikipedia.org/wiki/Streaming_algorithm
[wiki-morris]: https://en.wikipedia.org/wiki/Approximate_counting_algorithm
[wiki-reservoir]: https://en.wikipedia.org/wiki/Reservoir_sampling
[wiki-kmv]: https://en.wikipedia.org/wiki/Count-distinct_problem
[wiki-hll]: https://en.wikipedia.org/wiki/HyperLogLog
[wiki-bloom]: https://en.wikipedia.org/wiki/Bloom_filter
[wiki-mg]: https://en.wikipedia.org/wiki/Misra%E2%80%93Gries_summary
[wiki-cm]: https://en.wikipedia.org/wiki/Count%E2%80%93min_sketch
[i416]: https://github.com/DominicBurkart/marigold/issues/416
[i498]: https://github.com/DominicBurkart/marigold/issues/498
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i501]: https://github.com/DominicBurkart/marigold/issues/501
[i502]: https://github.com/DominicBurkart/marigold/issues/502
[i503]: https://github.com/DominicBurkart/marigold/issues/503
[p523]: https://github.com/DominicBurkart/marigold/pull/523
