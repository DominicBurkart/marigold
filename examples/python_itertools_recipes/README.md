# Python itertools recipes

Twelve of the recipes in the [Itertools Recipes][recipes] section of the
Python® standard library documentation, each written as a standalone
`.marigold` file in `programs/`. The collection is part of [#503][i503] and
has the three purposes [#498][i498] gives: a regression corpus for the
analyzer and the CI benches, examples of Marigold written as stream
pipelines, and a way to find language gaps.

Most of the recipes are short one-pass pipelines: count, search, keep a
suffix, slide a window, drop repeats, merge. The statuses are the ones
[#503][i503] defines:

- Three are programs: they compute what the recipe computes.
- Six are workarounds: the program runs, but a column of its data file, a
  constant, a narrower scope or a different method does a job the language
  cannot. Each page names the issue that would remove the workaround.
- Three are gap reports: the nearest program that runs computes less than
  the recipe, or does far more work than it, and a test pins what the
  analyzer reports. `roundrobin` is one of them: its program does not emit
  round-robin order.

## The twelve recipes

A recipe is implemented when `programs/<program>.marigold` exists. Every
program is named for its recipe, and every reference is to the recipe of
that name in the [Itertools Recipes][recipes] section, which has no anchor
per recipe. The same text at a fixed version is
[`Doc/library/itertools.rst` at tag `v3.15.3`][recipes-tag].

| Program           | Status     | Removed by                       | Reference |
| ----------------- | ---------- | -------------------------------- | --------- |
| `quantify`        | program    |                                  | [recipe][recipes] |
| `iter_index`      | workaround | [#499][i499] E7                  | [recipe][recipes] |
| `tail`            | workaround | [#499][i499] E8, [#502][i502] S5 | [recipe][recipes] |
| `first_true`      | program    |                                  | [recipe][recipes] |
| `subslices`       | workaround | [#499][i499] E4, in part         | [recipe][recipes] |
| `derangements`    | program    |                                  | [recipe][recipes] |
| `polynomial_eval` | workaround | [#499][i499] E7, in part         | [recipe][recipes] |
| `sliding_window`  | workaround | [#502][i502] S4                  | [recipe][recipes] |
| `unique_justseen` | workaround | [#502][i502] S1                  | [recipe][recipes] |
| `roundrobin`      | gap report | none; [#502][i502] "Not proposed" | [recipe][recipes] |
| `unique_everseen` | gap report | [#502][i502] S1 or S2            | [recipe][recipes] |
| `matmul`          | gap report | [#502][i502] S9, S2, in part     | [recipe][recipes] |

A comma means both are needed. "In part" means the rest of the difference
is under "Not proposed" in [#502][i502]: a value without a fixed size (a
slice, an integer of 7,000 digits) or, for `matmul`, a keyed join. The
three programs also differ from their recipes in smaller ways, such as a
fixed predicate; their pages list them.

The Python documentation credits the `roundrobin` algorithm to George Sakkis and
the `derangements` algorithm to Stefan Pochmann.

Every member comes from the Python documentation. A program differs from its
recipe where `docs/<name>.md` says so: a recipe takes any iterable and any
predicate, while a program reads one CSV file of integers and fixes its
predicate, target or width in the program text.

## Layout

Adding a thirteenth recipe adds these files and one row to the table above.
A change of status edits the row and the Status line of the program's page.

| File                       | Holds                                     |
| -------------------------- | ----------------------------------------- |
| `programs/<name>.marigold` | the program                               |
| `programs/<name>/`         | data the program reads with `read_file`   |
| `tests/<name>.rs`          | generator, oracle, run and analyzer tests |
| `docs/<name>.md`           | documentation of the program              |

`build.rs` finds every `programs/*.marigold` and generates a module
`python_itertools_recipes::<name>` with the program's structs and functions
as public items, `run()`, `run_in(dir)`, `SOURCE` and `INSTANCE_DIR`, and a
Criterion benchmark named `<name>` in `python_itertools_recipes_bench`.
`build.rs` is one call of the shared helper in `examples/collection_build`,
whose documentation describes what it generates. `src/lib.rs` and the bench
file are copies of the ones in `examples/karp_np_complete`.

The bench measures the default codegen whatever feature it is built with:
the helper always emits the single-future code, so `--features tokio` changes
the runtime the stream runs on and not the generated code. [#498][i498] tracks
this for every example crate.

`tests/layout.rs` fails if a program is not in the table above or lacks its
test or documentation file. `tests/common/mod.rs` holds what the test files
share: the seeded generator, CSV helpers, the proptest configuration and a
summary of the analyzer's report.

Markdown here is wrapped at 80 columns. Test names, URLs and table rows
are not broken.

## Rules for a program

1. The program implements the recipe of its name. `docs/<name>.md` states
   what it computes and where it differs from the recipe.
2. The stream carries the data, one item per record or candidate. A function
   handles one item or one fold step. No function loops over the input.
3. Where the language cannot express the recipe, the program is the closest
   stream-native form, and its documentation names the missing stage and
   links the issue. The algorithm does not move into a function.
4. State is a `struct` with named fields.
5. Every input file is written by the generator in the program's test file,
   from a fixed seed. `committed_instance_is_what_the_generator_writes`
   fails when the file and the generator disagree. To write the files again:

   ```sh
   PYTHON_ITERTOOLS_RECIPES_WRITE_INSTANCES=1 \
       cargo test -p python_itertools_recipes --all-features
   ```

6. The oracle is Rust, lives in `tests/<name>.rs` and uses a different method
   from the program. Proptest runs the program on random files with `run_in`.
   For a program whose source is a constant `range`, it checks the program's
   output or its functions instead. Each program that reads a file also has a
   test on a file that holds only the header, so the empty case does not depend
   on what proptest draws.
7. No expected value comes from running Python. The only values taken from the
   Python documentation are the `# f(x) → y` examples in the recipes' code
   block. Each is in a test named
   `example_quoted_from_the_python_documentation`.
8. The analyzer test binds the input size to `n` and asserts the canonical
   class, or pins what the analyzer reports in a test named for the gap,
   with the issue number.
9. One run pushes at least 10,000 items through the stream and takes less
   than 100 ms, because the generated benchmark uses the default sample
   size. `docs/<name>.md` records the count and the time per item, from the
   local Criterion median, with the date and the command.
10. Mutate the program, see a test fail, restore the program, and list the
    mutants in `docs/<name>.md`. A mutant that no test kills needs a test
    first. Proptest's failure persistence is off
    (`tests/common/mod.rs`), so a failing mutant leaves no
    `proptest-regressions` file behind. After restoring a program, `touch`
    it if the restore kept the old modification time, or cargo reuses the
    mutant's binary.

## Running

```sh
cargo test -p python_itertools_recipes --all-features
cargo bench -p python_itertools_recipes \
    --bench python_itertools_recipes_bench --features tokio,io
```

Without `io`, only `subslices` and `derangements` are built and tested; the
other ten read files.

`tokio,io` is the supported feature set, and `--all-features` includes it.
With `io,async-std` and without `tokio`, `roundrobin` can hang, because it
uses `select_all` ([#526][i526]). That pair was not run for this crate.

The bench runs locally with `cargo bench -p python_itertools_recipes
--features tokio,io`. No CI job runs it yet: a separate pull request under
[#503][i503] wires the bench of every collection into CI.

## Licence and trademark

The programs here are original Marigold code under this repository's
licence. Recipe names and the example inputs and outputs marked as quoted
come from the Python documentation, whose code examples are licensed under
the Zero-Clause BSD License.

"Python" is a registered trademark of the Python Software Foundation. This
collection is not affiliated with or endorsed by the PSF.

## Reference

Python Software Foundation. (n.d.). Itertools recipes. In *itertools —
Functions creating iterators for efficient looping* (Python 3.15.3
documentation). Retrieved December 24, 2026, from
<https://docs.python.org/3.15/library/itertools.html#itertools-recipes>

[recipes]: https://docs.python.org/3.15/library/itertools.html#itertools-recipes
[recipes-tag]: https://github.com/python/cpython/blob/v3.15.3/Doc/library/itertools.rst
[i498]: https://github.com/DominicBurkart/marigold/issues/498
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i502]: https://github.com/DominicBurkart/marigold/issues/502
[i503]: https://github.com/DominicBurkart/marigold/issues/503
[i526]: https://github.com/DominicBurkart/marigold/issues/526
