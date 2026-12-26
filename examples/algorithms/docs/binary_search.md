# binary_search

- Issue: [#412](https://github.com/DominicBurkart/marigold/issues/412)
- Reference: [Binary search algorithm][binary-search]
- Canonical complexity: O(log n) per query
- Analyzer estimate: O(1), exact O(2), cardinality 1: a fold over the
  constant `range(0, 5)` and a map.

The spine is a fold with one halving round per step, over the sorted
16-element array declared in `sorted()`. Each round halves the `[lo, hi)`
interval of all 8 queries in `targets()` at once and the final map returns the
8 lower-bound indices (the first index whose element is not less than the
target). The program is a fixed-iteration fold sized for the worst case: the
interval starts with 17 candidates (0 through 16), so 5 rounds are needed and
5 is the cap. It is O(1) by construction, not a demonstration of O(log n). The
analyzer cannot see data-dependent early exit
([#429](https://github.com/DominicBurkart/marigold/issues/429)), the per-round
work lives in the fn body
([#416](https://github.com/DominicBurkart/marigold/issues/416)) and sizes are
constants ([#415](https://github.com/DominicBurkart/marigold/issues/415)).
`tests/complexity.rs` pins the 5-round prefix (derived from the program file),
the single folded state and exact O(2), and asserts the class is not `OLogN`.

The queries are `0` (below the minimum), `1` (first element), `3` (duplicate
run, returns its first index 1), `7` (unique hit), `8` (miss between
elements), `12` (duplicate run of three, index 5), `99` (last element) and
`100` (above the maximum, index 16 = length). Tests compare the result with
`partition_point`, with `binary_search().is_ok()` for found versus absent, and
with the pinned vector `[0, 0, 1, 3, 4, 5, 15, 16]`. The pinned numbers were
checked with an independent Python script. A test reads `sorted`, `targets`
and the round count out of the program text and compares them with the
oracle's constants. The cap tests simulate the same loop: 5 rounds are
correct for every target from -5 to 105 and 4 rounds are wrong for the query
`3`.

Mutations run against the program, each with `cargo test -p algorithms
--no-fail-fast`:

- Killed by the behavior tests: 4 rounds (also by the round-count pin and
  the complexity pin); mid rounded up; `lo = mid`; `hi = mid - 1`;
  `hi = mid + 1`; `<=` in the comparison (upper bound instead of lower
  bound); guard `lo <= hi`; guard removed; initial `hi` 15; changing the
  sorted element `7` to `6` or `99` to `98` (both move a query's lower bound,
  and the drift test also fails).
- Killed only by the drift test: changes that leave every lower bound
  unchanged, namely `40, 40` to `40, 41`, `70` to `71`, target `8` to `9`
  (still a miss at index 4) and target `100` to `101` (still index 16). No
  behavior test can see these; a sorted element or target change is caught by
  a behavior test only when it moves some query's lower bound or hit flag.
- Survivors, equivalent: `lo + (hi - lo) / 2` for the midpoint (same value);
  returning `hi` instead of `lo` (after 5 rounds every interval has
  `lo == hi`, so the mutation is equivalent under the cap).
- 6 rounds is output-equivalent (a spare round does nothing once `lo == hi`).
  It fails two pins, not a behavior test: the round-count drift test
  `program_data_equals_the_oracle_data` and
  `binary_search_canonical_class_is_not_representable` (the 5-round prefix
  cardinality).

[binary-search]: https://en.wikipedia.org/wiki/Binary_search_algorithm
