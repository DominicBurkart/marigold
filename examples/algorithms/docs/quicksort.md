# quicksort

- Issue: [#413](https://github.com/DominicBurkart/marigold/issues/413)
- Reference: Hoare, "Quicksort", The Computer Journal 5:1, 1962, pp. 10-16
  (doi 10.1093/comjnl/5.1.10), [Quicksort][quicksort]
- Canonical complexity: O(n log n) average, O(n^2) worst
- Analyzer estimate: O(1), exact O(2), cardinality 1: a fold over the
  constant `range(0, 15)` and a map.

The spine is a fold with one partition per step. The state is a flat
`[i64; 198]` holding six independent instances of 33 slots each: a stack
pointer, 16 data slots and a 16-slot work-list of `(lo, hi)` pairs. A step
pops one range per instance, performs one Lomuto partition (last element as
pivot, not Hoare's two-pointer scheme) and pushes the sub-ranges of size 2 or
more. Every step fixes a pivot, so at most n - 1 = 15 partitions occur and 15
is the cap. This is a fixed-iteration fold sized for the O(n^2) worst case, so
the analyzer reports O(1) by construction. Data-dependent termination is
[#429](https://github.com/DominicBurkart/marigold/issues/429), the partition
work in the fn body is
[#416](https://github.com/DominicBurkart/marigold/issues/416) and constant
sizes are [#415](https://github.com/DominicBurkart/marigold/issues/415).
`tests/complexity.rs` pins the 15-step prefix from the program file, the
single folded state and exact O(2), and asserts the class is not `ONLogN`.

The six instances are fixed arrays declared in the program (the program stays
standalone): already sorted, reversed, with duplicates, all equal, a single
element (length 1) and a pair (length 2, padding left untouched). Partitions
needed, from an independent Python script: 15, 15, 14, 15, 0 and 1. Sorted and
reversed distinct input are the worst case for a last-element pivot, so the
cap is tight. Sorted and all-equal input never move data, so they check the
step bookkeeping but not the cap; the reversed, duplicate and pair instances
do move data and fail one step short. Tests compare each instance with
`slice::sort` on its first `length` elements and compare the program text with
the oracle's arrays and lengths.

Mutations run against the program, each with `cargo test -p algorithms
--no-fail-fast`:

- Killed by the behavior tests: 14 steps; `>` instead of `<` (descending);
  left or right bound `+ 3`; left or right sub-range including the pivot;
  pivot taken from the first element; final pivot swap dropped; initial range
  `n - 2`; pair not pushed (`>= 3`); the last instance never stepped; a
  changed data value in the equal or duplicates arrays; a changed length on
  the reversed, duplicates, single or pair instance.
- Killed only by the drift test: a changed length on the sorted or all-equal
  instance (16 to 15), because those instances never move data.
- Survivors, equivalent: `<=` instead of `<` (still a valid partition, equal
  keys go left); `while j <= hi` (the extra iteration compares the pivot with
  itself, and `a[hi] < a[hi]` is false); the push order of the two
  sub-ranges (the ranges are disjoint, so order does not change the result);
  pushing size-1 sub-ranges on the left, on the right or initially. The last
  one does need more pops than the cap: left singletons make the sorted
  instance need 16 pops, and right singletons make the reversed, duplicates
  and all-equal instances need 16 each, against a cap of 15. It is still
  equivalent. Every pop fixes one distinct position as pivot, so there are at
  most n = 16 pops; if there are 16, every position was a pivot, so the last
  pop is a size-1 range that pushes nothing and moves nothing. Under a cap of
  n - 1 = 15 the result equals the original's.
- 16 steps is output-equivalent (a spare step). It fails two pins, not a
  behavior test: the step-count drift test `program_data_equals_the_oracle_data`
  and `quicksort_canonical_class_is_not_representable` (the 15-step prefix
  cardinality).

[quicksort]: https://en.wikipedia.org/wiki/Quicksort
