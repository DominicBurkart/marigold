# knapsack

- Issue: [#409](https://github.com/DominicBurkart/marigold/issues/409)
- Reference: [Knapsack problem](https://en.wikipedia.org/wiki/Knapsack_problem)
- Canonical complexity: O(n * W) time, O(W) space
- Analyzer estimate: O(1), exact O(2), cardinality 1: a fold over the
  constant `range(0, 14)` and a map.

The spine is a fold with one item per step. Each step is one DP row update
(`c` from `W` down to the item weight) on a `[i64; 51]` row, so the 14 items
and capacity 50 are constants. The step reads the previous row and writes a
new one, so the direction of the capacity loop does not change the result.
The `n * W` product lives in the step function's loop and the fixed row, which the
analyzer cannot see (per-item function cost:
[#416](https://github.com/DominicBurkart/marigold/issues/416); symbolic input
size: [#415](https://github.com/DominicBurkart/marigold/issues/415)). The
analyzer therefore cannot express O(n * W): the tests pin the 14-item range
and the single folded state, derived from the program file, and assert that
the reported classes differ from the canonical ones. Those tests use
`assert_ne!`, so they show a difference, not the exact class.

The run test compares the program with an enumeration of all 2^14 subsets and
with the pinned optimum 136. The optimum is not unique (three subsets reach
it), so some single-item edits leave the result unchanged. Nearby instances
have other optima: 101 without the last item, 134 at capacity 49, 1000 if the
step reads the in-place row with an ascending capacity loop (the unbounded
variant), 127 if every candidate is taken, 0 if none is. Reading the in-place
row with the descending loop is the textbook 0/1 update and gives 136, as
does reading the previous row with either loop direction. A test compares the
item arrays in the program text with the oracle's constants.
