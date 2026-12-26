# tsp_christofides

- Issue: [#406](https://github.com/DominicBurkart/marigold/issues/406)
- Reference: Nicos Christofides, "Worst-case analysis of a new heuristic for
  the travelling salesman problem", Report 388, Graduate School of Industrial
  Administration, CMU, 1976, as cited by the Wikipedia article
  [Christofides algorithm][chr-wiki]
  ([the report][chr-report], the link the article gives; the Internet
  Archive copy of 21 July 2019 was fetched and is an 11-page PDF with this
  title, dated February 1976, numbered 388)
- Canonical complexity: O(n^3) with a polynomial-time minimum-weight perfect
  matching; the tour is within a factor of 3/2 of optimal on metric instances
  (the Wikipedia article)
- Analyzer estimate: O(1), exact O(5), exact space O(5), cardinality 1, does
  not collect input

What is canonical. The program does the steps the Wikipedia article lists, in
order: a minimum spanning tree (Prim, one vertex per fold step), the set of
odd-degree vertices, a minimum-weight perfect matching on those vertices,
the union of tree and matching as an Eulerian multigraph, an Eulerian circuit
(Hierholzer's algorithm, lowest-index neighbour first), and shortcutting the
repeated vertices. The program is
`range(0, 9).fold(mst_start, prim_step)` followed by
`.map(add_matching).map(euler_circuit).map(shortcut).map(finish)`. The fold
state is one `[i64; 146]` array (the 10 x 10 multigraph, the visited mask,
weights and the circuit). The fold steps are algorithmic steps; each of the
four maps is a whole phase of the algorithm, not a step.

What is simplified. The matching is brute force: `match_cost` recurses over
bitmasks of odd vertices, pairing the lowest vertex with every other one. It
is exponential in the number of odd vertices. That is acceptable only at
N = 10 (at most 945 matchings for 10 odd vertices, here 105 for 8), and a
polynomial implementation would use Edmonds' blossom algorithm. Among
equal-weight matchings it keeps the pair with the lowest partner index.

Results on the pinned instance, from an independent Python re-implementation
that follows the same tie-breaks (`matches_independent_python_reference`):

- MST weight 61. Kruskal's algorithm gives 61 too
  (`mst_weight_matches_kruskal`, a Rust Kruskal) and so does the Python Prim.
- Odd-degree vertices `{0, 2, 3, 5, 6, 7, 8, 9}`, reported as the bitmask 1005
  in output element 12.
- Matching weight 39. The test enumerates all 105 perfect matchings of those
  eight vertices and checks that 39 is their minimum and that some matching is
  heavier (`matching_weight_is_the_minimum_over_every_perfect_matching_of_the_odd_vertices`);
  the Python enumeration also gives 39.
- Tour `0 2 7 9 3 5 8 6 4 1`, length 90. The 3/2 guarantee on this instance is
  90 <= 126 = 1.5 * 84, with ratio 1.071
  (`tour_is_within_three_halves_of_the_optimum_and_not_below_it`). The tour is
  also no longer than MST + matching = 100.

The output array holds the tour (elements 0..10), the MST weight, the
matching weight and the odd mask.

[chr-wiki]: https://en.wikipedia.org/wiki/Christofides_algorithm
[chr-report]: https://apps.dtic.mil/dtic/tr/fulltext/u2/a025602.pdf
