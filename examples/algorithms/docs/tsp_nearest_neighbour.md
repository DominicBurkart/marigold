# tsp_nearest_neighbour

- Issue: [#406](https://github.com/DominicBurkart/marigold/issues/406)
- Reference: the Wikipedia article [Nearest neighbour algorithm][nn-wiki]. The
  Wikipedia article [Travelling salesman problem][tsp-wiki] says that
  Rosenkrantz et al. showed the factor is Theta(log |V|) for instances that
  satisfy the triangle inequality, citing Rosenkrantz, Stearns and Lewis,
  "Approximate algorithms for the traveling salesperson problem", 15th Annual
  Symposium on Switching and Automata Theory, 1974
  ([doi:10.1109/SWAT.1974.4][nn-swat]; the page numbers 33-42 come from
  Crossref, not from Wikipedia), and lists their "An Analysis of Several
  Heuristics for the Traveling Salesman Problem", SIAM Journal on Computing,
  1977 ([doi:10.1137/0206041][nn-siam]). The TSP article gives issue 5 for
  that paper; Crossref gives volume 6, issue 3, pages 563-581, September 1977,
  and this README follows Crossref. The nearest-neighbour article itself does
  not mention that bound.
- Canonical complexity: Theta(N^2) time (the Wikipedia infobox)
- Analyzer estimate: O(1), exact O(2), exact space O(2), cardinality 1, does
  not collect input

The program is `range(0, 9).fold(start, extend_tour).map(close_tour)`. The
state travels through the fold in one `[i64; 13]` array (current city,
visited bitmask, length so far, tour). Each fold step appends exactly one
city: the nearest unvisited one. The scan over the 10 cities is a `while` loop
inside `extend_tour`, because the example was written when generated functions
were `const fn`. The nine
steps are a constant, so the analyzer reports O(1) by construction, not the
canonical N^2 ([#429](https://github.com/DominicBurkart/marigold/issues/429),
[#416](https://github.com/DominicBurkart/marigold/issues/416),
[#415](https://github.com/DominicBurkart/marigold/issues/415),
[#435](https://github.com/DominicBurkart/marigold/issues/435)).

Determinism. The start city is city 0, fixed by the initial state
`[0, 1, 0, ...]` (current city 0, visited mask 1). Ties are broken by the
lowest city index, because the scan runs in index order and replaces the best
candidate only on a strictly smaller distance (`if d < best_d`). The pinned
instance has exactly one tie, at the first step: cities 1 and 2 are both at
distance 11 from city 0, and the program picks city 1
(`the_first_step_is_a_tie_that_the_lowest_index_rule_resolves`,
`matches_reference_nearest_neighbour_with_lowest_index_tie_break`).

Result: tour `0 1 8 4 6 5 3 7 2 9`, length 90, against the optimum 84 (ratio
1.071). Both values come from an independent Python re-implementation
(`matches_independent_python_reference`), and the Rust test also compares the
tour with a second Rust implementation. The output array holds the tour in
elements 0..10 and the closed length in element 10. No test asserts the
Theta(log |V|) factor; the instance is a metric (`distances_are_a_metric` in
`src/tsp.rs`), and the length is only asserted to be at least the optimum.

[nn-wiki]: https://en.wikipedia.org/wiki/Nearest_neighbour_algorithm
[tsp-wiki]: https://en.wikipedia.org/wiki/Travelling_salesman_problem
[nn-swat]: https://doi.org/10.1109/SWAT.1974.4
[nn-siam]: https://doi.org/10.1137/0206041
