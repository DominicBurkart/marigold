# tsp_simulated_annealing

- Issue: [#406](https://github.com/DominicBurkart/marigold/issues/406)
- Reference: Kirkpatrick, Gelatt and Vecchi, "Optimization by Simulated
  Annealing", Science 220(4598):671-680, 1983,
  [doi:10.1126/science.220.4598.671][sa-doi], and the Wikipedia article
  [Simulated annealing][sa-wiki]
- Canonical complexity: O(I n) for I iterations on n cities (each move
  re-evaluates the whole tour)
- Analyzer estimate: O(1), exact O(2), exact space O(2), cardinality 1, does
  not collect input

[sa-doi]: https://doi.org/10.1126/science.220.4598.671
[sa-wiki]: https://en.wikipedia.org/wiki/Simulated_annealing
