# tsp_genetic

- Issue: [#406](https://github.com/DominicBurkart/marigold/issues/406)
- Reference: John Holland, "Adaptation in Natural and Artificial Systems", MIT
  Press, 1992 (the edition the Wikipedia article lists;
  [doi:10.7551/mitpress/1090.001.0001][ga-doi]), and the Wikipedia article
  [Genetic algorithm][ga-wiki]. Order crossover (OX1) is implemented as
  described in the Wikipedia article [Crossover (evolutionary
  algorithm)][ox-wiki], which attributes it to Davis and cites Lawrence Davis,
  "Handbook of Genetic Algorithms", Van Nostrand Reinhold, 1991.
- Canonical complexity: O(G P n) for G generations and population P (each
  child re-evaluates tours of length n)
- Analyzer estimate: O(1), exact O(2), exact space O(2), cardinality 1, does
  not collect input

[ga-doi]: https://doi.org/10.7551/mitpress/1090.001.0001
[ga-wiki]: https://en.wikipedia.org/wiki/Genetic_algorithm
[ox-wiki]: https://en.wikipedia.org/wiki/Crossover_(evolutionary_algorithm)
