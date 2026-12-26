# floyd_warshall

- Issue: [#411](https://github.com/DominicBurkart/marigold/issues/411)
- Reference: Floyd 1962 (doi 10.1145/367766.368168), Warshall 1962
  (doi 10.1145/321105.321107),
  [Wikipedia](https://en.wikipedia.org/wiki/Floyd%E2%80%93Warshall_algorithm)
- Canonical complexity: O(V^3) time, O(V^2) space
- Analyzer estimate: O(1), exact O(1), cardinality 1: a single fold over the
  constant `range(0, 8)`.

The spine is a fold with one step per intermediate vertex `k`, each step
relaxing all `V^2` pairs of the flat `[i64; 64]` distance matrix. The `V^3`
lives in the step function's two nested loops and the fixed array, invisible
to the analyzer (#415, #416). The tests pin the 8-vertex range from the
program file and assert divergence from the canonical classes.

The graph is two directed rings of four vertices joined by one edge (nine
edges), so every vertex is a needed intermediate and 16 pairs are
unreachable. The run test compares the program with Bellman-Ford from every
source, and with a pinned 64-entry matrix that includes the `1000000`
unreachable sentinel. A test compares the edge list in the program text with
the oracle's. Weights are nonnegative; there is no negative-cycle case.
