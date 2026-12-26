# Constructive and local-search TSP programs: shared notes

`data/tsp/cities.csv` holds the ten cities, as `id,x,y` with ids `0..10` in
row order. Distances are Manhattan distances. The exact and constructive
programs read the file, and their oracles use it through `src/tsp.rs`.

The simulated annealing, genetic and ant colony programs still carry their own
copy of the coordinates. `src/tsp.rs` runs each of them and asserts that the
tour it returns is optimal for the file. That catches a copy that differs
enough to change the tour's quality, not every difference.

Nearest neighbour and Christofides read the cities through `read_file`, so they
need the `io` feature, as brute force does. Held-Karp and the local search
decode an index from a `range`, and read the file in the function that builds
their initial state.
