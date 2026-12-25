# Constructive and local-search TSP programs: shared notes

`data/tsp/cities.csv` holds the ten cities, as `id,x,y` with ids `0..10` in
row order. Distances are Manhattan distances. The programs read the file, and
their oracles use it through `src/tsp.rs`.

Nearest neighbour and Christofides read the cities through `read_file`, so they
need the `io` feature, as brute force does. Held-Karp and the local search
decode an index from a `range`, and read the file in the function that builds
their initial state. Simulated annealing, the genetic algorithm and the ant
colony also read it there, and `src/tsp.rs` asserts that the tour each returns
is optimal for the file.
