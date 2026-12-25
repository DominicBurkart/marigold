# tsp_lkh

**This is not LKH-3.** It is a simplified Lin-Kernighan-style local search:
the file name keeps the issue's label.

- Issue: [#406](https://github.com/DominicBurkart/marigold/issues/406)
- Reference: Shen Lin and Brian W. Kernighan, "An Effective Heuristic
  Algorithm for the Traveling-Salesman Problem", Operations Research
  21(2):498-516, 1973 ([doi:10.1287/opre.21.2.498][lk-doi]), and the Wikipedia
  article [Lin-Kernighan heuristic][lk-wiki]; Keld Helsgaun, "An effective
  implementation of the Lin-Kernighan traveling salesman heuristic", European
  Journal of Operational Research 126(1):106-130, 2000
  ([doi:10.1016/S0377-2217(99)00284-2][lkh-doi]), as the Wikipedia article
  cites it; and Keld Helsgaun, "An Extension of the Lin-Kernighan-Helsgaun TSP
  Solver for Constrained Traveling Salesman and Vehicle Routing Problems",
  Technical Report, Roskilde University, 2017, as named on the
  [LKH-3 page][lkh3-page]
- Canonical complexity: heuristic local search with no polynomial worst-case
  bound; per pass, a 2-opt neighbourhood scan is O(n^2)
- Analyzer estimate: O(1), exact O(2), exact space O(2), cardinality 1, does
  not collect input

What it implements: the program is
`range(0, 30).fold(seeded_start, improve_once).map(with_length)`. The start
tour is a Fisher-Yates shuffle of the cities 1..9 driven by an LCG with seed
982 (city 0 stays in position 0). Each fold step is one best-improvement pass:
it evaluates every 2-opt reversal of positions `i..=j` (`1 <= i < j <= 9`)
and every Or-opt move (a segment of 1, 2 or 3 cities moved to any other gap,
in either orientation), scans them in a fixed order, and applies the one with
the strictly shortest resulting tour, or leaves the tour unchanged at a local
optimum. Thirty rounds is a cap; the pinned run makes 5 improving steps and is
at a fixed point afterwards.

What it lacks, compared with the Lin-Kernighan heuristic and with LKH-3. There
is no variable-depth alternating-trail search (the depth-limited step of
Lin-Kernighan), so the moves are only the fixed 2-opt and Or-opt
neighbourhoods. Compared with the LKH pages: no 5-opt sequential basic move
(LKH-1) or k-opt sub-moves (LKH-2), no alpha-nearness candidate sets, no
trials or restarts, and none of the constraint handling that LKH-3 adds for
constrained TSP and vehicle routing problems. The quality shown here says
nothing about LKH-3. The feature list comes from the LKH and LKH-3 pages as
archived by the Internet Archive; the host itself did not answer from the
machine used for this work.

Result: start tour `0 7 5 6 8 2 3 9 1 4` (length 124) improves to
`0 2 7 9 5 3 8 4 6 1`, length 84, which equals the optimum for this seed. Both
tours and the five improving steps come from an independent Python
re-implementation (`seeded_start_matches_independent_python_reference`,
`matches_independent_python_reference`); the Rust tests also run a second
Rust best-improvement search and compare the final tour and the number of
improving steps
(`matches_reference_best_improvement_search_and_converges_before_the_round_cap`)
and check exhaustively that no 2-opt or Or-opt move improves the result
(`result_is_a_two_opt_and_or_opt_local_optimum`).

Seed choice, stated plainly. The seed was chosen by a Python sweep over the
seeds 1 to 1499, to make the mutation tests below sensitive. The history:

- Seed 12345 (first version). Of the five move-class mutants named below it
  left two alive: an Or-opt gap range one position short, and Or-opt without
  the reversed orientation. It also left alive the Or-opt segment limit of 2
  cities and `range(0, 5)`.
- Seed 224 (commit 4461ed8). Killed those two but left alive the 2-opt range
  `j` one short (a move-class mutant) and the 2-opt `<=` plateau mutant.
- Seed 624 (commit 76d0b06). Killed all five move-class mutants named below, but
  it also left alive removing the start shuffle's swap (all three lines; the
  identity tour reaches the same final tour in 4 steps) and the Or-opt segment
  limit of 2 cities (`while len <= 3` changed to `<= 2`). An earlier version
  of this README listed the swap removal as killed; that was true at seed 224
  and false at seed 624.
- Seed 982 (this version). Pinned.

The five move-class mutants are: removing 2-opt, removing Or-opt, removing the
reversed Or-opt orientation, shortening the Or-opt gap range by one, and
shortening the 2-opt range `j` by one. The comparisons in this section are of
the ordered city sequence, which is what the tests compare. Seeds 624 and 982
are the only two of the 1499 swept seeds for which all five change the final
sequence. Seed 982 was preferred over 624 because, on the program file, it
also kills removing the swap (all three lines) and the Or-opt segment limit of
2 cities, which seed 624 leaves alive. The single swap-line edits give a
non-permutation start at any seed and are always caught. With seed 982 two
mutants still survive behaviourally (see the mutation list): limiting Or-opt
segments to 1 city, and `range(0, 5)`.

Orientation caveat. A tour is a cycle, and at seed 982 three of the killed
mutants end at the mirror image of the pinned tour (positions 1 to 9
reversed): `0 1 6 4 8 3 5 9 7 2`, the same cycle traversed backwards, length
84. They are the swap removal (the identity start), the 2-opt range `j` one
short, and the 2-opt `<=` mutant. Their kills depend on the tests comparing
the ordered sequence. Compared as cycles (the canonical form is the smaller of
the tour and its reverse after city 0), only seed 624 of the 1499 changes the
cycle for all five move-class mutants (at 982 the 2-opt `j` mutant ends in the
same cycle), and at 624 the swap removal ends in the same cycle. So no swept
seed makes all five move-class mutants and the swap removal change the cycle,
and a test comparing cycles would let the swap removal survive at the pinned
seed.

The sweep was re-run to check the figures. Over the seeds 1 to 1499 the local
search ends at length 84 for 1383 seeds and at 90 for 116; over the seeds 1 to
399 it ends at 84 for 373 and at 90 for 26. The pinned result (length 84, the
optimum) is therefore not evidence about the algorithm's typical quality: the
seed was chosen for mutation sensitivity, and a length of 84 is what most
seeds give on this one small instance, which says little about larger
instances or about LKH-3.

[lk-wiki]: https://en.wikipedia.org/wiki/Lin%E2%80%93Kernighan_heuristic
[lk-doi]: https://doi.org/10.1287/opre.21.2.498
[lkh-doi]: https://doi.org/10.1016/S0377-2217(99)00284-2
[lkh3-page]: http://webhotel4.ruc.dk/~keld/research/LKH-3/
