# Craftsman: code, tests and docs of sandfront 0.3.0

Scripts and logs: `/home/claude/swarm/council/craftsman/` (`mut.py`/`mut.txt`, `dice.py`/`dice.txt`, `seeds.R`/`seeds*.txt`, `t2.R`, `t3.R`). The package was not changed. The machine was shared, so read times as ratios.

No must-fix finding. The suite does not depend on luck, but some new behaviour is not pinned by any test.

## Should fix

**1. The test for 9.33 does not test what its name says, and the code it should protect prevents a crash.**
`tests/testthat/test-f-simulate.R:85` is called "a random move goes off a full road instead of over it", but calls only `crowded_roads()` and `move_unit()`, never `random_moves()`.
Mutation: `aside <- character()` in `random_moves()` (R/scenario.R:2159). test-f-simulate, test-h-placement and test-h-resume all still pass.
The same mutant stops in a real run: `simulate_game("Operation Crusader", stages = 1, moves = 40, budget = 8, seed = 1)` gives `[9.33] The road or track in C3714 is full`. The released code finishes it, with 6 full-road hits; two runs with the settings the tests use had 0 hits.
Fix: call `random_moves()` on a small crowded map, or rename the test.

**2. Three more changes survive mutation.** All tests in the named files pass with the change undone:

| Undone | Files run |
|---|---|
| `printed_map()` keeps hexsides with one end off the map (R/map.R, `\|` back to `,`). Affects 3 sides on the whole map, 6 for `printed_map("C")` | g-links-maps, h-speed-equivalence |
| 61.8 villages use the map's `region` (R/victory.R:255, `state$map` dropped). Affects Sidi Omar C3618 | g-links-maps, h-victory, f-victory |
| `axis_in_supply()` counts a unit in Tripoli (R/victory.R:143) | h-victory, f-victory |

The hexside test in g-links-maps was loosened to "from or to on the map", which holds either way. One expectation each is enough: `hexside(printed_map(), "E4018", "E4019")$feature == "major river"`; Sidi Omar as the second place in Egypt; a lone Axis unit in Tripoli.

**3. Two answers to "Libya or Egypt".**
0.3.0 traced the printed border into `map_hexes$region`, but `in_country()` (R/scenario.R:298) keeps the old column guess when no map is given. `setup_hex_ok("anywhere in Libya", map_hexes$hex)` with and without `printed_map()` differs in 69 hexes, among them Sidi Omar C3618, Bir Scheferzen C3419 and Bir el esc Scegga C3020.
`victory()` uses both within four lines: guess for towns (R/victory.R:252), region for villages (:255). Sidi Omar scores only because the village list catches what the town list misses. `count_free_site()` (:1067) omits the map where `pool_hex_ok()` (:1042) passes it.
The help of `setup_area()` also omits the second half of the guess (rows from 42 up, to column 22).
Fix: fall back to `map_hexes$region` and delete the guess.

**4. Dead second implementation in the map index.**
`side_features()`, `best_route()`, `map_near()`, `path_step()` and `cached_weather_at()` each carry a slow path behind `index$plain` / `simple_hex()` (R/map.R:112-150, R/terrain.R:163, 180). The slope and route rules are thereby written twice, once in `index_map()` and once in the fallback.
With every fallback replaced by `stop()`, the whole suite (without the `skip_on_cran` tests) passes, so none is reached or tested. Delete them and `index$plain`.

**5. Two caches add nothing measurable.**
`path_step()` already memoises in `index$steps`; under it sit `step_cache` and `weather_cache`. Crusader, 2 stages, 12 units, user time: 14.3 s with both, 14.8 s without the weather cache, 14.1 s without either.
The ruling key F102/F36 must be kept right in two places; NEWS lists exactly that as a bug just fixed. Keep `index$steps` only. (One run per variant.)

**6. README and DESCRIPTION disagree with the data.**
- README, Limits: "Three data values could not be read ... marked `unverifiable`". `open_points` has two such rows, and only F85 is an unreadable value; F75 is a question of labels.
- README says each point has a status; 18 of 100 rows have `NA`.
- DESCRIPTION says contradictions "stay open until the user rules on them"; README says they are settled with a default.
- README and `?map_hexes` point to `audit/`, which `.Rbuildignore` leaves out of the built package.

**7. `test-f-simulate.R` dominates the suite and is not skipped on CRAN.**
About 135 s per run, against 27 s for the next slowest file and under 15 s for nearly all others. It plays all scenarios on the printed map, now the default. The new h-files use `skip_on_cran()`; this one does not. Keep one scenario always on and skip the rest.
Its `foreign_cases <- "29.61"` exemption also looks stale: three runs logged that case 0 times. It lets a failing invariant pass.

## Note

**8. `place_free_setup()` is 70 dense lines with three strategies** (R/scenario.R:1813-1882): units attached to a host, equal split, anchored fill, plus two fallbacks, all updating `state` and `made`. The `tryCatch(place_setup(...), rule_violation = ...)` idiom appears twice here and once in `setup_fill()`. One function per strategy returning `list(state, placement)` would let each be tested alone. In `victory()`, `has(places, side, hexes = places)` exists only for the Halfaya hex.

## Tried and not confirmed

- **Luck:** six files with 12 seeds and the rest with 5: no failure. Every unspecified die forced to 1, then to 6: no failure. The weather fix in test-e-sorties holds. (`skip_on_cran` tests were not part of this.)
- **Order:** files ran in alphabetical sequence in one process, and some singly, without failures; shuffled order was not tried.
- **Docs against code:** roxygen2 7.3.1 regenerates `man/` and `NAMESPACE` without a diff. Examples of the changed functions run, including `\donttest`.
- **Map claims:** roads one piece, railroad three pieces, no missing region: correct.
- **Zone cache without rulings in its key:** the mutant survives, but I found no ruling that changes a zone, so I do not count it as a gap.
- **`map = NULL` placement on open ground:** removing it also passes f-simulate and h-placement; I did not check whether results differ.
- **61.41 fallback and attaching leftovers to the headquarters:** both mutants are caught.
