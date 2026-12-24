# Round 2, agent `perf`: speed of paths, hexes and zones of control

Branch `round2/perf`, base 47c1955. Pure performance change: no exported signature, default, return value or logged
case was changed. One operations stage of a simulated game went from 13-20 s to 1.2-1.7 s.

## Result

All timings on the shared 4-core machine while other agents were running (load average 1.6-2.0), so read them as
ratios. "Before" is the base commit installed in `scratch/baselib`, "after" is this branch.

### Per simulated stage (`Operation Crusader`, seed 2, `max_units = 10`, `combat = TRUE`)

| map | | set-up | stage 1 | stages 2-3, each |
|---|---|---|---|---|
| open map (`map = NULL`) | before | 9.5 s | 18.5 s | 13.1 s |
| | after | 6.5 s | 1.2 s | 1.3 s |
| `printed_map()` | before | 3.3 s | 20.1 s | 17.8 s |
| | after | 1.7 s | 1.4 s | 1.7 s |

Whole `simulate_game()` calls, set-up included:

| call | before | after |
|---|---|---|
| Crusader, 1 stage, 10 units, open map | 21.3 s | 3.5 s |
| Crusader, 1 stage, 10 units, printed map | 22.6 s | 3.7 s |
| The Last Chance, 3 stages, 16 units, open map | 100.1 s | 21.2 s |
| The Race for Tobruk, 2 stages, 16 units, printed map | 44.5 s | 11.5 s |

Set-up (`scenario_game()`, not my file) is now the larger part of a short run: 11.4 s of 19.2 s in The Last Chance.

### Per call, on `printed_map()` (mean of 300 random hexes or neighbour pairs)

| function | before | after |
|---|---|---|
| `hex_xy()` | 0.69 ms | 0.013 ms |
| `hex_id()` | 0.86 ms | 0.020 ms |
| `hex_distance()` | 2.84 ms | 0.017 ms |
| `hex_neighbours()` | 0.78 ms | 0.017 ms |
| `hex_terrain()` | 0.93 ms | 0.090 ms |
| `hexside()` | 6.14 ms | 0.070 ms |
| `route_between()` | 5.02 ms | 0.050 ms |
| `path_cost()`, one step, first time | 25.0 ms | 0.89 ms |
| `path_cost()`, one step, repeated | 19.6 ms | 0.23 ms |
| `reachable_hexes()`, budget 4, first time | 1,049 ms | 25 ms |
| `reachable_hexes()`, budget 4, repeated | 1,326 ms | 4.8 ms |
| `controlled_hexes()`, Crusader set-up, both sides | 7.1 s | 0.7 s |
| the same, game unchanged | 12.4 s (with `enemy_controlled()`) | 0.01 s |

## What changed

`R/hex.R`
- `hex_xy()`, `hex_distance()`, `hex_neighbours()`, `hex_ring()` work on plain vectors through two internal helpers,
  `hex_column()` and `hex_row()` (base `substr()`), instead of building a tibble per call. `hex_axial()` is replaced by
  `hex_slant()`. `hex_xy()` still returns the same tibble, built with `tibble::new_tibble()`.

`R/map.R`
- `hex_id()` uses `grepl(perl = TRUE)` and the helpers above.
- New internal `map_index()`: the map is indexed once (environments keyed by hex and by `from|to`: row of each hex,
  features of each hexside in both directions, best open route of each link, plus lazily filled neighbours and steps).
  The index is NOT stored on the map. It lives in a package environment holding the four most recently used maps and
  is found by `identical()` on `map$hexes`, `map$sides` and `map$routes`, which is a pointer comparison when the map is
  the same object. So the map's structure, printing and equality are untouched, and a map edited by hand
  (`map$routes$state[i] <- "destroyed"`) is indexed afresh. Building the index of `printed_map()` takes about 15 ms.
- `hex_terrain()`, `hexside()`, `route_between()` look up the index for single hexes. For anything else (vectors, `NA`,
  empty strings, a hex name containing `|`) they run the original dplyr code, kept verbatim as the fallback.

`R/terrain.R`
- `path_cost()` takes each step from `path_step()`, which remembers the step in the map's index under the key
  `from|to|mover|weather kind|weather sections|minefield|engineers|cpa|off road`. On a miss it calls the unchanged
  `cached_step_cost()` / `step_cost()` with the same arguments in the same order as before.
- `spread()` (behind `cheapest_path()` and `reachable_hexes()`) calls `path_step()` directly and takes the
  neighbours from the index; the search order and tie-breaking are unchanged.
- `cached_step_cost()` builds the same key with `vapply()`; `weather_at()` (not my file) is called through a memo.

`R/movement.R` (only `controlled_hexes()`)
- Uses the index, and remembers the result for the last six (game, side, active rulings) combinations. The game is
  compared with `identical()` on every element except `log`. I read the whole call tree (`combat_units()`,
  `with_attached()`, `stock()`, `usable_supplies()`, `strength_in()`, `raw_points()`, `unit_mover()`, `unit_cpa()`,
  `raider_limits()`, `truck_cpa()`): it reads units, strength, supplies, options, map, weather and rulings, never the
  log, the dice or anything else that changes.

`tests/testthat/test-h-speed-equivalence.R` (new, 264 expectations, 0.3 s)
- Pins values on `example_map()` (taken from the base commit; the file passes unchanged against the base build),
  compares `hexside()` / `route_between()` / `hex_terrain()` with a plain search of the map's tibbles on both maps
  (structural, so it survives the map corrections of this round), and checks that an edited map and a changed game
  are looked up afresh.

No dependency added. `tibble::new_tibble()` is called with `tibble::` because `R/sandfront-package.R` is not mine.

## Proof of identical results

`scratch/reference.R` (fixed seeds) was run on the base build twice and on the final build; `scratch/compare.R`
compares with `identical()`. All seven result files are identical, base run 1 = base run 2 = final:

| file | content | objects compared |
|---|---|---|
| `hex.rds` | `hex_xy`, `hex_name`, `hex_id`, `hex_distance`, `hex_neighbours`, `hex_ring`, `hexes_adjacent`, `hex_same`, `hex_terrain`, `hexside`, `route_between` on 4,009 random hexes (rows 0-60, columns 0-36 and 99, all sheets, overlap hexes), 13 box/odd/`NA` names, 1,502 printed-map hexes, 800 marked hexsides and 800 route links in both directions, 1,980 example-map pairs, a map with unbuilt and destroyed routes, three maps and their print-out | 10,646 |
| `path.rds` | `path_cost()` for 400 paths on `example_map()` and 600 on `printed_map()` (7 movers, 5 weathers, minefields, engineers, cpa 10/20/45, `off_road`, jumps), 32 `reachable_hexes()` and 32 `cheapest_path()` calls with `avoid` and `stop_at` | 9,071 |
| `zoc.rds` | `controlled_hexes()`, `enemy_controlled()`, `exerts_zoc_into()`, `legal_moves()` for 8 synthetic games, Crusader and The Italian Campaign on the printed map, a rainstorm | 65 |
| `sim1.rds`, `sim2.rds` | the two runs named in the task (open map and `printed_map()`), whole result | 52 each |
| `sim3.rds`, `sim4.rds` | The Last Chance, 3 stages, 16 units; The Race for Tobruk, 2 stages, 16 units, printed map | 56, 52 |

`scratch/extra.R` adds 102 edge-case objects (named paths, factors, `NULL`, vectors, `NA`, empty names, seven
edited maps visited twelve times in turn, duplicate and `NA` rows in sides, routes and hexes, six alternating games, a ruling): identical.

Frozen suite: 3,619 expectations (3,355 + 264 new), 0 failed, 0 errors, 13 skipped. The slow simulation tests
(`test-f-simulate.R`, outside the frozen suite): 69 expectations, 0 failed.

## Things that are not byte-identical, all outside normal use

1. `hex_id()` now uses PCRE instead of ICU for `^[A-E]\d{4}$`. A name with non-ASCII digits (for example Arabic-Indic
   digits) counted as a hex before and gave a name full of `NA`; it is now left unchanged.
2. `path_cost()` with a path that contains a name that is not a hex (for example `"Cairo"`) still stops with
   "missing value where TRUE/FALSE needed", but the wrapping purrr message names `map()` instead of `map2()`.

## Looks like a correctness bug (reported, not fixed)

**The step cache ignores rulings.** `cached_step_cost()` keys only on the arguments of `step_cost()`, but
`step_cost()` also reads rulings F102 (road across an escarpment) and F36 (enemy minefield with engineers). The first
ruling used in an R session is kept for every later game. Present in the base commit; I kept it exactly (my step memo
can only hit where the old cache would hit), because fixing it changes results.

```r
map <- example_map()
map$routes <- rbind(map$routes, tibble::tibble(from = "C2208", to = "C2207", type = "road", state = "open"))
ask <- function(choice) rlang::with_options(sandfront.rulings = list(F102 = choice),
                                            path_cost(map, c("C2208", "C2207"), "motorized"))
direct <- function(choice) rlang::with_options(sandfront.rulings = list(F102 = choice),
                                               step_cost("heavy vegetation", "up escarpment", "road", "motorized"))
direct("B")$allowed  # FALSE, case 8.42
direct("A")$allowed  # TRUE, cp 0.5
ask("B")$allowed     # FALSE
ask("A")$allowed     # FALSE: should be TRUE, the answer for ruling B was cached
```

Fix when wanted: add `ruling("F102")` and `ruling("F36")` to the key in `cached_step_cost()` and to the key in
`path_step()` (both in `R/terrain.R`).

## Remaining hot spots (profile of The Last Chance, 3 stages, 16 units, 19.2 s)

| function | share | file |
|---|---|---|
| `scenario_game()` (set-up): `add_units()` 47 %, `unit_strength()` 25 %, `strength_of()` 16 % | 59 % | `R/scenario.R` and others (`sim2`) |
| `overstacked()` -> `stack_ok()` -> `stack_points()`, called after every move | 16 % | `R/sequence.R` |
| `advance()` (`leave_step()`, `current_step()`) | 10 % | `R/sequence.R` |
| `random_combat()` / `close_assault()` | 7 % | `R/scenario.R`, `R/battle.R` |
| `strength_in()` (a dplyr `filter()` per call) | 6 % | `R/game.R` |
| `spread()` 4 %, `path_step()` 3 %, `controlled_hexes()` 3 % | | mine |

Needs from others, none blocking:
- `sim2`: `random_moves()` still searches the same ground three times (`legal_moves()`, `cheapest_path()`,
  `move_unit()`); this is now cheap (repeats are memo hits), so it no longer matters much. Set-up is the next target.
- `combat_units()` (`R/movement.R`, not mine to change) runs `with_attached()` for every unit; it is most of what is
  left in a first `controlled_hexes()` call.
- `on_map()` and `weather_at()` use stringr and `if_else()` on single values; base `grepl()` would be about 20 times
  faster there.

## Files

- Changed: `R/hex.R`, `R/map.R`, `R/terrain.R`, `R/movement.R` (`controlled_hexes()` and `zone_cache` only).
- Added: `tests/testthat/test-h-speed-equivalence.R`, `REPORT.md`.
- Scratch (not committed): `/home/claude/swarm/r2/perf/scratch/` with `reference.R`, `compare.R`, `extra.R`,
  `bench.R`, `bug.R`, `ref_base/`, `ref_base2/`, `ref_new/`, `compare_final.txt`.

## For the orchestrator

- Nothing to decide for the merge. The memos are keyed on map and game content, so the map corrections of this round
  need no change here.
- Decide whether the ruling leak in the step cache should be fixed (it changes results where F102 or F36 differ
  between games in one session).
