# Round 1, agent `sim`: resumable simulation and the two campaigns

Branch `round1/sim`, base 2b29fa5.

## Headline

- `simulate_game()` can now be played in pieces (`resume`, `file`); pieces give the identical game to one run.
- **Full campaign: 333 of 333 stages played, finished, every invariant held** (2,338 checks, 0 failed).
- **Short campaign: 256 of 256 stages played, finished, every invariant held** (1,799 checks, 0 failed), with two seeds.
- No error and no invariant failure stopped a run, so there is no engine fix in this branch.
- The runs are weaker evidence than "the campaign plays" suggests; see "What the runs do not show".

## Resume design

`simulate_game(name, stages, seed, map, moves, budget, max_units, combat, resume = NULL, file = NULL)`

- All earlier arguments, defaults and returned elements are unchanged. Two elements are added to the returned list:
  `settings` (`seed`, `moves`, `budget`, `max_units`, `combat`) and `rng` (the `.Random.seed` at the end of the last
  stage played).
- `resume`: an earlier returned value, or the path of a file one was saved to. The run continues from its game, checks,
  counters, settings and random number state. With `resume`, `name`, `seed`, `map`, `moves`, `budget`, `max_units` and
  `combat` are not read (a test pins this); `stages` is the number of stages to add. `run$stages` counts all stages so far.
  Resuming a finished run returns it unchanged.
- `file`: the run is written there with `saveRDS()` after every stage, so a job that is killed loses at most the stage
  it was in. `simulate_game(resume = f, stages = n, file = f)` continues it.
- A run always stops at the "stage end" step, the same point where the uninterrupted loop counts a stage, so the
  resumed loop goes straight to `advance()`.
- Internals (not exported, next to `simulate_game()`): `simulation_start()` (set-up, unit selection, first checks) and
  `simulation_play()` (the stage loop). `simulate_game()` only sets or restores the random number state and calls them.
  The caller's `.Random.seed` is restored on exit as before.
- Equivalence proved in `tests/testthat/test-h-resume.R` (all `skip_on_cran()`): The Last Chance with combat, played
  whole, in two pieces from the returned value, and in three pieces through a file: `expect_equal` on the whole
  returned list, `expect_identical` on units, log and result. A second test: Race for Tobruk 1+1 equals 2 stages, the
  caller's random stream is untouched, new settings passed with `resume` are ignored.

Decision for the orchestrator: `stages` with `resume` means "more stages", not "total stages". Say if the other reading
is wanted.

## Campaign results

All on `open_map()` (`map = NULL`), `moves = 3`, `budget = 4`, `combat = TRUE`, one stage per call, resumed from the
checkpoint file each time (so every stage boundary was a save and a resume).

| scenario | seed | max_units | stages | finished | ok | checks failed | moves | combats | winner / level | wall time |
|---|---|---|---|---|---|---|---|---|---|---|
| Full campaign | 1 | 16 | 333 / 333 | TRUE | TRUE | 0 of 2,338 | 1,999 | 23 | none / draw, 0:0 (64.7) | 3,501 s (58 min) |
| Short campaign | 11 | 12 | 256 / 256 | TRUE | TRUE | 0 of 1,799 | 768 | 0 | none / draw, 0:0 (64.7) | 1,172 s (20 min) |
| Short campaign | 131 | 16 | 256 / 256 | TRUE | TRUE | 0 of 1,799 | 1,280 | 0 | none / draw, 0:0 (64.7) | 1,754 s (29 min) |

Checkpoints (final states, readable with `readRDS()`), per-stage timings and logs:
`/home/claude/swarm/r1/sim/scratch/full.rds`, `short.rds`, `short_seed131.rds`, `*_times.csv`
(columns: scenario, stage count, game-turn, stage, seconds, ok, log rows), `*.log`. Driver: `scratch/drive.R`
(`Rscript drive.R "<scenario>" <file.rds> <seed> <max_units> <time budget in s>`; run again with the same file to continue).

Full campaign log by case: 8.0 x1,998, 29.6 x333, 6.24 x333, 7.15 x333, 20.11 x197, 7.14 x110, 11.2 x23, 15.79 x23,
15.82 x21, 60.6 x4, 15.83 x3, 15.86 x3, 15.87 x3, 19.62 x3, 15.18, 15.81, 28.23, 32.13, 64.2 once each. Three of the
eight Axis units played were eliminated.

## Failures found

None. No R error, no rule violation escaping `random_combat()`, no invariant row with `ok = FALSE` in any of the 845
stages played.

## What the runs do not show (open points, not resolved)

1. **Short campaign has no fighting.** Its Axis set-up has 13 entries; 6 are free placements (all German units, Ariete,
   Pavia, Bologna, Brescia, Savona) that `scenario_game()` leaves unplaced and `simulate_game()` never places. Left are
   29 units in the Tripoli box and two German Oasis companies (A1318, A0817). With seed 11 all six Axis units played
   were in the Tripoli box for 256 stages. Seed 131 was chosen because it keeps both Oasis companies; they moved but
   were never adjacent to a Commonwealth unit. So the Short campaign result is a movement-and-sequence result only.
   The same holds for The Race for Tobruk (same set-up group). Needed: a placement of the free entries in the
   simulation (inside my files; not done this round because it changes which units every existing seed selects).
2. **Documentation and code disagree on `max_units`.** The roxygen text says units are chosen "from those on the map";
   the code samples from all unattached units of a side that are on the map or in a box. I left both as they were,
   since changing the code changes every earlier seed's game. Decision needed: fix the text or the sampling.
3. **Units in a box never come onto the map**, and no reinforcements, replacements or convoys appear in any log
   (cases logged over 256 stages of the Short campaign: 8.0, 29.6, 6.24, 7.15, 20.11, 7.14, 61.5, 64.2 only).
   Whether the sequence is meant to bring them without a player's call I did not establish.
4. **`open_map()` is islands of radius 2 around starting hexes.** Units cannot leave them, which is why groups that
   start more than about four hexes apart never meet.
5. **Both campaigns end 0:0, a draw**, although the Axis lost three units in the Full campaign. I did not check 64.7
   against `victory()`; flagged, not judged.
6. The seven invariants are structural. They would not notice, for example, supply never being consumed.

## Speed

Seconds per stage, 3 stages from the start, seed 1, `max_units = 16`, `combat = TRUE`, open map, machine otherwise idle:

| scenario | s per stage |
|---|---|
| Graziani's Offensive | 14.8 |
| The Italian Campaign | 13.1 |
| The Race for Tobruk | 6.7 |
| Operation Crusader | 16.0 |
| The Last Chance | 27.2 |
| The Long Retreat | 22.9 |
| Full campaign | 14.7 |
| Short campaign | 4.8 |

Whole campaigns: Full 10.5 s per stage on average (median 9.8, max 29.2; first 50 stages 11.0, last 50 stages 11.0),
Short 4.6 (max_units 12) and 6.9 (max_units 16). Time per stage does not grow with the length of the game or the log
(3,392 log rows at the end of the Full campaign). The saved run is written every stage at no measurable cost.

Profile of one stage (Full campaign, stage 2, `Rprof` at 10 ms, 14.4 s sampled; file `scratch/full_stage.prof`),
total time of package functions:

- `random_moves()` 93.8 % (the sequence itself, `advance()`, is 5.8 %)
- **`path_cost()` 76.6 %** (R/movement.R; called from `legal_moves()` -> `reachable_hexes()` 34.9 %, `cheapest_path()`
  18.2 %, `move_unit()` -> `walk_path()` 13.3 %), with `spread()` 52.8 % inside it
- **`controlled_hexes()` 31.6 %** / `enemy_controlled_from()` 16.6 % (zones of control, recomputed for every step)
- **`hex_xy()` 28.7 %** (R/hex.R; with `hex_axial()` 20.8 %, `hex_id()` 19.9 %, `hex_distance()` 21.4 %)

Below them `hexside()` 26.8 %, `cached_step_cost()` 25.7 %, `route_between()` 17.8 %, `overstacked()` 6.9 %. By self
time nothing stands out: the time is tibble construction (`tibble_quos` 42.6 % total, `glue_data` 17.5 %) and dplyr
verbs inside these small helpers, called many thousands of times.

Candidates (none done, all outside my files except the last):

1. `hex_xy()` / `hex_axial()` / `hex_id()`: return plain vectors or a matrix internally, or look coordinates up in a
   table built once for the map, instead of building a tibble on every call.
2. `hexside()` / `route_between()` / `cached_step_cost()`: index the map's sides and routes once by a `from|to` key
   (named vector or environment in the map) rather than filtering tibbles for each step.
3. `controlled_hexes()`: compute once per movement segment and pass it down; `path_cost()` and `spread()` ask again
   for every unit and step.
4. `random_moves()` (R/scenario.R, mine): it calls `legal_moves()` for the reachable hexes and then `cheapest_path()`
   to the chosen one, which searches the same ground twice, and `move_unit()` walks it a third time. Returning the paths
   from the first search would remove roughly a third of the stage. Not done: the brief asked for a report this round.

The brief's 15-35 s per stage was not what I measured for the campaigns (4.6-10.5 s); the short scenarios at the end
of the war are in that range.

## Verification

- Frozen suite: 3,355 expectations, 0 failed, 0 errors, 13 skipped. The 3 above the baseline of 3,352 are the three
  new tests of `test-h-resume.R`, counted as skips under `NOT_CRAN=false`.
- `f-simulate|h-resume` with `NOT_CRAN=true`: 94 expectations, 0 failed, 0 errors, 0 skipped (200 s).
- `g-links-maps` with `NOT_CRAN=true` (it calls `simulate_game()`): 43 expectations, 0 failed.

## Files changed

- `R/scenario.R`: `simulate_game()` gains `resume` and `file`; new internal `simulation_start()`, `simulation_play()`;
  roxygen text.
- `man/simulate_game.Rd`: regenerated.
- `tests/testthat/test-h-resume.R`: new.
- `REPORT.md`: this file.

No file outside my ownership was changed. `NAMESPACE` is unchanged (no new export).
