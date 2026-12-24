# Round 2, agent `sim2`: free set-up placement in the simulation, and `victory()` against sections 60 to 64

Branch `round2/sim2`, base 47c1955.

## Headline

- `simulate_game(place_free = TRUE)` places every set-up entry that has no printed hex. Operation Crusader: 102 more
  units on the map, 0 entries left waiting. Short campaign: 150 more units (Axis 2 -> 98 on the map), 0 left waiting.
- Operation Crusader played to the end with it (23 stages): 138 moves, **10 combats**, every invariant held.
- Short campaign, 45 stages on the printed map: 185 moves, **11 combats**, every invariant held. The same game on
  `open_map()`: 225 moves, **0 combats**, because the open map is islands that do not join (see D).
- `victory()`: 34 end states built by hand. 1 mismatch fixed (60.81, Halfaya Pass hex), 4 mismatches or gaps reported
  and not changed, 6 points where the rule is silent or has two readings.
- Default of `place_free` is `FALSE` in this branch. My recommendation is to switch it on later, not now (reasons below).

## A. Free placement

### What was added

- `simulate_game(..., place_free = FALSE)`: new last argument. `FALSE` is the old behaviour and gives the same game for
  every seed as before. The result has a new element `placement`: `NULL` without placement, otherwise a tibble with one
  row for each entry and hex (`entry`, `side`, `unit`, `at`, `hex`, `units`, `loose`, `attached`).
- `place_setup(state, entry, hex, units, parent = NULL)`: new argument `parent`. The units start attached to a unit of
  their side that already stands in the hex, and the stacking limit is checked after that. Refused with a rule violation
  (59.2) if the parent is in another hex or of the other side. Without `parent` nothing changes.
- Internal, next to `simulate_game()`: `setup_candidates()` (the hexes offered for an entry), `setup_fill()` (fills
  hexes through `place_setup()`), `setup_gather()` (attaches the units of an entry in a hex to its headquarters with
  `setup_attach()`), `place_free_setup()` (the loop over the entries), `open_ground()` (the body of `open_map()`, so
  that a provisional open map over all hexes of `map_hexes` exists while units are placed; `open_map()` returns what it
  returned before).

Every unit reaches the map through `place_setup()`. A refusal by the engine (`rule_violation`) makes the simulation try
the next hex; no check is bypassed.

### How a hex is chosen

1. Candidates of an entry: the hexes of its area (`setup_area()`, checked again with `setup_hex_ok()`), that are hexes of
   the map played, and that hold no enemy unit. With `map = NULL` the hexes of `map_hexes` stand in for the map, so no
   unit starts in the sea.
2. The entries with the fewest candidates go first (ties in listed order); entries that start attached to an Italian
   division go last, as their host must stand first.
3. The candidates are shuffled with the seed of the run. The first unit of the entry (its headquarters if it has one)
   goes to the first hex that takes it. The other units fill that hex and then the nearest candidates, as stacking
   allows. If units are left, two more starting hexes are tried and the best of the three is kept.
4. Units still left start attached to the entry's headquarters in its hex (step used for the Trento division, whose 18
   counters do not fit its two hexes otherwise).

### Rule cases that bound it

| Case | What it restricts | How it is respected |
|---|---|---|
| 59.2 | An entry stands in its listed hex or hexes; units given several hexes are divided freely within stacking | Area from `setup_area()`; stacking by `place_setup()` -> `overstacked()` (9.14, 9.25) |
| 59.2 | Units in one hex may be attached or detached freely at the start | Used only in step 4 and for 62.41, through `setup_attach()` and `parent` |
| 61.41 | Germans within one hex of El Agheila and not east of it; Ariete within two; Pavia, Bologna, Brescia and Savona between Ras el Ali and Nofilia, "at least two hexes apart" | Area as above; distance by `place_setup()` (see two readings below) |
| 61.31 | Triangle Tocra, Er Regima, Benghazi; within one hex of Alexandria and of Mersa Matruh; any Cairo hex | Area as above |
| 61.38 | Units set up in Cairo and Alexandria are held | `place_setup()` marks them; a test pins it |
| 62.41 | Trento in C4606 and/or C4706; Trieste "about equally" over three hexes; triangle of Savona; within one hex of Bardia; two tank battalions attached to any Italian infantry division | Area as above; see below for "about equally" and the host |
| 62.31 | Within one hex of Tobruk | Area as above |
| 60.31, 60.43 | Anywhere in Libya; anywhere on map A or B; within 3 hexes of C0716; anywhere on map D or E; Alexandria, Cairo and Helwan hexes | Area as above |
| 63.31, 63.41 | Within one or two hexes of E2403 and of El Alamein; anywhere on map D; anywhere on maps A to D | Area as above |

### Two readings, both kept

- **61.41, "at least two hexes apart".** `place_setup()` asks that the division headquarters (stacking 5 or more) are
  more than two hexes from each other. The text does not say whether all units of a division must keep the distance,
  nor whether "at least two" means a distance of 2 or of 3. The simulation first tries the stricter reading: every hex
  used by one division more than two hexes from every hex used by another. The 56 land hexes of the stretch do not
  always hold four divisions that way; what is left is placed under the headquarters reading and marked
  `loose = TRUE` in `placement` (seed 1 of the Short campaign: 1 row; seed 3: all four rows of Savona).
- **62.41, "any Italian Inf Div".** `place_setup()` accepts any Italian unit of stacking 5 or more as host, Ariete
  included. The simulation does not offer a host whose order of battle sheet is titled "Armored" (or "Tank Command").
  Whether Trento and Trieste (sheets "Motorized Infantry Division") and the "Semi-motorized" divisions count as
  infantry divisions is not stated; all of them are offered.

### What the rules leave open (choices of the simulation, not rules)

1. **Enemy.** No set-up case names a distance from the enemy for units (only dumps have one, 60.34). The simulation
   avoids hexes that hold an enemy unit and nothing more; a unit may start next to the enemy. `place_setup()` itself
   does not refuse an enemy-held hex; 8.13 is a movement rule and I did not apply it to the set-up.
2. **Terrain.** No set-up case names terrain a unit may not start in. Only "a hex of the map" is asked.
3. **Order.** Who places first is not stated. Fewest candidates first is my choice.
4. **Keeping an entry together.** 59.2 lets the owner divide freely. One random hex and its nearest neighbours is my
   choice; scattering every battalion on its own would be as legal.
5. **"About equally" (62.41).** Not said in what. The simulation evens out stacking points (Trieste, seed 1: 5, 7 and 7
   units). `place_setup()` does not check it.
6. **Attaching.** Whether formations start attached is the owner's choice (59.2). The simulation leaves units detached,
   as `scenario_game()` does for the fixed entries, and attaches only when an entry does not fit otherwise. Starting
   every division attached to its headquarters (5 stacking points, 9.12 and 9.13) would be closer to how the game is
   played, but changes what `max_units` counts and how stacks move. Decision for the orchestrator.
7. **Not placed at all:** freely placed dumps, trucks, supplies, fortifications, air facilities and minefields
   (`setup_pools()`). The task named unit entries; these still wait.

### Should the default be on?

Kept `FALSE` in this branch. Reasons:

- The task asked that all current defaults give the same results; every existing test passes unchanged.
- Cost: placement takes 35 to 75 s for each scenario (Graziani 35 s, Crusader 48 s, Short campaign 59 s, Last Chance
  75 s), nearly all of it `overstacked()` inside `place_setup()`, which recounts every stack of the map on each call
  (0.6 s with 240 units). `test-f-simulate.R` starts eight scenarios; with the default on it would run about 7 minutes
  longer.
- With the default on, every seed gives another game, so the round 1 results cannot be reproduced without the argument.

Recommendation: switch the default on once `overstacked()` can be asked for one hex (need for `perf` or the owner of
`R/sequence.R`: `place_setup()` only needs `stack_ok(state, hex)` for the hex it fills). Until then call it with
`place_free = TRUE` for evidence runs. The evidence in D shows that without it the campaign scenarios test very little.

## B. `max_units` and `stages`

- **`max_units`: documentation changed, code unchanged.** The code samples from the unattached units of a side on the
  map or in an off-map box; the text said "on the map". Changing the code would change the game of every seed, and
  boxed units are legitimately part of the set-up, so the text now says what the code does, and adds that a unit in a
  box is played but never moved by the simulation.
- **`stages` with `resume`: documented** in the description and in `@param stages`: it is always the number of stages
  played in this call, so with `resume` it is the number added; the total is `stages` of the result. `place_free` is
  not read with `resume` (the set-up is over); a test pins it.

## C. `victory()` against the victory cases

End states built by hand on an empty game (`game_new()` with the scenario name, one 6-point unit per place unless
noted). "Rule" is what the case gives; all rows are in `scratch/v3.R` and the unambiguous ones are tests in
`tests/testthat/test-h-victory.R`.

| Case | End state | Rule | `victory()` | |
|---|---|---|---|---|
| 60.81 | Cw at Sollum, Siwa, C3922 | Cw tactical | Cw tactical | ok |
| 60.81 | Cw at Sollum, Siwa, C3821 (the pass hex the case does not name) | none | was Cw tactical, **now none** | fixed |
| 60.81 | Italian unit in Cairo hex E1931 | Axis strategic | Axis strategic | ok |
| 60.81 | Italians at Mersa Matruh and Siwa, Cw at Tobruk | silent | Cw strategic | open 1 |
| 60.82 | Italians Tobruk, Cw Derna | Axis, 50:30 | Axis, 50:30 | ok |
| 60.82 | Italians Mersa Brega, Cw Giarabub | Cw, 0:10 | Cw, 0:10 | ok |
| 60.82 | 150:150 | silent | draw | open 2 |
| 61.8 | Axis Tobruk, Bardia, Benghazi, Sollum, Siwa | Axis strategic | Axis strategic | ok |
| 61.8 | same without Benghazi | Axis decisive | Axis decisive | ok |
| 61.8 | Cw Tobruk and Bardia, Axis Benghazi | Cw victory | Cw victory | ok |
| 61.8 | nobody in Tobruk, Axis in Bardia | Cw victory (sentence 6) | **no winner** | mismatch 1 |
| 61.8 | Axis Tobruk, Bardia, Benghazi, Mersa Matruh, El Alamein | strategic if El Alamein counts | **decisive** | gap 2 |
| 62.8 | Axis Tobruk, Bardia, Sidi Barrani; Cw Sollum | Axis decisive, 11:2 | same | ok |
| 62.8 | Axis all nine places | Axis strategic, 19:0 | same | ok |
| 62.8 | Cw Tobruk and Sidi Barrani; Axis Bardia and Sollum | draw, 4:4 | same | ok |
| 62.8 | Axis unit of 0.5 strength points in Tobruk | 6 points ("any strength") | **0 points** | mismatch 3 |
| 63.91 | two Axis battalions in E3714 | Axis strategic | Axis strategic | ok |
| 63.91 | one Axis battalion in each Alexandria hex | two readings | Axis strategic | open 3 |
| 63.91 | an Axis division headquarters alone in E3613 | unclear | Axis strategic | open 3 |
| 63.91 | Axis 10 on E and 20 on D; Cw 9 on D and 30 on E | Axis tactical, 10:9 | same | ok |
| 63.91 | Axis 6 on E; Cw 5 on D and SAS 20 on D | Axis tactical, 6:5 | same | ok |
| 63.92 | Axis Mersa Matruh, El Agheila, Marble Arch | Axis marginal, 3 | same | ok |
| 63.92 | Axis Bardia, Marble Arch | Axis substantive, 4 | same | ok |
| 63.92 | Axis Tobruk, Bardia, Derna | Axis strategic, 10 | same | ok |
| 63.92 | Cw in Tobruk, Axis nowhere | Cw wins | Cw wins | ok |
| 64.73 | Axis Mersa Matruh, Cw Tobruk (both campaigns) | draw, 100:100 | same | ok |
| 64.76 | 210:150 (1.4) | Axis marginal | same | ok |
| 64.76 | 100:150 (exactly 1.5) | Cw marginal | same | ok |
| 64.76 | 100:250 (exactly 2.5) | Cw decisive | same | ok |
| 64.76 | 300:100 | Axis smashing | same | ok |
| 64.76 | 10:0 | silent (ratio to zero) | Axis smashing | open 4 |
| 64.74 | nothing held, 300 and 200 unused replacement points | Axis marginal, 300:200 | same | ok |
| 64.72 | game-turn 111, no Axis unit on the map, default arguments | Cw automatic | **Cw smashing on points** | gap 4 |
| 64.73 | simulated: the round 1 end states of both campaigns (no unit in any of the ten places) | 0:0 on occupation | 0:0, draw | ok, but see gap 5 |

### Fixed

- **60.81, Commonwealth tactical victory.** The case names Halfaya Pass with hex C3922. `victory()` accepted either
  hex of the pass (C3922 or C3821, the two hexes 62.8 asks for together). Now only C3922 counts for 60.81; `in_supply`
  is still keyed by "Halfaya Pass". Test: "60.81: the Halfaya Pass of the Commonwealth tactical victory is hex C3922".
  It is its own commit, so it can be dropped if the other reading (the hex number only identifies the place) is wanted.

### Mismatches and gaps, not changed

1. **61.8, Tobruk held by nobody.** Sentence 6 gives the Commonwealth the victory whenever the Axis holds less than
   its conditions; `victory()` returns no winner. Not changed: an existing test pins "no winner" for the empty game
   (`test-f-victory.R`, "61.8: who holds Tobruk wins"), and whether an empty Tobruk is "held" by its last occupant is
   not stated. This is beside ruling F70, which is about the Axis in Tobruk without Bardia.
2. **61.8, "any two Egyptian villages or cities".** `victory()` counts the nine Egyptian places of `locations`
   (Aboukir, Alexandria, Cairo, Helwan, Mersa Matruh, Rosetta, Sidi Barrani, Siwa, Sollum). `map_hexes$place` has no
   villages (11 major city hexes and one bir), so El Alamein, El Daba, Fuka and others cannot count. Needs map data,
   not victory code.
3. **62.8, "a combat unit of any strength".** `holds()` asks for at least 1 strength point everywhere, which is the
   wording of 64.73 only. No fractional strength occurred in any simulated game (all strengths whole in the round 1 end
   states), so it has no effect today. The same filter is applied to 60.81, 60.82, 61.8 and 63.92, which state no
   minimum.
4. **64.72 and 60.82, the Axis line of supply.** `axis_supply_line` defaults to `TRUE` and `simulate_game()` does not
   compute it, so the automatic Commonwealth victory can never appear in a simulated result, even with no Axis unit
   left. Also 64.72 leaves out air and coastal shipping units (sentence 2), which the argument cannot express.
5. **64.74 and 64.75 in simulated campaigns.** `simulate_game()` calls `victory(state)` with no unused replacement
   points. In a game where no replacements are taken, each side would score every point of its production charts, so
   the 0:0 of the campaigns is the occupation score of 64.73 alone, not the result of 64.7. I checked the round 1 end
   states by hand: no unit of either side stands in any of the ten places, so 0:0 is right for 64.73. The losses the
   Axis took do not score under any case of 64.7.
6. **64.71.** `track_capitals()` counts occupation of every hex of Alexandria and Cairo; the supply condition (90
   truck movement points to a dump fed from Tobruk or Tripoli) is not checked.

### Open: the rule is silent or has two readings (code not changed)

1. 60.81: both sides meet a condition. The code takes the higher level, and the Axis first at equal level.
2. 60.82: equal points. The code says draw; the case speaks only of the side with more points.
3. 63.91: "at least one hex of Alexandria with at least a brigade-equivalent". (a) The force must stand in one hex;
   (b) it may be spread over both hexes. The code sums stacking points over both hexes (b) and counts every unit,
   headquarters and trucks included, so a division headquarters alone is a strategic victory. Also silent: equal
   strength points (code: draw).
4. 64.76: one total is 0. The code says smashing.
5. 61.8, smashing Commonwealth victory: "all of these" with Benghazi. The code asks for Tobruk, Bardia and Benghazi,
   not for two Egyptian places.
6. "Combat unit": 60.82 glosses it as a close assault rating outside parentheses; `holds()` applies that gloss to every
   victory case. Whether it is a definition or a condition of 60.82 only is not stated.
7. Without the logistics game the supply conditions of 62.8, 63.92 and 64.73 are not checked at all
   (`place_supplied()` returns `TRUE`). All simulations run without logistics.

## D. Evidence

All with `place_free = TRUE`, seed 1, `max_units = 16`, `moves = 3`, `budget = 4`, `combat = TRUE`, one stage per call,
resumed from the checkpoint file each time. One job at a time.

| scenario | map | stages | finished | ok | checks failed | moves | combats | units eliminated | wall time |
|---|---|---|---|---|---|---|---|---|---|
| Operation Crusader | open | 23 / 23 | TRUE | TRUE | 0 of 168 | 138 | 10 | Axis 2 | 385 s |
| Short campaign | open | 45 / 256 | FALSE | TRUE | 0 of 322 | 225 | 0 | none | 500 s |
| Short campaign | printed | 45 / 256 | FALSE | TRUE | 0 of 322 | 185 | 11 | Axis 1, Cw 1 | 690 s |

Units of the set-up (before `max_units` picks 8 for each side):

| scenario | side | on the map without placement | with placement | in a box | entries left waiting |
|---|---|---|---|---|---|
| Operation Crusader | Axis | 112 | 177 | 0 | 0 (was 12) |
| Operation Crusader | Commonwealth | 127 | 164 | 0 | 0 (was 3) |
| Short campaign | Axis | 2 | 98 | 29 | 0 (was 6) |
| Short campaign | Commonwealth | 32 | 86 | 0 | 0 (was 23) |

Placement itself: Crusader 102 units in 23 entry-hex rows, 3 of them attached (the rest of Trento and the two tank
battalions); Short campaign 150 units in 42 rows, 1 row under the headquarters reading of 61.41, none attached.

- **Crusader** result at the end: draw, 0:0 (62.8). Checked by hand: no unit stands in any of the nine places.
  Log by case: 8.0 x138, 59.2 x73, 29.6, 6.24 and 7.15 x23 each, 7.14 x22, 20.11 x14, 11.2 x8, 15.79 x8, 15.83 x6,
  15.87 x3, 12.6, 15.86 and 19.62 x2 each, 15.82, 62.2, 62.7 once each.
- **Short campaign, open map: no combat, and there cannot be any at El Agheila.** After placement the open map has
  399 hexes in 9 islands. The Axis island around El Agheila (185 hexes, all 8 Axis units played) and the Commonwealth
  island around Mersa Brega (24 hexes) are separated by a strip one hex wide that is not on the map (A1719, A1819, A1919;
  A1818 and A1820 are). The
  closest enemies after 45 stages were 4 hexes apart. This is round 1's open point 4 (`open_map()` is radius 2 around
  each starting hex); placement does not cure it. I did not change `open_map()`: a larger radius changes every seed's
  game. Decision for the orchestrator: raise the radius, join the islands, or use the printed map for evidence runs.
- **Short campaign, printed map:** same seed and settings, first combat in the first stage, 11 by stage 45. Log by
  case: 8.0 x184, 59.2 x54, 29.6, 6.24 and 7.15 x45 each, 20.11 x36, 15.83 x14, 7.14 x14, 11.2 x11, 15.79 x11, 61.5 x6,
  15.87 x3, 15.18, 15.81, 15.82 and 19.62 x2 each, 21.52, 64.2 once each. Seconds per stage were the same as on the
  open map (median about 10 s), so the printed map costs nothing extra at 16 units.
- With seed 1 all 8 Axis units picked were on the map; 29 Axis units in the Tripoli box were among the 127 to pick from.
- No R error, no rule violation that escaped, no invariant row with `ok = FALSE` in the 113 stages played.

Files (final states readable with `readRDS()`; per-stage timings; driver):
`/home/claude/swarm/r2/sim2/scratch/crus_s1.rds`, `short_s1.rds`, `short_p1.rds`, `*_times.csv` (scenario, stage
count, game-turn, stage, seconds, ok, log rows, moves, combats), `drive.R`
(`Rscript drive.R "<scenario>" <file.rds> <seed> <max_units> <time budget s> <stop at stage> [printed]`; run again with
the same file to continue), `look.R` (summary of a saved run), `conn.R` (islands of the open map), `v3.R` (the victory
table).

## Needs from others

- `perf` or the owner of `R/sequence.R`: `overstacked()` for one hex, or a cheaper `stack_points()`. It is the whole
  cost of placement.
- Map data: villages of Egypt in `map_hexes$place`, for 61.8.
- `man/map_hexes.Rd` is stale at the base commit (roxygen rewrites the row count of `map_routes` from 1934 to 2188). I
  left the file as it was; it is not mine.

## Decisions for the orchestrator

1. Default of `place_free`: off now; on once placement is cheap?
2. Formations attached to their headquarters at the start (open point A6)?
3. `open_map()`: join the islands, or evidence runs on `printed_map()`?
4. 61.41: is the headquarters reading of "at least two hexes apart" enough, and is the distance 2 or 3?
5. 60.81 Halfaya Pass: keep the fix (C3922 only)?
6. 61.8 with an empty Tobruk: Commonwealth victory (then the existing test changes) or no winner?
7. 63.91: brigade-equivalent in one hex or over both, and do headquarters and trucks count?
8. `simulate_game()` and 64.74: should the simulated campaign result add the production totals, or say that it is
   the occupation score only?

## Verification

- Frozen suite (`verify.sh`, `NOT_CRAN=false`): 3,419 expectations, 1 failed, 0 errors, 17 skipped. Baseline 3,355 and
  13 skipped; of the 64 more, 45 are `test-h-victory.R`, 18 `test-h-placement.R` (its 4 slow tests count as skips
  here) and 1 is the extra expectation of the failing test below.
- The one failure is `test-e-sorties.R`, "5.2: in a strict game air actions keep to their segments". It is not in my
  files and does not touch set-up, simulation or victory code. Run alone three times with this build it passed twice
  and failed once, so it is intermittent (the test flies a mission without fixed dice). I did not run it on the base
  commit. For the orchestrator: it needs a seed or fixed rolls.
- `f-simulate|h-` with `NOT_CRAN=true`: 199 expectations, 0 failed, 0 errors, 0 skipped. `test-f-simulate.R` and
  `test-h-resume.R` are unchanged and pass. Slowest new tests: 61 s, 59 s and 51 s.
- `f-victory|h-victory`: 143 expectations, 0 failed.

## Files changed

- `R/scenario.R`: `place_setup()` gains `parent`; new internal `setup_candidates()`, `setup_gather()`, `setup_fill()`,
  `place_free_setup()`, `open_ground()`; `simulate_game()` gains `place_free` and returns `placement`; roxygen text
  (`max_units`, `stages`, free placement).
- `R/victory.R`: 60.81 Halfaya Pass hex; one sentence of roxygen.
- `man/simulate_game.Rd`, `man/setup_pools.Rd`, `man/holds.Rd`: regenerated. `NAMESPACE` unchanged (no new export).
- `tests/testthat/test-h-placement.R`: new, 6 tests (4 under `skip_on_cran()`).
- `tests/testthat/test-h-victory.R`: new, 9 tests.
- `REPORT.md`: this file.
- `tests/testthat/test-f-simulate.R` and `test-h-resume.R`: not changed.
