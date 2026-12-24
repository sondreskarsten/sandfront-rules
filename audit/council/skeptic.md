# Skeptic on sandfront 0.3.0

Scripts are in `/home/claude/swarm/council/skeptic/`. The repository was only read. No finding was checked against the map scans;
map findings come from inner consistency alone.

## Must fix

### 1. `simulate_game()` never brings on reinforcements, so "plays whole scenarios" is not true
README.md (Limits) says it plays whole scenarios. The sequence only writes a notice: `R/logistics.R:762-763` logs "due: ..." under
20.11 and adds no unit, though 20.11 has whole units arrive and `R/arrivals.R` has a function that adds them. The simulation help
does not mention it.
- `y.R`, Full campaign, 9 stages: 3 notices (Polish Bde; 2 RTR, 7 RTR, ...), 20 units before and 20 after.
- `x.R`, the saved full campaign of round 1 (`swarm/r1/sim/scratch/full.rds`): 333 stages, 197 notices, 16 units ever.
The simulation also runs with logistics and air off (`mut.R`: fuel Inf, no planes). Neither limit is in README.
Fix: bring the units on, or state all three limits in README and `?simulate_game`.

### 2. No campaign was played to the end with what 0.3.0 ships
The finished runs in `audit/round1/sim.md` (333 and 256 stages) predate printed-map play and free placement; the saved Full campaign has
a map of 382 hexes. The longest campaign run I found on the printed map with placement is 45 of 256 stages (`audit/round2/sim2.md:218`).
Fix: run both to the end with the defaults and keep the result, or do not call that gap closed.

## Should fix

### 3. The simulation hides refusals, and barrage is hardly exercised
`random_combat()` (`R/scenario.R`) picks any unit next to an enemy, guns or not, and drops a refusal without counting it. That a refused
choice is dropped is documented; how often is not visible in the result.
- `sim.R`, eight scenarios, 3 stages, seed 1, `max_units = 20`: every barrage tried was refused, most with "no barrage points left".
  Close assaults did run. Four of the eight are pairs with the same set-up, so this is fewer independent cases than eight.
- `bar.R`, all adjacent pairs in two scenarios: 1 of 6 could fire.
Fix: choose among units with barrage points, and return tried, refused and played.

**Why some runs have 0 combats:** no enemies were adjacent when combat came. In Graziani, The Italian Campaign and Full campaign
all 12 tries found no pair; after one stage the nearest enemies were 6 hexes apart. The full Graziani set-up has 3 adjacent hex pairs
(`x.R`), so sampling with `max_units` removes them; three moves of at most 4 CP per segment rarely close the gap.

### 4. The invariants can fail, but do not cover movement or stacking
Each check has a test that makes it fail (`test-f-simulate.R`). None looks at stacking or CP. `y.R`: 60 stacking points in one hex and
500 CP spent on an allowance of 25 give `all(game_invariants(g)$ok) == TRUE`, while `overstacked()` reports the hex.
Fix: add `overstacked()` as an invariant; it exists already.

### 5. `coastal` is wrong on one side or the other for 48 hexes, and lakes count as coast
`data-raw/maps.R` needs both a sea neighbour and water inside the hex.
- `w.R`: 48 land hexes touch a hex coded sea but have `coastal = FALSE`, among them Fuka D3323, Galal D3326, Ghaza D3328, El Daba D3329.
  Either these are coastal or the neighbour holds land and is missing from `map_hexes`. The scan must decide which.
- Lake fixes are stored as sea, so E0820 and E0822 beside the inland hole E0821 are coastal.
- `z.R`: `sail()` lets a destroyer go to E0820 and E0822 and refuses D3323, D3326 and D3329 (30.15).

### 6. 61.8 with nobody in Tobruk gives no winner
Our text of 61.8: anything less than the Axis conditions is a Commonwealth victory. `R/victory.R`, case 61.8, returns `NA` / "none".
`h.R`: one German unit in Bardia, Tobruk empty, gives winner `NA`. `sim2.md` lists this as mismatch 1; NEWS and F70 do not
(F70 covers only an Axis-held Tobruk). `test-f-victory.R:141` pins the present answer.
Fix: Commonwealth victory, or an open point of its own.

## Note

### 7. "Roads are one connected network" holds only with unfinished roads
`geo.R`: all roads form one piece of 446 hexes; open roads form two, 210 and 164, one on A to C and one on C to E. An unfinished road moves as a
track. README should say so.

### 8. 64.72 is only scored at the end of a game
The rule ends the game at once from game-turn 35. `simulation_play()` calls `victory()` only after the last stage, and without logistics
`axis_in_supply()` is TRUE for any Axis combat unit on the map or in Tripoli. The second part is documented in `?holds`, the first is not.

## Tried and not confirmed
- Routes: no link between hexes that are not neighbours, or to a missing hex; none over a lake side. Nine cross a major river (5 road, 4 rail);
  whether a bridge is printed there needs the scan.
- Slopes and escarpments: no vertex where the upper side flips (1,678 checked).
- Seams: terrain changes, sides and links across A/B, B/C, C/D and D/E look like the columns beside them.
- Railroad in three pieces (217, 14, 7), all places on land, all 13 ports coastal: true. Mersa Matruh has no sea neighbour; the port flag makes it coastal.
- Isolated terrain: 76 hexes have no neighbour of their own terrain, mostly salt marsh (29) and rough (21). Not evidence of an error.
- Wells: Aboukir and Rosetta have no `place`, so no well; they are black dots on sheet E, a documented choice.
- Vehicles cannot reach 259 hexes from Tobruk, foot units 21. I did not trace each cause.
- `R/movement.R`, `R/terrain.R`: read the diff of the new caches and `crowded_roads()`; found no wrong result. The equivalence tests were not rerun.
- `R/scenario.R`: placement goes through `place_setup()`; `random_moves()` does not catch refusals, so an illegal move stops the run.
- A mutant with a third of the CP cost and no stacking limit kept `ok = TRUE`, but no hex ended overstacked, so finding 4 rests on the
  hand-built state.
