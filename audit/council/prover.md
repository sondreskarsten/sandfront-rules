# Prover: invariants of the 0.3.0 engine

Scripts are in /home/claude/swarm/council/prover/. The package was not changed. Results are bounded random tests, not proofs.

## Violated

### 1. Must fix: an allowed step has a finite cost (swamp by road in a rainstorm)
R/terrain.R:73-79. A road in rain takes the track branch, `hex_cp * 0.5`, and swamp has `NA` in the terrain table.

    step_cost("swamp", route = "road", weather = "rainstorm")     # cp NA, breakdown NA, allowed TRUE
    legal_moves()/reachable_hexes()/cheapest_path() from E3411, rain on E:
      Error in if (total <= budget + 1e-09 && ...: missing value where TRUE/FALSE needed
    move_unit() E3411 -> E3312: "[8.17] T would spend NA points; the limit is Inf."

- 0.2.0 had the formula but its map had no swamp; 0.3.0 has 28 swamp hexes and five open road links into or between them.
- 25 start hexes near these links crash at budget 4, the default of simulate_game(). random_moves() does not catch this error.
  Rain on section E comes up in 2.1% of all turn/roll/location combinations. I did not hit it in a full simulated game.
- Fix: needs a cost for swamp by road when a road counts as a track (29.56). That value is a rule decision. (swamp.R, rain.R, cost2.R)

### 2. Should fix: every hex of legal_moves() can be entered
R/movement.R:517-529, against the checks in move_unit()/walk_path(). The help says the function lists the hexes within reach in one segment.
218 random states, 1017 offered hexes tried by their cheapest path: 866 accepted at the stated cost, 151 refused
(18.22: 97, 8.15: 17, 9.33: 37). For 20 of the 151 another path worked; 86 had no path in a capped search of up to 3 steps; 45 were
too far to search. My states over-sample Reserve I (15%). Smallest cases:

| Rule | State | Offered | move_unit() |
|---|---|---|---|
| 8.15 | example_map, me C1801, foe C1902 (stacking 2), budget 5 | C1802, C1901 (no path exists, exhaustive) | refused |
| 18.22 | me C2001, reserve 1 | C2004, three hexes away | refused |
| 18.22, 12.44, 8.17 | me C2001 in reserve 2, or pinned, or cohesion -26 | 60 rows | refused |
| 18.24 | CPA 15, released from Reserve II | C2310 for 9.5 | refused, limit 7 |
| 8.19 | printed_map, Commonwealth at A2109 | A2108, A2008, A2208 | refused |
| 9.33 | me C2001 (stacking 2), friend C2002 (stacking 4), budget 1 | C2002 for 0.5 | refused; off road costs 2 |

Related: with 8.15, legal_moves() can also price a hex by the forbidden direct step when only a detour is legal.
random_moves() filters several of these again itself (scenario.R:2150-2163), so simulations are not affected. (legal.R, min.R, m815.R)

### 3. Should fix: place_setup() keeps units on land, in stacking and apart from the enemy
R/scenario.R:1087 and 1103. The area test does not ask whether the hex is on the map, and the stacking test is skipped if it is not.

    r <- scenario_game("The Race for Tobruk", printed_map())
    place_setup(r, 1, "A1916")      # not a hex of the map: all 19 units accepted, overstacked() has 0 rows
    place_setup(r, 1, "A1816")      # the land hex: refused for stacking
    add_custom_unit(r, "foe", "Commonwealth", "A1816", ...) |> place_setup(1, "A1816", first_unit)   # accepted

game_invariants() then reports "units on the map or in a box" and "one side in a hex" as broken.
simulate_game() is safe: setup_candidates() drops such hexes. On land hexes: 322 random placements in 7 of 8 scenarios (all but Short campaign),
269 accepted, none outside its area or over stacking. (setup2.R)

### 4. Should fix: 61.8 always has a winner
R/victory.R, case "61.8": with nobody in Tobruk, victory() returns winner NA, level "none". `rules` 61.8 gives everything less than the
Axis conditions to the Commonwealth. F70 covers only Axis-held Tobruk without Bardia. Under F70 = "B" the order is also broken:
Axis holding Tobruk alone loses, Axis holding Bardia and Benghazi with Tobruk empty gets "none". (vic2.R)

### 5. Note: resume does not keep rulings set by local_rulings()
A saved run stores only `state$rulings`. An Axis unit alone in Tobruk gives "commonwealth" with F70 = "B" active and "axis" for the same
saved game without it. simulate_game() has no rulings argument. Say so in the help, or store the active rulings. (rain.R)

### 6. Note: three hexsides have an end that is no hex of map_hexes
E0820-E0821 and E0821-E0822 (lake), E4018-E4019 (major river). No effect on movement. (maps.R)

## Held

- Cost symmetry: all 39,612 directed steps of printed_map() fall in 337 classes; tested for 6 movers, 3 weathers, both F102 readings.
  No asymmetry with equal terrain and no slope or escarpment. The rest follows from the hex entered, up/down sides (8.35), or closed
  terrain (8.37, 8.42, 8.44, 8.45). A route never costs more than leaving it.
- Cached = uncached: 4800 comparisons over F102 x F36, weather, mines, engineers, movers, both maps: 0 differences.
- cheapest_path() = path_cost() on 203 paths; reachable_hexes() = my own shortest-path search on 40 random cases.
- Resume = uninterrupted: identical game over 1 + 2 stages, the second part in a new R process: Operation Crusader seeds 21 and 22,
  The Long Retreat seed 21, with combat, 40 units. The other planned runs hit my time limit.
- victory(): one winner at most by construction; no place in the tables lets both sides score it. Changing one hex in random positions
  never helped the side that lost it: 200 trials each for 60.81 and 60.82, 36 each for the others under default rulings. Short campaign
  was not run (same table as Full campaign). In 63.91 my script flagged 3 of 36; the one I read (strategic to tactical when the Axis loses E3613) is my scale mixing levels and points; I did not read the other two.
- Map tables: no duplicate hexes, hexsides or links; every pair is adjacent; every route end is a land hex; no route crosses sea or lake.

## Not covered
Logistics games, in_supply arguments, react(), retreat paths, legal_moves() with minefields.
