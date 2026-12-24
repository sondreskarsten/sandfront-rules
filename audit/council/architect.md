# Architect: the map tables and the rules that read them (sandfront 0.3.0)

Scripts: /home/claude/swarm/council/architect/ (t.R, t2b.R, t4.R, t5.R, t6.R). All run on the installed package with `printed_map()`.
The package was not changed.

Main point: `map_routes$state` describes September 1940 only. Nothing turns it into the state at the start of a later scenario.
The state of a route is also held in two places (`map$routes$state` by link, `state$works` by hex) that do not agree.

## Must fix

### 1. Scenario roads and railroads are never applied to the map (8.47, 61.6, 62.5, 63.71, 63.72)
- `scenario_conditions()` lists what is built (R/scenario.R:762-795). `start_works()` (R/scenario.R:824) uses only ports, repair
  facilities, fortifications and air facilities. The help text says so: routes "are only listed" (R/scenario.R:741).
- `scenario_game(name, printed_map())` for The Italian Campaign, The Race for Tobruk, Operation Crusader and The Long Retreat:
  each has 76 road links and 54 railroad links "unbuilt", the September 1940 state.
- Trucks from Sollum C4021 to Sidi Barrani C4131: 12 CP in every scenario. With the road built, as groups 2 to 4 require: 6 CP.
- Crusader: `rail_connected(D3714, C3430)` is FALSE, though 62.5 puts the railhead at C3430. The pipeline to C3029 is missing too
  (0 pipeline works).
- The Long Retreat: 0 destroyed railroad hexes, and Alexandria to Mersa Matruh is connected. 63.72 breaks the line in the three hexes
  west of El Alamein, so trains run through a gap that should be there.
- 0.3.0 makes the railroad part worse: 0.2.0 had 16 unbuilt railroad links, 0.3.0 has 54 (`git show main:data/map_routes.rda`). The
  new reading is right; the scenario step is what is missing. The road part was already wrong in 0.2.0.
- `simulate_game()` plays on this map by default, so the simulated campaigns of 0.3.0 used the wrong network. `rule_coverage` lists
  61.6, 62.5, 63.71 and 63.72 as carried out.
- Fix: one function, called in `scenario_game()`, that sets `state` on the links of the map given (group 2: Sollum to Sidi Barrani and
  Tobruk; group 3: all roads, Siwa road to D2001, railroad to C3430, pipeline to C3029; group 4: all, three hexes destroyed).
  The campaign scenarios (group 5) need the same step for their starting group; I did not run them.

### 2. A destroyed road is still a road (24.52, 41.38)
- Bombing writes `works$kind = "destroyed road"` (R/sorties.R:607). `best_route()` and `index_map()` (R/map.R) read only
  `routes$state`.
- With that work in C4903: `line_state()` says "destroyed", `route_between()` still says "road", and `move_unit()` C4902 to C4903 costs
  0.5 CP and 0.5 BP. As a track it costs 1 CP.
- Railroads are safe only because `rail_move()`, `rail_connected()` and `rail_hexes()` each subtract the works again.
- Fix: one place that gives the effective state of a link, used by the index and the rail functions.

## Should fix

### 3. Building every second road hex builds the whole road (24.51, 24.53, 24.54, 8.33)
- `complete_construction()` opens every unbuilt link that touches the hex (`open_routes()`, R/construction.R:494).
- Working C3823 alone opens C3822-C3823 and C3823-C3824. On C4021 to C4131, 6 of the 11 unfinished hexes (C3922, C3823, C3825, C3927,
  C4028, C4130) make all 12 links a road: about half the time and stores.
- By the same line, mending a bombed hex next to an unfinished stretch also opens the unfinished link (read, not run).
- Fix: remember built hexes and open a link when both its ends are built or were road from the start.

### 4. The Benghazi, Soluch and Barce line works like the Egyptian railway (8.71, 24.6, 52.22, 54.4)
- `map_routes` has no column for the line, so no rule can tell them apart. `rail_work_ok()` has a `line` argument that
  `begin_construction()` never passes (R/construction.R:437).
- Run: `rail_move()` takes a Commonwealth unit A4728 to A4429; `water_source(A4429, "commonwealth")` is "unlimited";
  `buy_rolling_stock()` accepts A4329 for the Axis.
- Fix: a `line` column in `map_routes` (sections A and B are the Barce line) and one filter in a shared "working railroad" helper.

### 5. No railroad can be destroyed at a railhead (24.66)
- `line_state()` returns "unbuilt" if any link of the hex is unbuilt (R/construction.R:459).
- D3615, a finished hex where the unfinished line begins: "There is no railroad to destroy in D3615". The railhead is the hex most
  worth destroying. After fix 1 it moves to C3430 in Crusader.

### 6. The map has no sea hexes, so ships cannot go to sea (30.14, 30.15)
- `data-raw/maps.R` knows the sea hexes and drops them (`land`); `campaign_map()` has no such terrain. `sail()` tests for
  `terrain == "sea"` (R/sorties.R:1322), which can never be true.
- Run: `sail()` to E3713, off Alexandria, fails: "no coastal or sea hex".
- Fix: keep the sea hexes as a separate list so that land functions need no change.

## Note

### 7. 59.44 still reads the gazetteer where the map now has `place`
- R/scenario.R:1172 also accepts any hex named in the scenario text. Crusader trucks may start at Oxford Circus C3532 and Halfaya Pass
  C3922, which have no `place`; C3533 is refused. `place` alone now answers this for the printed map.

### 8. The Qattara Depression rule can never fire (63.33)
- R/scenario.R:1259 looks for a hex named "Qattara Depression". No row of `map_hexes` has that name. Name the hexes, or say in
  "Limits" that the rule is not enforced.

## Tried and not confirmed
- Stale caches: the step, zone and map caches are keyed on the map, the weather, the mover and rulings F36 and F102; I found no
  wrong answer. Lookup is cheap (2,000 `map_index()` calls in under 0.1 s).
- Victory 61.8 calls `in_country()` without the map, and the old guess puts Sidi Omar C3618 in Libya while the map says Egypt. The
  village list, which does use `region`, still counts it, so the result is right.
- Lake hexsides: `step_cost()`, zones of control and `assault_barred()` all block them. Read, not played.
- Wadi Natrun as salt marsh (8.41): the hexes are salt marsh on the map.
- Rail from Alexandria E3613 and Cairo E1829 to Mersa Matruh is connected, so the gaps in the railroad do no harm there.
- Every set-up place of all eight scenarios resolves to an area.
