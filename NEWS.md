# sandfront 0.3.0

## The printed map

* `map_routes`: roads, tracks and railroads are traced by eye, hex by hex. The
  roads are one connected network (0.2.0 had 66 pieces). Unfinished roads and
  railroads have `state = "unbuilt"`.
* `map_hexes`: terrain follows the printed terrain key and was corrected by eye;
  heavy vegetation and swamp are read. New columns `place` (village, bir,
  oasis), `printed_name`, `black_dot`, `doubt` and `coastal`; `region` is
  `"Libya"` or `"Egypt"` by the dotted line printed on sheet C.
* `map_sides`: major and minor rivers and lakes are told apart; sides that the
  colour reading had wrong are dropped or set.

## Simulated games

* `simulate_game()` plays on `printed_map()` and places the units whose hex the
  scenario leaves to the player. `map = NULL` and `place_free = FALSE` give the
  0.2.0 behaviour.
* `simulate_game()` takes `resume` and `file`, so a long campaign can be played in
  pieces with the same outcome as one run.
* `place_setup()` takes `parent`, for units that start attached.
* A stage of a large scenario takes about a tenth of the time it took in 0.2.0.

## Victory

* 60.81: the Halfaya Pass is C3922. 61.8: villages printed in Egypt count. 62.8:
  a unit of any strength scores. 60.82, 64.72: `victory()` works out whether an
  Axis unit has a line of supply as far as the game holds it.

## Bug fixes

* Movement costs kept between calls now follow the rulings F36 and F102 of the
  game that asks.

# sandfront 0.2.0

* `printed_map()` with `map_hexes`, `map_sides` and `map_routes`: the terrain,
  hexside features, roads, tracks and railroads of map sections A to E, read
  from the scans (`data-raw/maps.R`).
* `move_unit()` rolls for an enemy minefield on the path (26.15, 26.25) and
  takes `rolls`.
* Bombing a fortification outside a major city marks the hex for repair
  (41.37, 22.34); squadrons draw abstract supply when readied without the
  logistics game (47.23); barrage, anti-armor and assault draw abstract
  ammunition.
* `overstacked()` uses the same count as `stack_ok()`.
* `move_by_rail()` is `rail_move()` and works where road and railroad share a
  hexside.
* `simulate_game(stages = Inf, combat = TRUE)` plays a scenario to its last
  stage with random barrages and close assaults and returns `victory()`.
* The sequence now runs dummy minefield removal, barrage resolution, stage
  events, construction progress, minefield clearing, squadron checks, raider
  supply and scenario initiative.

# sandfront 0.1.0

* First version: land, air, logistics and abstract games, the scenarios of
  sections 59 to 64, a sentence-level registry of the rulebook and a coverage
  ledger.
