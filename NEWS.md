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
