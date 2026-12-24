# sandfront

A rules engine in R for the 1979 board game *The Campaign for North Africa*.
Rules are restated in the package's own words under the printed case numbers,
with the printed values.

## How it is built

The rulebook is data. Every printed sentence, chart, example, cross-reference,
errata entry and settled point is a row in a table (`rules`, `sentences`,
`charts`, `examples`, `rule_references`, `errata`, `open_points`,
`sequence_steps`). Functions name the cases they carry out, and `coverage()`
and `coverage_ledger()` compute from the sources which cases and sentences are
implemented.

There are two layers:

* rule functions: pure, vectorised where it makes sense, dice as default
  arguments (`weather_roll()`, `anti_armor_fire()`, `initiative()`);
* state actions: `f(state, ...)` returns a new state and logs the case
  (`move_unit()`, `fire_barrage()`, `close_assault()`, `fly_mission()`,
  `advance()`).

Broken rules raise a condition of class `rule_violation` that carries the case.

```r
library(sandfront)

rule("15.21")
chart("12.6")

game <- scenario_game("Operation Crusader") |>
  advance_to("movement")

run <- simulate_game("Graziani's Offensive", stages = 1, seed = 1, max_units = 12)
run$invariants

coverage()
rulings()
```

## Unclear rules

Points where the rulebook contradicts itself or is silent are settled from the
documentation in this order: 1979 errata, chart values and keys, numbered case
text, section summaries and sequence outlines, chart notes and labels, printed
examples; the specific beats the general. Each point is a row of `open_points`
with its status (`verified`, `inferred`, `unverifiable`) and basis. Where two
readings stay defensible the choice is a ruling: `rulings()` lists them,
`set_rulings(state, F108 = "A")` changes one for a game.

## Limits

* `printed_map()` is the game map of sections A to E, read from the scans of the
  map sheets with the printed terrain key: terrain and hexsides by colour, then
  corrected by eye; places, roads, railroads, tracks and the rivers of sheet E
  traced by eye. Finished and unfinished roads together are one
  connected network; the railroad is in three pieces, as the sheets print it
  with gaps. All named places fall on a
  land hex and all 13 ports on a coastal hex. A hex with several terrains gets
  the largest terrain other than clear that covers a quarter of its land; this
  rule is the package's, the rulebook gives none. The hexes where the reading
  stayed uncertain are marked in `map_hexes$doubt`, and `audit/` holds the
  reading notes of each sheet. See
  `?map_hexes`. `example_map()` and `open_map()` are made-up maps for tests.
* `simulate_game()` plays scenarios with random moves, combat and
  reinforcements, without the logistics and air rules. It
  checks that the engine keeps its invariants, not that play is sensible.
* Two points could not be settled from the scan and are marked
  `unverifiable` in `open_points`; a point without a status is a note, not a
  choice. Chart 20.67 is missing from the scan.
* The Qattara Depression (63.33) is not named on the hexes read, so its rule is
  not enforced.
* `coverage_ledger()` lists the sentences no function cites yet
  (`disposition == "open"`), mostly definitions in sections 3 to 5.
