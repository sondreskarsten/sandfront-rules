
<!-- README.md is generated from README.Rmd. Please edit that file -->

# sandfront

A rules engine in R for the 1979 board game *The Campaign for North
Africa*. Rules are restated in the package’s own words under the printed
case numbers, with the printed values.

## Installation

``` r
# install.packages("remotes")
remotes::install_github("sondreskarsten/sandfront-rules")
```

## How it is built

The rulebook is data. Every printed sentence, chart, example,
cross-reference, errata entry and settled point is a row in a table
(`rules`, `sentences`, `charts`, `examples`, `rule_references`,
`errata`, `open_points`, `sequence_steps`). Functions name the cases
they carry out, and `coverage()` and `coverage_ledger()` compute from
the sources which cases and sentences are implemented.

There are two layers:

- rule functions: pure, vectorised where it makes sense, dice as default
  arguments (`weather_roll()`, `anti_armor_fire()`, `initiative()`);
- state actions: `f(state, ...)` returns a new state and logs the case
  (`move_unit()`, `fire_barrage()`, `close_assault()`, `fly_mission()`,
  `advance()`).

Broken rules raise a condition of class `rule_violation` that carries
the case.

## Example

A case and a chart are looked up by their printed number.

``` r
library(sandfront)

rule("15.21")$text
#> [1] "Units with offensive ratings may assault any adjacent enemy hex unless terrain forbids it. Units assigned to anti-armor may not take part."
chart_result("12.6", "infantry", column = 4, roll = 65)
#> [1] "1"
```

A scenario is set up and advanced to a step of the sequence of play.

``` r
game <- scenario_game("Operation Crusader") |>
  advance_to("movement")
game
#> Game-turn 57, operations stage 3
#> Now: movement and combat, movement (commonwealth)
#> Units: 126 Commonwealth, 113 Axis
```

`simulate_game()` plays a scenario with orders drawn at random, in every
step of the sequence of play and with the logistics and air rules, and
checks the invariants of the state after every stage. `run$orders`
counts the orders tried and played; `game_actions()` lists what a player
may order.

``` r
run <- simulate_game("Graziani's Offensive", stages = 1, seed = 1, max_units = 12)
run$ok
#> [1] TRUE
dplyr::count(run$invariants, check, ok)
#> # A tibble: 11 x 3
#>    check                               ok        n
#>    <chr>                               <lgl> <int>
#>  1 cargo fits its trucks               TRUE      2
#>  2 clock moves forward                 TRUE      2
#>  3 logged cases are known              TRUE      2
#>  4 no more planes ready than there are TRUE      2
#>  5 no strength below zero              TRUE      2
#>  6 no supplies below zero              TRUE      2
#>  7 no supplies with a unit out of play TRUE      2
#>  8 one side in a hex                   TRUE      2
#>  9 stacking limits hold                TRUE      2
#> 10 unit numbers are unique             TRUE      2
#> 11 units on the map or in a box        TRUE      2
```

The share of the 1,688 cases that at least one function names, and the
open points by how well the documentation settles them:

``` r
mean(coverage()$n_functions > 0)
#> [1] 0.9300948
dplyr::count(open_points, status)
#> # A tibble: 5 x 2
#>   status            n
#>   <chr>         <int>
#> 1 inferred        109
#> 2 ruling needed    19
#> 3 unverifiable      3
#> 4 verified          9
#> 5 <NA>             19
```

`vignette("sandfront")` walks through the tables, the rule functions and
a small game; `vignette("unclear-rules")` covers open points and
rulings.

## Unclear rules

Points where the rulebook contradicts itself or is silent are settled
from the documentation in this order: 1979 errata, chart values and
keys, numbered case text, section summaries and sequence outlines, chart
notes and labels, printed examples; the specific beats the general. Each
point is a row of `open_points` with its status (`verified`, `inferred`,
`ruling needed`, `unverifiable`) and basis. Where two readings stay
defensible the choice is a ruling: `rulings()` lists them,
`set_rulings(state, F108 = "A")` changes one for a game.

## Limits

- `printed_map()` is the game map of sections A to E, read from the
  scans of the map sheets with the printed terrain key: terrain and
  hexsides by colour, then corrected by eye; places, roads, railroads,
  tracks and the rivers of sheet E traced by eye. Finished and
  unfinished roads together are one connected network; the railroad is
  in three pieces, as the sheets print it with gaps. All named places
  fall on a land hex and all 13 ports on a coastal hex. A hex with
  several terrains gets the largest terrain other than clear that covers
  a quarter of its land; this rule is the package’s, the rulebook gives
  none. The hexes where the reading stayed uncertain are marked in
  `map_hexes$doubt`, and `audit/` holds the reading notes of each sheet.
  See `?map_hexes`. `example_map()` and `open_map()` are made-up maps
  for tests.
- `simulate_game()` gives orders at random. It checks that the engine
  plays and keeps its invariants, not that play is sensible.
- Without the logistics rules a scenario starts with its supply units as
  one stock in each hex, and units pay no fuel or ammunition (32.0).
- A function that names a case does not have to be reached by a played
  game: `coverage()` counts names. Some exported rule functions are for
  players to look up and are called by no other function.
- 3 points could not be settled from the scan and are marked
  `unverifiable` in `open_points`; a point without a status is a note,
  not a choice. Chart 20.67 is missing from the scan.
- The Qattara Depression (63.33) is not named on the hexes read, so its
  rule is not enforced.
- `coverage_ledger()` lists the sentences no function cites yet
  (`disposition == "open"`), mostly definitions in sections 3 to 5.
