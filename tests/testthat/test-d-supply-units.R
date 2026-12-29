abstract_game <- function(turn = 1, air = FALSE) {
  game_new(example_map(), turn = turn, air = air, strict = FALSE) |>
    add_custom_unit("1 Tanks", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4)) |>
    add_supply_unit("C2002", "commonwealth", name = "S1", motorization = 30)
}

at_step <- function(state, key, side = NULL) {
  state$options$strict <- TRUE
  steps <- sequence_of_play(state$options$logistics, state$options$air)
  state$clock$step <- which(steps$key == key & steps$stage %in% c(0, 1))[1]
  state$clock$stage <- steps$stage[state$clock$step]
  if (!is.null(side)) state$clock$player_a <- side
  state
}

test_that("32.12, 32.15: a supply unit starts with 40 ammunition and 60 fuel and is logged", {
  game <- abstract_game()
  units <- supply_units(game)
  expect_equal(c(units$ammunition, units$fuel, units$motorization), c(40, 60, 30))
  expect_equal(tail(game$log$case, 1), "32.12")
  expect_error(add_supply_unit(game, "C2003", "commonwealth", ammunition = 41), class = "rule_violation")
  expect_error(add_supply_unit(game, "C2003", "commonwealth", fuel = 61), class = "rule_violation")
})

test_that("32.0: supply units belong to games without the logistics game", {
  expect_error(add_supply_unit(game_new(example_map(), logistics = TRUE, strict = FALSE)), class = "rule_violation")
})

test_that("32.14: three supply units in a hex, five in a major city, any number off the map", {
  game <- abstract_game() |>
    add_supply_unit("C2002", "commonwealth") |>
    add_supply_unit("C2002", "commonwealth")
  expect_error(add_supply_unit(game, "C2002", "commonwealth"), class = "rule_violation")
  city <- game
  for (i in 1:5) city <- add_supply_unit(city, "C2001", "commonwealth")
  expect_equal(nrow(supply_units(city, hex = "C2001")), 5)
  expect_error(add_supply_unit(city, "C2001", "commonwealth"), class = "rule_violation")
  box <- game
  for (i in 1:7) box <- add_supply_unit(box, "Tripoli", "axis")
  expect_equal(nrow(supply_units(box, hex = "Tripoli")), 7)
})

test_that("32.18: one dummy for every three supply units received", {
  game <- abstract_game()
  expect_error(add_supply_unit(game, "C2003", "commonwealth", kind = "dummy supply unit"), class = "rule_violation")
  game <- game |>
    add_supply_unit("C2004", "commonwealth") |>
    add_supply_unit("C2005", "commonwealth") |>
    add_supply_unit("C2003", "commonwealth", kind = "dummy supply unit")
  expect_equal(sum(supply_units(game)$kind == "dummy supply unit"), 1)
  expect_equal(tail(game$log$case, 1), "32.18")
  expect_error(add_supply_unit(game, "C2006", "commonwealth", kind = "dummy supply unit"), class = "rule_violation")
})

test_that("47.14, 47.82: depots need the air game, hold 180 fuel and one stacks beyond the limit", {
  expect_error(add_supply_unit(abstract_game(), "C2003", "commonwealth", kind = "depot"), class = "rule_violation")
  game <- abstract_game(air = TRUE) |>
    add_supply_unit("C2002", "commonwealth") |>
    add_supply_unit("C2002", "commonwealth") |>
    add_supply_unit("C2002", "commonwealth", kind = "depot", name = "D1")
  expect_equal(supply_units(game)$fuel[supply_units(game)$name == "D1"], 180)
  expect_equal(tail(game$log$case, 1), "47.14")
  expect_error(add_supply_unit(game, "C2002", "commonwealth", kind = "depot"), class = "rule_violation")
})

test_that("32.23, 32.24: a tank battalion burns two fuel the first time it moves in a stage", {
  game <- abstract_game() |> move_unit("1 Tanks", "C2003")
  expect_equal(supply_units(game)$fuel, 58)
  expect_true("32.24" %in% game$log$case)
  again <- move_unit(game, "1 Tanks", "C2004")
  expect_equal(supply_units(again)$fuel, 58)
})

test_that("32.23: passing the allowance costs the fuel again", {
  game <- abstract_game() |> move_unit("1 Tanks", "C2003")
  game <- spend_abstract_fuel(game, "1 Tanks", exceeding = TRUE)
  expect_equal(supply_units(game)$fuel, 56)
})

test_that("32.23: a unit without fuel in range does not move", {
  game <- abstract_game() |> add_custom_unit("Pz", "German", "C2008", strength_of("Pz III H", 5))
  condition <- expect_error(move_unit(game, "Pz", "C2007"), class = "rule_violation")
  expect_equal(condition$case, "32.23")
})

test_that("32.11: a game that never got supply units moves without supply", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("1 Tanks", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4)) |>
    move_unit("1 Tanks", "C2003")
  expect_equal(game$units$hex[1], "C2003")
  expect_identical(spend_abstract_ammunition(game, "1 Tanks", "assault"), game)
})

test_that("32.16: supply is drawn within half the allowance", {
  game <- abstract_game() |>
    add_custom_unit("Foot", "Commonwealth", "C1810", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Near", "Commonwealth", "C2003", strength_of("m", 6, "Commonwealth"))
  expect_equal(supply_in_range(game, "Near")$name, "S1")
  expect_equal(nrow(supply_in_range(game, "Foot")), 0)
  expect_error(spend_abstract_ammunition(game, "Foot", "assault"), class = "rule_violation")
})

test_that("32.16: the supply line does not pass an enemy-held hex", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Far", "Commonwealth", "C1808", strength_of("Matilda Mk.II", 4)) |>
    add_supply_unit("C1806", "commonwealth", name = "S1")
  expect_equal(nrow(supply_in_range(game, "Far")), 1)
  cut <- game
  for (hex in c("C1807", "C1907", "C1906")) cut <- add_custom_unit(cut, paste("Pz", hex), "German", hex, strength_of("Pz III H", 5), stacking = 2)
  expect_equal(nrow(supply_in_range(cut, "Far")), 0)
})

test_that("32.21, 32.22: ammunition is taken at the instant of combat", {
  game <- abstract_game()
  barrage <- spend_abstract_ammunition(game, "1 Tanks", "barrage", phasing = TRUE)
  expect_equal(supply_units(barrage)$ammunition, 36)
  expect_equal(tail(barrage$log$case, 1), "32.21")
  defence <- spend_abstract_ammunition(game, "1 Tanks", "barrage", phasing = FALSE)
  expect_equal(supply_units(defence)$ammunition, 38)
  assault <- spend_abstract_ammunition(game, "1 Tanks", "assault", phasing = FALSE)
  expect_equal(supply_units(assault)$ammunition, 39)
  expect_identical(spend_abstract_ammunition(game, "1 Tanks", "anti-armor"), game)
})

test_that("47.21: only gun units pay for anti-aircraft fire, and only with the air game", {
  game <- abstract_game(air = TRUE) |>
    add_custom_unit("Bofors", "Commonwealth", "C2002", strength_of("Light AA (Bofors 40mm)", 2))
  fired <- spend_abstract_ammunition(game, "Bofors", "anti-air")
  expect_equal(supply_units(fired)$ammunition, 39)
  expect_equal(tail(fired$log$case, 1), "47.21")
  expect_identical(spend_abstract_ammunition(game, "1 Tanks", "anti-air"), game)
  empty <- game
  empty$supplies$ammunition <- 0
  expect_error(spend_abstract_ammunition(empty, "Bofors", "anti-air"), class = "rule_violation")
})

test_that("32.15: a supply unit with nothing left is removed", {
  game <- abstract_game()
  game$supplies$ammunition <- 0
  game$supplies$fuel <- 2
  game <- move_unit(game, "1 Tanks", "C2003")
  expect_equal(nrow(supply_units(game)), 0)
  expect_true("32.15" %in% game$log$case)
})

test_that("47.14: a depot gives to squadrons but not to combat units, and turns regular at 60 fuel", {
  game <- game_new(example_map(), air = TRUE, strict = FALSE) |>
    add_custom_unit("1 Tanks", "Commonwealth", "C2204", strength_of("Matilda Mk.II", 4)) |>
    add_supply_unit("C2204", "commonwealth", kind = "depot", name = "D1")
  expect_error(move_unit(game, "1 Tanks", "C2205"), class = "rule_violation")
  flown <- supply_squadron(game, "C2204", "commonwealth", fighters = FALSE, squadrons = 2)
  expect_equal(supply_units(flown)$fuel, 174)
  expect_equal(supply_units(flown)$ammunition, 38)
  expect_equal(tail(flown$log$case, 1), "47.23")
  low <- game
  low$supplies$fuel <- 61
  low <- supply_squadron(low, "C2204", "commonwealth", fighters = TRUE)
  expect_equal(supply_units(low)$kind, "supply unit")
  expect_true("47.14" %in% low$log$case)
})

test_that("47.11, 47.13: squadrons off the map are supplied, those out of reach are not", {
  game <- game_new(example_map(), air = TRUE, strict = FALSE) |>
    add_supply_unit("C2204", "axis", kind = "depot", name = "D1")
  off <- supply_squadron(game, "Sicily", "axis", fighters = FALSE)
  expect_equal(supply_units(off)$fuel, 180)
  expect_equal(tail(off$log$case, 1), "47.11")
  expect_error(supply_squadron(game, "C1801", "axis", fighters = FALSE, squadrons = 100), class = "rule_violation")
})

test_that("32.13, 32.18: an enemy combat unit captures a supply unit and reveals a dummy", {
  game <- abstract_game() |>
    add_supply_unit("C2004", "commonwealth", name = "S2") |>
    add_supply_unit("C2006", "commonwealth", name = "S3") |>
    add_supply_unit("C2005", "commonwealth", kind = "dummy supply unit", name = "X") |>
    add_custom_unit("Pz", "German", "C2104", strength_of("Pz III H", 5)) |>
    add_supply_unit("C2104", "axis", name = "A1")
  taken <- move_unit(game, "Pz", "C2004")
  expect_equal(supply_units(taken)$side[supply_units(taken)$name == "S2"], "axis")
  expect_true("32.13" %in% taken$log$case)
  shown <- move_unit(taken, "Pz", "C2005")
  expect_false("X" %in% supply_units(shown)$name)
  expect_true("32.18" %in% shown$log$case)
})

test_that("32.15: supplies are rearranged within a hex, within 40 and 60", {
  game <- abstract_game() |> add_supply_unit("C2002", "commonwealth", ammunition = 10, fuel = 10, name = "S2")
  moved <- rearrange_supply(game, "S1", "S2", ammunition = 30, fuel = 50)
  units <- supply_units(moved)
  expect_equal(units$ammunition, c(10, 40))
  expect_equal(units$fuel, c(10, 60))
  expect_equal(tail(moved$log$case, 1), "32.15")
  expect_error(rearrange_supply(game, "S1", "S2", ammunition = 31), class = "rule_violation")
  apart <- add_supply_unit(game, "C2003", "commonwealth", ammunition = 0, fuel = 1, name = "S4")
  expect_error(rearrange_supply(apart, "S1", "S4", fuel = 5), class = "rule_violation")
  expect_error(rearrange_supply(at_step(game, "movement"), "S1", "S2", fuel = 5), class = "rule_violation")
})

test_that("47.14: a depot neither absorbs nor gives supplies", {
  game <- abstract_game(air = TRUE) |> add_supply_unit("C2002", "commonwealth", kind = "depot", name = "D1")
  expect_error(rearrange_supply(game, "D1", "S1", fuel = 0, ammunition = 0), class = "rule_violation")
  expect_error(rearrange_supply(game, "S1", "D1", fuel = 0, ammunition = 0), class = "rule_violation")
})

test_that("32.17: units destroy supply units they are stacked with on 1 to 3", {
  game <- abstract_game()
  done <- destroy_supply_units(game, "C2002", "commonwealth", rolls = 2)
  expect_equal(nrow(supply_units(done)), 0)
  expect_equal(done$units$cp_spent, ceiling(unit_cpa(game, "1 Tanks") / 2))
  expect_equal(tail(done$log$case, 1), "32.17")
  kept <- destroy_supply_units(game, "C2002", "commonwealth", rolls = 3)
  expect_equal(nrow(supply_units(kept)), 1)
  expect_error(destroy_supply_units(kept, "C2002", "commonwealth", rolls = 1), class = "rule_violation")
  expect_error(destroy_supply_units(game, "C2005", "commonwealth", rolls = 1), class = "rule_violation")
})

test_that("32.32: motorization points are attached in the organization phase", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_supply_unit("C2002", "commonwealth", name = "S1") |>
    add_custom_unit("Lorries", "Commonwealth", "C2002", category = "truck", trucks = c(0, 40, 0))
  expect_error(move_supply_unit(game, "S1", "C2003"), class = "rule_violation")
  ready <- motorize_supply_unit(game, "S1", "Lorries", 30)
  expect_equal(supply_units(ready)$motorization, 30)
  expect_equal(ready$units$medium, 10)
  expect_equal(tail(ready$log$case, 1), "32.32")
  expect_error(motorize_supply_unit(game, "S1", "Lorries", 41), class = "rule_violation")
  expect_error(motorize_supply_unit(at_step(game, "movement"), "S1", "Lorries", 30), class = "rule_violation")
  back <- motorize_supply_unit(ready, "S1", "Lorries", -30)
  expect_equal(back$units$medium, 40)
})

test_that("59.63: heavy truck points are motorization points as medium ones are", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_supply_unit("C2002", "commonwealth", name = "S1") |>
    add_custom_unit("Lorries", "Commonwealth", "C2002", category = "truck", trucks = c(5, 20, 12))
  ready <- motorize_supply_unit(game, "S1", "Lorries", 30)
  expect_equal(supply_units(ready)$motorization, 30)
  expect_equal(c(ready$units$light, ready$units$medium, ready$units$heavy), c(5, 0, 2))
  expect_error(motorize_supply_unit(game, "S1", "Lorries", 33), class = "rule_violation")
})

test_that("32.24, 32.33, 32.58: a supply unit moves on 15 points and burns one fuel", {
  game <- abstract_game() |> move_supply_unit("S1", c("C2003", "C2004"))
  expect_equal(supply_units(game)$hex, "C2004")
  expect_equal(supply_units(game)$fuel, 59)
  expect_equal(tail(game$log$case, 1), "32.33")
  expect_error(move_supply_unit(abstract_game(), "S1", "C2005"), class = "rule_violation")
  far <- abstract_game()
  far$supplies$hex <- "C1803"
  path <- c("C1804", "C1805", "C1806", "C1807", "C1808", "C1809", "C1810")
  expect_equal(sum(path_cost(example_map(), c("C1803", path), "truck", cpa = 15)$cp), 16)
  condition <- expect_error(move_supply_unit(far, "S1", path), class = "rule_violation")
  expect_equal(condition$case, "32.58")
  expect_equal(supply_units(move_supply_unit(far, "S1", head(path, 6)))$hex, "C1809")
})

test_that("32.58: the allowance of 15 is never passed", {
  game <- abstract_game()
  game <- sandfront:::set_mark(game, "S1", "cp spent", 14.8, "stage")
  condition <- expect_error(move_supply_unit(game, "S1", "C2003"), class = "rule_violation")
  expect_equal(condition$case, "32.58")
})

test_that("32.33: a supply unit moves in one phase only, and in the movement phase with a combat unit", {
  game <- at_step(abstract_game(), "movement", "commonwealth")
  expect_error(move_supply_unit(game, "S1", "C2003"), class = "rule_violation")
  with_tanks <- game |> move_unit("1 Tanks", "C2003") |> move_supply_unit("S1", "C2003", with = "1 Tanks")
  expect_equal(supply_units(with_tanks)$hex, "C2003")
  later <- at_step(with_tanks, "truck convoy", "commonwealth")
  condition <- expect_error(move_supply_unit(later, "S1", "C2004"), class = "rule_violation")
  expect_equal(condition$case, "32.33")
})

test_that("47.31, 47.32: a depot takes 50 motorization points and moves only in the truck convoy phase", {
  game <- game_new(example_map(), air = TRUE, strict = FALSE) |>
    add_supply_unit("C2002", "commonwealth", kind = "depot", name = "D1", motorization = 49)
  expect_error(move_supply_unit(game, "D1", "C2003"), class = "rule_violation")
  game <- sandfront:::set_mark(game, "D1", "motorization", 50, "game")
  moved <- move_supply_unit(game, "D1", "C2003")
  expect_equal(supply_units(moved)$fuel, 179)
  expect_equal(tail(moved$log$case, 1), "47.32")
  marching <- at_step(game, "movement", "commonwealth")
  expect_error(move_supply_unit(marching, "D1", "C2003"), class = "rule_violation")
})

test_that("32.34: two supply units go by rail in one direction in a stage", {
  game <- abstract_game() |>
    add_supply_unit("C2002", "commonwealth", name = "S2") |>
    add_supply_unit("C2002", "commonwealth", name = "S3")
  railed <- rail_supply_units(game, c("S1", "S2"), "C2008")
  expect_equal(supply_units(railed)$hex, c("C2008", "C2008", "C2002"))
  expect_equal(tail(railed$log$case, 1), "32.34")
  expect_error(rail_supply_units(railed, "S3", "C2008"), class = "rule_violation")
  expect_error(rail_supply_units(game, c("S1", "S2", "S3"), "C2008"), class = "rule_violation")
  expect_error(rail_supply_units(game, "S1", "C2204"), class = "rule_violation")
  one <- rail_supply_units(game, "S1", "C2008")
  expect_error(rail_supply_units(one, "S1", "C2003"), class = "rule_violation")
})

test_that("47.33: by rail a depot counts as two supply units", {
  game <- abstract_game(air = TRUE) |> add_supply_unit("C2002", "commonwealth", kind = "depot", name = "D1")
  expect_equal(supply_units(rail_supply_units(game, "D1", "C2008"))$hex, c("C2002", "C2008"))
  expect_error(rail_supply_units(game, c("D1", "S1"), "C2008"), class = "rule_violation")
})

test_that("32.36, 47.33: the Commonwealth ships one supply unit a stage to a port at half capacity or better", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_supply_unit("E3613", "commonwealth", name = "S1") |>
    add_supply_unit("E3613", "commonwealth", name = "S2")
  shipped <- ship_supply_unit(game, "S1", "Alexandria", "Tobruk")
  expect_equal(supply_units(shipped)$hex[1], "C4807")
  expect_equal(tail(shipped$log$case, 1), "32.36")
  expect_error(ship_supply_unit(shipped, "S2", "Alexandria", "Benghazi"), class = "rule_violation")
  expect_error(ship_supply_unit(game, "S1", "Alexandria", "Bardia"), class = "rule_violation")
  low <- set_port(game, "Tobruk", level = 2)
  expect_error(ship_supply_unit(low, "S1", "Alexandria", "Tobruk"), class = "rule_violation")
  half <- set_port(game, "Tobruk", level = 3)
  expect_equal(supply_units(ship_supply_unit(half, "S1", "Alexandria", "Tobruk"))$hex[1], "C4807")
  depot <- game_new(example_map(), air = TRUE, strict = FALSE) |> add_supply_unit("E3613", "commonwealth", kind = "depot", name = "D1")
  expect_error(ship_supply_unit(depot, "D1", "Alexandria", "Tobruk"), class = "rule_violation")
})

test_that("32.35, 47.34: Axis coastal shipping carries a supply unit for 2,000 tons in at most two ships", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_supply_unit("Tripoli", "axis", name = "A1") |>
    add_coastal_ship("One", "Tripoli", tons = 1000) |>
    add_coastal_ship("Two", "Tripoli", tons = 1000) |>
    add_coastal_ship("Three", "Tripoli", tons = 500)
  shipped <- ship_supply_unit(game, "A1", "Tripoli", "Benghazi", ships = c("One", "Two"))
  expect_equal(supply_units(shipped)$hex, "at sea from Tripoli to Benghazi")
  expect_equal(tail(shipped$log$case, 1), "56.31")
  expect_error(sail_coastal(shipped, "One", "Benghazi"), class = "rule_violation")
  expect_error(ship_supply_unit(shipped, "A1", "Tripoli", "Benghazi", ships = c("One", "Two")), class = "rule_violation")
  later <- sandfront:::set_mark(shipped, c("One", "Two"), "ship cp", 0, "stage")
  expect_error(ship_supply_unit(later, "A1", "Tripoli", "Benghazi", ships = c("One", "Three")), class = "rule_violation")
  landed <- ship_supply_unit(later, "A1", "Tripoli", "Benghazi", ships = c("One", "Two"))
  expect_equal(supply_units(landed)$hex, "A4827")
  expect_equal(tail(landed$log$case, 1), "32.35")
  expect_error(ship_supply_unit(game, "A1", "Tripoli", "Benghazi", ships = c("One", "Three")), class = "rule_violation")
  expect_error(ship_supply_unit(game, "A1", "Tripoli", "Benghazi", ships = c("One", "Two", "Three")), class = "rule_violation")
  depot <- game_new(example_map(), air = TRUE, strict = FALSE) |>
    add_supply_unit("Tripoli", "axis", kind = "depot", name = "D1") |>
    add_coastal_ship("One", "Tripoli", tons = 1000) |>
    add_coastal_ship("Two", "Tripoli", tons = 1000)
  expect_error(ship_supply_unit(depot, "D1", "Tripoli", "Benghazi", ships = c("One", "Two")), class = "rule_violation")
})

test_that("32.37: one supply unit a game-turn is flown to a headquarters behind the front", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_supply_unit("C2001", "commonwealth", name = "S1") |>
    add_supply_unit("C2001", "commonwealth", name = "S2") |>
    add_custom_unit("7 Armd Div", "Commonwealth", "C2006", category = "headquarters", stacking = 5)
  flown <- fly_supply_unit(game, "S1", "C2006")
  units <- supply_units(flown)
  expect_equal(units$hex[units$name == "S1"], "C2006")
  expect_equal(sum(units$fuel), 108)
  expect_equal(tail(flown$log$case, 1), "32.37")
  expect_error(fly_supply_unit(flown, "S2", "C2006"), class = "rule_violation")
  expect_error(move_supply_unit(sandfront:::set_mark(flown, "S1", "motorization", 30, "game"), "S1", "C2007"), class = "rule_violation")
  expect_error(fly_supply_unit(game, "S1", "C2005"), class = "rule_violation")
  expect_error(fly_supply_unit(at_step(game, "movement"), "S1", "C2006"), class = "rule_violation")
  near <- add_custom_unit(game, "Pz", "German", "C2104", strength_of("Pz III H", 5))
  expect_error(fly_supply_unit(near, "S1", "C2006"), class = "rule_violation")
  group <- game_new(example_map(), strict = FALSE) |>
    add_supply_unit("C2001", "commonwealth", name = "S1") |>
    add_custom_unit("7 Armd Div", "Commonwealth", "C2008", category = "headquarters", stacking = 5) |>
    add_custom_unit("Battle Group A", "Commonwealth", "C2006", category = "headquarters", stacking = 2)
  expect_error(fly_supply_unit(group, "S1", "C2006"), class = "rule_violation")
})

test_that("32.37: not beyond the foremost friendly division", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_supply_unit("C2010", "axis", name = "A1") |>
    add_custom_unit("21 Pz Div", "German", "C2010", category = "headquarters", stacking = 5) |>
    add_custom_unit("Brigade", "German", "C2001", category = "headquarters", stacking = 2)
  expect_equal(supply_units(fly_supply_unit(game, "A1", "C2001"))$hex, "C2001")
  west <- game
  west$units$hex <- c("C2001", "C2010")
  west$supplies$hex <- "C2001"
  expect_error(fly_supply_unit(west, "A1", "C2010"), class = "rule_violation")
})

test_that("47.35: with the air game the flight takes transport planes", {
  game <- game_new(example_map(), air = TRUE, strict = FALSE) |>
    add_supply_unit("C2001", "commonwealth", name = "S1") |>
    add_supply_unit("C2001", "commonwealth", ammunition = 10, fuel = 37, name = "S2") |>
    add_custom_unit("7 Armd Div", "Commonwealth", "C2006", category = "headquarters", stacking = 5)
  expect_error(fly_supply_unit(game, "S1", "C2006", planes = 49), class = "rule_violation")
  flown <- fly_supply_unit(game, "S1", "C2006", planes = 50)
  expect_equal(tail(flown$log$case, 1), "47.35")
  expect_error(fly_supply_unit(game, "S2", "C2006", planes = 19), class = "rule_violation")
})

test_that("32.12: a supply unit is a supply dump for raiders (27.55) and bombers (41.35)", {
  game <- game_new(example_map(), strict = FALSE, logistics = FALSE) |>
    add_custom_unit("Cars", "Commonwealth", "C2003", strength_of("Stuart M3", 6), category = "recce") |>
    form_raiders("Cars", "LRDG") |>
    add_supply_unit("C2004", "axis", name = "A1")
  left <- function(state) unlist(filter(state$supplies, .data$holder %in% "A1")[c("ammunition", "fuel")])
  expect_equal(left(raid_hex(game, "LRDG 1", "C2004", "dump", roll = 1)), c(ammunition = 36, fuel = 54))
  expect_equal(left(raid_hex(game, "LRDG 1", "C2004", "dump", roll = 3)), c(ammunition = 40, fuel = 60))
  expect_equal(left(hit_target(game, "C2004", "dump", 20, "axis")), c(ammunition = 32, fuel = 48))
  expect_false("A1" %in% hit_target(game, "C2004", "dump", 100, "axis")$supplies$holder)
  decoy <- add_supply_unit(game, "C2005", "axis", name = "A2") |> add_supply_unit("C2005", "axis", name = "A3")
  decoy <- add_supply_unit(decoy, "C2002", "axis", "dummy supply unit", name = "D1")
  expect_false("D1" %in% raid_hex(decoy, "LRDG 1", "C2002", "dump", roll = 1)$supplies$holder)
})

test_that("32.21: in an assault each counter of a formation pays once, and its headquarters does not pay for it again", {
  game <- abstract_game() |>
    add_custom_unit("Bde HQ", "Commonwealth", "C2002", strength_of("m", 1, "Commonwealth")) |>
    edit_unit("Bde HQ", headquarters = TRUE) |>
    add_custom_unit("1 Bn", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("2 Bn", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Foe", "Italian", "C2003", strength_of("m", 2, "Italian")) |>
    add_supply_unit("C2003", "axis") |>
    at_step("assault", "commonwealth")
  game$units$attached_to[match(c("1 Bn", "2 Bn"), game$units$name)] <- find_unit(game, "Bde HQ")
  fought <- close_assault(game, c("Bde HQ", "1 Bn", "2 Bn"), "C2003", attacker_roll = 34, defender_roll = 34, morale_rolls = c(34, 34))
  expect_equal(supply_units(fought, "commonwealth")$ammunition, 40 - 3 * abstract_ammunition("assault", phasing = TRUE))
  expect_equal(supply_units(spend_abstract_ammunition(game, "Bde HQ", "assault", phasing = TRUE), "commonwealth")$ammunition, 40 - 3 * abstract_ammunition("assault", phasing = TRUE))
  loaded <- set_mark(game, find_unit(game, "Bde HQ"), "starting ammunition", 2, "game")
  expect_equal(supply_units(close_assault(loaded, c("Bde HQ", "1 Bn", "2 Bn"), "C2003", attacker_roll = 34, defender_roll = 34, morale_rolls = c(34, 34)), "commonwealth")$ammunition,
               42 - 3 * abstract_ammunition("assault", phasing = TRUE))
})
