patrol_game <- function(...) {
  game_new(example_map(), strict = FALSE, ...) |>
    add_custom_unit("Cars", "Commonwealth", "C2003", strength_of("Stuart M3", 6), category = "recce") |>
    add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian"))
}

test_that("16.5: two patrol points and a roll of 4 describe two units", {
  expect_equal(patrol(2, rolls = c(1, 4, 1))$described, 2)
})

test_that("16.33, F126: under reading B a patrol of light tanks has the -1 of recce on the survival table", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Lights", "Commonwealth", "C2003", strength_of("Mark VI Light", 6), category = "tank") |>
    add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian"))
  lost <- \(state) tail(state$log$text[state$log$case == "16.33"], 1)
  plain <- send_patrol(game, "Lights", "C2004", points = 1, rolls = c(5, 4, 1))
  expect_match(lost(plain), "1 killed and 0 captured")
  other <- send_patrol(set_rulings(game, F126 = "B"), "Lights", "C2004", points = 1, rolls = c(5, 4, 1))
  expect_match(lost(other), "0 killed and 1 captured")
})

test_that("16.12: two recce points go from hex A against occupied hex B", {
  after <- send_patrol(patrol_game(), "Cars", "C2004", points = 2, rolls = c(1, 4, 1))
  expect_equal(get_mark(after, "C2003", "patrol points sent"), 2)
  expect_true("16.7" %in% after$log$case)
  expect_error(send_patrol(patrol_game(), "Cars", "C2004", points = 7, rolls = c(1, 4, 1)), class = "rule_violation")
})

test_that("16.6, 16.7, 16.8: chart cells", {
  expect_equal(unlist(charts[["16.6"]]$rows[[2]])[2:3], c("0", "1"), ignore_attr = TRUE)
  expect_equal(charts[["16.7"]]$rows[[6]][[4]], "all")
  expect_equal(as.numeric(charts[["16.7"]]$rows[[5]][[3]]), 3)
  expect_equal(patrol(3, rolls = c(1, 6, 1))$described, Inf)
  expect_equal(patrol(1, rolls = c(1, 1, 1))$described, 0)
  expect_equal(patrol(2, rolls = c(1, 1, 6))$enemy_killed, 1)
  expect_equal(patrol(2, rolls = c(1, 1, 5))$enemy_captured, 1)
})

test_that("16.33: recce subtract one and a lost patrol learns nothing", {
  expect_equal(patrol(2, recce = TRUE, rolls = c(4, 4, 1))$captured, 0)
  expect_equal(patrol(2, recce = FALSE, rolls = c(4, 4, 1))$captured, 1)
  gone <- patrol(1, rolls = c(5, 6, 5))
  expect_equal(gone$described, 0)
  expect_equal(c(gone$enemy_killed, gone$enemy_captured), c(1, 0))
})

test_that("16.32: a hex without combat units is safe; anti-air and engineers do not count", {
  expect_equal(patrol(2, combat_units = FALSE, rolls = c(6, 4, 1))$killed, 0)
  expect_equal(patrol_counts_as_combat(c("infantry", "anti-air", "engineer", "tank")), c(TRUE, FALSE, FALSE, TRUE))
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Cars", "Commonwealth", "C2003", strength_of("Stuart M3", 6), category = "recce") |>
    add_custom_unit("Flak", "German", "C2004", strength_of("Heavy (88mm Flak)", 4))
  after <- send_patrol(game, "Cars", "C2004", points = 2, rolls = c(6, 4, 1))
  expect_equal(sum(after$strength$toe[after$strength$unit_id == find_unit(after, "Cars")]), 6)
})

test_that("16.13, 16.14, 16.15, 16.17, 16.22: limits of a patrol", {
  expect_true(patrol_allowed(per_hex = c(2, 1), range = 5))
  expect_false(patrol_allowed(per_hex = 3))
  expect_false(patrol_allowed(per_hex = c(2, 2)))
  expect_false(patrol_allowed(cohesion = -8))
  expect_false(patrol_allowed(weather = c("normal", "sandstorm")))
  expect_false(patrol_allowed(range = 6))
  expect_false(patrol_allowed(target_bombed = TRUE))
  game <- patrol_game()
  expect_error(send_patrol(game, "Cars", "C2004", points = 3, rolls = c(1, 1, 1)), class = "rule_violation")
  once <- send_patrol(game, "Cars", "C2004", points = 1, rolls = c(1, 1, 1))
  twice <- send_patrol(once, "Cars", "C2004", points = 1, rolls = c(1, 1, 1))
  expect_equal(get_mark(twice, "C2004", "patrol points received"), 2)
  expect_error(send_patrol(twice, "Cars", "C2004", points = 1, rolls = c(1, 1, 1)), class = "rule_violation")
  tired <- edit_unit(game, "Cars", cohesion = -8)
  expect_error(send_patrol(tired, "Cars", "C2004", rolls = c(1, 1, 1)), class = "rule_violation")
  stormy <- game
  stormy$weather <- list(kind = "sandstorm", sections = "C")
  expect_error(send_patrol(stormy, "Cars", "C2004", rolls = c(1, 1, 1)), class = "rule_violation")
  far <- edit_unit(game, "Foot", hex = "C2010")
  expect_error(send_patrol(far, "Cars", "C2010", rolls = c(1, 1, 1)), class = "rule_violation")
  expect_error(send_patrol(game, "Cars", "C2006", rolls = c(1, 1, 1)), class = "rule_violation")
})

test_that("16.21: a bombed hex is not reconnoitred", {
  game <- set_mark(patrol_game(), "C2004", "bombarded", 1, until = "stage")
  expect_error(send_patrol(game, "Cars", "C2004", rolls = c(1, 1, 1)), class = "rule_violation")
})

test_that("16.11: foot infantry sends no patrol", {
  game <- patrol_game() |> add_custom_unit("Rifles", "Commonwealth", "C2003", strength_of("m", 6, "Commonwealth"))
  expect_error(send_patrol(game, "Rifles", "C2004", rolls = c(1, 1, 1)), class = "rule_violation")
  expect_true(patrol_eligible("tank", "Mark VI Light"))
  expect_false(patrol_eligible("tank", "Matilda Mk.II"))
})

test_that("16.33, 16.34: captured points become prisoners and the owner loses a point", {
  game <- patrol_game() |> add_custom_unit("Motor", "Commonwealth", "C2003", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0))
  after <- send_patrol(game, "Motor", "C2004", points = 2, rolls = c(4, 4, 5))
  expect_equal(sum(strength_in(after, find_unit(after, "Motor"))$toe), 5)
  expect_equal(after$prisoners$points[after$prisoners$side == "axis"], 1)
  expect_equal(after$prisoners$points[after$prisoners$side == "commonwealth"], 1)
  expect_equal(sum(strength_in(after, find_unit(after, "Foot"))$toe), 5)
  expect_true(all(c("16.33", "16.34") %in% after$log$case))
  wiped <- send_patrol(game, "Motor", "C2004", points = 2, rolls = c(6, 4, 5))
  expect_equal(sum(wiped$prisoners$side == "commonwealth"), 0)
  expect_equal(sum(strength_in(wiped, find_unit(wiped, "Foot"))$toe), 5)
  expect_equal(patrol_loss_unit(c("headquarters", "truck", "anti-air")), 2)
  expect_equal(patrol_loss_unit(c("headquarters", "infantry")), 2)
  expect_true(is.na(patrol_loss_unit("raider")))
})

test_that("16.51 to 16.55: what the owner must tell", {
  here <- tibble::tibble(name = c("1 Bn", "Div HQ", "2 Coy", "Sappers"), category = c("infantry", "headquarters", "infantry", "engineer"),
                         size = c("battalion", "division", "company", "battalion"), toe = c(6, 0, 2, 1), motorized = FALSE)
  expect_equal(patrol_report_units(here, 2)$name, c("1 Bn", "Sappers"))
  expect_equal(patrol_report_units(here, 1, unwanted = "1 Bn")$name, "Sappers")
  expect_error(patrol_report_units(here, 1, chosen = "Div HQ"), class = "rule_violation")
  expect_equal(patrol_report_units(here[2, ], 1)$name, "Div HQ")
  expect_true(patrol_report_ok(8, 6))
  expect_false(patrol_report_ok(9, 6))
  game <- patrol_game()
  expect_equal(patrol_report(game, "C2004", 1, reported_toe = c(Foot = 8))$toe, 8)
  expect_error(patrol_report(game, "C2004", 1, reported_toe = c(Foot = 9)), class = "rule_violation")
})

test_that("16.41 to 16.46: dummy tank battalions", {
  expect_equal(dummy_tank_values()$cpa, 0)
  expect_false(dummy_tanks_allowed("Italian"))
  expect_false(dummy_tanks_allowed("German", in_play = 3))
  expect_false(dummy_tanks_allowed("German", in_hex = 1))
  expect_false(dummy_tanks_allowed("German", stores = 9))
  expect_true(dummy_tanks_lost("close assault", armor_left = 5))
  expect_false(dummy_tanks_lost("anti-armor", armor_left = 5))
  game <- game_new(example_map(), strict = FALSE, logistics = TRUE) |>
    add_custom_unit("Tanks", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Ariete", "Italian", "C2008", strength_of("M 13/40", 4)) |>
    add_dump("C2003", "commonwealth", stores = 15)
  placed <- place_dummy_tanks(game, "C2003")
  expect_equal(stock(placed, "C2003")$stores, 5)
  expect_equal(sum(placed$works$kind == "dummy tanks"), 1)
  expect_true("16.42" %in% placed$log$case)
  expect_error(place_dummy_tanks(placed, "C2003"), class = "rule_violation")
  expect_error(place_dummy_tanks(game, "C2008", "Italian"), class = "rule_violation")
  expect_error(place_dummy_tanks(game |> add_custom_unit("B", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4)), "C2002"), class = "rule_violation")
  told <- patrol_report(placed, "C2003", Inf, dummy_name = "4th Royal Tank Regt", dummy_toe = 9)
  expect_true("4th Royal Tank Regt" %in% told$name)
  kept <- remove_dummy_tanks(placed, "C2003", "anti-armor", armor_left = 3)
  expect_equal(sum(kept$works$kind == "dummy tanks"), 1)
  gone <- remove_dummy_tanks(placed, "C2003", "close assault")
  expect_equal(sum(gone$works$kind == "dummy tanks"), 0)
  expect_true("16.46" %in% gone$log$case)
  expect_error(remove_dummy_tanks(gone, "C2003"), class = "rule_violation")
})

test_that("16.44: a dummy may carry the name of a battalion in play", {
  expect_equal(dummy_tank_report("4th Royal Tank Regt", 9)$name, "4th Royal Tank Regt")
})

test_that("16.16: each patrol point costs one ammunition and two fuel in the hex of origin", {
  expect_equal(patrol_supplies(3), tibble::tibble(ammunition = 3, fuel = 6))
  game <- patrol_game(logistics = TRUE) |> add_dump("C2003", "commonwealth", ammunition = 5, fuel = 10)
  after <- send_patrol(game, "Cars", "C2004", points = 2, rolls = c(1, 1, 1))
  expect_equal(stock(after, "C2003")$fuel, 6)
  expect_equal(stock(after, "C2003")$ammunition, 3)
  dry <- patrol_game(logistics = TRUE)
  expect_error(send_patrol(dry, "Cars", "C2004", points = 2, rolls = c(1, 1, 1)), class = "rule_violation")
})

test_that("16.11, 16.12: only the light tanks of a mixed unit or headquarters patrol, and they take the loss", {
  mixed <- function(category) {
    game_new(example_map(), strict = FALSE) |>
      add_custom_unit("Mixed", "Commonwealth", "C2003",
                      bind_rows(strength_of("Matilda Mk.II", 4), strength_of("Mark VI Light", 2)), category = category) |>
      add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian"))
  }
  for (category in c("tank", "headquarters")) {
    after <- send_patrol(mixed(category), "Mixed", "C2004", points = 2, rolls = c(5, 1, 1))
    left <- after$strength[after$strength$unit_id == unit_of(after, "Mixed")$unit_id, ]
    expect_equal(left$toe[match(c("Matilda Mk.II", "Mark VI Light"), left$model)], c(4, 1))
    expect_error(send_patrol(after, "Mixed", "C2004", points = 2, rolls = c(1, 1, 1)), class = "rule_violation")
  }
})

test_that("16.34: the owner names the combat unit that takes the loss, and a truck goes first without one", {
  game <- patrol_game() |> add_custom_unit("Second", "Italian", "C2004", strength_of("s", 6, "Italian"))
  held <- function(state, unit) sum(strength_in(state, unit_of(state, unit)$unit_id)$toe)
  expect_equal(held(send_patrol(game, "Cars", "C2004", rolls = c(1, 1, 6)), "Second"), 6)
  expect_equal(held(send_patrol(game, "Cars", "C2004", rolls = c(1, 1, 6), victim = "Second"), "Second"), 5)
  expect_error(send_patrol(game, "Cars", "C2004", rolls = c(1, 1, 6), victim = "Cars"), class = "rule_violation")
  flak <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Cars", "Commonwealth", "C2003", strength_of("Stuart M3", 6), category = "recce") |>
    add_custom_unit("Flak", "Italian", "C2004", strength_of("s", 3, "Italian"), category = "anti-air")
  flak <- set_units(flak, unit_of(flak, "Flak")$unit_id, medium = 2)
  after <- send_patrol(flak, "Cars", "C2004", rolls = c(1, 1, 6))
  expect_equal(c(held(after, "Flak"), unit_of(after, "Flak")$medium), c(3, 1))
})

test_that("16.45, 16.51: a unit with the name of the dummy still reports within two points", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Tanks", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 4)) |>
    place_dummy_tanks("C2003")
  expect_error(patrol_report(game, "C2003", dummy_name = "Tanks", reported_toe = c(Tanks = 9)), class = "rule_violation")
})

test_that("3.34, 3.35: a headquarters that loses its last tank stays without combat strength", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Regt HQ", "Italian", "C2003", strength_of("CV 33 (L3/35)", 1, "Italian"), category = "headquarters") |>
    add_custom_unit("Foot", "Commonwealth", "C2004", strength_of("m", 6, "Commonwealth"))
  game <- set_units(game, unit_of(game, "Regt HQ")$unit_id, headquarters = TRUE)
  after <- send_patrol(game, "Regt HQ", "C2004", rolls = c(5, 1, 1))
  expect_true(unit_of(after, "Regt HQ")$active)
  expect_equal(get_mark(after, unit_of(after, "Regt HQ")$unit_id, "non-combat headquarters"), 1)
})

test_that("16.12, 16.21: whole points of different units, and a barrage on a unit with a longer name bars nothing", {
  expect_error(send_patrol(patrol_game(), "Cars", "C2004", points = 1.5), class = "rule_violation")
  expect_error(send_patrol(patrol_game(), c("Cars", "Cars"), "C2004"), class = "rule_violation")
  game <- patrol_game() |> note("12.6", "10 points on 2nd Foot, roll 11: pinned, 0 points lost")
  expect_no_error(send_patrol(game, "Cars", "C2004", rolls = c(1, 1, 1)))
})

test_that("16.34, 16.51: the report speaks of the strength before the objective loss", {
  after <- send_patrol(patrol_game(), "Cars", "C2004", rolls = c(1, 4, 6))
  expect_equal(patrol_report(after, "C2004", reported_toe = c(Foot = 8))$toe, 8)
  expect_error(patrol_report(after, "C2004", reported_toe = c(Foot = 3)), class = "rule_violation")
})

test_that("16.33: the trucks of motorised infantry lost on patrol go with it", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Lorried", "Commonwealth", "C2003", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian"))
  game <- set_units(game, unit_of(game, "Lorried")$unit_id, medium = 6)
  expect_equal(unit_of(send_patrol(game, "Lorried", "C2004", rolls = c(5, 1, 1)), "Lorried")$medium, 5)
})

test_that("16.43: no dummy tanks beside an Italian unit", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Panzer", "German", "C2004", strength_of("Pz III H", 6, "German"), category = "tank") |>
    add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian"))
  expect_error(place_dummy_tanks(game, "C2004", nation = "German"), class = "rule_violation")
})
