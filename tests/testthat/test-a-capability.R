test_that("6.11: a printed allowance of 0 counts as 10 except for movement", {
  expect_equal(effective_cpa(0), 10)
  expect_equal(effective_cpa(0, movement = TRUE), 0)
  expect_equal(effective_cpa(c(8, 25)), c(8, 25))
})

test_that("6.13: a tank battalion with an allowance of 25 spends 25 without disorganization", {
  expect_equal(disorganization(cpa = 25, spent = 0, cost = 25), 0)
})

test_that("6.14: after a retreat of 6 points a unit with an allowance of 8 has 2 left", {
  expect_equal(cp_left(cpa = 8, spent = 6), 2)
  expect_equal(cp_left(cpa = 8, spent = 11), 0)
})

test_that("6.15: a formation has the allowance of its slowest unit", {
  expect_equal(formation_cpa(c(25, 20, 10)), 10)
})

test_that("6.17: a battalion with an allowance of 8 has 20 on medium trucks", {
  expect_equal(carried_cpa("medium"), 20)
  expect_true(can_motorize(toe = 6, trucks = c(0, 6, 0), basic_cpa = 8))
  expect_false(can_motorize(toe = 6, trucks = c(0, 6, 0), basic_cpa = 15))
  expect_false(can_motorize(toe = 6, trucks = c(0, 5, 0), basic_cpa = 8))
})

test_that("6.17: guns listed with 0+ need a medium or heavy truck point for each strength point", {
  expect_true(can_motorize(toe = 4, trucks = c(0, 2, 2), basic_cpa = 0, guns = TRUE))
  expect_false(can_motorize(toe = 4, trucks = c(8, 2, 1), basic_cpa = 0, guns = TRUE))
})

test_that("8.95: 4 light, 2 medium and 1 heavy truck points carry a battalion of six points", {
  expect_true(can_motorize(toe = 6, trucks = c(4, 2, 1)))
  expect_false(can_motorize(toe = 6, trucks = c(4, 2, 0)))
})

test_that("6.21: an allowance of 15 and 18 points spent give three disorganization points", {
  expect_equal(disorganization(cpa = 15, spent = 0, cost = 18), 3)
})

test_that("6.22: cohesion -1 and three disorganization points give -4", {
  expect_equal(change_cohesion(-1, dp = 3), -4)
})

test_that("6.22: allowance 8, cohesion -2, five points moved and five for the assault give cohesion -4", {
  dp <- disorganization(cpa = 8, spent = 5, cost = 5)
  expect_equal(dp, 2)
  expect_equal(change_cohesion(-2, dp = dp), -4)
})

test_that("6.23: cohesion -3 and five reorganization points give +2, and never more than +10", {
  expect_equal(change_cohesion(-3, rp = 5), 2)
  expect_equal(change_cohesion(8, rp = 5), 10)
})

test_that("6.24: cohesion -1 and an idle stage give 0, not +4", {
  expect_equal(idle_recovery(-1), 0)
  expect_equal(idle_recovery(-9), -4)
  expect_equal(idle_recovery(3), 3)
})

test_that("6.26: a unit at -26 may refuel and consume but not move, attack or defend", {
  expect_true(is_collapsed(-26))
  expect_false(is_collapsed(-25))
  expect_false(collapsed_may("move", -26))
  expect_false(collapsed_may("attack", -30))
  expect_false(collapsed_may("defend", -26))
  expect_true(collapsed_may("refuel", -26))
  expect_true(collapsed_may("consume", -40))
  expect_true(collapsed_may("move", -25))
})

test_that("6.27: three brigades at -4, -1 and +3 fight at -1", {
  expect_equal(group_cohesion(c(-4, -1, 3), stacking = c(2, 2, 2)), -1)
})

test_that("6.27: the largest unit decides", {
  expect_equal(group_cohesion(c(-4, 6, 3), stacking = c(5, 2, 1)), -4)
})

test_that("6.28: a brigade of three battalions is worked out before the brigades are averaged", {
  level <- formation_cohesion(cohesion = c(0, 0, 9, -6, 0, 3), stacking = c(2, 2, 2, 1, 1, 1), id = 1:6, parent = c(NA, NA, NA, 3, 3, 3))
  expect_equal(group_cohesion(c(-6, 0, 3), c(1, 1, 1)), -1)
  expect_equal(level, round(mean(c(0, 0, -1))))
  expect_equal(formation_cohesion(c(-4, -1, 3), c(2, 2, 2)), -1)
})

test_that("6.28, 6.29: the level of a formation in a game comes from its attached units, which keep their own", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Bde HQ", "Commonwealth", "C2002", category = "headquarters", stacking = 2) |>
    add_custom_unit("1 Bn", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("2 Bn", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth"))
  ids <- game$units$unit_id
  game <- game |>
    edit_unit(ids[2], attached_to = ids[1], cohesion = -6) |>
    edit_unit(ids[3], attached_to = ids[1], cohesion = -2) |>
    edit_unit(ids[1], cohesion = 4)
  expect_equal(unit_cohesion(game, "Bde HQ"), -4)
  expect_equal(game$units$cohesion, c(4, -6, -2))
})

test_that("6.3: the capability point summary", {
  expect_equal(action_cost("break contact"), 2)
  expect_equal(action_cost("disengage"), 4)
  expect_equal(action_cost("detach"), 1)
  expect_equal(action_cost("attach unassigned"), 2)
  expect_equal(action_cost("reserve"), 0)
})

test_that("8.17: a unit on foot spends at most 150% of its allowance", {
  expect_equal(movement_limit(8, motorized = FALSE), 12)
  expect_equal(movement_limit(10, motorized = FALSE), 15)
  expect_equal(movement_limit(25, motorized = TRUE), Inf)
})

test_that("18.24: an infantry unit released from Reserve II has an allowance of 5", {
  expect_equal(movement_limit(10, motorized = FALSE, reserve = 2), 5)
  expect_equal(movement_limit(25, motorized = TRUE, reserve = 2), 12)
  expect_equal(movement_limit(25, motorized = TRUE, reserve = 1), 25)
})

test_that("6.24, 8.73: a unit that spent points, trained or went by rail earns no idle recovery", {
  expect_true(earns_idle_recovery(cp_spent = 0))
  expect_false(earns_idle_recovery(cp_spent = 1))
  expect_false(earns_idle_recovery(cp_spent = 0, training = TRUE))
  expect_false(earns_idle_recovery(cp_spent = 0, by_rail = TRUE))
})

formation_on_trucks <- function(light = 0, medium = 0, heavy = 0, guns = 0, away = FALSE) {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("HQ", "Italian", "C2104", strength_of("m", 0, "Italian")[0, ], category = "headquarters", stacking = 3) |>
    add_custom_unit("First", "Italian", "C2104", strength_of("m", 6, "Italian")) |>
    add_custom_unit("Second", "Italian", if (away) "C2208" else "C2104", strength_of("m", 6, "Italian"))
  if (guns > 0) game <- add_custom_unit(game, "Guns", "Italian", "C2104", strength_of("75/27", guns), category = "artillery")
  game$units$attached_to[-1] <- game$units$unit_id[1]
  game$units$id_code[1] <- "h"
  set_units(game, game$units$unit_id[1], light = light, medium = medium, heavy = heavy)
}

test_that("8.95, 8.96: the trucks of a headquarters motorize the formation that stands with it", {
  expect_equal(unit_cpa(formation_on_trucks(), "HQ"), 10)
  expect_equal(unit_cpa(formation_on_trucks(medium = 11), "HQ"), 10)
  expect_equal(unit_cpa(formation_on_trucks(medium = 12), "HQ"), 20)
  expect_equal(unit_cpa(formation_on_trucks(light = 8, medium = 4, heavy = 2), "HQ"), 20)
  expect_equal(unit_cpa(formation_on_trucks(light = 8, medium = 4, heavy = 1), "HQ"), 10)
  expect_equal(unit_cpa(formation_on_trucks(medium = 12), "First"), 20)
})

test_that("8.96: a battalion away from its headquarters has no part in the trucks", {
  game <- formation_on_trucks(medium = 12, away = TRUE)
  expect_equal(unit_cpa(game, "Second"), 10)
  expect_equal(unit_cpa(game, "First"), 20)
})

test_that("4.46: a headquarters with an asterisk keeps its allowance whatever it is assigned", {
  marked <- filter(unit_types, .data$keeps_cpa)
  expect_equal(nrow(marked), 10)
  graziani <- scenario_game("Graziani's Offensive", example_map())
  units <- filter(graziani$units, .data$category == "headquarters") |> inner_join(select(marked, "nation", "id_code", printed = "cpa"), by = c("nation", "id_code"))
  expect_gt(nrow(units), 10)
  alone <- graziani
  alone$units$attached_to <- NA_integer_
  expect_equal(map_dbl(units$unit_id, \(id) unit_cpa(alone, id)), as.numeric(units$printed))
})

test_that("49.14: a tank holds fuel for its own allowance and a truck what chart 54.2 says", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Mixed", "Commonwealth", "C2002", bind_rows(strength_of("Matilda Mk.II", 2), strength_of("A13 Cruiser", 2)))
  game <- set_units(game, game$units$unit_id[1], light = 1, medium = 2)
  each <- \(model) fuel_capacity(strength_of(model, 2))
  expect_equal(fuel_load(game, "Mixed"), each("Matilda Mk.II") + each("A13 Cruiser") + truck_load("light", "fuel_capacity") + 2 * truck_load("medium", "fuel_capacity"))
})
