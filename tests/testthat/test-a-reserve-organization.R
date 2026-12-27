foot <- function(n = 6) strength_of("m", n, "Commonwealth")
tanks <- function(n = 9) strength_of("Pz III H", n)
at_step <- function(game, key, side = "commonwealth") {
  game$options$strict <- TRUE
  game$clock$player_a <- side
  game$clock$step <- which(sequence_of_play()$key == key)[1]
  game$clock$stage <- 1
  game
}
base_game <- function() game_new(example_map(), strict = FALSE)
brigade <- function() {
  game <- base_game() |>
    add_custom_unit("Bde HQ", "Commonwealth", "C2102", category = "headquarters", stacking = 2) |>
    add_custom_unit("1 Bn", "Commonwealth", "C2102", foot()) |>
    add_custom_unit("2 Bn", "Commonwealth", "C2102", foot())
  edit_unit(game, c("1 Bn", "2 Bn"), assigned_to = game$units$unit_id[1])
}

test_that("18.12, 18.26: a unit goes into Reserve I in the reserve designation phase at no cost", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2101", strength_of("Matilda Mk.II", 4))
  held <- set_reserve(at_step(game, "reserve"), "Tanks")
  expect_equal(held$units$reserve, 1)
  expect_equal(held$units$cp_spent, 0)
  expect_equal(tail(held$log$case, 1), "18.12")
})

test_that("18.11, 18.15: only the phasing player places units in reserve, and only in that phase", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2101", strength_of("Matilda Mk.II", 4))
  expect_error(set_reserve(at_step(game, "movement"), "Tanks"), class = "rule_violation")
  expect_error(set_reserve(at_step(game, "reserve", "axis"), "Tanks"), class = "rule_violation")
  loose <- game
  loose$clock$player_a <- "axis"
  loose$clock$step <- which(sequence_of_play()$key == "reserve")[1]
  err <- expect_error(set_reserve(loose, "Tanks"), class = "rule_violation")
  expect_equal(err$case, "18.11")
})

test_that("18.22: a unit in Reserve I moves one hex and not into an enemy zone, a unit in Reserve II not at all", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2204", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Brigade", "German", "C2306", tanks(), stacking = 2) |>
    edit_unit("Tanks", reserve = 1)
  expect_equal(move_unit(game, "Tanks", "C2304")$units$hex[1], "C2304")
  err <- expect_error(move_unit(game, "Tanks", c("C2304", "C2303")), class = "rule_violation")
  expect_equal(err$case, "18.22")
  expect_error(move_unit(game, "Tanks", "C2205"), class = "rule_violation")
  err <- expect_error(move_unit(edit_unit(game, "Tanks", reserve = 2), "Tanks", "C2304"), class = "rule_violation")
  expect_equal(err$case, "18.22")
})

test_that("18.13, 18.23: a unit released from Reserve I does not choose to exceed its allowance", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2301", strength_of("Matilda Mk.II", 4)) |>
    edit_unit("Tanks", reserve = 1)
  free <- release_reserve(game, "Tanks")
  expect_equal(free$units$reserve, 0)
  expect_true(free$units$released)
  expect_equal(free$units$cp_spent, 0)
  expect_equal(tail(free$log$case, 1), "18.23")
  cpa <- unit_cpa(free, "Tanks")
  tired <- edit_unit(free, "Tanks", cp_spent = cpa - 2)
  expect_no_error(move_unit(tired, "Tanks", "C2302"))
  err <- expect_error(move_unit(tired, "Tanks", c("C2302", "C2303")), class = "rule_violation")
  expect_equal(err$case, "18.23")
  err <- expect_error(release_reserve(free, "Tanks"), class = "rule_violation")
  expect_equal(err$case, "18.13")
})

test_that("18.24: a unit released from Reserve II has half its allowance, rounded down", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2301", foot()) |>
    edit_unit("Foot", reserve = 2)
  free <- release_reserve(game, "Foot")
  expect_equal(tail(free$log$case, 1), "18.24")
  expect_equal(move_unit(free, "Foot", c("C2302", "C2303"))$units$cp_spent, 4)
  err <- expect_error(move_unit(free, "Foot", c("C2302", "C2303", "C2304")), class = "rule_violation")
  expect_equal(err$case, "18.24")
})

test_that("18.25: a released unit moves in the next segment wherever the enemy is", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2301", strength_of("Matilda Mk.II", 4)) |>
    edit_unit("Tanks", reserve = 1, moved_now = TRUE, near_enemy = FALSE) |>
    at_step("release")
  free <- release_reserve(game, "Tanks")
  free$clock$step <- which(sequence_of_play()$key == "movement")[1]
  expect_equal(move_unit(free, "Tanks", "C2302")$units$hex, "C2302")
})

test_that("18.21, 18.22, 18.23, 18.24: the limits of reserve status", {
  expect_equal(reserve_limits(1)$hexes, 1)
  expect_equal(reserve_limits(2)$hexes, 0)
  expect_equal(reserve_limits(1, released = TRUE)$cpa_share, 1)
  expect_equal(reserve_limits(2, released = TRUE)$cpa_share, 0.5)
  expect_equal(reserve_limits(2, released = TRUE)$assaults, 1)
  expect_equal(reserve_limits(2, released = TRUE)$extra_dp, 1)
  expect_equal(reserve_limits(1, released = TRUE)$extra_dp, 0)
})

test_that("19.41: an assigned unit is attached in the hex of its parent for 1 point each", {
  game <- brigade() |>
    attach_unit("1 Bn", "Bde HQ")
  expect_equal(game$units$attached_to[2], game$units$unit_id[1])
  expect_equal(game$units$cp_spent, c(1, 1, 0))
  expect_equal(tail(game$log$case, 1), "19.41")
  apart <- edit_unit(brigade(), "2 Bn", hex = "C2103")
  err <- expect_error(attach_unit(apart, "2 Bn", "Bde HQ"), class = "rule_violation")
  expect_equal(err$case, "19.41")
})

test_that("19.13: a unit is attached to one parent at a time", {
  game <- brigade() |>
    add_custom_unit("Other HQ", "Commonwealth", "C2102", category = "headquarters", stacking = 2) |>
    attach_unit("1 Bn", "Bde HQ")
  err <- expect_error(attach_unit(game, "1 Bn", "Other HQ"), class = "rule_violation")
  expect_equal(err$case, "19.13")
})

test_that("19.0: a division headquarters is never attached or assigned", {
  game <- brigade() |>
    add_custom_unit("Div HQ", "Commonwealth", "C2102", category = "headquarters", stacking = 5)
  err <- expect_error(attach_unit(game, "Div HQ", "Bde HQ"), class = "rule_violation")
  expect_equal(err$case, "19.0")
  expect_error(assign_unit(game, "Div HQ", "Bde HQ"), class = "rule_violation")
})

test_that("19.42: a unit that is not assigned is attached in the reorganization segment for 2 points each, within chart 19.5", {
  game <- brigade() |>
    add_custom_unit("3 Bn", "Commonwealth", "C2102", foot()) |>
    add_custom_unit("4 Bn", "Commonwealth", "C2102", foot())
  one <- attach_unit(game, "3 Bn", "Bde HQ")
  expect_equal(one$units$cp_spent[c(1, 4)], c(2, 2))
  expect_equal(tail(one$log$case, 1), "19.42")
  expect_equal(attachment_room("allied", "other brigade"), 1)
  err <- expect_error(attach_unit(one, "4 Bn", "Bde HQ"), class = "rule_violation")
  expect_equal(err$case, "19.42")
  expect_error(attach_unit(at_step(game, "movement"), "3 Bn", "Bde HQ"), class = "rule_violation")
  expect_no_error(attach_unit(at_step(game, "reorganization"), "3 Bn", "Bde HQ"))
})

test_that("19.45: a unit may stand in for an assigned unit that is gone", {
  game <- brigade() |>
    add_custom_unit("3 Bn", "Commonwealth", "C2102", foot()) |>
    add_custom_unit("4 Bn", "Commonwealth", "C2102", foot()) |>
    edit_unit("2 Bn", active = FALSE) |>
    attach_unit("3 Bn", "Bde HQ")
  expect_no_error(attach_unit(game, "4 Bn", "Bde HQ"))
})

test_that("19.5: the attachment chart", {
  rows <- charts[["19.5"]]$rows
  expect_equal(rows[[3]][[3]], "2 units")
  expect_equal(attachment_room("allied", "infantry division"), 2)
  expect_equal(attachment_room("allied", "armor division", turn = 10), 2)
  expect_equal(attachment_room("allied", "armor division", turn = 70), 3)
  expect_equal(attachment_room("german", "armor division"), 4)
  expect_equal(attachment_room("german", "infantry division"), 3)
  expect_equal(attachment_room("italian", "any battalion"), 0)
  expect_equal(attachment_room("german", "any battalion"), 1)
  expect_false(attachment_kind_ok("tank", side = "allied", formation = "infantry division"))
  expect_true(attachment_kind_ok("infantry", side = "allied", formation = "infantry division"))
  expect_false(attachment_kind_ok("infantry", held = "infantry", side = "allied", formation = "infantry division"))
  expect_true(attachment_kind_ok("artillery", held = "artillery", side = "allied", formation = "infantry division"))
})

test_that("19.43, 19.44: detaching costs 1 point each, and in a movement segment one of the two stops if the unit is not assigned", {
  game <- brigade() |>
    attach_unit("1 Bn", "Bde HQ")
  apart <- detach_unit(game, "1 Bn")
  expect_true(is.na(apart$units$attached_to[2]))
  expect_equal(apart$units$cp_spent[1:2], c(2, 2))
  expect_false(any(detach_unit(at_step(game, "movement"), "1 Bn", halts = "parent")$units$halted))
  moving <- edit_unit(game, "1 Bn", assigned_to = NA) |> at_step("movement") |> detach_unit("1 Bn", halts = "parent")
  expect_equal(moving$units$halted, c(TRUE, FALSE, FALSE))
  expect_equal(tail(moving$log$case, 1), "19.44")
  err <- expect_error(move_unit(moving, "Bde HQ", "C2103"), class = "rule_violation")
  expect_equal(err$case, "19.44")
  err <- expect_error(detach_unit(game, "2 Bn"), class = "rule_violation")
  expect_equal(err$case, "19.43")
})

test_that("19.44: a unit that is attached but not assigned is detached only in the reorganization or movement segment", {
  game <- brigade() |>
    add_custom_unit("3 Bn", "Commonwealth", "C2102", foot()) |>
    attach_unit("3 Bn", "Bde HQ")
  expect_error(detach_unit(at_step(game, "barrage"), "3 Bn"), class = "rule_violation")
  expect_no_error(detach_unit(at_step(game, "reorganization"), "3 Bn"))
})

test_that("19.47: two units detached from a division end up attached to each other for the detachment points only", {
  game <- base_game() |>
    add_custom_unit("Ariete", "Italian", "C2102", category = "headquarters", stacking = 5) |>
    add_custom_unit("132nd", "Italian", "C2102", category = "headquarters", stacking = 2) |>
    add_custom_unit("Nizza", "Italian", "C2102", strength_of("ww", 5, "Italian"), category = "recce")
  ids <- game$units$unit_id
  game <- edit_unit(game, ids[2:3], attached_to = ids[1], assigned_to = ids[1])
  out <- detach_together(game, c("132nd", "Nizza"))
  expect_equal(out$units$attached_to, c(NA, NA, ids[2]))
  expect_equal(out$units$cp_spent, c(2, 1, 1))
  expect_equal(tail(out$log$case, 1), "19.47")
  err <- expect_error(detach_together(out, c("132nd", "Nizza")), class = "rule_violation")
  expect_equal(err$case, "19.47")
})

test_that("19.21, 19.28: an independent unit attached to a parent with room is assigned in the reorganization segment", {
  game <- brigade() |>
    add_custom_unit("3 Bn", "Commonwealth", "C2102", foot()) |>
    attach_unit("3 Bn", "Bde HQ")
  done <- assign_unit(game, "3 Bn", "Bde HQ", limit = 3)
  expect_equal(done$units$assigned_to[4], done$units$unit_id[1])
  expect_equal(tail(done$log$case, 1), "19.21")
  err <- expect_error(assign_unit(game, "3 Bn", "Bde HQ"), class = "rule_violation")
  expect_equal(err$case, "19.21")
  loose <- edit_unit(game, "3 Bn", attached_to = NA_integer_)
  expect_error(assign_unit(loose, "3 Bn", "Bde HQ", limit = 3), class = "rule_violation")
  expect_error(assign_unit(at_step(game, "movement"), "3 Bn", "Bde HQ", limit = 3), class = "rule_violation")
})

test_that("19.23, 19.66: an eliminated unit frees its place", {
  game <- brigade() |>
    add_custom_unit("3 Bn", "Commonwealth", "C2102", foot()) |>
    edit_unit("2 Bn", active = FALSE) |>
    attach_unit("3 Bn", "Bde HQ")
  done <- assign_unit(game, "3 Bn", "Bde HQ")
  expect_equal(sum(done$units$assigned_to %in% done$units$unit_id[1] & done$units$active), 2)
})

test_that("19.26, 19.28: only Commonwealth battalions pass from one brigade to another", {
  game <- brigade() |>
    add_custom_unit("Other HQ", "Commonwealth", "C2102", category = "headquarters", stacking = 2) |>
    add_custom_unit("7 RTR", "Commonwealth", "C2102", strength_of("Matilda Mk.II", 4))
  ids <- game$units$unit_id
  game <- game |>
    edit_unit("7 RTR", assigned_to = ids[4], attached_to = ids[1])
  swapped <- assign_unit(game, "7 RTR", "Bde HQ", swap = "2 Bn")
  expect_equal(swapped$units$assigned_to[c(3, 5)], ids[c(4, 1)])
  expect_equal(tail(swapped$log$case, 1), "19.26")
  axis <- base_game() |>
    add_custom_unit("Rgt A", "German", "C2102", category = "headquarters", stacking = 2) |>
    add_custom_unit("Rgt B", "German", "C2102", category = "headquarters", stacking = 2) |>
    add_custom_unit("I Bn", "German", "C2102", tanks())
  ids <- axis$units$unit_id
  axis <- edit_unit(axis, "I Bn", assigned_to = ids[2], attached_to = ids[1])
  err <- expect_error(assign_unit(axis, "I Bn", "Rgt A", limit = 3), class = "rule_violation")
  expect_equal(err$case, "19.28")
  gone <- edit_unit(axis, "Rgt B", active = FALSE)
  expect_no_error(assign_unit(gone, "I Bn", "Rgt A", limit = 3))
})

test_that("19.2: three armored battalions fit an Italian armored regiment", {
  chart <- charts[["19.32"]]$formations
  expect_true(length(chart) > 0)
  name <- chart[[1]]$formation
  slots <- formation_chart("italian", name)
  expect_true(all(slots$count >= 1))
})

test_that("19.72, 19.73: the limits of battle groups", {
  expect_true(battle_group_ok("German", tank = 1, infantry = 2, other = 1, companies = 2))
  expect_false(battle_group_ok("German", tank = 2, infantry = 2))
  expect_false(battle_group_ok("German", tank = 1, infantry = 2, other = 2))
  expect_false(battle_group_ok("German", tank = 1, infantry = 2, other = 1, companies = 3))
  expect_true(battle_group_ok("Italian", tank = 1, infantry = 2, companies = 1))
  expect_false(battle_group_ok("Italian", tank = 1, infantry = 2, other = 1))
  expect_false(battle_group_ok("Italian", tank = 1, infantry = 1, in_play = 2))
})

test_that("19.71: the Axis forms a battle group from units in one hex in the reorganization segment", {
  game <- base_game() |>
    add_custom_unit("I Pz", "German", "C2102", tanks()) |>
    add_custom_unit("I Inf", "German", "C2102", strength_of("s", 6, "Italian"), category = "infantry") |>
    add_custom_unit("II Pz", "German", "C2102", tanks()) |>
    add_custom_unit("Far", "German", "C2105", tanks())
  made <- form_battle_group(game, c("I Pz", "I Inf"), "KG Test")
  head <- made$units[made$units$name == "KG Test", ]
  expect_true(head$headquarters)
  expect_equal(made$units$attached_to[1:2], rep(head$unit_id, 2))
  expect_equal(tail(made$log$case, 1), "19.71")
  err <- expect_error(form_battle_group(game, c("I Pz", "II Pz", "I Inf")), class = "rule_violation")
  expect_equal(err$case, "19.72")
  expect_error(form_battle_group(game, c("I Pz", "Far")), class = "rule_violation")
  expect_error(form_battle_group(at_step(game, "movement", "axis"), c("I Pz", "I Inf")), class = "rule_violation")
})

test_that("19.73: at most two Italian battle groups exist", {
  game <- base_game()
  for (i in 1:6) game <- add_custom_unit(game, paste("Bn", i), "Italian", "C2001", strength_of("s", 6, "Italian"))
  game <- game |>
    form_battle_group(c("Bn 1", "Bn 2"), "Group A") |>
    form_battle_group(c("Bn 3", "Bn 4"), "Group B")
  err <- expect_error(form_battle_group(game, c("Bn 5", "Bn 6"), "Group C"), class = "rule_violation")
  expect_equal(err$case, "19.73")
})

test_that("19.8, 19.81, 19.82, 19.83, 19.86: anti-tank batteries and headquarters", {
  expect_true(anti_tank_battery_ok(3))
  expect_true(anti_tank_battery_ok(6))
  expect_false(anti_tank_battery_ok(2))
  expect_false(anti_tank_battery_ok(7))
  expect_true(anti_tank_battery_ok(3, headquarters = TRUE))
  expect_false(anti_tank_battery_ok(2, headquarters = TRUE))
  expect_true(anti_tank_battery_ok(2, headquarters = TRUE, held = 3))
  expect_false(anti_tank_battery_ok(4, headquarters = TRUE, held = 3))
  expect_false(anti_tank_battery_ok(3, headquarters = TRUE, axis_strength = 0.6))
  expect_false(anti_tank_battery_ok(2, headquarters = TRUE, held = 3, same_gun = FALSE))
  expect_false(anti_tank_battery_ok(3, captured = TRUE))
})

test_that("19.84, 19.85, 19.87: a headquarters with anti-tank points", {
  hq <- augmented_headquarters(gun_cpa = 15)
  expect_equal(hq$cpa, 15)
  expect_equal(hq$stacking, 0)
  expect_equal(hq$training, 1)
})

test_that("19.91, 19.92, 19.94, 19.96: anti-tank points in Commonwealth infantry battalions", {
  expect_equal(infantry_anti_tank_limit(motorized = TRUE, turn = 75), 2)
  expect_equal(infantry_anti_tank_limit(motorized = FALSE, turn = 75), 1)
  expect_equal(infantry_anti_tank_limit(motorized = TRUE, turn = 74), 0)
  expect_true(infantry_anti_tank_ok(points = 1, turn = 75))
  expect_false(infantry_anti_tank_ok(points = 1, turn = 74))
  expect_false(infantry_anti_tank_ok(points = 2, turn = 80))
  expect_true(infantry_anti_tank_ok(points = 2, motorized = TRUE, turn = 80))
  expect_false(infantry_anti_tank_ok(points = 1, cpa = 15, turn = 80))
  expect_false(infantry_anti_tank_ok(points = 1, attack = 3, turn = 80))
  expect_false(infantry_anti_tank_ok(points = 1, turn = 80, regiments_full = FALSE))
})

test_that("19.97: the guns move at the pace of the battalion", {
  expect_equal(infantry_anti_tank_cpa(), 10)
  expect_equal(infantry_anti_tank_cpa(truck_cpa = 25), 25)
})

test_that("19.63: a headquarters is revived with two infantry points while half of its units exist", {
  expect_true(revive_headquarters(surviving = 2, assigned = 4, infantry_points = 2))
  expect_false(revive_headquarters(surviving = 1, assigned = 4, infantry_points = 2))
  expect_false(revive_headquarters(surviving = 2, assigned = 4, infantry_points = 1))
})

test_that("8.97: trucks pass between a convoy and a unit in the organization phase", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2102", foot()) |>
    add_custom_unit("Convoy", "Commonwealth", "C2102", trucks = c(0, 10, 0))
  with <- split_trucks(game, "Foot", "Convoy", c(0, 6, 0))
  expect_equal(with$units$medium, c(6, 4))
  expect_equal(unit_cpa(with, "Foot"), 20)
  expect_equal(tail(with$log$case, 1), "8.97")
  expect_error(split_trucks(at_step(game, "movement"), "Foot", "Convoy", c(0, 6, 0)), class = "rule_violation")
  expect_no_error(split_trucks(at_step(game, "reorganization"), "Foot", "Convoy", c(0, 6, 0)))
  err <- expect_error(split_trucks(game, "Foot", "Convoy", c(0, 11, 0)), class = "rule_violation")
  expect_equal(err$case, "8.95")
})

test_that("8.97: a unit at cohesion -5 does not give up trucks", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2102", foot(), trucks = c(0, 6, 0)) |>
    add_custom_unit("Convoy", "Commonwealth", "C2102", trucks = c(0, 10, 0)) |>
    edit_unit("Foot", cohesion = -5)
  err <- expect_error(split_trucks(game, "Foot", "Convoy", c(0, -6, 0)), class = "rule_violation")
  expect_equal(err$case, "8.97")
  expect_no_error(split_trucks(edit_unit(game, "Foot", cohesion = -4), "Foot", "Convoy", c(0, -6, 0)))
})

test_that("8.97: a parent shares its trucks with a unit it detaches during movement", {
  game <- brigade() |>
    edit_unit("Bde HQ", medium = 12) |>
    attach_unit("1 Bn", "Bde HQ") |>
    at_step("movement")
  err <- expect_error(split_trucks(game, "1 Bn", "Bde HQ", c(0, 6, 0)), class = "rule_violation")
  apart <- detach_unit(game, "1 Bn")
  shared <- split_trucks(apart, "1 Bn", "Bde HQ", c(0, 6, 0))
  expect_equal(shared$units$medium[1:2], c(6, 6))
})

test_that("8.96: trucks are attached to units and not to other convoys", {
  game <- base_game() |>
    add_custom_unit("One", "Commonwealth", "C2102", trucks = c(0, 10, 0)) |>
    add_custom_unit("Two", "Commonwealth", "C2102", trucks = c(0, 10, 0))
  err <- expect_error(split_trucks(game, "One", "Two", c(0, 5, 0)), class = "rule_violation")
  expect_equal(err$case, "8.96")
})

test_that("18.23, 18.24: a released unit makes one offensive close assault in the stage", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2301", strength_of("Matilda Mk.II", 4)) |>
    edit_unit("Tanks", reserve = 1)
  expect_false(reserve_assault_ok(game, "Tanks"))
  free <- release_reserve(game, "Tanks")
  expect_true(reserve_assault_ok(free, "Tanks"))
  expect_false(reserve_assault_ok(edit_unit(free, "Tanks", assaults = 1), "Tanks"))
  plain <- edit_unit(game, "Tanks", reserve = 0, assaults = 2)
  expect_true(reserve_assault_ok(plain, "Tanks"))
})
