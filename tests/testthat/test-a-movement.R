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

test_that("8.0: a move charges the points of the path and is logged", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2101", strength_of("Matilda Mk.II", 4)) |>
    move_unit("Tanks", c("C2102", "C2103"))
  unit <- game$units
  expect_equal(unit$hex, "C2103")
  expect_equal(unit$cp_spent, 4)
  expect_equal(unit$bp, 8)
  expect_equal(tail(game$log$case, 1), "8.0")
})

test_that("8.11: units move by choice only in a movement segment", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2101", strength_of("Matilda Mk.II", 4)) |>
    at_step("barrage")
  expect_error(move_unit(game, "Tanks", "C2102"), class = "rule_violation")
  expect_no_error(move_unit(at_step(game, "movement"), "Tanks", "C2102"))
})

test_that("8.18: truck convoys move in the truck convoy movement phase and not in a movement segment", {
  game <- base_game() |>
    add_custom_unit("Convoy", "Commonwealth", "C2101", trucks = c(0, 10, 0))
  expect_error(move_unit(at_step(game, "movement"), "Convoy", "C2102"), class = "rule_violation")
  expect_equal(move_unit(at_step(game, "truck convoy"), "Convoy", "C2102")$units$hex, "C2102")
})

test_that("8.98: trucks in a convoy never spend more than their allowance", {
  game <- base_game() |>
    add_custom_unit("Convoy", "Commonwealth", "C2301", trucks = c(0, 10, 0)) |>
    edit_unit("Convoy", cp_spent = 27)
  expect_no_error(move_unit(game, "Convoy", "C2302"))
  expect_error(move_unit(game, "Convoy", c("C2302", "C2303")), class = "rule_violation")
})

test_that("8.13: no unit enters an enemy-occupied hex", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2101", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Foe", "Italian", "C2102", strength_of("s", 2, "Italian"))
  err <- expect_error(move_unit(game, "Tanks", "C2102"), class = "rule_violation")
  expect_equal(err$case, "8.13")
})

test_that("8.14, 10.23: a unit stops when it enters an enemy zone of control", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2103", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Brigade", "German", "C2306", tanks(), stacking = 2)
  expect_setequal(controlled_hexes(game, "axis"), c("C2307", "C2305", "C2205", "C2206"))
  err <- expect_error(move_unit(game, "Tanks", c("C2104", "C2204", "C2205", "C2105")), class = "rule_violation")
  expect_equal(err$case, "8.14")
  stopped <- move_unit(at_step(game, "movement"), "Tanks", c("C2104", "C2204", "C2205"))
  expect_equal(stopped$units$hex[1], "C2205")
  err <- expect_error(move_unit(edit_unit(stopped, "Tanks", near_enemy = TRUE), "Tanks", "C2105"), class = "rule_violation")
  expect_equal(err$case, "10.23")
})

test_that("9.31, 10.23: a stack over the limit of a hex does not stop there in an enemy zone of control", {
  game <- at_step(base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2204", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Brigade", "German", "C2306", tanks(), stacking = 2), "movement")
  limit <- stacking_limit(filter(game$map$hexes, hex == "C2205")$terrain)
  expect_equal(move_unit(edit_unit(game, "Tanks", stacking = limit), "Tanks", "C2205")$units$hex[1], "C2205")
  err <- expect_error(move_unit(edit_unit(game, "Tanks", stacking = limit + 1), "Tanks", "C2205"), class = "rule_violation")
  expect_equal(err$case, "9.31")
  expect_equal(move_unit(edit_unit(game, "Tanks", stacking = limit + 1), "Tanks", "C2104")$units$hex[1], "C2104")
})

test_that("10.22: entering an enemy zone of control costs nothing extra", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2204", strength_of("Matilda Mk.II", 4))
  free <- move_unit(game, "Tanks", "C2205")$units$cp_spent[1]
  zone <- game |>
    add_custom_unit("Brigade", "German", "C2306", tanks(), stacking = 2)
  expect_true("C2205" %in% controlled_hexes(zone, "axis"))
  expect_equal(move_unit(zone, "Tanks", "C2205")$units$cp_spent[1], free)
})

test_that("8.15, 8.65: a unit in contact pays 2 points to leave and may not go straight into another zone", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2205", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Brigade", "German", "C2306", tanks(), stacking = 2)
  away <- move_unit(game, "Tanks", "C2204")
  expect_equal(away$units$cp_spent[1], 2 + 2)
  err <- expect_error(move_unit(game, "Tanks", "C2206"), class = "rule_violation")
  expect_equal(err$case, "8.15")
})

test_that("8.66, 8.67: an engaged unit pays 4 points to break off and the enemy is then no longer engaged", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2302", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Foe", "Italian", "C2303", strength_of("s", 2, "Italian")) |>
    edit_unit("Tanks", engaged = TRUE) |>
    edit_unit("Foe", engaged = TRUE)
  away <- move_unit(game, "Tanks", "C2301")
  expect_equal(away$units$cp_spent[1], 2 + 4)
  expect_equal(away$units$engaged, c(FALSE, FALSE))
  expect_true("8.67" %in% away$log$case)
})

test_that("8.67: the enemy stays engaged while another unit has not broken off", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2302", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("More", "Commonwealth", "C2304", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Foe", "Italian", "C2303", strength_of("s", 2, "Italian")) |>
    edit_unit("Tanks", engaged = TRUE) |>
    edit_unit("More", engaged = TRUE) |>
    edit_unit("Foe", engaged = TRUE)
  away <- move_unit(game, "Tanks", "C2301")
  expect_equal(away$units$engaged, c(FALSE, TRUE, TRUE))
})

test_that("8.16, 8.21: a unit may spend more than its allowance and pays in cohesion", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2301", strength_of("Matilda Mk.II", 4)) |>
    edit_unit("Tanks", cp_spent = 14)
  cpa <- unit_cpa(game, "Tanks")
  moved <- move_unit(game, "Tanks", c("C2302", "C2303"))
  expect_equal(moved$units$cohesion, -(14 + 4 - cpa))
})

test_that("8.17: a unit on foot spends at most 150% of its allowance by choice", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2301", foot())
  expect_equal(unit_cpa(game, "Foot"), 10)
  far <- sprintf("C23%02d", 2:9)
  err <- expect_error(move_unit(game, "Foot", far), class = "rule_violation")
  expect_equal(err$case, "8.17")
  near <- move_unit(game, "Foot", far[1:7])
  expect_equal(near$units$cp_spent, 14)
  expect_equal(near$units$cohesion, -4)
})

test_that("8.17, 6.26: a unit at cohesion -26 does not move", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2301", foot()) |>
    edit_unit("Foot", cohesion = -26)
  expect_error(move_unit(game, "Foot", "C2302"), class = "rule_violation")
})

test_that("8.19: no Commonwealth land unit goes west of Marble Arch", {
  hexes <- tibble::tibble(hex = sprintf("A21%02d", 7:11), terrain = "clear")
  game <- game_new(campaign_map(hexes), strict = FALSE) |>
    add_custom_unit("Tanks", "Commonwealth", "A2110", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Panzer", "German", "A2110", tanks())
  expect_equal(move_unit(game, "Tanks", "A2109")$units$hex[1], "A2109")
  err <- expect_error(move_unit(game, "Tanks", c("A2109", "A2108")), class = "rule_violation")
  expect_equal(err$case, "8.19")
  expect_equal(move_unit(game, "Panzer", c("A2109", "A2108"))$units$hex[2], "A2108")
})

test_that("8.23: a unit that ended more than two hexes from the enemy does not move again in the phase", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2301", strength_of("Matilda Mk.II", 4)) |>
    at_step("movement") |>
    edit_unit("Tanks", moved_now = TRUE, near_enemy = FALSE)
  err <- expect_error(move_unit(game, "Tanks", "C2302"), class = "rule_violation")
  expect_equal(err$case, "8.23")
  expect_no_error(move_unit(edit_unit(game, "Tanks", near_enemy = TRUE), "Tanks", "C2302"))
  expect_no_error(move_unit(edit_unit(game, "Tanks", released = TRUE), "Tanks", "C2302"))
})

test_that("9.33: a motorized unit does not pass more than five stacking points on a road", {
  game <- base_game() |>
    add_custom_unit("Division", "Commonwealth", "C2003", foot(), stacking = 5) |>
    add_custom_unit("Tanks", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Foot", "Commonwealth", "C2002", foot())
  err <- expect_error(move_unit(game, "Tanks", c("C2003", "C2004")), class = "rule_violation")
  expect_equal(err$case, "9.33")
  round <- move_unit(game, "Tanks", c("C2003", "C2004"), off_road = "C2003")
  expect_equal(round$units$hex[2], "C2004")
  expect_equal(round$units$cp_spent[2], 2 + 0.5)
  expect_no_error(move_unit(game, "Foot", c("C2003", "C2004")))
})

test_that("9.33: a unit that entered a road hex off the road does not block the road", {
  game <- base_game() |>
    add_custom_unit("Division", "Commonwealth", "C2002", foot(), stacking = 5) |>
    add_custom_unit("Tanks", "Commonwealth", "C2001", strength_of("Matilda Mk.II", 4))
  blocked <- expect_error(move_unit(game, "Tanks", c("C2002", "C2003")), class = "rule_violation")
  aside <- move_unit(game, "Division", "C2003", off_road = "C2003")
  expect_equal(aside$marks$value[aside$marks$mark == "off road"], 1)
  expect_equal(move_unit(aside, "Tanks", c("C2002", "C2003", "C2004"))$units$hex[2], "C2004")
})

test_that("10.29: a truck convoy enters an enemy zone of control only where a friendly combat unit stands", {
  game <- base_game() |>
    add_custom_unit("Convoy", "Commonwealth", "C2204", trucks = c(0, 10, 0)) |>
    add_custom_unit("Brigade", "German", "C2306", tanks(), stacking = 2)
  err <- expect_error(move_unit(game, "Convoy", "C2205"), class = "rule_violation")
  expect_equal(err$case, "10.29")
  guarded <- add_custom_unit(game, "Tanks", "Commonwealth", "C2205", strength_of("Matilda Mk.II", 4))
  expect_equal(move_unit(guarded, "Convoy", "C2205")$units$hex[1], "C2205")
})

test_that("20.42: replacement points do not enter an enemy zone of control and never exceed their allowance", {
  game <- base_game() |>
    add_custom_unit("Drafts", "Commonwealth", "C2204", foot(4), category = "replacement", stacking = 0) |>
    add_custom_unit("Brigade", "German", "C2306", tanks(), stacking = 2)
  err <- expect_error(move_unit(game, "Drafts", "C2205"), class = "rule_violation")
  expect_equal(err$case, "20.42")
  tired <- edit_unit(game, "Drafts", cp_spent = 9)
  err <- expect_error(move_unit(tired, "Drafts", "C2304"), class = "rule_violation")
  expect_equal(err$case, "20.42")
  expect_no_error(move_unit(game, "Drafts", "C2304"))
})

test_that("10.29: a non-combat unit without strength alone in an enemy zone of control is captured", {
  game <- base_game() |>
    add_custom_unit("HQ", "Commonwealth", "C2205", category = "headquarters") |>
    add_custom_unit("Brigade", "German", "C2308", tanks(), stacking = 2)
  taken <- move_unit(game, "Brigade", c("C2307", "C2306"))
  expect_false(taken$units$active[1])
  expect_true("10.29" %in% taken$log$case)
  expect_equal(taken$prisoners$points, 1)
  expect_equal(taken$prisoners$nation, "Commonwealth")
  guarded <- add_custom_unit(game, "Tanks", "Commonwealth", "C2205", strength_of("Matilda Mk.II", 4))
  kept <- move_unit(guarded, "Brigade", c("C2307", "C2306"))
  expect_true(kept$units$active[1])
})

test_that("6.26: a unit at cohesion -26 surrenders when an enemy combat unit moves next to it", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2205", foot()) |>
    add_custom_unit("Panzer", "German", "C2308", tanks()) |>
    edit_unit("Foot", cohesion = -26)
  done <- move_unit(game, "Panzer", c("C2307", "C2306"))
  expect_false(done$units$active[1])
  expect_equal(sum(done$prisoners$points), 6)
  expect_true("6.26" %in% done$log$case)
  fit <- edit_unit(game, "Foot", cohesion = -25)
  expect_true(move_unit(fit, "Panzer", c("C2307", "C2306"))$units$active[1])
})

test_that("10.24: a unit may advance from one enemy zone into a hex the enemy has just left", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2303", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("West", "German", "C2302", tanks(), stacking = 2) |>
    add_custom_unit("Middle", "German", "C2304", tanks(3)) |>
    add_custom_unit("East", "German", "C2305", tanks(), stacking = 2)
  gone <- react(game, "Middle", c("C2204", "C2104"), approached_by = "Tanks")
  expect_equal(gone$units$hex[3], "C2104")
  expect_equal(gone$marks$value[gone$marks$mark == "vacated" & gone$marks$subject == "C2304"], 1)
  expect_true("C2304" %in% enemy_controlled(gone, "commonwealth"))
  after <- move_unit(gone, "Tanks", "C2304")
  expect_equal(after$units$hex[1], "C2304")
  empty <- edit_unit(game, "Middle", hex = "C2104")
  err <- expect_error(move_unit(empty, "Tanks", "C2304"), class = "rule_violation")
  expect_equal(err$case, "8.15")
})

test_that("legal_moves: hexes within reach stop at enemy zones of control", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2101", strength_of("Matilda Mk.II", 4))
  reach <- legal_moves(game, "Tanks", budget = 2)
  expect_true(all(reach$cp <= 2))
  expect_true("C2102" %in% reach$hex)
})
