camp_game <- function(points = 6) {
  game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Foot", "Italian", "C2004", strength_of("s", points, "Italian")) |>
    add_custom_unit("Rifles", "Commonwealth", "C2004", strength_of("m", 6, "Commonwealth")) |>
    surrender_units("Foot", "commonwealth")
}

test_that("28.0, 28.11: infantry points become prisoner points, tanks and guns do not", {
  expect_equal(prisoner_points(c("infantry", "tank", "artillery"), c(6, 4, 3)), 6)
  expect_equal(camp_game()$prisoners$points, 6)
})

test_that("3.36: a captured headquarters without combat values is one prisoner point", {
  staff <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Staff", "Italian", "C2004", NULL, category = "headquarters") |>
    surrender_units("Staff", "commonwealth")
  expect_equal(staff$prisoners$points, 1)
})

test_that("28.12: fresh prisoners move three hexes, clear of the enemy", {
  game <- camp_game() |> add_custom_unit("Panzer", "German", "C2008", strength_of("Pz III H", 12), stacking = 2)
  moved <- move_prisoners_free(game, "C2004", "C2001")
  expect_equal(moved$prisoners$hex, "C2001")
  expect_true("28.12" %in% moved$log$case)
  expect_error(move_prisoners_free(moved, "C2001", "C2002"), class = "rule_violation")
  expect_error(move_prisoners_free(game, "C2004", "C2104") |> move_prisoners_free("C2104", "C2105"), class = "rule_violation")
  expect_error(move_prisoners_free(game, "C2004", "C2000"), class = "rule_violation")
  expect_error(move_prisoners_free(game, "C2004", "C2007"), class = "rule_violation")
  expect_error(move_prisoners_free(game, "C2004", "C2008"), class = "rule_violation")
  expect_error(move_prisoners_free(game, "C2006", "C2005"), class = "rule_violation")
})

test_that("28.22: guards are formed from infantry and go back when unused", {
  limits <- prisoner_limits()
  expect_equal(c(limits$guard_attack, limits$guard_defence, limits$guard_cpa, limits$cpa), c(0, 1, 10, 8))
  game <- camp_game() |> form_guards("Rifles", 2)
  expect_equal(sum(strength_in(game, find_unit(game, "Rifles"))$toe), 4)
  guard <- strength_in(game, find_unit(game, "Guards 1"))
  expect_equal(c(guard$toe, guard$close_assault_attack, guard$close_assault_defense, guard$cpa), c(2, 0, 1, 10))
  expect_true("28.22" %in% game$log$case)
  expect_error(form_guards(game, "Rifles", 9), class = "rule_violation")
  tanks <- game |> add_custom_unit("Tanks", "Commonwealth", "C2004", strength_of("Matilda Mk.II", 4))
  expect_error(form_guards(tanks, "Tanks"), class = "rule_violation")
  expect_error(return_guards(game, "Guards 1"), class = "rule_violation")
  idle <- game
  idle$prisoners <- idle$prisoners[0, ]
  back <- return_guards(idle, "Guards 1")
  expect_equal(sum(strength_in(back, find_unit(back, "Rifles"))$toe), 6)
  expect_false(unit_of(back, "Guards 1")$active)
})

test_that("28.13, 28.17: prisoners march eight points with a guard for each five", {
  expect_equal(prisoner_care(12, guards = 2, moving = TRUE)$escaped, 2)
  expect_equal(prisoner_care(12, guards = 2, moving = TRUE)$guards_needed, 3)
  expect_equal(prisoner_care(12, guards = 1)$escaped, 0)
  expect_equal(prisoner_care(12, guards = 0)$escaped, 12)
  game <- camp_game() |> form_guards("Rifles", 2)
  marched <- march_prisoners(game, "C2004", "C2003")
  expect_equal(marched$prisoners$hex, "C2003")
  expect_equal(marched$prisoners$points, 6)
  expect_equal(unit_of(marched, "Guards 1")$hex, "C2003")
  expect_true("28.13" %in% marched$log$case)
  expect_error(march_prisoners(marched, "C2003", "C2002"), class = "rule_violation")
  expect_error(march_prisoners(game, "C2004", "C2210"), class = "rule_violation")
  expect_error(march_prisoners(game, "C2008", "C2009"), class = "rule_violation")
})

test_that("28.23, 28.24: prisoners beyond the guards escape and come back as replacement points", {
  game <- camp_game(12) |> form_guards("Rifles", 1) |>
    add_custom_unit("Bersaglieri", "Italian", "C2007", strength_of("s", 6, "Italian"))
  marched <- march_prisoners(game, "C2004", "C2003")
  expect_equal(marched$prisoners$points, 5)
  expect_equal(marched$pool$points, 7)
  expect_equal(marched$pool$arrives_turn, marched$clock$turn + 4)
  expect_true(all(c("28.23", "28.24") %in% marched$log$case))
  alone <- camp_game(12) |> form_guards("Rifles", 1) |> march_prisoners("C2004", "C2003")
  expect_equal(alone$prisoners$points[alone$prisoners$side == "escaped from commonwealth"], 7)
  expect_equal(escapee_fate(8), "returns as replacement points in a month")
  expect_equal(escapee_fate(9), "walks towards friendly units")
})

test_that("28.14: no more than 40 prisoner points in a hex", {
  game <- camp_game() |> form_guards("Rifles", 2)
  game$prisoners <- dplyr::bind_rows(game$prisoners, tibble::tibble(hex = "C2003", side = "commonwealth", points = 36, guards = 1))
  expect_error(march_prisoners(game, "C2004", "C2003"), class = "rule_violation")
  expect_equal(prisoner_care(45, 1)$over_limit, 5)
  expect_equal(prisoner_limits()$camp_over, 5)
})

test_that("28.15: one stores point for each five prisoner points in a stage", {
  expect_equal(prisoner_care(10)$stores, 2)
  expect_equal(prisoner_care(5)$stores, 1)
})

test_that("28.16: prisoners that reach their departure point leave the game", {
  map <- campaign_map(tibble::tibble(hex = c("E1729", "E1730"), terrain = "clear"))
  game <- game_new(map, strict = FALSE)
  game$prisoners <- tibble::tibble(hex = "E1729", side = "commonwealth", points = 6, guards = 2)
  gone <- march_prisoners(game, "E1729", "E1730", guards = 2)
  expect_equal(nrow(gone$prisoners), 0)
  expect_true("28.16" %in% gone$log$case)
  expect_error(march_prisoners(gone, "E1729", "E1730", guards = 2), class = "rule_violation")
})

test_that("28.18: trucks carry prisoners", {
  game <- camp_game() |> form_guards("Rifles", 2) |>
    add_custom_unit("Lorries", "Commonwealth", "C2004", category = "truck", trucks = c(0, 8, 0))
  driven <- march_prisoners(game, "C2004", "C2001", convoy = "Lorries")
  expect_equal(driven$prisoners$hex, "C2001")
  expect_equal(unit_of(driven, "Lorries")$hex, "C2001")
  small <- camp_game() |> form_guards("Rifles", 2) |>
    add_custom_unit("Lorries", "Commonwealth", "C2004", category = "truck", trucks = c(0, 7, 0))
  expect_error(march_prisoners(small, "C2004", "C2001", convoy = "Lorries"), class = "rule_violation")
})

test_that("28.13, 28.23: prisoners whose guards left escape", {
  game <- camp_game() |> form_guards("Rifles", 1)
  held <- release_unguarded(game)
  expect_equal(held$prisoners$points, 6)
  left <- game |> edit_unit("Guards 1", hex = "C2009") |> release_unguarded()
  expect_equal(left$prisoners$side, "escaped from commonwealth")
  expect_true("28.23" %in% left$log$case)
})

test_that("28.24, 28.25: escapees walk, thirst and are retaken", {
  expect_equal(escapee_losses(11), 2)
  expect_equal(escapee_losses(10), 1)
  expect_true(escapees_recaptured(TRUE, TRUE))
  expect_false(escapees_recaptured(TRUE, FALSE))
  game <- camp_game(12) |> edit_unit("Rifles", hex = "C2009") |> release_unguarded()
  walked <- move_escapees(game, "C2004", "C2104", water = FALSE)
  expect_equal(walked$prisoners$points, 10)
  expect_equal(walked$prisoners$hex, "C2104")
  expect_true("28.24" %in% walked$log$case)
  expect_error(move_escapees(walked, "C2104", "C2105"), class = "rule_violation")
  expect_error(move_escapees(game, "C2004", "C2210"), class = "rule_violation")
  home <- move_escapees(game, "C2004", "C2001")
  expect_equal(nrow(home$prisoners), 0)
  expect_equal(home$pool$points, 12)
  expect_error(recapture_escapees(game, "C2004"), class = "rule_violation")
  caught <- game |> edit_unit("Rifles", hex = "C2004") |> recapture_escapees("C2004")
  expect_equal(caught$prisoners$side, "commonwealth")
  expect_true("28.25" %in% caught$log$case)
})
