away_since <- function(turn = 40) {
  game_new(example_map(), turn = turn, strict = FALSE) |>
    add_custom_unit("Bn", "Commonwealth", "Cairo", strength_of("m", 8, "Commonwealth"), stacking = 1) |>
    withdraw_unit("Bn", voluntary = TRUE)
}

at_turn <- function(state, turn) {
  state$clock$turn <- turn
  state
}

case_of <- function(expr) tryCatch({
  expr
  NA_character_
}, rule_violation = \(e) e$case)

test_that("20.14, 64.75: a battalion withdrawn by choice comes back for two points and stays six months", {
  home <- return_unit(at_turn(away_since(), 44), "Bn")
  expect_true(unit_of(home, "Bn")$active)
  expect_equal(unit_of(home, "Bn")$hex, "E1730")
  expect_equal(sandfront:::weeks_away(at_turn(home, 60)), 4)
  expect_equal(case_of(return_unit(home, "Bn")), "20.9")
  expect_equal(case_of(return_unit(at_turn(away_since(), 44), "Bn", "C2002")), "20.14")
  expect_equal(case_of(withdraw_unit(at_turn(home, 67), "Bn", voluntary = TRUE)), "64.75")
  again <- withdraw_unit(at_turn(home, 68), "Bn", voluntary = TRUE)
  expect_equal(sandfront:::weeks_away(at_turn(again, 80)), 16)
})

test_that("64.75: victory() takes the two points of a return from the Commonwealth", {
  skip_on_cran()
  game <- scenario_game("Full campaign") |>
    at_turn(40) |>
    add_custom_unit("Bn", "Commonwealth", "Cairo", strength_of("m", 8, "Commonwealth"), stacking = 1)
  total <- \(state) victory(state, axis_supply_line = TRUE)$points[["commonwealth"]]
  gone <- withdraw_unit(game, "Bn", voluntary = TRUE)
  start <- total(gone)
  expect_equal(total(at_turn(gone, 44)), start + 2)
  expect_equal(total(at_turn(return_unit(at_turn(gone, 44), "Bn"), 50)), start)
})

test_that("24.42: a fortification needs an infantry battalion of three points beside the engineers", {
  crew <- \(kind, foot = FALSE) tibble::tibble(kind = kind, nation = "Commonwealth", toe = 3, foot = foot)
  expect_false(construction_crew_ok("fortification", crew(rep("engineer battalion", 2))))
  expect_true(construction_crew_ok("fortification", crew(c("engineer battalion", "infantry"))))
  expect_true(construction_crew_ok("fortification", crew(rep("engineer battalion", 2), c(FALSE, TRUE))))
  expect_true(construction_crew_ok("fortification", crew(c("engineer company", "infantry"))))
})

test_that("64.71, 64.72: the dump of the line of supply must itself be supplied from Tobruk or Tripoli", {
  skip_on_cran()
  game <- scenario_game("Full campaign", printed_map())
  game$supplies <- game$supplies[0, ]
  game$units <- game$units[game$units$side == "axis" & game$units$hex == "C4321", ]
  game <- add_dump(game, "C4321", "axis", stores = 10)
  expect_true(sandfront:::fed_line(game, "C4321", 60))
  cut <- game
  for (hex in hex_neighbours("C4321")) cut <- add_custom_unit(cut, paste("Bn", hex), "Commonwealth", hex, strength_of("m", 5, "Commonwealth"), stacking = 1)
  expect_true(supply_line(cut, "C4321", "axis", 60))
  expect_false(sandfront:::fed_line(cut, "C4321", 60))
})
