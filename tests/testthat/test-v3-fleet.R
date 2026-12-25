fleet_game <- function(turn = 10) {
  game <- game_new(example_map(), turn = turn, strict = TRUE) |> add_ship("Valiant", "BB", 6, 12)
  while (current_step(game)$key != "fleet") game <- advance(game)
  game
}

next_fleet <- function(game) {
  before <- stage_index(game)
  while (stage_index(game) == before || current_step(game)$key != "fleet") game <- advance(game)
  game
}

test_that("30.16: a ship comes back after three stages at sea and sails again after six in port", {
  game <- sail(fleet_game(), "Valiant", "C2305", sea_hexes = 60) |> next_fleet() |> next_fleet()
  expect_identical(game$ships$hex, "C2305")
  game <- next_fleet(game)
  expect_identical(game$ships$hex, "Alexandria")
  for (stage in 1:6) {
    expect_error(sail(game, "Valiant", "C2305", sea_hexes = 60), class = "rule_violation")
    game <- next_fleet(game)
  }
  expect_identical(sail(game, "Valiant", "C2305", sea_hexes = 60)$ships$hex, "C2305")
})

test_that("30.37, 5.2: a ship worked on this stage does not sail, so the sixth stage is spent in port", {
  game <- hit_ship(fleet_game(), "Valiant", 1)
  for (stage in 1:5) game <- repair_ship(game, "Valiant") |> next_fleet()
  done <- repair_ship(game, "Valiant")
  expect_equal(done$ships$current, 6)
  expect_error(sail(done, "Valiant", "C2305", sea_hexes = 60), class = "rule_violation")
  expect_error(sail(done, "Valiant", "Valletta"), class = "rule_violation")
  expect_identical(sail(next_fleet(done), "Valiant", "C2305", sea_hexes = 60)$ships$hex, "C2305")
})

test_that("30.18, 30.37: the stage of the trip from Valletta is no stage of repair", {
  game <- hit_ship(fleet_game(), "Valiant", 1) |> sail("Valiant", "Valletta") |> next_fleet() |> sail("Valiant", "Alexandria")
  expect_error(repair_ship(game, "Valiant"), class = "rule_violation")
  expect_no_error(repair_ship(next_fleet(game), "Valiant"))
})

test_that("30.37: a ship back from sea is worked on in the stage it comes in", {
  game <- hit_ship(fleet_game(), "Valiant", 1) |> sail("Valiant", "C2305", sea_hexes = 60) |> next_fleet() |> sail("Valiant", "Alexandria")
  expect_no_error(repair_ship(game, "Valiant"))
})

test_that("32.74: without a spread of the Axis no damage point is lost on a ship already sunk", {
  game <- fleet_game() |> add_ship("Ajax", "CL", 3, 6)
  game$ships$current <- c(1, 3)
  hit <- raid_alexandria(game, roll = 6, dice = 66, plan_roll = 6, campaign = TRUE)
  expect_identical(nrow(hit$ships) < 2 || sum(hit$ships$current) < 3, TRUE)
})

test_that("62.37, 63.5: Crusader has the raid on Alexandria from December, El Alamein has none", {
  skip_on_cran()
  crusader <- scenario_game("Operation Crusader")
  expect_gt(sandfront:::get_mark(plan_chariot_raid(crusader), "chariot raid", "planned"), 0)
  expect_error(plan_chariot_raid(scenario_game("The Long Retreat")), class = "rule_violation")
})
