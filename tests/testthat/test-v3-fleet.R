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
  game$weather <- list(kind = "normal", sections = LETTERS[1:5])
  hit <- raid_alexandria(game, roll = 6, dice = 66, plan_roll = 6, campaign = TRUE)
  expect_identical(nrow(hit$ships) < 2 || sum(hit$ships$current) < 3, TRUE)
})

test_that("62.37, 63.5: Crusader has the raid on Alexandria from December, El Alamein has none", {
  skip_on_cran()
  crusader <- scenario_game("Operation Crusader")
  expect_gt(sandfront:::get_mark(plan_chariot_raid(crusader), "chariot raid", "planned"), 0)
  expect_error(plan_chariot_raid(scenario_game("The Long Retreat")), class = "rule_violation")
})

test_that("30.18, 30.37: a crippled ship is repaired in Valletta, by stages in port and not by orders", {
  game <- sail(fleet_game(), "Valiant", "Valletta") |> hit_ship("Valiant", 4) |> next_fleet() |> repair_ship("Valiant")
  for (stage in 1:5) game <- next_fleet(game)
  game <- repair_ship(game, "Valiant")
  expect_equal(game$ships$current, 3)
  for (stage in 1:6) game <- next_fleet(game)
  game <- repair_ship(game, "Valiant")
  expect_equal(game$ships$current, 4)
  expect_identical(sail(next_fleet(game), "Valiant", "Alexandria")$ships$hex, "Alexandria")
})

test_that("32.74: the damage of a strike is spread in whole and to ships that can take it", {
  game <- fleet_game() |> add_ship("Dido", "AA", 2, 6)
  spread <- \(...) raid_alexandria(game, ships = c(...), roll = 6, dice = 66, plan_roll = 6, campaign = TRUE)
  expect_error(spread(Valiant = 6, Dido = -2), class = "rule_violation")
  expect_error(spread(Dido = 3), class = "rule_violation")
  expect_error(sail(spread(Dido = 1), "Valiant", "C2305", sea_hexes = 60), class = "rule_violation")
})

test_that("30.43: without the air game the raid on Alexandria comes at the end of the fleet phase", {
  game <- fleet_game(turn = 45)
  game$options$group <- 5
  game <- plan_chariot_raid(game)
  expect_length(sandfront:::random_orders$chariot_attack(game, "axis"), 0)
  for (stage in 1:7) game <- next_fleet(game)
  expect_length(sandfront:::random_orders$chariot_attack(game, "axis"), 1)
  expect_equal(chariot_attack(game, roll = 2, dice = c(1, 1, 1))$ships$current, 4)
})

test_that("30.32, 30.38: planes over the city hexes of Alexandria meet the fleet in its harbour", {
  game <- game_new(turn = 45, strict = FALSE, air = TRUE) |> add_ship("Valiant", "BB", 6, 12) |>
    add_planes("Ju. 88D", 12, "Crete", squadron = "Ju")
  for (hex in head(sandfront:::port_hexes("Alexandria"), 2)) {
    over <- fly_mission(game, "Ju", hex, "bomb", aim = "fleet")
    expect_lt(sum(drop_bombs(over, "Ju", "fleet", roll = 66)$ships$current), 6)
    expect_true(any(grepl("12 flak points", game_log(fire_flak(over, hex, "commonwealth"))$text)))
  }
})

test_that("62.47, 63.38: replacement points of the first game-turns are planned before play", {
  before <- function(name) {
    game <- scenario_game(name, logistics = TRUE)
    expect_true(sandfront:::setup_is_open(game))
    game
  }
  crusader <- before("Operation Crusader")
  for (due in 57:59) crusader <- plan_replacements(crusader, "German", "Infantry", 1, arrival = due)
  expect_equal(crusader$pool$arrives_turn, 57:59)
  expect_error(plan_replacements(crusader, "German", "Infantry", 1, arrival = 60), class = "rule_violation")
  expect_error(plan_replacements(crusader, "Commonwealth", "25-pounder", 1), class = "rule_violation")
  race <- before("The Race for Tobruk")
  for (due in 27:28) race <- plan_replacements(race, "Italian", "Infantry", 1, arrival = due)
  expect_equal(race$pool$arrives_turn, 27:28)
  expect_error(plan_replacements(race, "German", "Infantry", 1, arrival = 26), class = "rule_violation")
  retreat <- roll_production(before("The Long Retreat"), arrival = 105)
  expect_true(all(retreat$pool$arrives_turn == 105))
  expect_error(roll_production(retreat, arrival = 105), class = "rule_violation")
  expect_error(plan_replacements(retreat, "German", "Infantry", 1), class = "rule_violation")
})
