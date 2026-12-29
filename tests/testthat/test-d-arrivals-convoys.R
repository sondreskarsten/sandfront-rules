at_step <- function(state, key, side = NULL) {
  state$options$strict <- TRUE
  steps <- sequence_of_play(state$options$logistics, state$options$air)
  state$clock$step <- which(steps$key == key & steps$stage %in% c(0, 1))[1]
  state$clock$stage <- steps$stage[state$clock$step]
  if (!is.null(side)) state$clock$player_a <- side
  state
}

test_that("32.43, 32.44, 32.45: the Axis plans two game-turns ahead, the Commonwealth four", {
  game <- game_new(example_map(), turn = 40, strict = FALSE) |>
    plan_supply_units("axis", roll = 4) |>
    plan_supply_units("commonwealth", roll = 3)
  expect_equal(sandfront:::get_mark(game, "axis", "supply units due 42"), supply_units_arriving("axis", 40, 4))
  expect_equal(sandfront:::get_mark(game, "commonwealth", "supply units due 44"), supply_units_arriving("commonwealth", 44, 3))
  expect_equal(tail(game$log$case, 2), c("32.44", "32.45"))
  expect_error(plan_supply_units(game, "axis", roll = 1), class = "rule_violation")
  expect_error(plan_supply_units(at_step(game_new(example_map(), turn = 40), "movement"), "axis", roll = 1), class = "rule_violation")
  expect_error(plan_supply_units(game_new(example_map(), logistics = TRUE, strict = FALSE), "axis", roll = 1), class = "rule_violation")
})

test_that("47.41, 47.42: depots come on top with the air game", {
  game <- game_new(example_map(), turn = 40, air = TRUE, strict = FALSE) |>
    plan_supply_units("axis", roll = 4) |>
    plan_supply_units("commonwealth", roll = 3)
  expect_equal(sandfront:::get_mark(game, "axis", "depots due 42"), supply_units_arriving("axis", 40, 4))
  expect_equal(sandfront:::get_mark(game, "commonwealth", "depots due 44"), 2)
})

test_that("32.42: Commonwealth supply units arrive in Cairo, one in three in Alexandria when more than three come", {
  game <- game_new(example_map(), turn = 44, strict = FALSE)
  game <- sandfront:::set_mark(game, "commonwealth", "supply units due 44", 6, "game")
  placed <- receive_supply_units(game, "commonwealth", "E3613", count = 2)
  expect_equal(supply_units(placed)$hex, c("E3613", "E3613"))
  expect_error(receive_supply_units(placed, "commonwealth", "E3613", count = 1), class = "rule_violation")
  rest <- receive_supply_units(placed, "commonwealth", "E1730")
  expect_equal(sum(supply_units(rest)$hex == "E1730"), 4)
  expect_equal(tail(rest$log$case, 1), "32.42")
  expect_error(receive_supply_units(rest, "commonwealth", "E1829", count = 1), class = "rule_violation")
  expect_error(receive_supply_units(game, "commonwealth", "C2002", count = 1), class = "rule_violation")
  expect_error(receive_supply_units(game, "axis", "Tripoli"), class = "rule_violation")
  few <- sandfront:::set_mark(game, "commonwealth", "supply units due 44", 3, "game")
  expect_error(receive_supply_units(few, "commonwealth", "E3613", count = 1), class = "rule_violation")
})

test_that("32.61, 32.62: a lane takes three supply units and 20 motorization points, without a tonnage limit", {
  game <- game_new(example_map(), turn = 41, strict = FALSE)
  game <- sandfront:::set_mark(game, "axis", "supply units due 42", 4, "game")
  booked <- plan_abstract_convoy(game, 2, supply_units = 3, motorization = 20, replacements = 6)
  expect_equal(nrow(booked$convoys), 1)
  expect_equal(booked$convoys$tons, 0)
  expect_equal(tail(booked$log$case, 1), "32.61")
  expect_error(plan_abstract_convoy(booked, 2, supply_units = 1), class = "rule_violation")
  expect_error(plan_abstract_convoy(game, 2, motorization = 21), class = "rule_violation")
  expect_error(plan_abstract_convoy(booked, 3, supply_units = 2), class = "rule_violation")
  expect_equal(nrow(plan_abstract_convoy(booked, 3, supply_units = 1)$convoys), 2)
  expect_error(plan_abstract_convoy(game, 2, depots = 1), class = "rule_violation")
  expect_error(plan_abstract_convoy(game_new(example_map(), turn = 10, strict = FALSE), 4, motorization = 1), class = "rule_violation")
})

test_that("47.62: with the air game a lane takes three depots and 25 motorization points as well", {
  game <- game_new(example_map(), turn = 41, air = TRUE, strict = FALSE)
  game <- sandfront:::set_mark(game, "axis", "supply units due 42", 3, "game")
  game <- sandfront:::set_mark(game, "axis", "depots due 42", 3, "game")
  booked <- plan_abstract_convoy(game, 2, supply_units = 3, depots = 3, motorization = 25)
  expect_equal(tail(booked$log$case, 1), "47.61")
  expect_error(plan_abstract_convoy(game, 2, motorization = 26), class = "rule_violation")
})

test_that("32.63, 32.64, 32.65: the Commonwealth attacks a lane and the convoy lands what is left", {
  game <- game_new(example_map(), turn = 41, strict = FALSE)
  game <- sandfront:::set_mark(game, "axis", "supply units due 42", 3, "game")
  game <- plan_abstract_convoy(game, 2, supply_units = 3, motorization = 20, replacements = 4)
  game$clock$turn <- 42
  bombs <- abstract_convoy_bombs(2, "C2105")
  dice <- 66
  expected <- bombard("axis convoy", bombs, roll = dice)
  hit <- attack_abstract_convoy(game, 2, "C2105", dice = dice)
  expect_equal(hit$convoys$lost_percent, expected)
  expect_equal(tail(hit$log$case, 1), "32.64")
  expect_error(attack_abstract_convoy(hit, 2, "C2105", dice = 11), class = "rule_violation")
  expect_error(attack_abstract_convoy(game, 3, "C2105", dice = 11), class = "rule_violation")
  hit$convoys$lost_percent <- 20
  landed <- sandfront:::land_convoys(hit)
  expect_equal(nrow(supply_units(landed, "axis")), 2)
  expect_equal(supply_units(landed)$hex, c("Tripoli", "Tripoli"))
  expect_equal(tail(landed$units$medium, 1), 16)
  expect_true("32.65" %in% landed$log$case)
  expect_true(all(landed$convoys$arrived))
  expect_equal(sandfront:::get_mark(landed, "convoy 42 2", "replacements lost"), 1)
})

test_that("47.64: with the air game the abstract attack is not used", {
  game <- game_new(example_map(), turn = 41, air = TRUE, strict = FALSE) |> plan_abstract_convoy(2, motorization = 5)
  game$clock$turn <- 42
  expect_error(attack_abstract_convoy(game, 2, "C2105", dice = 11), class = "rule_violation")
})

test_that("32.72, 32.73, 32.74, 32.75: raids on the fleet in Alexandria", {
  game <- game_new(example_map(), strict = FALSE) |> add_ship("Warspite", "BB", gun = 6, aa = 12, hex = "Alexandria")
  expected <- attack_fleet(roll = 6, dice = 11)
  raided <- raid_alexandria(game, roll = 6, dice = 11, plan_roll = 2)
  expect_equal(sandfront:::get_mark(raided, "axis", "fleet attacks left"), 1)
  expect_true("32.74" %in% raided$log$case)
  if (expected < 6) expect_equal(raided$ships$current, 6 - expected) else expect_equal(nrow(raided$ships), 0)
  expect_error(raid_alexandria(raided, roll = 1, dice = 66), class = "rule_violation")
  next_stage <- sandfront:::clear_marks(raided, "stage")
  last <- raid_alexandria(next_stage, ships = c(Warspite = 0), roll = 1, dice = 66)
  expect_error(raid_alexandria(sandfront:::clear_marks(last, "stage"), roll = 1, dice = 66), class = "rule_violation")
  storm <- game
  storm$weather <- list(kind = "sandstorm", sections = "E")
  expect_error(raid_alexandria(storm, roll = 1, dice = 66, plan_roll = 6), class = "rule_violation")
  expect_error(raid_alexandria(game, ships = c(Hood = 1), roll = 6, dice = 11, plan_roll = 6), class = "rule_violation")
})

test_that("47.7: with the air game the fleet is not raided by die roll", {
  game <- game_new(example_map(), air = TRUE, strict = FALSE)
  expect_error(raid_alexandria(game, roll = 1, dice = 66), class = "rule_violation")
})

test_that("32.81, 32.82, 32.83: anti-aircraft units and points leave a game without the air game", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Bofors", "Commonwealth", "C2002", strength_of("Light AA (Bofors 40mm)", 2)) |>
    add_custom_unit("Flak 88", "German", "C2008", strength_of("Heavy (88mm Flak)", 2)) |>
    add_custom_unit("Flak 20", "German", "C2008", strength_of("Light (20mm and 37mm Flak)", 2)) |>
    add_custom_unit("Mixed", "German", "C2008", dplyr::bind_rows(strength_of("Pz III H", 3), strength_of("Light (20mm and 37mm Flak)", 1))) |>
    add_custom_unit("Tanks", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4))
  after <- remove_anti_air(game)
  expect_equal(after$units$active, c(FALSE, TRUE, FALSE, TRUE, TRUE))
  expect_equal(after$strength$toe[after$strength$model == "Light (20mm and 37mm Flak)"], c(0, 0))
  expect_equal(sum(after$strength$toe[after$strength$model == "Heavy (88mm Flak)"]), 2)
  expect_true(all(c("32.81", "32.82") %in% after$log$case))
  expect_error(remove_anti_air(game_new(example_map(), air = TRUE, strict = FALSE)), class = "rule_violation")
})

test_that("32.57: motorization points are lost in the first convoy stage of a month, on map E for the Commonwealth", {
  turn <- date_turn(1940, 11, 1)
  game <- game_new(example_map(), turn = turn, strict = FALSE) |>
    add_custom_unit("Rear", "Commonwealth", "E2002", category = "truck", trucks = c(0, 100, 0)) |>
    add_custom_unit("Front", "Commonwealth", "C2002", category = "truck", trucks = c(0, 100, 0))
  expected <- truck_losses(turn, "commonwealth", 200)
  after <- monthly_truck_losses(game, "commonwealth")
  expect_equal(after$units$medium, c(100 - expected, 100))
  expect_equal(tail(after$log$case, 1), "32.57")
  expect_error(monthly_truck_losses(after, "commonwealth"), class = "rule_violation")
  late <- game
  late$clock$turn <- turn + 1
  expect_error(monthly_truck_losses(late, "commonwealth"), class = "rule_violation")
})

test_that("32.57: the monthly loss comes from truck units off the map, then from those on map A, and last from units that ride", {
  turn <- date_turn(1940, 11, 1)
  game <- function(away, near) {
    game_new(example_map(), turn = turn, strict = FALSE) |>
      add_custom_unit("Riders", "Italian", "A2002", strength_of("m", 5, "Italian"), trucks = c(0, 200 - away - near, 0)) |>
      add_custom_unit("Near", "Italian", "A2003", category = "truck", trucks = c(0, near, 0)) |>
      add_custom_unit("Away", "Italian", "Tripoli", category = "truck", trucks = c(0, away, 0))
  }
  loss <- truck_losses(turn, "axis", 200)
  expect_gt(loss, 3)
  expect_equal(monthly_truck_losses(game(20, 20), "axis")$units$medium, c(160, 20, 20 - loss))
  expect_equal(monthly_truck_losses(game(1, 20), "axis")$units$medium, c(179, 21 - loss, 0))
  expect_equal(monthly_truck_losses(game(1, 1), "axis")$units$medium, c(200 - loss, 0, 0))
})

test_that("47.51: with the air game there is no monthly loss of motorization points", {
  game <- game_new(example_map(), turn = date_turn(1940, 11, 1), air = TRUE, strict = FALSE)
  condition <- expect_error(monthly_truck_losses(game, "axis"), class = "rule_violation")
  expect_equal(condition$case, "47.51")
})

test_that("58.42: with the logistics game trucks are lost in proportion to type and to convoys and units", {
  turn <- date_turn(1940, 11, 1)
  percent <- charts[["58.5"]]$rows[["1940-10"]][[2]]
  game <- game_new(example_map(), turn = turn, logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Convoy", "German", "C2002", category = "truck", trucks = c(40, 10, 0)) |>
    add_custom_unit("Panzer", "German", "C2003", strength_of("Pz III H", 5), trucks = c(10, 90, 50))
  expected <- spread_truck_losses(c(40, 10, 0), c(10, 90, 50), percent)
  after <- monthly_truck_losses(game, "axis")
  expect_equal(unlist(after$units[1, c("light", "medium", "heavy")], use.names = FALSE), c(40, 10, 0) - expected$convoy)
  expect_equal(unlist(after$units[2, c("light", "medium", "heavy")], use.names = FALSE), c(10, 90, 50) - expected$attached)
  expect_equal(tail(after$log$case, 1), "58.42")
})
