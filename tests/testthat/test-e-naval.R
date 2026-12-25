sea_game <- function(...) game_new(example_map(), strict = FALSE, ...)

last_case <- function(game) tail(game_log(game)$case, 1)

test_that("30.12: the Queen Elizabeth starts with guns of 6 and flak of 12", {
  game <- sea_game() |> add_ship("Queen Elizabeth", "BB", 6, 12)
  expect_equal(game$ships$gun, 6)
  expect_equal(game$ships$aa, 12)
  expect_equal(game$ships$current, 6)
})

test_that("30.34: Ajax at 4 keeps guns of 2 and flak of 4 after two damage points", {
  game <- sea_game() |> add_ship("Ajax", "CA", 4, 8) |> hit_ship("Ajax", 2)
  expect_equal(game$ships$current, 2)
  expect_equal(game$ships$aa, 4)
  expect_equal(last_case(game), "30.34")
  sunk <- hit_ship(game, "Ajax", 2)
  expect_equal(nrow(sunk$ships), 0)
})

test_that("30.15 and 30.17: where ships may sail", {
  game <- sea_game() |> add_ship("Valiant", "BB", 6, 12) |> add_ship("San Giorgio", "SG", 4, 4, hex = "C2305")
  out <- sail(game, "Valiant", "C2305", sea_hexes = 60)
  expect_equal(out$ships$hex[1], "C2305")
  expect_equal(last_case(out), "30.15")
  expect_error(sail(game, "Valiant", "C2305", sea_hexes = 101), class = "rule_violation")
  expect_error(sail(game, "Valiant", "C2005", sea_hexes = 60), class = "rule_violation")
  expect_error(sail(game, "San Giorgio", "C2306", sea_hexes = 1), class = "rule_violation")
})

test_that("30.23: Valiant and Ajax off a coastal hex bombard it and the next hex", {
  expect_equal(ship_bombardment(6, "BB", distance = 0), 6)
  expect_equal(ship_bombardment(6, "BB", distance = 1), 3)
  expect_equal(ship_bombardment(4, "CA", distance = 1), 2)
  expect_equal(ship_bombardment(3, "CL", distance = 1), 0)
  game <- sea_game() |>
    add_custom_unit("Foot", "Italian", "C2305", strength_of("s", 6, "Italian")) |>
    add_ship("Valiant", "BB", 6, 12) |>
    add_ship("Ajax", "CA", 4, 8) |>
    sail("Valiant", "C2305", 60) |>
    sail("Ajax", "C2305", 60) |>
    bombard_from_sea("Valiant", "Foot", roll = 33) |>
    bombard_from_sea("Ajax", "Foot", roll = 33)
  expect_equal(sum(game_log(game)$case == "30.22"), 2)
  expect_error(bombard_from_sea(game, "Valiant", "Foot", roll = 33), class = "rule_violation")
})

test_that("30.37: six stages in Alexandria give a gun rating point back", {
  game <- sea_game() |> add_ship("Ajax", "CA", 4, 8) |> hit_ship("Ajax", 2)
  expect_error(repair_ship(repair_ship(game, "Ajax"), "Ajax"), class = "rule_violation")
  for (i in 1:6) {
    game <- repair_ship(game, "Ajax")
    game$marks <- game$marks[game$marks$until != "stage", ]
  }
  expect_equal(game$ships$current, 3)
  expect_equal(game$ships$aa, 6)
  expect_equal(last_case(game), "30.37")
  whole <- sea_game() |> add_ship("Ajax", "CA", 4, 8)
  expect_error(repair_ship(whole, "Ajax"), class = "rule_violation")
})

test_that("30.37: a ship that sails loses the repair work done", {
  game <- sea_game() |> add_ship("Ajax", "CA", 4, 8) |> hit_ship("Ajax", 1) |> repair_ship("Ajax")
  expect_equal(sandfront:::get_mark(game, "Ajax", "repair stages"), 1)
  expect_error(sail(game, "Ajax", "C2305", 60), class = "rule_violation")
  game <- sandfront:::set_mark(game, "Ajax", "repaired now", 0, "stage") |> sail("Ajax", "C2305", 60)
  expect_equal(sandfront:::get_mark(game, "Ajax", "repair stages"), 0)
})

test_that("30.35: coastal guns fire at ships in their hex", {
  game <- sea_game() |>
    add_custom_unit("Battery", "Italian", "C2305", strength_of("105/28 Gun", 6, "Italian")) |>
    add_custom_unit("Foot", "Italian", "C2305", strength_of("s", 6, "Italian")) |>
    add_ship("Ajax", "CA", 4, 8, hex = "C2305")
  fired <- fire_at_ships(game, "Battery", "Ajax", roll = 66)
  expect_match(game_log(fired)$text[game_log(fired)$case == "30.35"], "^27 points")
  expect_error(fire_at_ships(fired, "Battery", "Ajax", roll = 66), class = "rule_violation")
  expect_error(fire_at_ships(game, "Foot", "Ajax", roll = 66), class = "rule_violation")
})

test_that("30.17 and 30.39: the San Giorgio fires its gun rating at ships next to it", {
  game <- sea_game() |>
    add_ship("San Giorgio", "SG", 4, 4, hex = "C2305") |>
    add_ship("Ajax", "CA", 4, 8, hex = "C2306") |>
    add_ship("Valiant", "BB", 6, 12, hex = "C2309")
  fired <- fire_at_ships(game, "San Giorgio", "Ajax", roll = 66)
  expect_match(tail(game_log(fired)$text[game_log(fired)$case == "30.35"], 1), "^4 points")
  expect_error(fire_at_ships(fired, "San Giorgio", "Ajax", roll = 66), class = "rule_violation")
  expect_error(fire_at_ships(game, "San Giorgio", "Valiant", roll = 66), class = "rule_violation")
})

test_that("30.17: the San Giorgio shells the hexes next to it, needs no crew and is due in no port", {
  game <- sea_game() |>
    add_ship("San Giorgio", "SG", 2, 6, hex = "C2305") |>
    add_custom_unit("Near", "Commonwealth", "C2304", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Here", "Commonwealth", "C2305", strength_of("m", 6, "Commonwealth"))
  fired <- bombard_from_sea(game, "San Giorgio", "Near", roll = 66)
  expect_match(game_log(fired)$text[game_log(fired)$case == "30.17"], "^San Giorgio fires 2 points")
  expect_equal(recall_ships(fired)$ships$hex, "C2305")
  expect_error(bombard_from_sea(fired, "San Giorgio", "Near", roll = 66), class = "rule_violation")
  expect_error(bombard_from_sea(game, "San Giorgio", "Here", roll = 66), class = "rule_violation")
})

test_that("60.7 and 61.6: the San Giorgio lies in Tobruk in the scenarios that print it", {
  there <- map_lgl(c("Graziani's Offensive", "The Race for Tobruk", "Operation Crusader"), \(name) "San Giorgio" %in% scenario_ships(name)$ship)
  expect_equal(there, c(TRUE, TRUE, FALSE))
})

test_that("30.41 to 30.45: the raid on Alexandria", {
  early <- sea_game(turn = 10)
  expect_error(plan_chariot_raid(early), class = "rule_violation")
  game <- sea_game(turn = 45, stage = 1) |> add_ship("Queen Elizabeth", "BB", 6, 12) |> add_ship("Valiant", "BB", 6, 12)
  expect_error(plan_chariot_raid(game, campaign = FALSE), class = "rule_violation")
  game <- plan_chariot_raid(game)
  expect_equal(last_case(game), "30.42")
  expect_error(plan_chariot_raid(game), class = "rule_violation")
  expect_error(chariot_attack(game, roll = 1, dice = c(3, 4, 5)), class = "rule_violation")
  game$clock$turn <- 47
  game$clock$step <- which(sequence_of_play(FALSE, FALSE)$stage == 2)[1]
  game <- chariot_attack(game, roll = 1, dice = c(3, 4, 5))
  expect_true("30.44" %in% game_log(game)$case)
  expect_equal(nrow(game$ships), 0)
  expect_error(chariot_attack(game, roll = 1, dice = c(1, 1, 1)), class = "rule_violation")
})

test_that("30.38: ships add their flak wherever they are", {
  game <- game_new(example_map(), air = TRUE, strict = FALSE) |>
    add_ship("Ajax", "CA", 4, 8, hex = "C2305") |>
    add_planes("He. 111", 12, "C2009", "German", "KG 26") |>
    fly_mission("KG 26", "C2305", "bomb", aim = "fleet") |>
    fire_flak("C2305", "commonwealth", rolls = c(66, 66))
  expect_match(tail(game_log(game)$text, 1), "^8 flak points")
})

test_that("30.5: only the Commonwealth moves troops by sea, between ports it holds", {
  expect_true(sea_transfer_allowed("Alexandria", "Tobruk", stacking = 1))
  expect_false(sea_transfer_allowed("Alexandria", "Tobruk", stacking = 1, to_level = 0))
  expect_false(port_handles_troops("Tobruk", level = port_spec("Tobruk")$level * 0.5))
  expect_true(port_handles_troops("Tobruk", level = port_spec("Tobruk")$level))
  expect_lt(port_capacity("Benghazi", stacking_in = 1)$tons, port_capacity("Benghazi")$tons)
})

test_that("30.18, 30.36: ships go between Alexandria and Valletta by the stage", {
  game <- at_fleet <- game_new(example_map(), strict = FALSE)
  for (i in 1:6) game <- add_ship(game, paste("Ship", i), "CA", 4, 8, "Alexandria")
  for (i in 1:5) game <- sail(game, paste("Ship", i), "Valletta")
  expect_equal(sum(game$ships$hex == "Valletta"), 5)
  case_of <- \(x) expect_error(x, class = "rule_violation")$case
  expect_equal(case_of(sail(game, "Ship 6", "Valletta")), "30.18")
  expect_equal(case_of(sail(game, "Ship 1", "Alexandria")), "30.18")
  expect_equal(case_of(sail(game, "Ship 1", "C2305", 60)), "30.18")
  later <- clear_marks(game, "stage")
  expect_equal(sail(later, "Ship 1", "Alexandria")$ships$hex[1], "Alexandria")
  later$ships$current[1] <- 1
  expect_equal(case_of(sail(later, "Ship 1", "Alexandria")), "30.36")
  out <- add_ship(at_fleet, "Valiant", "BB", 6, 12, "Alexandria") |> sail("Valiant", "C2305", 60)
  expect_equal(case_of(sail(out, "Valiant", "Valletta")), "30.18")
})
