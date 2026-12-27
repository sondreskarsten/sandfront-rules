skip_on_cran()

line <- sprintf("C20%02d", 2:8)
foot <- function(n = 6) strength_of("m", n, "Commonwealth")
held_line <- function(sets = 3) {
  game_new(example_map(), stage = 1, logistics = TRUE, strict = FALSE) |>
    add_dump("C2002", "axis", fuel = 9000, stores = 2000) |>
    add_custom_unit("Pz", "German", "C2002", strength_of("Pz III H", 5)) |>
    add_custom_unit("Schuetzen", "German", "C2002", strength_of("m", 6, "German")) |>
    move_unit("Pz", line) |>
    buy_rolling_stock("C2002", sets = sets)
}

test_that("54.31: units do not go the way supplies went by rail that stage", {
  game <- game_new(example_map(), stage = 1, logistics = TRUE, strict = FALSE) |>
    add_dump("C2002", "commonwealth", fuel = 2000) |>
    add_dump("C2008", "commonwealth") |>
    add_custom_unit("Foot", "Commonwealth", "C2002", foot()) |>
    add_custom_unit("West", "Commonwealth", "C2008", foot()) |>
    rail_supplies("C2002", "C2008", "fuel", 100)
  expect_equal(expect_error(rail_move(game, "Foot", line[1:3]), class = "rule_violation")$case, "54.31")
  expect_equal(unit_of(rail_move(game, "West", rev(line)[1:3]), "West")$hex, "C2006")
})

test_that("8.71 errata, 54.41, 54.44: the Axis moves units over the rail hexes it holds", {
  moved <- rail_move(held_line(), "Schuetzen", line)
  expect_equal(unit_of(moved, "Schuetzen")$hex, "C2008")
  expect_equal(expect_error(rail_move(held_line(1), "Schuetzen", line), class = "rule_violation")$case, "54.44")
  expect_equal(expect_error(rail_move(held_line(), "Schuetzen", sprintf("C20%02d", 2:10)), class = "rule_violation")$case, "54.41")
})

test_that("54.45: the rolling stock is lost with the fifth connected hex", {
  game <- held_line()
  expect_equal(sandfront:::get_mark(sandfront:::keep_rolling_stock(game), "axis", "rolling stock"), 3)
  cut <- add_custom_unit(game, "Raid", "Commonwealth", "C2005", foot())
  expect_equal(sandfront:::get_mark(sandfront:::keep_rolling_stock(cut), "axis", "rolling stock"), 0)
})

test_that("24.9, 54.13: supplies laid down in a hex without a dump make no dump", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Convoy", "Commonwealth", "C2104", trucks = c(0, 20, 0)) |>
    add_dump("C2104", "commonwealth", stores = 40) |>
    load_supplies("Convoy", stores = 40) |>
    edit_unit("Convoy", hex = "C2105")
  game$supplies$hex[game$supplies$kind == "cargo"] <- "C2105"
  laid <- load_supplies(game, "Convoy", stores = 30, unload = TRUE)
  expect_equal(sandfront:::dump_place(laid, "C2105", "commonwealth"), "no dump")
  expect_equal(expect_error(load_supplies(laid, "Convoy", stores = 10), class = "rule_violation")$case, "24.9")
})

test_that("49.14, 53.24: a convoy unloads its cargo and not the fuel in its tanks", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Convoy", "Commonwealth", "C2104", trucks = c(0, 20, 0)) |>
    add_dump("C2104", "commonwealth", fuel = 500, stores = 60) |>
    fill_tanks("Convoy") |>
    load_supplies("Convoy", stores = 40) |>
    load_supplies("Convoy", stores = 30, unload = TRUE)
  expect_true(all(game$supplies$stores >= 0))
  expect_equal(sum(game$supplies$stores), 60)
})

test_that("28.16: Axis prisoners leave the game through the Sirte box", {
  game <- game_new(printed_map(), strict = FALSE)
  game$prisoners <- tibble::tibble(hex = "A2802", side = "axis", nation = "Commonwealth", points = 4, guards = 1)
  expect_equal(nrow(march_prisoners(game, "A2802", "Sirte", guards = 1)$prisoners), 0)
  game$prisoners$hex <- "A2701"
  expect_error(march_prisoners(game, "A2701", "Sirte", guards = 1), class = "rule_violation")
})

test_that("61.31, 61.38: the LRDG stands at Jalo and the 18th Australian Brigade comes in April 1941", {
  game <- scenario_game("The Race for Tobruk", printed_map())
  expect_equal(unit_of(game, "LRDG 1")$hex, "B0513")
  due <- dplyr::filter(arrival_dates("The Race for Tobruk"), name == "18th Aus Infantry Bde HQ")
  expect_equal(c(due$arrives_turn, due$arrives_stage), c(date_turn(1941, 4, 1), 1))
  expect_lt(dplyr::filter(arrival_dates(), name == "18th Aus Infantry Bde HQ")$arrives_turn, 26)
})

test_that("32.1, 60.34, 60.44: without logistics the listed supply units start on the map, each by itself", {
  game <- scenario_game("Graziani's Offensive", printed_map())
  units <- supply_units(game)
  expect_gt(nrow(units), 1)
  expect_false(anyNA(units$name))
  expect_true(all(units$ammunition <= 40))
  pools <- dplyr::filter(game$setup_pools, kind %in% c("supply unit", "depot"))
  expect_gt(sum(pools$real + pools$dummy), 0)
  pool <- pools[pools$real > 0, ][1, ]
  withr::local_seed(1)
  spot <- sandfront:::pool_site(game, pool)
  placed <- place_setup_supply_unit(game, pool$side, pool$pool, spot[1])
  expect_equal(nrow(supply_units(placed)), nrow(units) + pool$together)
})

test_that("32.23: without logistics a move takes fuel from a supply unit", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Pz", "German", "C2104", strength_of("Pz III H", 9)) |>
    add_supply_unit("C2104", "axis")
  expect_lt(sum(supply_units(move_unit(game, "Pz", "C2105"))$fuel), sum(supply_units(game)$fuel))
})

test_that("32.54: infantry that was motorized historically is carried first", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Truck", "Italian", "C2104", trucks = c(0, 20, 0)) |>
    add_custom_unit("Leg", "Italian", "C2104", strength_of("m", 6, "Italian")) |>
    add_custom_unit("Mobile", "Italian", "C2104", strength_of("m", 6, "Italian")) |>
    edit_unit("Mobile", id_code = "t")
  expect_equal(expect_error(split_trucks(game, "Leg", "Truck"), class = "rule_violation")$case, "32.54")
  expect_equal(unit_of(split_trucks(split_trucks(game, "Mobile", "Truck"), "Leg", "Truck"), "Leg")$medium, 1)
})

at_key <- function(game, key, stage) {
  game$options$strict <- TRUE
  game$clock$player_a <- "axis"
  game$clock$step <- which(sequence_of_play(logistics = TRUE)$key == key)[1]
  game$clock$stage <- stage
  game
}

test_that("54.43, F206: the Axis runs its trains in the naval convoy stage, under reading A in its truck convoy movement phase", {
  game <- add_dump(held_line(), "C2008", "axis")
  convoys <- at_key(game, "convoy resolution", 0)
  trucks <- at_key(game, "truck convoy", 1)
  expect_equal(unit_of(rail_move(convoys, "Schuetzen", line), "Schuetzen")$hex, "C2008")
  expect_equal(stock(rail_supplies(convoys, "C2002", "C2008", "stores", 300, side = "axis"), "C2008", "axis")$stores, 300)
  expect_equal(expect_error(rail_move(trucks, "Schuetzen", line), class = "rule_violation")$case, "5.2")
  expect_equal(expect_error(rail_supplies(trucks, "C2002", "C2008", "stores", 300, side = "axis"), class = "rule_violation")$case, "5.2")
  expect_error(rail_supplies(rail_supplies(convoys, "C2002", "C2008", "stores", 900, side = "axis"), "C2002", "C2008", "stores", 1, side = "axis"), class = "rule_violation")

  expect_equal(unit_of(rail_move(set_rulings(trucks, F206 = "A"), "Schuetzen", line), "Schuetzen")$hex, "C2008")
  expect_error(rail_move(set_rulings(convoys, F206 = "A"), "Schuetzen", line), class = "rule_violation")
})

test_that("8.73 errata, F206: a unit that went by rail in the naval convoy stage may reorganize in the stage that follows", {
  convoys <- at_key(held_line(), "convoy resolution", 0)
  id <- unit_of(convoys, "Schuetzen")$unit_id
  after <- rail_move(convoys, "Schuetzen", line)
  expect_equal(sandfront:::get_mark(sandfront:::clear_marks(after, "segment"), id, "by rail"), 0)
  other <- rail_move(set_rulings(at_key(held_line(), "truck convoy", 1), F206 = "A"), "Schuetzen", line)
  expect_equal(sandfront:::get_mark(sandfront:::clear_marks(other, "segment"), id, "by rail"), 1)
})

test_that("54.43, F206: the simulated Axis player runs its trains in the step the ruling names", {
  ran <- function(game, key, stage, ...) {
    at <- set_rulings(at_key(game, key, stage), ...)
    set.seed(3)
    sum(game_log(play_step(at, tries = 1)$state)$case %in% c("54.35", "54.44"))
  }
  game <- add_dump(held_line(), "C2008", "axis")
  expect_gt(ran(game, "convoy resolution", 0), 0)
  expect_equal(ran(game, "truck convoy", 1), 0)
  expect_equal(ran(game, "convoy resolution", 0, F206 = "A"), 0)
  expect_gt(ran(game, "truck convoy", 1, F206 = "A"), 0)
})
