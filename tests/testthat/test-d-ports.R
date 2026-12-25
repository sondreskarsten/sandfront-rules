at_step <- function(state, key, side = NULL) {
  state$options$strict <- TRUE
  steps <- sequence_of_play(state$options$logistics, state$options$air)
  state$clock$step <- which(steps$key == key & steps$stage %in% c(0, 1))[1]
  state$clock$stage <- steps$stage[state$clock$step]
  if (!is.null(side)) state$clock$player_a <- side
  state
}

port_game <- function() {
  game_new(example_map(), turn = 40, logistics = TRUE, strict = FALSE) |>
    set_port("Tobruk", level = 5, blocked = 0) |>
    add_custom_unit("RE", "Commonwealth", "C4807", strength_of("m", 3, "Commonwealth"), category = "engineer") |>
    add_custom_unit("RE 2", "Commonwealth", "C4807", strength_of("m", 3, "Commonwealth"), category = "engineer") |>
    add_custom_unit("Foot", "Commonwealth", "C4807", strength_of("m", 6, "Commonwealth")) |>
    add_dump("C4807", "commonwealth", ammunition = 200, stores = 200)
}

test_that("55.3: ports as charted", {
  tobruk <- port_spec("Tobruk")
  expect_equal(c(tobruk$level, tobruk$stacking_in, tobruk$stacking_out, tobruk$tons), c(5, 1, 3, 1700))
  expect_equal(port_spec("Benghazi")$tons, 2500)
  expect_equal(port_spec("Marsa Brega")$tons, 100)
  expect_equal(port_spec("Bardia")$stacking_in, 0.5)
})

test_that("55.11: major ports take troops, minor ports only supplies", {
  expect_equal(port_type(c("Tobruk", "Tripoli", "Derna", "Bardia")), c("major", "major", "minor", "minor"))
})

test_that("55.12: the efficiency level of Tobruk is 5, as in the printed example", {
  expect_equal(port_spec("Tobruk")$level, 5)
})

test_that("55.14: a port at level 3 of 5 works at 60%, as in the printed example", {
  expect_equal(port_capacity("Tobruk", level = 3)$tons, 0.6 * 1700)
  expect_equal(port_capacity("Tobruk", level = 3)$stacking_out, ceiling(0.6 * 3))
})

test_that("55.14: Benghazi at level 1 takes 834 tons, as in the printed example", {
  expect_equal(port_capacity("Benghazi", level = 3)$tons, 2500)
  expect_equal(port_capacity("Benghazi", level = 1)$tons, 834)
})

test_that("55.15: troops landed take a tenth of the tonnage for each stacking point", {
  expect_equal(port_capacity("Tobruk", stacking_in = 1)$tons, 1700 - 170)
})

test_that("55.17: Bizerta opens on a 12 from game-turn 35", {
  expect_true(bizerta_opens(35, roll = 12))
  expect_false(bizerta_opens(35, roll = 11))
  expect_false(bizerta_opens(34, roll = 12))
})

test_that("55.18: a port regains a level in a stage without bombs, up to what is not blocked", {
  expect_equal(port_recovery("Tobruk", level = 2, blocked = 0), 3)
  expect_equal(port_recovery("Tobruk", level = 2, blocked = 0, bombed = TRUE), 2)
  expect_equal(port_recovery("Tobruk", level = 2, blocked = 3), 2)
  expect_equal(port_recovery("Tobruk", level = 5, blocked = 0), 5)
})

test_that("55.21, 55.22, 55.23, 55.26: cost of harbour work", {
  expect_equal(unlist(harbor_work("Benghazi", "block")[c("ammunition", "stores")], use.names = FALSE), c(25, 10))
  expect_equal(unlist(harbor_work("Tobruk", "block")[c("ammunition", "stores")], use.names = FALSE), c(50, 25))
  expect_equal(unlist(harbor_work("Derna", "clear")[c("ammunition", "stores")], use.names = FALSE), c(50, 25))
  expect_equal(unlist(harbor_work("Tobruk", "clear")[c("ammunition", "stores")], use.names = FALSE), c(25, 10))
  expect_equal(harbor_work("Benghazi", "clear")$engineer_units, 2)
  expect_equal(harbor_work("Benghazi", "clear")$ammunition, 100)
  for (port in c("Bizerta", "Tripoli", "Alexandria", "Aboukir", "Rosetta")) expect_error(harbor_work(port, "block"), class = "rule_violation")
})

test_that("55.25: Tobruk starts three levels down because of the San Giorgio", {
  game <- game_new(example_map(), strict = FALSE)
  game$options$group <- 1
  game <- set_port(game, "Tobruk")
  expect_equal(game$ports$level, 2)
  expect_equal(game$ports$blocked, 3)
  expect_equal(tail(game$log$case, 1), "55.25")
  expect_equal(port_recovery("Tobruk", game$ports$level, game$ports$blocked), 2)
})

test_that("55.26, 30.17: Commonwealth engineers clear Tobruk level by level and the San Giorgio goes with the last", {
  game <- port_game() |> set_port("Tobruk", level = 3, blocked = 2) |> add_ship("San Giorgio", "SG", 2, 6, hex = "C4807")
  once <- clear_port(game, "RE", "Tobruk")
  expect_equal(once$ships$ship, "San Giorgio")
  twice <- clear_port(set_port(once, "Tobruk", level = 4, blocked = 1) |> set_mark("Tobruk", "level changed", 0, "stage"), "RE 2", "Tobruk")
  expect_equal(nrow(twice$ships), 0)
  expect_equal(tail(game_log(twice)$case, 1), "30.17")
})

test_that("55.22, 55.23, 55.24: engineers block a harbour by one level a stage with supplies in the hex", {
  game <- port_game()
  blocked <- block_port(game, "RE", "Tobruk")
  expect_equal(c(blocked$ports$level, blocked$ports$blocked), c(4, 1))
  expect_equal(stock(blocked, "C4807", "commonwealth")$ammunition, 150)
  expect_equal(stock(blocked, "C4807", "commonwealth")$stores, 175)
  expect_equal(tail(blocked$log$case, 1), "55.23")
  twice <- expect_error(block_port(blocked, "RE 2", "Tobruk"), class = "rule_violation")
  expect_equal(twice$case, "55.24")
  expect_error(block_port(game, "Foot", "Tobruk"), class = "rule_violation")
  poor <- game
  poor$supplies$ammunition <- 10
  expect_error(block_port(poor, "RE", "Tobruk"), class = "rule_violation")
  expect_error(block_port(at_step(game, "movement"), "RE", "Tobruk"), class = "rule_violation")
  expect_error(block_port(game, "RE", "Alexandria"), class = "rule_violation")
})

test_that("55.26: engineers clear a blocked harbour, and Benghazi takes two engineer units", {
  blocked <- sandfront:::clear_marks(block_port(port_game(), "RE", "Tobruk"), "stage")
  cleared <- clear_port(blocked, "RE", "Tobruk")
  expect_equal(c(cleared$ports$level, cleared$ports$blocked), c(5, 0))
  expect_equal(stock(cleared, "C4807", "commonwealth")$ammunition, 125)
  expect_equal(tail(cleared$log$case, 1), "55.26")
  expect_error(clear_port(cleared, "RE 2", "Tobruk"), class = "rule_violation")
  expect_error(clear_port(port_game(), "RE", "Tobruk"), class = "rule_violation")
  benghazi <- port_game() |> set_port("Benghazi", level = 2, blocked = 1)
  benghazi$units$hex <- "A4827"
  benghazi$supplies$hex <- "A4827"
  expect_error(clear_port(benghazi, "RE", "Benghazi"), class = "rule_violation")
  both <- clear_port(benghazi, c("RE", "RE 2"), "Benghazi")
  expect_equal(both$ports$level[both$ports$port == "Benghazi"], 3)
  expect_equal(stock(both, "A4827", "commonwealth")$ammunition, 100)
})

test_that("55.27: mines lower a port and engineers sweep them on 1 to 3", {
  mined <- mine_port(port_game(), "Tobruk", 2)
  expect_equal(c(mined$ports$level, mined$ports$blocked), c(3, 2))
  expect_equal(tail(mined$log$case, 1), "55.27")
  swept <- sweep_mines(mined, "RE", "Tobruk", rolls = c(3, 4))
  expect_equal(c(swept$ports$level, swept$ports$blocked), c(4, 1))
  expect_equal(sandfront:::get_mark(swept, "Tobruk", "mines"), 1)
  expect_equal(sandfront:::get_mark(swept, 10001, "may not move"), 1)
  expect_error(sweep_mines(swept, "RE", "Tobruk", rolls = 1), class = "rule_violation")
  expect_error(block_port(swept, "RE", "Tobruk"), class = "rule_violation")
  expect_error(sweep_mines(port_game(), "RE", "Tobruk", rolls = 1), class = "rule_violation")
  busy <- mined
  busy$units$cp_spent[1] <- 2
  expect_error(sweep_mines(busy, "RE", "Tobruk", rolls = 1), class = "rule_violation")
  expect_error(clear_port(sandfront:::clear_marks(mined, "stage"), "RE", "Tobruk"), class = "rule_violation")
})

test_that("55.17: the Axis rolls for Bizerta once a game-turn from game-turn 35", {
  game <- game_new(example_map(), turn = 40, logistics = TRUE, strict = FALSE)
  closed <- expect_error(plan_convoy(game, 1, fuel = 100), class = "rule_violation")
  expect_equal(closed$case, "55.17")
  failed <- roll_bizerta(game, roll = 11)
  expect_equal(sandfront:::get_mark(failed, "Bizerta", "open"), 0)
  expect_error(roll_bizerta(failed, roll = 12), class = "rule_violation")
  open <- roll_bizerta(game, roll = 12)
  expect_equal(tail(open$log$case, 1), "55.17")
  expect_equal(nrow(plan_convoy(open, 1, fuel = 100)$convoys), 1)
  expect_error(roll_bizerta(open, roll = 12), class = "rule_violation")
  expect_error(roll_bizerta(game_new(example_map(), turn = 34, strict = FALSE), roll = 12), class = "rule_violation")
})

test_that("56.4, 56.5, 56.21: 21,000 tons for game-turn 55 on row E and a roll of 4, as in the printed example", {
  expect_equal(turn_date(55)$year, 1941)
  expect_equal(turn_date(55)$month, 11)
  expect_equal(convoy_level(55), "E")
  expect_equal(convoy_tonnage("E", roll = 4), 21000)
})

test_that("56.22: 10,000 tons of fuel, 10,000 of ammunition and 1,000 of stores fill 21,000 tons, as in the printed example", {
  expect_equal(supply_tons(ammunition = 2500, fuel = 80000, stores = 1000), 21000)
  game <- game_new(example_map(), turn = 54, logistics = TRUE, strict = FALSE)
  booked <- game |>
    plan_convoy(2, fuel = 80000, ammunition = 1500, limit = 21000) |>
    plan_convoy(3, ammunition = 1000, limit = 21000) |>
    plan_convoy(6, stores = 1000, limit = 21000)
  expect_equal(sum(booked$convoys$tons), 21000)
  expect_equal(unique(booked$convoys$turn), 55)
  expect_equal(tail(booked$log$case, 1), "56.21")
  over <- expect_error(plan_convoy(booked, 2, stores = 1, limit = 21000), class = "rule_violation")
  expect_equal(over$case, "56.22")
})

test_that("56.24: ten infantry points take 300 tons of the tonnage, as in the printed example", {
  game <- game_new(example_map(), turn = 53, logistics = TRUE, strict = FALSE) |>
    plan_replacements("German", "Infantry", 10)
  game$clock$turn <- 54
  expect_equal(sandfront:::convoy_replacement_tons(game, 55), 300)
  expect_equal(plan_convoy(game, 2, stores = 20700, limit = 21000)$convoys$tons, 20700)
  expect_error(plan_convoy(game, 2, stores = 20701, limit = 21000), class = "rule_violation")
})

test_that("56.14, 56.27: closed lanes and the capacity of the port", {
  early <- game_new(example_map(), turn = 10, logistics = TRUE, strict = FALSE)
  closed <- expect_error(plan_convoy(early, 4, fuel = 100), class = "rule_violation")
  expect_equal(closed$case, "56.14")
  game <- game_new(example_map(), turn = 40, logistics = TRUE, strict = FALSE)
  expect_equal(plan_convoy(game, 3, stores = 7500)$convoys$tons, 7500)
  full <- expect_error(plan_convoy(game, 3, stores = 7501), class = "rule_violation")
  expect_equal(full$case, "56.27")
  expect_error(plan_convoy(at_step(game, "movement"), 3, stores = 10), class = "rule_violation")
})

test_that("56.15: no convoy for a port the Commonwealth holds, and one under way is cancelled", {
  game <- game_new(example_map(), turn = 40, logistics = TRUE, strict = FALSE) |> plan_convoy(3, stores = 1000)
  held <- add_custom_unit(game, "Tommy", "Commonwealth", "A4827", strength_of("Matilda Mk.II", 4))
  condition <- expect_error(plan_convoy(held, 4, stores = 10), class = "rule_violation")
  expect_equal(condition$case, "56.15")
  held$clock$turn <- 41
  landed <- sandfront:::land_convoys(held)
  expect_equal(stock(landed, "A4827", "axis")$stores, 0)
  expect_true(landed$convoys$arrived)
  expect_true("56.15" %in% landed$log$case)
})

test_that("56.16: 15,000 tons of shipping give 15 flak points, as in the printed example", {
  expect_equal(convoy_flak(15000), 15)
  expect_equal(convoy_flak(999), 0)
})

test_that("41.67: convoy losses are rounded up", {
  expect_equal(unname(convoy_losses(c(fuel = 805, stores = 90), percent = 20)), c(161, 18))
})

test_that("55.14, 56.28, chart 55.3: a convoy unloads what the port takes in an operations stage", {
  game <- game_new(example_map(), turn = 40, logistics = TRUE, air = TRUE, strict = FALSE) |>
    plan_convoy(3, stores = 6000)
  game$clock$turn <- 41
  first <- sandfront:::land_convoys(game)
  expect_equal(stock(first, "A4827", "axis")$stores, 2500)
  expect_false(first$convoys$arrived)
  expect_equal(first$convoys$stores, 3500)
  expect_true("56.28" %in% first$log$case)
  same_stage <- sandfront:::land_convoys(first)
  expect_equal(stock(same_stage, "A4827", "axis")$stores, 2500)
  second <- sandfront:::land_convoys(sandfront:::clear_marks(first, "stage"))
  third <- sandfront:::land_convoys(sandfront:::clear_marks(second, "stage"))
  expect_equal(stock(third, "A4827", "axis")$stores, 6000)
  expect_true(third$convoys$arrived)
})

test_that("55.14: a port at a lower level unloads less", {
  game <- game_new(example_map(), turn = 40, logistics = TRUE, air = TRUE, strict = FALSE) |>
    plan_convoy(3, stores = 2500) |>
    set_port("Benghazi", level = 1)
  game$clock$turn <- 41
  expect_equal(stock(sandfront:::land_convoys(game), "A4827", "axis")$stores, 834)
})

test_that("55.15: troops landed by the player lower the tonnage of the stage", {
  game <- game_new(example_map(), turn = 40, logistics = TRUE, air = TRUE, strict = FALSE) |> plan_convoy(3, stores = 2500)
  game$clock$turn <- 41
  game <- sandfront:::set_mark(game, "Benghazi", "stacking in", 2, "stage")
  expect_equal(stock(sandfront:::land_convoys(game), "A4827", "axis")$stores, 2000)
})

test_that("58.3: without the air game three quarters of the fuel landed go to the air force", {
  game <- game_new(example_map(), turn = 40, logistics = TRUE, strict = FALSE) |> plan_convoy(2, fuel = 8000)
  game$clock$turn <- 41
  expect_equal(stock(sandfront:::land_convoys(game), "Tripoli", "axis")$fuel, 2000)
  with_air <- game_new(example_map(), turn = 40, logistics = TRUE, air = TRUE, strict = FALSE) |> plan_convoy(2, fuel = 8000)
  with_air$clock$turn <- 41
  expect_equal(stock(sandfront:::land_convoys(with_air), "Tripoli", "axis")$fuel, 8000)
})

test_that("41.66: a bombed convoy lands what is left", {
  game <- game_new(example_map(), turn = 40, logistics = TRUE, air = TRUE, strict = FALSE) |> plan_convoy(2, stores = 1000)
  game$clock$turn <- 41
  hit <- sail_convoys(game, 2, percent = 20)
  expect_equal(stock(sandfront:::land_convoys(hit), "Tripoli", "axis")$stores, 800)
})

test_that("56.31, 56.32, 56.34, 56.35: a coastal ship carries one kind of supplies on 50 points", {
  mark <- sandfront:::get_mark
  game <- game_new(printed_map(), turn = 40, logistics = TRUE, strict = FALSE) |>
    set_port("Benghazi", 5) |>
    set_port("Derna", 5) |>
    add_dump("Tripoli", "axis", fuel = 8000, stores = 100) |>
    add_coastal_ship("Coaster", "Tripoli", tons = 500)
  way <- sandfront:::sea_points("Tripoli", "A4827")
  expect_equal(way, 25 + 35)
  expect_equal(sandfront:::sea_points("Bizerta", "A2703"), 50)
  expect_equal(sandfront:::sea_points("Bizerta", "Tripoli"), 25)
  expect_equal(sandfront:::sea_points("A4827", "B5925"), sandfront:::sea_points("B5925", "A4827"))
  sailed <- sail_coastal(game, "Coaster", "Benghazi", load = c(fuel = 4000))
  expect_equal(sailed$supplies$hex[sailed$supplies$kind == "ship"], "at sea from Tripoli to Benghazi")
  expect_equal(mark(sailed, "Coaster", "sea left"), way - 45)
  expect_equal(stock(sailed, "Tripoli", "axis")$fuel, 4000)
  expect_equal(stock(sailed, "A4827", "axis")$fuel, 0)
  expect_equal(tail(sailed$log$case, 1), "56.31")
  expect_error(sail_coastal(sailed, "Coaster", "Benghazi"), class = "rule_violation")
  later <- sandfront:::set_mark(sailed, "Coaster", "ship cp", 0, "stage")
  expect_error(sail_coastal(later, "Coaster", "Derna"), class = "rule_violation")
  expect_error(sail_coastal(later, "Coaster", "Benghazi", load = c(fuel = 1)), class = "rule_violation")
  landed <- sail_coastal(later, "Coaster", "Benghazi")
  expect_equal(stock(landed, "A4827", "axis")$fuel, 4000)
  expect_equal(mark(landed, "Coaster", "ship cp"), way - 45 + 5)
  expect_equal(tail(landed$log$case, 1), "56.34")
  back <- sail_coastal(later, "Coaster", "Tripoli")
  expect_equal(stock(back, "Tripoli", "axis")$fuel, 8000)
  expect_equal(mark(back, "Coaster", "ship cp"), 45 + 5)
  on <- sail_coastal(landed, "Coaster", "Derna", unload = FALSE)
  expect_equal(on$supplies$hex[on$supplies$kind == "ship"], "at sea from Benghazi to Derna")
  heavy <- expect_error(sail_coastal(game, "Coaster", "Benghazi", load = c(fuel = 4001)), class = "rule_violation")
  expect_equal(heavy$case, "56.31")
  expect_error(sail_coastal(game, "Coaster", "Benghazi", load = c(fuel = 100, stores = 10)), class = "rule_violation")
  expect_error(sail_coastal(game, "Coaster", "Benghazi", load = c(infantry = 1)), class = "rule_violation")
  expect_error(sail_coastal(at_step(game, "movement", "axis"), "Coaster", "Benghazi"), class = "rule_violation")
  kept <- sail_coastal(later, "Coaster", "Benghazi", unload = FALSE)
  expect_equal(tail(kept$log$case, 1), "56.35")
  expect_error(sail_coastal(kept, "Coaster", "Derna", load = c(stores = 10)), class = "rule_violation")
  expect_equal(stock(kept, "A4827", "axis")$fuel, 0)
  expect_equal(stock(sail_coastal(kept, "Coaster", "Benghazi"), "A4827", "axis")$fuel, 4000)
})

test_that("56.33: a coastal ship stays out of neutralized and enemy ports", {
  game <- game_new(example_map(), turn = 40, logistics = TRUE, strict = FALSE) |>
    add_coastal_ship("Coaster", "Tripoli", tons = 500)
  dead <- set_port(game, "Benghazi", level = 0)
  expect_error(sail_coastal(dead, "Coaster", "Benghazi"), class = "rule_violation")
  held <- add_custom_unit(game, "Tommy", "Commonwealth", "A4827", strength_of("Matilda Mk.II", 4))
  expect_error(sail_coastal(held, "Coaster", "Benghazi"), class = "rule_violation")
  expect_equal(coastal_voyage(38, loads = 1, unloads = 1)$allowed, TRUE)
  expect_equal(coastal_voyage(41, loads = 1, unloads = 1)$allowed, FALSE)
})

test_that("30.5, 30.58: sea transfers and the two-thirds limit", {
  expect_true(port_handles_troops("Tobruk", level = 4))
  expect_false(port_handles_troops("Tobruk", level = 3))
  expect_true(sea_transfer_allowed("Alexandria", "Tobruk", stacking = 1))
  expect_false(sea_transfer_allowed("Alexandria", "Tobruk", stacking = 2))
})
