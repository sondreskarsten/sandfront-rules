air_game <- function(...) game_new(example_map(), air = TRUE, strict = FALSE, ...)

last_case <- function(game) tail(game_log(game)$case, 1)

test_that("37.13: a bombing mission flies, bombs and returns", {
  game <- air_game() |>
    add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian")) |>
    add_planes("Blenheim Mk. IV", 12, "C2002", "Commonwealth", "55 Sqn") |>
    fly_mission("55 Sqn", "C2004", "bomb")
  expect_equal(last_case(game), "37.13")
  flying <- game$planes[!is.na(game$planes$mission), ]
  expect_equal(flying$count, 12)
  expect_equal(flying$fuelled, 0)
  game <- drop_bombs(game, "55 Sqn", "units", "Foot", roll = 66)
  expect_true("41.5" %in% game_log(game)$case)
  game <- return_planes(game)
  expect_equal(game$planes$count, 12)
  expect_equal(game$planes$refitted, 0)
  expect_equal(game$planes$armed, 0)
  expect_equal(last_case(game), "37.23")
})

test_that("34.18: a fighter without a bombload flies no bombing mission", {
  game <- air_game() |> add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn")
  expect_error(fly_mission(game, "33 Sqn", "C2004", "bomb"), class = "rule_violation")
  expect_error(fly_mission(game, "33 Sqn", "C2004", "CAP-O", night = TRUE), class = "rule_violation")
  expect_error(fly_mission(game, "33 Sqn", "C2004", "scramble"), class = "rule_violation")
  expect_no_error(fly_mission(game, "33 Sqn", "C2004", "CAP-O"))
})

test_that("37.24 and 35.26: an Italian squadron flies nine planes, its reserve stays", {
  game <- air_game() |> add_planes("C.R. 42 Falco", 12, "C2002", "Italian", "150a")
  expect_error(fly_mission(game, "150a", "C2004", "CAP-O", count = 10), class = "rule_violation")
  game <- fly_mission(game, "150a", "C2004", "CAP-O", count = 9)
  expect_equal(sum(game$planes$count[!is.na(game$planes$mission)]), 9)
  expect_error(fly_mission(game, "150a", "C2005", "CAP-O", count = 1), class = "rule_violation")
})

test_that("39.11: no mission is flown with an enemy unit next to the base", {
  game <- air_game() |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    add_custom_unit("Panzer", "German", "C2003", strength_of("Pz III H", 5))
  expect_error(fly_mission(game, "33 Sqn", "C2006", "CAP-O"), class = "rule_violation")
})

test_that("37.31 to 37.34: an emergency flight escapes on the die", {
  game <- air_game() |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn", refitted = 0, fuelled = 4) |>
    add_custom_unit("Panzer", "German", "C2003", strength_of("Pz III H", 5))
  expect_error(emergency_flight_from(game, "33 Sqn", "C2009", rolls = c(1, 3, 4, 6)), "42.11", class = "rule_violation")
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2009", kind = "airfield", level = 6, max_level = 6, side = "commonwealth"))
  game <- emergency_flight_from(game, "33 Sqn", "C2009", rolls = c(1, 3, 4, 6))
  expect_equal(last_case(game), "37.33")
  expect_equal(game$planes$count[game$planes$base == "C2009"], 2)
  expect_equal(game$planes$count[game$planes$base == "C2002"], 10)
  calm <- air_game() |> add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn")
  expect_error(emergency_flight_from(calm, "33 Sqn", "C2009", rolls = 1), class = "rule_violation")
})

test_that("39.16 and 39.19: a squadron flies land support or strategic missions in a game-turn", {
  game <- air_game() |>
    add_planes("Wellington Mk. I", 12, "C2002", squadron = "37 Sqn") |>
    fly_mission("37 Sqn", "C2004", "bomb", count = 6, configuration = 2)
  expect_error(fly_mission(game, "37 Sqn", "lane 2", "bomb", count = 6, configuration = 2, distance = 50), class = "rule_violation")
  expect_no_error(fly_mission(game, "37 Sqn", "C2005", "bomb", count = 6, configuration = 2))
})

test_that("42.11 and 37.21: a transfer goes to an air facility at twice the range", {
  game <- air_game() |> add_planes("Ju. 87B", 9, "C2002", "German", "StG")
  expect_error(fly_mission(game, "StG", "C2008", "transfer"), class = "rule_violation")
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2008", kind = "airfield", level = 6, max_level = 6, side = "axis"))
  game <- fly_mission(game, "StG", "C2008", "transfer")
  expect_equal(game$planes$base, "C2008")
  expect_equal(game$planes$refitted, 0)
  expect_true(flight_allowed("Ju. 87B", distance = 72, transfer = TRUE))
  expect_false(flight_allowed("Ju. 87B", distance = 37))
})

test_that("34.4: a flying boat does not land on an airfield", {
  game <- air_game()
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2008", kind = "airfield", level = 6, max_level = 6, side = "axis"))
  expect_error(add_planes(game, "Sunderland", 4, "C2008", squadron = "230 Sqn"), class = "rule_violation")
  game <- add_planes(game, "Sunderland", 4, "C2302", squadron = "230 Sqn")
  expect_error(fly_mission(game, "230 Sqn", "C2008", "transfer"), class = "rule_violation")
})

test_that("35.21 and 35.28: planes that a squadron does not take", {
  game <- air_game() |> add_planes("Bf. 109E", 12, "C2002", "German", "JG 27")
  expect_error(add_planes(game, "He. 111", 4, "C2002", "German", "JG 27"), class = "rule_violation")
  expect_error(add_planes(air_game(), "C.R. 42 Falco", 4, "C2002", "German", "JG 27"), class = "rule_violation")
  expect_no_error(add_planes(air_game(), "Bf. 109E", 4, "C2002", "Italian", "150a"))
})

test_that("36.53: Ethiopia takes planes from game-turn 35", {
  expect_error(add_planes(air_game(turn = 20), "Wellington Mk. I", 4, "Ethiopia"), class = "rule_violation")
  expect_no_error(add_planes(air_game(turn = 35), "Wellington Mk. I", 4, "Ethiopia"))
})

test_that("35.17 and 38.34: a ground support unit readies the planes of its squadron", {
  game <- air_game() |> add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn", refitted = 0, fuelled = 0)
  expect_error(ready_planes(game, "33 Sqn", roll = 1), class = "rule_violation")
  game <- add_sgsu(game, "33 Sqn", "C2002") |> ready_planes("33 Sqn", roll = 3)
  expect_equal(last_case(game), "38.34")
  expect_equal(game$planes$refitted, ceiling(12 * 0.7))
  expect_equal(game$planes$fuelled, 12)
})

test_that("38.35, F116: the planes' nation sets the refit modifier under A, the ground unit's under B", {
  game <- air_game() |> add_planes("Bf. 109E", 12, "C2002", "German", "Staffel") |>
    add_planes("C.R. 42 Falco", 12, "C2002", "Italian", "Gruppo", refitted = 0, fuelled = 0) |>
    add_sgsu("Gruppo", "C2002", "German")
  expect_equal(ready_planes(game, "Gruppo", roll = 3)$planes$refitted[2], ceiling(12 * 0.5))
  expect_equal(ready_planes(set_rulings(game, F116 = "B"), "Gruppo", roll = 3)$planes$refitted[2], ceiling(12 * 0.6))
})

test_that("38.35: planes of another squadron add one to the refit die", {
  game <- air_game() |>
    add_planes("Hurricane Mk. I", 10, "C2002", squadron = "33 Sqn", refitted = 0, fuelled = 0) |>
    add_planes("Hurricane Mk. I", 10, "C2002", squadron = "80 Sqn", refitted = 0, fuelled = 0) |>
    add_sgsu("33 Sqn", "C2002")
  game <- ready_planes(game, "80 Sqn", roll = 1)
  expect_equal(game$planes$refitted[game$planes$squadron == "80 Sqn"], 8)
})

test_that("38.23: a ground support unit handles no more planes than its squadron holds", {
  game <- air_game() |>
    add_planes("C.R. 42 Falco", 9, "C2002", "Italian", "150a", refitted = 0, fuelled = 0) |>
    add_planes("C.R. 42 Falco", 9, "C2002", "Italian", "151a", refitted = 0, fuelled = 0) |>
    add_sgsu("150a", "C2002", "Italian")
  game <- ready_planes(game, "150a", roll = 1, refit = FALSE) |> ready_planes("151a", roll = 1, refit = FALSE)
  expect_equal(game$planes$fuelled, c(9, 3))
})

test_that("36.13: an airfield readies one squadron for each capacity level", {
  game <- air_game() |>
    add_planes("Hurricane Mk. I", 6, "C2002", squadron = "33 Sqn", refitted = 0, fuelled = 0) |>
    add_planes("Hurricane Mk. I", 6, "C2002", squadron = "80 Sqn", refitted = 0, fuelled = 0) |>
    add_sgsu("33 Sqn", "C2002") |>
    add_sgsu("80 Sqn", "C2002")
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2002", kind = "airfield", level = 1, max_level = 6, side = "commonwealth"))
  game <- ready_planes(game, "33 Sqn", roll = 1)
  expect_error(ready_planes(game, "80 Sqn", roll = 1), class = "rule_violation")
})

test_that("38.21 and 38.36: readying spends fuel, stores and ammunition of the base", {
  game <- game_new(example_map(), air = TRUE, logistics = TRUE, strict = FALSE) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn", refitted = 0, fuelled = 0) |>
    add_sgsu("33 Sqn", "C2002") |>
    add_dump("C2002", "commonwealth", ammunition = 5, fuel = 20, stores = 3)
  game$planes$armed <- FALSE
  game <- ready_planes(game, "33 Sqn", roll = 1)
  left <- stock(game, "C2002", "commonwealth")
  expect_equal(left$fuel, 8)
  expect_equal(left$stores, 2)
  expect_equal(left$ammunition, 4)
  dry <- game_new(example_map(), air = TRUE, logistics = TRUE, strict = FALSE) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn", refitted = 0, fuelled = 0) |>
    add_sgsu("33 Sqn", "C2002")
  expect_error(ready_planes(dry, "33 Sqn", roll = 1), class = "rule_violation")
})

test_that("35.14: a ground support unit without supplies refits nothing", {
  game <- game_new(example_map(), air = TRUE, logistics = TRUE, strict = FALSE) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn", refitted = 0, fuelled = 12) |>
    add_sgsu("33 Sqn", "C2002") |>
    supply_sgsus()
  expect_equal(last_case(game), "35.14")
  game <- ready_planes(game, "33 Sqn", roll = 1)
  expect_equal(game$planes$refitted, 0)
  fed <- game_new(example_map(), air = TRUE, logistics = TRUE, strict = FALSE) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    add_sgsu("33 Sqn", "C2002") |>
    add_dump("C2002", "commonwealth", fuel = 5, stores = 5, water = 5) |>
    supply_sgsus()
  expect_equal(stock(fed, "C2002", "commonwealth")$fuel, 4)
  expect_equal(stock(fed, "C2002", "commonwealth")$water, 4)
})

test_that("34.82: ground support units are limited by the planes on the map", {
  game <- air_game() |> add_planes("Bf. 109E", 12, "C2002", "German", "JG 27")
  game <- add_sgsu(game, "JG 27", "C2002", "German") |> add_sgsu("JG 26", "C2002", "German")
  expect_equal(sum(game$units$category == "sgsu"), 2)
  expect_equal(game$units$stacking[game$units$category == "sgsu"], c(0, 0))
  expect_error(add_sgsu(game, "JG 2", "C2002", "German"), class = "rule_violation")
  expect_error(add_sgsu(air_game(turn = 50), "57 FG", "C2002", "Commonwealth", usaaf = TRUE), class = "rule_violation")
})

test_that("34.82, 35.12: a ground support unit arrives in a box or at Alexandria or Cairo and drives to its planes", {
  game <- game_new(printed_map(), turn = 10, air = TRUE, logistics = FALSE) |>
    add_planes("Hurricane Mk. I", 12, "E3110", squadron = "33 Sqn") |>
    add_planes("C.R. 42 Falco", 12, "A2805", "Italian", "9 Gruppo")
  refused <- function(expr) tryCatch({ expr; NA_character_ }, rule_violation = \(e) e$case)
  expect_equal(refused(add_sgsu(game, "33 Sqn", "E3714")), "5.2")
  game$clock$step <- match("arrival", sequence_of_play(FALSE, TRUE)$key)
  expect_equal(refused(add_sgsu(game, "33 Sqn", "E3110")), "34.82")
  expect_equal(refused(add_sgsu(game, "9 Gruppo", "A2805", "Italian")), "34.82")
  expect_equal(unit_of(add_sgsu(game, "9 Gruppo", "Tripoli", "Italian"), "9 Gruppo")$hex, "Tripoli")
  landed <- add_sgsu(game, "33 Sqn", "E3714")
  landed$options$strict <- FALSE
  landed <- add_custom_unit(landed, "No planes", "Commonwealth", "E3714", category = "sgsu")
  orders <- withr::with_seed(1, sandfront:::random_orders$move_sgsu(landed, "commonwealth"))
  expect_length(orders, 1)
  moved <- sandfront:::carry_out(landed, orders[[1]])
  expect_true(is.na(moved$case))
  expect_lt(hex_distance(unit_of(moved$state, "33 Sqn")$hex, "E3110"), hex_distance("E3714", "E3110"))
})

test_that("34.82, 35.27: planes the Axis has captured get an Axis ground support unit and count for its nation", {
  game <- air_game(turn = 30) |> add_planes("Blenheim Mk. IVF", 9, "C2002", "Commonwealth", "captured 45 Sqn")
  game$planes$side <- "axis"
  expect_error(add_sgsu(game, "captured 45 Sqn", "Tripoli"), class = "rule_violation")
  taken <- add_sgsu(game, "captured 45 Sqn", "Tripoli", "Italian")
  expect_equal(taken$units$side[taken$units$name == "captured 45 Sqn"], "axis")
  orders <- withr::with_seed(1, sandfront:::random_orders$add_sgsu(game, "axis"))
  expect_equal(orders[[1]]$arguments[[3]], "Italian")
  expect_true(orders[[1]]$arguments[[2]] %in% c("Tripoli", "Tripolitania", "Tunis", "Gabes", "Tunisia"))
})

test_that("35.12: the allowance of a ground support unit is that of its counter", {
  game <- air_game(turn = 100) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    add_planes("Hurricane Mk. I", 12, "C2003", squadron = "57 FG") |>
    add_planes("Bf. 109E", 12, "C2009", "German", "JG 27") |>
    add_planes("C 200 Saetta", 12, "C2010", "Italian", "4 Stormo") |>
    add_sgsu("33 Sqn", "C2002") |>
    add_sgsu("57 FG", "C2003", usaaf = TRUE) |>
    add_sgsu("JG 27", "C2009", "German") |>
    add_sgsu("4 Stormo", "C2010", "Italian")
  expect_equal(map_dbl(c("33 Sqn", "57 FG", "JG 27", "4 Stormo"), \(name) unit_cpa(game, name)), c(25, 30, 25, 20))
  module <- game
  module$version <- "vassal-2.1.0"
  expect_equal(map_dbl(c("33 Sqn", "57 FG", "JG 27", "4 Stormo"), \(name) unit_cpa(module, name)), c(25, 25, 25, 20))
  expect_equal(unit_cpa(game, "57 FG"), 30)
})

test_that("35.12 and 35.27: an exposed ground support unit is lost and its planes captured", {
  game <- air_game(turn = 30) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    add_sgsu("33 Sqn", "C2002")
  expect_error(overrun_sgsu(game, "33 Sqn"), class = "rule_violation")
  game <- add_custom_unit(game, "Panzer", "German", "C2003", strength_of("Pz III H", 5)) |> overrun_sgsu("33 Sqn")
  expect_equal(last_case(game), "35.27")
  expect_equal(game$planes$side, "axis")
  expect_false(game$units$active[game$units$name == "33 Sqn"])
  expect_error(fly_mission(game, "captured 33 Sqn", "C2006", "CAP-O"), class = "rule_violation")
  expect_error(add_sgsu(game, "33 Sqn", "C2008"), class = "rule_violation")
  game$clock$turn <- 31
  expect_no_error(fly_mission(game, "captured 33 Sqn", "C2006", "CAP-O"))
})

test_that("35.22: planes join a squadron that is below half its ready capacity", {
  game <- air_game() |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    add_planes("Hurricane Mk. I", 5, "C2002", squadron = "80 Sqn")
  moved <- reassign_planes(game, "33 Sqn", "80 Sqn", 2)
  expect_equal(last_case(moved), "35.25")
  expect_equal(sum(moved$planes$count[moved$planes$squadron == "80 Sqn"]), 7)
  expect_error(reassign_planes(game, "80 Sqn", "33 Sqn", 2), class = "rule_violation")
})

test_that("34.85: a Commonwealth squadron is withdrawn from Malta", {
  game <- air_game() |> add_planes("Hurricane Mk. I", 12, "Luqa", squadron = "261 Sqn") |> withdraw_squadron("261 Sqn")
  expect_equal(nrow(game$planes), 0)
  expect_equal(last_case(game), "34.85")
  axis <- air_game() |> add_planes("Bf. 109E", 12, "C2002", "German", "JG 27")
  expect_error(withdraw_squadron(axis, "JG 27"), class = "rule_violation")
})

test_that("34.85, 34.86: a squadron leaves as a whole and the schedule names some of the planes", {
  game <- game_new(printed_map(), turn = 47, air = TRUE, strict = FALSE)
  game$clock$stage <- 0
  asked <- withdrawals_due(game)
  expect_match(asked$condition[asked$type == "combat air patrol"], "Beaufighters")
  game <- game |>
    add_planes("Hurricane Mk. I", 12, "E1730", squadron = "33 Sqn") |>
    add_planes("Hurricane Mk. I", 12, "E1730", squadron = "80 Sqn") |>
    add_planes("Hurricane Mk. I", 2, "C4807", squadron = "80 Sqn")
  expect_equal(sandfront:::withdrawal_candidates(game, "combat air patrol")$squadron, "33 Sqn")
  expect_error(withdraw_squadron(game, "80 Sqn"), "34.85", class = "rule_violation")
  expect_equal(withdrawals_due(withdraw_squadron(game, "33 Sqn"))$due, 0)
  both <- add_planes(game, "Beaufighter Mk. IF", 12, "E1730", squadron = "252 Sqn")
  expect_error(withdraw_squadron(both, "33 Sqn"), "34.86", class = "rule_violation")
  expect_equal(withdrawals_due(withdraw_squadron(both, "252 Sqn"))$due, 0)
  order <- sandfront:::random_orders$withdraw_squadron(both, "commonwealth")
  expect_equal(order[[1]]$arguments[[1]], "252 Sqn")
})

test_that("45.5: fighters fight in a hex and the side with more fighters attacks", {
  game <- air_game() |>
    add_planes("Bf. 109E", 3, "C2009", "German", "JG 27") |>
    add_planes("Hurricane Mk. I", 2, "C2002", squadron = "33 Sqn") |>
    fly_mission("JG 27", "C2005", "CAP-O") |>
    fly_mission("33 Sqn", "C2005", "CAP-D")
  expect_error(fight_planes(game, "33 Sqn", "JG 27", rolls = rep(66, 6)), class = "rule_violation")
  game <- fight_planes(game, "JG 27", "33 Sqn", rolls = c(66, 11, 66, 66, 66))
  expect_equal(last_case(game), "45.5")
  expect_equal(game$planes$count[game$planes$squadron == "33 Sqn"], 1)
  expect_equal(game$planes$count[game$planes$squadron == "JG 27"], 3)
  expect_equal(sandfront:::get_mark(game, "33 Sqn", "shot down"), 1)
})

test_that("45.32: only the fighters in excess attack screened bombers", {
  game <- air_game() |>
    add_planes("He. 111", 12, "C2009", "German", "KG 26") |>
    add_planes("Bf. 109F", 5, "C2009", "German", "JG 27") |>
    add_planes("Hurricane Mk. IIC", 12, "C2002", squadron = "33 Sqn") |>
    add_planes("Hurricane Mk. IIC", 2, "C2002", squadron = "80 Sqn") |>
    add_planes("Hurricane Mk. IIC", 5, "C2002", squadron = "73 Sqn") |>
    fly_mission("KG 26", "C2005", "bomb") |>
    fly_mission("JG 27", "C2005", "CAP-D") |>
    fly_mission("33 Sqn", "C2005", "CAP-O", configuration = 2) |>
    fly_mission("80 Sqn", "C2005", "CAP-O", configuration = 2) |>
    fly_mission("73 Sqn", "C2005", "CAP-O", configuration = 2)
  expect_error(fight_planes(game, c("33 Sqn", "80 Sqn"), "KG 26", rolls = rep(66, 60)), class = "rule_violation", regexp = "45.18")
  game <- fight_planes(game, c("33 Sqn", "80 Sqn", "73 Sqn"), "JG 27", rolls = rep(66, 60))
  expect_error(fight_planes(game, c("33 Sqn", "80 Sqn", "73 Sqn"), "JG 27", rolls = rep(66, 60)), class = "rule_violation", regexp = "45.24")
  expect_error(fight_planes(game, c("33 Sqn", "80 Sqn", "73 Sqn"), "KG 26", rolls = rep(66, 60)), class = "rule_violation")
  expect_error(fight_planes(game, c("33 Sqn", "80 Sqn"), c("KG 26", "JG 27"), rolls = rep(66, 60)), class = "rule_violation")
  game <- fight_planes(game, c("33 Sqn", "80 Sqn"), "KG 26", rolls = rep(66, 60))
  expect_equal(last_case(game), "45.5")
  expect_match(tail(game_log(game)$text, 1), "loses 0 and KG 26 0 planes")
})

test_that("45.11 and 40.23: only an air zone reaches the next hex", {
  game <- air_game() |>
    add_planes("Bf. 109E", 3, "C2009", "German", "JG 27") |>
    add_planes("Hurricane Mk. I", 2, "C2002", squadron = "33 Sqn") |>
    fly_mission("33 Sqn", "C2005", "CAP-D")
  far <- fly_mission(game, "JG 27", "C2007", "CAP-O")
  expect_error(fight_planes(far, "JG 27", "33 Sqn", rolls = rep(66, 6)), class = "rule_violation")
  weak <- fly_mission(game, "JG 27", "C2006", "CAP-O", count = 2)
  expect_error(fight_planes(weak, "JG 27", "33 Sqn", rolls = rep(66, 6)), class = "rule_violation")
  near <- fly_mission(game, "JG 27", "C2006", "CAP-O")
  expect_no_error(fight_planes(near, "JG 27", "33 Sqn", rolls = rep(66, 6)))
})

test_that("45.12: bombers start no air combat", {
  game <- air_game() |>
    add_planes("He. 111", 6, "C2009", "German", "KG 26") |>
    add_planes("Blenheim Mk. IV", 6, "C2002", squadron = "55 Sqn") |>
    fly_mission("KG 26", "C2005", "bomb") |>
    fly_mission("55 Sqn", "C2005", "bomb")
  expect_error(fight_planes(game, "KG 26", "55 Sqn", rolls = rep(66, 24)), class = "rule_violation")
})

test_that("39.31 to 39.37: aborts", {
  game <- air_game() |>
    add_planes("Ju. 87B", 9, "C2009", "German", "StG") |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    fly_mission("StG", "C2005", "bomb")
  free <- abort_mission(game, "StG", count = 3)
  expect_equal(last_case(free), "39.32")
  expect_equal(sort(free$planes$count[free$planes$squadron == "StG"]), c(3, 6))
  expect_equal(free$planes$armed[free$planes$mission %in% "aborted"], 0)
  met <- fly_mission(game, "33 Sqn", "C2005", "CAP-O")
  expect_error(abort_mission(met, "StG"), class = "rule_violation")
  expect_error(abort_mission(fly_mission(game, "33 Sqn", "C2005", "CAP-D"), "33 Sqn", count = 13), class = "rule_violation")
  screened <- met |>
    add_planes("Bf. 109E", 3, "C2009", "German", "JG 27") |>
    fly_mission("JG 27", "C2005", "CAP-D")
  expect_no_error(abort_mission(screened, "StG"))
  expect_error(abort_mission(screened, "JG 27"), class = "rule_violation")
  expect_error(abort_mission(screened, "33 Sqn"), class = "rule_violation")
  bombed <- drop_bombs(game, "StG", "road", roll = 66)
  expect_error(abort_mission(bombed, "StG"), class = "rule_violation")
})

test_that("40.33: a scramble makes contact on the die and uses the planes either way", {
  game <- air_game() |>
    add_planes("Ju. 87B", 9, "C2009", "German", "StG") |>
    add_planes("Hurricane Mk. I", 16, "C2002", squadron = "33 Sqn") |>
    fly_mission("StG", "C2005", "bomb")
  up <- scramble_planes(game, "33 Sqn", "C2005", roll = 5)
  expect_equal(last_case(up), "40.33")
  expect_equal(up$planes$count[up$planes$mission %in% "CAP-O"], 12)
  expect_equal(up$planes$count[up$planes$squadron == "33 Sqn" & is.na(up$planes$mission)], 4)
  down <- scramble_planes(game, "33 Sqn", "C2005", roll = 6)
  expect_equal(down$planes$count[down$planes$squadron == "33 Sqn"], 16)
  expect_equal(down$planes$fuelled[down$planes$squadron == "33 Sqn"], 4)
  expect_error(scramble_planes(game, "33 Sqn", "C2006", roll = 1), class = "rule_violation")
  bombers <- add_planes(game, "Blenheim Mk. IV", 6, "C2002", squadron = "55 Sqn")
  expect_error(scramble_planes(bombers, "55 Sqn", "C2005", roll = 1), class = "rule_violation")
})

test_that("40.27: fighters with an air zone intercept one mission a stage", {
  game <- air_game() |>
    add_planes("Ju. 87B", 3, "C2009", "German", "StG") |>
    add_planes("Hurricane Mk. I", 3, "C2002", squadron = "33 Sqn") |>
    fly_mission("33 Sqn", "C2006", "CAP-O") |>
    fly_mission("StG", "C2003", "bomb")
  expect_error(intercept_mission(game, "33 Sqn", "StG", path = c("C2209", "C2208"), rolls = rep(66, 6)), class = "rule_violation")
  game <- intercept_mission(game, "33 Sqn", "StG", path = sprintf("C20%02d", 9:3), rolls = c(66, 11, 66, 66, 66, 66))
  expect_true("40.27" %in% game_log(game)$case)
  expect_equal(game$planes$count[game$planes$squadron == "StG"], 2)
  expect_error(intercept_mission(game, "33 Sqn", "StG", path = sprintf("C20%02d", 9:3), rolls = rep(66, 6)), class = "rule_violation")
})

test_that("41.47 and 39.44: night bombers are fought only when found", {
  game <- air_game() |>
    add_planes("Wellington Mk. I", 6, "C2002", squadron = "37 Sqn") |>
    add_planes("C.R. 42 Falco", 3, "C2009", "Italian", "150a") |>
    add_planes("Bf. 110", 3, "C2009", "German", "NJG") |>
    fly_mission("37 Sqn", "C2010", "bomb", configuration = 2, night = TRUE, aim = "port") |>
    fly_mission("150a", "C2010", "CAP-O", night = TRUE)
  expect_error(fight_planes(game, "150a", "37 Sqn", rolls = rep(66, 12)), class = "rule_violation")
  lost <- search_at_night(game, "150a", roll = 2)
  expect_equal(lost$planes$mission[lost$planes$squadron == "150a"], "aborted")
  found <- search_at_night(game, "150a", roll = 1)
  expect_equal(last_case(found), "41.47")
  expect_no_error(fight_planes(found, "150a", "37 Sqn", rolls = rep(66, 12)))
  night_fighters <- scramble_planes(game, "NJG", "C2010", roll = 4, night = TRUE)
  expect_equal(sum(night_fighters$planes$count[night_fighters$planes$mission %in% "CAP-O" & night_fighters$planes$squadron == "NJG"]), 3)
  expect_no_error(search_at_night(night_fighters, "NJG", roll = 3))
  day <- add_planes(game, "Bf. 109E", 3, "C2009", "German", "JG 27")
  expect_error(scramble_planes(day, "JG 27", "C2010", roll = 1, night = TRUE), class = "rule_violation")
  expect_error(scramble_planes(day, "JG 27", "C2010", roll = 1), class = "rule_violation")
})

test_that("41.34 and 41.37: night missions have their own targets", {
  game <- air_game() |> add_planes("Wellington Mk. I", 6, "C2002", squadron = "37 Sqn")
  expect_error(fly_mission(game, "37 Sqn", "C2305", "bomb", configuration = 2, night = TRUE, aim = "fleet"), class = "rule_violation")
  expect_error(fly_mission(game, "37 Sqn", "C2005", "bomb", configuration = 2, night = TRUE, aim = "units"), class = "rule_violation")
  expect_error(fly_mission(game, "37 Sqn", "C2005", "bomb", configuration = 2, night = TRUE, aim = "road"), class = "rule_violation")
  expect_no_error(fly_mission(game, "37 Sqn", "C2305", "bomb", configuration = 2, night = TRUE, aim = "road"))
})

test_that("41.12: bombers bomb the target they were sent against", {
  game <- air_game() |>
    add_planes("Blenheim Mk. IV", 12, "C2002", squadron = "55 Sqn") |>
    fly_mission("55 Sqn", "C2005", "bomb", aim = "road")
  expect_error(drop_bombs(game, "55 Sqn", "railroad", roll = 11), class = "rule_violation")
  game <- drop_bombs(game, "55 Sqn", "road", roll = 11)
  expect_true("41.5" %in% game_log(game)$case)
})

test_that("46.3: flak fires at each target group", {
  game <- air_game() |>
    add_custom_unit("Flak", "German", "C2005", strength_of("Heavy (88mm Flak)", 4, "German")) |>
    add_custom_unit("Panzer", "German", "C2005", strength_of("Pz III H", 5)) |>
    add_planes("Blenheim Mk. IV", 12, "C2002", squadron = "55 Sqn") |>
    add_planes("Hurricane Mk. I", 6, "C2002", squadron = "33 Sqn") |>
    fly_mission("55 Sqn", "C2005", "bomb") |>
    fly_mission("33 Sqn", "C2005", "strafe")
  game <- fire_flak(game, "C2005", "axis", rolls = c(66, 66, 66, 66))
  shots <- game_log(game)[game_log(game)$case == "46.3", ]
  expect_equal(nrow(shots), 2)
  expect_match(shots$text[1], "^17 flak points")
  expect_match(shots$text[2], "^12 flak points")
})

test_that("40.74 and 46.24: fighters suppress light flak and are not fired on", {
  game <- air_game() |>
    add_custom_unit("Light", "German", "C2005", strength_of("Light (20mm and 37mm Flak)", 4, "German")) |>
    add_custom_unit("Heavy", "German", "C2005", strength_of("Heavy (88mm Flak)", 2, "German")) |>
    add_planes("Blenheim Mk. IV", 12, "C2002", squadron = "55 Sqn") |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    fly_mission("55 Sqn", "C2005", "bomb") |>
    fly_mission("33 Sqn", "C2005", "flak suppression", count = 9)
  game <- fire_flak(game, "C2005", "axis", rolls = c(66, 66))
  shots <- game_log(game)[game_log(game)$case == "46.3", ]
  expect_equal(nrow(shots), 1)
  expect_match(shots$text, "^7 flak points")
  all_out <- air_game() |>
    add_custom_unit("Heavy", "German", "C2005", strength_of("Heavy (88mm Flak)", 2, "German")) |>
    add_planes("Blenheim Mk. IV", 12, "C2002", squadron = "55 Sqn") |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    fly_mission("55 Sqn", "C2005", "bomb") |>
    fly_mission("33 Sqn", "C2005", "flak suppression") |>
    fire_flak("C2005", "axis", rolls = c(66, 66))
  expect_match(tail(game_log(all_out)$text, 1), "^6 flak points")
})

test_that("36.18: the point of an air facility fires only at strafers and dive-bombers", {
  game <- air_game() |>
    add_planes("Ju. 87B", 9, "C2009", "German", "StG") |>
    add_planes("He. 111", 9, "C2009", "German", "KG 26")
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2004", kind = "airfield", level = 6, max_level = 6, side = "commonwealth"))
  game <- fly_mission(game, "StG", "C2004", "bomb") |> fly_mission("KG 26", "C2004", "bomb") |> fire_flak("C2004", "commonwealth", rolls = rep(66, 4))
  shots <- game_log(game)[game_log(game)$case == "46.3", ]
  expect_match(shots$text[1], "^1 flak points over C2004 at day low")
  expect_match(shots$text[2], "^0 flak points over C2004 at day other bomb")
})

test_that("41.36 and 36.14: bombing lowers an air facility and destroys planes on the ground", {
  game <- air_game() |>
    add_planes("He. 111", 12, "C2009", "German", "KG 26") |>
    add_planes("Hurricane Mk. I", 10, "C2004", squadron = "33 Sqn")
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2004", kind = "landing strip", level = 1, max_level = 1, side = "commonwealth"))
  game <- fly_mission(game, "KG 26", "C2004", "bomb") |> drop_bombs("KG 26", "air facility", roll = 66)
  expect_gte(bombard("air facility", 12 * 27, roll = 66), 1)
  expect_equal(nrow(game$works), 0)
  expect_true("36.14" %in% game_log(game)$case)
  expect_equal(game$planes$count[game$planes$squadron == "33 Sqn"], 9)
})

test_that("41.37: one fortification level a stage", {
  game <- air_game() |>
    add_planes("He. 111", 12, "C2009", "German", "KG 26") |>
    add_planes("He. 111", 12, "C2009", "German", "KG 27") |>
    fly_mission("KG 26", "C2001", "bomb") |>
    fly_mission("KG 27", "C2001", "bomb") |>
    drop_bombs("KG 26", "fortification", roll = 66)
  expect_equal(sandfront:::fort_level(game, "C2001"), 1)
  game <- drop_bombs(game, "KG 27", "fortification", roll = 66)
  expect_equal(sandfront:::fort_level(game, "C2001"), 1)
  expect_equal(last_case(game), "41.37")
})

test_that("41.35: unattached trucks are lost with the dump", {
  game <- game_new(example_map(), air = TRUE, logistics = TRUE, strict = FALSE) |>
    add_dump("C2005", "commonwealth", fuel = 100, stores = 100) |>
    add_custom_unit("Convoy", "Commonwealth", "C2005", trucks = c(0, 6, 0)) |>
    add_planes("He. 111", 12, "C2009", "German", "KG 26") |>
    fly_mission("KG 26", "C2005", "bomb") |>
    drop_bombs("KG 26", "dump", roll = 66)
  percent <- bombard("dump", 12 * 27, roll = 66)
  expect_gt(percent, 0)
  expect_equal(stock(game, "C2005", "commonwealth")$fuel, 100 - percent)
  expect_equal(game$units$medium[game$units$name == "Convoy"], 6 - percent %/% 10)
})

test_that("30.32 and 41.34: bombers damage ships in their hex", {
  game <- air_game() |>
    add_ship("Ajax", "CA", 4, 8, hex = "C2305") |>
    add_planes("He. 111", 12, "C2009", "German", "KG 26") |>
    fly_mission("KG 26", "C2305", "bomb", aim = "fleet") |>
    drop_bombs("KG 26", "fleet", roll = 66)
  damage <- bombard("fleet", 12 * 27, roll = 66)
  expect_gt(damage, 0)
  expect_true("30.34" %in% game_log(game)$case)
  if (damage < 4) expect_equal(game$ships$current, 4 - damage) else expect_equal(nrow(game$ships), 0)
  empty <- air_game() |>
    add_planes("He. 111", 12, "C2009", "German", "KG 26") |>
    fly_mission("KG 26", "C2305", "bomb")
  expect_error(drop_bombs(empty, "KG 26", "fleet", roll = 66), class = "rule_violation")
})

test_that("41.72: torpedo planes roll on their own line against the fleet", {
  game <- air_game() |>
    add_ship("Valiant", "BB", 6, 12, hex = "C2305") |>
    add_planes("S.M. 79 Sparviero", 9, "C2009", "Italian", "278a") |>
    fly_mission("278a", "C2305", "bomb", aim = "fleet")
  game$planes$configuration[!is.na(game$planes$mission)] <- 1
  expect_gt(plane_spec("S.M. 79 Sparviero", 1)$torpedo, 0)
  out <- drop_bombs(game, "278a", "fleet", roll = 66, torpedo_roll = 66)
  expect_true(any(c("41.72", "41.5") %in% game_log(out)$case))
})

test_that("40.66: a port is strafed only as part of a bombing raid", {
  game <- air_game() |>
    add_planes("Bf. 109E", 6, "C2009", "German", "JG 27") |>
    add_planes("He. 111", 6, "C2009", "German", "KG 26") |>
    fly_mission("JG 27", "C2005", "strafe") |>
    fly_mission("KG 26", "C2005", "bomb")
  expect_error(strafe_target(game, "JG 27", "port", roll = 66), class = "rule_violation")
  expect_equal(bomb_points(6 * 27, strafing_tacair = 36), 6 * 27 + 18)
})

test_that("40.53 and 40.8: each plane strafes one target on a mission", {
  game <- air_game() |>
    add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian")) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    fly_mission("33 Sqn", "C2004", "strafe", aim = "infantry")
  expect_error(strafe_target(game, "33 Sqn", "dump", roll = 66), class = "rule_violation")
  game <- strafe_target(game, "33 Sqn", "infantry", "Foot", roll = 66)
  lost <- strafe(48, "infantry", roll = 66)
  expect_equal(sum(game$strength$toe), 6 - lost)
  expect_true("40.8" %in% game_log(game)$case)
  expect_error(strafe_target(game, "33 Sqn", "infantry", "Foot", roll = 66), class = "rule_violation")
})

test_that("40.55 and 40.54: strafing is barred in a major city and tanks fall to the Hurricane IID", {
  expect_error(strafe(12, "infantry", major_city = TRUE, roll = 33), class = "rule_violation")
  expect_error(strafe(12, "armor", plane = "Hurricane Mk. I", roll = 33), class = "rule_violation")
  expect_no_error(strafe(12, "armor", plane = "Hurricane Mk. IID", roll = 33))
})

test_that("40.67: a pipeline is cut by a result of two", {
  sent <- air_game() |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    fly_mission("33 Sqn", "C2004", "strafe")
  expect_error(strafe_target(sent, "33 Sqn", "pipeline", roll = 66), "40.67", class = "rule_violation")
  sent$works <- dplyr::bind_rows(sent$works, tibble::tibble(hex = "C2004", kind = "pipeline", level = 1, max_level = 1, side = "axis"))
  game <- strafe_target(sent, "33 Sqn", "pipeline", roll = 66)
  expect_false("pipeline" %in% game$works$kind)
  expect_equal(strafe(48, "pipeline", roll = 66), 1)
  expect_true("destroyed pipeline" %in% game$works$kind)
  expect_equal(last_case(game), "40.67")
})

test_that("40.63 and 45.62: planes strafed on the ground may be repaired", {
  game <- air_game() |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    add_planes("Bf. 109E", 10, "C2004", "German", "JG 27") |>
    fly_mission("33 Sqn", "C2004", "strafe") |>
    strafe_target("33 Sqn", "planes", roll = 66, dice = c(2, 1, 1, 1, 1, 1))
  hit <- strafe(48, "planes", roll = 66, dice = c(2, 1, 1, 1, 1, 1))
  expect_equal(game$planes$count[game$planes$squadron == "JG 27"], 10 - hit)
  game <- recover_planes(game, "JG 27", rolls = c(1, rep(6, hit - 1)))
  expect_equal(last_case(game), "45.62")
  expect_equal(game$planes$count[game$planes$squadron == "JG 27"], 10 - hit + 1)
})

test_that("45.63 and 45.66: a fighter shot down limps home on a one", {
  game <- air_game() |>
    add_planes("Bf. 109E", 3, "C2009", "German", "JG 27") |>
    add_planes("Hurricane Mk. I", 2, "C2002", squadron = "33 Sqn") |>
    fly_mission("JG 27", "C2005", "CAP-O") |>
    fly_mission("33 Sqn", "C2005", "CAP-D") |>
    fight_planes("JG 27", "33 Sqn", rolls = c(66, 11, 66, 66, 66)) |>
    return_planes() |>
    recover_planes("33 Sqn", rolls = 1)
  expect_equal(game$planes$count[game$planes$squadron == "33 Sqn"], 2)
  expect_error(fly_mission(game, "33 Sqn", "C2005", "CAP-D", count = 2), class = "rule_violation")
})

test_that("38.26 and 45.7: tanks dropped out of range mean a crash landing", {
  game <- air_game() |> add_planes("Hurricane Mk. IIB", 2, "C2002", squadron = "274 Sqn")
  game <- fly_mission(game, "274 Sqn", "C2008", "CAP-O", distance = 60) |> jettison("274 Sqn", "tanks")
  expect_equal(game$planes$configuration, 2)
  expect_equal(last_case(game), "45.7")
  game$planes$base <- "C2002"
  near <- return_planes(game)
  expect_equal(near$planes$count, 2)
  clean <- air_game() |> add_planes("Hurricane Mk. I", 2, "C2002", squadron = "33 Sqn") |> fly_mission("33 Sqn", "C2008", "CAP-O")
  expect_error(jettison(clean, "33 Sqn", "tanks"), class = "rule_violation")
})

test_that("37.23: planes beyond their range crash land on two dice", {
  game <- air_game() |> add_planes("Hurricane Mk. I", 2, "C2002", squadron = "33 Sqn") |> fly_mission("33 Sqn", "C2008", "CAP-O")
  expect_error(land_elsewhere(game, "33 Sqn"), class = "rule_violation")
  game <- add_custom_unit(game, "Panzer", "German", "C2002", strength_of("Pz III H", 5)) |> land_elsewhere("33 Sqn")
  game <- return_planes(game, rolls = c(3, 6, 4, 6))
  expect_equal(game$planes$count, 1)
  expect_true("37.23" %in% game_log(game)$case)
})

test_that("45.7 and 41.16: a fighter-bomber that jettisons its bombs fights as a fighter", {
  game <- air_game() |>
    add_planes("Hurricane Mk. IIB", 6, "C2002", squadron = "274 Sqn") |>
    fly_mission("274 Sqn", "C2005", "bomb", configuration = 3) |>
    jettison("274 Sqn", "bombs")
  expect_equal(game$planes$mission, "CAP-D")
  expect_equal(game$planes$configuration, 2)
  expect_error(drop_bombs(game, "274 Sqn", "road", roll = 66), class = "rule_violation")
})

test_that("40.12 to 40.14: pilots join squadrons and wait when they change", {
  game <- air_game() |>
    add_planes("Hurricane Mk. I", 1, "C2002", squadron = "33 Sqn") |>
    add_planes("Bf. 109E", 2, "C2009", "German", "JG 27") |>
    assign_pilot("33 Sqn", 3)
  expect_equal(game$planes$pilot[game$planes$squadron == "33 Sqn"], 3)
  expect_equal(last_case(game), "40.12")
  expect_error(assign_pilot(game, "33 Sqn", 5), class = "rule_violation")
  expect_no_error(assign_pilot(game, "33 Sqn", 5, aces = TRUE))
  moved <- assign_pilot(game, "33 Sqn", 3, moved = TRUE, new_type = TRUE)
  expect_equal(last_case(moved), "40.14")
  expect_equal(sandfront:::get_mark(moved, "33 Sqn", "pilot grounded"), sandfront:::stage_index(moved) + 2)
  bombers <- air_game() |> add_planes("He. 111", 6, "C2009", "German", "KG 26")
  expect_error(assign_pilot(bombers, "KG 26", 2), class = "rule_violation")
})

test_that("38.37: a sandstorm undoes a fifth of the refits", {
  game <- air_game() |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    add_planes("Hurricane Mk. I", 4, "C2002", squadron = "80 Sqn")
  game$weather <- list(kind = "sandstorm", sections = "C")
  game <- storm_refits(game)
  expect_equal(sum(game$planes$refitted), 16 - ceiling(0.2 * 16))
  expect_equal(game$planes$refitted, c(10, 2))
  expect_equal(last_case(game), "38.37")
  expect_error(fly_mission(game, "33 Sqn", "C2005", "CAP-O"), class = "rule_violation")
  expect_equal(sum(storm_refits(game)$planes$refitted), 12)
})

test_that("42.23 and 42.24: reconnaissance describes units, tanks first", {
  game <- air_game() |>
    add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian")) |>
    add_custom_unit("Tanks", "Italian", "C2004", strength_of("Pz III H", 5)) |>
    add_planes("Hurricane Mk. I", 4, "C2002", squadron = "208 Sqn")
  expect_error(fly_mission(game, "208 Sqn", "C2004", "reconnaissance"), class = "rule_violation")
  game <- add_planes(game, "Bf. 110", 4, "C2009", "German", "2(H)14")
  expect_error(fly_mission(game, "2(H)14", "C2004", "reconnaissance", configuration = 2), class = "rule_violation")
  game <- add_planes(game, "167 Maryland", 4, "C2002", squadron = "39 Sqn")
  expect_true(mission_capable("167 Maryland", "reconnaissance"))
  expect_error(fly_mission(game, "39 Sqn", "C2006", "reconnaissance"), class = "rule_violation")
  game <- fly_mission(game, "39 Sqn", "C2004", "reconnaissance") |> reconnoitre_hex("39 Sqn", roll = 3)
  seen <- game_log(game)[game_log(game)$case == "42.24", ]
  expect_equal(nrow(seen), reconnoitre_land(4, 3))
  expect_match(seen$text[1], "^tank")
})

test_that("42.32 to 42.37: transports land a unit at an air facility", {
  game <- air_game() |>
    add_custom_unit("Foot", "German", "C2009", strength_of("s", 4, "Italian")) |>
    add_custom_unit("Panzer", "German", "C2009", strength_of("Pz III H", 2)) |>
    add_planes("Ju. 52/3m", 6, "C2009", "German", "KGzbV")
  expect_error(fly_mission(game, "KGzbV", "C2006", "transport"), class = "rule_violation")
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2006", kind = "landing strip", level = 1, max_level = 1, side = "axis"))
  game <- fly_mission(game, "KGzbV", "C2006", "transport")
  expect_error(deliver_by_air(game, "KGzbV", "Panzer"), class = "rule_violation")
  landed <- deliver_by_air(game, "KGzbV", "Foot")
  expect_equal(landed$units$hex[landed$units$name == "Foot"], "C2006")
  expect_equal(landed$units$cp_spent[landed$units$name == "Foot"], unit_cpa(game, "Foot"))
  expect_equal(last_case(landed), "42.34")
  big <- add_custom_unit(game, "Regiment", "German", "C2009", strength_of("s", 9, "Italian"))
  expect_error(deliver_by_air(big, "KGzbV", "Regiment"), class = "rule_violation")
})

test_that("42.41 to 42.48: airborne units and supplies are dropped", {
  game <- air_game() |>
    add_custom_unit("Folgore para", "Italian", "C2009", strength_of("s", 4, "Italian")) |>
    add_custom_unit("Foot", "Italian", "C2009", strength_of("s", 4, "Italian")) |>
    add_planes("Ju. 52/3m", 6, "C2009", "German", "KGzbV") |>
    fly_mission("KGzbV", "C2005", "airdrop")
  expect_error(deliver_by_air(game, "KGzbV", "Foot"), class = "rule_violation")
  expect_error(deliver_by_air(game, "KGzbV", "Folgore para", feature_distance = 3), class = "rule_violation")
  expect_error(deliver_by_air(game, "KGzbV", fuel = 8), class = "rule_violation")
  dropped <- deliver_by_air(game, "KGzbV", "Folgore para")
  expect_equal(dropped$units$hex[dropped$units$name == "Folgore para"], "C2005")
  expect_equal(dropped$units$cp_spent[dropped$units$name == "Folgore para"], 5)
  expect_equal(last_case(dropped), "42.42")
  again <- return_planes(dropped)
  again$units$hex[again$units$name == "Folgore para"] <- "C2009"
  again$planes$refitted <- again$planes$count
  again$planes$fuelled <- again$planes$count
  again <- fly_mission(again, "KGzbV", "C2005", "airdrop")
  expect_error(deliver_by_air(again, "KGzbV", "Folgore para"), class = "rule_violation")
  supplies <- deliver_by_air(game, "KGzbV", ammunition = 1, stores = 2)
  expect_equal(last_case(supplies), "42.46")
  expect_equal(supplies$supplies$stores, 2)
})

test_that("42.34, 42.47: a unit flown in does not move or attack, a dropped one keeps to its allowance", {
  ready <- air_game() |>
    add_custom_unit("Folgore para", "Italian", "C2009", strength_of("s", 4, "Italian")) |>
    add_planes("Ju. 52/3m", 6, "C2009", "German", "KGzbV")
  id <- find_unit(ready, "Folgore para")
  cpa <- unit_cpa(ready, id)
  dropped <- fly_mission(ready, "KGzbV", "C2005", "airdrop") |> deliver_by_air("KGzbV", "Folgore para")
  expect_equal(voluntary_left(dropped, id), cpa - 5)
  expect_equal(landed_case(dropped, id), "42.47")
  flown <- set_mark(spend_cp(ready, id, cpa), id, "air landed", 1, "stage")
  expect_equal(voluntary_left(flown, id), 0)
  expect_equal(nrow(legal_moves(flown, id)), 1)
  expect_error(move_unit(flown, id, "C2008"), "42.34", class = "rule_violation")
  expect_error(require_points_to_fight(flown, id, assault = TRUE), "42.34", class = "rule_violation")
})

test_that("41.39: six bombers roll once to mine a harbor", {
  expect_true(mine_harbor(10, rolls = charts[["41.52"]]$mined[[2]]))
  expect_false(mine_harbor(10, rolls = charts[["41.52"]]$mined[[2]] + 1))
  game <- air_game() |> add_planes("He. 111", 12, "C2009", "German", "KG 26") |> fly_mission("KG 26", "C2005", "mine")
  expect_error(lay_mines(game, "KG 26", rolls = c(1, 1)), class = "rule_violation")
  port <- air_game() |> add_planes("He. 111", 12, "C2009", "German", "KG 26") |> fly_mission("KG 26", "Tobruk", "mine", distance = 40)
  port <- lay_mines(port, "KG 26", rolls = c(1, 6))
  expect_equal(port$ports$blocked[port$ports$port == "Tobruk"], 1)
  expect_equal(last_case(port), "41.39")
})

test_that("43.23: bombers from Crete rest four stages of a month", {
  game <- air_game() |> add_planes("He. 111", 6, "Crete", "German", "KG 26")
  date <- turn_date(game$clock$turn)
  game <- sandfront:::set_mark(game, "Crete", paste("bombing", date$year, date$month), 8, "game")
  expect_error(fly_mission(game, "KG 26", "C2005", "bomb", distance = 100), class = "rule_violation")
  game <- sandfront:::set_mark(game, "Crete", paste("bombing", date$year, date$month), 7, "game")
  game <- fly_mission(game, "KG 26", "C2005", "bomb", distance = 100)
  expect_equal(sandfront:::get_mark(game, "Crete", paste("bombing", date$year, date$month)), 8)
})

test_that("41.81 and 36.5: targets off the map", {
  game <- air_game() |> add_planes("Wellington Mk. I", 6, "C2002", squadron = "37 Sqn")
  expect_error(fly_mission(game, "37 Sqn", "Tripoli", "bomb", configuration = 1, distance = 200, aim = "dump"), class = "rule_violation")
  expect_no_error(fly_mission(game, "37 Sqn", "Tripoli", "bomb", configuration = 1, distance = 200, aim = "port", night = TRUE))
  expect_error(fly_mission(game, "37 Sqn", "Crete", "bomb", configuration = 1, distance = 200), class = "rule_violation")
})

test_that("5.2: in a strict game air actions keep to their segments", {
  game <- game_new(example_map(), air = TRUE) |> add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn")
  expect_error(fly_mission(game, "33 Sqn", "C2005", "CAP-O"), class = "rule_violation")
  game <- advance_to(game, "air assignment")
  game$weather <- list(kind = "normal", sections = LETTERS[1:5])
  expect_no_error(fly_mission(game, "33 Sqn", "C2005", "CAP-O"))
})

test_that("41.85: the flak of an off-map box is constant", {
  game <- air_game() |> add_planes("Wellington Mk. I", 12, "C2002", squadron = "37 Sqn")
  game <- sandfront:::set_mark(game, "Tripoli", "flak points", 14, "game")
  game <- fly_mission(game, "37 Sqn", "Tripoli", "bomb", configuration = 1, distance = 200, aim = "port") |>
    fire_flak("Tripoli", "axis", rolls = c(66, 66))
  expect_match(tail(game_log(game)$text, 1), "^14 flak points")
})

test_that("43.14: a transfer between Italy, Sicily and Crete needs no distance", {
  game <- air_game() |> add_planes("He. 111", 6, "Sicily", "German", "KG 26") |> fly_mission("KG 26", "Crete", "transfer")
  expect_equal(game$planes$base, "Crete")
  home <- air_game() |> add_planes("He. 111", 6, "Sicily", "German", "KG 26")
  expect_error(fly_mission(home, "KG 26", "C2005", "bomb", distance = 500), class = "rule_violation")
})

test_that("42.41, 42.37: the sheets say who may be dropped, the counters who rides motorcycles", {
  units <- order_of_battle
  able <- map_lgl(seq_len(nrow(units)), \(row) is_airborne(units[row, ]))
  expect_setequal(units$sheet[able & units$symbol != "cdo"], c("185th Folgore Division", "Fallschirmjaeger-Brigade Ramcke"))
  expect_equal(sum(able), sum(units$sheet %in% c("185th Folgore Division", "Fallschirmjaeger-Brigade Ramcke")) + 1)
  expect_false(any(able[units$name %in% c("Libyan Parachute Regt HQ", "1st Libyan Parachute Bn")]))
  id <- units$unit_id[units$name == "15th Kradschutzen Bn"]
  game <- air_game() |> add_units(id, "C2009") |> add_planes("Ju. 52/3m", 12, "C2009", "German", "KGzbV")
  game <- set_units(game, id, medium = 2)
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2006", kind = "landing strip", level = 1, max_level = 1, side = "axis"))
  landed <- fly_mission(game, "KGzbV", "C2006", "transport") |> deliver_by_air("KGzbV", id)
  expect_equal(landed$units$hex[landed$units$unit_id == id], "C2006")
})

test_that("54.12: a dummy dump that is bombed is revealed, whatever the roll", {
  game <- game_new(example_map(), air = TRUE, logistics = TRUE, strict = FALSE) |>
    add_dump("C2005", "commonwealth", kind = "dummy") |>
    add_planes("He. 111", 12, "C2009", "German", "KG 26") |>
    fly_mission("KG 26", "C2005", "bomb") |>
    drop_bombs("KG 26", "dump", roll = 11)
  expect_false("dummy" %in% game$supplies$kind)
  expect_true("54.12" %in% game$log$case)
})
