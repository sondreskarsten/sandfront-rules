# Round 1 fixes of the air and naval lane. Each test goes through the state
# action, in a strict game where the action reads the sequence of play.

strict_air <- function(...) game_new(example_map(), air = TRUE, strict = TRUE, ...)
violation <- function(expr) tryCatch({ expr; NA_character_ }, rule_violation = function(e) sub("^\\[([^]]+)\\].*$", "\\1", conditionMessage(e)))
mark <- function(game, subject, name) sandfront:::get_mark(game, subject, name)
# advance_to() rolls for the weather on its way; the tests need a flying day.
to <- function(game, key) {
  game <- advance_to(game, key)
  game$weather <- list(kind = "normal", sections = LETTERS[1:5])
  game
}

test_that("chart 39.5, 39.13: Commonwealth fighters patrol over Malta in the strategic air phase (V068)", {
  game <- strict_air() |> add_planes("Hurricane Mk. I", 12, "Luqa", squadron = "261 Sqn") |> aside("261 Sqn") |> to("malta raid")
  flown <- fly_mission(game, "261 Sqn", "Luqa", "CAP-D", distance = 0)
  expect_equal(mark(flown, "261 Sqn", "role"), 2)
  expect_no_error(fly_mission(game, "261 Sqn", "Luqa", "CAP-O", distance = 0))
  expect_equal(violation(fly_mission(game, "261 Sqn", "Luqa", "strafe", distance = 0)), "5.2")
})

test_that("44.25, 44.29: the Axis raids Malta only after the roll on the availability table (V071)", {
  game <- strict_air() |> add_planes("Ju. 88D", 12, "Sicily", "German", "KG 30") |> aside("KG 30") |> to("malta raid")
  expect_equal(violation(fly_mission(game, "KG 30", "Valletta", "bomb", distance = 20)), "44.25")
  rolled <- malta_raid(game, 3, c("Ju. 88D" = 12), roll = 7)
  expect_no_error(fly_mission(rolled, "KG 30", "Valletta", "bomb", distance = 20))
  expect_equal(violation(fly_mission(cancel_malta_raid(rolled), "KG 30", "Valletta", "bomb", distance = 20)), "44.29")
})

test_that("44.25, 44.22: only the share of the table flies, with the planes from outside the game (V071)", {
  table <- malta_planes(4, c("Ju. 88D" = 12), roll = 2)
  expect_lt(table$in_play, 12)
  game <- strict_air() |> add_planes("Ju. 88D", 12, "Sicily", "German", "KG 30") |> aside("KG 30") |> to("malta raid") |>
    malta_raid(4, c("Ju. 88D" = 12), roll = 2)
  expect_equal(violation(fly_mission(game, "KG 30", "Valletta", "bomb", count = table$in_play + 1, distance = 20)), "44.25")
  expect_no_error(fly_mission(game, "KG 30", "Valletta", "bomb", count = table$in_play, distance = 20))
  outside <- game$planes[game$planes$squadron == "Malta table Ju. 88D", ]
  expect_equal(outside$count, table$outside)
  expect_no_error(fly_mission(game, "Malta table Ju. 88D", "Valletta", "bomb", distance = 20))
  expect_false(any(sandfront:::table_squadron(cancel_malta_raid(game)$planes$squadron)))
})

test_that("44.27: planes from Africa join the raid only up to the numbers of the table (V071)", {
  table <- malta_planes(2, c("Ju. 88D" = 12), roll = 3)
  given <- table$in_play + table$outside
  expect_lt(given, 6)
  game <- strict_air() |> add_planes("Ju. 88D", 12, "Sicily", "German", "KG 30") |>
    add_planes("Ju. 88D", 6, "C2009", "German", "LG 1") |> aside("KG 30", "LG 1") |> to("malta raid") |>
    malta_raid(2, c("Ju. 88D" = 12), roll = 3)
  expect_equal(violation(fly_mission(game, "LG 1", "Valletta", "bomb", count = given + 1, distance = 20)), "44.27")
  expect_no_error(fly_mission(game, "LG 1", "Valletta", "bomb", count = given, distance = 20))
})

test_that("44.28: losses over Malta fall on the planes in play by their share of the raid (V071)", {
  game <- strict_air() |> add_planes("Ju. 88D", 12, "Sicily", "German", "KG 30") |> add_ship("Valiant", "BB", 6, 40, "Valletta") |>
    aside("KG 30") |> to("malta raid") |> malta_raid(3, c("Ju. 88D" = 12), roll = 7)
  game <- fly_mission(game, "KG 30", "Valletta", "bomb", distance = 20) |> fly_mission("Malta table Ju. 88D", "Valletta", "bomb", distance = 20)
  fired <- fire_flak(game, "Valletta", "commonwealth", rolls = c(56, 11))
  shot <- mark(fired, "Malta", "raid lost")
  expect_equal(shot, 3)
  expect_equal(malta_losses(shot, 12, 12), 2)
  left <- fired$planes[fired$planes$squadron == "KG 30", ]
  expect_equal(12 - sum(left$count), 2)
  expect_equal(sum(fired$planes$count[fired$planes$squadron == "Malta table Ju. 88D"]), 12)
  expect_true("44.28" %in% game_log(fired)$case)
})

test_that("33.0 II.D, 44.21: the strategic raid bombs air facilities, not the fleet at Valletta (V075)", {
  game <- strict_air() |> add_ship("Valiant", "BB", 6, 12, "Valletta") |> add_planes("Ju. 88D", 12, "Sicily", "German", "KG 30") |>
    aside("KG 30") |> to("malta raid") |> malta_raid(3, c("Ju. 88D" = 12), roll = 7) |> fly_mission("KG 30", "Valletta", "bomb", distance = 20)
  expect_equal(violation(drop_bombs(game, "KG 30", "fleet", roll = 66)), "33.0")
  expect_equal(violation(drop_bombs(game, "KG 30", "port", roll = 66)), "44.21")
  expect_equal(violation(drop_bombs(game, "KG 30", "dump", roll = 66)), "44.21")
  expect_no_error(drop_bombs(game, "KG 30", "air facility", roll = 66))
})

test_that("42.54: planes on convoy reconnaissance are not attacked in air combat (V105)", {
  game <- strict_air() |> add_planes("167 Maryland", 6, "Luqa", squadron = "69 Sqn") |> add_planes("G. 50 Freccia", 9, "Sicily", "Italian", "150a") |>
    aside("69 Sqn", "150a") |> to("convoy resolution") |> located(2) |> fly_mission("69 Sqn", "lane 2", "convoy reconnaissance") |> fly_mission("150a", "lane 2", "CAP-D")
  expect_equal(violation(fight_planes(game, "150a", "69 Sqn", rolls = rep(11, 40))), "42.54")
  expect_equal(violation(fight_planes(game, "69 Sqn", "150a", rolls = rep(11, 40))), "42.54")
})

test_that("42.52, 41.62, chart 56.18: a lane is flown at its charted distance and only when in use (V104)", {
  game <- strict_air() |> add_planes("167 Maryland", 6, "Luqa", squadron = "69 Sqn") |> add_planes("Hurricane Mk. I", 6, "C2002", squadron = "33 Sqn") |>
    add_planes("Sea Gladiator", 6, "Luqa", squadron = "Hal Far Flight") |>
    aside("69 Sqn", "33 Sqn", "Hal Far Flight") |> to("convoy resolution") |> located(c(2, 6))
  expect_equal(convoy_lanes(game$clock$turn)$lane, c(2L, 3L, 6L))
  expect_equal(violation(fly_mission(game, "69 Sqn", "lane 5", "convoy reconnaissance", distance = 1)), "56.14")
  expect_no_error(fly_mission(game, "69 Sqn", "lane 6", "convoy reconnaissance", distance = 1))
  expect_false(convoy_reach(2, "Africa", plane_spec("Hurricane Mk. I", 1)$range, sandfront:::rally_legs("C2002")))
  expect_equal(violation(fly_mission(game, "33 Sqn", "lane 2", "CAP-D", distance = 1)), "37.11")
  expect_lt(plane_spec("Sea Gladiator", 1)$range, sandfront:::lane_distance(6, "Malta"))
  expect_equal(violation(fly_mission(game, "Hal Far Flight", "lane 6", "CAP-D", distance = 1)), "37.11")
})

test_that("56.16, 41.65: a convoy fires one flak point for each 1,000 tons in its lane (V110)", {
  game <- strict_air() |> add_planes("Blenheim Mk. IV", 12, "Luqa", squadron = "107 Sqn") |> aside("107 Sqn") |> to("convoy resolution")
  game$convoys <- dplyr::bind_rows(game$convoys, tibble::tibble(turn = game$clock$turn, lane = 2, tons = 9000, ammunition = 100, fuel = 100,
                                                                stores = 100, spotted = TRUE, lost_percent = 0, arrived = FALSE))
  fired <- fly_mission(game, "107 Sqn", "lane 2", "bomb") |> fire_flak("lane 2", "axis", rolls = c(56, 11))
  log <- game_log(fired)
  expect_match(log$text[log$case == "56.16"], "9 flak points")
  expect_match(tail(log$text[log$case == "46.3"], 1), "^9 flak points over lane 2")
  expect_equal(sum(fired$planes$count[fired$planes$squadron == "107 Sqn" & fired$planes$mission %in% "bomb"]), 12 - flak(9, "other", 12, c(56, 11))$destroyed - flak(9, "other", 12, c(56, 11))$aborted)
  expect_gt(flak(9, "other", 12, c(56, 11))$destroyed, 0)
})

test_that("30.25: a ship that bombarded spends the next two stages in Alexandria (V275)", {
  game <- strict_air() |> add_custom_unit("Foot", "Italian", "C2302", strength_of("s", 6, "Italian")) |> add_ship("Valiant", "BB", 6, 12, "Alexandria") |>
    to("fleet") |> sail("Valiant", "C2301", sea_hexes = 40) |> to("barrage") |> bombard_from_sea("Valiant", "Foot", roll = 33)
  home <- recall_ships(game)
  expect_equal(home$ships$hex, "Alexandria")
  expect_equal(tail(game_log(home)$case, 1), "30.25")
  second <- to(game, "fleet")
  expect_equal(second$clock$stage, 2)
  expect_equal(violation(sail(second, "Valiant", "C2302", sea_hexes = 40)), "30.25")
  expect_equal(violation(bombard_from_sea(to(second, "barrage"), "Valiant", "Foot", roll = 33)), "30.25")
  second <- sail(second, "Valiant", "Alexandria")
  third <- to(to(second, "barrage"), "fleet")
  expect_equal(third$clock$stage, 3)
  expect_equal(violation(sail(third, "Valiant", "C2301", sea_hexes = 40)), "30.25")
  later <- to(to(third, "barrage"), "fleet")
  expect_equal(c(later$clock$turn, later$clock$stage), c(2, 1))
  expect_no_error(sail(later, "Valiant", "C2301", sea_hexes = 40))
})

test_that("30.16, 30.25, F148: under reading B the two stages after a bombardment come on top of the stages in port", {
  game <- strict_air() |> add_custom_unit("Foot", "Italian", "C2302", strength_of("s", 6, "Italian")) |> add_ship("Valiant", "BB", 6, 12, "Alexandria") |>
    set_rulings(F148 = "B") |>
    to("fleet") |> sail("Valiant", "C2301", sea_hexes = 40) |> to("barrage") |> bombard_from_sea("Valiant", "Foot", roll = 33)
  step <- \(state) to(to(state, "barrage"), "fleet")
  later <- step(step(to(game, "fleet")))
  expect_equal(c(later$clock$turn, later$clock$stage), c(2, 1))
  expect_equal(violation(sail(later, "Valiant", "C2301", sea_hexes = 40)), "30.16")
  expect_equal(violation(sail(step(later), "Valiant", "C2301", sea_hexes = 40)), "30.16")
  expect_no_error(sail(step(step(later)), "Valiant", "C2301", sea_hexes = 40))
})

test_that("40.11, 40.16: a pilot's rating counts for his own plane only (V308)", {
  duel <- function(game) {
    game |> to("air assignment") |> fly_mission("33 Sqn", "C2006", "CAP-O") |> fly_mission("150a", "C2006", "CAP-D") |>
      to("air combat") |> fight_planes("33 Sqn", "150a", rolls = rep(26, 60))
  }
  plain <- strict_air() |> add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |> add_planes("C.R. 42 Falco", 9, "C2009", "Italian", "150a")
  rated <- assign_pilot(plain, "33 Sqn", 4)
  expect_equal(nrow(rated$pilots), 1)
  expect_equal(rated$pilots$rating, 4)
  even <- duel(plain)
  expect_equal(sum(even$planes$count[even$planes$squadron == "150a"]), 9)
  fought <- duel(rated)
  expect_equal(sum(fought$planes$count[fought$planes$squadron == "150a"]), 8)
  expect_equal(fought$pilots$flying, "C2006")
  expect_true(is.na(return_planes(fought)$pilots$flying))
})

test_that("45.66, 40.17: a rated pilot shot down is rolled for and waits three stages (V308)", {
  game <- strict_air() |> add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |> add_planes("C.R. 42 Falco", 9, "C2009", "Italian", "150a") |>
    assign_pilot("33 Sqn", 4) |> to("air assignment") |> fly_mission("33 Sqn", "C2006", "CAP-O") |> fly_mission("150a", "C2006", "CAP-D") |>
    to("air combat") |> fight_planes("33 Sqn", "150a", rolls = rep(11, 60))
  expect_true(game$pilots$down)
  expect_true("45.66" %in% game_log(game)$case)
  lost <- mark(game, "33 Sqn", "shot down")
  expect_gt(lost, 0)
  home <- to(game, "air maintenance") |> return_planes()
  alive <- recover_planes(home, "33 Sqn", rolls = rep(2, lost))
  expect_true(alive$pilots$alive)
  expect_false(alive$pilots$down)
  expect_equal(alive$pilots$grounded, sandfront:::stage_index(alive) + pilot_wait("recovered") - 1)
  dead <- recover_planes(home, "33 Sqn", rolls = rep(6, lost))
  expect_false(dead$pilots$alive)
})

test_that("41.91, 41.92: air_pin() tells what a unit pinned from the air may not do (V344)", {
  expect_false(air_pin(20, "A", "A")$may_leave_zoc)
  expect_true(air_pin(20, "A", "A")$may_move)
  expect_false(air_pin(20, "B", "A")$may_move)
  expect_false(air_pin(20, "B", "A")$may_leave_zoc)
  expect_true(air_pin(20, "B", "B")$may_move)
  expect_false(air_pin(20, "B", "B")$may_leave_zoc)
  expect_true(all(unlist(air_pin(20, "A", "B")[c("may_enter_zoc", "may_attack", "may_leave_zoc", "may_move")])))
  expect_equal(air_pin(25, "A", "A")$cpa, 12)
})

test_that("30.41, 30.42: the raid on Alexandria may be attempted from July 1941 (V279)", {
  july <- date_turn(1941, 7, 1)
  expect_true(chariot_raid_ok(turn = july, stage = 1, planned_turn = july - 3, planned_stage = 3))
  expect_false(chariot_raid_ok(turn = july - 1, stage = 3, planned_turn = july - 3, planned_stage = 2))
  game <- strict_air(turn = july - 3, stage = 3)
  expect_equal(tail(game_log(plan_chariot_raid(game))$case, 1), "30.42")
  expect_equal(violation(plan_chariot_raid(strict_air(turn = july - 3, stage = 2))), "30.41")
})

test_that("chart 30.46: the Axis spreads the damage of the raid over the ships (V279)", {
  game <- game_new(example_map(), turn = 45, stage = 1, air = TRUE, strict = FALSE) |>
    add_ship("Queen Elizabeth", "BB", 6, 12) |> add_ship("Valiant", "BB", 6, 12) |> plan_chariot_raid()
  game$clock$turn <- 47
  game$clock$step <- which(sequence_of_play(FALSE, TRUE)$stage == 2 & sequence_of_play(FALSE, TRUE)$key == "air missions")[1]
  expect_equal(chariot_raid(2, c(3, 3, 1)), 6)
  hit <- chariot_attack(game, roll = 2, dice = c(3, 3, 1), damage = c("Queen Elizabeth" = 3, Valiant = 3))
  expect_equal(hit$ships$current[match(c("Queen Elizabeth", "Valiant"), hit$ships$ship)], c(3, 3))
  expect_equal(violation(chariot_attack(game, roll = 2, dice = c(3, 3, 1), damage = c("Queen Elizabeth" = 4, Valiant = 3))), "30.44")
  expect_equal(violation(chariot_attack(game, roll = 2, dice = c(3, 3, 1), damage = c(Hood = 1))), "30.41")
})

flak_game <- function() {
  set.seed(1)
  strict_air() |> add_custom_unit("Flak", "German", "C2005", strength_of("Heavy (88mm Flak)", 4, "German")) |>
    add_planes("Blenheim Mk. IV", 12, "C2002", squadron = "45 Sqn") |> add_planes("167 Maryland", 12, "C2002", squadron = "55 Sqn") |>
    add_planes("Hurricane Mk. I", 6, "C2002", squadron = "33 Sqn") |> to("air assignment") |>
    fly_mission("55 Sqn", "C2005", "mine") |> fly_mission("45 Sqn", "C2005", "bomb", aim = "units") |> fly_mission("33 Sqn", "C2005", "CAP-O") |>
    to("flak")
}

test_that("46.0, 46.27: flak fires at the groups its owner names, in his order (V327)", {
  game <- flak_game()
  shots <- function(x) game_log(x)$text[game_log(x)$case == "46.3"]
  expect_length(shots(fire_flak(game, "C2005", "axis", rolls = rep(c(56, 11), 3))), 3)
  one <- fire_flak(game, "C2005", "axis", rolls = c(56, 11), groups = "day other bomb")
  expect_length(shots(one), 1)
  expect_match(shots(one), "day other bomb")
  expect_equal(sum(one$planes$count[one$planes$squadron == "55 Sqn"]), 12)
  two <- fire_flak(game, "C2005", "axis", rolls = rep(c(56, 11), 2), groups = c("day other mine", "day fighter"))
  expect_match(shots(two)[1], "mine")
  expect_match(shots(two)[2], "fighter")
  expect_equal(violation(fire_flak(game, "C2005", "axis", rolls = c(56, 11), groups = "day other reconnaissance")), "46.25")
})

test_that("chart 46.3 note, erratum 46.4: the density shift may count the group fired at (V332)", {
  game <- flak_game()
  expect_equal(flak(12, "other", 12, c(66, 11), overhead = 12)$destroyed, 2)
  expect_equal(flak(12, "other", 12, c(66, 11), overhead = 24)$destroyed, 3)
  down <- function(x) 12 - sum(x$planes$count[x$planes$squadron == "45 Sqn" & !x$planes$mission %in% "aborted"]) -
    sum(x$planes$count[x$planes$squadron == "45 Sqn" & x$planes$mission %in% "aborted"])
  by_hex <- fire_flak(game, "C2005", "axis", rolls = c(66, 11), groups = "day other bomb", density = "hex")
  by_group <- fire_flak(game, "C2005", "axis", rolls = c(66, 11), groups = "day other bomb", density = "group")
  expect_equal(down(by_hex), 3)
  expect_equal(down(by_group), 2)
})

test_that("38.35: the refit die takes the nation of the planes, whoever owns them (V354)", {
  game <- strict_air() |> add_planes("Bf. 109E", 10, "C2002", "Commonwealth", "RAF captured", refitted = 0, fuelled = 0) |>
    add_custom_unit("RAF captured", "Commonwealth", "C2002", category = "sgsu") |> to("air maintenance") |> ready_planes("RAF captured", roll = 1)
  expect_equal(game$planes$refitted, refit_squadron(10, "German", FALSE, 1))
  expect_lt(refit_squadron(10, "German", FALSE, 1), refit_squadron(10, "Commonwealth", FALSE, 1))
})

test_that("38.32: strategic missions return and refit in the strategic maintenance phase (V587)", {
  game <- strict_air() |> add_planes("167 Maryland", 6, "Luqa", squadron = "69 Sqn") |> add_planes("Hurricane Mk. I", 6, "C2002", squadron = "33 Sqn") |>
    add_custom_unit("33 Sqn", "Commonwealth", "C2002", category = "sgsu") |> aside("69 Sqn") |> to("convoy resolution") |> fly_mission("69 Sqn", "lane 2", "convoy reconnaissance") |>
    to("air assignment") |> fly_mission("33 Sqn", "C2004", "CAP-O") |> to("air maintenance") |> return_planes()
  expect_equal(game$planes$mission[game$planes$squadron == "69 Sqn"], "convoy reconnaissance")
  expect_true(is.na(game$planes$mission[game$planes$squadron == "33 Sqn"]))
  expect_no_error(ready_planes(game, "33 Sqn", roll = 1))
  early <- game
  early$planes$mission[early$planes$squadron == "69 Sqn"] <- NA
  expect_equal(violation(ready_planes(early, "69 Sqn", roll = 1)), "38.32")
  late <- to(game, "strategic maintenance") |> return_planes()
  expect_true(all(is.na(late$planes$mission)))
  expect_no_error(ready_planes(late, "69 Sqn", roll = 1))
  expect_equal(violation(ready_planes(late, "33 Sqn", roll = 1)), "38.32")
})

test_that("38.37: a sandstorm undoes a fifth of the refits, and nothing without the air game (V355)", {
  game <- strict_air() |> add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn")
  game$weather <- list(kind = "sandstorm", sections = LETTERS[1:5])
  expect_equal(storm_refits(game)$planes$refitted, 12 - sandstorm_refits(12))
  bare <- game_new(example_map(), air = FALSE, strict = TRUE)
  bare$weather <- game$weather
  expect_identical(storm_refits(bare), bare)
})

test_that("33.0 II.A, 41.0, 39.16: squadrons are set aside for strategic missions before the roll for Malta", {
  game <- strict_air() |> add_planes("Ju. 88D", 12, "Sicily", "German", "KG 30") |> add_planes("Ju. 88D", 12, "C2009", "German", "LG 1") |> to("air planning")
  kept <- designate_strategic(game, "KG 30")
  rolled <- malta_raid(kept, 3, roll = 7)
  expect_equal(violation(designate_strategic(rolled, "LG 1")), "33.0")
  expect_equal(violation(rolled |> to("malta raid") |> fly_mission("LG 1", "Luqa", "bomb", distance = 20)), "41.0")
  expect_no_error(rolled |> to("malta raid") |> fly_mission("KG 30", "Luqa", "bomb", distance = 20))
  expect_equal(violation(to(kept, "air assignment") |> fly_mission("KG 30", "C2004", "bomb")), "39.16")
})

test_that("44.23, 44.25, 44.41: the raid reads its scenario and its planes from the game", {
  game <- strict_air() |> add_planes("Ju. 88D", 12, "Sicily", "German", "KG 30") |> add_planes("Ju. 88D", 9, "C2009", "German", "LG 1") |> to("air planning")
  expect_equal(violation(malta_raid(game, 3, c("Ju. 88D" = 13), roll = 7)), "44.25")
  expect_equal(malta_raid(game, 3, roll = 7)$planes, malta_raid(game, 3, c("Ju. 88D" = 12), roll = 7)$planes)
  game$options$scenario <- "The Last Chance"
  expect_equal(violation(malta_raid(game, 3, roll = 7)), "44.23")
})

test_that("29.0: a storm of the last operations stage does not ground the strategic missions", {
  game <- strict_air() |> add_planes("Blenheim Mk. IV", 6, "C2002", squadron = "69 Sqn") |> aside("69 Sqn") |> to("convoy resolution") |> located(6)
  game$weather <- list(kind = "sandstorm", sections = LETTERS[1:5])
  expect_true(weather_at(game$weather, "C2002") == "sandstorm")
  expect_no_error(fly_mission(game, "69 Sqn", "lane 6", "bomb", distance = 1))
})

test_that("7.11, 7.16: the order of a stage is chosen once, for one of the two sides", {
  game <- strict_air() |> to("declaration")
  expect_equal(violation(choose_player_a(game, "allied")), "7.16")
  expect_equal(violation(choose_player_a(game, "axis") |> choose_player_a("commonwealth")), "7.11")
})

test_that("30.18, 30.36: the trip to or from Valletta takes the stage, and a crippled ship waits for more than half its guns", {
  game <- strict_air() |> add_ship("Valiant", "BB", 6, 12, "Valletta") |> add_ship("Warspite", "BB", 6, 12, "Alexandria") |> to("fleet")
  expect_true(ship_may_sail(6, 3))
  expect_false(ship_may_sail(6, 3, mending = TRUE))
  expect_true(local({
    local_rulings(list(F131 = "B"))
    ship_may_sail(6, 3, mending = TRUE)
  }))
  expect_true(ship_may_sail(6, 4, mending = TRUE))
  expect_equal(violation(sail(game, "Valiant", "Alexandria") |> sail("Valiant", "C2305")), "30.18")
  home <- sail(game, "Warspite", "C2305") |> sail("Warspite", "Alexandria")
  expect_equal(violation(sail(home, "Warspite", "Valletta")), "30.18")
  hit <- sandfront:::hit_ship(game, "Warspite", 4)
  expect_equal(sandfront:::get_mark(hit, "Warspite", "below half"), 1)
  expect_equal(sandfront:::get_mark(sandfront:::hit_ship(game, "Valiant", 3), "Valiant", "below half"), 0)
})

test_that("33.0 II.A, 41.0: the automatic player sets squadrons aside for either side", {
  game <- strict_air() |> add_planes("Ju. 88D", 12, "Sicily", "German", "KG 30") |> add_planes("Ju. 88D", 12, "Italy", "German", "KG 26") |>
    add_planes("Wellington Mk. I", 12, "Luqa", squadron = "37 Sqn") |> add_planes("Hurricane Mk. I", 12, "Luqa", squadron = "261 Sqn") |> to("air planning")
  axis <- random_orders$designate_strategic(game, "axis")
  commonwealth <- random_orders$designate_strategic(game, "commonwealth")
  expect_length(axis, 1)
  expect_length(commonwealth, 1)
  expect_match(paste(unlist(axis), collapse = " "), "KG 30.*KG 26|KG 26.*KG 30")
  expect_match(paste(unlist(commonwealth), collapse = " "), "37 Sqn.*261 Sqn|261 Sqn.*37 Sqn")
})
