foot <- function(n = 6, code = "m", nation = "Commonwealth") strength_of(code, n, nation)
case_of <- function(expr) expect_error(expr, class = "rule_violation")$case
log_cases <- function(state) game_log(state, Inf)$case
free_game <- function(...) game_new(example_map(), strict = FALSE, ...)

test_that("3.4 C, 32.10: emplaced guns have a CPA of 0, never move and fire at ships with their full points", {
  game <- free_game() |>
    add_units(c(700, 717), "C2102") |>
    edit_unit(700, medium = 10)
  expect_equal(unit_cpa(game, 700), 0)
  expect_equal(unit_cpa(game, 717), 0)
  expect_error(move_unit(game, 700, c("C2102", "C2103")), class = "rule_violation")
  expect_equal(case_of(move_unit(game, 717, c("C2102", "C2103"))), "3.4")
  expect_equal(stack_points(game, "C2102"), sum(game$units$stacking))
})

test_that("15.4, 50.2: machine gun and heavy weapons units are known by the symbol on the counter", {
  marked <- which(order_of_battle$symbol %in% c("mg", "motmg", "hw", "mothw", "abnhw"))
  expect_length(marked, 54)
  game <- free_game() |> add_units(marked, "C2102")
  expect_true(all(heavy_infantry(game, marked)))
  expect_false(heavy_infantry(add_units(free_game(), 15, "C2102"), 15))
})

test_that("21.14: armored cars and recce vehicles of the Commonwealth shift the breakdown column", {
  bar <- function(name) unit_strength(order_of_battle$unit_id[match(name, order_of_battle$name)])$bar
  expect_equal(bar("Kings Dragoon Guards"), -1)
  expect_equal(bar("11th Hussars"), -1)
})

assault <- function(logistics, ammunition = 0, ...) {
  game <- free_game(logistics = logistics) |>
    add_custom_unit("Att", "Commonwealth", "C1808", foot(8), stacking = 2) |>
    add_custom_unit("Def", "Italian", "C1809", foot(6, "s", "Italian"), stacking = 1)
  game <- if (logistics) {
    add_dump(game, "C1808", "commonwealth", 1000, 1000, 100, 100) |> add_dump("C1809", "axis", ammunition, 0, 0, 0)
  } else add_supply_unit(game, "C1808", "commonwealth")
  assault_hex(game, "Att", "C1809", attacker_roll = 33, defender_roll = 33, morale_rolls = c(33, 33), ...)
}

test_that("50.15: a defender with too little ammunition fights with what there is", {
  short <- assault(TRUE, 2)
  expect_true("50.15" %in% log_cases(short))
  expect_true("15.79" %in% log_cases(short))
  expect_equal(stock(short, "C1809", "axis")$ammunition, 0)
  expect_false("50.15" %in% log_cases(assault(TRUE, 100)))
})

test_that("15.15, 32.21: a hex without ammunition surrenders, with abstract supply as well", {
  expect_true("15.15" %in% log_cases(assault(TRUE, 0)))
  taken <- assault(FALSE)
  expect_true("15.15" %in% log_cases(taken))
  expect_false(taken$units$active[taken$units$name == "Def"])
})

test_that("15.15, 15.21, 15.29: units with no close assault points to commit make no one surrender", {
  game <- free_game(logistics = FALSE) |>
    add_custom_unit("Att", "Commonwealth", "C1808", strength_of("Scorpion", 4, "Commonwealth"), stacking = 1) |>
    add_custom_unit("Def", "Italian", "C1809", foot(6, "s", "Italian"), stacking = 1) |>
    add_supply_unit("C1808", "commonwealth")
  expect_equal(case_of(close_assault(game, "Att", "C1809", attacker_roll = 33, defender_roll = 33, morale_rolls = c(33, 33))), "15.29")
  expect_true(game$units$active[game$units$name == "Def"])
})

test_that("50.12 erratum: units without ammunition surrender under anti-armor fire", {
  fire <- function(ammunition) {
    free_game(logistics = TRUE) |>
      add_custom_unit("Gun", "Commonwealth", "C1808", strength_of("Matilda Mk.II", 6)) |>
      add_custom_unit("Pz", "German", "C1809", strength_of("Pz III H", 6)) |>
      add_dump("C1808", "commonwealth", ammunition = 1000, fuel = 1000, stores = 100, water = 100) |>
      add_dump("C1809", "axis", ammunition = ammunition, fuel = 0, stores = 0, water = 0) |>
      fire_anti_armor("Gun", "C1809", roll = 11)
  }
  expect_false(fire(0)$units$active[2])
  expect_true("50.12" %in% log_cases(fire(0)))
  expect_true(fire(100)$units$active[2])
})

test_that("50.12: a unit without ammunition does not enter an enemy zone of control", {
  game <- free_game(logistics = TRUE) |>
    add_custom_unit("Foot", "Commonwealth", "C2102", foot(6), stacking = 1) |>
    add_custom_unit("Foe", "German", "C2104", foot(8, "k", "German"), stacking = 2) |>
    add_dump("C2104", "axis", ammunition = 100, fuel = 0, stores = 0, water = 0)
  expect_equal(case_of(move_unit(game, "Foot", c("C2102", "C2103"))), "50.12")
  armed <- add_dump(game, "C2103", "commonwealth", ammunition = 10, fuel = 0, stores = 0, water = 0)
  expect_no_error(move_unit(armed, "Foot", c("C2102", "C2103")))
})

test_that("15.29, 15.82: a surrounded defender that commits nothing loses a tenth for each hex", {
  game <- free_game() |>
    add_custom_unit("Att", "Commonwealth", "C1809", foot(8), stacking = 2) |>
    add_custom_unit("Def", "Italian", "C1810", foot(6, "s", "Italian"), stacking = 1) |>
    add_custom_unit("B", "Commonwealth", "C1909", foot(8), stacking = 2) |>
    add_custom_unit("C", "Commonwealth", "C1910", foot(8), stacking = 2)
  held <- assault_hex(game, "Att", "C1810", defender_toe = 0, morale_rolls = c(33, 33))
  expect_lt(sum(held$strength$toe[held$strength$unit_id == held$units$unit_id[2]]), 6)
})

mixed <- function(from) {
  game <- free_game() |>
    add_custom_unit("Foot", "Commonwealth", from, foot(6), stacking = 5) |>
    add_custom_unit("Tanks", "Commonwealth", from, strength_of("Matilda Mk.II", 6), stacking = 1)
  set_units(game, game$units$unit_id[2], attached_to = game$units$unit_id[1])
}

test_that("8.42, 21.23: the vehicles of a formation on foot climb no escarpment and collect breakdown points (F205)", {
  expect_error(move_unit(mixed("C2208"), "Foot", c("C2208", "C2207")), class = "rule_violation")
  moved <- move_unit(mixed("C2102"), "Foot", c("C2102", "C2103", "C2104"))
  expect_gt(moved$units$bp[2], 0)
  alone <- free_game() |> add_custom_unit("Foot", "Commonwealth", "C2208", foot(6), stacking = 1)
  expect_no_error(move_unit(alone, "Foot", c("C2208", "C2207")))
  dear <- moved$units$cp_spent[1]
  cheap <- move_unit(set_rulings(mixed("C2102"), F205 = "B"), "Foot", c("C2102", "C2103", "C2104"))$units$cp_spent[1]
  expect_gte(dear, cheap)
})

test_that("8.53: a headquarters with attached battalions does not keep others from reacting", {
  game <- free_game() |>
    add_custom_unit("Mover", "Commonwealth", "C2104", strength_of("Matilda Mk.II", 6)) |>
    add_custom_unit("HQ", "German", "C2103", strength_of("Pz III H", 8), stacking = 2) |>
    add_custom_unit("PzA", "German", "C2103", strength_of("Pz III H", 8), stacking = 1) |>
    add_custom_unit("PzB", "German", "C2103", strength_of("Pz III H", 8), stacking = 1)
  ids <- game$units$unit_id
  game <- set_units(game, ids[3:4], attached_to = ids[2])
  expect_equal(react(game, "Mover", "C2105", "HQ")$units$hex[1], "C2105")
})

test_that("28.15, F132: prisoners cost one stores point for every five or part of five", {
  expect_equal(prisoner_care(c(3, 5, 12))$stores, c(1, 1, 3))
})

test_that("32.66: the second westernmost complete division gives the bomb points", {
  game <- game_new(printed_map(), turn = 10, strict = FALSE) |>
    add_custom_unit("West", "Commonwealth", "B2001", foot(8), stacking = 5)
  game$convoys <- dplyr::bind_rows(game$convoys, tibble::tibble(turn = 10, lane = 3, tons = 0, ammunition = 0, fuel = 0, stores = 0,
                                                                 spotted = FALSE, lost_percent = 0, arrived = FALSE))
  expect_match(tail(game_log(attack_abstract_convoy(game, 3, dice = 33))$text, 1), " 0 bomb points")
  both <- add_custom_unit(game, "East", "Commonwealth", "D2001", foot(8), stacking = 5)
  expect_match(tail(game_log(attack_abstract_convoy(both, 3, dice = 33))$text, 1), paste0(" ", abstract_convoy_bombs(3, "D2001"), " bomb points"))
})

test_that("4.46: units are rebuilt to the maximum of their chart line, American tanks to nine", {
  short <- which(order_of_battle$name == "2nd Bn, 1 Arty Rgppmnto")
  game <- add_units(free_game(), short, "C2102")
  expect_equal(game$units$max_toe, 4)
  tanks <- function(toe) {
    free_game() |>
      add_units(15, "C2102") |>
      add_custom_unit("Spares", "Commonwealth", "C2102", strength_of("Stuart M3", 5), category = "replacement", stacking = 0) |>
      edit_unit("Spares", training = 9) |>
      (\(g) { g$strength <- g$strength[g$strength$unit_id != 15 | !duplicated(g$strength$unit_id), ]; g$strength$model[g$strength$unit_id == 15] <- "Stuart M3"; g$strength$toe[g$strength$unit_id == 15] <- toe; g })()
  }
  expect_no_error(absorb_replacements(tanks(8), 15, "Spares", 1))
  expect_equal(case_of(absorb_replacements(tanks(9), 15, "Spares", 1)), "4.46")
})

test_that("4.46: a unit takes the weapons that its line of the chart lists, and no more points of each", {
  add <- function(name, weapon, points, toe = 0) {
    id <- order_of_battle$unit_id[match(name, order_of_battle$name)]
    nation <- order_of_battle$nation[id]
    game <- free_game() |>
      add_units(id, "C2102") |>
      add_custom_unit("Spares", nation, "C2102", strength_of(weapon, 12), category = "replacement", stacking = 0) |>
      edit_unit("Spares", training = 9)
    game$strength$toe[game$strength$unit_id == id] <- toe
    absorb_replacements(game, id, "Spares", points)
  }
  expect_no_error(add("73rd Anti-tank Regt", "2-pounder", 8))
  expect_equal(case_of(add("73rd Anti-tank Regt", "2-pounder", 9)), "4.46")
  expect_no_error(add("73rd Anti-tank Regt", "25-pounder Gun", 3))
  expect_equal(case_of(add("73rd Anti-tank Regt", "25-pounder Gun", 4)), "4.46")
  expect_no_error(add("613 Flak Bn", "Light (20mm and 37mm Flak)", 3))
  expect_equal(case_of(add("613 Flak Bn", "Light (20mm and 37mm Flak)", 4)), "4.46")
  expect_equal(case_of(add("613 Flak Bn", "Heavy (88mm Flak)", 1)), "4.46")
  expect_no_error(add("I Bn (Kroh)", "7.5cm (IG18) Light Infantry Gun", 1))
  expect_equal(case_of(add("I Bn (Kroh)", "7.5cm (IG18) Light Infantry Gun", 2)), "4.46")
  expect_equal(case_of(add("I Bn (Kroh)", "5cm Pak 38", 1)), "4.46")
})

depot <- function(unit, points, toe = 2, class = "m", training = 9) {
  game <- free_game() |>
    add_units(unit, "C2102") |>
    add_custom_unit("Drafts", "Commonwealth", "C2102", foot(points), category = "replacement", stacking = 0) |>
    edit_unit("Drafts", training = training)
  game$strength$toe[game$strength$unit_id == unit] <- toe
  game
}

test_that("20.3: machine gun units take two infantry points for each strength point, heavy weapons one and a gun", {
  guns <- order_of_battle$unit_id[match("2nd Cheshire MG Bn", order_of_battle$name)]
  after <- absorb_replacements(depot(guns, 2, toe = 1), guns, "Drafts", 1)
  expect_equal(sum(after$strength$toe[after$strength$unit_id == guns]), 2)
  expect_false(after$units$active[after$units$name == "Drafts"])
  expect_equal(case_of(absorb_replacements(depot(guns, 1, toe = 1), guns, "Drafts", 1)), "20.3")
  heavy <- order_of_battle$unit_id[match("III/136 Heavy Wpns Bn", order_of_battle$name)]
  game <- depot(heavy, 2, toe = 1) |>
    add_custom_unit("Pieces", "Italian", "C2102", strength_of("105/28 Gun", 2), category = "replacement", stacking = 0) |>
    edit_unit("Pieces", training = 9)
  expect_equal(case_of(absorb_replacements(game, heavy, "Drafts", 1)), "20.3")
  built <- absorb_replacements(game, heavy, "Drafts", 1, guns = "Pieces")
  expect_equal(sum(built$strength$toe[built$strength$unit_id == heavy]), 2)
  expect_equal(built$strength$toe[built$strength$model == "105/28 Gun"], 1)
})

test_that("20.77: Commonwealth infantry rated 1/2 is upgraded from July 1942, all points at once", {
  rifles <- order_of_battle$unit_id[match("1st KRRC", order_of_battle$name)]
  game <- depot(rifles, 6, toe = 5)
  expect_equal(case_of(upgrade_infantry_unit(game, rifles, "Drafts")), "20.77")
  game$clock$turn <- 87
  done <- upgrade_infantry_unit(game, rifles, "Drafts")
  mine <- done$strength[done$strength$unit_id == rifles, ]
  expect_equal(c(mine$close_assault_attack, mine$close_assault_defense, mine$toe), c(2, 2, 5))
  expect_equal(done$strength$toe[done$strength$unit_id != rifles], 1)
  few <- depot(rifles, 4, toe = 5)
  few$clock$turn <- 87
  expect_equal(case_of(upgrade_infantry_unit(few, rifles, "Drafts")), "20.77")
  expect_equal(case_of(upgrade_infantry_unit(done, rifles, "Drafts")), "20.77")
})

brigade <- function(hex = "E1730") {
  free_game(turn = 23, stage = 3) |>
    add_units(14:16, hex) |>
    edit_unit("1st Armored Bde HQ", heavy = 20)
}

test_that("20.81 to 20.84: a formation of the schedule leaves with its transport and comes back", {
  gone <- withdraw_formations(brigade())
  expect_false(any(gone$units$active))
  expect_true(all(c("20.84", "20.81") %in% log_cases(gone)))
  gone$clock[c("turn", "stage")] <- list(31, 1)
  back <- return_formations(gone)
  expect_true(all(back$units$active))
  expect_equal(back$units$heavy, c(20, 0, 0))
  expect_equal(sum(back$strength$toe), sum(brigade()$strength$toe))
})

test_that("20.85: a similar unit at 75% goes in place of one below it, and comes back for it", {
  game <- brigade() |> add_units(4, "E1730")
  weak <- game$units$name[2]
  game$strength$toe[game$strength$unit_id == 15] <- 1
  expect_equal(case_of(withdraw_formations(game, substitutes = setNames("10th Royal Hussars", "1st Armored Bde HQ"))), "20.85")
  expect_equal(case_of(withdraw_formations(brigade(), substitutes = setNames(16, 15))), "20.85")
  gone <- withdraw_formations(game, substitutes = setNames("10th Royal Hussars", weak))
  expect_true("20.85" %in% log_cases(gone))
  expect_equal(gone$units$name[gone$units$active], weak)
  gone$clock[c("turn", "stage")] <- list(31, 1)
  back <- return_formations(gone)
  expect_true(all(back$units$active))
  expect_equal(sum(back$strength$toe[back$strength$unit_id == 15]), 2)
})

test_that("20.82, 20.83, 20.85: a formation that is away or below 75% is eliminated and does not return", {
  away <- withdraw_formations(brigade("C2102"))
  expect_true("20.83" %in% log_cases(away))
  weak <- brigade()
  weak$strength$toe[weak$strength$unit_id == 15] <- 1
  weak <- withdraw_formations(weak)
  expect_true("20.83" %in% log_cases(weak))
  weak$clock[c("turn", "stage")] <- list(31, 1)
  expect_false(any(return_formations(weak)$units$active))
})

test_that("20.83: advance() withdraws what the player left at the end of the stage", {
  game <- game_new(example_map(), turn = 23, stage = 3) |> add_units(14:16, "E1730")
  game$clock$player_a <- "axis"
  game$clock$step <- which(sequence_of_play()$key == "stage end" & sequence_of_play()$stage == 3)[1]
  expect_false(any(advance(game)$units$active))
})

test_that("19.63: an eliminated headquarters returns for two infantry points while half of its units are left", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Bde HQ", "Commonwealth", "C2002", category = "headquarters", stacking = 2) |>
    add_custom_unit("1 Bn", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("2 Bn", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Drafts", "Commonwealth", "C2003", strength_of("m", 3, "Commonwealth"), category = "replacement", stacking = 0) |>
    edit_unit("Drafts", training = 3)
  hq <- game$units$unit_id[1]
  game <- edit_unit(game, c("1 Bn", "2 Bn"), assigned_to = hq)
  expect_equal(case_of(rebuild_headquarters(game, hq, "Drafts")), "19.63")
  lost <- edit_unit(game, "Bde HQ", active = FALSE)
  back <- rebuild_headquarters(edit_unit(lost, "1 Bn", active = FALSE), hq, "Drafts")
  expect_true(back$units$active[1])
  expect_equal(back$units$hex[1], "C2003")
  expect_equal(sum(back$strength$toe[back$strength$unit_id == game$units$unit_id[4]]), 1)
  expect_equal(case_of(rebuild_headquarters(edit_unit(lost, c("1 Bn", "2 Bn"), active = FALSE), hq, "Drafts")), "19.63")
})

test_that("21.41: half of the breakdowns stay where the unit began to move near a large enemy unit", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Panzer", "German", "C2106", strength_of("Pz III H", 6)) |>
    add_custom_unit("Bde", "Commonwealth", "C2108", strength_of("m", 12, "Commonwealth"), stacking = 3)
  away <- move_unit(game, "Panzer", c("C2106", "C2105", "C2104"))
  away$units$bp[1] <- 40
  broken <- check_breakdowns(away, "Panzer", rolls = 66)$vehicles
  expect_setequal(broken$hex, c("C2106", "C2104"))
  expect_gte(broken$toe[broken$hex == "C2106"], sum(broken$toe) / 2)
  game$units$stacking[2] <- 1
  far <- move_unit(game, "Panzer", c("C2106", "C2105", "C2104"))
  far$units$bp[1] <- 40
  expect_equal(unique(check_breakdowns(far, "Panzer", rolls = 66)$vehicles$hex), "C2104")
})

test_that("20.82, 64.75: withdraw_unit() tests a headquarters together with the units attached to it", {
  whole <- brigade()
  whole$units$attached_to[whole$units$unit_id %in% 15:16] <- 14
  expect_match(tail(game_log(withdraw_unit(whole, "1st Armored Bde HQ"))$text, 1), "is withdrawn")
  weak <- whole
  weak$strength$toe[weak$strength$unit_id %in% 15:16] <- 1
  expect_match(tail(game_log(withdraw_unit(weak, "1st Armored Bde HQ"))$text, 1), "is eliminated")
  expect_equal(case_of(withdraw_unit(weak, "1st Armored Bde HQ", voluntary = TRUE)), "64.75")
})
