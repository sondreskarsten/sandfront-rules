raider_game <- function(...) {
  game_new(example_map(), strict = FALSE, ...) |>
    add_custom_unit("Cars", "Commonwealth", "C2003", strength_of("Stuart M3", 6), category = "recce") |>
    form_raiders("Cars", "LRDG")
}

test_that("27.16: a raider lost in game-turn 55 is formed again in game-turn 59", {
  expect_equal(raider_return_turn(55), 59)
  game <- raider_game(turn = 55)
  lost <- raid_hex(game |> add_custom_unit("Bombers", "German", "C2004", category = "truck", trucks = c(0, 4, 0)), "LRDG 1", "C2004", "convoy",
                   roll = 3, replacements = "all")
  expect_false(unit_of(lost, "LRDG 1")$active)
  second <- form_raiders(lost, "Cars", "LRDG")
  expect_true(unit_of(second, "LRDG 2")$active)
  expect_error(form_raiders(second, "Cars", "LRDG"), class = "rule_violation")
  second$clock$turn <- 59
  expect_error(form_raiders(second, "Cars", "LRDG"), class = "rule_violation")
  second$clock$step <- which(sequence_of_play()$key == "reorganization" & sequence_of_play()$stage == 2)[1]
  back <- form_raiders(second, "Cars", "LRDG")
  expect_true(unit_of(back, "LRDG 1")$active)
  expect_equal(sum(back$units$name == "LRDG 1"), 1)
})

test_that("27.91, 27.92, 27.93: chart cells", {
  expect_equal(charts[["27.93"]]$rows[[6]][[2]], 50)
  expect_equal(raid_sas(1), 0)
  expect_equal(raid_sas(5), 0.33)
  expect_equal(charts[["27.92"]]$results[["12"]], "rommel_removed")
  expect_equal(raid_rommel(2)$axis_initiative_3_turns, 2)
  expect_true(raid_rommel(12)$rommel_removed)
  expect_true(raid_rommel(9)$raider_lost)
  expect_false(raid_rommel(9, defenders = FALSE)$raider_lost)
  expect_false(raid_rommel(7)$raider_lost)
  expect_match(charts[["27.91"]]$rows[[1]][[2]], "destroyed")
})

test_that("27.11, 27.12, 27.13, 27.14, 27.15: forming the Long Range Desert Group", {
  game <- raider_game()
  expect_equal(sum(strength_in(game, find_unit(game, "Cars"))$toe), 5)
  expect_equal(unit_of(game, "LRDG 1")$stacking, 0)
  expect_equal(unit_of(game, "Cars")$cp_spent, 0)
  expect_equal(unit_cpa(game, "LRDG 1"), 50)
  expect_true("27.13" %in% game$log$case)
  two <- form_raiders(game, "Cars", "LRDG")
  expect_error(form_raiders(two, "Cars", "LRDG"), class = "rule_violation")
  green <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Cars", "Commonwealth", "C2003", strength_of("Stuart M3", 6), category = "recce", basic_morale = 2) |>
    edit_unit("Cars", morale = 0)
  expect_error(form_raiders(green, "Cars", "LRDG"), class = "rule_violation")
  tanks <- game_new(example_map(), strict = FALSE) |> add_custom_unit("Tanks", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 4))
  expect_error(form_raiders(tanks, "Tanks", "LRDG"), class = "rule_violation")
  values <- raider_values()
  expect_equal(c(values$cpa, values$stacking, values$forming_cp), c(50, 0, 0))
  expect_false(values$zone_of_control)
  expect_false(values$breaks_down)
})

test_that("27.2: one Almasy unit, from German points only", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Aufkl", "German", "C2003", strength_of("Pz II", 6), category = "recce") |>
    add_custom_unit("Bersaglieri", "Italian", "C2003", strength_of("L 6/40", 6), category = "recce")
  expect_error(form_raiders(game, "Bersaglieri", "Almasy"), class = "rule_violation")
  one <- form_raiders(game, "Aufkl", "Almasy")
  expect_true(unit_of(one, "Almasy 1")$active)
  expect_error(form_raiders(one, "Aufkl", "Almasy"), class = "rule_violation")
  expect_equal(raider_limits("Almasy")$max_units, 1)
})

test_that("27.32, 27.37, 27.42: a raider moves out of sight, within 50 points, around enemy units", {
  game <- raider_game() |> add_custom_unit("Foot", "Italian", "C2006", strength_of("s", 6, "Italian"))
  moved <- move_raider(game, "LRDG 1", c("C2004", "C2005"))
  expect_equal(unit_of(moved, "LRDG 1")$hex, "C2005")
  expect_equal(get_mark(moved, find_unit(moved, "LRDG 1"), "on map"), 0)
  expect_true("27.32" %in% moved$log$case)
  expect_error(move_raider(game, "LRDG 1", c("C2004", "C2005", "C2006")), class = "rule_violation")
  spent <- edit_unit(game, "LRDG 1", cp_spent = 49.5)
  expect_error(move_raider(spent, "LRDG 1", c("C2004", "C2005")), class = "rule_violation")
  expect_error(move_raider(game, "Cars", "C2004"), class = "rule_violation")
})

test_that("27.34, 27.41, 27.43: a raider that enters an enemy zone of control is spotted on a 6", {
  game <- raider_game() |> add_custom_unit("Panzer", "German", "C2006", strength_of("Pz III H", 12), stacking = 2)
  through <- move_raider(game, "LRDG 1", c("C2104", "C2105", "C2106"), rolls = c(3, 5, 5))
  expect_true(unit_of(through, "LRDG 1")$active)
  expect_equal(unit_of(through, "LRDG 1")$hex, "C2106")
  caught <- move_raider(game, "LRDG 1", c("C2104", "C2105", "C2106"), rolls = c(6, 1, 1))
  expect_false(unit_of(caught, "LRDG 1")$active)
  expect_true("27.43" %in% caught$log$case)
  expect_true(raider_spotted(6))
  expect_false(raider_spotted(5))
})

test_that("27.44: an enemy unit pays a point to try to spot, once in a stage", {
  game <- raider_game() |> add_custom_unit("Panzer", "German", "C2003", strength_of("Pz III H", 5))
  miss <- spot_raider(game, "Panzer", "LRDG 1", roll = 3)
  expect_equal(unit_of(miss, "Panzer")$cp_spent, 1)
  expect_true(unit_of(miss, "LRDG 1")$active)
  expect_true("27.44" %in% miss$log$case)
  expect_error(spot_raider(miss, "Panzer", "LRDG 1", roll = 6), class = "rule_violation")
  hit <- spot_raider(game, "Panzer", "LRDG 1", roll = 6)
  expect_false(unit_of(hit, "LRDG 1")$active)
  expect_true(spotting_allowed(FALSE, 1))
  expect_false(spotting_allowed(TRUE, 5))
})

test_that("27.35: the weekly draw of a raider", {
  expect_true(raider_supply_ok(1, 2))
  expect_false(raider_supply_ok(1, 1))
  game <- raider_game(logistics = TRUE)
  expect_equal(unit_of(move_raider(game, "LRDG 1", "C2004"), "LRDG 1")$hex, "C2004")
  waits <- set_mark(game, unit_of(game, "LRDG 1")$unit_id, "raider waits", 1, until = "game")
  expect_error(move_raider(waits, "LRDG 1", "C2004"), class = "rule_violation")
  spring <- waits
  spring$map$hexes$place[spring$map$hexes$hex == "C2003"] <- "bir"
  drunk <- supply_raider(spring, "LRDG 1")
  id <- unit_of(game, "LRDG 1")$unit_id
  expect_equal(c(get_mark(drunk, id, "raider water"), get_mark(drunk, id, "raider waits")), c(1, 1))
  fed <- add_dump(waits, "C2003", "commonwealth", ammunition = 3, fuel = 5) |> supply_raider("LRDG 1")
  expect_equal(unit_of(move_raider(fed, "LRDG 1", "C2004"), "LRDG 1")$hex, "C2004")
  expect_error(supply_raider(game, "LRDG 1"), class = "rule_violation")
  short <- add_dump(game, "C2003", "commonwealth", ammunition = 1, fuel = 1)
  expect_error(supply_raider(short, "LRDG 1"), class = "rule_violation")
  fed <- add_dump(game, "C2003", "commonwealth", ammunition = 3, fuel = 5, water = 2) |> supply_raider("LRDG 1")
  expect_equal(c(stock(fed, "C2003")$ammunition, stock(fed, "C2003")$fuel), c(2, 3))
  expect_true("27.35" %in% fed$log$case)
  expect_equal(unit_of(move_raider(fed, "LRDG 1", "C2004"), "LRDG 1")$hex, "C2004")
  again <- supply_raider(fed, "LRDG 1")
  expect_equal(stock(again, "C2003")$fuel, 3)
})

test_that("27.35: a raider without water at the end of the game-turn is eliminated", {
  game <- raider_game() |> form_raiders("Cars", "LRDG") |> edit_unit("LRDG 2", hex = "C1808")
  dry <- advance_to(game, "turn end")
  expect_true(unit_of(dry, "LRDG 1")$active)
  game$options$logistics <- TRUE
  game <- add_dump(game, "C1808", "commonwealth", ammunition = 5, fuel = 5, water = 5)
  after <- supply_raider(game, "LRDG 2") |> advance_to("turn end")
  expect_false(unit_of(after, "LRDG 1")$active)
  expect_true(unit_of(after, "LRDG 2")$active)
  second <- unit_of(after, "LRDG 2")$unit_id
  expect_equal(get_mark(after, second, "raider waits"), 0)
  spring <- set_mark(game, second, "raider water", 1, until = "turn") |> advance_to("turn end")
  expect_equal(get_mark(spring, second, "raider waits"), 1)
})

test_that("27.52: a pipeline goes on 1 to 4, once in a stage", {
  expect_true(raid("pipeline", 4)$success)
  expect_false(raid("pipeline", 5)$success)
  game <- raider_game()
  expect_error(raid_hex(game, "LRDG 1", "C2004", "pipeline", roll = 4), class = "rule_violation")
  game$works <- tibble::tibble(hex = c("C2004", "C2005"), kind = "pipeline", level = 1, max_level = 1, side = "axis")
  blown <- raid_hex(game, "LRDG 1", "C2004", "pipeline", roll = 4)
  expect_equal(blown$works$kind, c("destroyed pipeline", "pipeline"))
  expect_equal(unit_of(blown, "LRDG 1")$cp_spent, 5.5)
  expect_true("27.52" %in% blown$log$case)
  expect_error(raid_hex(blown, "LRDG 1", "C2005", "pipeline", roll = 1), class = "rule_violation")
  guarded <- game |> add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian"))
  expect_error(raid_hex(guarded, "LRDG 1", "C2004", "pipeline", roll = 1), class = "rule_violation")
})

test_that("27.36: a raider leaves after an attempt to spot it, and is asked for on the way", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Cars", "Commonwealth", "C2003", strength_of("Stuart M3", 6), category = "recce") |>
    form_raiders("Cars", "LRDG") |>
    edit_unit("Cars", hex = "C2110") |>
    add_custom_unit("Panzer", "German", "C2003", strength_of("Pz III H", 12), stacking = 2) |>
    advance_to("movement", "axis")
  expect_error(react(game, "LRDG 1", "C2004", "Panzer"), class = "rule_violation")
  missed <- spot_raider(game, "Panzer", "LRDG 1", roll = 3)
  gone <- react(missed, "LRDG 1", c("C2004", "C2005"), "Panzer", rolls = c(2, 2))
  expect_equal(unit_of(gone, "LRDG 1")$hex, "C2005")
  expect_error(react(gone, "LRDG 1", "C2006", "Panzer"), class = "rule_violation")
  expect_false(unit_of(react(missed, "LRDG 1", "C2004", "Panzer", rolls = 6), "LRDG 1")$active)
})

test_that("52.22, 52.25, 63.73: the railway carries water as far as it is whole", {
  game <- scenario_game("Graziani's Offensive")
  whole <- sandfront:::rail_water(game, "commonwealth")
  expect_setequal(whole, sandfront:::rail_hexes(game))
  expect_length(sandfront:::rail_water(game, "axis"), 0)
  line <- sort(whole)
  cut <- sandfront:::cut_pipeline(game, line[5], "commonwealth")
  left <- sandfront:::rail_water(cut, "commonwealth")
  expect_false(line[5] %in% left)
  expect_true(all(left %in% whole))
})

test_that("52.22, F134: under reading B the line from Benghazi to Barce carries water for the Commonwealth", {
  game <- game_new(printed_map(), strict = FALSE)
  expect_false("A4429" %in% sandfront:::rail_water(game, "commonwealth"))
  other <- set_rulings(game, F134 = "B")
  local_rulings(other)
  expect_true("A4429" %in% sandfront:::rail_water(other, "commonwealth"))
  expect_length(sandfront:::rail_water(other, "axis"), 0)
  expect_false("A4429" %in% sandfront:::rail_hexes(other))
})

airfield_game <- function() {
  game <- raider_game()
  game$works <- tibble::tibble(hex = c("C2004", "C2104"), kind = c("airfield", "landing strip"), level = c(3, 1), max_level = c(6, 1), side = "axis")
  game$planes <- dplyr::bind_rows(game$planes, tibble::tibble(plane = "Bf 109", side = "axis", nation = "German", squadron = "I", base = "C2004",
                                                              count = 12, refitted = 12, fuelled = 12, armed = TRUE, mission = NA_character_,
                                                              target = NA_character_, configuration = 1, pilot = 0))
  game
}

test_that("24.18, 27.53: raiders lower an enemy airfield and never destroy it", {
  game <- airfield_game()
  game$works$level[1] <- 1
  expect_error(raid_hex(game, "LRDG 1", "C2004", "airfield", roll = 1), class = "rule_violation")
  game$works$level[1] <- 2
  expect_equal(raid_hex(game, "LRDG 1", "C2004", "airfield", roll = 1)$works$level[1], 1)
  game$works$side <- "commonwealth"
  expect_error(raid_hex(game, "LRDG 1", "C2004", "airfield", roll = 1), class = "rule_violation")
})

test_that("27.53: an airfield loses a level on 1 or 2, once in a game-turn; strips are immune", {
  expect_true(raid_allowed("airfield"))
  expect_false(raid_allowed("airfield", facility = "landing strip"))
  expect_false(raid_allowed("airfield", enemy_combat_units = TRUE))
  expect_false(raid_allowed("airfield", major_city = TRUE))
  game <- airfield_game()
  hit <- raid_hex(game, "LRDG 1", "C2004", "airfield", roll = 2)
  expect_equal(hit$works$level[1], 2)
  expect_true("27.53" %in% hit$log$case)
  expect_equal(raid_hex(game, "LRDG 1", "C2004", "airfield", roll = 3)$works$level[1], 3)
  expect_error(raid_hex(hit, "LRDG 1", "C2004", "airfield", roll = 1), class = "rule_violation")
  expect_error(raid_hex(game, "LRDG 1", "C2104", "airfield", roll = 1), class = "rule_violation")
})

test_that("27.54: planes on the ground lose 10% on 1 or 2 and a 6 costs the raider", {
  game <- airfield_game()
  hit <- raid_hex(game, "LRDG 1", "C2004", "planes", roll = 1)
  expect_equal(hit$planes$count, 10)
  both <- raid_hex(hit, "LRDG 1", "C2004", "airfield", roll = 1)
  expect_equal(unit_of(both, "LRDG 1")$cp_spent, 10.5)
  expect_equal(raid_cp("airfield and planes"), 10)
  lost <- raid_hex(game, "LRDG 1", "C2004", "planes", roll = 6)
  expect_false(unit_of(lost, "LRDG 1")$active)
  expect_equal(lost$planes$count, 12)
  expect_error(raid_hex(game, "LRDG 1", "C2104", "planes", roll = 1), class = "rule_violation")
  boats <- game
  boats$planes$plane <- "Cant Z. 501 Gabbiano"
  expect_error(raid_hex(boats, "LRDG 1", "C2004", "planes", roll = 1), class = "rule_violation")
  expect_false(raid_allowed("planes", facility = "flying boat basin"))
  expect_true(raid_allowed("planes", facility = "landing strip"))
})

test_that("27.55: a dump loses 10% on 1 or 2; guards are met with two dice", {
  game <- raider_game() |> add_dump("C2004", "axis", fuel = 100, ammunition = 50)
  hit <- raid_hex(game, "LRDG 1", "C2004", "dump", roll = 2)
  expect_equal(stock(hit, "C2004", "axis")$fuel, 90)
  expect_true("27.55" %in% hit$log$case)
  expect_equal(stock(raid_hex(game, "LRDG 1", "C2004", "dump", roll = 3), "C2004", "axis")$fuel, 100)
  expect_error(raid_hex(game, "LRDG 1", "C2005", "dump", roll = 1), class = "rule_violation")
  parked <- add_custom_unit(game, "Lorries", "Italian", "C2004", category = "truck", trucks = c(0, 6, 0))
  raided <- raid_hex(parked, "LRDG 1", "C2004", "dump", roll = 2, guard = 0, guard_roll = 10)
  expect_equal(unit_of(raided, "Lorries")$medium, 6)
  guarded <- game |> add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 3, "Italian"))
  through <- raid_hex(guarded, "LRDG 1", "C2004", "dump", roll = 2, guard_roll = 10, spot_roll = 1)
  expect_equal(stock(through, "C2004", "axis")$fuel, 90)
  stopped <- raid_hex(guarded, "LRDG 1", "C2004", "dump", roll = 2, guard_roll = 8, spot_roll = 1)
  expect_false(unit_of(stopped, "LRDG 1")$active)
  expect_equal(stock(stopped, "C2004", "axis")$fuel, 100)
  six <- raid_hex(guarded, "LRDG 1", "C2004", "dump", roll = 6, guard_roll = 12, spot_roll = 1)
  expect_false(unit_of(six, "LRDG 1")$active)
  expect_true(raid("dump", 2, guard = 9, guard_roll = 9)$success)
  with_a <- function() {
    local_rulings(list(F38 = "A"))
    raid("dump", 2, guard = 9, guard_roll = 9)
  }
  expect_true(with_a()$raider_lost)
  city <- raider_game() |> edit_unit("LRDG 1", hex = "C2002") |> add_dump("C2001", "axis", fuel = 100)
  expect_error(raid_hex(city, "LRDG 1", "C2001", "dump", roll = 1), class = "rule_violation")
})

test_that("27.56: a dummy dump is shown to the raider and loses nothing", {
  expect_true(raid("dump", 1, dummy = TRUE)$dummy_revealed)
  expect_false(raid("dump", 1, dummy = TRUE)$success)
  game <- raider_game() |> add_dump("C2004", "axis", kind = "dummy dump")
  after <- raid_hex(game, "LRDG 1", "C2004", "dump", roll = 1)
  expect_equal(nrow(after$supplies), 0)
  expect_true("27.56" %in% after$log$case)
})

convoy_game <- function() raider_game() |> add_custom_unit("Column", "German", "C2004", category = "truck", trucks = c(0, 4, 0))

test_that("27.57, 27.58: a convoy loses a truck point on 1 or 2", {
  hit <- raid_hex(convoy_game(), "LRDG 1", "C2004", "convoy", roll = 2)
  expect_equal(unit_of(hit, "Column")$medium, 3)
  expect_true("27.57" %in% hit$log$case)
  expect_equal(unit_of(raid_hex(convoy_game(), "LRDG 1", "C2004", "convoy", roll = 3), "Column")$medium, 4)
  escorted <- convoy_game() |> add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian"))
  expect_error(raid_hex(escorted, "LRDG 1", "C2004", "convoy", roll = 1), class = "rule_violation")
  expect_true(raid("convoy", 3, replacements = "all")$raider_lost)
  expect_true(raid("convoy", 6, replacements = "some", second_roll = 5)$raider_lost)
  expect_false(raid("convoy", 6, replacements = "some", second_roll = 4)$raider_lost)
  with_a <- function() {
    local_rulings(list(F39 = "A"))
    raid("convoy", 2, replacements = "some")
  }
  expect_false(with_a()$success)
})

test_that("27.59: a raider intercepts a convoy that passes within four capability points", {
  game <- convoy_game() |> edit_unit("Column", hex = "C2005")
  hit <- intercept_convoy(game, "LRDG 1", "Column", roll = 1, exit_path = "C2006")
  expect_equal(unit_of(hit, "Column")$medium, 3)
  expect_equal(unit_of(hit, "Column")$cp_spent, 5)
  expect_true(unit_of(hit, "Column")$halted)
  expect_equal(unit_of(hit, "LRDG 1")$hex, "C2006")
  expect_gt(unit_of(hit, "LRDG 1")$cp_spent, 5)
  expect_true("27.59" %in% hit$log$case)
  far <- convoy_game() |> edit_unit("Column", hex = "C2210")
  expect_error(intercept_convoy(far, "LRDG 1", "Column", roll = 1), class = "rule_violation")
  expect_true(convoy_interceptable(4))
  expect_false(convoy_interceptable(4.5))
  expect_equal(intercept_costs()$convoy_cp, 5)
})

rommel_game <- function(...) {
  raider_game(...) |>
    add_custom_unit("Rommel", "German", "C2004", strength_of()[0, ], "headquarters", 0) |>
    add_custom_unit("Stab", "German", "C2004", strength_of("Pz III H", 5))
}

test_that("27.61 to 27.64: the raid on Rommel", {
  game <- rommel_game()
  removed <- raid_on_rommel(game, "LRDG 1", roll = 12, spot_roll = 1)
  expect_false(unit_of(removed, "Rommel")$active)
  expect_equal(unit_of(removed, "LRDG 1")$cp_spent, 10.5)
  expect_true("27.63" %in% removed$log$case)
  lost <- raid_on_rommel(game, "LRDG 1", roll = 9, spot_roll = 1)
  expect_false(unit_of(lost, "LRDG 1")$active)
  slow <- raid_on_rommel(game, "LRDG 1", roll = 2, spot_roll = 1)
  expect_equal(get_mark(slow, "axis", "initiative 3 until"), slow$clock$turn + 2)
  broke <- raid_on_rommel(edit_unit(game, "LRDG 1", cp_spent = 39.5), "LRDG 1", roll = 7, spot_roll = 1)
  expect_false(unit_of(broke, "LRDG 1")$active)
  expect_error(raid_on_rommel(edit_unit(game, "LRDG 1", cp_spent = 41), "LRDG 1", roll = 7, spot_roll = 1), class = "rule_violation")
  far <- edit_unit(game, "LRDG 1", hex = "C2008")
  expect_error(raid_on_rommel(far, "LRDG 1", roll = 7, spot_roll = 1), class = "rule_violation")
  expect_error(raid_on_rommel(slow, "LRDG 1", roll = 7, spot_roll = 1), "27.91", class = "rule_violation")
  italian <- raid_on_rommel(game, "LRDG 1", roll = 7, spot_roll = 1)
  italian$marks <- dplyr::filter(italian$marks, .data$mark != "raided")
  expect_no_error(raid_on_rommel(italian, "LRDG 1", roll = 7, spot_roll = 1))
  italian$options$scenario <- "The Italian Campaign"
  expect_error(raid_on_rommel(italian, "LRDG 1", roll = 7, spot_roll = 1), "27.64", class = "rule_violation")
  tries <- set_mark(game, "commonwealth", "rommel raids", 4, until = "game")
  expect_error(raid_on_rommel(tries, "LRDG 1", roll = 7, spot_roll = 1), class = "rule_violation")
  scenario <- raid_on_rommel(game, "LRDG 1", roll = 7, spot_roll = 1)
  scenario$options$scenario <- "Operation Crusader"
  expect_error(raid_on_rommel(scenario, "LRDG 1", roll = 7, spot_roll = 1), class = "rule_violation")
  expect_true(rommel_raids_allowed(3, campaign = TRUE))
  expect_false(rommel_raids_allowed(1, campaign = FALSE))
})

test_that("27.65: family ties add one to the dice", {
  expect_true(raid_rommel(11, kin = TRUE)$rommel_removed)
  expect_equal(raid_rommel(12, kin = TRUE)$roll, 12)
})

commando_game <- function() {
  game_new(example_map(), turn = 20, strict = FALSE) |>
    add_custom_unit("\"A\" Bn, Special Service Bde", "Commonwealth", "Alexandria", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Special Air Service Bde", "Commonwealth", "C2003", strength_of("m", 4, "Commonwealth")) |>
    add_ship("Ajax", "CA", 4, 8) |>
    sail("Ajax", "C2305", sea_hexes = 60, commandos = "\"A\" Bn, Special Service Bde")
}

test_that("27.72, 27.73, 27.75: Layforce lands from Alexandria in a coastal hex", {
  expect_equal(commando_landing_cp(50), 5)
  expect_equal(commando_landing_cp(75), 10)
  expect_true(layforce_may_land())
  expect_false(layforce_may_land(turns_there = 0))
  expect_false(layforce_may_land(in_alexandria = FALSE))
  expect_false(layforce_may_land(trucks = 2))
  game <- commando_game()
  layforce <- "\"A\" Bn, Special Service Bde"
  ashore <- land_commandos(game, layforce, "C2305", sea_hexes = 60)
  expect_equal(unit_of(ashore, layforce)$hex, "C2305")
  expect_equal(unit_of(ashore, layforce)$cp_spent, 10 + step_cost("clear", mover = "foot")$cp)
  expect_true("27.73" %in% ashore$log$case)
  expect_error(land_commandos(game, layforce, "C2105"), class = "rule_violation")
  expect_error(land_commandos(edit_unit(game, layforce, medium = 3), layforce, "C2305"), class = "rule_violation")
  fresh <- sandfront:::berth_commandos(game)
  expect_error(land_commandos(fresh, layforce, "C2305"), class = "rule_violation")
  now <- sandfront:::raid_stage(game)
  waited <- \(stages) set_mark(game, find_unit(game, layforce), "in Alexandria since", now - stages, until = "game")
  expect_error(land_commandos(waited(3), layforce, "C2305"), class = "rule_violation")
  expect_equal(unit_of(land_commandos(waited(4), layforce, "C2305"), layforce)$hex, "C2305")
  expect_error(land_commandos(game, layforce, "C2305", by = "air"), class = "rule_violation")
  expect_error(land_commandos(edit_unit(game, "Special Air Service Bde", hex = "C2305"), layforce, "C2305") |>
                 land_commandos(layforce, "C2306"), class = "rule_violation")
})

test_that("27.74, 27.84: three stages without supply after a landing", {
  expect_true(commando_supplied(0))
  expect_true(commando_supplied(2))
  expect_false(commando_supplied(3))
  game <- commando_game()
  layforce <- "\"A\" Bn, Special Service Bde"
  expect_false(commando_in_supply(game, layforce))
  ashore <- land_commandos(game, layforce, "C2305")
  expect_true(commando_in_supply(ashore, layforce))
  ashore$clock$turn <- 21
  expect_false(commando_in_supply(ashore, layforce))
})

test_that("27.76, 27.89: replacing commando points", {
  expect_equal(commando_replacement_need(2)$infantry_points, 6)
  expect_equal(commando_replacement_need(1)$training_stages, 12)
  expect_false(commando_replacement_need(1, "SAS", eliminated = TRUE)$allowed)
})

test_that("27.77: Layforce goes back aboard ships that stayed", {
  game <- commando_game()
  layforce <- "\"A\" Bn, Special Service Bde"
  ashore <- land_commandos(game, layforce, "C2305")
  away <- ashore
  away$ships$hex <- "Alexandria"
  expect_error(reembark_commandos(away, layforce), class = "rule_violation")
  home <- reembark_commandos(ashore, layforce)
  expect_equal(unit_of(home, layforce)$hex, "Alexandria")
  expect_equal(home$ships$hex, "Alexandria")
  expect_true("27.77" %in% home$log$case)
  found <- game_invariants(home)
  expect_true(found$ok[found$check == "units on the map or in a box"])
  expect_error(reembark_commandos(ashore, "Special Air Service Bde"), class = "rule_violation")
})

test_that("27.81, 27.83, 27.88: the SAS by sea, by air and with the LRDG", {
  expect_equal(sas_cpa(), 15)
  expect_equal(sas_cpa(with_lrdg = TRUE), 30)
  game <- commando_game()
  dropped <- land_commandos(game, "Special Air Service Bde", "C2105", by = "air")
  expect_equal(unit_of(dropped, "Special Air Service Bde")$cp_spent, 5)
  expect_true("27.83" %in% dropped$log$case)
  expect_error(land_commandos(game, "Special Air Service Bde", "C2105", by = "sea"), class = "rule_violation")
  expect_error(land_commandos(edit_unit(game, "Special Air Service Bde", medium = 4), "Special Air Service Bde", "C2105", by = "air"), class = "rule_violation")
  expect_error(land_commandos(game |> add_custom_unit("Plain", "Commonwealth", "C2003", strength_of("m", 6, "Commonwealth")), "Plain", "C2305"),
               class = "rule_violation")
})

test_that("8.37, 27.73, 27.83: a landing needs a hex that a unit on foot may enter, and only Layforce pays for its terrain", {
  game <- commando_game()
  swamp <- game
  swamp$map$hexes$terrain[swamp$map$hexes$hex == "C2305"] <- "swamp"
  aboard <- edit_unit(game, "Special Air Service Bde", hex = "Alexandria") |>
    add_ship("Ajax II", "CA", 4, 8) |>
    sail("Ajax II", "C2305", sea_hexes = 60, commandos = "Special Air Service Bde")
  expect_error(land_commandos(swamp, "\"A\" Bn, Special Service Bde", "C2305"), "8.37", class = "rule_violation")
  ashore <- land_commandos(aboard, "Special Air Service Bde", "C2305", sea_hexes = 60)
  expect_equal(unit_of(ashore, "Special Air Service Bde")$cp_spent, 10)
})

test_that("27.77, 27.83, 30.15: a Commonwealth ship carries the commandos", {
  game <- commando_game()
  layforce <- "\"A\" Bn, Special Service Bde"
  expect_error(land_commandos(game, "Special Air Service Bde", "C2305"), "27.83", class = "rule_violation")
  game$ships$hex <- "Alexandria"
  expect_error(land_commandos(game, layforce, "C2305"), "27.77", class = "rule_violation")
})

test_that("30.36: a commando unit aboard a warship is lost when it sinks", {
  game <- commando_game()
  layforce <- "\"A\" Bn, Special Service Bde"
  hurt <- hit_ship(game, "Ajax", 3)
  expect_true(hurt$units$active[game$units$name == layforce])
  expect_error(move_unit(game, layforce, "C2305"), "30.36", class = "rule_violation")
  sunk <- hit_ship(game, "Ajax", 4)
  expect_false(sunk$units$active[game$units$name == layforce])
  expect_true("30.36" %in% sunk$log$case)
  ashore <- land_commandos(game, layforce, "C2305") |> hit_ship("Ajax", 4)
  expect_true(ashore$units$active[game$units$name == layforce])
  left <- game_new(example_map(), turn = 20, strict = FALSE) |>
    add_custom_unit(layforce, "Commonwealth", "Alexandria", strength_of("m", 6, "Commonwealth")) |>
    add_ship("Ajax", "CA", 4, 8) |>
    sail("Ajax", "C2305", sea_hexes = 60)
  expect_error(land_commandos(left, layforce, "C2305"), "30.36", class = "rule_violation")
  expect_true(hit_ship(left, "Ajax", 4)$units$active[1])
  expect_error(sail(edit_unit(left, layforce, medium = 2) |> add_ship("Leander", "CL", 4, 8), "Leander", "C2305", 60, layforce), "27.75", class = "rule_violation")
  expect_error(sail(add_ship(left, "Leander", "CL", 4, 8), "Leander", "C2305", 60, "Special Air Service Bde"))
})

test_that("27.83, 42.43 to 42.48: the SAS is dropped as other airborne units are", {
  game <- commando_game()
  sas <- "Special Air Service Bde"
  rough <- game
  rough$map$hexes$terrain[rough$map$hexes$hex == "C2105"] <- "rough"
  expect_error(land_commandos(rough, sas, "C2105", by = "air"), "42.43", class = "rule_violation")
  expect_error(land_commandos(game, sas, "C2105", by = "air", feature_distance = 3), "42.43", class = "rule_violation")
  storm <- game
  storm$weather <- list(kind = "rainstorm", sections = "C")
  expect_error(land_commandos(storm, sas, "C2105", by = "air"), "42.43", class = "rule_violation")
  watched <- add_custom_unit(game, "Wall", "Italian", "C2106", strength_of("s", 9, "Italian"), stacking = 2)
  expect_error(land_commandos(watched, sas, "C2105", by = "air"), "42.43", class = "rule_violation")
  dropped <- land_commandos(game, sas, "C2105", by = "air")
  expect_error(land_commandos(dropped, sas, "C2105", by = "air"), "42.48", class = "rule_violation")
})

test_that("27.82, 27.85, 27.86, 27.87: the SAS raids planes on the ground", {
  expect_true(sas_raid_allowed())
  expect_false(sas_raid_allowed(axis_combat_units = TRUE))
  expect_false(sas_raid_allowed(stages_since_raid = 5))
  expect_false(sas_raid_allowed(raids_this_month = 1))
  expect_equal(raid_cp("SAS"), 3)
  game <- commando_game() |> edit_unit("Special Air Service Bde", hex = "C2004")
  game$works <- tibble::tibble(hex = "C2004", kind = "airfield", level = 3, max_level = 6, side = "axis")
  game$planes <- dplyr::bind_rows(game$planes, tibble::tibble(plane = "Bf 109", side = "axis", nation = "German", squadron = "I", base = "C2004",
                                                              count = 12, refitted = 12, fuelled = 12, armed = TRUE, mission = NA_character_,
                                                              target = NA_character_, configuration = 1, pilot = 0))
  hit <- sas_raid(game, "Special Air Service Bde", roll = 6)
  expect_equal(hit$planes$count, 6)
  expect_equal(unit_of(hit, "Special Air Service Bde")$cp_spent, 3)
  expect_true("27.86" %in% hit$log$case)
  expect_error(sas_raid(hit, "Special Air Service Bde", roll = 6), class = "rule_violation")
  later <- hit
  later$clock$turn <- 22
  expect_error(sas_raid(later, "Special Air Service Bde", roll = 6), class = "rule_violation")
  later$clock$turn <- 25
  expect_equal(sas_raid(later, "Special Air Service Bde", roll = 3)$planes$count, 4)
  guarded <- game |> add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian"))
  expect_error(sas_raid(guarded, "Special Air Service Bde", roll = 6), class = "rule_violation")
  expect_error(sas_raid(edit_unit(game, "Special Air Service Bde", hex = "C2008"), "Special Air Service Bde", roll = 6), class = "rule_violation")
})

test_that("27.41, 27.42: a raider that enters the hex of its target may be spotted first", {
  dump <- raider_game() |>
    add_dump("C2004", "axis", fuel = 100) |>
    add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 3, "Italian"))
  seen <- raid_hex(dump, "LRDG 1", "C2004", "dump", roll = 1, guard_roll = 12, spot_roll = 6)
  expect_false(unit_of(seen, "LRDG 1")$active)
  expect_equal(stock(seen, "C2004", "axis")$fuel, 100)
  expect_true("27.43" %in% seen$log$case)
  expect_false(unit_of(raid_on_rommel(rommel_game(), "LRDG 1", roll = 12, spot_roll = 6), "LRDG 1")$active)
  open <- raider_game() |> add_dump("C2004", "axis", fuel = 100)
  expect_true(unit_of(raid_hex(open, "LRDG 1", "C2004", "dump", roll = 1, spot_roll = 6), "LRDG 1")$active)
})

test_that("27.52, 27.57: a raid belongs to the raider's movement segment and meets a convoy once a stage", {
  game <- convoy_game()
  game$options$strict <- TRUE
  expect_error(raid_hex(advance_to(game, "movement", "axis"), "LRDG 1", "C2004", "convoy", roll = 1), class = "rule_violation")
  hit <- raid_hex(advance_to(game, "movement", "commonwealth"), "LRDG 1", "C2004", "convoy", roll = 1)
  expect_equal(unit_of(hit, "Column")$medium, 3)
  hit <- set_units(hit, unit_of(hit, "Column")$unit_id, hex = "C2005")
  hit$options$strict <- FALSE
  expect_error(intercept_convoy(hit, "LRDG 1", "Column", roll = 1), class = "rule_violation")
})

test_that("27.54, 27.86: planes are counted over all squadrons of the hex, and those in the air are spared", {
  game <- raider_game()
  game$works <- tibble::tibble(hex = "C2004", kind = "airfield", level = 3, max_level = 6, side = "axis")
  wing <- function(count, plane, mission = NA) tibble::tibble(plane = plane, side = "axis", nation = "German", base = "C2004", count = count, refitted = count, fuelled = count, mission = mission)
  game$planes <- dplyr::bind_rows(game$planes, wing(4, "Bf 109"), wing(4, "Bf 109"), wing(4, "Ju 87"), wing(8, "Ju 87", "strategic"))
  hit <- raid_hex(game, "LRDG 1", "C2004", "planes", roll = 1, plane = "Ju 87")
  expect_equal(hit$planes$count, c(4, 4, 2, 8))
  sas <- add_custom_unit(game, "Special Air Service Bde", "Commonwealth", "C2004", strength_of("m", 4, "Commonwealth")) |> sas_raid("Special Air Service Bde", roll = 2)
  expect_equal(sas$planes$count, c(3, 4, 3, 8))
})
