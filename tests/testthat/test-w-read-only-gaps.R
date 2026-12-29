case_of <- function(code) {
  out <- tryCatch(code, rule_violation = \(e) e)
  if (inherits(out, "rule_violation")) out$case else NA_character_
}

at_step <- function(game, key, side = "commonwealth", turn = NULL) {
  game$clock$player_a <- side
  game$clock$step <- which(sequence_of_play()$key == key)[1]
  if (!is.null(turn)) game$clock$turn <- turn
  game
}

brigade <- function() {
  game_new(example_map(), strict = FALSE) |>
    add_custom_unit("HQ", "Commonwealth", "C2002", strength_of("A9 Cruiser", 1), category = "headquarters", stacking = 3) |>
    add_custom_unit("Battalion", "Commonwealth", "C2002", strength_of("A13 Cruiser", 6), category = "tank") |>
    add_custom_unit("Foe", "Italian", "C2003", strength_of("m", 6, "Italian"))
}

as_headquarters <- function(game, name = "HQ") {
  game$units$headquarters[game$units$name %in% name] <- TRUE
  game
}

test_that("3.33: a headquarters without combat units attached attacks nothing", {
  alone <- as_headquarters(brigade())
  expect_equal(case_of(close_assault(at_step(alone, "assault"), "HQ", "C2003")), "3.33")
  expect_equal(case_of(fire_anti_armor(at_step(alone, "anti-armor"), "HQ", "C2003")), "3.33")
  led <- edit_unit(alone, "Battalion", attached_to = alone$units$unit_id[1])
  expect_true(is.na(case_of(close_assault(at_step(led, "assault"), "HQ", "C2003", attacker_roll = 33, defender_roll = 33))))
})

test_that("3.33: a headquarters with only trucks or empty headquarters attached takes no room", {
  game <- as_headquarters(brigade()) |>
    add_custom_unit("Lorries", "Commonwealth", "C2002", category = "truck", trucks = c(0, 5, 0)) |>
    edit_unit("Battalion", hex = "C2001")
  game <- edit_unit(game, "Lorries", attached_to = game$units$unit_id[1])
  expect_equal(stack_points(game, "C2002"), 0)
  game <- edit_unit(game, "Battalion", hex = "C2002", attached_to = game$units$unit_id[1])
  expect_gt(stack_points(game, "C2002"), 0)
})

test_that("3.35: the tanks of a headquarters fight only without combat units attached", {
  game <- as_headquarters(brigade())
  id <- game$units$unit_id[1]
  expect_equal(sandfront:::able_strength(game, id)$toe, 1)
  led <- edit_unit(game, "Battalion", attached_to = id)
  expect_equal(sandfront:::able_strength(led, id)$toe, 0)
  expect_equal(led$strength$toe[1], 1)
})

test_that("21.63: part of the vehicles in a hex may be towed", {
  game <- game_new(example_map(), strict = FALSE)
  game$vehicles <- tibble::tibble(hex = "C1905", nation = "Commonwealth", model = "Matilda Mk.II", status = c("broken down", "destroyed"), toe = c(3, 2),
                                  towed_stage = FALSE, towed_phase = FALSE)
  game <- at_step(game, "towing")
  towed <- tow_vehicles(game, "C1905", "Matilda Mk.II", path = c("C1905", "C1906"), toe = 1)
  expect_equal(sum(towed$vehicles$toe[towed$vehicles$hex == "C1906"]), 1)
  expect_equal(sum(towed$vehicles$toe[towed$vehicles$hex == "C1905"]), 4)
  whole <- tow_vehicles(game, "C1905", "Matilda Mk.II", path = c("C1905", "C1906"))
  expect_equal(sum(whole$vehicles$toe[whole$vehicles$hex == "C1906"]), 5)
  expect_equal(case_of(tow_vehicles(game, "C1905", "Matilda Mk.II", path = c("C1905", "C1906"), toe = 6)), "21.63")
})

test_that("sheet of the 9th Australian Division: the 20th Brigade arrives with morale 0 and may reach +1", {
  brigade <- order_of_battle[order_of_battle$name == "20th Australian Inf Bde HQ" | order_of_battle$parent %in% "20th Australian Inf Bde HQ", ]
  expect_equal(nrow(brigade), 4)
  expect_equal(brigade$arrival_morale, rep(0, 4))
  expect_equal(brigade$basic_morale, rep(1, 4))
})

test_that("14.15 addendum: replacement points do not keep parenthesized ratings from firing", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Battalion", "Commonwealth", "C2002", strength_of("A13 Cruiser", 6), category = "tank")
  expect_true(sandfront:::plain_rating(game, "C2002", "commonwealth", "anti_armor"))
  expect_false(sandfront:::plain_rating(edit_unit(game, "Battalion", category = "replacement"), "C2002", "commonwealth", "anti_armor"))
})

test_that("23.15, 19.65: Scorpions stay with their unit and recce units take light tanks only", {
  points <- function(model, category) {
    game <- game_new(example_map(), turn = 80, strict = FALSE) |>
      add_custom_unit("Taker", "Commonwealth", "C2002", strength_of("A13 Cruiser", 4), category = category) |>
      add_custom_unit("Points", "Commonwealth", "C2002", strength_of(model, 2), category = "replacement", stacking = 0) |>
      edit_unit("Taker", max_toe = 8) |>
      edit_unit("Points", training = 99) |>
      at_step("reorganization")
    case_of(absorb_replacements(game, "Taker", "Points", 1))
  }
  expect_equal(points("Scorpion", "tank"), "23.15")
  expect_equal(points("Matilda Mk.II", "recce"), "19.65")
  expect_true(is.na(points("Stuart M3", "recce")))
  expect_true(is.na(points("Matilda Mk.II", "tank")))
})

test_that("8.37: light trucks keep a mixed column out of the desert, and nobody motorized assaults out of a salt marsh", {
  expect_true(assault_barred("clear", motorized = TRUE, leaving = "salt marsh"))
  expect_false(assault_barred("clear", motorized = FALSE, leaving = "salt marsh"))
  column <- function(trucks) game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Column", "Italian", "A0127", category = "truck", trucks = trucks) |>
    at_step("movement", "axis")
  expect_equal(case_of(move_unit(column(c(5, 5, 0)), "Column", "A0128")), case_of(move_unit(column(c(5, 0, 0)), "Column", "A0128")))
  expect_false(is.na(case_of(move_unit(column(c(5, 5, 0)), "Column", "A0128"))))
  expect_true(is.na(case_of(move_unit(column(c(0, 5, 0)), "Column", "A0128"))))
})

test_that("62.32: the broken down tanks of Operation Crusader wait in Alexandria", {
  parked <- scenario_game("Operation Crusader", printed_map())$vehicles
  expect_equal(sum(parked$toe), 51)
  expect_equal(unique(parked$hex), "E3613")
})

test_that("62.35, 62.45, 63.45: the air facilities on the maps start with supplies", {
  game <- scenario_game("Operation Crusader", printed_map(), logistics = TRUE, air = TRUE)
  fields <- unique(game$works$hex[game$works$kind == "airfield" & game$works$side == "axis"])
  held <- game$supplies[game$supplies$hex %in% fields & game$supplies$side == "axis" & game$supplies$fuel >= 350, ]
  expect_setequal(unique(held$hex), fields)
  expect_equal(sum(scenario_game("Operation Crusader", printed_map(), logistics = TRUE)$supplies$fuel == 350), 0)
})

test_that("61.43: the German units of game-turns 21 to 26 start with the trucks of the reinforcement track", {
  given <- sandfront:::german_start_trucks(c(26, 3), 26)
  expect_equal(colSums(given[c("light", "medium", "heavy")]), c(light = 20, medium = 90, heavy = 15))
})

test_that("reinforcement track: trucks go to the formation its note names", {
  names_of <- function(ids) order_of_battle$name[match(ids, order_of_battle$unit_id)]
  due <- order_of_battle$unit_id[order_of_battle$name %in% c("14th Infantry Bde HQ", "5th New Zealand Bde HQ") | order_of_battle$parent %in% c("14th Infantry Bde HQ", "5th New Zealand Bde HQ")]
  own <- sandfront:::truck_owners(due, "trucks belong to 14/70")
  expect_true(all(order_of_battle$parent[match(own, order_of_battle$unit_id)] %in% c("14th Infantry Bde HQ", "70th Infantry Div HQ")))
  expect_true("14th Infantry Bde HQ" %in% names_of(own))
  expect_equal(sandfront:::truck_owners(due, NA_character_), due)
})

test_that("30.17: the San Giorgio fires its flak for the Axis", {
  ships <- tibble::tibble(ship = c("San Giorgio", "Ajax"), type = c("SG", "CL"), hex = "C4807", aa = c(6, 8))
  over <- function(side) sum(ships$aa[(ships$type == "SG") == (side == "axis")])
  game <- game_new(example_map(), air = TRUE, strict = FALSE) |>
    add_ship("San Giorgio", "SG", 4, 6, "C2005") |>
    add_planes("Blenheim Mk. IV", 6, "C2101", squadron = "14 Sqn")
  game$planes$mission <- "bombing"
  game$planes$target <- "C2005"
  fired <- fire_flak(at_step(game, "flak"), "C2005", "axis", rolls = c(11, 11))
  expect_match(tail(fired$log$text, 1), "^6 flak points")
  expect_equal(over("axis"), 6)
})

test_that("9.16: the garrison of Mechili takes no room in its hex", {
  game <- scenario_game("The Italian Campaign", printed_map())
  row <- match("Mechili Garrison Bn", game$units$name)
  expect_equal(game$units$garrison[row], game$units$hex[row])
})

test_that("19.27: a battalion whose parent never came to Africa is assigned to no other", {
  id <- order_of_battle$unit_id[order_of_battle$name == "XVIII Libyan Bn"]
  over <- order_of_battle$unit_id[order_of_battle$name == "1st Libyan Regt HQ"]
  game <- game_new(example_map(), strict = FALSE) |>
    add_units(c(id, over), "C2002") |>
    at_step("reorganization", "axis")
  game <- edit_unit(game, id, attached_to = over)
  expect_equal(case_of(assign_unit(game, id, over)), "19.27")
})

test_that("7.2: only German combat units on the maps give the Axis the higher rating", {
  game <- game_new(example_map(), turn = 30, strict = FALSE) |>
    add_custom_unit("Bn", "Italian", "C2002", strength_of("m", 6, "Italian"))
  trucks <- add_custom_unit(game, "Lorries", "German", "C2003", category = "truck", trucks = c(0, 5, 0))
  fighters <- add_custom_unit(game, "Rifles", "German", "C2003", strength_of("m", 6, "German"))
  rolls <- rep(c(1, 6, 2, 5, 3, 4), 6)
  who <- \(g) start_initiative(g, rolls = c(3, 4, rolls))$clock$initiative
  expect_equal(who(trucks), who(game))
  expect_false(who(fighters) == who(game))
})

test_that("12.55: a ship may shell a facility", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_ship("Valiant", "BB", 6, 12, "C2005") |>
    add_dump("C2005", "axis", 1000, 1000, 1000, 1000) |>
    at_step("barrage")
  shelled <- bombard_from_sea(game, "Valiant", "C2005", roll = 66, facility = "dump")
  expect_true(any(shelled$log$case == "12.54" & grepl("60 raw", shelled$log$text)))
  expect_lt(sum(shelled$supplies$fuel), 1000)
  expect_equal(case_of(bombard_from_sea(game, "Valiant", "C2005", facility = "air facility")), "12.51")
  expect_equal(case_of(bombard_from_sea(shelled, "Valiant", "C2005", facility = "dump")), "30.24")
})

test_that("24.17: blocking a port takes water in hot weather and no enemy zone of control", {
  game <- game_new(printed_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Sappers", "Commonwealth", "C4807", strength_of("m", 6, "Commonwealth"), category = "engineer") |>
    add_dump("C4807", "commonwealth", 500, 500, 500, 0) |>
    at_step("construction")
  game$weather <- list(kind = "normal", sections = LETTERS[1:5])
  expect_true(is.na(case_of(block_port(game, "Sappers"))))
  game$weather$kind <- "hot"
  expect_equal(case_of(block_port(game, "Sappers")), "55.22")
  expect_true(is.na(case_of(block_port(add_dump(game, "C4807", "commonwealth", 0, 0, 0, 10), "Sappers"))))
})

test_that("9.34: a formation does not pass a full road hex in parts", {
  tank <- function(game, name) add_custom_unit(game, name, "Commonwealth", "C2002", strength_of("A13 Cruiser", 6), category = "tank")
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Garrison", "Commonwealth", "C2003", strength_of("m", 6, "Commonwealth"), stacking = 4) |>
    tank("First") |>
    tank("Second") |>
    tank("Third") |>
    at_step("movement")
  over <- game$units$unit_id[game$units$name == "First"]
  whole <- edit_unit(game, "Second", attached_to = over)
  expect_true(is.na(case_of(move_unit(whole, "First", c("C2003", "C2004")))))
  parts <- detach_unit(whole, "Second")
  passed <- move_unit(edit_unit(parts, "First", halted = FALSE), "Second", c("C2003", "C2004"))
  expect_equal(case_of(move_unit(edit_unit(passed, "First", halted = FALSE), "First", c("C2003", "C2004"))), "9.33")
  expect_true(is.na(case_of(move_unit(passed, "Third", c("C2003", "C2004")))))
})

test_that("32.54: the battalions of Trieste and Trento count as historically motorized", {
  ids <- order_of_battle$unit_id[order_of_battle$name %in% c("I/61 Bn", "I/65 Bn")]
  game <- game_new(example_map(), strict = FALSE) |> add_units(ids, "C2002")
  expect_true(all(sandfront:::historically_motorized(game$units)))
})

test_that("9.35: a retreating stack that finds no room as a whole goes in parts", {
  men <- function(side, n) strength_of("m", n, side)
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("T1", "Italian", "C2003", men("Italian", 6)) |>
    add_custom_unit("T2", "Italian", "C2003", men("Italian", 6))
  for (hex in setdiff(hex_neighbours("C2003"), "C2004")) game <- add_custom_unit(game, paste("Full", hex), "Italian", hex, men("Italian", 1), stacking = 5)
  game <- add_custom_unit(game, "Riflemen", "Commonwealth", "C2004", men("Commonwealth", 40), stacking = 3)
  fought <- close_assault(game, "Riflemen", "C2003", attacker_roll = 11, defender_roll = 33, morale_rolls = c(33, 33))
  gone <- fought$units$hex[1:2]
  expect_false("C2003" %in% gone)
  expect_length(unique(gone), 2)
  expect_equal(nrow(overstacked(fought)), 0)
})

test_that("9.16, 9.35: a garrison that is driven out of its place counts in the hex it retreats to", {
  men <- function(side, n) strength_of("m", n, side)
  game <- game_new(example_map(), strict = FALSE)
  for (i in 1:4) game <- add_custom_unit(game, paste("Fort", i), "Italian", "C2003", men("Italian", 6), stacking = 3)
  game$units$garrison <- "C2003"
  for (hex in setdiff(hex_neighbours("C2003"), "C2004")) game <- add_custom_unit(game, paste("Full", hex), "Italian", hex, men("Italian", 1), stacking = 5)
  expect_equal(stack_points(game, "C2003"), 0)
  expect_equal(sandfront:::points_away(game, game$units$unit_id[1:4]), 12)
  game <- add_custom_unit(game, "Riflemen", "Commonwealth", "C2004", men("Commonwealth", 60), stacking = 3)
  fought <- close_assault(game, "Riflemen", "C2003", attacker_roll = 11, defender_roll = 33, morale_rolls = c(33, 33))
  expect_true("15.82" %in% game_log(fought)$case)
  expect_equal(nrow(overstacked(fought)), 0)
})

test_that("9.16, 9.35: a garrison may not fall back into a hex without room for it", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Fort", "Italian", "C2003", strength_of("m", 6, "Italian"), stacking = 3) |>
    add_custom_unit("Full", "Italian", "C2002", strength_of("m", 6, "Italian"), stacking = 5)
  weight <- function(game) sandfront:::points_away(game, game$units$unit_id[1])
  expect_equal(weight(game), 3)
  game$units$garrison[1] <- "C2003"
  expect_equal(weight(game), 3)
  expect_false(stack_ok(game, "C2002", weight(game)))
})

test_that("19.12, 19.43: an attached unit leaves its parent only when it is detached", {
  game <- game_new(example_map(), strict = TRUE) |>
    add_custom_unit("HQ", "German", "C2003", strength_of("m", 1, "German"), category = "headquarters", stacking = 2) |>
    add_custom_unit("Bn", "German", "C2003", strength_of("m", 6, "German"))
  game$units$attached_to[2] <- game$units$unit_id[1]
  game$clock$step <- which(sequence_of_play()$key == "movement")[1]
  game$clock$player_a <- "axis"
  expect_error(move_unit(game, "Bn", c("C2003", "C2002")), "attached and moves with its parent")
  apart <- edit_unit(game, "Bn", hex = "C2002")
  expect_false(leads_combat_units(apart, apart$units$unit_id[1]))
  expect_true(leads_combat_units(game, game$units$unit_id[1]))
})

test_that("9.31: a raider without stacking points does not end the allowance of a set-up stack", {
  game <- game_new(example_map(), strict = FALSE)
  for (i in 1:4) game <- add_custom_unit(game, paste("Bn", i), "Commonwealth", "C2003", strength_of("m", 6, "Commonwealth"), stacking = 2)
  game <- mark_setup_stacks(game)
  expect_true(setup_stack_stands(game, "C2003"))
  expect_true(setup_stack_stands(add_custom_unit(game, "LRDG 9", "Commonwealth", "C2003", strength_of("m", 1, "Commonwealth"), stacking = 0), "C2003"))
  expect_false(setup_stack_stands(add_custom_unit(game, "Bn 5", "Commonwealth", "C2003", strength_of("m", 1, "Commonwealth"), stacking = 1), "C2003"))
})
