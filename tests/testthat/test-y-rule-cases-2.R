# Cases whose rule no other test held, found when each row of untested_cases.csv was read against its test.
on <- function(game, key, side = "commonwealth") {
  steps <- sequence_of_play(game$options$logistics, game$options$air)
  game$options$strict <- TRUE
  game$clock$player_a <- side
  game$clock$step <- which(steps$key == key & steps$stage %in% c(0, 1))[1]
  game$clock$stage <- steps$stage[game$clock$step]
  game
}
field <- function(...) game_new(example_map(), strict = FALSE, ...)
case_of <- function(expr) expect_error(expr, class = "rule_violation")$case
named <- function(game, name) game$units[game$units$name == name, ]
toe_of <- function(game, name) sum(game$strength$toe[game$strength$unit_id == named(game, name)$unit_id])
foot <- function(toe = 6, nation = "Commonwealth") strength_of("m", toe, nation)
worked <- function(game, hex, kind, level = 6, side = "commonwealth") {
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = hex, kind = kind, level = level, max_level = level, side = side))
  game
}
sky <- function() {
  field(air = TRUE) |>
    add_planes("Ju. 87B", 9, "C2009", "German", "StG") |>
    add_planes("Hurricane Mk. I", 16, "C2002", squadron = "33 Sqn")
}
placed <- function(name, ...) as.data.frame(setup_pools(scenario_game(name, ...)))

test_that("7.15: the scenario names who has the initiative in its first stage", {
  expect_equal(scenario_initiative(scenario_game("Graziani's Offensive")), "axis")
  expect_equal(scenario_initiative(scenario_game("Operation Crusader")), "commonwealth")
  expect_equal(scenario_initiative(scenario_game("The Last Chance")), "axis")
})

test_that("9.15, 32.18: planes and dumps take no stacking room", {
  game <- field(air = TRUE, logistics = TRUE) |> add_custom_unit("Foot", "Commonwealth", "C2002", foot())
  crowded <- add_planes(game, "Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |> add_dump("C2002", "commonwealth", fuel = 10)
  expect_equal(stack_points(crowded, "C2002", "commonwealth"), stack_points(game, "C2002", "commonwealth"))
})

test_that("9.24: an artillery battalion has one stacking point", {
  guns <- order_of_battle[grepl("artillery battalion", unit_types$type[match(paste(order_of_battle$nation, order_of_battle$id_code), paste(unit_types$nation, unit_types$id_code))]), ]
  points <- stats::na.omit(guns$stacking_points)
  expect_gt(length(points), 0)
  expect_true(all(points <= 1))
})

test_that("12.42: two dice are read as tens and units", {
  withr::local_seed(1)
  thrown <- roll_d66(2000)
  expect_setequal(thrown, c(outer(1:6 * 10, 1:6, `+`)))
})

test_that("14.31, 14.32: rough ground takes from anti-armor fire", {
  expect_lt(anti_armor_shift("rough"), anti_armor_shift("clear"))
  expect_lt(anti_armor_fire(200, anti_armor_shift("rough"), roll = 33), anti_armor_fire(200, 0, roll = 33))
})

test_that("15.76: a side may be engaged or driven back without a loss", {
  rolls <- c(outer(1:6 * 10, 1:6, `+`))
  thrown <- purrr::map(rolls, \(roll) assault_result(9, attacker_roll = roll, defender_roll = roll, capture_rolls = c(1, 1)))
  expect_true(any(purrr::map_lgl(thrown, \(result) result$attacker_loss == 0 && result$engaged)))
  expect_true(any(purrr::map_lgl(thrown, \(result) result$defender_loss == 0 && result$retreat > 0)))
})

test_that("15.86: the share captured is taken of what is eliminated, rounded up", {
  expect_equal(captured_points(10, 33), 4)
  expect_equal(captured_points(0, 50), 0)
})

test_that("15.17: a unit alone in one of two attacking hexes uses its rating in parentheses", {
  flak <- strength_of("Light AA (Bofors 40mm)", 4)
  flak$close_assault_attack <- 5
  flak$close_assault_attack_paren <- TRUE
  raw <- function(game, who) {
    after <- close_assault(game, who, "C2004", attacker_roll = 33, defender_roll = 33, morale_rolls = c(33, 33), capture_rolls = c(1, 1))
    as.numeric(sub(".*: ([0-9]+) against.*", "\\1", grep("raw points", after$log$text, value = TRUE)[1]))
  }
  game <- field() |>
    add_custom_unit("Foot", "Commonwealth", "C2003", foot(9), "infantry", 1) |>
    add_custom_unit("Bofors", "Commonwealth", "C2005", flak, "anti-air", 1) |>
    add_custom_unit("Enemy", "German", "C2004", foot(6, "German"), "infantry", 1)
  expect_equal(raw(game, c("Foot", "Bofors")), raw(game, "Foot") + 20)
})

test_that("19.14, 19.13: a brigade attached to a division brings what is attached to it", {
  game <- field() |>
    add_custom_unit("Division", "Commonwealth", "C2003", category = "headquarters") |>
    add_custom_unit("Brigade", "Commonwealth", "C2003", category = "headquarters") |>
    add_custom_unit("Battalion", "Commonwealth", "C2003", foot())
  for (name in c("Division", "Brigade")) game$units$headquarters[game$units$name == name] <- TRUE
  whole <- tryCatch(attach_unit(attach_unit(game, "Battalion", "Brigade"), "Brigade", "Division"), rule_violation = \(e) e$case)
  expect_true(is.list(whole))
  expect_setequal(sandfront:::with_attached(whole, named(whole, "Division")$unit_id), whole$units$unit_id)
})

test_that("20.48, 20.42: a replacement point attaches for one point, as an assigned unit does", {
  costs <- action_costs()
  expect_equal(costs$cp[costs$action == "attach assigned"], 1)
  game <- field() |>
    add_custom_unit("Foot", "Commonwealth", "C2003", foot(4)) |>
    add_custom_unit("Points", "Commonwealth", "C2003", foot(3), "replacement", 0) |>
    edit_unit("Foot", max_toe = 8) |>
    edit_unit("Points", training = 6)
  after <- absorb_replacements(game, "Foot", "Points", points = 1)
  expect_equal(named(after, "Foot")$cp_spent, 1)
})

test_that("21.13: a rating to the right breaks down more, one to the left less", {
  lost <- function(shift) sum(purrr::map_dbl(c(outer(1:6 * 10, 1:6, `+`)), \(roll) breakdown_check(20, shift, 20, roll)$lost))
  expect_gt(lost(2), lost(0))
  expect_lt(lost(-2), lost(0))
})

test_that("30.21: a light ship fires only at its own hex, a heavy cruiser also at the next", {
  coast <- example_map()$hexes
  coast <- coast$hex[coast$coastal %in% TRUE]
  hex <- coast[1]
  beside <- hex_neighbours(hex)[1]
  game <- field() |>
    add_custom_unit("Foot", "German", beside, foot(6, "German")) |>
    add_ship("Ajax", "CL", 3, 6, hex) |>
    add_ship("York", "CA", 4, 8, hex)
  expect_equal(case_of(bombard_from_sea(game, "Ajax", "Foot", roll = 33)), "30.21")
  expect_no_error(bombard_from_sea(game, "York", "Foot", roll = 33))
})

test_that("35.16: a ground support unit may build landing strips and alighting areas", {
  crew <- tibble::tibble(kind = "sgsu", nation = "Commonwealth", toe = 1)
  expect_true(construction_crew_ok("landing strip", crew))
  expect_true(construction_crew_ok("alighting area", crew))
})

test_that("37.12, 37.11: a plane flies as far as its range and no hex farther", {
  range <- plane_spec("Ju. 87B", 1)$range
  game <- sky()
  expect_no_error(fly_mission(game, "StG", "C2005", "bomb", distance = range))
  expect_equal(case_of(fly_mission(game, "StG", "C2005", "bomb", distance = range + 1)), "37.11")
  expect_equal(flight_distance("C2002", "C2009"), hex_distance("C2002", "C2009"))
})

test_that("39.43: a plane without a rating for the night flies no night mission", {
  game <- sky()
  expect_error(fly_mission(game, "StG", "C2005", "bomb", night = TRUE), class = "rule_violation")
})

test_that("40.51: only planes that can strafe fly the mission", {
  able <- unique(aircraft$plane[purrr::map_lgl(aircraft$plane, \(plane) mission_capable(plane, "strafe"))])
  expect_true("Hurricane Mk. I" %in% able)
  game <- sky() |> add_custom_unit("Foot", "German", "C2005", foot(6, "German")) |> add_planes("Wellington Mk. I", 6, "C2002", squadron = "37 Sqn")
  expect_error(fly_mission(game, "37 Sqn", "C2005", "strafe"), class = "rule_violation")
})

test_that("40.64: strafing takes a share of every kind of supply in a dump", {
  game <- field(air = TRUE, logistics = TRUE) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    add_dump("C2005", "axis", ammunition = 100, fuel = 200, stores = 50, water = 10)
  after <- fly_mission(game, "33 Sqn", "C2005", "strafe") |> strafe_target("33 Sqn", "dump", roll = 66)
  share <- strafe(sum(12 * plane_spec("Hurricane Mk. I", 1)$tacair), "dump", roll = 66)
  expect_gt(share, 0)
  expect_equal(stock(after, "C2005", "axis")$fuel, 200 - ceiling(200 * share / 100))
  expect_equal(stock(after, "C2005", "axis")$ammunition, 100 - ceiling(100 * share / 100))
})

test_that("40.76: suppressing and strafing leave the guns of a flak unit whole", {
  game <- sky() |> add_custom_unit("Light", "German", "C2005", strength_of("Light (20mm and 37mm Flak)", 4, "German")) |>
    add_planes("Blenheim Mk. IV", 12, "C2002", squadron = "55 Sqn") |>
    fly_mission("55 Sqn", "C2005", "bomb") |>
    fly_mission("33 Sqn", "C2005", "flak suppression", count = 12) |>
    fire_flak("C2005", "axis", rolls = c(11, 11))
  expect_equal(toe_of(game, "Light"), 4)
})

test_that("41.68: a raid on a convoy leaves the scheduled reinforcements alone", {
  expect_false(any(c("reinforcement", "reinforcements") %in% names(convoy_losses(c(fuel = 100, stores = 50), 50))))
})

test_that("41.82, 56.18: a box off the map is as far as the chart says", {
  expect_gt(flight_distance("Crete", "C4807"), 0)
  expect_true(is.finite(flight_distance("Crete", "C4807")))
})

test_that("45.64: a fighter that limped home is mended for stores and fuel without a roll", {
  game <- field(air = TRUE, logistics = TRUE) |>
    add_dump("C2002", "commonwealth", ammunition = 100, fuel = 100, stores = 100, water = 100) |>
    add_planes("Bf. 109E", 3, "C2009", "German", "JG 27") |>
    add_planes("Hurricane Mk. I", 2, "C2002", squadron = "33 Sqn") |>
    fly_mission("JG 27", "C2005", "CAP-O") |>
    fly_mission("33 Sqn", "C2005", "CAP-D") |>
    fight_planes("JG 27", "33 Sqn", rolls = c(66, 11, 66, 66, 66)) |>
    return_planes()
  before <- stock(game, "C2002", "commonwealth")
  after <- recover_planes(game, "33 Sqn", rolls = 1)
  spent <- stock(after, "C2002", "commonwealth")
  expect_equal(before$stores - spent$stores, 1)
  expect_equal(before$fuel - spent$fuel, 1)
})

test_that("46.15: five points of Shermans have five anti-air points", {
  tanks <- strength_of("Sherman", 5)
  expect_equal(sum(tanks$anti_air * tanks$toe), 5)
})

test_that("60.33, 60.43, 61.35, 61.71, 62.44, 63.34, 63.44: second and third line trucks are those of the print", {
  trucks <- function(name, air, case) {
    pools <- placed(name, logistics = TRUE, air = air)
    pools <- pools[pools$kind == "trucks" & pools$case == case, ]
    unname(as.matrix(pools[order(pools$medium), c("light", "medium", "heavy")]))
  }
  lines <- function(...) matrix(c(...), ncol = 3, byrow = TRUE)
  expect_equal(trucks("Graziani's Offensive", FALSE, "60.33"), lines(30, 100, 25, 25, 140, 40))
  expect_equal(trucks("Graziani's Offensive", FALSE, "60.43"), lines(10, 20, 0, 0, 40, 10, 15, 40, 5))
  expect_equal(trucks("The Race for Tobruk", TRUE, "61.35"), lines(45, 100, 25, 25, 175, 35))
  expect_equal(trucks("The Race for Tobruk", FALSE, "61.71"), lines(40, 90, 20, 25, 150, 25, 90, 270, 40))
  expect_equal(trucks("Operation Crusader", TRUE, "62.44"), lines(15, 20, 10, 20, 25, 10, 20, 35, 10, 30, 60, 0, 45, 120, 20))
  expect_equal(trucks("The Last Chance", TRUE, "63.34"), lines(0, 100, 60, 200, 725, 225))
  expect_equal(trucks("The Last Chance", TRUE, "63.44"), lines(50, 100, 0, 115, 350, 75))
})

test_that("61.34, 60.46: nobody builds on Malta before the date of the scenario", {
  game <- scenario_game("The Race for Tobruk", logistics = TRUE, air = TRUE)
  expect_equal(case_of(rebuild_air_facility(game, "Luqa", roll = 6)), "61.34")
  game$clock$turn <- 27
  expect_no_error(rebuild_air_facility(game, "Luqa", roll = 6))
  italian <- scenario_game("The Italian Campaign", logistics = TRUE, air = TRUE)
  expect_equal(case_of(rebuild_air_facility(italian, "Luqa", roll = 6)), "60.46")
  italian$clock$turn <- 5
  expect_no_error(rebuild_air_facility(italian, "Luqa", roll = 6))
})

test_that("61.34, 60.46, 62.36, 63.37: Malta starts with the capacity of the scenario", {
  malta <- function(name) {
    game <- scenario_game(name, logistics = TRUE, air = TRUE)
    fields <- game$works[game$works$hex %in% sandfront:::malta_fields, ]
    c(sum(fields$level), sum(fields$max_level))
  }
  expect_equal(malta("Graziani's Offensive")[1], 5)
  expect_equal(malta("The Race for Tobruk")[1], 8)
  expect_equal(malta("Operation Crusader")[1], 14)
  expect_equal(diff(malta("The Last Chance")), 0)
})

test_that("63.35: the Commonwealth has ten dumps, five at most at the front and one at each named hex, and three dummies", {
  game <- scenario_game("The Last Chance", logistics = TRUE, air = TRUE)
  left <- function(state, pool) state$setup_pools$real[state$setup_pools$side == "commonwealth" & state$setup_pools$pool == pool]
  put <- function(state, hex) place_setup_dump(state, "commonwealth", "front line dumps", hex, 10, 10, 10, 10)
  expect_equal(c(left(game, "front line dumps"), left(game, "other dumps")), c(5, 7))
  expect_equal(sum(game$setup_pools$dummy[game$setup_pools$pool == "other dumps" & game$setup_pools$side == "commonwealth"]), 3)
  three <- put(game, "E3002") |> put("E2805") |> put("E2403")
  expect_equal(c(left(three, "front line dumps"), left(three, "other dumps")), c(2, 7))
  two <- put(game, "E3002") |> put("E3002") |> put("E3002")
  expect_equal(left(two, "front line dumps"), 2)
  expect_equal(left(two, "other dumps"), 5)
  expect_equal(case_of(put(two, "E3002")), "63.35")
})

test_that("63.36: two heavy and three light cruisers and four destroyers lie in Alexandria", {
  ships <- scenario_game("The Last Chance")$ships
  expect_equal(c(sum(ships$type == "CA"), sum(ships$type %in% c("CL", "CLAA")), sum(ships$type == "DD")), c(2, 3, 4))
  expect_true(all(ships$hex == "Alexandria"))
})

test_that("64.52: the campaign has its own row on the chart of planes over Malta", {
  expect_no_error(malta_commitment("Campaign Game (64.0, either)", 1))
  expect_false(identical(malta_commitment("Campaign Game (64.0, either)", 3), malta_commitment(setdiff(names(charts[["44.41"]]), "Campaign Game (64.0, either)")[1], 3)))
})

test_that("40.34, 37.24: a squadron scrambles to one hex and flies no more planes than it may", {
  game <- fly_mission(sky(), "StG", "C2005", "bomb", count = 5, aim = "units") |> on("air assignment")
  other <- add_planes(game, "Ju. 87B", 9, "C2009", "German", "StG 2") |> fly_mission("StG 2", "C2006", "bomb", aim = "units")
  up <- assign_scramble(other, "33 Sqn", 8) |> scramble_planes("33 Sqn", "C2005", roll = 1)
  again <- assign_scramble(up, "33 Sqn", 4)
  expect_equal(case_of(scramble_planes(again, "33 Sqn", "C2006", roll = 1)), "40.34")
  expect_equal(case_of(fly_mission(assign_scramble(other, "33 Sqn", 8), "33 Sqn", "C2005", "CAP-O", count = 5)), "37.24")
  vain <- assign_scramble(other, "33 Sqn", 8) |> scramble_planes("33 Sqn", "C2005", roll = 6)
  expect_equal(case_of(fly_mission(vain, "33 Sqn", "C2005", "CAP-O", count = 5)), "37.24")
})

test_that("15.55, 15.53: a division whose brigade headquarters are away is a shell in close assault", {
  game <- field() |> add_custom_unit("Division", "Commonwealth", "C2003", category = "headquarters", stacking = 5)
  for (name in c("A", "B", "C")) game <- add_custom_unit(game, name, "Commonwealth", "C2003", category = "headquarters", stacking = 2)
  game$units$headquarters <- TRUE
  brigades <- game$units$name != "Division"
  game$units$assigned_to[brigades] <- named(game, "Division")$unit_id
  share <- function(state) sandfront:::unit_share(state, named(state, "Division")$unit_id)
  expect_true(is_shell("division", share(game)))
  game$units$attached_to[brigades] <- named(game, "Division")$unit_id
  expect_false(is_shell("division", share(game)))
})

test_that("14.54, 22.42: a captured tank is towed and repaired like any other destroyed one", {
  game <- field(logistics = TRUE) |>
    add_custom_unit("Foot", "Italian", "C2005", foot(6, "Italian")) |>
    add_custom_unit("Trucks", "Italian", "C2005", trucks = c(0, 10, 10), category = "truck") |>
    add_dump("C2006", "axis", fuel = 50, stores = 50) |>
    worked("C2006", "temporary repair facility", 1, "axis")
  game$vehicles <- tibble::tibble(hex = "C2005", nation = "Commonwealth", model = "Matilda Mk.II", holder = "axis", status = "destroyed", toe = 2,
                                  towed_stage = FALSE, towed_phase = FALSE)
  towed <- tow_vehicles(game, "C2005", "Matilda Mk.II", c("C2005", "C2006"), side = "axis")
  expect_equal(towed$vehicles$hex, "C2006")
  towed$vehicles[c("towed_stage", "towed_phase")] <- FALSE
  mended <- repair_vehicles(towed, "C2006", "Matilda Mk.II", "destroyed", "temporary", "axis", roll = 1)
  expect_lt(stock(mended, "C2006", "axis")$fuel, 50)
})

test_that("19.22, 19.21: a unit whose parent is gone may be assigned to another", {
  game <- field() |>
    add_custom_unit("Old", "Italian", "C2003", category = "headquarters", stacking = 2) |>
    add_custom_unit("New", "Italian", "C2003", category = "headquarters", stacking = 2) |>
    add_custom_unit("Foot", "Italian", "C2003", foot(6, "Italian"))
  game$units$headquarters[1:2] <- TRUE
  game$units$assigned_to[3] <- game$units$unit_id[1]
  game$units$attached_to[3] <- game$units$unit_id[2]
  expect_error(assign_unit(game, "Foot", "New"), class = "rule_violation")
  game$units$active[1] <- FALSE
  expect_equal(named(assign_unit(game, "Foot", "New"), "Foot")$assigned_to, game$units$unit_id[2])
})

test_that("34.23, 34.16: a better pilot shoots down more", {
  fighter <- tibble::tibble(tacair = 4, pilot = 0, maneuver = 30, fighter = TRUE, armed = TRUE)
  target <- dplyr::mutate(fighter, bonus = 0, dive = FALSE)
  downed <- function(pilot) sum(purrr::map_lgl(c(outer(1:6 * 10, 1:6, `+`)), \(roll) {
    fought <- purrr::map(list(c(roll, 66), c(66, roll)), \(rolls) air_battle(dplyr::mutate(fighter, pilot = .env$pilot), target, rolls = rolls))
    any(purrr::map_lgl(fought, \(result) result$shot_down[result$side == "defender"]))
  }))
  expect_gt(downed(4), downed(0))
})

test_that("41.84, 41.36: over Tripoli and Tunisia a raid on the fields hits planes and leaves the field", {
  game <- field(air = TRUE, turn = 60) |>
    add_planes("Wellington Mk. IV", 12, "Malta", squadron = "37 Sqn") |>
    add_planes("Ju. 87B", 20, "Tripoli", "German", "StG")
  before <- game$works
  after <- fly_mission(game, "37 Sqn", "Tripoli", "bomb", aim = "air facility") |> drop_bombs("37 Sqn", "air facility", roll = 66)
  expect_equal(after$works, before)
  expect_lt(sum(after$planes$count[after$planes$squadron == "StG"]), 20)
})

test_that("39.14, 40.0: a squadron flies one mission in an operations stage", {
  game <- sky() |> fly_mission("33 Sqn", "C2005", "CAP-O", count = 12) |> return_planes()
  expect_error(fly_mission(game, "33 Sqn", "C2005", "CAP-O", count = 12), class = "rule_violation")
})

test_that("42.26, 38.31: a plane needs a refit after reconnaissance", {
  game <- field(air = TRUE) |> add_custom_unit("Foot", "German", "C2005", foot(6, "German")) |> add_planes("167 Maryland", 6, "C2002", squadron = "459 Sqn")
  after <- fly_mission(game, "459 Sqn", "C2005", "reconnaissance") |> return_planes()
  expect_equal(sum(after$planes$refitted), 0)
})

test_that("45.13, 46.23, 41.44: scrambles come before air combat, that before flak, and flak before the bombs", {
  steps <- unique(sequence_of_play(TRUE, TRUE)$key)
  order <- match(c("air assignment", "air combat", "flak", "air missions"), steps)
  expect_false(anyNA(order))
  expect_false(is.unsorted(order))
})

test_that("58.41, 59.61: without the air game the trucks of the air facilities are left out", {
  trucks <- function(air) sum(grepl("air facilities", placed("The Last Chance", logistics = TRUE, air = air)$pool))
  expect_equal(trucks(FALSE), 0)
  expect_gt(trucks(TRUE), 0)
})

test_that("63.34, 63.35: the truck and supply totals are those of the print", {
  pools <- placed("The Last Chance", logistics = TRUE, air = TRUE)
  own <- pools[pools$side == "commonwealth", ]
  expect_equal(unlist(own[own$pool == "front line dumps", c("ammunition", "fuel", "stores", "water")], use.names = FALSE), c(2500, 2000, 1500, 1500))
  expect_equal(unlist(own[own$pool == "other dumps", c("ammunition", "fuel", "stores", "water")], use.names = FALSE), c(1000, 3000, 500, 2000))
})

test_that("6.16: points that are not used are gone in the next stage", {
  game <- field() |> add_custom_unit("Foot", "Commonwealth", "C2003", foot()) |> edit_unit("Foot", cp_spent = 3)
  later <- sandfront:::end_stage(game)
  expect_equal(named(later, "Foot")$cp_spent, 0)
  expect_equal(unit_cpa(later, "Foot"), unit_cpa(game, "Foot"))
})

test_that("24.14, 51.14: builders eat their own stores beside those of the work", {
  expect_gt(stores_use(1, "engineer"), 0)
  expect_gt(construction_plan("fortification")$stores, 0)
})

test_that("58.1, 41.34: coastal shipping is no target", {
  game <- sky() |> fly_mission("StG", "C2005", "bomb", aim = "units")
  expect_error(drop_bombs(game, "StG", "coastal ship", roll = 66), class = "rule_violation")
})

test_that("16.0, 16.21: the side that made a close assault sends no patrol in that stage", {
  game <- field() |>
    add_custom_unit("Cars", "Commonwealth", "C2003", strength_of("Stuart M3", 6), "recce") |>
    add_custom_unit("Foot", "Commonwealth", "C2005", foot(9)) |>
    add_custom_unit("Enemy", "Italian", "C2006", foot(6, "Italian")) |>
    add_custom_unit("Post", "Italian", "C2004", foot(6, "Italian"))
  expect_true("16.7" %in% send_patrol(game, "Cars", "C2004", rolls = c(1, 1, 1))$log$case)
  fought <- close_assault(game, "Foot", "C2006", attacker_roll = 33, defender_roll = 33, morale_rolls = c(33, 33), capture_rolls = c(1, 1))
  expect_equal(case_of(send_patrol(fought, "Cars", "C2004", rolls = c(1, 1, 1))), "16.21")
})

test_that("17.53: a whole hex may surrender to one company", {
  game <- field() |>
    add_custom_unit("Company", "Commonwealth", "C2003", foot(1), stacking = 0) |>
    add_custom_unit("Battalion", "Italian", "C2004", foot(9, "Italian"))
  after <- voluntary_surrender(game, "C2004", "Company")
  expect_false(named(after, "Battalion")$active)
  expect_equal(sum(after$prisoners$points), 9)
})

test_that("39.38, 46.3: flak forces planes to turn back", {
  thrown <- purrr::map_dbl(1:6 * 11, \(roll) flak(14, "other", planes = 12, rolls = c(66, roll))$aborted)
  expect_gt(max(thrown), 0)
  game <- field(air = TRUE) |>
    add_planes("He. 111", 12, "C2009", "German", "KG 26") |>
    add_custom_unit("Flak", "Commonwealth", "C2005", strength_of("Heavy AA (3.7\")", 4)) |>
    fly_mission("KG 26", "C2005", "bomb", aim = "units")
  back <- purrr::map_dbl(1:6 * 11, \(roll) {
    after <- fire_flak(game, "C2005", "commonwealth", rolls = c(66, roll))
    sum(after$planes$count[after$planes$mission %in% "aborted"])
  })
  expect_gt(max(back), 0)
})

test_that("42.15: transfers are flown in operations stages only", {
  game <- worked(sky(), "C2005", "airfield") |> on("malta raid")
  expect_equal(case_of(fly_mission(game, "33 Sqn", "C2005", "transfer")), "5.2")
})

test_that("46.12, 15.17: an 88mm gun has a defensive rating of its own", {
  heavy <- strength_of("Heavy (88mm Flak)", 1, "German")
  expect_false(heavy$close_assault_defense_paren)
  expect_gt(heavy$close_assault_defense, 0)
})

test_that("60.5: the fields in Egypt are Commonwealth and those in Libya Italian", {
  works <- scenario_game("Graziani's Offensive", logistics = TRUE, air = TRUE)$works
  fields <- works[works$kind %in% c("airfield", "landing strip") & grepl("^[A-E]\\d{4}$", works$hex), ]
  expect_setequal(fields$side, c("axis", "commonwealth"))
  expect_true(all(fields$side[substr(fields$hex, 1, 1) %in% c("A", "B")] == "axis"))
  expect_true(all(fields$side[substr(fields$hex, 1, 1) %in% c("D", "E")] == "commonwealth"))
})

test_that("38.42, 38.47: arming takes ammunition from the field", {
  game <- field(air = TRUE, logistics = TRUE) |>
    add_planes("Swordfish Mk. I", 12, "C2002", squadron = "815 Sqn", refitted = 0, fuelled = 0) |>
    add_sgsu("815 Sqn", "C2002") |>
    worked("C2002", "airfield") |>
    add_dump("C2002", "commonwealth", ammunition = 100, fuel = 500, stores = 100, water = 100)
  game$planes$armed <- 0
  armed <- ready_planes(game, "815 Sqn", roll = 1)
  expect_gt(sum(armed$planes$armed), 0)
  expect_lt(stock(armed, "C2002", "commonwealth")$ammunition, 100)
})

test_that("42.12, 40.27: fighters on patrol meet planes on a transfer in the segment in which they fly", {
  game <- worked(field(air = TRUE), "C2003", "airfield", side = "axis") |>
    add_planes("Ju. 87B", 3, "C2009", "German", "StG") |>
    add_planes("Hurricane Mk. I", 3, "C2002", squadron = "33 Sqn") |>
    fly_mission("33 Sqn", "C2006", "CAP-O") |>
    fly_mission("StG", "C2003", "transfer")
  met <- intercept_mission(game, "33 Sqn", "StG", path = sprintf("C20%02d", 9:3), rolls = c(66, 11, 66, 66, 66, 66))
  arrived <- met$planes[met$planes$squadron == "StG", ]
  expect_equal(sum(arrived$count), 2)
  expect_true(all(is.na(arrived$mission)) && all(arrived$base == "C2003"))
  expect_error(intercept_mission(game, "33 Sqn", "StG", path = c("C2209", "C2208"), rolls = rep(66, 6)), class = "rule_violation")
})

test_that("40.94: a patrol by night is marked as one", {
  game <- add_planes(field(air = TRUE), "Beaufighter Mk. IF", 6, "C2002", squadron = "89 Sqn")
  night <- fly_mission(game, "89 Sqn", "C2005", "CAP-O", night = TRUE)
  day <- fly_mission(game, "89 Sqn", "C2005", "CAP-O")
  expect_true(any(night$marks$mark == "night"))
  expect_false(any(day$marks$mark == "night"))
})

test_that("44.3: no unit goes to Malta by land or by sea", {
  game <- field() |> add_custom_unit("Foot", "Italian", "Tripoli", foot(6, "Italian"))
  expect_error(off_map_move(game, "Foot", "Malta"), class = "rule_violation")
  expect_equal(case_of(move_by_sea(game, "Foot")), "30.5")
})
