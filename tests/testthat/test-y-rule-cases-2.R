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

test_that("39.43, 39.42: a plane flies by day unless it is sent by night, and only with a rating for the night", {
  game <- field(air = TRUE) |> add_planes("Wellington Mk. I", 6, "C2002", squadron = "37 Sqn") |> add_planes("Ju. 87B", 9, "C2009", "German", "StG")
  dark <- function(state) any(state$marks$mark == "night")
  expect_false(dark(fly_mission(game, "37 Sqn", "C2009", "bomb", aim = "port")))
  expect_true(dark(fly_mission(game, "37 Sqn", "C2009", "bomb", aim = "port", night = TRUE)))
  expect_equal(case_of(fly_mission(game, "StG", "C2002", "bomb", aim = "port", night = TRUE)), "39.42")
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
  expect_equal(stock(after, "C2005", "axis")$stores, 50 - ceiling(50 * share / 100))
  expect_equal(stock(after, "C2005", "axis")$water, 10 - ceiling(10 * share / 100))
})

test_that("40.76: strafing leaves the guns of a flak unit whole, bombing does not", {
  game <- field(air = TRUE) |>
    add_custom_unit("Light", "German", "C2005", strength_of("Light (20mm and 37mm Flak)", 4, "German")) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    add_planes("Wellington Mk. I", 12, "C2002", squadron = "37 Sqn")
  shot <- fly_mission(game, "33 Sqn", "C2005", "strafe", aim = "infantry")
  expect_equal(case_of(strafe_target(shot, "33 Sqn", "infantry", "Light", roll = 66)), "40.54")
  bombed <- fly_mission(game, "37 Sqn", "C2005", "bomb", aim = "flak") |> drop_bombs("37 Sqn", "flak", "Light", roll = 66)
  expect_lt(toe_of(bombed, "Light"), 4)
})

test_that("41.82: the distance to Tripoli is the charted one to the map plus the hexes flown on the map", {
  charted <- flight_distance("Tripoli", "A2109")
  expect_true(is.finite(charted) && charted > 0)
  expect_equal(flight_distance("C4807", "Tripoli"), min(purrr::map_dbl(c("C4807"), \(hex) flight_distance("Tripoli", hex))))
  expect_gt(flight_distance("C4807", "Tripoli"), charted)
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
  game <- scenario_game("The Last Chance", map = printed_map(), logistics = TRUE, air = TRUE)
  row <- function(state, pool) state$setup_pools[state$setup_pools$side == "commonwealth" & state$setup_pools$pool == pool, ]
  left <- function(state) c(row(state, "front line dumps")$real, row(state, "other dumps")$real)
  put <- function(state, hex, each = 10) place_setup_dump(state, "commonwealth", "front line dumps", hex, each, each, each, each)
  front <- setdiff(sandfront:::front_line(game), hex_id(c("E3002", "E2805", "E2403")))
  expect_equal(left(game), c(5, 7))
  expect_equal(row(game, "other dumps")$dummy, 3)
  posted <- put(game, "E3002") |> put("E2805") |> put("E2403")
  expect_equal(left(posted), c(2, 7))
  loose <- purrr::reduce(front[1:2], put, .init = game)
  expect_equal(left(loose), c(3, 5))
  expect_equal(case_of(put(loose, front[3])), "63.35")
  more <- put(loose, front[1], 20)
  expect_equal(left(more), left(loose))
  expect_equal(row(more, "front line dumps")$fuel, 2000 - 40)
  last <- put(posted, front[1])
  expect_equal(left(last)[1], 1)
  expect_equal(left(put(last, "E3002")), left(last))
})

test_that("63.81: without the air game the dumps hold less", {
  pools <- placed("The Last Chance", logistics = TRUE, air = FALSE)
  own <- pools[pools$side == "commonwealth", ]
  held <- function(pool) unlist(own[own$pool == pool, c("ammunition", "fuel", "stores", "water")], use.names = FALSE)
  expect_equal(held("front line dumps"), c(2250, 1750, 1500, 1250))
  expect_equal(held("other dumps"), c(500, 2000, 400, 1600))
})

test_that("63.82: thirteen supply units stand on the front line, one at each named hex, and two more than two hexes behind it", {
  game <- scenario_game("The Last Chance", map = printed_map())
  own <- game$supplies$side == "commonwealth" & game$supplies$kind == "supply unit"
  expect_equal(sum(own), 0)
  put <- function(state, hex) place_setup_supply_unit(state, "commonwealth", "front line", hex)
  ten <- purrr::reduce(rep("E3002", 11), \(state, hex) { state$supplies <- state$supplies[state$supplies$hex != "E3002", ]; put(state, "E2805") |> (\(s) { s$supplies$hex[s$supplies$hex == "E2805"] <- "E3002"; s })() }, .init = game)
  expect_equal(case_of(put(ten, "E3002")), "63.82")
  expect_no_error(put(ten, "E2805") |> put("E2403"))
  line <- sandfront:::front_line(game)
  east <- game$map$hexes$hex[substr(game$map$hexes$hex, 1, 1) == "E" & !is.na(game$map$hexes$terrain)]
  gap <- purrr::map_dbl(east, \(hex) min(hex_distance(hex, line)))
  behind <- function(hex) place_setup_supply_unit(game, "commonwealth", "rear", hex)
  expect_equal(case_of(behind(east[gap == 2][1])), "63.82")
  expect_no_error(behind(east[gap == 3 & !sandfront:::is_sea(east)][1]))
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

test_that("39.14, 40.0: a squadron flies one mission in an operations stage, and again in the next", {
  game <- sky() |> fly_mission("33 Sqn", "C2005", "CAP-O", count = 12) |> return_planes()
  ready <- function(state) { state$planes[c("refitted", "fuelled", "armed")] <- state$planes$count; state }
  expect_equal(case_of(fly_mission(game, "33 Sqn", "C2005", "CAP-O", count = 12)), "37.15")
  expect_no_error(fly_mission(ready(sandfront:::end_stage(game)), "33 Sqn", "C2005", "CAP-O", count = 12))
})

test_that("42.26, 38.31: a plane needs a refit after reconnaissance", {
  game <- field(air = TRUE) |> add_custom_unit("Foot", "German", "C2005", foot(6, "German")) |> add_planes("167 Maryland", 6, "C2002", squadron = "459 Sqn")
  after <- fly_mission(game, "459 Sqn", "C2005", "reconnaissance") |> return_planes()
  expect_equal(sum(after$planes$refitted), 0)
})

test_that("45.13, 46.23: scrambles come before air combat, that before flak, and flak before the bombs", {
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

test_that("58.1, 41.34: coastal shipping is no target, nor is a kind of target that the charts do not list", {
  bomb <- function(aim) fly_mission(sky(), "StG", "C2005", "bomb", aim = aim)
  expect_equal(case_of(bomb("coastal shipping")), "41.34")
  expect_equal(case_of(bomb("infantry")), "41.12")
  expect_no_error(bomb("port"))
  expect_equal(case_of(fly_mission(sky(), "33 Sqn", "C2005", "strafe", count = 6, aim = "units")), "40.52")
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

test_that("37.24: a squadron scrambles only from a facility that can still handle it", {
  game <- sky() |> add_planes("Hurricane Mk. I", 12, "C2002", squadron = "80 Sqn") |> fly_mission("StG", "C2005", "bomb", aim = "units")
  game$works <- tibble::tibble(hex = "C2002", kind = "airfield", level = 1, max_level = 6, side = "commonwealth")
  flown <- fly_mission(game, "33 Sqn", "C2005", "CAP-O", count = 12) |> on("air assignment")
  expect_equal(case_of(assign_scramble(flown, "80 Sqn")), "37.24")
  waiting <- assign_scramble(on(game, "air assignment"), "80 Sqn")
  expect_equal(case_of(fly_mission(waiting, "33 Sqn", "C2005", "CAP-O", count = 12)), "37.24")
  expect_no_error(scramble_planes(waiting, "80 Sqn", "C2005", roll = 1))
  waiting$works$level <- 0
  expect_equal(case_of(assign_scramble(waiting, "33 Sqn")), "37.24")
})

test_that("42.12: all planes that were sent to a field are met there", {
  game <- sky()
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2003", kind = "airfield", level = 6, max_level = 6, side = "axis"))
  sent <- fly_mission(game, "StG", "C2003", "transfer", count = 5) |> fly_mission("StG", "C2003", "transfer", count = 2)
  rows <- sandfront:::in_transfer(sent, "StG")
  expect_equal(sort(sent$planes$count[rows]), c(2, 5))
  shot <- sent
  shot$planes$count[rows[1]] <- 0
  expect_equal(shot$planes$count[sandfront:::in_transfer(shot, "StG")], sent$planes$count[rows[2]])
})

test_that("42.12, 40.27: patrol fighters meet the planes on their way to one field, not those of another flight or on the ground", {
  game <- worked(field(air = TRUE), "C2003", "airfield", side = "axis") |>
    worked("C2005", "airfield", side = "axis") |>
    add_planes("Ju. 87B", 3, "C2003", "German", "StG") |>
    add_planes("Ju. 87B", 9, "C2009", "German", "StG") |>
    add_planes("Hurricane Mk. I", 3, "C2002", squadron = "33 Sqn") |>
    fly_mission("33 Sqn", "C2006", "CAP-O")
  game$planes <- game$planes[order(game$planes$base != "C2009"), ]
  game <- fly_mission(game, "StG", "C2003", "transfer", count = 5) |> fly_mission("StG", "C2005", "transfer", count = 2)
  met <- intercept_mission(game, "33 Sqn", "StG", path = sprintf("C20%02d", 9:3), rolls = c(66, 11, 66, 66, 66, 66, 66, 66, 66, 66, 66, 66))
  at <- function(state, base) sort(state$planes$count[state$planes$squadron == "StG" & state$planes$base == base & state$planes$count > 0])
  expect_equal(at(met, "C2005"), 2)
  expect_equal(at(met, "C2003"), c(3, 4))
})

test_that("62.33, 62.43: the crews and fields of Operation Crusader are those of the print", {
  game <- scenario_game("Operation Crusader", map = printed_map(), logistics = TRUE, air = TRUE)
  crews <- function(nation) {
    own <- game$setup_pilots[game$setup_pilots$nation == nation & !game$setup_pilots$malta, ]
    own$left[order(-own$rating)]
  }
  expect_equal(crews("Commonwealth"), c(1, 5, 15, 20))
  expect_equal(crews("German"), c(1, 2, 3, 6, 12))
  expect_equal(crews("Italian"), c(5, 11))
  expect_equal(unname(game$setup_crews[c("Italian", "German")]), c(23, 33))
  expect_equal(sum(game$works$kind == "airfield" & game$works$side == "axis"), 9)
  put <- function(state, hex) place_setup_work(state, "commonwealth", "Giarabub landing strips", hex)
  expect_false("C1014" %in% game$works$hex)
  both <- put(game, "C1014") |> put("C0919")
  expect_equal(case_of(put(both, "C0718")), "62.33")
  expect_equal(case_of(put(game, "C1015")), "62.33")
  fields <- function(side, kind) sort(setdiff(game$works$hex[game$works$side == side & game$works$kind == kind & grepl("^[A-E]", game$works$hex)], c(sandfront:::hexes_of("Alexandria"), sandfront:::hexes_of("Cairo"))))
  expect_setequal(fields("commonwealth", "airfield"), c("D3520", "D3323", "E3212", "C4807"))
  expect_setequal(fields("commonwealth", "landing strip"), c("D3516", "D3418", "D3329", "D3227"))
  expect_setequal(fields("axis", "airfield"), c("A4829", "B5925", "B5229", "B4933", "C4414", "B5526", "A4827", "B5504", "B5410"))
  pools <- game$setup_pools
  expect_equal(pools$real[pools$case == "62.43" & pools$side == "axis" & pools$kind %in% c("landing strip", "flying boat basin")], c(3, 1))
  expect_equal(pools$real[pools$case == "62.33" & pools$kind == "flying boat basin"], 1)
})

test_that("60.41: three broken down cruiser tanks stand in Alexandria", {
  wrecks <- scenario_game("Graziani's Offensive")$vehicles
  own <- wrecks[wrecks$nation == "Commonwealth", ]
  expect_equal(stats::setNames(own$toe, own$model)[c("A9 Cruiser", "A10 Cruiser")], c(`A9 Cruiser` = 2, `A10 Cruiser` = 1))
  expect_true(all(own$hex %in% sandfront:::hexes_of("Alexandria")))
})

test_that("64.3: a campaign starts with the forces of the scenario of its date", {
  forces <- function(name) sort(scenario_game(name)$units$name)
  expect_equal(forces("Full campaign"), forces("Graziani's Offensive"))
  expect_equal(forces("Short campaign"), forces("The Race for Tobruk"))
})

test_that("12.35: artillery fires at the hexes next to it and at no other", {
  game <- field() |>
    add_custom_unit("Guns", "German", "C2005", strength_of("10.5cm (leFH18) Light Field Howitzer", 4, "German")) |>
    add_custom_unit("Near", "Commonwealth", "C2006", foot(6)) |>
    add_custom_unit("Far", "Commonwealth", "C2008", foot(6))
  shoot <- function(target) fire_barrage(on(game, "barrage", "axis"), "Guns", target, roll = 33)
  expect_no_error(shoot("Near"))
  expect_equal(case_of(shoot("Far")), "12.31")
})

test_that("41.44, 39.41: the regular missions over a hex are resolved before the night ones", {
  game <- field(air = TRUE) |>
    add_custom_unit("Foot", "German", "C2005", foot(6, "German")) |>
    add_dump("C2005", "axis", ammunition = 100) |>
    worked("C2005", "fortification", 2, "axis") |>
    add_planes("Wellington Mk. I", 6, "C2002", squadron = "37 Sqn") |>
    add_planes("Blenheim Mk. IV", 6, "C2002", squadron = "55 Sqn") |>
    fly_mission("37 Sqn", "C2005", "bomb", aim = "fortification", night = TRUE) |>
    fly_mission("55 Sqn", "C2005", "bomb", aim = "dump")
  first <- drop_bombs(game, "55 Sqn", "dump", roll = 33)
  expect_no_error(drop_bombs(first, "37 Sqn", "fortification", roll = 33))
  expect_equal(case_of(drop_bombs(game, "37 Sqn", "fortification", roll = 33)), "41.44")
  expect_no_error(drop_bombs(abort_mission(game, "55 Sqn"), "37 Sqn", "fortification", roll = 33))
  axis <- add_planes(game, "Bf. 109E", 6, "C2006", "German", "JG")
  only <- function(dark) { axis$planes <- axis$planes[!axis$planes$squadron %in% if (dark) "55 Sqn" else "37 Sqn", ]; axis }
  expect_equal(case_of(scramble_planes(only(TRUE), "JG", "C2005", roll = 1)), "39.43")
  expect_no_error(scramble_planes(only(FALSE), "JG", "C2005", roll = 1))
})

test_that("24.14, 51.14: builders eat like any other unit beside the stores of the work", {
  game <- field(logistics = TRUE) |>
    add_custom_unit("RE", "Commonwealth", "C2005", strength_of("m", 3, "Commonwealth"), "engineer") |>
    add_dump("C2005", "commonwealth", ammunition = 100, stores = 100)
  eaten <- function(state) stock(state, "C2005", "commonwealth")$stores - stock(sandfront:::spend_stores(state), "C2005", "commonwealth")$stores
  expect_gt(eaten(game), 0)
  building <- begin_construction(game, "minefield", "RE")
  expect_equal(eaten(building), eaten(game))
  expect_equal(stock(building, "C2005", "commonwealth")$stores, 100 - construction_plan("minefield")$stores)
})

test_that("10.28: a second unit that controls a hex changes nothing", {
  one <- field() |> add_custom_unit("Panzer", "German", "C2005", strength_of("m", 12, "German"), "tank", 2)
  two <- add_custom_unit(one, "Second", "German", "C2106", strength_of("m", 12, "German"), "tank", 2) |>
    add_custom_unit("Cars", "Commonwealth", "C2007", strength_of("Stuart M3", 6), "recce")
  one <- add_custom_unit(one, "Cars", "Commonwealth", "C2007", strength_of("Stuart M3", 6), "recce")
  cost <- function(game) named(move_unit(on(game, "movement"), "Cars", "C2006"), "Cars")$cp_spent
  expect_true(all(hexes_adjacent("C2006", c("C2005", "C2106"))))
  expect_equal(cost(two), cost(one))
})

test_that("32.55: motorization points take no breakdown check, trucks do", {
  game <- field() |>
    add_supply_unit("C2002", "commonwealth", name = "S1", motorization = 30) |>
    add_custom_unit("Convoy", "Commonwealth", "C2002", trucks = c(0, 30, 0), category = "truck") |>
    edit_unit("Convoy", bp = 60)
  after <- check_breakdowns(on(move_supply_unit(game, "S1", c("C2003", "C2004")), "breakdown"), "Convoy", rolls = 66)
  expect_equal(supply_units(after)$motorization, 30)
  expect_lt(named(after, "Convoy")$medium, 30)
})

test_that("34.24: a fighter on reconnaissance starts no air combat and drops no bombs", {
  scouts <- dplyr::filter(aircraft, class == "fighter", !is.na(reconnaissance))
  scouts <- scouts[purrr::map2_lgl(scouts$plane, scouts$configuration, \(plane, line) mission_capable(plane, "reconnaissance", line)), ]
  expect_gt(nrow(scouts), 0)
  expect_false(any(purrr::map2_lgl(scouts$plane, scouts$configuration, \(plane, line) may_start_air_combat(plane, line, "reconnaissance"))))
  game <- field(air = TRUE) |>
    add_custom_unit("Foot", if (scouts$nation[1] == "Commonwealth") "German" else "Commonwealth", "C2005", foot()) |>
    add_planes(scouts$plane[1], 6, "C2002", scouts$nation[1], "Scouts") |>
    fly_mission("Scouts", "C2005", "reconnaissance", configuration = scouts$configuration[1])
  expect_equal(case_of(drop_bombs(game, "Scouts", "units", "Foot", roll = 66)), "41.0")
})

test_that("61.72, 61.73, 62.62, 62.63, 63.83: the supply units of the scenarios without logistics are those of the print", {
  own <- function(name, air, side) {
    game <- scenario_game(name, map = printed_map(), air = air)
    pools <- game$setup_pools[game$setup_pools$side == side & game$setup_pools$kind %in% c("supply unit", "depot"), ]
    stands <- game$supplies[game$supplies$side == side & game$supplies$kind %in% c("supply unit", "depot"), ]
    c(sum(pools$real), sum(pools$dummy), nrow(stands))
  }
  expect_equal(own("The Race for Tobruk", FALSE, "axis"), c(10, 3, 8))
  expect_equal(own("The Race for Tobruk", FALSE, "commonwealth"), c(9, 4, 10))
  expect_equal(own("The Race for Tobruk", TRUE, "axis"), c(11, 3, 8))
  expect_equal(own("The Race for Tobruk", TRUE, "commonwealth"), c(10, 4, 10))
  expect_equal(own("Operation Crusader", FALSE, "commonwealth"), c(4, 2, 18))
  expect_equal(own("Operation Crusader", TRUE, "axis") - own("Operation Crusader", FALSE, "axis"), c(0, 0, 9))
  expect_equal(own("Operation Crusader", TRUE, "commonwealth") - own("Operation Crusader", FALSE, "commonwealth"), c(0, 0, 8))
  expect_equal(own("The Last Chance", TRUE, "axis") - own("The Last Chance", FALSE, "axis"), c(9, 0, 2))
  expect_equal(own("The Last Chance", TRUE, "commonwealth"), c(17, 0, 0))
  load <- function(name, air, side, pool) unlist(scenario_game(name, map = printed_map(), air = air)$setup_pools |> (\(p) p[p$side == side & p$pool == pool, c("ammunition", "fuel")])(), use.names = FALSE)
  expect_equal(load("The Race for Tobruk", FALSE, "axis", "supply units"), c(40, 60))
  expect_equal(load("The Race for Tobruk", FALSE, "commonwealth", "supply units"), c(40, 25))
  expect_equal(load("The Race for Tobruk", TRUE, "axis", "air facilities"), c(20, 30))
  expect_equal(load("The Race for Tobruk", TRUE, "commonwealth", "air facilities"), c(40, 60))
  expect_equal(load("The Last Chance", TRUE, "commonwealth", "depots"), c(40, 180))
  expect_equal(load("The Last Chance", TRUE, "axis", "air facilities"), c(30, 50))
  tobruk <- scenario_game("The Race for Tobruk", map = printed_map())
  two <- purrr::reduce(c("B4004", "B4004"), \(state, hex) place_setup_supply_unit(state, "commonwealth", "supply units", hex), .init = tobruk)
  expect_equal(case_of(place_setup_supply_unit(two, "commonwealth", "supply units", "B4004")), "61.72")
  road <- sandfront:::road_between(tobruk$map, "A1816", "A2703")
  off <- setdiff(hex_neighbours(road[5]), c(road, tobruk$map$hexes$hex[is.na(tobruk$map$hexes$terrain)]))
  expect_no_error(place_setup_supply_unit(tobruk, "axis", "supply units", road[5]))
  expect_equal(case_of(place_setup_supply_unit(tobruk, "axis", "supply units", purrr::discard(off, sandfront:::is_sea)[1])), "61.72")
  strips <- scenario_game("Operation Crusader", map = printed_map(), air = TRUE) |> place_setup_work("commonwealth", "Giarabub landing strips", "C0919")
  fed <- strips$supplies[strips$supplies$hex == "C0919", ]
  expect_equal(c(fed$ammunition, fed$fuel), c(5, 15))
  crusader <- scenario_game("Operation Crusader", map = printed_map())
  expect_error(place_setup_supply_unit(crusader, "commonwealth", "Group 1", "D3714"), class = "rule_violation")
  one <- place_setup_supply_unit(crusader, "commonwealth", "Group 1", "C3532")
  expect_equal(case_of(place_setup_supply_unit(one, "commonwealth", "Group 1", "C3532")), "62.62")
})

test_that("47.63: with abstract supply a search that succeeds learns what the convoy carries", {
  game <- game_new(example_map(), turn = 41, air = TRUE, strict = FALSE)
  game <- sandfront:::set_mark(game, "axis", "supply units due 42", 2, "game")
  game <- sandfront:::set_mark(game, "axis", "depots due 42", 1, "game")
  game$pool <- dplyr::bind_rows(game$pool, tibble::tibble(nation = c("German", "Italian", "German"), item = c("Pz III H", "Infantry", "Recce"), points = c(4, 7, 2),
                                                          arrives_turn = 42, arrives_stage = 1, arrived = FALSE))
  game <- plan_abstract_convoy(game, 2, supply_units = 2, depots = 1, motorization = 25)
  game$clock$turn <- 42
  game <- add_planes(game, "167 Maryland", 6, "Luqa", squadron = "Scouts") |> fly_mission("Scouts", "lane 2", "convoy reconnaissance")
  found <- reconnoitre_lane(game, "Scouts", 2, roll = 11)
  missed <- reconnoitre_lane(game, "Scouts", 2, roll = 66)
  expect_equal(c(any(found$convoys$spotted), any(missed$convoys$spotted)), c(TRUE, FALSE))
  expect_match(tail(found$log$text, 1), "2 regular supply units, 1 depots, 25 motorization points and replacement points: 4 tanks, 7 infantry, 0 guns, 2 recce")
  expect_true("47.63" %in% found$log$case)
  expect_false("47.63" %in% missed$log$case)
})

test_that("32.56: motorization points are captured with their supply unit", {
  game <- field() |>
    add_supply_unit("C2004", "axis", name = "S1", motorization = 30) |>
    add_custom_unit("Tanks", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 6), "tank") |>
    add_supply_unit("C2003", "commonwealth", name = "S2")
  taken <- supply_units(move_unit(on(game, "movement"), "Tanks", "C2004"), "commonwealth")
  expect_equal(taken$motorization[taken$name == "S1"], 30)
})

test_that("47.53: the trucks of the reinforcement track arrive as one motorization point for each medium or heavy truck point", {
  arriving <- dplyr::filter(reinforcements, action == "arrive")
  carried <- function(type, rows) sum(purrr::map_dbl(arriving$trucks[rows], \(t) sum(suppressWarnings(as.numeric(t[[type]])), na.rm = TRUE)))
  listed <- arriving[purrr::detect_index(seq_len(nrow(arriving)), \(i) arriving$nation[i] == "Commonwealth" && carried("medium", i) > 0 && carried("heavy", i) > 0), ]
  land <- function(air) {
    game <- game_new(printed_map(), turn = listed$turn, stage = listed$stage, air = air, strict = FALSE)
    after <- sandfront:::land_listed_trucks(game, order_of_battle[0, ], "E3613", "Tripoli")
    c(sum(after$units$light), sum(after$units$medium), sum(after$units$heavy))
  }
  due <- which(arriving$turn == listed$turn & arriving$stage == listed$stage)
  total <- function(type) carried(type, due)
  expect_equal(land(TRUE), c(0, total("medium") + total("heavy"), 0))
  expect_equal(land(FALSE), c(0, total("medium"), 0))
})

test_that("8.12: a forced retreat costs capability points and adds breakdown points", {
  game <- field() |>
    add_custom_unit("Tanks", "Commonwealth", "C2005", strength_of("Matilda Mk.II", 6), "tank") |>
    add_custom_unit("Panzer", "German", "C2006", strength_of("Pz III H", 20), "tank", 2)
  after <- close_assault(on(game, "assault", "axis"), "Panzer", "C2005", attacker_roll = 66, defender_roll = 66, morale_rolls = c(33, 33), capture_rolls = c(6, 6))
  expect_equal(named(after, "Tanks")$hex, "C2003")
  expect_gt(named(after, "Tanks")$cp_spent, 0)
  expect_gt(named(after, "Tanks")$bp, 0)
})

test_that("47.52, 59.63: with the air game the trucks at air facilities count as motorization points at the start", {
  held <- function(air) {
    game <- worked(field(air = air), "C2002", "airfield") |> add_custom_unit("Convoy", "Commonwealth", "C2002", trucks = c(0, 20, 10), category = "truck")
    sum(setup_motorization(game)$unattached)
  }
  expect_equal(c(held(TRUE), held(FALSE)), c(30, 0))
})

test_that("14.24, 50.14: the ammunition of a barrage leaves the dump", {
  game <- field(logistics = TRUE) |>
    add_custom_unit("Guns", "German", "C2005", strength_of("10.5cm (leFH18) Light Field Howitzer", 4, "German")) |>
    add_custom_unit("Near", "Commonwealth", "C2006", foot(6)) |>
    add_dump("C2005", "axis", ammunition = 100)
  after <- fire_barrage(on(game, "barrage", "axis"), "Guns", "Near", roll = 33)
  expect_equal(stock(after, "C2005", "axis")$ammunition, 100 - ammunition_use(4, "barrage"))
})

test_that("41.12, 40.54: bombers that strafe and bomb an infantry unit bomb the unit they were sent against", {
  plane <- purrr::detect(unique(aircraft$plane), \(plane) mission_capable(plane, "strafe and bomb") && plane_spec(plane)$nation[1] == "Commonwealth")
  game <- field(air = TRUE) |>
    add_custom_unit("Foot", "German", "C2005", foot(6, "German")) |>
    add_planes(plane, 6, "C2002", squadron = "33 Sqn") |>
    fly_mission("33 Sqn", "C2005", "strafe and bomb", aim = "infantry")
  expect_no_error(drop_bombs(game, "33 Sqn", "units", units = "Foot", roll = 33))
  expect_no_error(strafe_target(game, "33 Sqn", "infantry", units = "Foot", roll = 33))
  expect_equal(case_of(drop_bombs(game, "33 Sqn", "dump", roll = 33)), "41.12")
})

test_that("37.15: planes fly whole", {
  game <- field(air = TRUE) |> add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn")
  expect_equal(case_of(fly_mission(game, "33 Sqn", "C2005", "CAP-O", count = 1.5)), "37.15")
  expect_equal(case_of(assign_scramble(game, "33 Sqn", 1.5)), "37.15")
  expect_equal(case_of(abort_mission(fly_mission(game, "33 Sqn", "C2005", "CAP-O"), "33 Sqn", 1.5)), "39.34")
})

test_that("8.13: a unit moves over hexes of the map, and enters a box with off_map_move()", {
  game <- field() |> add_custom_unit("Foot", "German", "C2005", foot(6, "German"))
  for (goal in c("Malta", "Tripoli")) {
    refused <- expect_no_warning(expect_error(move_unit(game, "Foot", goal), class = "rule_violation"))
    expect_equal(refused$case, "8.13")
  }
})
