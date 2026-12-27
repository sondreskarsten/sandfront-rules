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
final <- function(...) tail(assault_differential(...)$columns, 1)
named <- function(game, name) game$units[game$units$name == name, ]
toe_of <- function(game, name) sum(game$strength$toe[game$strength$unit_id == named(game, name)$unit_id])
sky <- function() {
  field(air = TRUE) |>
    add_planes("Ju. 87B", 9, "C2009", "German", "StG") |>
    add_planes("Hurricane Mk. I", 16, "C2002", squadron = "33 Sqn")
}

test_that("9.13: a division counts five points whatever its parts hold", {
  expect_equal(stacking_value(5, headquarters = TRUE, attached = 9), 5)
})

test_that("10.12, 10.13: only combat units of size and strength exert a zone", {
  game <- game_new(example_map(), logistics = TRUE, air = TRUE, strict = FALSE) |>
    add_custom_unit("Panzer", "German", "C2005", strength_of("m", 12, "German"), "tank", 2) |>
    add_custom_unit("Column", "Commonwealth", "C2008", strength_of("m", 6, "Commonwealth"), "tank", 1) |>
    add_dump("C2004", "axis", ammunition = 50, fuel = 50)
  zone <- function(state) sort(sandfront:::controlled_hexes(state, "axis"))
  bare <- zone(game)
  crew <- add_custom_unit(game, "Ground crew", "German", "C2009", strength_of()[0, ], "sgsu", 0)
  expect_equal(zone(crew), bare)
  expect_equal(zone(add_dump(game, "C2009", "axis", ammunition = 50, fuel = 50)), bare)
})

test_that("11.34: raw points of one attack are added before they are divided by ten", {
  strength <- dplyr::bind_rows(strength_of("m", 1, "German"), strength_of("m", 1, "German"))
  expect_equal(raw_points(strength), 2 * raw_points(strength[1, ]))
})

test_that("14.14: a gun that fires anti-armor has vulnerability 2", {
  expect_equal(gun_vulnerability(6, "anti-armor"), 2)
  expect_equal(gun_vulnerability(1, "anti-armor"), 2)
  expect_equal(gun_vulnerability(6, "barrage"), 6)
})

test_that("15.52, 15.62: the larger unit and the better morale shift columns for their side", {
  even <- final(60, 60)
  expect_gt(size_shift("division", "battalion"), 0)
  expect_equal(size_shift("battalion", "division"), -size_shift("division", "battalion"))
  expect_equal(size_shift("brigade", "brigade"), 0)
  for (shift in c(-3, -1, 1, 3)) expect_equal(final(60, 60, morale = shift), even + shift)
})

test_that("23.24: engineers against a fortified hex shift one column for the attacker", {
  expect_equal(final(60, 60, engineers = TRUE), final(60, 60) + 1)
})

test_that("30.13: a ship sinks when its gun points are gone and its flak falls in proportion", {
  expect_equal(unlist(damage_ship(6, 12, 3)), c(gun = 3, aa = 6, sunk = 0))
  expect_false(damage_ship(6, 12, 5)$sunk)
  expect_true(damage_ship(6, 12, 6)$sunk)
  expect_equal(damage_ship(6, 12, 9)$aa, 0)
})

test_that("34.13, 34.35, 34.53: a plane with TacAir in parentheses starts no air combat, and no bomber or transport does", {
  shielded <- dplyr::filter(aircraft, class %in% c("bomber", "transport"))
  expect_false(any(purrr::map_lgl(shielded$plane, \(plane) mission_capable(plane, "CAP-O") || mission_capable(plane, "CAP-D") || mission_capable(plane, "scramble"))))
})

test_that("40.92: the Blenheim IVF and Ju 88C lose four maneuver points by day, the Bf 110 two or four (F53)", {
  loss <- function(plane) plane_maneuver(plane, night = TRUE) - plane_maneuver(plane)
  expect_equal(c(loss("Blenheim Mk. IVF"), loss("Ju. 88C")), c(4, 4))
  expect_equal(loss("Bf. 110"), 2)
  expect_equal(withr::with_options(list(sandfront.rulings = list(F53 = "A")), loss("Bf. 110")), 4)
  expect_equal(loss("Hurricane Mk. I"), 0)
})

test_that("40.93, 41.11: no air zone of control at night, and bombers never scramble", {
  expect_true(air_zone(3))
  expect_false(air_zone(9, night = TRUE))
  game <- fly_mission(sky(), "StG", "C2005", "bomb") |> add_planes("Blenheim Mk. IV", 6, "C2002", squadron = "55 Sqn")
  expect_equal(case_of(scramble_planes(game, "55 Sqn", "C2005", roll = 1)), "40.31")
})

test_that("41.17, 41.74, 41.75: torpedoes hit ships, count as bombs on a port and do nothing on land", {
  expect_equal(case_of(bombard("port", 100, "torpedoes", roll = 44)), "41.74")
  carriers <- dplyr::filter(aircraft, !is.na(torpedo), torpedo > 0, !bomb %in% "night_only")
  line <- carriers[1, ]
  game <- field(air = TRUE) |>
    add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian")) |>
    add_planes(line$plane, 6, "C2002", line$nation, "Torpedo Sqn") |>
    fly_mission("Torpedo Sqn", "C2004", "bomb", configuration = line$configuration)
  expect_equal(case_of(drop_bombs(game, "Torpedo Sqn", "units", "Foot", roll = 66)), "41.17")
})

test_that("41.42: only fighters rated for the night escort at night", {
  fighters <- dplyr::filter(aircraft, class == "fighter")
  able <- purrr::map2_lgl(fighters$plane, fighters$configuration, \(plane, line) mission_capable(plane, "CAP-D", line, night = TRUE))
  expect_equal(able, fighters$cap %in% "day_night")
  expect_true(any(able))
})

test_that("41.45: the bombload is halved at night, rounded down, and torpedoes add nothing", {
  expect_equal(bomb_points(5, night = TRUE), 2)
  expect_equal(bomb_points(c(5, 6), night = TRUE), 5)
})

test_that("41.48: flak at night reads one column lower, and nothing in the lowest column", {
  columns <- dplyr::filter(chart_columns, chart == "46.3")
  low <- columns$from[columns$column == 1][1]
  for (roll in c(11, 36, 66)) {
    expect_equal(unlist(flak(low, "fighter", 12, c(roll, roll), night = TRUE)), c(destroyed = 0, aborted = 0))
    for (step in 2:max(columns$column)) {
      expect_equal(flak(columns$from[columns$column == step][1], "fighter", 12, c(roll, roll), night = TRUE),
                   flak(columns$from[columns$column == step - 1][1], "fighter", 12, c(roll, roll)))
    }
  }
})

test_that("41.49, 45.41: bombers in formation have a bonus by day and none at night", {
  expect_equal(formation_bonus(5), 0)
  expect_equal(formation_bonus(6), 1)
  expect_equal(formation_bonus(18), 2)
  expect_equal(formation_bonus(18, night = TRUE), 0)
  expect_equal(formation_bonus(18, dive_bombers = TRUE), 0)
})

test_that("43.11, 43.12, 43.13: three quarters of the German bombers stay in Europe, half in Crete from game-turn 35", {
  expect_true(bomber_basing_ok(34, africa = 25, italy_sicily = 75))
  expect_false(bomber_basing_ok(34, africa = 26, italy_sicily = 74))
  expect_false(bomber_basing_ok(35, africa = 25, italy_sicily = 75))
  expect_true(bomber_basing_ok(35, africa = 25, italy_sicily = 25, crete = 50))
  expect_false(bomber_basing_ok(35, africa = 25, italy_sicily = 26, crete = 49))
  expect_true(bomber_basing_ok(35, crete = 100))
})

test_that("8.24, 8.61, 8.63, 8.64: a unit pays two points to leave contact, four when engaged, and nothing to react", {
  game <- field() |>
    add_custom_unit("Tanks", "Commonwealth", "C2005", strength_of("Matilda Mk.II", 6)) |>
    add_custom_unit("Panzer", "German", "C2006", strength_of("Pz III H", 12), "tank", 2)
  free <- move_unit(on(field() |> add_custom_unit("Tanks", "Commonwealth", "C2005", strength_of("Matilda Mk.II", 6)), "movement"), "Tanks", "C2004")
  touch <- move_unit(on(game, "movement"), "Tanks", "C2004")
  locked <- move_unit(on(edit_unit(game, "Tanks", engaged = TRUE), "movement"), "Tanks", "C2004")
  expect_equal(named(touch, "Tanks")$cp_spent - named(free, "Tanks")$cp_spent, 2)
  expect_equal(named(locked, "Tanks")$cp_spent - named(free, "Tanks")$cp_spent, 4)
  alone <- field() |> add_custom_unit("Tanks", "Commonwealth", "C2005", strength_of("Matilda Mk.II", 6)) |> edit_unit("Tanks", engaged = TRUE)
  expect_equal(named(move_unit(on(alone, "movement"), "Tanks", "C2004"), "Tanks")$cp_spent - named(free, "Tanks")$cp_spent, 4)
})

test_that("8.92: carried infantry has the allowance of its truck", {
  game <- field(logistics = TRUE) |>
    add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 3, "Italian")) |>
    add_custom_unit("Convoy", "Italian", "C2004", trucks = c(0, 30, 0), category = "truck")
  slow <- unit_cpa(game, "Foot")
  carried <- split_trucks(game, "Foot", "Convoy", c(0, 10, 0))
  expect_gt(unit_cpa(carried, "Foot"), slow)
  expect_equal(unit_cpa(split_trucks(carried, "Foot", "Convoy", c(0, -10, 0)), "Foot"), slow)
})

test_that("15.17: a rating in parentheses counts only for units alone in the hex", {
  crew <- strength_of("Pz III H", 4)
  crew$close_assault_defense_paren <- TRUE
  expect_equal(raw_points(crew, "close_assault_defense"), 0)
  expect_gt(raw_points(crew, "close_assault_defense", alone = TRUE), 0)
})

test_that("15.17: beside combat units, units with a rating in parentheses absorb losses only when named, a quarter at most", {
  light <- strength_of("Light (20mm M/35 Breda)", 6)
  expect_true(light$close_assault_defense_paren)
  game <- field() |>
    add_custom_unit("Riflemen", "Commonwealth", "C2003", strength_of("m", 40, "Commonwealth")) |>
    add_custom_unit("Fanti", "Italian", "C2004", strength_of("s", 20, "Italian")) |>
    add_custom_unit("Flak", "Italian", "C2004", light, "anti-air")
  strike <- function(...) close_assault(on(game, "assault"), "Riflemen", "C2004", attacker_roll = 11, defender_roll = 11, morale_rolls = c(33, 33), ...)
  left <- function(state, name) sum(state$strength$toe[state$strength$unit_id == named(state, name)$unit_id])
  plain <- strike()
  lost <- 20 - left(plain, "Fanti")
  expect_gt(lost, 4)
  expect_equal(left(plain, "Flak"), 6)
  shared <- strike(defender_losses = c(Flak = 6))
  given <- 6 - left(shared, "Flak")
  expect_gt(given, 0)
  worth <- strength_of("s", 1, "Italian")$close_assault_defense
  expect_gte((20 - left(shared, "Fanti")) * worth, 3 * given * light$close_assault_defense)
  expect_lt(20 - left(shared, "Fanti"), lost)
})

test_that("37.16, 37.17, 38.22, 38.31, 38.41: a flight uses all fuel and the refit; a plane may fly without arms but bombs only armed", {
  game <- sky()
  up <- fly_mission(game, "33 Sqn", "C2003", "CAP-O", count = 4)
  flown <- up$planes[up$planes$mission %in% "CAP-O", ]
  expect_equal(c(flown$fuelled, flown$refitted), c(0, 0))
  game$planes$armed <- 0
  expect_no_error(fly_mission(game, "33 Sqn", "C2003", "CAP-O", count = 12))
  expect_error(fly_mission(game, "StG", "C2005", "bomb"), class = "rule_violation")
  worn <- sky()
  worn$planes$refitted <- 0
  expect_error(fly_mission(worn, "33 Sqn", "C2003", "CAP-O", count = 12), class = "rule_violation")
})

test_that("39.15, 39.18: a mission takes any number of squadrons and only planes that can fly it", {
  game <- sky() |> add_planes("Hurricane Mk. I", 16, "C2002", squadron = "80 Sqn") |> add_planes("Hurricane Mk. I", 16, "C2002", squadron = "274 Sqn")
  for (squadron in c("33 Sqn", "80 Sqn", "274 Sqn")) game <- fly_mission(game, squadron, "C2005", "CAP-O", count = 12)
  expect_equal(sum(game$planes$count[game$planes$target %in% "C2005"]), 36)
  every <- unique(aircraft$plane)
  expect_true(all(purrr::map_lgl(every, \(plane) mission_capable(plane, "transfer"))))
  expect_equal(case_of(fly_mission(game, "StG", "C2005", "CAP-O")), "40.21")
})

test_that("46.21: flak fires only at planes over its own hex", {
  game <- field(air = TRUE) |>
    add_custom_unit("Flak", "Commonwealth", "C2004", strength_of("Heavy AA (3.7\")", 6), "anti-air") |>
    add_planes("Ju. 87B", 9, "C2009", "German", "StG") |>
    fly_mission("StG", "C2005", "bomb")
  expect_equal(fire_flak(game, "C2004", "commonwealth", rolls = c(66, 66))$planes, game$planes)
})

test_that("8.25: a unit attacks the same enemy again in the stage while it has the points", {
  game <- field() |>
    add_custom_unit("One", "German", "C2004", strength_of("m", 6, "German")) |>
    add_custom_unit("Two", "German", "C2004", strength_of("m", 6, "German")) |>
    add_custom_unit("Three", "German", "C2004", strength_of("m", 6, "German")) |>
    add_custom_unit("Foot", "Commonwealth", "C2005", strength_of("m", 20, "Commonwealth"), stacking = 2)
  strike <- function(game, units) close_assault(on(game, "assault", "axis"), units, "C2005", attacker_roll = 33, defender_roll = 33, morale_rolls = c(33, 33), capture_rolls = c(6, 6))
  first <- strike(game, c("One", "Two", "Three"))
  expect_equal(case_of(strike(first, "One")), "15.23")
  again <- repeat_movement(on(edit_unit(end_combat(first), c("One", "Two", "Three"), engaged = FALSE), "release", "axis"))
  expect_no_error(strike(again, "One"))
})

test_that("8.68: a marker of contact holds the units it was placed on and not a later arrival", {
  game <- field() |>
    add_custom_unit("Tanks", "Commonwealth", "C2005", strength_of("Matilda Mk.II", 6)) |>
    edit_unit("Tanks", engaged = TRUE) |>
    add_custom_unit("Late", "Commonwealth", "C2005", strength_of("Matilda Mk.II", 6))
  expect_equal(named(game, "Late")$engaged, FALSE)
  gone <- move_unit(on(game, "movement"), "Late", "C2004")
  held <- move_unit(on(game, "movement"), "Tanks", "C2004")
  expect_equal(named(held, "Tanks")$cp_spent - named(gone, "Late")$cp_spent, 4)
})

test_that("22.12, 22.36: the phasing player repairs in the repair phase, in a major facility in any weather", {
  game <- field(logistics = TRUE) |> add_dump("C4807", "commonwealth", stores = 500, fuel = 500)
  game$vehicles <- tibble::tibble(hex = "C4807", nation = "Commonwealth", model = "Matilda Mk.II", status = "broken down", toe = 2, towed_stage = FALSE, towed_phase = FALSE)
  mend <- function(game) repair_hex(game, "C4807", "commonwealth", rolls = rep(6, 6))
  expect_equal(case_of(mend(on(game, "movement"))), "5.2")
  expect_equal(case_of(mend(on(game, "maintenance", "axis"))), "5.2")
  expect_no_error(mend(on(game, "maintenance")))
  game$weather <- list(kind = "sandstorm", sections = c("A", "B", "C", "D", "E"))
  expect_no_error(mend(on(game, "maintenance")))
  expect_true(facility_repair_ok("major", TRUE, FALSE, "sandstorm"))
  expect_false(facility_repair_ok("temporary", FALSE, FALSE, "sandstorm"))
})

test_that("21.44, 15.14: broken down tanks and units that are not committed add nothing to an assault", {
  game <- field() |>
    add_custom_unit("Tanks", "Commonwealth", "C2005", strength_of("Matilda Mk.II", 6)) |>
    add_custom_unit("Idle", "Commonwealth", "C2005", strength_of("Matilda Mk.II", 6)) |>
    add_custom_unit("Foot", "Italian", "C2006", strength_of("s", 9, "Italian"))
  strike <- function(game, units = "Tanks") {
    out <- close_assault(on(game, "assault"), units, "C2006", attacker_roll = 33, defender_roll = 33, morale_rolls = c(33, 33), capture_rolls = c(6, 6))
    grep("raw points", out$log$text, value = TRUE)
  }
  alone <- strike(dplyr::mutate(game$units, active = name != "Idle") |> (\(units) replace(game, "units", list(units)))())
  expect_equal(strike(game), alone)
  wrecked <- game
  wrecked$vehicles <- tibble::tibble(hex = "C2005", nation = "Commonwealth", model = "Matilda Mk.II", status = "broken down", toe = 6, towed_stage = FALSE, towed_phase = FALSE)
  expect_equal(strike(wrecked), alone)
  expect_false(identical(strike(game, c("Tanks", "Idle")), alone))
})

test_that("30.56: units sail only between own ports that no bomb has closed", {
  game <- field(logistics = TRUE, turn = 30) |>
    add_custom_unit("Foot", "Commonwealth", "Alexandria", strength_of("m", 3, "Commonwealth"))
  expect_true(port_handles_troops("Tobruk", 5))
  expect_false(port_handles_troops("Tobruk", 5, bombed_out = TRUE))
})

test_that("32.25: under the abstract rules a patrol costs no supply", {
  game <- field() |>
    add_custom_unit("Recce", "Commonwealth", "C2005", strength_of("Stuart M3", 6), "recce") |>
    add_custom_unit("Foot", "Italian", "C2006", strength_of("s", 3, "Italian")) |>
    add_supply_unit("C2005", "commonwealth", ammunition = 40, fuel = 60)
  out <- send_patrol(on(game, "patrol"), "Recce", "C2006", 1, rolls = c(6, 6, 6))
  expect_equal(out$supplies, game$supplies)
})

test_that("42.13, 42.14: a transfer covers twice the range without a refit and uses the fuel", {
  game <- field(air = TRUE) |> add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn", refitted = 0, fuelled = 12)
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2009", kind = "airfield", level = 6, max_level = 6, side = "commonwealth"))
  range <- plane_spec("Hurricane Mk. I", 1)$range
  expect_no_error(fly_mission(game, "33 Sqn", "C2009", "transfer", distance = 2 * range))
  expect_error(fly_mission(game, "33 Sqn", "C2009", "transfer", distance = 2 * range + 1), class = "rule_violation")
  expect_error(fly_mission(game, "33 Sqn", "C2005", "CAP-O", distance = 2), class = "rule_violation")
  gone <- fly_mission(game, "33 Sqn", "C2009", "transfer", distance = 5)
  expect_equal(sum(gone$planes$fuelled), 0)
})

test_that("49.15, 51.15: supplies are used in the hex where they lie and those on a convoy are not used", {
  game <- field(logistics = TRUE) |>
    add_dump("C2005", "axis", fuel = 10, stores = 10) |>
    add_custom_unit("Convoy", "German", "C2004", trucks = c(0, 10, 0), category = "truck")
  expect_error(sandfront:::take_supplies(game, "C2004", "axis", fuel = 1), class = "rule_violation")
  expect_equal(stock(sandfront:::take_supplies(game, "C2005", "axis", fuel = 4), "C2005", "axis")$fuel, 6)
})

test_that("50.13: each kind of fire has its own rate of ammunition", {
  rates <- purrr::map_dbl(c("barrage", "anti-armor", "assault", "anti-air"), \(action) ammunition_use(10, action))
  expect_equal(rates, 10 * c(4, 3, 1, 2))
})

test_that("53.23: a unit at cohesion -5 keeps its trucks", {
  game <- field(logistics = TRUE) |>
    add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 3, "Italian"), trucks = c(0, 10, 0)) |>
    add_custom_unit("Convoy", "Italian", "C2004", trucks = c(0, 30, 0), category = "truck") |>
    edit_unit("Foot", cohesion = -5)
  expect_equal(case_of(split_trucks(game, "Foot", "Convoy", c(0, -5, 0))), "8.97")
  expect_no_error(split_trucks(edit_unit(game, "Foot", cohesion = -4), "Foot", "Convoy", c(0, -5, 0)))
})

test_that("59.54, 62.46: the coastal ships of a scenario start empty in ports of maps A to C", {
  game <- scenario_game("Operation Crusader", printed_map(), logistics = TRUE, air = TRUE)
  hold <- dplyr::filter(game$supplies, kind == "ship")
  expect_equal(sum(hold$ammunition + hold$fuel + hold$stores + hold$water), 0)
  expect_true(all(substr(hold$hex, 1, 1) %in% c("A", "B", "C")))
})

test_that("8.48, 52.3: an oasis gives water without end and starts no pipeline", {
  game <- field(logistics = TRUE)
  hex <- game$map$hexes$hex[game$map$hexes$terrain == "clear"][1]
  game$map$hexes$place[game$map$hexes$hex == hex] <- "oasis"
  expect_false(draw_water("oasis")$depleted)
  game <- add_custom_unit(game, "Sappers", "Commonwealth", hex, strength_of("m", 3, "Commonwealth"), "engineer") |>
    add_dump(hex, "commonwealth", stores = 100, water = 100, ammunition = 100, fuel = 100)
  expect_equal(case_of(start_project(on(game, "construction"), "pipeline", "Sappers")), "52.21")
})

test_that("12.17, 15.13: a forward gun of the defender may be lost, one that is back only in an overrun", {
  guns <- strength_of("25-pounder Gun", 6)
  set <- function(position) {
    field() |>
      add_custom_unit("Schuetzen", "German", "C2004", strength_of("m", 30, "German")) |>
      add_custom_unit("Foot", "Commonwealth", "C2005", strength_of("m", 20, "Commonwealth")) |>
      add_custom_unit("Guns", "Commonwealth", "C2005", guns, "artillery") |>
      on("position", "axis") |>
      set_position("Guns", position)
  }
  left <- function(position) {
    game <- close_assault(on(set(position), "assault", "axis"), "Schuetzen", "C2005", attacker_roll = 11, defender_roll = 11, morale_rolls = c(33, 33), capture_rolls = c(6, 6))
    sum(game$strength$toe[game$strength$unit_id == named(game, "Guns")$unit_id])
  }
  expect_equal(left("back"), 6)
  expect_lt(left("forward"), 6)
})

test_that("14.44: armor losses come from all armor in the hex but not from armor that is withheld", {
  game <- field() |>
    add_custom_unit("Panzer", "German", "C2004", strength_of("Pz III H", 20)) |>
    add_custom_unit("Held", "Commonwealth", "C2005", strength_of("Matilda Mk.II", 6)) |>
    add_custom_unit("Tanks", "Commonwealth", "C2005", strength_of("Matilda Mk.II", 6)) |>
    on("assignment", "axis") |>
    withhold_units("Held")
  shot <- fire_anti_armor(on(game, "anti-armor", "axis"), "Panzer", "C2005", roll = 66) |> resolve_anti_armor()
  left <- function(name) sum(shot$strength$toe[shot$strength$unit_id == named(shot, name)$unit_id])
  expect_equal(left("Held"), 6)
  expect_lt(left("Tanks"), 6)
})

test_that("15.12: a pinned defender adds no rating, its strength counts for the losses", {
  base <- field() |>
    add_custom_unit("Schuetzen", "German", "C2004", strength_of("m", 30, "German")) |>
    add_custom_unit("Foot", "Commonwealth", "C2005", strength_of("m", 10, "Commonwealth")) |>
    add_custom_unit("Pinned", "Commonwealth", "C2005", strength_of("m", 10, "Commonwealth"))
  strike <- function(game) {
    game <- close_assault(on(game, "assault", "axis"), "Schuetzen", "C2005", attacker_roll = 33, defender_roll = 33, morale_rolls = c(33, 33), capture_rolls = c(6, 6))
    grep("raw points", game_log(game, 100)$text, value = TRUE)[1]
  }
  one <- strength_of("m", 10, "Commonwealth")$close_assault_defense * 10
  expect_match(strike(base), paste("against", 2 * one, "raw points"))
  expect_match(strike(edit_unit(base, "Pinned", pinned = TRUE)), paste("against", one, "raw points"))
})

test_that("18.14: a unit in Reserve II stays there until it is released", {
  game <- field() |> add_custom_unit("Tanks", "Commonwealth", "C2005", strength_of("Matilda Mk.II", 6)) |> edit_unit("Tanks", reserve = 2)
  expect_error(move_unit(on(game, "movement"), "Tanks", "C2004"), class = "rule_violation")
})

test_that("20.65: a unit without room absorbs no replacements", {
  absorb <- function(toe) {
    field() |>
      add_custom_unit("Tanks", "Commonwealth", "C2005", strength_of("Matilda Mk.II", toe), "tank") |>
      add_custom_unit("Drafts", "Commonwealth", "C2005", strength_of("Matilda Mk.II", 3), "replacement") |>
      edit_unit("Drafts", training = 9) |>
      edit_unit("Tanks", max_toe = 6) |>
      on("reorganization") |>
      absorb_replacements("Tanks", "Drafts", 3)
  }
  expect_equal(toe_of(absorb(3), "Tanks"), 6)
  expect_equal(case_of(absorb(4)), "19.61")
})

test_that("24.24: units that do not build leave the work alone", {
  game <- field(logistics = TRUE) |>
    add_custom_unit("RE", "Commonwealth", "C2005", strength_of("m", 3, "Commonwealth"), "engineer") |>
    add_dump("C2005", "commonwealth", ammunition = 100, stores = 100)
  crowd <- add_custom_unit(game, "Foot", "Commonwealth", "C2005", strength_of("m", 3, "Commonwealth"))
  expect_equal(start_project(on(crowd, "construction"), "minefield", "RE")$projects, start_project(on(game, "construction"), "minefield", "RE")$projects)
})

test_that("30.33, 41.12: only the planes sent against the fleet attack a ship", {
  game <- field(air = TRUE) |>
    add_ship("Ajax", "CA", 4, 8, "C2305") |>
    add_custom_unit("Foot", "Commonwealth", "C2305", strength_of("m", 3, "Commonwealth")) |>
    add_planes("Ju. 88D", 12, "C2009", "German", "KG 26") |>
    fly_mission("KG 26", "C2305", "bomb", aim = "units")
  expect_equal(case_of(drop_bombs(game, "KG 26", "fleet", roll = 66)), "41.12")
})

test_that("46.28: replacement points fire no flak", {
  points <- function(category) {
    game <- field(air = TRUE) |>
      add_custom_unit("Bofors", "Commonwealth", "C2005", strength_of("Light AA (Bofors 40mm)", 40), category) |>
      add_planes("Ju. 87B", 9, "C2009", "German", "StG") |>
      fly_mission("StG", "C2005", "bomb") |>
      fire_flak("C2005", "commonwealth", rolls = c(66, 66))
    as.numeric(sub(" .*", "", tail(game_log(game)$text[game_log(game)$case == "46.3"], 1)))
  }
  expect_gt(points("anti-air"), 0)
  expect_equal(points("replacement"), 0)
})

test_that("47.12: a squadron at Alexandria or Cairo draws on no supply unit", {
  game <- game_new(printed_map(), air = TRUE, strict = FALSE) |>
    add_planes("Hurricane Mk. I", 12, "E3714", squadron = "33 Sqn") |>
    add_supply_unit("E3714", "commonwealth", ammunition = 40, fuel = 60)
  home <- locations$hex[locations$place == "Alexandria"][[1]][1]
  expect_equal(tail(supply_squadron(game, home)$log$case, 1), "47.12")
  expect_equal(supply_squadron(game, home)$supplies, game$supplies)
})

test_that("52.44: water evaporates like fuel, and not in a well or pipeline", {
  expect_equal(evaporate(100, "German", 1), 94)
  expect_equal(evaporate(Inf, "German", 1), Inf)
})

test_that("53.21: trucks of their own move in the truck convoy segment only", {
  game <- field(logistics = TRUE) |>
    add_custom_unit("Convoy", "German", "C2004", trucks = c(0, 10, 0), category = "truck") |>
    add_dump("C2004", "axis", fuel = 100)
  expect_error(move_unit(on(game, "movement", "axis"), "Convoy", "C2005"), class = "rule_violation")
  expect_equal(named(move_unit(on(game, "truck convoy", "axis"), "Convoy", "C2005"), "Convoy")$hex, "C2005")
})

test_that("54.42: the Axis lays no new railway", {
  expect_true(rail_work_ok("destroyed"))
  crew <- field(logistics = TRUE) |>
    add_custom_unit("Pioniere", "German", "C2005", strength_of("m", 3, "German"), "construction") |>
    add_dump("C2005", "axis", stores = 100)
  expect_equal(case_of(start_project(on(crew, "construction", "axis"), "railroad", "Pioniere")), "54.42")
  expect_equal(case_of(begin_construction(on(crew, "construction", "axis"), "railroad", "Pioniere", "C2006")), "54.42")
})

test_that("56.12, 56.17: a convoy sails in a listed lane, one to six of them, with any tonnage", {
  game <- field(logistics = TRUE, turn = 60)
  expect_error(plan_convoy(game, 99, ammunition = 10), class = "rule_violation")
  expect_lte(length(unique(convoy_lanes(60)$lane)), 6)
  heavy <- plan_convoy(game, 2, ammunition = 1000, fuel = 0)
  expect_gt(tail(heavy$convoys$tons, 1), 3000)
})

test_that("59.32, 38.31: the planes of a set-up start refitted, fuelled and armed", {
  game <- scenario_game("Operation Crusader", printed_map(), logistics = TRUE, air = TRUE)
  row <- dplyr::filter(setup_planes(game), left > 0, side == "commonwealth")[1, ]
  field <- game$works$hex[game$works$kind == "airfield" & game$works$side == "commonwealth"][1]
  placed <- place_setup_planes(game, "commonwealth", row$plane, field, min(row$left_refitted, 6), "First")
  mine <- placed$planes[placed$planes$squadron %in% "First", ]
  expect_equal(c(mine$refitted, mine$fuelled, mine$armed), rep(mine$count, 3))
})

test_that("40.31, 40.32: only fighters kept back for a scramble take off, and they fly nothing else in the stage", {
  game <- fly_mission(sky(), "StG", "C2005", "bomb") |> on("air assignment")
  expect_equal(case_of(scramble_planes(game, "33 Sqn", "C2005", roll = 1)), "40.32")
  waiting <- assign_scramble(game, "33 Sqn", 8)
  expect_equal(case_of(fly_mission(waiting, "33 Sqn", "C2004", "CAP-O", count = 9)), "37.15")
  expect_equal(case_of(assign_scramble(waiting, "33 Sqn", 5)), "37.15")
  up <- scramble_planes(waiting, "33 Sqn", "C2005", roll = 1)
  expect_equal(up$planes$count[up$planes$mission %in% "CAP-O"], 8)
  expect_equal(case_of(scramble_planes(up, "33 Sqn", "C2005", roll = 1)), "40.32")
  bombers <- add_planes(game, "Blenheim Mk. IV", 6, "C2002", squadron = "55 Sqn")
  expect_equal(case_of(assign_scramble(bombers, "55 Sqn")), "40.31")
})

test_that("7.15, 7.12: the holder of the initiative may name either side player A", {
  game <- field(turn = 5) |> on("declaration")
  game$clock[c("initiative", "player_a")] <- list("axis", NA)
  expect_equal(choose_player_a(game, "axis")$clock$player_a, "axis")
  expect_equal(choose_player_a(game, "commonwealth")$clock$player_a, "commonwealth")
})

test_that("8.86: a unit may leave the box in the stage in which it lands there", {
  game <- field(turn = 30) |> add_custom_unit("Pz", "German", "Tripoli", strength_of("Pz III H", 6))
  expect_equal(named(off_map_move(game, "Pz", "Tripolitania"), "Pz")$hex, "Tripolitania")
})

test_that("13.25: a unit that retreats before assault spends its points on moving, or on blowing up a dump", {
  game <- field() |>
    add_custom_unit("Tanks", "Commonwealth", "C2005", strength_of("Matilda Mk.II", 6)) |>
    add_custom_unit("Panzer", "German", "C2006", strength_of("Pz III H", 12), "tank", 2)
  expect_equal(case_of(begin_construction(on(game, "retreat", "axis"), "minefield", "Tanks")), "5.2")
  dump <- add_dump(game, "C2005", "commonwealth", ammunition = 100)
  expect_equal(case_of(demolish_dump(on(dump, "retreat", "axis"), "Tanks", roll = 1)), "54.14")
  expect_no_error(demolish_dump(on(dump, "retreat", "axis"), "Tanks", roll = 1, retreating = TRUE))
})

test_that("27.38, 27.35: raiders draw two fuel points a week and none for their marches", {
  game <- field(logistics = TRUE) |>
    add_custom_unit("Cars", "Commonwealth", "C2003", strength_of("Stuart M3", 6), "recce") |>
    form_raiders("Cars", "LRDG")
  raider <- game$units$name[grepl("LRDG", game$units$name)][1]
  game <- add_dump(game, "C2004", "commonwealth", ammunition = 10, fuel = 10, water = 10)
  marched <- move_raider(game, raider, "C2004")
  expect_equal(stock(marched, "C2004", "commonwealth")$fuel, 10)
  expect_equal(marched$units$bp[marched$units$name == raider], 0)
  fed <- supply_raider(marched, raider)
  expect_equal(stock(fed, "C2004", "commonwealth")$fuel, 8)
  expect_equal(stock(fed, "C2004", "commonwealth")$ammunition, 9)
})

test_that("37.11, 37.15, 34.11: a plane flies within its range, fuelled", {
  game <- sky()
  range <- plane_spec("Hurricane Mk. I", 1)$range
  expect_no_error(fly_mission(game, "33 Sqn", "C2005", "CAP-O", count = 12, distance = range))
  expect_equal(case_of(fly_mission(game, "33 Sqn", "C2005", "CAP-O", count = 12, distance = range + 1)), "37.11")
  game$planes$fuelled <- 0
  expect_equal(case_of(fly_mission(game, "33 Sqn", "C2005", "CAP-O")), "37.15")
})

test_that("37.22: no plane flies into or out of a storm", {
  game <- sky()
  game$weather <- list(kind = "sandstorm", sections = c("A", "B", "C", "D", "E"))
  expect_equal(case_of(fly_mission(game, "33 Sqn", "C2005", "CAP-O", count = 12)), "37.22")
  game$weather$sections <- "E"
  expect_no_error(fly_mission(game, "33 Sqn", "C2005", "CAP-O", count = 12))
})

test_that("38.24, 36.17: planes refuel only from fuel in the hex of their facility", {
  game <- field(air = TRUE, logistics = TRUE) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn", refitted = 12, fuelled = 0) |>
    add_sgsu("33 Sqn", "C2002")
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2002", kind = "airfield", level = 6, max_level = 6, side = "commonwealth"))
  dry <- tryCatch(ready_planes(add_dump(game, "C2003", "commonwealth", fuel = 500, ammunition = 100, stores = 100, water = 100), "33 Sqn", roll = 1), error = \(e) game)
  expect_equal(sum(dry$planes$fuelled), 0)
  wet <- ready_planes(add_dump(game, "C2002", "commonwealth", fuel = 500, ammunition = 100, stores = 100, water = 100), "33 Sqn", roll = 1)
  expect_gt(sum(wet$planes$fuelled), 0)
  expect_lt(stock(wet, "C2002", "commonwealth")$fuel, 500)
})

test_that("41.41, 41.46: only planes rated for the night bomb or scramble by night", {
  bombers <- dplyr::filter(aircraft, class == "bomber", coalesce(as.numeric(bombload), 0) > 0)
  able <- purrr::map2_lgl(bombers$plane, bombers$configuration, \(plane, line) mission_capable(plane, "bomb", line, night = TRUE))
  expect_equal(able, bombers$bomb %in% c("day_night", "night_only"))
  fighters <- dplyr::filter(aircraft, class == "fighter")
  able <- purrr::map2_lgl(fighters$plane, fighters$configuration, \(plane, line) mission_capable(plane, "scramble", line, night = TRUE))
  expect_equal(able, fighters$scramble %in% "night_only")
})

test_that("42.21, 42.22: a reconnaissance plane looks at a hex with enemies, never at a major city", {
  expect_false(mission_capable("Ju. 87B", "reconnaissance"))
  game <- game_new(printed_map(), air = TRUE, strict = FALSE) |>
    add_custom_unit("Foot", "German", "C2005", strength_of("s", 6, "German")) |>
    add_custom_unit("Garrison", "German", "C4807", strength_of("s", 6, "German")) |>
    add_planes("167 Maryland", 6, "C2002", squadron = "459 Sqn")
  look <- function(hex) fly_mission(game, "459 Sqn", hex, "reconnaissance", distance = 5)
  expect_true("C2005" %in% look("C2005")$planes$target)
  expect_equal(case_of(look("C2006")), "42.22")
  expect_equal(case_of(look("C4807")), "42.22")
})

test_that("40.24: Axis bombers from Italy may have an escort from Africa, those from Crete and over a convoy none", {
  expect_true(escort_ok("Italy", "Africa"))
  expect_false(escort_ok("Crete", "Africa"))
  expect_false(convoy_cap_ok("axis", "Africa"))
  expect_true(convoy_cap_ok("axis", "Sicily"))
})

test_that("45.63: a pilot whose fighter is recovered waits three stages", {
  expect_equal(pilot_wait("recovered"), 3)
})

test_that("53.22: trucks of a convoy march 30, light ones 40, and never beyond", {
  game <- field(logistics = TRUE) |>
    add_custom_unit("Convoy", "German", "C2004", trucks = c(0, 10, 0), category = "truck") |>
    add_dump("C2004", "axis", fuel = 500)
  spent <- edit_unit(game, "Convoy", cp_spent = 30)
  expect_error(move_unit(on(spent, "truck convoy", "axis"), "Convoy", "C2005"), class = "rule_violation")
  expect_no_error(move_unit(on(edit_unit(game, "Convoy", cp_spent = 26), "truck convoy", "axis"), "Convoy", "C2005"))
})

test_that("55.28: warships in a port do not keep a convoy out", {
  game <- field(logistics = TRUE, turn = 60)
  port <- port_hexes("Benghazi")[1]
  expect_equal(plan_convoy(add_ship(game, "Ajax", "CA", 4, 8, port), 2, ammunition = 100)$convoys, plan_convoy(game, 2, ammunition = 100)$convoys)
})

test_that("59.62: motorization points follow the medium trucks, with the air game also the heavy ones", {
  expect_equal(motorization_rate(3, 2, air = FALSE), 3)
  expect_equal(motorization_rate(3, 2, air = TRUE), 5)
})

test_that("60.23: the Italian Campaign ends after game-turn 20", {
  expect_equal(scenario_list()$end_turn[scenario_list()$name == "The Italian Campaign"], 20)
})

test_that("17.21, 17.27: the largest unit gives the cohesion of a mixed group, and equal ones their mean", {
  expect_equal(group_cohesion(c(-5, 3), c(1, 3)), 3)
  expect_equal(group_cohesion(c(-6, 2), c(3, 3)), -2)
})

test_that("30.51: a port that is knocked out neither sends nor takes in troops", {
  game <- field(logistics = TRUE, turn = 60) |>
    add_custom_unit("Foot", "Commonwealth", "Alexandria", strength_of("m", 2, "Commonwealth")) |>
    set_port("Tobruk")
  expect_equal(named(move_by_sea(game, "Foot"), "Foot")$hex, "C4807")
  game$ports$level[game$ports$port == "Tobruk"] <- 0
  expect_error(move_by_sea(game, "Foot"), class = "rule_violation")
})

test_that("38.25: a player may leave planes without fuel", {
  game <- field(air = TRUE) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn", refitted = 0, fuelled = 0) |>
    add_sgsu("33 Sqn", "C2002")
  expect_equal(sum(ready_planes(game, "33 Sqn", roll = 1, refuel = FALSE)$planes$fuelled), 0)
  expect_gt(sum(ready_planes(game, "33 Sqn", roll = 1)$planes$fuelled), 0)
})

test_that("40.52, 41.12: planes strafe and bomb the kind of target they were sent against", {
  game <- sky() |> add_custom_unit("Foot", "German", "C2005", strength_of("m", 6, "German"))
  sent <- fly_mission(game, "33 Sqn", "C2005", "strafe", count = 12, aim = "convoy")
  expect_equal(case_of(strafe_target(sent, "33 Sqn", "infantry", roll = 11)), "40.52")
})

test_that("40.77: ships in port have their fire suppressed by strafers and are not hurt", {
  expect_lt(suppress_flak(light = 10, fighters = 6), 10)
  ships <- add_ship(sky(), "Ajax", "CA", 4, 8, "C2009")
  up <- fly_mission(ships, "33 Sqn", "C2009", "flak suppression", count = 12)
  expect_equal(up$ships, ships$ships)
})

test_that("44.17: planes transfer between Malta and Africa within their range", {
  game <- field(air = TRUE, turn = 60) |> add_planes("Wellington Mk. I", 6, "Malta", squadron = "37 Sqn")
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2002", kind = "airfield", level = 6, max_level = 6, side = "commonwealth"))
  expect_no_error(fly_mission(game, "37 Sqn", "C2002", "transfer", distance = 100))
  expect_equal(case_of(fly_mission(game, "37 Sqn", "C2002", "transfer", distance = 9999)), "37.11")
})

test_that("45.19: a plane fights one opponent only, that of its match-up", {
  fighter <- tibble::tibble(tacair = 4, pilot = 0, maneuver = 30, fighter = TRUE, armed = TRUE)
  target <- dplyr::mutate(fighter, bonus = 0, dive = FALSE)
  expect_equal(case_of(air_battle(fighter[c(1, 1), ], target, pairing = 1)), "45.19")
  expect_equal(case_of(air_battle(fighter, target, pairing = 2)), "45.19")
})

test_that("49.19, 54.15: a unit fills up from an enemy dump in its hex", {
  game <- field(logistics = TRUE) |>
    add_custom_unit("Panzer", "German", "C2005", strength_of("Pz III H", 6), "tank", 2) |>
    add_dump("C2005", "commonwealth", fuel = 200)
  held <- function(state) sum(state$supplies$fuel[state$supplies$kind == "load"])
  taken <- sandfront:::capture_in_hex(game, named(game, "Panzer")$unit_id, "C2005")
  expect_equal(held(fill_tanks(game, "Panzer")), 0)
  expect_gt(held(fill_tanks(taken, "Panzer")), 0)
})

test_that("52.15, 29.53: a rainstorm refills the depleted wells of its section and no others", {
  game <- field(logistics = TRUE, turn = 60)
  wells <- paste0(LETTERS[1:5], "2005")
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = wells, kind = "depleted well", level = 0, max_level = 0, side = "axis"))
  rolls <- tidyr::expand_grid(sixes = c(outer(1:6 * 10, 1:6, `+`)), one = 1:6)
  after <- purrr::map2(rolls$sixes, rolls$one, \(sixes, one) sandfront:::start_weather(game, c(sixes, one)))
  wet <- purrr::keep(after, \(state) state$weather$kind == "rainstorm")
  expect_gt(length(wet), 0)
  for (state in wet) expect_setequal(state$works$hex, wells[!substr(wells, 1, 1) %in% state$weather$sections])
  dry <- purrr::keep(after, \(state) state$weather$kind != "rainstorm")
  expect_true(all(purrr::map_int(dry, \(state) nrow(state$works)) == 5))
})

test_that("40.18: a pilot gains a point for every five planes shot down, without a limit", {
  expect_equal(ace_rating(c(4, 5, 10, 50)), c(0, 1, 2, 10))
})

test_that("8.43: no wadi stops a unit; a crossing has a cost on the chart", {
  expect_true(all(is.finite(step_cost("clear", "wadi", mover = "foot")$cp)))
})
