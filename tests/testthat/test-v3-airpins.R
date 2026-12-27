# What an air pin bars, what may be strafed and bombed, and what planes, pilots and guns may not do twice.

case_of <- function(expr) tryCatch({ expr; NA_character_ }, rule_violation = function(e) sub("^\\[([^]]+)\\].*$", "\\1", conditionMessage(e)))
toe_of <- function(game, unit) sum(game$strength$toe[game$strength$unit_id == game$units$unit_id[match(unit, game$units$name)]])
facility <- function(game, hex, kind = "airfield", level = 6, side = "commonwealth") {
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = hex, kind = kind, level = level, max_level = level, side = side))
  game
}
field <- function(...) game_new(example_map(), air = TRUE, strict = FALSE, ...)
front <- function() {
  field() |>
    add_custom_unit("Guns", "Commonwealth", "C2004", strength_of("25-pounder Gun", 12), category = "artillery") |>
    add_custom_unit("Tanks", "Commonwealth", "C2004", strength_of("Matilda Mk.II", 8), category = "tank") |>
    add_custom_unit("Rifles", "Commonwealth", "C2004", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Panzer", "German", "C2005", strength_of("Pz III H", 8), category = "tank") |>
    add_custom_unit("Foot", "German", "C2005", strength_of("h", 7, "German"))
}
pin <- function(game, units) {
  for (unit in units) game <- edit_unit(game, unit, air_pinned = TRUE)
  game
}

test_that("41.91, 41.92: a unit pinned from the air fires neither barrage nor anti-armor", {
  for (first in c("commonwealth", "axis")) {
    game <- advance_to(front(), "barrage")
    game$clock$player_a <- first
    expect_no_error(fire_barrage(game, "Guns", "Foot", roll = 66))
    expect_equal(case_of(fire_barrage(pin(game, "Guns"), "Guns", "Foot", roll = 66)), "41.91")
    game <- advance_to(game, "anti-armor")
    expect_no_error(fire_anti_armor(game, "Tanks", "C2005", roll = 66))
    expect_equal(case_of(fire_anti_armor(pin(game, "Tanks"), "Tanks", "C2005", roll = 66)), "41.91")
  }
})

test_that("41.92: a defender pinned from the air still defends", {
  game <- advance_to(front(), "assault")
  game$clock$player_a <- "axis"
  attack <- function(game) close_assault(game, "Foot", "C2004", attacker_roll = 33, defender_roll = 33, morale_rolls = c(33, 33))
  free <- attack(game)
  held <- attack(pin(game, c("Guns", "Tanks", "Rifles")))
  for (unit in c("Guns", "Tanks", "Rifles", "Foot")) expect_equal(toe_of(held, unit), toe_of(free, unit))
})

test_that("40.54, 40.65: only planes with the cannon strafe armor, and infantry is strafed as infantry", {
  game <- field() |>
    add_custom_unit("Panzer", "German", "C2004", strength_of("Pz III H", 5), category = "tank") |>
    add_planes("Hurricane Mk. IID", 1, "C2002", squadron = "6") |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "73") |>
    fly_mission("6", "C2004", "strafe", configuration = 2) |>
    fly_mission("73", "C2004", "strafe")
  expect_equal(case_of(strafe_target(game, c("6", "73"), "armor", "Panzer")), "40.54")
  expect_equal(case_of(strafe_target(game, "73", "infantry", "Panzer")), "40.54")
  expect_no_error(strafe_target(game, "6", "armor", "Panzer", roll = 36))
})

test_that("40.8, 25.16: a fortification lowered to nothing still shelters infantry, open ground does not", {
  expect_equal(strafe(27, "infantry", roll = 42), 1)
  expect_equal(strafe(27, "infantry", fortification = 0, roll = 42), 0)
})

test_that("41.33: flak destruction takes only points with an anti-air rating", {
  game <- field() |>
    add_custom_unit("Foot", "German", "C2004", strength_of("h", 6, "German")) |>
    add_custom_unit("Flak", "German", "C2004", strength_of("Heavy (88mm Flak)", 4, "German"), category = "anti-air") |>
    add_planes("Wellington Mk. I", 12, "C2002", squadron = "37") |>
    fly_mission("37", "C2004", "bomb")
  expect_equal(case_of(drop_bombs(game, "37", "flak", "Foot", roll = 66)), "41.33")
  expect_lt(toe_of(drop_bombs(game, "37", "flak", "Flak", roll = 66), "Flak"), 4)
})

test_that("25.23, erratum 41.31: fortifications shift the bombing column", {
  expect_equal(sandfront:::bombing_shift("units", 2), -1)
  expect_equal(sandfront:::bombing_shift("units", 2, city = TRUE), -2)
  expect_equal(sandfront:::bombing_shift("dump", 2), -2)
  expect_equal(sandfront:::bombing_shift("trucks", 1), -1)
  expect_equal(sandfront:::bombing_shift("port", 2), 0)
  expect_equal(sandfront:::bombing_shift("units", 1, armor = TRUE), 0)
})

test_that("34.34, 39.2: a combined mission has one target", {
  game <- field() |>
    add_custom_unit("Foot", "Commonwealth", "C2004", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Guard", "Commonwealth", "C2004", strength_of("m", 6, "Commonwealth")) |>
    add_planes("Ju. 87B", 9, "C2002", "German", "StG") |>
    fly_mission("StG", "C2004", "strafe and bomb") |>
    strafe_target("StG", "infantry", "Foot", roll = 11)
  expect_equal(case_of(drop_bombs(game, "StG", "dump")), "39.2")
  expect_equal(case_of(drop_bombs(game, "StG", "units", "Guard")), "39.2")
  expect_no_error(drop_bombs(game, "StG", "units", "Foot", roll = 11))
})

test_that("39.42, chart 39.5: strafing, flak suppression, transports and transfers are flown by day", {
  for (mission in c("strafe", "flak suppression")) expect_false(mission_capable("Beaufighter Mk. IF", mission, night = TRUE))
  expect_false(mission_capable("Ju. 52/3m", "transport", night = TRUE))
  expect_true(mission_capable("Beaufighter Mk. IF", "CAP-O", night = TRUE))
})

test_that("46.0, 46.14: flak without ammunition is silent and each attack spends its own", {
  over <- function(points) {
    field(logistics = TRUE) |>
      add_custom_unit("Flak", "German", "C2004", strength_of("Heavy (88mm Flak)", 6, "German"), category = "anti-air") |>
      add_dump("C2004", "axis", ammunition = points) |>
      add_planes("Wellington Mk. I", 12, "C2002", squadron = "37") |>
      add_planes("Hurricane Mk. I", 12, "C2002", squadron = "73") |>
      fly_mission("37", "C2004", "bomb") |>
      fly_mission("73", "C2004", "CAP-D")
  }
  dry <- fire_flak(over(0), "C2004", "axis", rolls = rep(66, 4))
  expect_equal(sum(dry$planes$count), 24)
  one <- fire_flak(over(12), "C2004", "axis", rolls = rep(66, 4))
  expect_equal(sum(one$supplies$ammunition), 0)
  expect_equal(sum(grepl("has no ammunition", game_log(one)$text)), 1)
  both <- fire_flak(over(30), "C2004", "axis", rolls = rep(66, 4))
  expect_equal(sum(both$supplies$ammunition), 6)
})

test_that("46.0: flak strikes the planes of a group at random", {
  game <- field() |>
    add_custom_unit("Flak", "German", "C2004", strength_of("Heavy (88mm Flak)", 6, "German"), category = "anti-air") |>
    add_planes("Wellington Mk. I", 12, "C2002", squadron = "37") |>
    add_planes("Wellington Mk. I", 12, "C2002", squadron = "38") |>
    fly_mission("37", "C2004", "bomb") |>
    fly_mission("38", "C2004", "bomb")
  struck <- vapply(1:12, \(seed) {
    set.seed(seed)
    fired <- fire_flak(game, "C2004", "axis", rolls = c(66, 11))
    sum(fired$planes$count[fired$planes$squadron == "38"]) < 12
  }, NA)
  expect_true(any(struck))
})

test_that("38.34: planes that fail their refit wait for the next maintenance", {
  game <- field() |>
    add_planes("Hurricane Mk. I", 12, "Malta", squadron = "261", refitted = 0) |>
    ready_planes("261", roll = 6)
  first <- game$planes$refitted
  expect_lt(first, 12)
  expect_equal(ready_planes(game, "261", roll = 1)$planes$refitted, first)
})

test_that("35.21: every plane type of a mixed squadron is readied and flies", {
  game <- field() |>
    add_planes("Hurricane Mk. I", 6, "Malta", squadron = "261", refitted = 0) |>
    add_planes("Gladiator Mk. II", 6, "Malta", squadron = "261", refitted = 0)
  both <- game |> ready_planes("261", roll = 1) |> ready_planes("261", roll = 1)
  expect_equal(both$planes$refitted, c(6, 6))
  named <- ready_planes(game, "261", roll = 1, plane = "Gladiator Mk. II")
  expect_equal(named$planes$refitted[named$planes$plane == "Gladiator Mk. II"], 6)
  expect_equal(case_of(ready_planes(game, "261", plane = "Spitfire Mk. VB")), "35.21")
})

test_that("35.23: a squadron takes no more planes than its capacity", {
  game <- field() |>
    add_planes("C.R. 42 Falco", 8, "C2002", "Italian", "A") |>
    add_planes("C.R. 42 Falco", 4, "C2002", "Italian", "B")
  game$marks <- dplyr::bind_rows(game$marks, tibble::tibble(subject = "A", mark = "sgsu lost", value = game$clock$turn, until = "game"))
  expect_equal(case_of(reassign_planes(add_planes(game, "C.R. 42 Falco", 6, "C2002", "Italian", "B"), "A", "B", 3)), "35.23")
  expect_no_error(reassign_planes(game, "A", "B", 8))
})

test_that("40.13, 40.15: a pilot who moves leaves his squadron, and one pilot is rated 6", {
  game <- field() |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33") |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "73") |>
    add_planes("Bf. 109E", 12, "C2012", "German", "JG 27") |>
    add_planes("Bf. 109E", 12, "C2012", "German", "JG 53") |>
    assign_pilot("33", 3)
  moved <- assign_pilot(game, "73", 3, moved = TRUE)
  expect_equal(moved$pilots$squadron, "73")
  expect_equal(moved$planes$pilot[moved$planes$squadron == "33"], 0)
  expect_equal(case_of(assign_pilot(game, "73", 4, from = "33")), "40.13")
  expect_equal(case_of(assign_pilot(game, "73", 6)), "40.15")
  ace <- assign_pilot(game, "JG 27", 6)
  expect_equal(case_of(assign_pilot(ace, "JG 53", 6)), "40.15")
})

test_that("45.63, 45.66: a squadron that lost its last plane still rolls for the men and planes shot down", {
  game <- field() |>
    add_planes("Hurricane Mk. I", 1, "C2002", squadron = "33") |>
    add_planes("Bf. 109E", 3, "C2012", "German", "JG 27") |>
    fly_mission("33", "C2006", "CAP-D") |>
    fly_mission("JG 27", "C2006", "CAP-O") |>
    fight_planes("JG 27", "33", rolls = rep(11, 40)) |>
    return_planes()
  expect_false(any(game$planes$count[game$planes$squadron == "33"] > 0))
  back <- recover_planes(game, "33", rolls = 1)
  expect_equal(back$planes$count[back$planes$squadron == "33"], 1)
})

test_that("40.31, 4.44: a scramble uses the line of the aircraft chart that scrambles", {
  game <- field() |>
    add_planes("Hurricane Mk. IIC", 12, "C2002", squadron = "33") |>
    add_planes("Bf. 109E", 12, "C2012", "German", "JG 27") |>
    fly_mission("JG 27", "C2004", "CAP-D")
  expect_true(any(vapply(1:3, \(line) mission_capable("Hurricane Mk. IIC", "scramble", line), NA)))
  up <- scramble_planes(game, "33", "C2004", roll = 1)
  expect_true(mission_capable("Hurricane Mk. IIC", "scramble", up$planes$configuration[up$planes$mission %in% "CAP-O"]))
})

test_that("36.15, 37.23, 42.11: planes land only at a facility that stands and that no enemy holds", {
  game <- field() |> facility("C2002") |> facility("C2010") |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33")
  taken <- game |> add_custom_unit("Foot", "German", "C2010", strength_of("h", 6, "German"))
  expect_no_error(fly_mission(game, "33", "C2010", "transfer"))
  expect_equal(case_of(fly_mission(taken, "33", "C2010", "transfer")), "36.15")
  aloft <- fly_mission(game, "33", "C2005", "CAP-O")
  aloft$works$level[aloft$works$hex == "C2002"] <- 0
  expect_equal(sum(return_planes(aloft, rolls = rep(6, 24))$planes$count), 0)
  expect_equal(return_planes(land_elsewhere(aloft, "33", "C2010"))$planes$base, "C2010")
})

test_that("45.14: an offensive patrol attacks when the step ends without an order", {
  game <- field() |>
    add_custom_unit("Foot", "Commonwealth", "C2006", strength_of("m", 6, "Commonwealth")) |>
    add_planes("Ju. 88D", 12, "C2002", "German", "KG") |>
    add_planes("Hurricane Mk. I", 12, "C2012", squadron = "33") |>
    advance_to("air assignment") |>
    fly_mission("KG", "C2006", "bomb") |>
    fly_mission("33", "C2006", "CAP-O") |>
    advance_to("flak")
  expect_true(any(game_log(game)$case == "45.5"))
})

test_that("42.44: the distance to a land feature is measured on the map", {
  game <- field()
  marks <- c(game$map$hexes$hex[game$map$hexes$place %in% c("major city", "village", "oasis")], game$map$routes$from[game$map$routes$type == "road"])
  expect_equal(sandfront:::land_feature_distance(game, marks[1]), 0)
  far <- max(vapply(game$map$hexes$hex, \(hex) sandfront:::land_feature_distance(game, hex), 0))
  expect_gt(far, 2)
})
