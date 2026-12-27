case_of <- function(expr) tryCatch({
  expr
  NA_character_
}, rule_violation = \(e) e$case)
toe_of <- function(game, name) sum(game$strength$toe[game$strength$unit_id == game$units$unit_id[match(name, game$units$name)]])
line <- function() {
  game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Guns", "Commonwealth", "C2004", strength_of("25-pounder Gun", 6), category = "artillery") |>
    add_custom_unit("Tanks", "Commonwealth", "C2004", strength_of("Matilda Mk.II", 1), category = "tank") |>
    add_custom_unit("Rifles", "Commonwealth", "C2004", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Panzer", "German", "C2005", strength_of("Pz III H", 8), category = "tank") |>
    add_custom_unit("Foot", "German", "C2005", strength_of("h", 7, "German"))
}
attack <- function(game, units = "Foot", hex = "C2004", ...) {
  close_assault(game, units, hex, attacker_roll = 33, defender_roll = 33, morale_rolls = c(33, 33), ...)
}

test_that("14.0: both sides fire at the same time, so a destroyed unit has fired too", {
  game <- advance_to(line(), "anti-armor")
  answered <- fire_anti_armor(game, "Panzer", "C2004", roll = 66) |> fire_anti_armor("Tanks", "C2005", roll = 66)
  alone <- fire_anti_armor(game, "Tanks", "C2005", roll = 66)
  damage <- function(game) tail(game$log$text[game$log$case == "14.6"], 1)
  expect_equal(damage(answered), damage(alone))
  expect_equal(toe_of(answered, "Tanks"), 1)
  after <- resolve_anti_armor(answered)
  expect_equal(toe_of(after, "Tanks"), 0)
  expect_equal(toe_of(after, "Panzer"), toe_of(resolve_anti_armor(alone), "Panzer"))
  expect_equal(resolve_anti_armor(after), after)
  expect_equal(toe_of(advance(answered), "Tanks"), 0)
})

test_that("14.23: points that found no armor join the assault and do not fire again", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Panzer", "German", "C2004", strength_of("Pz III H", 8), category = "tank") |>
    add_custom_unit("Foot", "Commonwealth", "C2003", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Tanks", "Commonwealth", "C2104", strength_of("Matilda Mk.II", 6), category = "tank") |>
    advance_to("anti-armor") |>
    fire_anti_armor("Panzer", "C2003", toe = 8, roll = 33)
  expect_equal(case_of(fire_anti_armor(game, "Panzer", "C2104", roll = 33)), "14.11")
})

test_that("15.29: a hex where nobody commits points retreats, unless all in it are pinned", {
  game <- advance_to(line(), "assault")
  idle <- edit_unit(game, "Guns", retreated = TRUE) |> edit_unit("Tanks", retreated = TRUE) |> edit_unit("Rifles", retreated = TRUE)
  expect_true("15.29" %in% attack(idle)$log$case)
  pinned <- edit_unit(game, "Guns", pinned = TRUE) |> edit_unit("Tanks", pinned = TRUE) |> edit_unit("Rifles", pinned = TRUE)
  expect_false("15.29" %in% attack(pinned)$log$case)
})

test_that("17.25, 15.23: a hex where both sides break has been assaulted, and the fight is paid for", {
  game <- advance_to(line(), "assault")
  for (unit in game$units$name) game <- edit_unit(game, unit, cohesion = -16, basic_morale = 0)
  both <- close_assault(game, "Foot", "C2004", attacker_roll = 33, defender_roll = 33, morale_rolls = c(11, 11))
  if (!"17.25" %in% both$log$case) both <- close_assault(game, "Foot", "C2004", attacker_roll = 33, defender_roll = 33, morale_rolls = c(66, 66))
  expect_true("17.25" %in% both$log$case)
  expect_true(all(c("assault C2004", "duty C2004") %in% both$done))
  expect_equal(case_of(attack(both)), "15.23")
  expect_gt(end_combat(both)$units$cp_spent[match("Foot", both$units$name)], 0)
})

test_that("18.0, 18.22: a unit in reserve neither barrages nor fires, and in Reserve II it does not move", {
  game <- advance_to(line(), "barrage")
  game$clock$player_a <- "commonwealth"
  expect_equal(case_of(fire_barrage(edit_unit(game, "Guns", reserve = 1), "Guns", "Foot", roll = 33)), "18.0")
  fire <- advance_to(game, "anti-armor")
  expect_equal(case_of(fire_anti_armor(edit_unit(fire, "Tanks", reserve = 2), "Tanks", "C2005", roll = 33)), "18.0")
  retreat <- advance_to(game, "retreat")
  expect_true(is.na(case_of(retreat_before_assault(retreat, "Panzer", "C2006"))))
  expect_equal(case_of(retreat_before_assault(edit_unit(retreat, "Panzer", reserve = 2), "Panzer", "C2006")), "18.22")
})

test_that("12.46: truck losses past the target's own trucks come off its parent", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Guns", "Commonwealth", "C2004", strength_of("25-pounder Gun", 60), category = "artillery") |>
    add_custom_unit("HQ", "German", "C2005", strength_of("h", 1, "German")) |>
    add_custom_unit("Foot", "German", "C2005", strength_of("h", 7, "German")) |>
    edit_unit("HQ", medium = 9, headquarters = TRUE) |>
    edit_unit("Foot", medium = 1, attached_to = 10002L) |>
    advance_to("barrage")
  hit <- fire_barrage(game, "Guns", "Foot", roll = 11, truck_roll = 66) |> resolve_barrages()
  lost <- c(game$units$medium - hit$units$medium)[match(c("Foot", "HQ"), game$units$name)]
  expect_equal(lost[1], 1)
  expect_gt(lost[2], 0)
})

test_that("15.25: points committed against another hex count toward a full assault", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Foot", "German", "C2004", strength_of("h", 7, "German")) |>
    add_custom_unit("One", "Commonwealth", "C2003", strength_of("m", 3, "Commonwealth")) |>
    add_custom_unit("Two", "Commonwealth", "C2104", strength_of("m", 3, "Commonwealth")) |>
    advance_to("assault")
  text <- function(game) game$log$text[game$log$case == "15.79"]
  expect_match(text(attack(game, "Foot", "C2003", toe = 3)), "^probe")
  expect_match(text(attack(game, "Foot", "C2003", toe = 3, elsewhere = 1)), "^assault")
})

test_that("15.24: one unit assaults two hexes only when they adjoin", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Foot", "German", "C2004", strength_of("h", 9, "German")) |>
    advance_to("assault")
  around <- hex_neighbours("C2004")
  apart <- around[hex_distance(rep(around[1], length(around)), around) == 2][1]
  beside <- around[hex_distance(rep(around[1], length(around)), around) == 1][1]
  for (hex in c(around[1], apart, beside)) game <- add_custom_unit(game, hex, "Commonwealth", hex, strength_of("m", 3, "Commonwealth"))
  first <- attack(game, "Foot", around[1], toe = 2)
  expect_equal(case_of(attack(first, "Foot", apart, toe = 2)), "15.24")
  expect_true(is.na(case_of(attack(first, "Foot", beside, toe = 2))))
})

test_that("21.28, 21.36: the vehicles of a stack break down on one roll, rounded up once and spread evenly", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("One", "Commonwealth", "C2004", strength_of("Matilda Mk.II", 3), category = "tank") |>
    add_custom_unit("Two", "Commonwealth", "C2004", strength_of("Matilda Mk.II", 3), category = "tank") |>
    add_custom_unit("Later", "Commonwealth", "C2004", strength_of("Matilda Mk.II", 3), category = "tank")
  bar <- game$strength$bar[1]
  for (unit in c("One", "Two")) game <- edit_unit(game, unit, bp = 30)
  game <- edit_unit(game, "Later", bp = 60)
  down <- check_breakdowns(game, c("One", "Two", "Later"), rolls = c(66, 11))
  lost <- c(toe_of(game, "One") - toe_of(down, "One"), toe_of(game, "Two") - toe_of(down, "Two"))
  expect_equal(sum(lost), breakdown_check(30, breakdown_shift(bar, "normal"), 6, 66)$lost)
  expect_lte(abs(diff(lost)), 1)
  expect_equal(toe_of(down, "Later"), 3 - breakdown_check(60, breakdown_shift(bar, "normal"), 3, 11)$lost)
  expect_equal(down$units$bp_checked, c(30, 30, 60))
})

test_that("12.22, 16.4: a dummy tank formation is listed and shelled like an armored unit", {
  game <- advance_to(line(), "barrage")
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2005", kind = "dummy tanks", level = 1, max_level = 1, side = "axis"))
  expect_equal(barrage_targets(game, "C2005")$target, c("armor 1", "infantry 1", "armor 2"))
  shelled <- fire_barrage(game, "Guns", "armor 2", toe = 3, roll = 66)
  expect_match(tail(shelled$log$text, 1), "points on armor 2 in C2005, roll 66$")
  expect_equal(resolve_barrages(shelled)$strength, game$strength)
  expect_equal(case_of(fire_barrage(shelled, "Guns", "armor 2", toe = 3, roll = 66)), "12.32")
  expect_no_error(fire_barrage(shelled, "Guns", "armor 1", toe = 3, roll = 66))
})

test_that("6.22: the capability points of an assault count for its own morale", {
  game <- advance_to(line(), "assault", "axis")
  spent <- unit_cpa(game, game$units$unit_id[match("Foot", game$units$name)])
  tired <- edit_unit(game, "Foot", cp_spent = spent)
  before <- game$units$cohesion[match("Foot", game$units$name)]
  id <- game$units$unit_id[match("Foot", game$units$name)]
  foes <- game$units$unit_id[game$units$hex %in% "C2004"]
  after <- after_fight(tired, id, foes, FALSE)$units
  expect_lt(after$cohesion[match("Foot", after$name)], before)
  probe <- after_fight(tired, id, foes, TRUE)$units
  expect_gt(probe$cohesion[match("Foot", probe$name)], after$cohesion[match("Foot", after$name)])
  expect_equal(attack(game)$units$cp_spent, game$units$cp_spent)
  paid <- end_combat(attack(tired))$units
  expect_gt(paid$cp_spent[match("Foot", paid$name)], spent)
})

test_that("15.53: only the units that commit points count for the organization size", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Div", "German", "C2005", strength_of("h", 1, "German"), category = "headquarters", stacking = 5) |>
    add_custom_unit("I", "German", "C2005", strength_of("h", 7, "German"), stacking = 1) |>
    add_custom_unit("II", "German", "C2005", strength_of("h", 7, "German"), stacking = 1) |>
    add_custom_unit("III", "German", "C2005", strength_of("h", 7, "German"), stacking = 1)
  id <- \(name) game$units$unit_id[match(name, game$units$name)]
  for (name in c("I", "II", "III")) game <- edit_unit(game, name, attached_to = id("Div"))
  all <- game$units$unit_id
  committed <- \(..., toe = 7) tibble::tibble(unit_id = map_int(c(...), id), toe = toe)
  whole <- fighting_size(game, all, committed("I", "II", "III"))
  one <- fighting_size(game, all, committed("I"))
  expect_equal(one, group_size(edit_unit(game, "I", attached_to = NA), id("I"))$size)
  expect_false(identical(whole, one))
  expect_equal(fighting_size(game, all, committed("I", toe = 2)), "company")
})

test_that("15.53, 9.27: battalions that commit under half make their brigade a shell", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Bde", "German", "C2005", strength_of("h", 1, "German"), category = "headquarters", stacking = 2) |>
    add_custom_unit("I", "German", "C2005", strength_of("h", 7, "German"), stacking = 1) |>
    add_custom_unit("II", "German", "C2005", strength_of("h", 7, "German"), stacking = 1) |>
    add_custom_unit("III", "German", "C2005", strength_of("h", 7, "German"), stacking = 1)
  id <- \(name) game$units$unit_id[match(name, game$units$name)]
  for (name in c("I", "II", "III")) game <- edit_unit(game, name, attached_to = id("Bde"), assigned_to = id("Bde"))
  all <- game$units$unit_id
  committed <- \(toe) tibble::tibble(unit_id = map_int(c("I", "II", "III"), id), toe = toe)
  expect_equal(fighting_size(game, all, committed(7)), "brigade")
  expect_equal(fighting_size(game, all, committed(c(7, 7, 3))), "brigade")
  expect_equal(fighting_size(game, all, committed(3)), "battalion")
  expect_equal(fighting_size(game, all, committed(c(7, 3, 3))), "battalion")
})

test_that("6.26: a unit at cohesion -26 fires no barrage and no anti-armor", {
  game <- edit_unit(line(), "Guns", cohesion = -26) |> edit_unit("Tanks", cohesion = -26) |> edit_unit("Panzer", cohesion = -26)
  expect_equal(case_of(fire_barrage(advance_to(game, "barrage", "commonwealth"), "Guns", "infantry 1", roll = 33)), "6.26")
  expect_equal(case_of(fire_anti_armor(advance_to(game, "anti-armor", "axis"), "Panzer", "C2004", roll = 33)), "6.26")
  expect_equal(case_of(attack(advance_to(game, "assault", "axis"), "Panzer")), "6.26")
})

test_that("11.27: defenders hit by anti-armor fire pay for an assault, not for a barrage", {
  game <- advance_to(line(), "anti-armor", "axis") |> fire_anti_armor("Panzer", "C2004", roll = 33)
  hit <- game$combat[game$combat$unit_id == game$units$unit_id[match("Rifles", game$units$name)], ]
  expect_true(hit$assault)
  expect_false(hit$barraged)
})

test_that("8.23: a unit that did not move cannot start in a second segment far from the enemy", {
  game <- game_new(example_map()) |>
    add_custom_unit("Far", "German", "C2001", strength_of("h", 7, "German")) |>
    add_custom_unit("Near", "German", "C2005", strength_of("h", 7, "German")) |>
    add_custom_unit("Foot", "Commonwealth", "C2007", strength_of("m", 3, "Commonwealth")) |>
    advance_to("release", "axis")
  again <- repeat_movement(game)
  expect_equal(get_mark(again, phasing_side(again), "movement repeated"), 1)
  expect_equal(case_of(move_unit(again, "Far", "C2002")), "8.23")
  expect_true(is.na(case_of(move_unit(again, "Near", "C2004"))))
})

test_that("22.25: each type of vehicle has one die in a repair phase", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("1 Test", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 4))
  game$vehicles <- tibble::tibble(hex = "C2003", nation = "Commonwealth", model = c("Matilda Mk.II", "A9 Cruiser"),
                                  status = "broken down", toe = 4, towed_stage = FALSE, towed_phase = FALSE)
  tried <- repair_vehicles(game, "C2003", "Matilda Mk.II", roll = 6)
  expect_equal(case_of(repair_vehicles(tried, "C2003", "Matilda Mk.II", roll = 1)), "22.25")
  expect_no_error(repair_vehicles(tried, "C2003", "A9 Cruiser", roll = 1))
  rest <- repair_hex(tried, "C2003", rolls = 1)
  expect_equal(rest$vehicles$toe[rest$vehicles$model == "Matilda Mk.II"], 4)
  expect_equal(case_of(repair_hex(rest, "C2003", rolls = 1)), "22.25")
})

test_that("22.31: a facility repairs only where there is one, those of the set-up included", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("1 Test", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 4))
  game$vehicles <- tibble::tibble(hex = "C2003", nation = "Commonwealth", model = "Matilda Mk.II",
                                  status = "broken down", toe = 4, towed_stage = FALSE, towed_phase = FALSE)
  expect_equal(case_of(repair_vehicles(game, "C2003", "Matilda Mk.II", place = "temporary", roll = 1)), "22.31")
  expect_equal(case_of(repair_vehicles(game, "C2003", "Matilda Mk.II", place = "major", roll = 1)), "22.31")
  built <- add_work(game, "C2003", "temporary repair facility", 1, "commonwealth")
  expect_no_error(repair_vehicles(built, "C2003", "Matilda Mk.II", place = "temporary", roll = 1))
  crusader <- scenario_game("Operation Crusader")
  spot <- \(place, side) repair_site(crusader, hex_id(unlist(locations$hex[locations$place == place]))[1], side)
  expect_equal(spot("Derna", "axis"), "temporary")
  expect_equal(spot("Benghazi", "axis"), "major")
  expect_equal(spot("Benghazi", "commonwealth"), "field")
})
