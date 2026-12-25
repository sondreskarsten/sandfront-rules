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
