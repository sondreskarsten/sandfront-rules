gear <- function(model, class, toe, ...) {
  row <- strength_of("Matilda Mk.II", toe)
  row[1, 4:17] <- NA
  row$model <- model
  row$class <- class
  extra <- list(...)
  for (n in names(extra)) row[[n]] <- extra[[n]]
  row
}

phase <- function(game, key = "barrage", side = "axis") {
  game$clock$player_a <- side
  game$clock$step <- which(sequence_of_play()$key == key)[1]
  game
}

foot <- function(toe = 6, attack = 2, defense = 2) gear("infantry", "infantry", toe, close_assault_attack = attack, close_assault_defense = defense)
tanks <- function(toe = 8, model = "tank") gear(model, "tank", toe, anti_armor = 5, armor_protection = 4, close_assault_attack = 4, close_assault_defense = 4)
guns <- function(toe = 6, barrage = 8) gear("gun", "artillery", toe, barrage = barrage, vulnerability = 6, anti_armor = 5, close_assault_attack = 1, close_assault_defense = 1)
toe_of <- function(game, name) sum(game$strength$toe[game$strength$unit_id == game$units$unit_id[game$units$name == name]])
unit <- function(game, name) game$units[game$units$name == name, ]

duel <- function() {
  game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Panzers", "German", "C2004", tanks(8, "Pz III")) |>
    add_custom_unit("Schuetzen", "German", "C2004", foot(7)) |>
    add_custom_unit("Matildas", "Commonwealth", "C2003", tanks(6, "Matilda")) |>
    add_custom_unit("Valentines", "Commonwealth", "C2003", tanks(6, "Valentine")) |>
    add_custom_unit("Field guns", "Commonwealth", "C2003", guns()) |>
    add_custom_unit("Anti-tank", "Commonwealth", "C2003", gear("2-pounder", "anti-tank", 6, anti_armor = 4, vulnerability = 2)) |>
    phase("anti-armor", "axis")
}

test_that("chart 14.6: cells and the d66 reading", {
  expect_equal(charts[["14.6"]]$dice, "d66")
  expect_equal(anti_armor_fire(50, roll = 35, phasing = FALSE), 7)
  expect_equal(anti_armor_fire(20, roll = 55, phasing = FALSE), 5)
  expect_equal(anti_armor_fire(10, roll = 55, phasing = FALSE), 3)
})

test_that("14.6: the phasing player's roll moves up a row, 11 and 12 stay", {
  expect_equal(anti_armor_fire(30, shift = -1, phasing = TRUE, roll = 51), 4)
  expect_equal(anti_armor_fire(30, shift = -1, phasing = FALSE, roll = 51), 4)
  expect_equal(anti_armor_fire(50, phasing = TRUE, roll = 15), anti_armor_fire(50, phasing = FALSE, roll = 13))
  expect_equal(anti_armor_fire(50, phasing = TRUE, roll = 11), anti_armor_fire(50, phasing = FALSE, roll = 11))
})

test_that("14.32: nine points on armor in rough terrain use the eight column", {
  expect_equal(anti_armor_shift("rough"), -1)
  expect_equal(anti_armor_fire(90, shift = anti_armor_shift("rough"), phasing = FALSE, roll = 44),
               anti_armor_fire(80, phasing = FALSE, roll = 44))
})

test_that("14.33: the best effect in the hex and the hexside add up", {
  expect_equal(anti_armor_shift("rough", fortification = 0, sides = "ridge"), -3)
})

test_that("14.35: fire shifted below the first column uses column 0", {
  expect_equal(anti_armor_fire(10, shift = -3, phasing = FALSE, roll = 66), 2)
  expect_equal(anti_armor_fire(4, phasing = FALSE, roll = 66), 2)
  expect_equal(anti_armor_fire(4, phasing = FALSE, roll = 46), 0)
})

test_that("14.43: seven damage points take at least seven points of protection", {
  italians <- dplyr::bind_rows(gear("M13", "tank", 3, armor_protection = 3), gear("M11", "tank", 6, armor_protection = 2))
  expect_equal(anti_armor_fire(50, phasing = FALSE, roll = 35), 7)
  hit <- absorb_damage(italians, 7)
  expect_gte(sum(hit$lost * hit$armor_protection), 7)
  expect_equal(1 * 3 + 2 * 2, 7)
})

test_that("14.45: damage beyond all armor is ignored", {
  expect_equal(absorb_damage(gear("M11", "tank", 2, armor_protection = 2), 50)$lost, 2)
})

test_that("14.47 erratum: a self-propelled gun absorbs its armor protection only", {
  expect_equal(absorb_damage(strength_of("SP 25-pounder Gun (Bishop)", 4), 5)$lost, 1)
})

test_that("14.48: halftracks alone count double and lose two points at most", {
  half <- gear("j", "infantry", 6, armor_protection = 1)
  expect_equal(absorb_damage(half, 4, halftracks = TRUE)$lost, 2)
  expect_equal(absorb_damage(half, 40, halftracks = TRUE)$lost, 2)
  expect_equal(absorb_damage(half, 4, halftracks = FALSE)$lost, 4)
})

test_that("14.23: half of the points, rounded down, go to the assault when there is no armor", {
  expect_equal(reassign_anti_armor(7, armor_present = FALSE), 3)
  expect_equal(reassign_anti_armor(7, armor_present = TRUE), 0)
})

test_that("14.0: anti-armor fire destroys armor, leaves a marker and is logged", {
  game <- duel() |> fire_anti_armor("Panzers", "C2003", roll = 66)
  expect_equal(tail(game_log(game)$case, 1), "14.43")
  expect_true("14.6" %in% game_log(game)$case)
  expect_equal(toe_of(game, "Matildas"), 6)
  game <- resolve_anti_armor(game)
  expect_lt(toe_of(game, "Matildas"), 6)
  expect_equal(game$vehicles$status, "destroyed")
  expect_equal(game$vehicles$toe, 6 - toe_of(game, "Matildas"))
  expect_equal(toe_of(game, "Field guns"), 6)
})

test_that("14.12: anti-armor fire goes at an adjacent hex that holds the enemy", {
  expect_error(fire_anti_armor(duel(), "Panzers", "C2002", roll = 33), class = "rule_violation")
  expect_error(fire_anti_armor(duel(), "Panzers", "C2005", roll = 33), class = "rule_violation")
})

test_that("14.22: a hex is fired on once in a segment", {
  game <- duel() |> fire_anti_armor("Panzers", "C2003", toe = 4, roll = 33)
  expect_error(fire_anti_armor(game, "Panzers", "C2003", toe = 4, roll = 33), class = "rule_violation")
})

test_that("14.13: artillery that is back does not fire, anti-tank guns always fire forward", {
  game <- duel() |> edit_unit("Field guns", back = TRUE) |> edit_unit("Anti-tank", back = TRUE)
  expect_error(fire_anti_armor(game, "Field guns", "C2004", roll = 33), class = "rule_violation")
  expect_no_error(fire_anti_armor(game, "Anti-tank", "C2004", roll = 33))
})

test_that("12.11, F123: an anti-tank unit takes no back position under A and may under B", {
  game <- phase(duel(), "position", "commonwealth")
  expect_error(set_position(game, "Anti-tank", "back"), class = "rule_violation")
  placed <- set_position(set_rulings(game, F123 = "B"), "Anti-tank", "back")
  expect_true(placed$units$back[placed$units$name == "Anti-tank"])
})

test_that("12.44: pinned units do not fire anti-armor", {
  expect_error(fire_anti_armor(edit_unit(duel(), "Matildas", pinned = TRUE), "Matildas", "C2004", roll = 33), class = "rule_violation")
})

test_that("14.21: withheld armor is not hit and does not fire", {
  game <- duel() |> withhold_units("Matildas")
  expect_equal(tail(game_log(game)$case, 1), "14.21")
  expect_error(fire_anti_armor(game, "Matildas", "C2004", roll = 33), class = "rule_violation")
  shot <- fire_anti_armor(game, "Panzers", "C2003", roll = 66) |> resolve_anti_armor()
  expect_equal(toe_of(shot, "Matildas"), 6)
  expect_lt(toe_of(shot, "Valentines"), 6)
  expect_error(close_assault(phase(game, "assault", "commonwealth"), "Matildas", "C2004"), class = "rule_violation")
})

test_that("11.0: only unpinned armor and gun units are withheld", {
  expect_error(withhold_units(duel(), "Schuetzen"), class = "rule_violation")
  expect_error(withhold_units(edit_unit(duel(), "Matildas", pinned = TRUE), "Matildas"), class = "rule_violation")
  expect_error(withhold_units(edit_unit(duel(), "Matildas", retreated = TRUE), "Matildas"), class = "rule_violation")
})

test_that("15.EX n39: pinned armor takes no anti-armor losses", {
  game <- duel() |> edit_unit("Matildas", pinned = TRUE) |> fire_anti_armor("Panzers", "C2003", roll = 66) |> resolve_anti_armor()
  expect_equal(toe_of(game, "Matildas"), 6)
  expect_lt(toe_of(game, "Valentines"), 6)
})

test_that("14.26: strength points that fired anti-armor do not assault", {
  game <- duel() |>
    fire_anti_armor("Panzers", "C2003", toe = 5, roll = 11) |>
    phase("assault", "axis") |>
    close_assault("Panzers", "C2003", attacker_roll = 66, defender_roll = 66, morale_rolls = c(11, 11))
  expect_match(game_log(game)$text[game_log(game)$case == "15.79"], "12 against")
})

test_that("14.23: points that fired at a hex without armor are half free for the assault", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Panzers", "German", "C2004", tanks(8, "Pz III")) |>
    add_custom_unit("Riflemen", "Commonwealth", "C2003", foot(8)) |>
    phase("anti-armor", "axis") |>
    fire_anti_armor("Panzers", "C2003", toe = 8, roll = 33)
  expect_true("14.23" %in% game_log(game)$case)
  expect_equal(game$combat$fired[game$combat$unit_id == unit(game, "Panzers")$unit_id], 4)
})

test_that("14.34: no anti-armor fire across a ridge without road or track", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Panzers", "German", "C2104", tanks(8, "Pz III")) |>
    add_custom_unit("Matildas", "Commonwealth", "C2105", tanks(6, "Matilda")) |>
    phase("anti-armor", "axis")
  expect_error(fire_anti_armor(game, "Panzers", "C2105", roll = 33), class = "rule_violation")
})

wrecks <- function() {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Foot", "Italian", "C2004", foot()) |>
    add_custom_unit("Tanks", "Commonwealth", "C2008", tanks(), stacking = 2)
  game$vehicles <- tibble::tibble(hex = "C2004", nation = "Commonwealth", model = "Matilda Mk.II", status = "destroyed", toe = 2,
                                  towed_stage = FALSE, towed_phase = FALSE)
  game
}

test_that("14.52, 14.53: destroyed enemy tanks are captured and moved up to three hexes", {
  game <- claim_destroyed_tanks(wrecks(), "Foot", "capture", move_to = c("C2005", "C2006"))
  expect_equal(game$vehicles$hex, "C2006")
  expect_equal(tail(game_log(game)$case, 1), "14.52")
  expect_equal(nrow(claim_destroyed_tanks(wrecks(), "Foot", "eliminate")$vehicles), 0)
})

test_that("14.53: captured tanks go three hexes at most and not next to the enemy", {
  expect_error(claim_destroyed_tanks(wrecks(), "Foot", "capture", move_to = c("C2005", "C2006", "C2106", "C2206")), class = "rule_violation")
  expect_error(claim_destroyed_tanks(wrecks(), "Foot", "capture", move_to = c("C2005", "C2006", "C2007")), class = "rule_violation")
})

test_that("14.51: only destroyed tanks of the enemy are captured", {
  game <- wrecks()
  game$vehicles$status <- "broken down"
  expect_error(claim_destroyed_tanks(game, "Foot", "capture"), class = "rule_violation")
})

ridge_map <- function() {
  map <- example_map()
  map$sides <- tibble::tibble(from = c("C2004", "C2104"), to = c("C2005", "C2105"), feature = c("ridge", "slope"))
  map$routes <- map$routes[0, ]
  map
}

test_that("chart 14.6: a hexside shifts the fire only when every attacking hex has one", {
  map <- ridge_map()
  expect_equal(anti_armor_side(map, "C2004", "C2005"), "ridge")
  expect_equal(anti_armor_side(map, "C2004", "C2003"), "none")
  expect_equal(anti_armor_shift("clear", sides = c("ridge", "none")), 0)
  expect_equal(anti_armor_shift("clear", sides = "ridge"), -2)
})

lost_points <- function(game) as.numeric(sub(".*: ([0-9]+) damage.*", "\\1", grep("raw points", game$log$text, value = TRUE)))

sloped <- function(attacker = "C2105", defender = "C2104") {
  game_new(ridge_map(), strict = FALSE) |>
    add_custom_unit("Panzers", "German", attacker, tanks(8, "Pz III")) |>
    add_custom_unit("Matildas", "Commonwealth", defender, tanks(6, "Matilda")) |>
    phase("anti-armor", "axis")
}

test_that("14.34: fire at armor that assaults up a slope is allowed, down a slope without a road it is not", {
  up <- sloped()
  up_from <- hexside(up$map, "C2105", "C2104")$feature
  expect_equal(up_from, "up slope")
  expect_no_error(fire_anti_armor(up, "Matildas", "C2105", roll = 35))
  expect_error(fire_anti_armor(sloped("C2104", "C2105"), "Matildas", "C2104", roll = 35), "14.34")
})

test_that("F204: return fire is shifted for the hex of the armor, and for the hexside only under reading B", {
  expect_equal(lost_points(fire_anti_armor(sloped(), "Matildas", "C2105", roll = 35)), 4)
  expect_equal(lost_points(fire_anti_armor(set_rulings(sloped(), F204 = "B"), "Matildas", "C2105", roll = 35)), 3)
})

test_that("3.22: a gun unit without strength is a gun target", {
  expect_equal(target_class(strength_of()[0, ], "artillery"), "gun")
})

test_that("14.48, 8.96, 12.46: halftrack infantry rides in the trucks of its headquarters and they are lost with it", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("HQ", "German", "C2104", strength_of("m", 0, "German")[0, ], category = "headquarters", stacking = 3) |>
    add_custom_unit("Schutzen", "German", "C2104", strength_of("j", 4, "German"))
  game$units$attached_to[2] <- game$units$unit_id[1]
  game$units$id_code[1] <- "d"
  id <- game$units$unit_id
  loaded <- set_units(game, id[1], medium = 4)
  expect_equal(nrow(armor_rows(game, game$units)), 0)
  expect_equal(carrier_of(loaded, id[2]), id[1])
  expect_equal(nrow(armor_rows(loaded, loaded$units)), 1)
  away <- set_units(loaded, id[1], hex = "C2208")
  expect_true(is.na(carrier_of(away, id[2])))
})

test_that("8.37, note 12: a fortification shifts anti-armor fire for every target, barrage on armor only in a major city", {
  expect_equal(anti_armor_shift("clear", fortification = 1), -1)
  expect_equal(anti_armor_shift("clear", fortification = 2), -2)
  expect_equal(anti_armor_shift("major city", fortification = 3), -2)
  expect_equal(barrage_shift("clear", fortification = 2, target = "armor"), 0)
  expect_equal(barrage_shift("major city", fortification = 2, target = "armor"), -2)
  expect_equal(barrage_shift("clear", fortification = 2, target = "infantry"), -2)
})
