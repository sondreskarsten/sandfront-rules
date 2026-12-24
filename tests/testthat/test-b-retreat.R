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

test_that("13.1: only unpinned non-phasing units above cohesion -26 retreat before assault", {
  expect_true(may_retreat_before_assault(phasing = FALSE, pinned = FALSE, cohesion = -25))
  expect_false(may_retreat_before_assault(phasing = FALSE, pinned = TRUE))
  expect_false(may_retreat_before_assault(phasing = TRUE))
  expect_false(may_retreat_before_assault(cohesion = -26))
})

test_that("13.22: breaking off costs 2 in contact and 4 when engaged", {
  expect_equal(retreat_break_off(engaged = FALSE, in_zoc = TRUE), 2)
  expect_equal(retreat_break_off(engaged = TRUE), 4)
  expect_equal(retreat_break_off(engaged = FALSE, in_zoc = FALSE), 0)
})

test_that("13.23, 13.24: no limit next to the enemy, four points otherwise", {
  expect_equal(retreat_allowance(adjacent = TRUE), Inf)
  expect_equal(retreat_allowance(adjacent = FALSE), 4)
})

test_that("13.24: a unit away from the enemy finds hexes within four points", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Foot", "Italian", "C2006", foot()) |>
    add_custom_unit("Tanks", "Commonwealth", "C2003", tanks()) |>
    phase("retreat", "commonwealth")
  found <- retreat_before_assault_moves(game, "Foot")
  expect_true(nrow(found) > 0)
  expect_true(all(found$cp <= 4 | found$hex %in% hex_neighbours("C2006")))
  expect_false("C2006" %in% found$hex)
})

test_that("13.1: a pinned or a phasing unit has no retreat before assault", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Foot", "Italian", "C2004", foot()) |>
    add_custom_unit("Tanks", "Commonwealth", "C2003", tanks()) |>
    phase("retreat", "commonwealth")
  expect_error(retreat_before_assault_moves(edit_unit(game, "Foot", pinned = TRUE), "Foot"), class = "rule_violation")
  expect_error(retreat_before_assault_moves(game, "Tanks"), class = "rule_violation")
  expect_error(retreat_before_assault(edit_unit(game, "Foot", pinned = TRUE), "Foot", "C2005"), class = "rule_violation")
})

test_that("13.22, 13.26: a unit in contact pays to break off and may not step into another zone of control", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Foot", "Italian", "C2004", foot()) |>
    add_custom_unit("Tanks", "Commonwealth", "C2003", tanks(), stacking = 2) |>
    phase("retreat", "commonwealth")
  found <- retreat_before_assault_moves(game, "Foot")
  expect_true(all(found$cp >= 2))
  expect_false(any(found$hex %in% intersect(hex_neighbours("C2003"), hex_neighbours("C2004"))))
  moved <- retreat_before_assault(game, "Foot", "C2005")
  expect_equal(unit(moved, "Foot")$hex, "C2005")
  expect_true(unit(moved, "Foot")$retreated)
  expect_equal(tail(game_log(moved)$case, 1), "13.0")
})

test_that("13.28: a unit that retreated into an assaulted hex adds no rating but counts for the losses", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Rear guard", "Italian", "C2005", foot()) |>
    add_custom_unit("Runner", "Italian", "C2005", foot()) |>
    add_custom_unit("Tanks", "Commonwealth", "C2004", tanks()) |>
    add_custom_unit("Riflemen", "Commonwealth", "C2004", foot(8)) |>
    edit_unit("Runner", retreated = TRUE) |>
    phase("assault", "commonwealth")
  fought <- close_assault(game, c("Riflemen", "Tanks"), "C2005", attacker_roll = 66, defender_roll = 11, morale_rolls = c(11, 11))
  text <- game_log(fought)$text[game_log(fought)$case == "15.79"]
  expect_match(text, "48 against 12 raw points")
  expect_error(fire_anti_armor(phase(game, "anti-armor", "commonwealth"), "Runner", "C2004", roll = 33), class = "rule_violation")
})
