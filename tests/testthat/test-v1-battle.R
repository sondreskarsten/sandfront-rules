v1_gear <- function(model, class, toe, ...) {
  row <- strength_of("Matilda Mk.II", toe)
  row[1, 4:17] <- NA
  row$model <- model
  row$class <- class
  extra <- list(...)
  for (n in names(extra)) row[[n]] <- extra[[n]]
  row
}
v1_foot <- function(toe = 6, attack = 2, defense = 2) v1_gear("infantry", "infantry", toe, close_assault_attack = attack, close_assault_defense = defense)
v1_guns <- function(toe = 6, barrage = 8) {
  v1_gear("gun", "artillery", toe, barrage = barrage, vulnerability = 6, anti_armor = 5, close_assault_attack = 1, close_assault_defense = 1)
}
v1_tanks <- function(toe = 8) v1_gear("tank", "tank", toe, anti_armor = 5, armor_protection = 4, close_assault_attack = 4, close_assault_defense = 4)
v1_unit <- function(game, name) game$units[game$units$name == name, ]
v1_toe <- function(game, name) sum(game$strength$toe[game$strength$unit_id == v1_unit(game, name)$unit_id])
v1_phase <- function(game, key = "assault", side = "commonwealth") {
  game$clock$player_a <- side
  game$clock$step <- which(sequence_of_play()$key == key)[1]
  game
}
v1_melee <- function() {
  game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Riflemen", "Commonwealth", "C2003", v1_foot(8)) |>
    add_custom_unit("Sappers", "Commonwealth", "C2003", v1_foot(6)) |>
    add_custom_unit("Fanti", "Italian", "C2004", v1_foot(6)) |>
    v1_phase("assault", "commonwealth")
}
v1_push <- function(game, ...) {
  close_assault(game, c("Riflemen", "Sappers"), "C2004", attacker_roll = 34, defender_roll = 42, morale_rolls = c(33, 33), ...)
}

test_that("15.82 (X03, V548): a forced retreat of one hex ends one hex away, not in the nearest city", {
  game <- v1_push(v1_melee())
  expect_match(game_log(game)$text[game_log(game)$case == "15.82"], "retreat to C2005")
  expect_equal(hex_distance("C2004", v1_unit(game, "Fanti")$hex), 1)
  expect_lte(v1_unit(game, "Fanti")$cp_spent, 1)
})

test_that("15.82 (X03): a retreat of three hexes ends three hexes away", {
  game <- close_assault(v1_melee(), "Riflemen", "C2004", defender_toe = 0)
  expect_equal(hex_distance("C2004", v1_unit(game, "Fanti")$hex), 3)
})

test_that("15.82, 9.35 (X03): the default retreat skips a hex that is full", {
  game <- v1_melee() |>
    add_custom_unit("Bersaglieri", "Italian", "C2005", v1_foot(6), stacking = 6)
  game <- v1_push(game)
  there <- v1_unit(game, "Fanti")$hex
  expect_equal(hex_distance("C2004", there), 1)
  expect_false(there == "C2005")
  expect_true(stack_ok(game, there))
})

test_that("9.35: a stack of more than an empty hex holds retreats in parts", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("First", "Italian", "C2004", v1_foot(6), stacking = 4) |>
    add_custom_unit("Second", "Italian", "C2004", v1_foot(6), stacking = 4)
  ids <- find_unit(game, c("First", "Second"))
  expect_length(find_retreat(game, ids, "C2004", 1), 0)
  expect_length(find_retreat(game, ids[1], "C2004", 1), 2)
  away <- find_retreat(game, ids[1], "C2004", 1, from = c("C2003", "C2005"))
  expect_length(away, 3)
  expect_equal(min(hex_distance(rep(tail(away, 1), 3), c("C2003", "C2004", "C2005"))), 1)
  back <- force_retreat(game, ids, "C2004", 1)
  went <- back$state$units$hex[match(ids, back$state$units$unit_id)]
  expect_equal(back$short, 0)
  expect_false(any(went == "C2004"))
  expect_true(all(map_lgl(went, \(hex) stack_ok(back$state, hex))))
})

test_that("15.82 (X03): a major city on the way ends the retreat", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Riflemen", "Commonwealth", "C2007", v1_foot(8)) |>
    add_custom_unit("Fanti", "Italian", "C2008", v1_foot(6)) |>
    v1_phase("assault", "commonwealth")
  game <- close_assault(game, "Riflemen", "C2008", defender_toe = 0)
  expect_equal(v1_unit(game, "Fanti")$hex, "C2010")
})

test_that("15.82: a forced retreat goes toward the nearest dump, also with a dump in Tripoli", {
  retreat_to <- function(near) {
    game <- v1_melee() |> add_dump(near, "axis", fuel = 10) |> add_dump("Tripoli", "axis", fuel = 10)
    v1_unit(v1_push(game), "Fanti")$hex
  }
  south <- retreat_to("C1804")
  north <- retreat_to("C2204")
  expect_equal(hex_distance(south, "C1804"), 1)
  expect_equal(hex_distance(north, "C2204"), 1)
})

test_that("6.24 (V534, V553): units whose close assault empties the hex earn three reorganization points", {
  game <- v1_melee() |> edit_unit(c("Riflemen", "Sappers"), cohesion = -5)
  game <- v1_push(game)
  expect_equal(v1_unit(game, "Fanti")$hex, "C2005")
  expect_equal(v1_unit(game, "Riflemen")$cohesion, -2)
  expect_equal(v1_unit(game, "Sappers")$cohesion, -2)
  expect_true("6.24" %in% game_log(game)$case)
})

test_that("6.24 (V534): no reorganization points when the defender stands", {
  game <- v1_melee() |> edit_unit(c("Riflemen", "Sappers"), cohesion = -5)
  game <- v1_push(game, retreat_path = character())
  expect_equal(v1_unit(game, "Fanti")$hex, "C2004")
  expect_equal(v1_unit(game, "Riflemen")$cohesion, -5)
  expect_false("6.24" %in% game_log(game)$case)
})

v1_staffed <- function() {
  game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Riflemen", "Commonwealth", "C2003", v1_foot(8)) |>
    add_custom_unit("Sappers", "Commonwealth", "C2003", v1_foot(6)) |>
    add_custom_unit("Comando", "Italian", "C2004", v1_foot(2)) |>
    edit_unit("Comando", headquarters = TRUE) |>
    add_custom_unit("Fanti", "Italian", "C2004", v1_foot(6)) |>
    add_custom_unit("Arditi", "Italian", "C2004", v1_foot(6)) |>
    v1_phase("assault", "commonwealth")
}

test_that("15.83 (V561): the default order of losses never empties a headquarters first", {
  game <- v1_push(v1_staffed())
  expect_equal(v1_toe(game, "Comando"), 2)
  expect_equal(v1_toe(game, "Fanti"), 5)
})

test_that("15.83 (V561): the owner names the units that absorb his losses", {
  game <- v1_push(v1_staffed(), attacker_losses = c(Sappers = 2), defender_losses = c(Arditi = 1))
  expect_equal(v1_toe(game, "Sappers"), 4)
  expect_equal(v1_toe(game, "Riflemen"), 8)
  expect_equal(v1_toe(game, "Arditi"), 5)
  expect_equal(v1_toe(game, "Fanti"), 6)
})

test_that("15.83 (V561): only units that took part may be named for losses", {
  expect_error(v1_push(v1_staffed(), defender_losses = c(Riflemen = 1)), class = "rule_violation")
})

v1_contact <- function(key = "assault") {
  game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Riflemen", "Commonwealth", "C2003", v1_foot(8)) |>
    add_custom_unit("Gunners", "Commonwealth", "C2003", v1_guns(6)) |>
    add_custom_unit("Fanti", "Italian", "C2004", v1_foot(6), stacking = 3) |>
    v1_phase(key, "commonwealth")
}

test_that("10.31 (V416): a hex that was not attacked is an unmet duty at the end of the assault step", {
  expect_equal(duty_to_attack(v1_contact()), "C2004")
  expect_equal(unmet_duty(v1_contact()), "C2004")
})

test_that("10.31 (V416): a close assault meets the duty to attack", {
  game <- close_assault(v1_contact(), "Riflemen", "C2004", attacker_roll = 34, defender_roll = 42, morale_rolls = c(33, 33), retreat_path = character())
  expect_equal(v1_unit(game, "Fanti")$hex, "C2004")
  expect_equal(unmet_duty(game), character())
  expect_equal(settle_duty(game)$units, game$units)
})

test_that("10.33, 10.34 (V416): a barrage holds a hex off only with a point for each battalion in it", {
  enough <- fire_barrage(v1_contact("barrage"), "Gunners", "Fanti", roll = 66)
  expect_equal(unmet_duty(v1_phase(enough)), character())
  short <- fire_barrage(v1_contact("barrage"), "Gunners", "Fanti", toe = 1, roll = 66)
  expect_equal(unmet_duty(v1_phase(short)), "C2004")
})

test_that("10.31, F143: under reading B any barrage meets the duty to attack", {
  short <- fire_barrage(v1_contact("barrage"), "Gunners", "Fanti", toe = 1, roll = 66)
  expect_equal(unmet_duty(v1_phase(short)), "C2004")
  expect_equal(unmet_duty(set_rulings(v1_phase(short), F143 = "B")), character())
  expect_equal(unmet_duty(set_rulings(v1_contact(), F143 = "B")), "C2004")
})

test_that("10.36 (V416): a unit that owed an attack retreats three hexes and earns 3 disorganization points", {
  game <- settle_duty(v1_contact())
  expect_equal(hex_distance("C2003", v1_unit(game, "Riflemen")$hex), 3)
  expect_gte(hex_distance("C2004", v1_unit(game, "Riflemen")$hex), 3)
  expect_equal(v1_unit(game, "Riflemen")$cohesion, -3)
  expect_equal(v1_unit(game, "Gunners")$hex, "C2003")
  expect_true(all(c("10.31", "10.36") %in% game_log(game)$case))
  named <- settle_duty(v1_contact(), list(Riflemen = c("C2103", "C2203", "C2303")))
  expect_equal(v1_unit(named, "Riflemen")$hex, "C2303")
})

test_that("10.36, 15.34 (V416): ruling F13 A makes the retreat one hex without disorganization", {
  game <- v1_contact()
  game$rulings$F13 <- "A"
  game <- settle_duty(game)
  expect_equal(hex_distance("C2003", v1_unit(game, "Riflemen")$hex), 1)
  expect_equal(v1_unit(game, "Riflemen")$cohesion, 0)
})

v1_differential <- function(game) {
  game <- v1_push(game, retreat_path = character())
  text <- game_log(game)$text[game_log(game)$case == "15.79"]
  as.numeric(stringr::str_match(text, "differential (-?\\d+)")[, 2])
}
v1_field <- function(game, hex, side) {
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = hex, kind = "minefield", level = 1, max_level = 1, side = side))
  game
}

test_that("26.26, chart 8.37 note 13 (X02): one shift for the defender's own field or for attackers in it, none for the attacker's field", {
  plain <- v1_differential(v1_melee())
  expect_equal(v1_differential(v1_field(v1_melee(), "C2004", "axis")), plain - 1)
  expect_equal(v1_differential(v1_field(v1_melee(), "C2004", "commonwealth")), plain)
  expect_equal(v1_differential(v1_field(v1_melee(), "C2003", "axis")), plain - 1)
  both <- v1_melee() |> v1_field("C2003", "axis") |> v1_field("C2004", "axis")
  expect_equal(v1_differential(both), plain - 1)
})

test_that("26.26, F146: under B the defender shifts in a field that the attacker laid too", {
  plain <- v1_differential(v1_melee())
  laid <- v1_field(v1_melee(), "C2004", "commonwealth")
  expect_equal(v1_differential(laid), plain)
  expect_equal(v1_differential(set_rulings(laid, F146 = "B")), plain - 1)
})

v1_released <- function(game, unit, from = 2) set_mark(game, v1_unit(game, unit)$unit_id, "released from", from, "stage")

test_that("18.24, F145: return fire of a released unit earns the point under A and not under B", {
  game <- v1_melee()
  phasing <- sandfront:::phasing_side(game)
  foe <- game$units$unit_id[game$units$side != phasing][1]
  game <- set_mark(game, foe, "released from", 2, "stage")
  cohesion <- \(state) state$units$cohesion[state$units$unit_id == foe]
  expect_equal(cohesion(sandfront:::reserve_fights(game, foe)), cohesion(game) - 1)
  other <- set_rulings(game, F145 = "B")
  local_rulings(other)
  expect_equal(cohesion(sandfront:::reserve_fights(other, foe)), cohesion(game))
})

test_that("18.24 (X04): a unit released from Reserve II earns one disorganization point when it assaults", {
  game <- v1_push(v1_released(v1_melee(), "Sappers"), retreat_path = character())
  plain <- v1_push(v1_melee(), retreat_path = character())
  expect_equal(v1_unit(game, "Sappers")$cohesion, v1_unit(plain, "Sappers")$cohesion - 1)
  expect_equal(v1_unit(game, "Riflemen")$cohesion, v1_unit(plain, "Riflemen")$cohesion)
  expect_true("18.24" %in% game_log(game)$case)
  one <- v1_push(v1_released(v1_melee(), "Sappers", 1), retreat_path = character())
  expect_equal(v1_unit(one, "Sappers")$cohesion, v1_unit(plain, "Sappers")$cohesion)
})

test_that("18.24 (X04): the point is earned once in a stage, by a barrage too", {
  game <- v1_released(v1_contact("barrage"), "Gunners") |>
    add_custom_unit("Arditi", "Italian", "C2004", v1_foot(6))
  game <- fire_barrage(game, "Gunners", "Fanti", toe = 1, roll = 66)
  expect_equal(v1_unit(game, "Gunners")$cohesion, -1)
  game <- fire_barrage(game, "Gunners", "Arditi", toe = 1, roll = 66)
  expect_equal(v1_unit(game, "Gunners")$cohesion, -1)
})

test_that("18.23, 18.24 (X04): a released unit makes one close assault in the stage", {
  game <- v1_released(v1_melee(), "Sappers", 1) |>
    add_custom_unit("Arditi", "Italian", "C2104", v1_foot(6))
  game <- close_assault(game, "Sappers", "C2004", toe = 1, attacker_roll = 34, defender_roll = 42, morale_rolls = c(33, 33), retreat_path = character())
  expect_error(close_assault(game, "Sappers", "C2104", toe = 1), "18.23", fixed = TRUE, class = "rule_violation")
  free <- close_assault(v1_melee() |> add_custom_unit("Arditi", "Italian", "C2104", v1_foot(6)), "Sappers", "C2004", toe = 1,
                        attacker_roll = 34, defender_roll = 42, morale_rolls = c(33, 33), retreat_path = character())
  expect_no_error(close_assault(free, "Sappers", "C2104", toe = 1, attacker_roll = 34, defender_roll = 42, morale_rolls = c(33, 33), retreat_path = character()))
})

v1_scouts <- function(key = "assault") {
  game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Riflemen", "Commonwealth", "C2003", v1_foot(8)) |>
    add_custom_unit("Gunners", "Commonwealth", "C2003", v1_guns(6)) |>
    add_custom_unit("Cars", "Commonwealth", "C2103", strength_of("Stuart M3", 6), category = "recce") |>
    add_custom_unit("Fanti", "Italian", "C2004", v1_foot(6)) |>
    add_custom_unit("Arditi", "Italian", "C2104", v1_foot(6)) |>
    add_custom_unit("Autoblinde", "Italian", "C2005", strength_of("Stuart M3", 6), category = "recce") |>
    v1_phase(key, "commonwealth")
}
v1_half <- function(game, key, player) {
  steps <- sequence_of_play()
  game$clock$step <- which(steps$key == key & steps$player == player)[1]
  game
}

test_that("16.21 (V576): a close assault bars the patrols of the player who made it, not those of the other player", {
  game <- close_assault(v1_scouts(), "Riflemen", "C2004", attacker_roll = 34, defender_roll = 42, morale_rolls = c(33, 33), retreat_path = character())
  expect_error(send_patrol(v1_half(game, "patrol", "A"), "Cars", "C2104", rolls = c(3, 4, 5)), "16.21", fixed = TRUE, class = "rule_violation")
  expect_no_error(send_patrol(v1_half(game, "patrol", "B"), "Autoblinde", "C2103", rolls = c(3, 4, 5)))
})

test_that("16.21 (V576): a barrage does not bar patrols; under ruling F59 B the outline of 48.0 does in a logistics game", {
  game <- fire_barrage(v1_scouts("barrage"), "Gunners", "Fanti", toe = 1, roll = 66)
  expect_no_error(send_patrol(v1_half(game, "patrol", "A"), "Cars", "C2104", rolls = c(3, 4, 5)))
  game$options$logistics <- TRUE
  game$rulings$F59 <- "B"
  expect_error(send_patrol(v1_half(game, "patrol", "A"), "Cars", "C2104", rolls = c(3, 4, 5)), "48.0", fixed = TRUE, class = "rule_violation")
})

test_that("48.0 C.5, 5.2 C.3 (V222): units train in the training step of the organization phase", {
  map <- example_map()
  map$hexes$name[map$hexes$hex == "C2002"] <- "Helwan"
  game <- game_new(map, strict = TRUE) |>
    add_custom_unit("Recruits", "Commonwealth", "C2002", v1_foot(6), basic_morale = 1) |>
    add_custom_unit("Instructors", "Commonwealth", "C2002", v1_foot(6), basic_morale = 1) |>
    edit_unit("Recruits", morale = 0)
  trained <- train_units(v1_phase(game, "training"), "Recruits")
  expect_equal(v1_unit(trained, "Recruits")$training, 1)
  expect_error(train_units(v1_phase(game, "patrol"), "Recruits"), "5.2", fixed = TRUE, class = "rule_violation")
})

v1_raw <- function(game) {
  text <- game_log(game)$text[game_log(game)$case == "15.79"]
  as.numeric(stringr::str_match(text, "against ([0-9.]+) raw")[, 2])
}

v1_supplied <- function(game) {
  game$options$logistics <- TRUE
  game |>
    add_dump("C2003", "commonwealth", ammunition = 50, fuel = 50, stores = 50, water = 50) |>
    add_dump("C2004", "axis", ammunition = 50, fuel = 50, stores = 50, water = 50)
}

test_that("52.51, 52.52 (V165): a unit without water does not assault in the logistics game", {
  game <- v1_supplied(v1_melee())
  expect_no_error(v1_push(game, retreat_path = character()))
  expect_error(v1_push(edit_unit(game, "Sappers", no_water = 1)), "[52.5", fixed = TRUE, class = "rule_violation")
})

test_that("52.51, 52.52 (V165): a dry defender halves its own raw points, not those of the hex", {
  game <- v1_supplied(v1_melee() |> add_custom_unit("Arditi", "Italian", "C2004", v1_foot(6)))
  expect_equal(v1_raw(v1_push(game, retreat_path = character())), 24)
  expect_equal(v1_raw(v1_push(edit_unit(game, "Arditi", no_water = 1), retreat_path = character())), 18)
})

test_that("12.11 (X05): an anti-tank unit is not placed back, since nothing treats it as back", {
  game <- v1_melee() |>
    add_custom_unit("Six-pounders", "Commonwealth", "C2003", v1_guns(4), category = "anti-tank") |>
    v1_phase("position", "commonwealth")
  expect_error(set_position(game, "Six-pounders", "back"), "12.11", fixed = TRUE, class = "rule_violation")
  expect_no_error(set_position(game, "Six-pounders", "forward"))
})
