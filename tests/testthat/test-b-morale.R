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

test_that("chart 17.4: cells", {
  expect_equal(chart_result("17.4", "morale", chart_column("17.4", -4), 42), "-2")
  expect_equal(chart_result("17.4", "morale", chart_column("17.4", 2), 63), "0")
  expect_equal(chart_result("17.4", "morale", chart_column("17.4", -7), 64), "surrender")
  expect_equal(chart_result("17.4", "morale", chart_column("17.4", 8), 11), "+4")
})

test_that("17.22: basic +1 at cohesion -4 with a roll of 42 is -1", {
  check <- morale_check(basic = 1, cohesion = -4, roll = 42)
  expect_equal(check$modifier, -2)
  expect_equal(check$morale, -1)
})

test_that("17.23: a +2 unit with a +4 modifier has +3, not +6", {
  expect_equal(morale_check(basic = 2, cohesion = 8, roll = 11)$morale, 3)
  expect_equal(morale_check(basic = -2, cohesion = -10, roll = 35)$morale, -3)
})

test_that("17.24: cohesion beyond -17 and +8 uses the last rows", {
  expect_equal(morale_check(0, -20, roll = 33)$surrender, morale_check(0, -17, roll = 33)$surrender)
  expect_equal(morale_check(0, 10, roll = 33)$morale, morale_check(0, 8, roll = 33)$morale)
})

test_that("17.25, 17.26: surrender stands for basic 0 and is -4 for basic +1", {
  expect_true(morale_check(basic = 0, cohesion = -10, roll = 54)$surrender)
  steady <- morale_check(basic = 1, cohesion = -10, roll = 54)
  expect_false(steady$surrender)
  expect_equal(steady$modifier, -4)
  expect_equal(steady$morale, -3)
})

test_that("17.26: the exception ends at cohesion -11 or against three times the strength", {
  expect_true(morale_check(basic = 1, cohesion = -11, roll = 51)$surrender)
  expect_true(morale_check(basic = 1, cohesion = -10, roll = 54, own = 10, enemy = 30)$surrender)
  expect_false(morale_check(basic = 1, cohesion = -10, roll = 54, own = 10, enemy = 29)$surrender)
})

test_that("17.28: adjusted morale 0 under Rommel is +1, and +3 becomes +4", {
  expect_equal(morale_check(basic = 0, cohesion = 0, roll = 11, rommel = FALSE)$morale + 1,
               morale_check(basic = 0, cohesion = 0, roll = 11, rommel = TRUE)$morale)
  expect_equal(morale_check(basic = 3, cohesion = 8, roll = 11, rommel = TRUE)$morale, 4)
})

test_that("15.64: two divisions at +3 and +1 average +2, and 43 at cohesion -4 leaves 0", {
  axis <- morale_check(basic = round_half_up(mean(c(3, 1))), cohesion = -4, roll = 43)
  expect_equal(axis$modifier, -2)
  expect_equal(axis$morale, 0)
})

test_that("15.64: +1 at cohesion +2 with a roll of 63 stays +1 and the shift is -1", {
  commonwealth <- morale_check(basic = 1, cohesion = 2, roll = 63)
  expect_equal(commonwealth$morale, 1)
  expect_equal(morale_shift(attacker = 0, defender = commonwealth$morale), -1)
})

test_that("15.63, 17.1: the largest unit decides, and a battalion with its parent uses the parent's morale", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Brigade", "Commonwealth", "C2003", foot(10), stacking = 2, basic_morale = 2) |>
    add_custom_unit("Battalion", "Commonwealth", "C2003", foot(10), basic_morale = -2) |>
    add_custom_unit("Fanti", "Italian", "C2004", foot(10)) |>
    phase("assault", "commonwealth")
  brigade <- unit(game, "Brigade")$unit_id
  alone <- close_assault(game, "Battalion", "C2004", attacker_roll = 66, defender_roll = 66, morale_rolls = c(46, 46))
  joined <- edit_unit(game, "Battalion", attached_to = brigade, assigned_to = brigade) |>
    close_assault("Battalion", "C2004", attacker_roll = 66, defender_roll = 66, morale_rolls = c(46, 46))
  differential <- function(g) as.numeric(sub(".*differential (-?[0-9]+),.*", "\\1", game_log(g)$text[game_log(g)$case == "15.79"]))
  expect_equal(differential(joined) - differential(alone), 4)
})

test_that("17.1, F124: under reading B a battalion attached to a force it is not assigned to uses the morale of that force", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Brigade", "Commonwealth", "C2003", foot(10), stacking = 2, basic_morale = 2) |>
    add_custom_unit("Battalion", "Commonwealth", "C2003", foot(10), basic_morale = -2) |>
    add_custom_unit("Fanti", "Italian", "C2004", foot(10)) |>
    phase("assault", "commonwealth")
  lent <- edit_unit(game, "Battalion", attached_to = unit(game, "Brigade")$unit_id)
  local_rulings(lent)
  expect_equal(sandfront:::unit_morale(lent, "Battalion"), -2)
  other <- set_rulings(lent, F124 = "B")
  local_rulings(other)
  expect_equal(sandfront:::unit_morale(other, "Battalion"), 2)
  assault <- \(g) close_assault(g, "Battalion", "C2004", attacker_roll = 66, defender_roll = 66, morale_rolls = c(46, 46))
  differential <- function(g) as.numeric(sub(".*differential (-?[0-9]+),.*", "\\1", game_log(g)$text[game_log(g)$case == "15.79"]))
  expect_equal(differential(assault(other)) - differential(assault(lent)), 4)
})

test_that("17.34: six stages raise morale by one, never past the basic rating", {
  expect_equal(train_morale(arrival = -1, basic = 1, stages = 6), 0)
  expect_equal(train_morale(arrival = 1, basic = 2, stages = 6), 2)
  expect_equal(train_morale(arrival = 1, basic = 2, stages = 5), 1)
  expect_equal(train_morale(arrival = 1, basic = 2, stages = 30), 2)
})

test_that("17.32: the training areas", {
  expect_true(all(training_place(c("Cairo", "Helwan", "Alexandria", "Amiriya", "Aboukir", "Deghelia"))))
  expect_false(training_place("Tobruk"))
})

camp <- function() {
  map <- example_map()
  map$hexes$name[map$hexes$hex == "C2002"] <- "Helwan"
  game_new(map, strict = FALSE) |>
    add_custom_unit("Recruits", "Commonwealth", "C2002", foot(), basic_morale = 1) |>
    add_custom_unit("Instructors", "Commonwealth", "C2002", foot(), basic_morale = 1) |>
    add_custom_unit("Tank recruits", "Commonwealth", "C2002", tanks(), basic_morale = 1) |>
    add_custom_unit("Elsewhere", "Commonwealth", "C2003", foot(), basic_morale = 1) |>
    add_custom_unit("Reclute", "Italian", "C2002", foot(), basic_morale = 1) |>
    edit_unit(c("Recruits", "Tank recruits", "Elsewhere", "Reclute"), morale = 0)
}

test_that("17.34: a stage of training counts and the sixth raises morale", {
  game <- camp() |> edit_unit("Recruits", training = 4)
  fifth <- train_units(game, "Recruits")
  expect_equal(unit(fifth, "Recruits")$training, 5)
  expect_equal(unit(fifth, "Recruits")$morale, 0)
  expect_equal(tail(game_log(fifth)$case, 1), "17.34")
  fifth$marks <- fifth$marks[0, ]
  sixth <- train_units(fifth, "Recruits")
  expect_equal(unit(sixth, "Recruits")$morale, 1)
  expect_error(train_units(sixth, "Recruits"), class = "rule_violation")
})

test_that("17.33: a unit that spent capability points does not train", {
  expect_error(train_units(edit_unit(camp(), "Recruits", cp_spent = 1), "Recruits"), class = "rule_violation")
})

test_that("17.32: a unit outside the training areas does not train", {
  expect_error(train_units(camp(), "Elsewhere"), class = "rule_violation")
})

test_that("17.35: a unit with tanks needs a tank battalion, and an instructor needs a third of its strength", {
  expect_error(train_units(camp(), "Tank recruits"), class = "rule_violation")
  weak <- camp()
  instructors <- weak$strength$unit_id == unit(weak, "Instructors")$unit_id
  weak$strength$toe[instructors] <- 2
  expect_equal(train_units(weak, "Recruits")$units$training[1], 1)
  weak$strength$toe[instructors] <- 1
  expect_error(train_units(weak, "Recruits"), class = "rule_violation")
})

test_that("17.3: only Commonwealth units train", {
  expect_error(train_units(camp(), "Reclute"), class = "rule_violation")
})

test_that("17.36: without names every unit that qualifies trains and the others are left alone", {
  game <- train_units(camp())
  expect_equal(game$units$training, c(1, 0, 0, 0, 0))
  expect_equal(train_units(game)$units$training, c(1, 0, 0, 0, 0))
})

test_that("17.56: a roll of 4 destroys 30% of tanks and guns and 60% of trucks", {
  expect_equal(destroy_materiel(10, "tank or gun", roll = 4), 3)
  expect_equal(destroy_materiel(10, "truck", roll = 4), 6)
  expect_equal(destroy_materiel(7, "tank or gun", roll = 4), 2)
  expect_equal(destroy_materiel(10, "tank or gun", roll = 1), 0)
})

parley <- function() {
  game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Fanti", "Italian", "C2004", foot(6), trucks = c(0, 5, 0)) |>
    add_custom_unit("Carri", "Italian", "C2004", tanks(10)) |>
    add_custom_unit("Colonna", "Italian", "C2004", trucks = c(0, 10, 0)) |>
    add_custom_unit("Riflemen", "Commonwealth", "C2003", dplyr::mutate(foot(8), cpa = 10)) |>
    add_custom_unit("Far away", "Commonwealth", "C2008", foot(8))
}

test_that("17.51, 17.54: units surrender to an adjacent enemy unit, which spends 2 points", {
  game <- voluntary_surrender(parley(), "C2004", "Riflemen")
  expect_false(any(game$units$active[game$units$side == "axis"]))
  expect_equal(unit(game, "Riflemen")$cp_spent, 2)
  expect_equal(sum(game$prisoners$points), 6)
  expect_true(all(c("17.54", "17.5") %in% game_log(game)$case))
  expect_equal(sum(game$vehicles$toe[game$vehicles$model == "tank"]), 10)
})

test_that("17.55, 17.56: tanks and unit trucks may be destroyed first, convoys may not", {
  game <- voluntary_surrender(parley(), "C2004", "Riflemen", destroy_first = c(4, 6))
  expect_equal(sum(game$vehicles$toe[game$vehicles$model == "tank"]), 7)
  expect_equal(sum(game$vehicles$toe[game$vehicles$model == "medium truck"]), 10)
})

test_that("17.56: the die counts for all points together, rounded down once", {
  game <- parley() |> add_custom_unit("Altri carri", "Italian", "C2004", tanks(5))
  left <- voluntary_surrender(game, "C2004", "Riflemen", destroy_first = c(5, 1))
  expect_equal(sum(left$vehicles$toe[left$vehicles$model == "tank"]), 9)
  game <- parley() |> add_custom_unit("Pochi carri", "Italian", "C2004", tanks(5)) |> add_custom_unit("Ultimi carri", "Italian", "C2004", tanks(5))
  left <- voluntary_surrender(game, "C2004", "Riflemen", destroy_first = c(2, 1))
  expect_equal(sum(left$vehicles$toe[left$vehicles$model == "tank"]), 18)
})

test_that("17.52: no voluntary surrender in the middle of a combat segment", {
  expect_error(voluntary_surrender(phase(parley(), "anti-armor", "commonwealth"), "C2004", "Riflemen"), class = "rule_violation")
  expect_no_error(voluntary_surrender(phase(parley(), "movement", "commonwealth"), "C2004", "Riflemen"))
})

test_that("17.52: the enemy combat unit must be adjacent", {
  expect_error(voluntary_surrender(parley(), "C2004", "Far away"), class = "rule_violation")
})

test_that("17.54: an enemy that cannot spend 2 points cannot accept", {
  tired <- edit_unit(parley(), "Riflemen", cp_spent = 14)
  expect_error(voluntary_surrender(tired, "C2004", "Riflemen"), class = "rule_violation")
  expect_error(voluntary_surrender(edit_unit(parley(), "Riflemen", cohesion = -26), "C2004", "Riflemen"), class = "rule_violation")
})
