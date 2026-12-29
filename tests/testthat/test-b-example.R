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

infantry <- function(toe) gear("infantry", "infantry", toe, close_assault_attack = 2, close_assault_defense = 2)
stuart <- function(toe = 8) gear("Stuart", "tank", toe, anti_armor = 4, armor_protection = 3, close_assault_attack = 4, close_assault_defense = 4)
crusader <- function(toe = 7) gear("Crusader II", "tank", toe, anti_armor = 3, armor_protection = 3, close_assault_attack = 4, close_assault_defense = 4)
panzer <- function(toe = 8) gear("Pz III Special", "tank", toe, anti_armor = 6, armor_protection = 4, close_assault_attack = 7, close_assault_defense = 5)
howitzer <- function(toe) gear("105mm", "artillery", toe, barrage = 9, vulnerability = 9)

printed <- function(crusaders = 7, panzers = 8) {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Stuarts", "Commonwealth", "C2106", stuart(), basic_morale = 1) |>
    add_custom_unit("Crusaders", "Commonwealth", "C2106", crusader(crusaders), basic_morale = 1) |>
    add_custom_unit("Motor infantry", "Commonwealth", "C2106", infantry(5), basic_morale = 1) |>
    add_custom_unit("2-pounders", "Commonwealth", "C2106", gear("2-pounder", "anti-tank", 6, anti_armor = 4, vulnerability = 2), basic_morale = 1) |>
    add_custom_unit("25-pounders", "Commonwealth", "C2106", gear("25-pounder", "artillery", 6, barrage = 8, vulnerability = 6), basic_morale = 1) |>
    add_custom_unit("I Infantry", "German", "C2005", infantry(7), basic_morale = 2) |>
    add_custom_unit("II Infantry", "German", "C2005", infantry(7), basic_morale = 2) |>
    add_custom_unit("Panzers", "German", "C2005", panzer(panzers), basic_morale = 2) |>
    add_custom_unit("105mm regiment", "German", "C2005", howitzer(6), basic_morale = 2) |>
    add_custom_unit("III Infantry", "German", "C2006", infantry(7), basic_morale = 2) |>
    add_custom_unit("105mm battery", "German", "C2006", howitzer(4), basic_morale = 2)
  game$units$cohesion <- ifelse(game$units$side == "axis", -2, -3)
  phase(game, "position", "axis")
}

test_that("15.EX n5: the Commonwealth hex is rough and the Axis hexes are clear", {
  expect_equal(hex_terrain(example_map(), c("C2106", "C2005", "C2006")), c("rough", "clear", "clear"))
})

test_that("15.EX n17: ten 105mm points at rating 9 are 90 raw and 9 actual barrage points", {
  expect_equal(raw_points(howitzer(10), "barrage"), 90)
  expect_equal(actual_points(90), 9)
})

test_that("15.EX n18: six 25-pounder points at rating 8 are 48 raw and 5 actual", {
  expect_equal(raw_points(gear("25-pounder", "artillery", 6, barrage = 8), "barrage"), 48)
  expect_equal(actual_points(48), 5)
})

test_that("15.EX n20: rough terrain shifts the 9-10 column to the 7-8 column", {
  expect_equal(barrage_shift("rough", target = "armor"), -1)
  expect_equal(chart_column("12.6", 9, barrage_shift("rough", target = "armor")), chart_column("12.6", 8))
})

test_that("15.EX n21: 25 on the 7-8 column pins the tank battalion", {
  skip("15.EX n21 loses to chart 12.6: armor on the 7-8 column is pinned on 41 to 66, not on 36 or lower")
})

test_that("15.EX n23: a single die of 6 destroys two truck points", {
  skip("15.EX n23 loses to chart 12.6: trucks have a two-dice column")
})

test_that("15.EX n24: 61 on the 5-6 column has no effect on infantry", {
  skip("15.EX n24 loses to chart 12.6: infantry on the 5-6 column is pinned on 42 to 65")
})

test_that("15.EX n13 to n25: the barrages as the engine resolves them, with rolls that give the printed outcome", {
  game <- printed() |>
    set_position("25-pounders", "back") |>
    phase("barrage", "axis") |>
    fire_barrage(c("105mm regiment", "105mm battery"), "Stuarts", roll = 45) |>
    fire_barrage("25-pounders", "I Infantry", roll = 41)
  shots <- game_log(game)$text[game_log(game)$case == "12.6"]
  expect_match(shots[1], "^9 points on Stuarts, roll 45: pinned")
  expect_match(shots[2], "^5 points on I Infantry, roll 41: 0 points lost")
  expect_true(unit(game, "Stuarts")$pinned)
  expect_false(unit(game, "I Infantry")$pinned)
  expect_equal(sum(game$strength$toe), 8 + 7 + 5 + 6 + 6 + 7 + 7 + 8 + 6 + 7 + 4)
})

test_that("15.EX n33, n34: 30 raw anti-armor points for the Axis and 24 for the Commonwealth", {
  expect_equal(raw_points(panzer(5), "anti_armor"), 30)
  expect_equal(actual_points(30), 3)
  expect_equal(raw_points(gear("2-pounder", "anti-tank", 6, anti_armor = 4), "anti_armor"), 24)
  expect_equal(actual_points(24), 2)
})

test_that("15.EX n37: the Axis rolls 51 and the table gives 4", {
  expect_equal(anti_armor_fire(30, shift = anti_armor_shift("rough"), phasing = TRUE, roll = 51), 4)
})

test_that("15.EX n38 to n40: four damage points remove two Crusader points; the pinned Stuarts are left out", {
  expect_equal(absorb_damage(crusader(7), 4)$lost, 2)
  game <- printed() |>
    edit_unit("Stuarts", pinned = TRUE) |>
    phase("anti-armor", "axis") |>
    fire_anti_armor("Panzers", "C2106", toe = 5, roll = 51) |>
    resolve_anti_armor()
  expect_match(game_log(game)$text[game_log(game)$case == "14.6"], "30 raw points on C2106, roll 51: 4 damage")
  expect_equal(toe_of(game, "Crusaders"), 5)
  expect_equal(toe_of(game, "Stuarts"), 8)
  expect_equal(game$vehicles$model, "Crusader II")
  expect_equal(game$vehicles$toe, 2)
})

test_that("15.EX n41: the Commonwealth rolls 55 and gets 3", {
  skip("15.EX n41 loses to chart 14.6: two points and a roll of 55 give 5")
})

test_that("15.EX n42: armor protection 4 means one Panzer point for 3 damage, taken from the points on anti-armor", {
  expect_equal(absorb_damage(panzer(8), 3)$lost, 1)
  game <- printed() |>
    phase("anti-armor", "axis") |>
    fire_anti_armor("Panzers", "C2106", toe = 5, roll = 51) |>
    fire_anti_armor("2-pounders", "C2005", roll = 33) |>
    resolve_anti_armor()
  expect_match(game_log(game)$text[game_log(game)$case == "14.6"][2], "24 raw points on C2005, roll 33: 2 damage")
  expect_equal(toe_of(game, "Panzers"), 7)
  expect_equal(game$combat$fired[game$combat$unit_id == unit(game, "Panzers")$unit_id], 4)
})

test_that("15.EX n44, n45: 42 raw from the infantry and 21 from the tanks are 63 raw and 6 actual, with no penalty", {
  expect_equal(raw_points(infantry(21), "close_assault_attack"), 42)
  expect_equal(raw_points(panzer(3), "close_assault_attack"), 21)
  expect_equal(actual_points(63), 6)
  expect_equal(combined_arms_penalty(tanks = 3, infantry = 21), 0)
})

test_that("15.EX n46: the Commonwealth counts seven Crusader points for 38 raw", {
  skip("15.EX n46 loses to case 11.0: strengths are recalculated after anti-armor losses")
})

test_that("15.EX n47: two tank points more than infantry cost one actual point", {
  expect_equal(combined_arms_penalty(tanks = 7, infantry = 5), 1)
})

test_that("15.EX n48: the basic differential is 6 against 3, +3", {
  steps <- assault_differential(63, 38, attacker_tanks = c(3, 0), attacker_infantry = c(14, 7), defender_tanks = 7, defender_infantry = 5)
  expect_equal(steps$columns[1], 3)
})

test_that("15.EX n50 to n54: morale +2 against -1 shifts three columns", {
  axis <- morale_check(basic = 2, cohesion = -2, roll = 21)
  commonwealth <- morale_check(basic = 1, cohesion = -3, roll = 53, role = "defender", own = 38, enemy = 63)
  expect_equal(axis$morale, 2)
  expect_equal(commonwealth$modifier, -2)
  expect_equal(commonwealth$morale, -1)
  expect_equal(morale_shift(axis$morale, commonwealth$morale), 3)
})

test_that("15.EX n55 to n57: rough terrain gives two columns back and the assault is on the +4 column", {
  expect_equal(close_assault_shift("rough"), -2)
  expect_equal(size_shift("brigade", "brigade"), 0)
  steps <- assault_differential(63, 38, attacker_tanks = c(3, 0), attacker_infantry = c(14, 7), defender_tanks = 7, defender_infantry = 5,
                                terrain = close_assault_shift("rough"), attacker_size = "brigade", defender_size = "brigade", morale = 3)
  expect_equal(tail(steps$columns, 1), 4)
})

test_that("15.EX n59: the Axis throws 32, loses 5% and is not engaged", {
  result <- assault_result(4, attacker_roll = 32, defender_roll = 21, capture_rolls = c(1, 4))
  expect_equal(result$attacker_loss, 5)
  expect_false(result$engaged)
})

test_that("15.EX n60: the Commonwealth throws 21, loses 15% with 33% captured on a die of 4 and retreats one hex", {
  skip("15.EX n60 loses to chart 15.89 and case 15.73: a die of 4 captures 50%")
})

test_that("15.EX n61, n62: 5% of 63 raw is 4 raw points, two infantry points", {
  expect_equal(assault_loss_points(5, 63, "attacker"), 4)
  expect_equal(remove_losses(infantry(7), 4, "close_assault_attack")$lost, 2)
})

test_that("15.EX n63 to n65: forward artillery loses 2 vulnerability points, one 105mm point", {
  expect_equal(gun_losses(4), 2)
  expect_equal(remove_losses(howitzer(6), 2, "vulnerability")$lost, 1)
})

test_that("15.EX n68 to n71: 38 and 32 raw are 70, 15% is 10 raw, and a third of that is 4 raw captured", {
  expect_equal(raw_points(stuart(8), "close_assault_defense"), 32)
  expect_equal(assault_loss_points(15, 38 + 32, "defender"), 10)
  expect_equal(captured_points(10, 33), 4)
})

test_that("15.EX n72: two infantry points, one Stuart point and one more infantry point absorb 10 raw", {
  expect_equal(2 * 2 + 1 * 4 + 1 * 2, 10)
  expect_equal(remove_losses(infantry(5), 4, "close_assault_defense")$lost, 2)
})

test_that("15.EX n43 to n73: the assault as printed, from the strengths the example uses", {
  game <- printed(crusaders = 7, panzers = 7)
  # the example leaves out the breakdown check that follows the retreat (21.24)
  game$strength$bar <- NA_real_
  game <- game |>
    edit_unit("Stuarts", pinned = TRUE) |>
    edit_unit("25-pounders", back = TRUE) |>
    phase("assault", "axis") |>
    close_assault(c("I Infantry", "II Infantry", "Panzers", "III Infantry"), "C2106", toe = c(7, 7, 3, 7),
                  attacker_roll = 32, defender_roll = 21, morale_rolls = c(21, 53), capture_rolls = c(1, 4), retreat_path = "C2206")
  log <- game_log(game, 50)
  expect_match(log$text[log$case == "15.79"], "assault on C2106: 63 against 38 raw points, differential 4, losses 5% and 15%")
  expect_equal(toe_of(game, "I Infantry") + toe_of(game, "II Infantry") + toe_of(game, "III Infantry"), 21 - 2)
  expect_equal(toe_of(game, "Panzers"), 7)
  expect_equal(toe_of(game, "105mm regiment") + toe_of(game, "105mm battery"), 10 - 1)
  expect_true(all(game$units$hex[game$units$side == "commonwealth"] == "C2206"))
  expect_false(any(game$units$engaged))
  expect_equal(toe_of(game, "25-pounders"), 6)
  before <- raw_points(dplyr::bind_rows(stuart(8), crusader(7), infantry(5)), "close_assault_defense")
  left <- game$strength[game$strength$unit_id %in% game$units$unit_id[game$units$name %in% c("Stuarts", "Crusaders", "Motor infantry")], ]
  expect_gte(before - raw_points(left, "close_assault_defense"), 10)
  expect_lte(before - raw_points(left, "close_assault_defense"), 13)
  stormed <- game$units$name %in% c("I Infantry", "II Infantry", "Panzers", "III Infantry")
  expect_equal(unique(game$units$cohesion[stormed]), 1)
  expect_equal(unique(game$units$cohesion[game$units$side == "axis" & !stormed]), -2)
})

test_that("15.EX: the whole combat through the engine, with strengths recalculated after anti-armor fire (11.0)", {
  game <- printed() |>
    set_position("25-pounders", "back") |>
    phase("barrage", "axis") |>
    fire_barrage(c("105mm regiment", "105mm battery"), "Stuarts", roll = 45) |>
    fire_barrage("25-pounders", "I Infantry", roll = 41) |>
    phase("anti-armor", "axis") |>
    fire_anti_armor("Panzers", "C2106", toe = 5, roll = 51) |>
    fire_anti_armor("2-pounders", "C2005", roll = 55) |>
    resolve_anti_armor() |>
    phase("assault", "axis")
  expect_equal(toe_of(game, "Crusaders"), 5)
  expect_equal(toe_of(game, "Panzers"), 6)
  fought <- close_assault(game, c("I Infantry", "II Infantry", "Panzers", "III Infantry"), "C2106",
                          attacker_roll = 32, defender_roll = 21, morale_rolls = c(21, 53), capture_rolls = c(1, 4), retreat_path = "C2206")
  log <- game_log(fought, 60)
  expect_match(log$text[log$case == "15.79"], "assault on C2106: 63 against 30 raw points, differential 7")
  paid <- end_combat(fought)
  expect_equal(unique(paid$units$cp_spent[paid$units$side == "axis" & paid$units$active]), 5)
  expect_equal(unique(paid$units$cp_spent[paid$units$side == "commonwealth" & paid$units$active & paid$units$hex == "C2106"]), 3)
  expect_false(any(paid$units$pinned))
  expect_equal(nrow(paid$combat), 0)
})

test_that("15.EX n62 to n73: the players name the points of the example, and F119 decides on the 2-pounders", {
  fight <- function(reading) {
    game <- set_rulings(printed(crusaders = 7, panzers = 7), F119 = reading)
    game$strength$bar <- NA_real_
    game |>
      edit_unit("Stuarts", pinned = TRUE) |>
      edit_unit("25-pounders", back = TRUE) |>
      phase("assault", "axis") |>
      close_assault(c("I Infantry", "II Infantry", "Panzers", "III Infantry"), "C2106", toe = c(7, 7, 3, 7),
                    attacker_losses = c("I Infantry" = 1, "II Infantry" = 1), defender_losses = c("Motor infantry" = 3, "Stuarts" = 1),
                    attacker_roll = 32, defender_roll = 21, morale_rolls = c(21, 53), capture_rolls = c(1, 4), retreat_path = "C2206")
  }
  names <- c("I Infantry", "II Infantry", "III Infantry", "Panzers", "105mm regiment", "105mm battery", "Stuarts", "Crusaders", "Motor infantry", "2-pounders", "25-pounders")
  left <- function(game) vapply(names, \(name) toe_of(game, name), 0)
  example <- c(6, 6, 7, 7, 5, 4, 7, 7, 2, 6, 6)
  expect_equal(unname(left(fight("B"))), example)
  expect_equal(unname(left(fight("A"))), replace(example, 10, 3))
})
