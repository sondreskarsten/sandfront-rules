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

melee <- function() {
  game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Riflemen", "Commonwealth", "C2003", foot(8)) |>
    add_custom_unit("Sappers", "Commonwealth", "C2003", foot(6)) |>
    add_custom_unit("Fanti", "Italian", "C2004", foot(6)) |>
    add_custom_unit("Cannoni", "Italian", "C2004", guns()) |>
    phase("assault", "commonwealth")
}

test_that("15.26: differential of 6 against 8 is -2", {
  steps <- assault_differential(60, 80)
  expect_equal(steps$columns[1], -2)
  expect_equal(tail(steps$columns, 1), -2)
})

test_that("15.28: raw points are used when both sides have fewer than ten", {
  expect_equal(assault_differential(8, 6)$columns[1], 2)
})

test_that("15.51: 24 raw against 12 would be +1 and is resolved on the +3 column", {
  steps <- assault_differential(24, 12)
  expect_equal(steps$columns[1], 1)
  expect_equal(steps$columns[steps$step == "two to one"], 2)
  expect_equal(tail(steps$columns, 1), 3)
})

test_that("15.27: shifts move the column of the chart, not the number", {
  expect_equal(tail(assault_differential(100, 50)$columns, 1), 9)
  expect_equal(tail(assault_differential(50, 100)$columns, 1), -8)
  expect_equal(tail(assault_differential(300, 10)$columns, 1), 17)
})

test_that("15.32: mountain turns a basic +4 into the +1 column", {
  expect_equal(close_assault_shift("mountain"), -3)
  expect_equal(tail(assault_differential(90, 50, terrain = close_assault_shift("mountain"))$columns, 1), 1)
})

test_that("15.32: salt marsh shifts one column for the attacker", {
  expect_equal(close_assault_shift("salt marsh"), 1)
})

test_that("15.33: a wadi lowers the differential by one", {
  expect_equal(close_assault_shift("clear", sides = "wadi"), -1)
})

test_that("15.35: fortification, rough terrain and a ridge add up", {
  expect_equal(close_assault_shift("rough", fortification = 2, sides = "ridge"), -7)
  two <- function() {
    local_rulings(list(F103 = "B"))
    close_assault_shift("rough", fortification = 2, sides = "ridge")
  }
  expect_equal(two(), -6)
})

test_that("15.36: down slope (+1) and up escarpment (-3) give -2", {
  expect_equal(close_assault_shift("clear", sides = c("down slope", "up escarpment")), -2)
})

test_that("15.4: two unsupported tank points of rating 7 drop to zero", {
  expect_equal(actual_points(2 * 7) - combined_arms_penalty(tanks = 2, infantry = 0), 0)
})

test_that("15.4: four unsupported tank points of rating 7 drop to one (erratum)", {
  expect_equal(actual_points(4 * 7) - combined_arms_penalty(tanks = 4, infantry = 0), 1)
})

test_that("15.4: the reduction never exceeds four and supported tanks lose nothing", {
  expect_equal(combined_arms_penalty(tanks = 30, infantry = 0), 4)
  expect_equal(combined_arms_penalty(tanks = 5, infantry = 5), 0)
})

test_that("15.53: size shifts follow chart 15.53", {
  rows <- charts[["15.53"]]$rows
  expect_equal(rows[[3]][[3]], 4)
  expect_equal(size_shift("division", "battalion"), 4)
  expect_equal(size_shift("division", "company"), 8)
  expect_equal(size_shift("battalion", "brigade"), -2)
  expect_equal(size_shift("battalion", "battalion"), 0)
})

test_that("15.54: a defender without rating gives three columns and no attacker losses", {
  steps <- assault_differential(40, 0, no_rating = TRUE)
  expect_equal(steps$columns[steps$step == "defender without rating"], 3)
  expect_equal(steps$columns[steps$step == "two to one"], 0)
  expect_equal(assault_result(7, attacker_roll = 11, defender_roll = 33, capture_rolls = c(1, 1), no_rating = TRUE)$attacker_loss, 0)
})

test_that("15.56: pinned defenders defend at zero and the column shifts two", {
  steps <- assault_differential(40, 30, all_pinned = TRUE)
  expect_equal(steps$columns[1], 4)
  expect_equal(steps$columns[steps$step == "all defenders pinned"], 2)
})

test_that("15.25: 2 and 1 of 7 points are probes, 3 and 1 make full assaults", {
  expect_true(is_probe(2 + 1, 7))
  expect_false(is_probe(3 + 1, 7))
})

test_that("chart 15.79 and 15.89: cells", {
  expect_equal(chart_result("15.79", "attacker loss", chart_column("15.79", 3), 34), "5")
  expect_equal(chart_result("15.79", "defender loss", chart_column("15.79", 4), 21), "15")
  expect_equal(chart_result("15.79", "defender loss", chart_column("15.79", 4), 40), "10")
  expect_equal(vapply(charts[["15.89"]]$rows, \(r) r[[2]], 1L), c(10L, 25L, 33L, 50L, 50L, 75L))
})

test_that("15.73: attacker at +3 throwing 34 loses 5% and is not engaged", {
  result <- assault_result(3, attacker_roll = 34, defender_roll = 66, capture_rolls = c(1, 1))
  expect_equal(result$attacker_loss, 5)
  expect_false(result$engaged)
  expect_equal(d66_sum(34), 7)
})

test_that("15.73: a defender's 34 at +3 means a retreat of one hex", {
  result <- assault_result(3, attacker_roll = 66, defender_roll = 34, capture_rolls = c(1, 1))
  expect_equal(result$retreat, 1)
  expect_equal(result$defender_captured, 0)
  expect_equal(result$attacker_captured, 0)
})

test_that("15.73: a defender throwing 12 at +3 loses 20%, and a die of 4 has half of it captured", {
  result <- assault_result(3, attacker_roll = 66, defender_roll = 12, capture_rolls = c(1, 4))
  expect_equal(result$defender_loss, 20)
  expect_equal(result$defender_captured, 50)
})

test_that("15.74: a retreat cancels an engaged result", {
  both <- assault_result(7, attacker_roll = 66, defender_roll = 66, capture_rolls = c(1, 1))
  expect_equal(both$retreat, 1)
  expect_false(both$engaged)
  expect_true(assault_result(7, attacker_roll = 66, defender_roll = 11, capture_rolls = c(1, 1))$engaged)
})

test_that("15.77: columns from +11 are overruns", {
  expect_true(assault_result(11, attacker_roll = 66, defender_roll = 66, capture_rolls = c(1, 1))$overrun)
  expect_false(assault_result(10, attacker_roll = 66, defender_roll = 66, capture_rolls = c(1, 1))$overrun)
})

test_that("15.93: a probe ignores engaged results and leaves no contact", {
  result <- assault_result(7, attacker_roll = 66, defender_roll = 11, capture_rolls = c(1, 1), probe = TRUE)
  expect_false(result$engaged)
  expect_false(result$contact)
})

test_that("15.83: 35.1 is 36 points for the attacker and 35 for the defender", {
  expect_equal(assault_loss_points(10, 351, "attacker"), 36)
  expect_equal(assault_loss_points(10, 351, "defender"), 35)
})

test_that("15.83: in an overrun 1.1 defender points become 2", {
  expect_equal(assault_loss_points(10, 11, "defender", overrun = TRUE), 2)
})

test_that("15.82: each hex not retreated adds 10%", {
  expect_equal(assault_loss_points(10, 100, "defender", hexes_short = 2), 30)
})

test_that("15.83: one infantry point with defensive rating 2 absorbs two raw points", {
  expect_equal(remove_losses(foot(5), 2, "close_assault_defense")$lost, 1)
  expect_equal(remove_losses(foot(5), 3, "close_assault_defense")$lost, 2)
})

test_that("15.83: losses are split evenly when half the points came from each of two hexes", {
  expect_equal(split_losses(10, c(20, 20)), c(5, 5))
  expect_equal(sum(split_losses(7, c(30, 10, 23))), 7)
})

test_that("15.84: forward guns lose vulnerability points for half of the raw points lost, at least one", {
  expect_equal(gun_losses(4), 2)
  expect_equal(gun_losses(1), 1)
  expect_equal(gun_losses(0), 0)
})

test_that("15.85: captured shares are rounded up", {
  expect_equal(captured_points(10, 33), 4)
  expect_equal(captured_points(10, 50), 5)
})

test_that("15.87: 30% of the points committed cost three disorganization points", {
  expect_true(heavy_losses(3, 10))
  expect_false(heavy_losses(2, 10))
})

test_that("15.95: a probe by recce units alone loses ten points less", {
  expect_equal(assault_loss_points(15, 100, "attacker", recce_probe = TRUE), 5)
})

test_that("15.18: against parenthesized defenders at three to one the first 20% are ignored", {
  hit <- parenthesized_defence(attacker_raw = 30, defender_raw = 10, attacker_loss = 25, defender_loss = 20)
  expect_true(hit$applies)
  expect_equal(hit$attacker_loss, 5)
  expect_true(hit$survivors_captured)
  miss <- parenthesized_defence(attacker_raw = 29, defender_raw = 10, attacker_loss = 25, defender_loss = 20)
  expect_false(miss$applies)
  expect_equal(miss$attacker_loss, 25)
})

test_that("15.0: a close assault takes losses and is logged with chart 15.79", {
  game <- close_assault(melee(), c("Riflemen", "Sappers"), "C2004", attacker_roll = 11, defender_roll = 11, morale_rolls = c(11, 11))
  log <- game_log(game)
  expect_true("15.79" %in% log$case)
  expect_match(log$text[log$case == "15.79"], "28 against 18 raw points")
  expect_lt(sum(game$strength$toe), 8 + 6 + 6 + 6)
  expect_true("15.83" %in% log$case)
})

test_that("15.23: a hex is assaulted once in a segment", {
  game <- close_assault(melee(), "Riflemen", "C2004", attacker_roll = 66, defender_roll = 66, morale_rolls = c(11, 11))
  expect_error(close_assault(game, "Sappers", "C2004"), class = "rule_violation")
})

test_that("15.21: only an adjacent hex with enemy units is assaulted", {
  expect_error(close_assault(melee(), "Riflemen", "C2005"), class = "rule_violation")
  expect_error(close_assault(melee(), "Riflemen", "C2104"), class = "rule_violation")
})

test_that("12.44: pinned units do not assault", {
  expect_error(close_assault(edit_unit(melee(), "Riflemen", pinned = TRUE), "Riflemen", "C2004"), class = "rule_violation")
})

test_that("12.16: units that are back do not assault", {
  game <- melee() |> add_custom_unit("Guns", "Commonwealth", "C2003", guns()) |> edit_unit("Guns", back = TRUE)
  expect_error(close_assault(game, "Guns", "C2004"), class = "rule_violation")
})

test_that("15.34: motorized units do not assault into salt marsh, infantry does", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Tanks", "Commonwealth", "C1904", tanks()) |>
    add_custom_unit("Riflemen", "Commonwealth", "C1904", foot(8)) |>
    add_custom_unit("Fanti", "Italian", "C1905", foot(6)) |>
    phase("assault", "commonwealth")
  expect_error(close_assault(game, "Tanks", "C1905"), class = "rule_violation")
  expect_no_error(close_assault(game, "Riflemen", "C1905", attacker_roll = 66, defender_roll = 66, morale_rolls = c(11, 11)))
})

test_that("15.16: a unit splits its points and the points used do not assault again", {
  game <- melee() |> add_custom_unit("Altri", "Italian", "C2104", foot(6))
  first <- close_assault(game, "Riflemen", "C2004", toe = 5, attacker_roll = 66, defender_roll = 66, morale_rolls = c(11, 11))
  second <- close_assault(first, "Riflemen", "C2104", attacker_roll = 66, defender_roll = 66, morale_rolls = c(11, 11))
  text <- game_log(second)$text[game_log(second)$case == "15.79"]
  expect_match(text[1], "10 against")
  expect_match(text[2], "6 against")
})

test_that("15.25: fewer than half the points make a probe, which costs 2 points to each side", {
  game <- close_assault(melee(), "Riflemen", "C2004", toe = 3, defender_toe = c(2, 0), attacker_roll = 66, defender_roll = 66, morale_rolls = c(11, 11))
  expect_match(game_log(game)$text[game_log(game)$case == "15.79"], "^probe of")
  paid <- end_combat(game)
  expect_equal(unit(paid, "Riflemen")$cp_spent, 2)
  expect_equal(unit(paid, "Fanti")$cp_spent, 2)
})

test_that("15.29: a defender that commits nothing retreats three hexes with 3 disorganization points", {
  game <- close_assault(melee(), "Riflemen", "C2004", defender_toe = c(0, 0), retreat_path = c("C2005", "C2006", "C2007"))
  expect_equal(unit(game, "Fanti")$hex, "C2007")
  expect_equal(unit(game, "Cannoni")$hex, "C2007")
  expect_lte(unit(game, "Fanti")$cohesion, -3)
  expect_true("15.29" %in% game_log(game)$case)
  expect_false("15.79" %in% game_log(game)$case)
})

test_that("15.82: retreated hexes count from the hex left and from the attacker", {
  game <- melee()
  id <- unit(game, "Fanti")$unit_id
  short <- \(hexes, path) sandfront:::force_retreat(game, id, "C2004", hexes, path, "C2003")$short
  beside <- setdiff(intersect(hex_neighbours("C2004"), hex_neighbours("C2003")), c("C2003", "C2004"))[1]
  expect_equal(short(1, "C2005"), 0)
  expect_equal(short(1, character()), 1)
  expect_equal(short(2, c("C2005", "C2006")), 0)
  expect_equal(short(2, "C2005"), 1)
  behind <- setdiff(hex_neighbours(beside), c("C2003", "C2004"))
  behind <- behind[hex_distance(rep("C2004", length(behind)), behind) == 2 & hex_distance(rep("C2003", length(behind)), behind) == 1][1]
  expect_equal(short(2, c(beside, behind)), 1)
})

test_that("15.29: an attacker that commits nothing makes no assault", {
  game <- close_assault(melee(), "Riflemen", "C2004", toe = 0)
  expect_equal(tail(game_log(game)$case, 1), "15.29")
  expect_equal(sum(game$strength$toe), 26)
  expect_no_error(close_assault(game, "Sappers", "C2004", attacker_roll = 66, defender_roll = 66, morale_rolls = c(11, 11)))
})

test_that("15.13: guns that are back add nothing and are not counted unless overrun", {
  game <- melee() |> edit_unit("Cannoni", back = TRUE)
  fought <- close_assault(game, c("Riflemen", "Sappers"), "C2004", attacker_roll = 66, defender_roll = 11, morale_rolls = c(11, 11))
  expect_match(game_log(fought)$text[game_log(fought)$case == "15.79"], "28 against 12 raw points")
  expect_equal(toe_of(fought, "Cannoni"), 6)
})

test_that("15.84: forward guns of the defender lose points by vulnerability", {
  fought <- close_assault(melee(), c("Riflemen", "Sappers"), "C2004", defender_toe = c(6, 0), attacker_roll = 66, defender_roll = 11,
                          morale_rolls = c(11, 11))
  expect_lt(toe_of(fought, "Cannoni"), 6)
})

test_that("15.84, F119: forward anti-tank guns take the losses under A and not under B", {
  game <- edit_unit(melee(), "Cannoni", category = "anti-tank")
  fight <- \(state) close_assault(state, c("Riflemen", "Sappers"), "C2004", defender_toe = c(6, 0), attacker_roll = 66, defender_roll = 11,
                                 morale_rolls = c(11, 11))
  expect_lt(toe_of(fight(game), "Cannoni"), 6)
  expect_equal(toe_of(fight(set_rulings(game, F119 = "B")), "Cannoni"), 6)
})

test_that("15.84, F120: forward guns of the phasing player that took no part pay under A and not under B", {
  game <- melee() |> add_custom_unit("Gunners", "Commonwealth", "C2003", guns())
  fight <- \(state) close_assault(state, c("Riflemen", "Sappers"), "C2004", attacker_roll = 11, defender_roll = 66, morale_rolls = c(11, 11))
  expect_lt(toe_of(fight(game), "Gunners"), 6)
  other <- fight(set_rulings(game, F120 = "B"))
  expect_equal(toe_of(other, "Gunners"), 6)
  expect_equal(toe_of(other, "Riflemen"), toe_of(fight(game), "Riflemen"))
})

test_that("15.84, F118: forward guns lose points on top of the raw points under A and as part of them under B", {
  game <- melee() |> add_custom_unit("Gunners", "Commonwealth", "C2003", guns())
  fight <- \(state) close_assault(state, c("Riflemen", "Sappers"), "C2004", attacker_roll = 11, defender_roll = 66, morale_rolls = c(11, 11))
  men <- \(state) toe_of(state, "Riflemen") + toe_of(state, "Sappers")
  on_top <- fight(game)
  part <- fight(set_rulings(game, F118 = "B"))
  expect_lt(toe_of(part, "Gunners"), 6)
  expect_gt(men(part), men(on_top))
})

test_that("15.88: a unit at cohesion -17 surrenders when assaulted", {
  game <- melee() |> edit_unit("Fanti", cohesion = -17) |> edit_unit("Cannoni", cohesion = -17)
  fought <- close_assault(game, "Riflemen", "C2004")
  expect_false(any(fought$units$active[fought$units$side == "axis"]))
  expect_true("15.88" %in% game_log(fought)$case)
  expect_equal(sum(fought$prisoners$points), 6)
})

test_that("15.81: an engaged result marks the units of both sides", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Riflemen", "Commonwealth", "C2003", foot(10)) |>
    add_custom_unit("Fanti", "Italian", "C2004", foot(10)) |>
    phase("assault", "commonwealth")
  column <- chart_column("15.79", 0)
  sums <- chart_results[chart_results$chart == "15.79" & chart_results$part == "attacker engaged" & chart_results$column == column, ]
  roll <- c(`8` = 44, `9` = 45, `10` = 55, `11` = 56, `12` = 66)[[as.character(sums$low[1])]]
  fought <- close_assault(game, "Riflemen", "C2004", attacker_roll = roll, defender_roll = 12, morale_rolls = c(11, 11))
  result <- assault_result(0, attacker_roll = roll, defender_roll = 12, capture_rolls = c(1, 1))
  expect_equal(all(fought$units$engaged), result$engaged)
  expect_equal("15.81" %in% game_log(fought)$case, result$engaged)
})

test_that("17.25: when both sides get a surrender result nobody surrenders and all are engaged", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Riflemen", "Commonwealth", "C2003", foot(10)) |>
    add_custom_unit("Fanti", "Italian", "C2004", foot(10)) |>
    edit_unit("Riflemen", cohesion = -12) |>
    edit_unit("Fanti", cohesion = -12) |>
    phase("assault", "commonwealth")
  fought <- close_assault(game, "Riflemen", "C2004", morale_rolls = c(66, 66))
  expect_true(all(fought$units$engaged))
  expect_true(all(fought$units$active))
  expect_equal(tail(game_log(fought)$case, 1), "17.25")
  one <- close_assault(game, "Riflemen", "C2004", morale_rolls = c(11, 66))
  expect_false(unit(one, "Fanti")$active)
})
