plane <- function(tacair, pilot, maneuver, fighter = TRUE, armed = TRUE, bonus = 0, dive = FALSE, n = 1) {
  tibble::tibble(tacair = tacair, pilot = pilot, maneuver = maneuver, fighter = fighter, armed = armed, bonus = bonus, dive = dive)[rep(1, n), ]
}

test_that("45.0: sixteen maneuver points turn -3 and +3 into +1 and -1", {
  expect_equal(air_differential(3, 6, maneuver = 36, enemy_maneuver = 20), 1)
  expect_equal(air_differential(6, 3, maneuver = 20, enemy_maneuver = 36), -1)
  expect_equal(charts[["45.4"]]$adjustment[[chart_column("45.4", 16)]], 4)
  expect_equal(air_differential(5, 5, 30, 30), 0)
})

test_that("45.5: cells of the kill table", {
  expect_false(air_kill(-13, roll = 11))
  expect_true(air_kill(-5, roll = 11))
  expect_false(air_kill(-5, roll = 12))
  expect_true(air_kill(0, roll = 14))
  expect_false(air_kill(0, roll = 15))
  expect_true(air_kill(12, roll = 56))
  expect_equal(charts[["45.5"]]$kill[[10]], 26)
})

test_that("45.36: example a, a C.R. 42 against a Hurricane I", {
  cr42 <- plane_spec("C.R. 42 Falco", 1)
  hurricane <- plane_spec("Hurricane Mk. I", 1)
  expect_equal(pilot_tacair(cr42$tacair, 3), 6)
  expect_equal(pilot_tacair(hurricane$tacair, 2), 6)
  expect_equal(hurricane$maneuver - cr42$maneuver, 4)
  expect_equal(air_differential(6, 6, hurricane$maneuver, cr42$maneuver), 2)
  expect_equal(air_differential(6, 6, cr42$maneuver, hurricane$maneuver), -2)
  expect_true(air_kill(-2, roll = 12))
  expect_false(air_kill(-2, roll = 13))
  fought <- dogfight(list(tacair = 3, pilot = 3, maneuver = 28, fighter = TRUE, armed = TRUE),
                     list(tacair = 4, pilot = 2, maneuver = 32, fighter = TRUE, armed = TRUE), rolls = c(25, 66))
  expect_equal(fought$side, c("attacker", "defender"))
  expect_equal(fought$differential, c(-2, 2))
  expect_equal(fought$shot_down, c(FALSE, FALSE))
  ended <- dogfight(list(tacair = 3, pilot = 3, maneuver = 28, fighter = TRUE, armed = TRUE),
                    list(tacair = 4, pilot = 2, maneuver = 32, fighter = TRUE, armed = TRUE), rolls = c(12, 11))
  expect_equal(ended$shot_down, c(FALSE, TRUE))
})

test_that("45.36: example a, the Hurricane's answer needs 11 to 22", {
  skip("45.36 n9 loses to chart 45.5: at +2 the table kills on 11 to 16, 22 belongs to +3")
  expect_true(air_kill(2, roll = 22))
})

test_that("45.36: example a, the Hurricane's answer by chart 45.5", {
  fought <- dogfight(list(tacair = 3, pilot = 3, maneuver = 28, fighter = TRUE, armed = TRUE),
                     list(tacair = 4, pilot = 2, maneuver = 32, fighter = TRUE, armed = TRUE), rolls = c(25, 16))
  expect_equal(fought$shot_down, c(TRUE, FALSE))
  missed <- dogfight(list(tacair = 3, pilot = 3, maneuver = 28, fighter = TRUE, armed = TRUE),
                     list(tacair = 4, pilot = 2, maneuver = 32, fighter = TRUE, armed = TRUE), rolls = c(25, 21))
  expect_equal(missed$shot_down, c(FALSE, FALSE))
})

test_that("45.36: example b, three Hurricane IIB against a Ju. 88D in a formation of twelve", {
  hurricane <- plane_spec("Hurricane Mk. IIB", 2)
  junkers <- plane_spec("Ju. 88D", 1)
  expect_equal(formation_bonus(12), 1)
  expect_equal(pilot_tacair(hurricane$tacair, 2), 8)
  expect_equal(junkers$tacair + formation_bonus(12), 6)
  expect_equal(hurricane$maneuver - junkers$maneuver, 11)
  expect_equal(air_differential(8, 6, hurricane$maneuver, junkers$maneuver), 5)
  expect_equal(air_differential(6, 8, junkers$maneuver, hurricane$maneuver), -5)
  expect_true(air_kill(-5, roll = 11))
  expect_false(air_kill(-5, roll = 12))
  expect_true(air_kill(5, roll = 26))
  expect_false(air_kill(5, roll = 31))
  attackers <- plane(hurricane$tacair, 2, hurricane$maneuver, n = 3)
  bomber <- plane(junkers$tacair, 0, junkers$maneuver, fighter = FALSE, bonus = 1)
  all_miss <- air_battle(attackers, bomber, c(1, 1, 1), screened = TRUE, rolls = c(12, 31, 12, 31, 12, 31))
  expect_equal(all_miss$shot_down, rep(FALSE, 4))
  first_hit <- air_battle(attackers, bomber, c(1, 1, 1), screened = TRUE, rolls = c(11, 11, 12, 26, 11, 11))
  expect_equal(first_hit$shot_down, c(TRUE, FALSE, FALSE, TRUE))
  last <- air_battle(attackers, bomber, c(1, 1, 1), screened = TRUE, rolls = c(11, 66, 11, 66, 12, 26))
  expect_equal(last$shot_down, c(TRUE, TRUE, FALSE, TRUE))
})

test_that("45.36: formation bonus of bombers", {
  expect_equal(formation_bonus(5), 0)
  expect_equal(formation_bonus(17), 1)
  expect_equal(formation_bonus(18), 2)
  expect_equal(formation_bonus(18, dive_bombers = TRUE), 0)
  expect_equal(formation_bonus(18, night = TRUE), 0)
})

test_that("45.16: the side with more fighters attacks, the initiative breaks a tie", {
  expect_equal(air_attacker(9, 13), "B")
  expect_equal(air_attacker(13, 9), "A")
  expect_equal(air_attacker(9, 9, initiative = "B"), "B")
})

test_that("45.23: every defending fighter is attacked before any is attacked twice", {
  expect_equal(match_up(13, 9), c(1:9, 1:4))
  expect_error(match_up(2, 3), class = "rule_violation")
  expect_equal(match_up(2, 3, free = TRUE), 1:2)
  expect_error(air_battle(plane(4, 0, 30, n = 2), plane(4, 0, 30, n = 2), c(1, 1), rolls = rep(66, 6)), class = "rule_violation")
})

test_that("45.33: fourteen Hurricanes may all go for one Heinkel or spread over twelve", {
  expect_equal(screened_attackers(19, 5), 14)
  spread <- match_up(14, 12, free = TRUE)
  expect_equal(sort(unique(spread)), 1:12)
  heinkels <- plane(6, 0, 22, fighter = FALSE, bonus = 1, n = 12)
  one <- air_battle(plane(8, 0, 36, n = 14), heinkels, rep(1, 14), screened = TRUE, rolls = rep(66, 28))
  expect_equal(sum(one$shot_down), 0)
})

test_that("45.24: a lone fighter fires first at one attacker, then each attacker fires", {
  lone <- plane(4, 0, 30)
  pack <- plane(4, 0, 30, n = 3)
  out <- air_battle(pack, lone, c(1, 1, 1), rolls = c(11, 66, 66, 11))
  expect_equal(out$shot_down, c(TRUE, FALSE, FALSE, TRUE))
  out <- air_battle(pack, lone, c(1, 1, 1), rolls = c(66, 11, 11, 11))
  expect_equal(out$shot_down, c(FALSE, FALSE, FALSE, TRUE))
})

test_that("45.34: a dive-bomber fires at one attacker only", {
  stuka <- plane(3, 0, 25, fighter = FALSE, dive = TRUE)
  out <- air_battle(plane(4, 0, 30, n = 2), stuka, c(1, 1), screened = TRUE, rolls = c(66, 66, 11, 66))
  expect_equal(out$shot_down, c(FALSE, FALSE, FALSE))
  bomber <- plane(3, 0, 25, fighter = FALSE)
  out <- air_battle(plane(4, 0, 30, n = 2), bomber, c(1, 1), screened = TRUE, rolls = c(66, 66, 11, 66))
  expect_equal(out$shot_down, c(FALSE, TRUE, FALSE))
})

test_that("45.17: a plane without ammunition does not fire", {
  out <- air_battle(plane(4, 0, 30, armed = FALSE), plane(4, 0, 30), 1, rolls = c(11, 11))
  expect_equal(out$shot_down, c(TRUE, FALSE))
})

test_that("45.0: a non-fighter fires first, then the lower differential, then the better pilot", {
  bomber_first <- dogfight(list(tacair = 8, pilot = 0, maneuver = 36, fighter = TRUE, armed = TRUE),
                           list(tacair = 5, pilot = 0, maneuver = 25, fighter = FALSE, armed = TRUE), rolls = c(66, 11))
  expect_equal(bomber_first$side[1], "defender")
  tie <- dogfight(list(tacair = 4, pilot = 1, maneuver = 30, fighter = TRUE, armed = TRUE),
                  list(tacair = 3, pilot = 2, maneuver = 30, fighter = TRUE, armed = TRUE), rolls = c(66, 66))
  expect_equal(tie$side[1], "defender")
  even <- dogfight(list(tacair = 4, pilot = 1, maneuver = 30, fighter = TRUE, armed = TRUE),
                   list(tacair = 4, pilot = 1, maneuver = 30, fighter = TRUE, armed = TRUE), rolls = c(66, 66))
  expect_equal(even$side[1], "attacker")
})

test_that("45.6: recovery of planes and pilots", {
  expect_equal(recover_plane("strafed", roll = 2), tibble::tibble(plane = TRUE, pilot = TRUE))
  expect_false(recover_plane("strafed", roll = 3)$plane)
  expect_equal(recover_plane("combat", roll = 1), tibble::tibble(plane = TRUE, pilot = TRUE))
  expect_equal(recover_plane("combat", roll = 2), tibble::tibble(plane = FALSE, pilot = TRUE))
  expect_equal(recover_plane("combat", roll = 3), tibble::tibble(plane = FALSE, pilot = FALSE))
  expect_equal(charts[["45.6"]]$rows[[2]][[3]], "plane lost, pilot survives")
})

test_that("37.23 and 37.33: crash landings and emergency flights", {
  expect_equal(crash_landing(c(3, 6)), tibble::tibble(plane = TRUE, pilot = TRUE))
  expect_equal(crash_landing(c(4, 2)), tibble::tibble(plane = FALSE, pilot = TRUE))
  expect_equal(crash_landing(c(4, 3)), tibble::tibble(plane = FALSE, pilot = FALSE))
  expect_equal(emergency_flight(TRUE, c(3, 4)), c(TRUE, FALSE))
  expect_equal(emergency_flight(FALSE, c(2, 3)), c(TRUE, FALSE))
})
