foot <- function(n = 6) strength_of("m", n, "Commonwealth")
at_step <- function(game, key, side = "commonwealth") {
  game$options$strict <- TRUE
  game$clock$player_a <- side
  game$clock$step <- which(sequence_of_play()$key == key)[1]
  game$clock$stage <- 1
  game
}
base_game <- function() game_new(example_map(), strict = FALSE)

test_that("20.21, 20.63, 20.72: Axis points are planned two game-turns ahead, Commonwealth points four", {
  expect_equal(replacement_lead("German"), 2)
  expect_equal(replacement_lead("Italian"), 2)
  expect_equal(replacement_lead("Commonwealth"), 4)
})

test_that("20.62: ten Italian infantry points take 300 tons of shipping (errata)", {
  expect_equal(replacement_tons("Italian", "Infantry", 10, turn = 10), 300)
  expect_equal(replacement_tons("Commonwealth", "Infantry", 10, turn = 10), 0)
})

test_that("20.66: the pool limits follow the chart", {
  line <- charts[["20.66"]]$italian[[1]]
  limits <- replacement_limits("Italian", turn = 6)
  expect_equal(limits$total[limits$item == line$item], line$periods[[1]]$number)
  expect_equal(limits$max[limits$item == line$item], line$periods[[1]]$max)
  later <- replacement_limits("Italian", turn = 10)
  expect_equal(later$max[later$item == line$item], line$periods[[2]]$max)
})

test_that("20.74: the points of a game-turn are spread evenly over its stages", {
  expect_equal(split_by_stage(20), c(7, 7, 6))
  expect_equal(split_by_stage(9), c(3, 3, 3))
  expect_equal(split_by_stage(1), c(1, 0, 0))
  expect_equal(sum(split_by_stage(101)), 101)
})

test_that("20.3: the points a strength point needs", {
  expect_equal(replacement_need("tank"), "1 tank")
  expect_equal(replacement_need("machinegun"), "2 infantry")
  expect_equal(replacement_need("machinegun", upgraded = TRUE), "1 infantry")
})

test_that("19.64, 19.65: which points rebuild which units", {
  expect_true(replacement_fits("infantry", "infantry"))
  expect_true(replacement_fits("infantry", "headquarters"))
  expect_true(replacement_fits("infantry", "engineer"))
  expect_false(replacement_fits("infantry", "tank"))
  expect_true(replacement_fits("tank", "tank"))
  expect_true(replacement_fits("tank", "recce"))
  expect_false(replacement_fits("tank", "infantry"))
  expect_true(replacement_fits("recce", "recce"))
  expect_false(replacement_fits("recce", "tank"))
  expect_true(replacement_fits("artillery", "artillery"))
  expect_false(replacement_fits("artillery", "anti-tank"))
  expect_true(replacement_fits("anti-tank", "anti-tank"))
  expect_false(replacement_fits("anti-tank", "infantry"))
  expect_false(replacement_fits("tank", "headquarters"))
})

test_that("19.68, 20.49: a unit absorbs trained points in its hex in the reorganization segment for 1 point per two", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2102", foot(4)) |>
    add_custom_unit("Drafts", "Commonwealth", "C2102", foot(4), category = "replacement", stacking = 0) |>
    edit_unit("Foot", max_toe = 8) |>
    edit_unit("Drafts", training = 3)
  full <- absorb_replacements(game, "Foot", "Drafts", 3)
  expect_equal(full$strength$toe, c(7, 1))
  expect_equal(full$units$cp_spent[1], 2)
  expect_equal(tail(full$log$case, 1), "19.68")
  expect_error(absorb_replacements(at_step(game, "movement"), "Foot", "Drafts", 3), class = "rule_violation")
  expect_no_error(absorb_replacements(at_step(game, "reorganization"), "Foot", "Drafts", 3))
})

test_that("19.61, 19.6: no unit is raised above its maximum strength", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2102", foot(4)) |>
    add_custom_unit("Drafts", "Commonwealth", "C2102", foot(4), category = "replacement", stacking = 0) |>
    edit_unit("Foot", max_toe = 6) |>
    edit_unit("Drafts", training = 3)
  err <- expect_error(absorb_replacements(game, "Foot", "Drafts", 3), class = "rule_violation")
  expect_equal(err$case, "19.61")
})

test_that("19.62: an eliminated unit is not rebuilt", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2102", foot(4)) |>
    add_custom_unit("Drafts", "Commonwealth", "C2102", foot(4), category = "replacement", stacking = 0) |>
    edit_unit("Foot", max_toe = 8, active = FALSE) |>
    edit_unit("Drafts", training = 3)
  err <- expect_error(absorb_replacements(game, "Foot", "Drafts", 1), class = "rule_violation")
  expect_equal(err$case, "19.62")
})

test_that("19.64: tank points do not rebuild infantry", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2102", foot(4)) |>
    add_custom_unit("Tanks", "Commonwealth", "C2102", strength_of("Matilda Mk.II", 4), category = "replacement", stacking = 0) |>
    edit_unit("Foot", max_toe = 8) |>
    edit_unit("Tanks", training = 6)
  err <- expect_error(absorb_replacements(game, "Foot", "Tanks", 1), class = "rule_violation")
  expect_equal(err$case, "19.64")
})

test_that("20.41, 20.43: the points are in the hex of the unit and trained", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2102", foot(4)) |>
    add_custom_unit("Drafts", "Commonwealth", "C2103", foot(4), category = "replacement", stacking = 0) |>
    edit_unit("Foot", max_toe = 8) |>
    edit_unit("Drafts", training = 3)
  err <- expect_error(absorb_replacements(game, "Foot", "Drafts", 1), class = "rule_violation")
  expect_equal(err$case, "20.41")
  green <- edit_unit(game, "Drafts", hex = "C2102", training = 2)
  err <- expect_error(absorb_replacements(green, "Foot", "Drafts", 1), class = "rule_violation")
  expect_equal(err$case, "20.43")
})

test_that("20.51, 20.53, 20.55: which recce units are upgraded, with what and from when", {
  expect_true(recce_upgrade_ok("German", "ff", tank = "Pz II", turn = 39))
  expect_false(recce_upgrade_ok("German", "ff", tank = "Pz II", turn = 38))
  expect_false(recce_upgrade_ok("German", "ee", tank = "Pz II", turn = 40))
  expect_false(recce_upgrade_ok("German", "ff", tank = "Pz III H", turn = 40))
  expect_false(recce_upgrade_ok("German", "ff", anti_armor = 1, tank = "Pz II", turn = 40))
  expect_true(recce_upgrade_ok("Commonwealth", "kk", tank = "Stuart M3", turn = 40))
  expect_false(recce_upgrade_ok("Commonwealth", "kk", tank = "Stuart M3", infantry_division = TRUE, turn = 40))
  expect_true(recce_upgrade_ok("Italian", "ww", tank = "L 6/40", turn = 40))
  expect_true(recce_upgrade_ok("Italian", "ww", tank = "M 11/39", turn = 40))
  expect_false(recce_upgrade_ok("Italian", "xx", tank = "L 6/40", turn = 40))
})

test_that("20.54: an upgraded point has an anti-armor rating of 1 and an assault rating of 3", {
  new <- upgrade_recce("German")
  expect_equal(new$anti_armor, 1)
  expect_equal(new$close_assault_attack, 3)
  expect_equal(unlist(upgrade_recce("Commonwealth")$points), "Stuart M3")
})

test_that("20.52: a recce unit is upgraded with one tank point, which fills a gap or adds nothing", {
  game <- game_new(example_map(), turn = 40, strict = FALSE) |>
    add_custom_unit("Aufkl", "German", "C2102", strength_of("ff", 6, "German"), category = "recce") |>
    add_custom_unit("Pz II points", "German", "C2102", strength_of("Pz II", 2), category = "replacement", stacking = 0) |>
    edit_unit("Aufkl", max_toe = 8) |>
    edit_unit("Pz II points", training = 6)
  done <- upgrade_recce_unit(game, "Aufkl", "Pz II points")
  expect_equal(done$strength$toe, c(7, 1))
  expect_equal(done$strength$anti_armor[1], 1)
  expect_equal(done$strength$close_assault_attack[1], 3)
  expect_equal(tail(done$log$case, 1), "20.52")
  full <- upgrade_recce_unit(edit_unit(game, "Aufkl", max_toe = 6), "Aufkl", "Pz II points")
  expect_equal(full$strength$toe, c(6, 1))
  early <- game
  early$clock$turn <- 20
  err <- expect_error(upgrade_recce_unit(early, "Aufkl", "Pz II points"), class = "rule_violation")
  expect_equal(err$case, "20.51")
  expect_error(upgrade_recce_unit(done, "Aufkl", "Pz II points"), class = "rule_violation")
})

test_that("20.77: Commonwealth infantry rated 1/2 is upgraded from July 1942 for one point per strength point", {
  july <- date_turn(1942, 7, 1)
  expect_equal(upgrade_infantry_cost(6, turn = july), 6)
  expect_true(is.na(upgrade_infantry_cost(6, turn = july - 1)))
  expect_true(is.na(upgrade_infantry_cost(6, turn = july, attack = 2)))
})

test_that("20.82, 20.85: withdrawals need 75% of the strength, or the strongest unit goes", {
  expect_true(withdrawal_ok(toe = 6, max_toe = 8))
  expect_false(withdrawal_ok(toe = 5, max_toe = 8))
  expect_false(withdrawal_ok(toe = 8, max_toe = 8, in_base = FALSE))
  expect_equal(withdrawal_choice(c(0.5, 0.8, 0.9)), c(2, 3))
  expect_equal(withdrawal_choice(c(0.5, 0.7, 0.6)), 2)
})

test_that("20.15: one battalion or two companies with ten truck points may land at Benghazi", {
  expect_true(benghazi_diversion_ok(battalions = 1, truck_points = 10))
  expect_true(benghazi_diversion_ok(battalions = 0, companies = 2))
  expect_false(benghazi_diversion_ok(battalions = 2))
  expect_false(benghazi_diversion_ok(battalions = 1, companies = 1))
  expect_false(benghazi_diversion_ok(battalions = 1, truck_points = 11))
  expect_false(benghazi_diversion_ok(battalions = 1, commonwealth_west = TRUE))
  expect_false(benghazi_diversion_ok(battalions = 1, port_level = 2))
  expect_false(benghazi_diversion_ok(battalions = 1, stacking_ok = FALSE))
})

test_that("20.73, 20.78: Commonwealth infantry and trucks come by the dice", {
  got <- infantry_and_trucks(35, truck_rolls = c(3, 4, 5), infantry_roll = 5)
  table <- charts[["20.78"]]$A_trucks$turns_31_107
  expect_equal(got$light, as.numeric(table[[3]][[1]]))
  expect_equal(got$medium, as.numeric(table[[4]][[2]]))
  expect_equal(got$arrives_turn, 39)
})

test_that("20.14, 20.15, 20.76: where reinforcements and replacement points arrive", {
  expect_equal(arrival_place("Commonwealth"), "Cairo")
  expect_equal(arrival_place("Commonwealth", "Layforce"), "Alexandria")
  expect_equal(arrival_place("Commonwealth", "Tiger convoy"), "Alexandria")
  expect_equal(arrival_place("Commonwealth", "production"), c("Cairo", "Alexandria"))
  expect_equal(arrival_place("German"), "Tripoli")
  expect_equal(arrival_place("Italian", "production"), "Tripoli")
})

test_that("20.55: the first upgrade is in stage 1 of game-turn 39, in the rule as in play", {
  first <- rules$params[[which(rules$id == "20.55")]]$earliest
  expect_equal(first, list(stage = 1L, turn = 39L))
  expect_equal(as.numeric(ruling("F26")), first$turn)
  expect_equal(unlist(turn_date(first$turn)[c("year", "month")]), c(year = 1941, month = 7))
})
