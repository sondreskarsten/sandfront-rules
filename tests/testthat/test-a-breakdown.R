base_game <- function() game_new(example_map(), strict = FALSE)

test_that("21.38: cells of the breakdown table", {
  cells <- charts[["21.38"]]$results_percent[["21-30"]]
  expect_equal(cells[["10"]], "31-55")
  expect_equal(breakdown_check(25, toe = 10, roll = 26)$percent, 0)
  expect_equal(breakdown_check(25, toe = 10, roll = 31)$percent, 10)
  expect_equal(breakdown_check(25, toe = 10, roll = 55)$percent, 10)
  expect_equal(breakdown_check(25, toe = 10, roll = 56)$percent, 25)
  expect_equal(breakdown_check(25, toe = 10, roll = 66)$percent, 50)
})

test_that("21.34: 30 truck points with 35 breakdown points in hot weather lose 3 on a roll of 33", {
  shift <- breakdown_shift(-2, "hot")
  expect_equal(shift, -1)
  expect_equal(chart_column("21.38", 35, shift), chart_column("21.38", 25))
  result <- breakdown_check(35, shift, toe = 30, roll = 33)
  expect_equal(result$percent, 10)
  expect_equal(result$lost, 3)
})

test_that("21.34: 20 points of Crusader I with 35 breakdown points in hot weather lose 7 on a roll of 61", {
  bar <- strength_of("Crusader Mk.I", 20)$bar
  expect_equal(bar, 1)
  shift <- breakdown_shift(bar, "hot")
  expect_equal(chart_column("21.38", 35, shift), chart_column("21.38", 55))
  result <- breakdown_check(35, shift, toe = 20, roll = 61)
  expect_equal(result$percent, 33)
  expect_equal(result$lost, 7)
})

test_that("21.12: the M 13/40 has a rating of 1R (errata) and German tanks have 0 from game-turn 31", {
  expect_equal(strength_of("M 13/40", 1)$bar, 1)
  expect_equal(strength_of("Pz III H", 1, turn = 40)$bar, 0)
})

test_that("21.14: trucks shift two columns to the left, armored cars and recce vehicles one", {
  expect_equal(vehicle_bar("truck"), -2)
  expect_equal(vehicle_bar("armored car"), -1)
  expect_equal(vehicle_bar("recce"), -1)
  expect_equal(strength_of("ff", 1, "German")$bar, -1)
})

test_that("21.0, 21.11: what breaks down", {
  expect_true(all(breaks_down(c("truck", "tank", "armored car", "self-propelled gun"))))
  expect_false(any(breaks_down(c("motorcycle", "gun", "headquarters"))))
})

test_that("21.26: 15 and then 17 points with a rating of 1R stay in one column, 27 points reach the next", {
  expect_true(needs_breakdown_check(15, 0))
  expect_false(needs_breakdown_check(17, 15))
  expect_true(needs_breakdown_check(27, 15))
})

test_that("21.27, 21.33: no check up to three points, below the 4-10 column or above the 71+ column", {
  expect_false(needs_breakdown_check(3, 0))
  expect_equal(breakdown_check(3, toe = 10, roll = 66)$lost, 0)
  expect_equal(breakdown_check(8, shift = -1, toe = 10, roll = 66)$lost, 0)
  expect_equal(breakdown_check(8, shift = -2, toe = 10, roll = 66)$lost, 0)
  expect_equal(breakdown_check(90, shift = 2, toe = 10, roll = 44)$percent, breakdown_check(71, toe = 10, roll = 44)$percent)
})

test_that("21.31: fractions of breakdown points round up", {
  expect_equal(breakdown_check(20.5, toe = 10, roll = 44)$percent, breakdown_check(21, toe = 10, roll = 44)$percent)
})

test_that("21.35: fractions round up and a single point ignores 10%", {
  expect_equal(breakdown_check(25, toe = 1, roll = 33)$lost, 0)
  expect_equal(breakdown_check(25, toe = 2, roll = 33)$lost, 1)
  expect_equal(breakdown_check(25, toe = 1, roll = 56)$lost, 1)
})

test_that("21.32, 21.37: the shifts of the rating and of the weather add up", {
  expect_equal(breakdown_shift(-2, "normal"), -2)
  expect_equal(breakdown_shift(0, "hot"), 1)
  expect_equal(breakdown_shift(0, "sandstorm", sandstorm_cp_share = 0.5, sandstorm_bp_share = 0.5), 1)
  expect_equal(breakdown_shift(0, "sandstorm", sandstorm_cp_share = 0.4, sandstorm_bp_share = 0.4), 0)
  expect_equal(breakdown_shift(0, "sandstorm", sandstorm_cp_share = 0.6, sandstorm_bp_share = 0.2), 1)
})

test_that("21.2, 21.3: a unit that stopped rolls for its tanks and trucks", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2101", strength_of("Crusader Mk.I", 20), trucks = c(0, 30, 0)) |>
    edit_unit("Tanks", bp = 35)
  game$weather$kind <- "hot"
  done <- check_breakdowns(game, "Tanks", rolls = c(61, 33))
  expect_equal(done$strength$toe, 13)
  expect_equal(done$units$medium, 27)
  expect_equal(sort(done$vehicles$toe), c(3, 7))
  expect_equal(unique(done$vehicles$status), "broken down")
  expect_equal(done$units$bp_checked, 35)
  expect_true("21.3" %in% done$log$case)
  again <- check_breakdowns(done, "Tanks", rolls = c(66, 66))
  expect_equal(again$strength$toe, 13)
})

test_that("21.23, 21.29: attached units are checked too, each in its own column", {
  game <- base_game() |>
    add_custom_unit("HQ", "Commonwealth", "C2101", category = "headquarters", stacking = 2) |>
    add_custom_unit("First", "Commonwealth", "C2101", strength_of("Stuart M3", 10)) |>
    add_custom_unit("Second", "Commonwealth", "C2101", strength_of("Stuart M3", 10))
  ids <- game$units$unit_id
  game <- game |>
    edit_unit(ids[2:3], attached_to = ids[1]) |>
    edit_unit("First", bp = 38) |>
    edit_unit("Second", bp = 23)
  done <- check_breakdowns(game, "HQ", rolls = c(55, 55))
  first <- breakdown_check(38, 0, 10, 55)$lost
  second <- breakdown_check(23, 0, 10, 55)$lost
  expect_gt(first, second)
  expect_equal(done$strength$toe, c(10 - first, 10 - second))
})

test_that("21.11: the points of a headquarters never break down (addenda)", {
  game <- base_game() |>
    add_custom_unit("HQ", "Commonwealth", "C2101", strength_of("Crusader Mk.I", 2), category = "headquarters") |>
    edit_unit("HQ", bp = 60)
  expect_equal(check_breakdowns(game, "HQ", rolls = 66)$strength$toe, 2)
})

test_that("21.22, 21.25: breakdown points come from all movement and build up over the stage", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2301", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Brigade", "German", "C2303", strength_of("Pz III H", 9), stacking = 2) |>
    move_unit("Tanks", "C2302")
  expect_equal(game$units$bp[1], 4)
  back <- react(game, "Tanks", "C2301", approached_by = "Brigade")
  expect_equal(back$units$bp[1], 8)
})

test_that("21.37: a sandstorm over half of the movement shifts a column", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2301", strength_of("Stuart M3", 10))
  game$weather <- list(kind = "sandstorm", sections = "C")
  moved <- move_unit(game, "Tanks", c("C2302", "C2303", "C2304", "C2305", "C2306"))
  expect_equal(moved$units$bp, 20)
  expect_equal(moved$marks$value[moved$marks$mark == "storm bp"], 20)
  stormy <- check_breakdowns(moved, "Tanks", rolls = 44)
  calm <- moved
  calm$marks <- calm$marks[0, ]
  calm$weather <- list(kind = "normal", sections = LETTERS[1:5])
  quiet <- check_breakdowns(calm, "Tanks", rolls = 44)
  expect_equal(10 - stormy$strength$toe, breakdown_check(20, 1, 10, 44)$lost)
  expect_equal(10 - quiet$strength$toe, breakdown_check(20, 0, 10, 44)$lost)
})

test_that("21.15: nothing breaks down in the boxes off the map", {
  game <- base_game() |>
    add_custom_unit("Pz", "German", "Tripoli", strength_of("Pz III H", 5)) |>
    edit_unit("Pz", bp = 70)
  expect_equal(check_breakdowns(game, "Pz", rolls = 66)$strength$toe, 5)
})

test_that("21.41: near the enemy half of the breakdowns stay where the unit started", {
  expect_equal(vehicle_side(5, enemy_near = TRUE), 3)
  expect_equal(vehicle_side(5, enemy_near = FALSE), 0)
})

test_that("21.62, 21.64, 21.66: when vehicles may be towed", {
  expect_true(towing_ok())
  expect_false(towing_ok(phase = "movement"))
  expect_false(towing_ok(under_repair = TRUE))
  expect_false(towing_ok(failed_field_repair = TRUE))
  expect_false(towing_ok(enemy_zoc = TRUE))
  expect_true(towing_ok(enemy_zoc = TRUE, friendly_present = TRUE))
  expect_true(towing_ok(phase = "movement", enemy_zoc = TRUE, at_capture = TRUE))
})

test_that("21.63, 21.65, 21.67: towing covers 10 points, takes no supplies and heads for a repair facility", {
  expect_equal(towing_allowance(), 10)
  expect_equal(towing_supplies()$fuel, 0)
  expect_false(towing_supplies()$breakdown_check)
  expect_true(tow_heads_home(before = 6, after = 4))
  expect_false(tow_heads_home(before = 6, after = 7))
})

test_that("21.45: the points for cargo and men on broken down trucks", {
  expect_equal(action_cost("move cargo from broken trucks"), 2)
  expect_equal(action_cost("leave broken trucks"), 1)
})
