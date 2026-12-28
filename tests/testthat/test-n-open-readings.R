test_that("a point without a default names the reading the package plays, and a function reads it", {
  played <- rule_points[!is.na(rule_points$played_as), ]
  expect_true(all(is.na(played$default)))
  expect_true(all(played$effect == "code"))
  expect_setequal(played$flag, c("F147", "F148", "F150", "F154", "F155"))
  expect_true(all(is.na(rulings(game_new())$choice[rulings()$flag %in% played$flag])))
})

test_that("F155 (20.43, 17.35): gun replacement points train alone under A and need a battalion under B", {
  guns <- game_new(example_map(), strict = FALSE) |> sandfront:::add_replacements("Commonwealth", "25-pounder Gun", 5, "E1430")
  expect_equal(train_replacements(guns)$units$training, 1)
  strict <- train_replacements(set_rulings(guns, F155 = "B"))
  expect_equal(strict$units$training, 0)
  expect_true("17.35" %in% strict$log$case)
  taught <- set_rulings(guns, F155 = "B") |>
    add_custom_unit("Teachers", "Commonwealth", "E1430", strength_of("m", 6, "Commonwealth"), stacking = 1) |>
    train_replacements()
  expect_equal(taught$units$training[1], 1)
})

test_that("F147 (30.42, 30.45): a raid planned and not made is lost under A and may be planned again under B", {
  game <- game_new(example_map(), strict = FALSE, turn = 45, stage = 1) |> add_ship("Queen Elizabeth", "BB", 6, 12) |> plan_chariot_raid()
  game$clock$turn <- 50
  expect_error(plan_chariot_raid(game), class = "rule_violation")
  again <- plan_chariot_raid(set_rulings(game, F147 = "B"))
  expect_equal(tail(game_log(again)$case, 1), "30.42")
  expect_error(plan_chariot_raid(again), class = "rule_violation")
  game$clock$turn <- 46
  expect_error(plan_chariot_raid(set_rulings(game, F147 = "B")), class = "rule_violation")
})

test_that("F154 (50.0): a unit carries one fire of its costliest kind under A and one of each kind under B", {
  base <- scenario_game("Graziani's Offensive", logistics = TRUE)
  other <- scenario_game("Graziani's Offensive", logistics = TRUE, rulings = list(F154 = "B"))
  ids <- base$units$unit_id[base$units$active & !is.na(base$units$hex)]
  one <- sandfront:::ammunition_loads(base, ids)
  each <- local({
    local_rulings(other)
    sandfront:::ammunition_loads(other, ids)
  })
  expect_true(all(each >= one))
  expect_gt(sum(each), sum(one))
})

test_that("the same seed takes more ammunition as own load under F154 B", {
  taken <- \(run) grep("ammunition as their own load", run$game$log$text, value = TRUE)
  base <- simulate_game(stages = 1, seed = 4, logistics = TRUE, air = FALSE)
  other <- simulate_game(stages = 1, seed = 4, logistics = TRUE, air = FALSE, rulings = list(F154 = "B"))
  expect_gt(length(taken(base)), 0)
  expect_false(identical(taken(base), taken(other)))
  expect_false(identical(base$settings$rules_hash, other$settings$rules_hash))
})

test_that("F152 (chart 54.2): a track is no road for the extra breakdown point of light trucks; under A it is", {
  expect_equal(step_cost("clear", route = "track", mover = "light truck")$breakdown, 3)
  expect_equal(step_cost("clear", route = "road", mover = "light truck")$breakdown, local({
    local_rulings(list(F152 = "A"))
    step_cost("clear", route = "road", mover = "light truck")$breakdown
  }))
  local_rulings(list(F152 = "A"))
  expect_equal(step_cost("clear", route = "track", mover = "light truck")$breakdown, 2)
})

test_that("the same seed gives light trucks fewer breakdown points under F152 A", {
  extra <- \(run) sum(run$game$marks$value[run$game$marks$mark == "light bp"])
  base <- simulate_game(stages = 1, seed = 4, logistics = TRUE, air = FALSE)
  other <- simulate_game(stages = 1, seed = 4, logistics = TRUE, air = FALSE, rulings = list(F152 = "A"))
  expect_gt(extra(base), extra(other))
})

test_that("F117 (30.41): July 1941 binds the attempt under A and the planning under B", {
  july <- date_turn(1941, 7, 1)
  early <- game_new(example_map(), strict = FALSE, turn = july - 1, stage = 3)
  expect_equal(tail(game_log(plan_chariot_raid(early))$case, 1), "30.42")
  expect_error(plan_chariot_raid(set_rulings(early, F117 = "B")), class = "rule_violation")
  later <- game_new(example_map(), strict = FALSE, turn = july, stage = 1)
  expect_equal(tail(game_log(plan_chariot_raid(set_rulings(later, F117 = "B")))$case, 1), "30.42")
})

test_that("F127: under reading B anti-tank guns move only on truck points, and the unit caches follow the rulings", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Bare guns", "German", "C2002", strength_of("5cm Pak 38", 4, "German"), category = "anti-tank") |>
    add_custom_unit("Towed guns", "German", "C2003", strength_of("5cm Pak 38", 4, "German"), category = "anti-tank", trucks = c(0, 4, 0))
  expect_identical(game$strength$class, c("anti-tank", "anti-tank"))
  own <- unit_cpa(game, "Bare guns")
  expect_gt(own, 0)
  expect_identical(unit_cpa(game, "Towed guns"), own)
  towed <- set_rulings(game, F127 = "B")
  expect_identical(unit_cpa(towed, "Bare guns"), 0)
  expect_gt(unit_cpa(towed, "Towed guns"), 0)
  expect_identical(unit_cpa(game, "Bare guns"), own)
})

test_that("F207: under reading B the Axis begins The Last Chance with the railway west of its foremost unit", {
  held <- function(...) {
    game <- scenario_game("The Last Chance", map = printed_map(), logistics = TRUE, ...)
    sandfront:::local_rulings(game)
    length(sandfront:::axis_rails(sandfront:::start_rails(game)))
  }
  expect_lt(held(), 5)
  expect_gt(held(rulings = list(F207 = "B")), 100)
})

test_that("F150: under reading B the owner gives up planes without a rated pilot before the pilot's plane", {
  game <- game_new(example_map(), air = TRUE, strict = FALSE) |>
    add_custom_unit("Flak", "German", "C2005", strength_of("Heavy (88mm Flak)", 6, "German")) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    assign_pilot("33 Sqn", 4) |>
    fly_mission("33 Sqn", "C2005", "strafe")
  down <- function(game) {
    withr::local_seed(1)
    sum(map_lgl(1:40, \(i) fire_flak(game, "C2005", "axis", rolls = rep(66, 4))$pilots$down))
  }
  expect_gt(down(game), 0)
  expect_identical(down(set_rulings(game, F150 = "B")), 0L)
})

test_that("F75: under reading B the two Axis labels of 63.82 are read as swapped", {
  placed <- function(pool, ...) {
    game <- scenario_game("The Long Retreat", map = printed_map(), ...)
    tryCatch(nrow(place_setup_supply_unit(game, "axis", pool, "D2833")$supplies) > nrow(game$supplies), rule_violation = \(e) FALSE)
  }
  expect_identical(c(placed("other dumps"), placed("map D dumps")), c(TRUE, FALSE))
  expect_identical(c(placed("other dumps", rulings = list(F75 = "B")), placed("map D dumps", rulings = list(F75 = "B"))), c(FALSE, TRUE))
})

test_that("F122: under reading B the loss to hunger is rounded once for the units of a hex", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE)
  for (name in c("One", "Two", "Three")) game <- add_custom_unit(game, name, "German", "C1903", strength_of("m", 12, "German"))
  game$units$no_stores <- c(1, 1, 1)
  left <- function(game) {
    sandfront:::local_rulings(game)
    sandfront:::spend_stores(game)$strength$toe
  }
  expect_identical(sum(left(game)), 36)
  expect_identical(sum(left(set_rulings(game, F122 = "B"))), 35)
})
