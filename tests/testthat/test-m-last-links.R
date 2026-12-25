case_of <- function(expr) tryCatch({ expr; NA_character_ }, rule_violation = function(refused) refused$case)
guns_of <- function(game, name) {
  rows <- game$strength[game$strength$unit_id == game$units$unit_id[match(name, game$units$name)] & game$strength$toe > 0, ]
  rlang::set_names(rows$toe, rows$model)
}
chance <- scenario_game("The Last Chance", printed_map())

test_that("63.48: Axis units change guns before play without replacement points", {
  expect_equal(guns_of(upgrade_at_start(chance, "605th SP Panzerjaeger Bn"), "605th SP Panzerjaeger Bn"), c("Marder III (SP)" = 6))
  expect_equal(guns_of(upgrade_at_start(chance, "33rd Panzerjaeger Bn"), "33rd Panzerjaeger Bn"), c("5cm Pak 38" = 5, "7.62cm Pak(R)" = 3))
  expect_equal(guns_of(upgrade_at_start(chance, "190th Panzerjaeger Bn"), "190th Panzerjaeger Bn"), c("7.62cm Pak(R)" = 4))
  expect_equal(guns_of(upgrade_at_start(chance, "V Articelere Bn"), "V Articelere Bn"), c("75/18 SP Gun (Semovente)" = 4))
  expect_setequal(guns_of(upgrade_at_start(chance, "III/220 Artillery Bn"), "III/220 Artillery Bn"), c(3, 3))
  two <- upgrade_at_start(upgrade_at_start(chance, "30th Artillery Regt"), "10th Artillery Regt")
  expect_equal(guns_of(two, "10th Artillery Regt")[["Heavy (90/53)"]], 2)
  expect_equal(case_of(upgrade_at_start(two, "26th Artillery Regt")), "63.48")
  brescia <- upgrade_at_start(two, "57th Artillery Regt")
  expect_equal(guns_of(brescia, "57th Artillery Regt")[["75/27 Gun"]], 6)
  expect_equal(guns_of(brescia, "57th Artillery Regt")[["Heavy (75/46 Mod. 34)"]], 2)
  expect_equal(case_of(upgrade_at_start(two, "10th Artillery Regt")), "63.48")
})

test_that("63.31: Commonwealth units change guns before play, 40% of the anti-tank units at most", {
  units <- chance$units
  regiments <- units$name[units$side == "commonwealth" & units$category == "anti-tank"]
  light <- regiments[vapply(regiments, \(name) "2-pounder" %in% names(guns_of(chance, name)), logical(1))]
  game <- chance
  for (name in head(light, upgrade_share(length(regiments)))) game <- upgrade_at_start(game, name)
  expect_true("6-pounder" %in% names(guns_of(game, light[1])))
  expect_equal(case_of(upgrade_at_start(game, light[upgrade_share(length(regiments)) + 1])), "63.31")
  foot <- units$name[units$side == "commonwealth" & units$category == "infantry" & units$stacking >= 1 & units$id_code %in% "m"][1]
  expect_equal(guns_of(upgrade_at_start(chance, foot), foot)[["6-pounder"]], 1)
  expect_equal(case_of(upgrade_at_start(advance_to(chance, "movement"), foot)), "63.31")
})

test_that("63.47: Axis replacement points stay in Tripoli until a share is released", {
  expect_equal(scenario_replacement_points("The Long Retreat", "axis", 1100, "Infantry"), 55)
  game <- scenario_game("The Long Retreat", printed_map()) |>
    add_custom_unit("Drafts", "German", "Tripoli", strength_of("s", 9, "Italian"), category = "replacement", stacking = 0)
  held <- game
  held$clock[c("turn", "stage")] <- list(108, 1)
  held$clock$step <- match("arrival", sequence_of_play()$key)
  expect_equal(case_of(sandfront:::require_tripoli_release(held, held$units$unit_id[held$units$name == "Drafts"])), "63.47")
  free <- sandfront:::release_from_tripoli(held)
  out <- free$units$unit_id[free$units$category == "replacement" & free$units$hex == "Tripoli"]
  left <- out[sandfront:::get_mark(free, out, "released from Tripoli") > 0]
  expect_equal(sum(free$strength$toe[free$strength$unit_id %in% left]), 3)
  expect_equal(sum(free$strength$toe[free$strength$unit_id %in% out]), 9)
  expect_true(is.na(case_of(sandfront:::require_tripoli_release(free, left))))
})

test_that("64.74: the campaign counts the replacement points left in the charts", {
  game <- scenario_game("Full campaign", printed_map())
  before <- sandfront:::unused_points(game, "axis")
  game$clock$turn <- 60
  game$clock$step <- match("convoy schedule", sequence_of_play()$key)
  game <- sandfront:::set_mark(game, "game", "setup open", 0, "game")
  planned <- plan_replacements(game, "German", "Infantry", 5)
  expect_equal(before - sandfront:::unused_points(planned, "axis"), 5)
  expect_equal(sandfront:::unused_points(game, "commonwealth"), sum(vapply(charts[["20.78"]]$C_equipment, \(line) line$periods[[1]]$number, numeric(1))))
  expect_gt(sandfront:::unused_points(scenario_game("Full campaign", printed_map()), "axis"), sandfront:::unused_points(scenario_game("Short campaign", printed_map()), "axis"))
})

test_that("20.61, 20.66, 64.53, 64.74: of two numbers in the pool the total is the sum", {
  held <- function(turn, name) with(replacement_limits("Italian", turn), total[item == name])
  expect_equal(c(held(6, "Infantry"), held(20, "Infantry"), held(30, "Infantry")), c(100, 100, 1200))
  expect_equal(c(held(20, "Light AA"), held(30, "Light AA")), c(15, 60))
  expect_equal(c(held(40, "CA L6/40"), held(70, "CA L6/40")), c(5, 26))
  game <- scenario_game("Short campaign", printed_map())
  expect_equal(sandfront:::pool_total(game, "Italian", "Infantry", held(30, "Infantry")), 1150)
  expect_equal(sandfront:::pool_total(game, "Italian", "75/18 howitzer", held(30, "75/18 howitzer")), 8)
  expect_equal(sandfront:::unused_points(scenario_game("Full campaign", printed_map()), "axis"), 2493)
  expect_equal(sandfront:::unused_points(scenario_game("Short campaign", printed_map()), "axis"), 2401)
})

test_that("53.31, 8.44: vehicles that leave the track in a salt marsh are abandoned", {
  start <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Tanks", "Commonwealth", "C2004", strength_of("Matilda Mk.II", 5)) |>
    add_custom_unit("Guns", "Commonwealth", "C2004", strength_of("25-pounder Gun", 4), trucks = c(0, 4, 0)) |>
    add_custom_unit("Rifles", "Commonwealth", "C2004", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0))
  start <- advance_to(start, "movement")
  if (!"commonwealth" %in% sandfront:::phasing_side(start)) start <- advance_to(advance(start), "movement")
  expect_equal(case_of(leave_vehicles(edit_unit(start, "Tanks", hex = "C1904"), "Tanks", "C1905")), "8.44")
  tanks <- leave_vehicles(start, "Tanks", "C1905")
  expect_equal(tanks$vehicles$status, "abandoned")
  expect_equal(tanks$vehicles$toe, 5)
  expect_false(tanks$units$active[1])
  rifles <- leave_vehicles(start, "Rifles", "C1905")
  expect_equal(rifles$vehicles$model, "medium truck")
  expect_equal(sandfront:::get_mark(rifles, rifles$units$unit_id[3], "stopped"), 1)
  walked <- sandfront:::settle_marsh(rifles)
  expect_true(walked$units$active[3])
  near <- add_custom_unit(rifles, "Foe", "Italian", "C1907", strength_of("s", 6, "Italian"))
  near <- edit_unit(near, c("Tanks", "Guns"), hex = "C2310")
  lost <- sandfront:::settle_marsh(near)
  expect_false(lost$units$active[3])
  expect_equal(sum(lost$prisoners$points), 6)
})

test_that("38.39: planes may be refitted one by one on two dice", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_planes("Hurricane Mk. I", 4, "Cairo", squadron = "1 Sq") |>
    advance_to("arrival")
  game$planes$refitted <- 0
  game$clock$step <- match("air maintenance", sequence_of_play(TRUE, TRUE)$key)
  game$options$logistics <- game$options$air <- TRUE
  done <- ready_planes(game, "1 Sq", roll = c(2, 8, 9, 12), by_plane = TRUE, refuel = FALSE, arm = FALSE)
  expect_equal(done$planes$refitted, 2)
})

test_that("32.52: without the logistics rules only medium truck points come", {
  game <- game_new(example_map(), turn = 35, strict = FALSE) |> advance_to("convoy schedule")
  made <- roll_production(game, truck_rolls = c(3, 4, 5), infantry_roll = 5)
  expect_false(any(c("Light trucks", "Heavy trucks") %in% made$pool$item))
  expect_equal(case_of(plan_replacements(game, "trucks", "Light", 1)), "32.52")
})
