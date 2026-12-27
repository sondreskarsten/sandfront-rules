race <- scenario_game("The Race for Tobruk")

mark <- function(state, subject, name, value = 1, until = "game") sandfront:::set_mark(state, subject, name, value, until)

test_that("59.63: 10 light, 25 medium and 10 heavy truck points are 35 motorization points", {
  expect_equal(motorization_points(10, 25, 10), 35)
  expect_equal(motorization_points(30, 0, 0), 0)
})

test_that("60.92, 60.93: points come in at the rate of medium trucks, with heavy ones if the air game is played", {
  expect_equal(motorization_rate(medium = 40, heavy = 10, air = FALSE), 40)
  expect_equal(motorization_rate(medium = 40, heavy = 10, air = TRUE), 50)
})

test_that("59.66: 80 points at an air facility carry a depot and a regular unit, 100 others three regular units", {
  expect_equal(unlist(starting_supply_units(80, air_facility = TRUE)[c("depots", "regular")], use.names = FALSE), c(1, 1))
  expect_equal(unlist(starting_supply_units(100)[c("depots", "regular")], use.names = FALSE), c(0, 3))
  expect_equal(unlist(starting_supply_units(20)[c("depots", "regular", "spare")], use.names = FALSE), c(0, 0, 20))
  expect_equal(attached_point_load(4, "ammunition"), 4)
  expect_equal(attached_point_load(4, "fuel"), 12)
  expect_true(loaded_points_may_detach(loaded = TRUE, same_parent = TRUE))
  expect_false(loaded_points_may_detach(loaded = TRUE, same_parent = FALSE))
  expect_true(loaded_points_may_detach(loaded = FALSE))
})

test_that("59.63: motorization points are counted hex by hex", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Foot", "Italian", "C2002", strength_of("m", 6, "Commonwealth"), trucks = c(10, 25, 10)) |>
    add_custom_unit("Convoy", "Italian", "C2002", trucks = c(5, 30, 0)) |>
    add_custom_unit("Field convoy", "Italian", "C2004", trucks = c(0, 50, 0))
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2004", kind = "airfield", level = 1, max_level = 6, side = "axis"))
  counted <- setup_motorization(game)
  expect_equal(counted$attached[counted$hex == "C2002"], 35)
  expect_equal(counted$unattached[counted$hex == "C2002"], 30)
  expect_false("C2004" %in% counted$hex)
  game$options$air <- TRUE
  expect_equal(setup_motorization(game)$unattached[setup_motorization(game)$hex == "C2004"], 50)
})

test_that("63.41: Axis infantry stands at two thirds of its strength, rounded up", {
  expect_equal(reduced_toe(c(6, 7, 10, 1)), c(4, 5, 7, 1))
})

test_that("63.31: infantry battalions add 6-pounders and 40% of the anti-tank units change guns", {
  expect_equal(infantry_six_pounders(c(10, 20)), c(1, 2))
  expect_equal(upgrade_share(11), 5)
  expect_equal(upgrade_share(10), 4)
  expect_true(all(alamein_upgrades("commonwealth")$case == "63.31"))
  axis <- alamein_upgrades("axis")
  expect_equal(axis$toe[axis$unit == "605th SP Panzerjaeger Bn"], 6)
})

test_that("60.6: the Italians hold the initiative in game-turn 1 only", {
  game <- game_new(example_map(), strict = FALSE)
  game$options$scenario <- "Graziani's Offensive"
  game$options$setup_group <- 1
  game$options$start <- c(1, 1)
  expect_equal(scenario_initiative(game), "axis")
  set <- apply_scenario_initiative(game)
  expect_equal(set$clock$initiative, "axis")
  expect_equal(tail(set$log$case, 1), "60.6")
  game$clock$turn <- 2
  expect_true(is.na(scenario_initiative(game)))
  expect_equal(nrow(apply_scenario_initiative(game)$log), 0)
})

test_that("61.5: the Axis holds the initiative to the end of game-turn 27", {
  expect_equal(scenario_initiative(race), "axis")
  later <- race
  later$clock$turn <- 27
  expect_equal(scenario_initiative(later), "axis")
  later$clock$turn <- 28
  expect_true(is.na(scenario_initiative(later)))
})

test_that("62.7, 63.6: the first stage has a set initiative unless the players roll", {
  game <- game_new(example_map(), turn = 57, stage = 3, strict = FALSE)
  game$options$scenario <- "Operation Crusader"
  game$options$setup_group <- 3
  game$options$start <- c(57, 3)
  expect_equal(scenario_initiative(game), "commonwealth")
  expect_true(is.na(scenario_initiative(game, roll_instead = TRUE)))
  game$clock$turn <- 58
  game$clock$stage <- 1
  expect_true(is.na(scenario_initiative(game)))
  alamein <- game_new(example_map(), turn = 102, stage = 1, strict = FALSE)
  alamein$options$scenario <- "The Last Chance"
  alamein$options$setup_group <- 4
  alamein$options$start <- c(102, 1)
  alamein$clock$stage <- 1
  expect_equal(scenario_initiative(alamein), "axis")
  expect_equal(tail(apply_scenario_initiative(alamein)$log$case, 1), "63.6")
})

test_that("60.22, 61.2, 62.2, 63.2, 64.2: scenarios start and end where the set-up says", {
  listed <- scenario_list()
  row <- function(name) unlist(listed[listed$name == name, c("start_turn", "start_stage", "end_turn", "end_stage")], use.names = FALSE)
  expect_equal(row("Graziani's Offensive"), c(1, 1, 6, 3))
  expect_equal(row("The Italian Campaign"), c(1, 1, 20, 3))
  expect_equal(row("The Race for Tobruk"), c(26, 3, 38, 3))
  expect_equal(row("Operation Crusader"), c(57, 3, 65, 1))
  expect_equal(row("The Last Chance"), c(102, 1, 102, 3))
  expect_equal(row("The Long Retreat"), c(102, 1, 110, 3))
  expect_equal(row("Full campaign"), c(1, 1, 111, 3))
  expect_equal(row("Short campaign"), c(26, 3, 111, 3))
})

test_that("61.2: the scenario is over after its last stage", {
  expect_false(scenario_over(race))
  late <- race
  late$clock$turn <- 38
  late$clock$stage <- 3
  expect_false(scenario_over(late))
  late$clock$stage <- 4
  expect_true(scenario_over(late))
  late$clock$turn <- 39
  late$clock$stage <- 0
  expect_true(scenario_over(late))
})

test_that("59.36, 61.37, 61.44: actions are closed in the stages the scenario names", {
  expect_false(scenario_allows(race, "plane maintenance"))
  expect_true(scenario_allows(race, "plane maintenance", turn = 27, stage = 1))
  expect_false(scenario_allows(race, "fleet", "commonwealth"))
  expect_true(scenario_allows(race, "fleet", "commonwealth", turn = 27, stage = 1))
  expect_false(scenario_allows(race, "axis convoy", "axis"))
  expect_true(scenario_allows(race, "axis convoy", "axis", turn = 27, stage = 1))
  expect_false(scenario_allows(race, "replacements", "commonwealth"))
  expect_true(scenario_allows(race, "replacements", "commonwealth", turn = date_turn(1941, 4, 1), stage = 1))
  expect_error(require_scenario(race, "fleet", "commonwealth"), class = "rule_violation")
  expect_invisible(require_scenario(race, "raid on rommel", "commonwealth"))
  expect_true(scenario_allows(game_new(), "fleet"))
})

test_that("60.32, 60.45, 60.47: the Italian scenarios hold back refits, ships and replacements", {
  rules <- scenario_rules("Graziani's Offensive")
  ships <- rules[rules$action == "fleet", ]
  expect_equal(ships$case, "60.45")
  expect_equal(c(ships$closed_from, ships$closed_to), c(1, 3))
  refit <- rules[rules$action == "refit", ]
  expect_equal(c(refit$closed_from, refit$closed_to), c(1, 1))
  points <- rules[rules$action == "replacements", ]
  expect_equal(points$closed_to, 3 * (date_turn(1940, 11, 1) - 1))
  expect_false("replacements" %in% scenario_rules("Full campaign")$action)
  expect_equal(convoy_lanes_allowed("Graziani's Offensive", 1), c(2, 3, 6))
  expect_equal(convoy_lanes_allowed("The Race for Tobruk", 26), numeric())
})

test_that("62.32, 62.37, 63.5, 63.47: later scenarios close repairs, raids and replacements", {
  crusader <- scenario_rules("Operation Crusader")
  expect_equal(crusader$case[crusader$action == "repair"], "62.32")
  expect_equal(crusader$closed_to[crusader$action == "flotilla"], 3 * (date_turn(1941, 12, 1) - 1))
  last <- scenario_rules("The Last Chance")
  expect_true(all(c("63.5", "63.47", "63.38", "63.43") %in% last$case))
  expect_setequal(last$side[last$action == "replacements"], c("axis", "commonwealth"))
  long <- scenario_rules("The Long Retreat")
  expect_equal(long$closed_to[long$action == "replacements"], 3 * 104)
  expect_false("reinforcements" %in% long$action)
})

test_that("63.38, 63.47: replacement points fall to a tenth rounded up and a twentieth rounded down", {
  expect_equal(scenario_replacement_points("The Long Retreat", "commonwealth", 35), 4)
  expect_equal(scenario_replacement_points("The Long Retreat", "axis", 35), 1)
  expect_equal(scenario_replacement_points("The Long Retreat", "commonwealth", 35, "Infantry"), 35)
  expect_equal(scenario_replacement_points("The Last Chance", "axis", 35), 0)
  expect_equal(scenario_replacement_points("Operation Crusader", "axis", 35), 35)
})

test_that("63.47: a quarter of the points leaves Tripoli when a port is held, and in game-turn 108", {
  expect_equal(tripoli_release(c(9, 4), turn = 106, stage = 1, holds_port = TRUE), c(2, 1))
  expect_equal(tripoli_release(c(9, 4), turn = 106, stage = 1, holds_port = FALSE), c(0, 0))
  expect_equal(tripoli_release(c(9, 4), turn = 108, stage = 1), c(3, 1))
  expect_equal(tripoli_release(9, turn = 107, stage = 2, holds_port = TRUE), 0)
})

test_that("63.46: at most a tenth of the Axis air force is in Italy and Sicily", {
  expect_true(share_in_italy_ok(10, 100))
  expect_false(share_in_italy_ok(11, 100))
})

test_that("64.53, 64.54: the shorter campaign adjusts production", {
  expect_equal(short_campaign_pool("Matilda", 60), 20)
  expect_equal(short_campaign_pool("A13", 2), 2)
  expect_equal(short_campaign_pool("Crusader I", 60), 60)
  expect_equal(short_campaign_pool("medium trucks", 5000, "Italian"), 2400)
  expect_equal(short_campaign_pool("M 13/40", 25, "Italian"), 12)
  expect_equal(short_campaign_pool("CV 33", 100, "Italian"), 60)
  expect_equal(short_campaign_pool("M 13/40", 25, "Italian", through_turn_24 = FALSE), 25)
  expect_equal(short_campaign_pool("Pz III H", 25, "German"), 25)
})

test_that("60.45, 60.46, 60.32: forces without counters are listed with their cases", {
  extras <- scenario_extras("Graziani's Offensive")
  expect_true(all(c("60.32", "60.42", "60.45", "60.46", "60.35", "60.37", "60.31", "60.36") %in% extras$case))
  expect_match(extras$value[extras$case == "60.46"], "aa_points 17")
  expect_match(extras$value[extras$what == "pilots" & extras$side == "axis"], "3 3; 2 10; 1 15")
})

test_that("61.38: no unit leaves Cairo or Alexandria in game-turn 26", {
  cairo <- which(race$setup$unit == "Polish Bde")
  game <- place_setup(race, cairo, "E1829")
  battalion <- game$units$unit_id[game$units$name == "1st Polish Bn"]
  expect_true(held_in_base(game, battalion))
  expect_error(require_released(game, battalion), class = "rule_violation")
  expect_error(release_from_base(game, battalion), class = "rule_violation")
})

test_that("61.38: one battalion is released in a stage, headquarters freely", {
  cairo <- which(race$setup$unit == "Polish Bde")
  game <- place_setup(race, cairo, "E1829")
  game$clock$turn <- 27
  first <- game$units$unit_id[game$units$name == "1st Polish Bn"]
  second <- game$units$unit_id[game$units$name == "2nd Polish Bn"]
  staff <- game$units$unit_id[game$units$name == "Polish Brigade HQ"]
  freed <- release_from_base(game, first)
  expect_false(held_in_base(freed, first))
  expect_invisible(require_released(freed, first))
  expect_equal(tail(freed$log$case, 1), "61.38")
  expect_error(release_from_base(freed, second), class = "rule_violation")
  expect_false(held_in_base(release_from_base(freed, staff), staff))
  expect_error(release_from_base(freed, first), class = "rule_violation")
  next_stage <- freed
  next_stage$marks <- next_stage$marks[next_stage$marks$until != "stage", ]
  expect_false(held_in_base(release_from_base(next_stage, second), second))
})

test_that("61.38: a tank battalion of 7th Armored leaves when three quarters of its tanks are repaired", {
  game <- game_new(example_map(), turn = 27, strict = FALSE)
  game <- add_units(game, order_of_battle$unit_id[order_of_battle$name == "1st Royal Tank Regt"], "E3613")
  game$options$scenario <- "The Race for Tobruk"
  game$options$setup_group <- 2
  id <- game$units$unit_id[1]
  full <- sum(game$strength$toe[game$strength$unit_id == id])
  game <- game |> mark(id, "held in base") |> mark(id, "tanks to repair", full)
  broken <- game
  broken$strength$toe[broken$strength$unit_id == id] <- 0
  expect_error(release_from_base(broken, id), class = "rule_violation")
  expect_false(held_in_base(release_from_base(game, id), id))
})

test_that("62.32: 42 RTR takes on 7 Matilda points in game-turn 58", {
  game <- game_new(example_map(), turn = 58, strict = FALSE)
  game <- add_units(game, order_of_battle$unit_id[order_of_battle$name == "42nd Royal Tank Regt"], "C2002")
  game$options$scenario <- "Operation Crusader"
  game$options$setup_group <- 3
  game$clock$stage <- 1
  before <- sum(game$strength$toe)
  joined <- stage_events(game)
  expect_equal(sum(joined$strength$toe), before + 7)
  expect_equal(tail(joined$log$case, 1), "62.32")
  expect_equal(sum(stage_events(joined)$strength$toe), before + 7)
  moved <- game
  moved$clock$turn <- 57
  moved$clock$stage <- 3
  moved$units$cp_moved <- 4
  moved <- sandfront:::end_stage(moved)
  moved$clock$turn <- 58
  moved$clock$stage <- 1
  expect_equal(sum(stage_events(moved)$strength$toe), before)
  moved$clock$stage <- 2
  expect_equal(sum(stage_events(moved)$strength$toe), before + 7)
})
