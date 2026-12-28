start_of <- function(name) {
  state <- scenario_game(name, map = printed_map(), strict = FALSE)
  for (i in which(!state$setup$placed & lengths(state$setup$units) > 0)) state <- put_entry(state, state$setup[i, ], "C4807")
  state
}

points_of <- function(state, name) {
  id <- order_of_battle$unit_id[match(name, order_of_battle$name)]
  rows <- filter(state$strength, .data$unit_id == .env$id, .data$toe > 0)
  rlang::set_names(rows$toe, rows$model)[order(rows$model)]
}

test_that("61.32: tanks and strengths of Rommel's arrival", {
  state <- start_of("The Race for Tobruk")
  expect_equal(unname(points_of(state, "6th Royal Tank Regt")), 5)
  expect_equal(points_of(state, "5th Royal Tank Regt"), c("A13 Cruiser" = 4, "A9 Cruiser" = 1))
  expect_equal(unname(points_of(state, "60th Machinegun Bn")), 1)
  expect_equal(unname(points_of(state, "42nd Artillery Regt")), 1)
  expect_length(points_of(state, "1st Royal Tank Regt"), 0)
  lost <- filter(state$vehicles, .data$status == "broken down", .data$hex == "C4807")
  expect_gt(sum(lost$toe), 0)
  sabratha <- order_of_battle$unit_id[grepl("^(I|II|III)/8[56] Infantry Bn$", order_of_battle$name)]
  expect_false(any(sabratha %in% state$units$unit_id))
})

test_that("61.32: a named headquarters starts alone and its battalions where they are listed", {
  setup <- scenario_setup("The Race for Tobruk")
  found <- function(name) which(purrr::map_lgl(setup$units, \(units) order_of_battle$unit_id[match(name, order_of_battle$name)] %in% units))
  expect_length(found("16th Infantry Bde HQ"), 0)
  expect_length(found("3rd Royal Tank Regt"), 0)
  expect_length(found("3rd Oasis Koy"), 1)
})

test_that("62.32, 62.42: tanks and strengths of Operation Crusader, also of units placed by the player", {
  state <- start_of("Operation Crusader")
  expect_equal(points_of(state, "II/5 Panzer Bn"), c("Pz II" = 3, "Pz III H" = 6, "Pz IV E" = 2))
  expect_equal(unname(points_of(state, "4th Royal Tank Regt")), 10)
  expect_equal(unname(points_of(state, "7th Royal Tank Regt")), 4)
  expect_equal(unname(points_of(state, "Central India Horse")), 3)
  expect_equal(unname(points_of(state, "2/15 Aus Inf Bn")), 4)
  expect_equal(points_of(state, "II/155 Artillery Bn"), c("10.5cm (K18) Medium Gun" = 3))
  expect_equal(unname(points_of(state, "LII(M) Tank Bn")), 6)
  expect_equal(setdiff(state$setup$unresolved, ""), character())
})

test_that("63.32, 63.41, 63.42: tanks and strengths of El Alamein", {
  state <- start_of("The Last Chance")
  expect_equal(points_of(state, "2nd Bays"), c("Crusader Mk.II" = 3, "Sherman" = 7))
  expect_equal(points_of(state, "Nottinghamshire Yeoman"), c("Crusader Mk.III" = 3, "Grant M3" = 4, "Sherman" = 2))
  expect_equal(points_of(state, "3rd Ryl Horse Arty"), c("25-pounder Gun" = 6))
  expect_equal(points_of(state, "132nd Artillery Regt"), c("105/28 Gun" = 3, "Heavy (90/53)" = 2))
  expect_equal(points_of(state, "II/155 Artillery Bn"), c("10.5cm (K18) Medium Gun" = 3))
  expect_false(order_of_battle$unit_id[match("I/75 Artillery Bn", order_of_battle$name)] %in% state$units$unit_id)
  expect_equal(unname(points_of(state, "9th Aus Div Cavalry Regt")), 3)
  expect_equal(unit_of(state, order_of_battle$unit_id[match("9th Aus Div Cavalry Regt", order_of_battle$name)])$category, "tank")
  foot <- filter(state$units, .data$side == "axis", .data$category == "infantry")
  of <- \(name) sum(points_of(state, name))
  expect_equal(purrr::map_dbl(c("I/361 Bn", "II/361 Bn", "I/382 PnzrGrndr Bn"), of), c(5, 5, 5))
  expect_equal(of("I/35 Infantry Bn"), 5)
  expect_false("3rd Articelere Regt" %in% state$units$name)
})

test_that("26.24: an engineer company leads no other unit through a minefield", {
  leads <- function(name) {
    state <- game_new(printed_map(), 60, 1, strict = FALSE)
    ids <- order_of_battle$unit_id[match(c("I/8 Panzer Bn", name), order_of_battle$name)]
    state <- add_units(state, ids, "C3010")
    state$works <- bind_rows(state$works, tibble::tibble(kind = "minefield", hex = "C3011", side = "commonwealth"))
    engineer_escort(state, unit_of(state, ids[1]), c("C3010", "C3011"), TRUE)
  }
  expect_true(leads("33rd Pioneer Bn"))
  expect_error(leads("288 Pioneer Coy"), "26.24")
})

test_that("4.44: the unassigned Italian tank battalions are tank battalions", {
  sheet <- order_of_battle$unit_id[order_of_battle$sheet == "Unassigned Armored Units"]
  units <- cached_units(sheet, 58)$units
  expect_length(sheet, 9)
  expect_true(all(units$category == "tank"))
  expect_false(any(units$headquarters))
  expect_equal(sort(units$max_toe), rep(c(7, 9), c(7, 2)))
})

test_that("notes of the unit sheets: a headquarters gets another counter on its date", {
  id_of <- \(name) order_of_battle$unit_id[match(name, order_of_battle$name)]
  state <- start_of("The Race for Tobruk")
  expect_equal(unit_of(state, "5th Panzer Regt HQ")$assigned_to, id_of("5th Light Panzer Div HQ"))
  state <- add_units(state, id_of(c("104th Schutzen Regt HQ", "155th Artillery Regt HQ")), "C4807")
  state <- set_units(state, id_of("5th Light Panzer Div HQ"), hex = "C4806", cohesion = -3, light = 4)
  arrival <- \(stage) which(sequence_of_play()$key == "arrival" & sequence_of_play()$stage == stage)[1]
  state$clock$step <- arrival(1)
  state$clock$turn <- 58
  expect_true("5th Light Panzer Div HQ" %in% replace_counters(state)$units$name)
  state$clock$step <- arrival(2)
  after <- replace_counters(state)
  now <- unit_of(after, "21st Panzer Div HQ")
  expect_equal(c(now$hex, now$cohesion, now$light), c("C4806", "-3", "4"))
  expect_false(any(c("5th Light Panzer Div HQ", "3rd Armored Bde HQ") %in% after$units$name))
  expect_equal(unit_of(after, "5th Panzer Regt HQ")$assigned_to, now$unit_id)
  regiments <- c("104th Schutzen Regt HQ", "155th Artillery Regt HQ")
  expect_equal(after$units$assigned_to[match(regiments, after$units$name)], state$units$assigned_to[match(regiments, state$units$name)])
  expect_true("7th Support Group HQ" %in% after$units$name)
  lost <- set_units(state, id_of("5th Light Panzer Div HQ"), active = FALSE) |> arrive()
  expect_true(all(c("5th Light Panzer Div HQ", "21st Panzer Div HQ") %in% lost$units$name))
  expect_equal(nrow(after$units), nrow(state$units))
})

test_that("19.24: the 104th and the 155th Regiment pass to the 21st Panzer in November 1941 if the player wants it, or not at all", {
  id_of <- \(name) order_of_battle$unit_id[match(name, order_of_battle$name)]
  state <- start_of("The Race for Tobruk")
  names <- c("21st Panzer Div HQ", "104th Schutzen Regt HQ", "155th Artillery Regt HQ")
  state <- add_units(state, setdiff(id_of(names), state$units$unit_id), "C4807")
  before <- state$units$assigned_to[match(names[-1], state$units$name)]
  expect_false(any(before %in% id_of(names[1])))
  state <- add_units(state, setdiff(id_of(c("I/75 Artillery Bn", "15th Panzer Div HQ", "15th Schutzen Bde HQ")), state$units$unit_id), "C4807")
  expect_error(assign_unit(state, names[2], names[1]), class = "rule_violation", regexp = "19.21")
  state <- set_units(state, id_of(names[-1]), attached_to = id_of(names[1]))
  in_turn <- function(turn) {
    state$clock$turn <- turn
    state
  }
  for (turn in c(54, 59)) for (regiment in names[-1]) {
    expect_error(assign_unit(in_turn(turn), regiment, names[1], limit = 99), class = "rule_violation", regexp = "19.24")
  }
  moved <- assign_unit(in_turn(58), names[2], names[1])
  expect_equal(unit_of(moved, names[2])$assigned_to, id_of(names[1]))
  expect_equal(tail(moved$log$case, 1), "19.24")
  expect_true("I/75 Artillery Bn" %in% moved$units$name)
  guns <- assign_unit(in_turn(58), names[3], names[1])
  expect_equal(unit_of(guns, "II/155 Artillery Bn")$assigned_to, id_of("155th Artillery Regt HQ"))
  expect_equal(unname(points_of(guns, "II/155 Artillery Bn")), unname(points_of(state, "I/75 Artillery Bn")))
  expect_false("I/75 Artillery Bn" %in% guns$units$name)
})

test_that("62.31, 63.41: a unit that the set-up lists as independent or now assigned starts so", {
  parent <- \(game, name) game$units$name[match(game$units$assigned_to[match(name, game$units$name)], game$units$unit_id)]
  crusader <- start_of("Operation Crusader")
  expect_true("4th Armored Bde HQ" %in% crusader$units$name)
  expect_equal(parent(crusader, "4th Armored Bde HQ"), NA_character_)
  expect_equal(parent(crusader, "22nd Armored Bde HQ"), "7th Armored Div HQ")
  expect_equal(parent(start_of("The Last Chance"), "104th Schutzen Regt HQ"), "21st Panzer Div HQ")
})

test_that("the 2/1 Australian Pioneers are infantry with the capabilities of an engineer battalion", {
  state <- game_new(example_map(), turn = 30, strict = FALSE) |>
    add_units(order_of_battle$unit_id[match("2/1 Pioneer Bn", order_of_battle$name)], "C2004")
  me <- unit_of(state, "2/1 Pioneer Bn")
  expect_true(me$engineering)
  expect_equal(me$category, "infantry")
  kind <- engineer_kind(me$category, me$stacking, me$headquarters, me$engineering, me$name)
  expect_equal(kind, "engineer battalion")
  expect_equal(engineer_kind("infantry"), "infantry")
  crew <- tibble::tibble(kind = c(kind, "engineer company"), nation = "Commonwealth", toe = c(6, 1), foot = c(TRUE, FALSE))
  expect_true(construction_crew_ok("fortification", crew))
  expect_false(construction_crew_ok("fortification", crew[1, ]))
  expect_true(construction_crew_ok("pipeline", crew[1, ]))
})
