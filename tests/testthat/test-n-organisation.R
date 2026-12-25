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
  full <- cached_units(foot$unit_id, state$clock$turn)
  sum_of <- function(rows, id) sum(rows$toe[rows$unit_id == id & rows$class == "infantry"])
  expect_equal(purrr::map_dbl(foot$unit_id, \(id) sum_of(state$strength, id)), ceiling(purrr::map_dbl(foot$unit_id, \(id) sum_of(full$strength, id)) * 2 / 3 - 1e-9))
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
