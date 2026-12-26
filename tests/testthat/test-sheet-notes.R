unit_no <- function(name) order_of_battle$unit_id[match(name, order_of_battle$name)]

at_stage <- function(turn, stage, key = "reorganization") {
  game <- game_new(example_map(), turn = turn, strict = FALSE)
  game$clock$turn <- turn
  game$clock$stage <- stage
  game
}

test_that("the Matruh garrison headquarters holds six units, stays, and becomes the Selby Force (sheet, 19.5)", {
  game <- game_new(example_map(), turn = 5, strict = FALSE) |> add_units(unit_no("Matruh Garrison HQ"), "C2002")
  for (i in 1:7) game <- add_custom_unit(game, paste(i, "Bn"), "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth"))
  for (i in 1:6) game <- edit_unit(attach_unit(game, paste(i, "Bn"), "Matruh Garrison HQ"), "Matruh Garrison HQ", cp_spent = 0)
  expect_error(attach_unit(game, "7 Bn", "Matruh Garrison HQ"), class = "rule_violation")
  expect_error(move_unit(game, "Matruh Garrison HQ", c("C2002", "C2003")), class = "rule_violation", regexp = "Selby")
  game$clock$turn <- 13
  game <- selby_force(game)
  expect_true("Selby Force" %in% game$units$name)
  game$clock$turn <- 22
  game <- selby_force(game, disband = TRUE)
  expect_false(game$units$active[game$units$name == "Selby Force"])
  expect_true(all(is.na(game$units$attached_to)))
})

test_that("one gun unit goes to the Matruh garrison and no reconnaissance unit to the Selby Force (chart 19.5)", {
  expect_true(attachment_kind_ok("artillery", "infantry", "allied", "Matruh garrison", 5))
  expect_false(attachment_kind_ok("anti-tank", c("infantry", "artillery"), "allied", "Matruh garrison", 5))
  expect_false(attachment_kind_ok("recce", character(), "allied", "Selby Force", 14))
})

test_that("two companies are free and three count as a battalion (chart 19.5)", {
  brigade <- tibble::tibble(headquarters = TRUE, stacking = 2)
  expect_equal(attached_weight(c(1, 0.5, 0.5), "allied", brigade), 1)
  expect_equal(attached_weight(rep(0.5, 5), "allied", brigade), 1)
  expect_equal(attached_weight(rep(0.5, 6), "allied", brigade), 4 / 3)
})

test_that("the 1st Armored Brigade headquarters trains until game-turn 72 (sheet)", {
  game <- game_new(example_map(), turn = 40, strict = FALSE) |> add_units(unit_no("1st Armored Bde HQ"), "C2002") |>
    add_custom_unit("1 Bn", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth"))
  expect_error(attach_unit(game, "1 Bn", "1st Armored Bde HQ"), class = "rule_violation", regexp = "training")
  game$clock$turn <- 72
  expect_no_error(attach_unit(game, "1 Bn", "1st Armored Bde HQ"))
})

test_that("the 1st Free French Brigade attaches nothing while it is one unit over (sheet)", {
  ids <- order_of_battle$unit_id[order_of_battle$parent %in% "1st Free French Bde HQ"]
  game <- game_new(example_map(), turn = 96, strict = FALSE) |> add_units(c(unit_no("1st Free French Bde HQ"), ids), "C2002") |>
    add_custom_unit("1 Bn", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth"))
  expect_error(attach_unit(game, "1 Bn", "1st Free French Bde HQ"), class = "rule_violation", regexp = "over its organization")
  expect_no_error(attach_unit(edit_unit(game, ids[1], active = FALSE), "1 Bn", "1st Free French Bde HQ"))
})

test_that("the Central India Horse is infantry until it is trained (sheet)", {
  id <- unit_no("Central India Horse")
  game <- game_new(example_map(), turn = 5, strict = FALSE) |> add_units(id, "C2002")
  expect_equal(game$units$category, "infantry")
  expect_equal(game$strength$model, "l")
  game <- convert_horse(edit_unit(game, id, morale = 1), id)
  expect_equal(game$units$category, "recce")
  expect_equal(c(game$strength$model, game$strength$toe), c("ll", "6"))
})

test_that("coastal guns take no artillery points and one anti-air point a stage, and fall to no assault (sheets)", {
  id <- unit_no("2nd Tobruk CD Arty Group")
  game <- game_new(example_map(), turn = 5, strict = FALSE) |> add_units(id, "C2002") |>
    add_custom_unit("Guns", "Italian", "C2002", strength_of("100/17 Howitzer", 2), category = "replacement", stacking = 0) |>
    add_custom_unit("Flak", "Italian", "C2002", strength_of("Light (20mm M/35 Breda)", 2), category = "replacement", stacking = 0) |>
    edit_unit("Guns", training = 1) |> edit_unit("Flak", training = 1)
  game$strength$toe[game$strength$unit_id == id] <- c(4, 4)
  expect_error(absorb_replacements(game, id, "Guns", 1), class = "rule_violation", regexp = "no artillery")
  game <- absorb_replacements(game, id, "Flak", 1)
  expect_error(absorb_replacements(game, id, "Flak", 1), class = "rule_violation", regexp = "one anti-air")
  expect_equal(fixed_guns(game, strength_in(game, id))[1], TRUE)
})

test_that("the Bishops come once, to horse artillery of an armored division after four game-turns in Cairo (sheet)", {
  ids <- unit_no(c("1st Armored Div HQ", "1st Support Group HQ", "11th Royal Horse Arty", "2nd Royal Horse Arty"))
  game <- game_new(example_map(), turn = 88, strict = FALSE) |> add_units(ids, "Cairo") |> begin_refit(ids[3])
  expect_error(begin_refit(game, ids[4]), class = "rule_violation")
  game$clock$turn <- 91
  expect_error(finish_refit(game, ids[3]), class = "rule_violation", regexp = "four game-turns")
  game$clock$turn <- 93
  done <- finish_refit(game, ids[3])
  expect_equal(sum(done$strength$toe[done$strength$model == "SP 25-pounder Gun (Bishop)"]), 6)
  expect_error(begin_refit(done, ids[3]), class = "rule_violation")
  expect_error(finish_refit(edit_unit(game, ids[3], hex = "C2002"), ids[3]), class = "rule_violation", regexp = "not being refitted")
  expect_false(unit_no("11th Royal Horse Arty Regt") %in% arrival_dates()$unit_id)
})

test_that("ArKo 104 holds five artillery units and an Afrika regiment is given three (sheet)", {
  hq <- unit_no(c("Artillery Command 104 HQ", "1st Afrika Arty Regt HQ"))
  game <- game_new(example_map(), turn = 80, strict = FALSE) |> add_units(hq, "C2002")
  for (i in 1:6) game <- add_custom_unit(game, paste("A", i), "German", "C2002", strength_of("15cm (K18) Gun", 3, "German"))
  game <- add_custom_unit(game, "Inf", "German", "C2002", strength_of("s", 6, "German"), category = "infantry")
  expect_error(attach_unit(game, "Inf", hq[1]), class = "rule_violation", regexp = "only artillery")
  for (i in 1:5) game <- edit_unit(attach_unit(game, paste("A", i), hq[1]), hq[1], cp_spent = 0)
  expect_error(attach_unit(game, "A 6", hq[1]), class = "rule_violation", regexp = "five")
  expect_no_error(attach_unit(game, "A 6", hq[2]))
})

test_that("24.79: a hex holds one flying boat facility and one other, and a strip is out of use while it is upgraded", {
  game <- game_new(example_map(), strict = FALSE)
  hex <- "C1905"
  game$works <- tibble::tibble(hex = hex, kind = "landing strip", level = 1, max_level = 1, side = "axis")
  expect_error(require_facility_site(game, "landing strip", hex), class = "rule_violation")
  expect_no_error(require_facility_site(game, "flying boat basin", hex))
  expect_no_error(require_facility_site(game, "airfield", hex))
  game$projects <- tibble::tibble(project = "airfield", hex = hex, side = "axis", units = list(1L), done = 0, needed = 3)
  expect_equal(facility_at(game, hex)$level, 0)
  game <- finish_project(game, game$projects[1, ])
  expect_equal(game$works$kind, "airfield")
  expect_error(require_facility_site(game, "landing strip", hex), class = "rule_violation")
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = hex, kind = "flying boat basin", level = 3, max_level = 3, side = "axis"))
  expect_equal(facility_at(game, hex, "Sunderland")$kind, "flying boat basin")
  expect_equal(facility_at(game, hex, "Ju. 88D")$kind, "airfield")
})

test_that("chart 20.66: the French guns are called up in Tunis without a convoy, two of each in a game-turn", {
  game <- game_new(example_map(), turn = 40, logistics = TRUE, strict = FALSE)
  game <- plan_replacements(game, "Italian", "149mm (Fr.)", 2)
  guns <- game$units[game$units$category == "replacement", ]
  expect_equal(guns$hex, "Tunis")
  expect_true(all(game$pool$arrived))
  expect_error(plan_replacements(game, "Italian", "149mm (Fr.)", 1), class = "rule_violation")
  expect_error(plan_replacements(game_new(example_map(), turn = 38, strict = FALSE), "Italian", "149mm (Fr.)", 1), class = "rule_violation")
})

test_that("key of chart 54.5: attached trucks beyond the strength points of the parent take room", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Bn", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0))
  before <- transport_points(game, game$units$unit_id)
  game$units$medium <- 16
  expect_equal(transport_points(game, game$units$unit_id) - before, 1)
})

test_that("chart 20.78: the infantry points of a game-turn go to one city", {
  game <- game_new(example_map(), turn = 35, strict = FALSE)
  game$pool <- tibble::tibble(nation = "Commonwealth", item = "Infantry", points = 9, arrives_turn = 35, arrived = FALSE, lane = NA_real_, lost = 0)
  game <- arrive(game, commonwealth = "E3613")
  game$clock$stage <- 2
  game$clock$step <- game$clock$step
  game <- arrive(game, commonwealth = "E1730")
  men <- game$units[game$units$category == "replacement", ]
  expect_true(all(men$hex %in% hexes_of("Alexandria")))
})

test_that("21.14: every armored car and recce point has a rating of one left", {
  game <- game_new(example_map(), turn = 60, strict = FALSE)
  recce <- order_of_battle$unit_id[order_of_battle$nation == "Commonwealth" & order_of_battle$id_code %in% "ll"][1:3]
  game <- add_units(game, recce, "C2002")
  expect_true(all(game$strength$bar[game$strength$class == "recce"] == -1))
})

test_that("60.31, 61.36: the armored cars and the prisoners of the notes start on the map", {
  game <- scenario_game("Graziani's Offensive")
  cars <- game$units[is_autoblinda(game$units), ]
  expect_equal(nrow(cars), 2)
  over <- game$units$unit_id[game$units$side == "axis" & game$units$category == "infantry"][1:2]
  game <- setup_attach(game, cars$unit_id[1], over[1])
  expect_error(setup_attach(game, cars$unit_id[2], over[1]), class = "rule_violation")
  game <- setup_attach(game, cars$unit_id[2], over[2])
  expect_equal(game$units$category[game$units$unit_id %in% cars$unit_id], c("recce", "recce"))
  race <- scenario_game("The Race for Tobruk")
  expect_equal(race$prisoners$points, 10)
  expect_true(race$prisoners$hex %in% hexes_of("Benghazi"))
  expect_equal(nrow(guard_units(race, race$prisoners$hex, "commonwealth")), 1)
})

test_that("24.12: builders take no room on the road", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Division", "Commonwealth", "C2003", strength_of("m", 6, "Commonwealth"), stacking = 5) |>
    add_custom_unit("Tanks", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4))
  expect_equal(sandfront:::crowded_roads(game, "Tanks", "C2003"), "C2003")
  game$projects <- tibble::tibble(units = list(game$units$unit_id[1]))
  expect_length(sandfront:::crowded_roads(game, "Tanks", "C2003"), 0)
})

test_that("chart 30.6: one cruiser and two destroyers may start at Valletta", {
  game <- scenario_game("Graziani's Offensive")
  game <- place_setup_ship(game, "Dido", "Valletta")
  expect_error(place_setup_ship(game, "Arethusa", "Valletta"), class = "rule_violation")
  expect_error(place_setup_ship(game, "Valiant", "Valletta"), class = "rule_violation")
  destroyers <- game$ships$ship[game$ships$type == "DD"]
  game <- place_setup_ship(game, destroyers[1], "Valletta") |> place_setup_ship(destroyers[2], "Valletta")
  expect_error(place_setup_ship(game, destroyers[3], "Valletta"), class = "rule_violation")
  game <- place_setup_ship(game, "Dido", "Alexandria") |> place_setup_ship("Arethusa", "Valletta")
  expect_equal(sort(game$ships$ship[game$ships$hex == "Valletta"]), sort(c("Arethusa", destroyers[1:2])))
  later <- scenario_game("Operation Crusader")
  expect_error(place_setup_ship(later, "Dido", "Valletta"), class = "rule_violation")
})

test_that("note of 54.12: no dump is built in transit", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Bn", "Italian", "C2002", strength_of("m", 6, "Italian"))
  game$units$hex <- "in transit from Tripoli to Nofilia"
  err <- expect_error(build_dump(game, "Bn"), class = "rule_violation")
  expect_equal(err$case, "54.12")
})

test_that("62.8, 63.92, 64.73: whose supplies count for a place", {
  game <- game_new(example_map(), strict = FALSE, logistics = TRUE) |>
    add_custom_unit("Holder", "Commonwealth", "C2002", strength_of("m", 1, "Commonwealth")) |>
    add_custom_unit("Division", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth"))
  game <- add_dump(game, "C2002", ammunition = 0, stores = 1000, water = 1000, fuel = 1000)
  need <- function(state, every) sandfront:::place_supplied(state, "C2002", "commonwealth", shots = 1, every = every)
  expect_false(need(game, FALSE))
  some <- which(cumsum(rep(1, 60)) > 0)
  first <- purrr::detect(some, \(n) need(add_dump(game, "C2002", ammunition = n), FALSE))
  all <- purrr::detect(some, \(n) need(add_dump(game, "C2002", ammunition = n), TRUE))
  expect_gt(all, first)
})
