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
  early <- game_new(example_map(), turn = 21, stage = 2, strict = FALSE) |> add_units(unit_no("Matruh Garrison HQ"), "C2002")
  expect_true(selby_force(early, disband = TRUE)$units$active[1])
  early$version <- "vassal-2.1.0"
  sandfront:::local_rulings(early)
  expect_false(selby_force(early, disband = TRUE)$units$active[1])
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

test_that("only some of the coastal guns of Tobruk fire at land targets (sheet)", {
  game <- game_new(example_map(), turn = 5, strict = FALSE) |> add_units(unit_no(c("2nd Tobruk CD Arty Group", "3rd Tobruk CD Arty Group", "5th Tobruk CD Arty Group")), "C2002")
  points <- function(name, toe = NULL, state = game) sum(barrage_load(state, unit_of(state, name), toe)$used[[1]]$toe)
  held <- function(name) sum(strength_in(game, unit_no(name))$toe[strength_in(game, unit_no(name))$barrage %in% 1:99])
  expect_equal(points("2nd Tobruk CD Arty Group"), 4)
  expect_equal(points("5th Tobruk CD Arty Group"), 2)
  expect_equal(points("3rd Tobruk CD Arty Group"), held("3rd Tobruk CD Arty Group"))
  fired <- set_mark(game, unit_no("2nd Tobruk CD Arty Group"), "combat barrage toe", 3, "stage")
  expect_equal(points("2nd Tobruk CD Arty Group", state = fired), 1)
})

test_that("the desert patrols move as units in medium trucks (sheet)", {
  game <- game_new(example_map(), turn = 5, strict = FALSE) |> add_units(unit_no("5th Desert Patrol"), "C2002")
  expect_equal(unit_mover(game, unit_no("5th Desert Patrol")), "motorized")
  expect_equal(strength_in(game, unit_no("5th Desert Patrol"))$bar, -2)
  expect_equal(unit_cpa(game, unit_no("5th Desert Patrol")), 35)
})

test_that("returning units come at full strength with the weapons they left with (note of chart 4.43a)", {
  game <- game_new(example_map(), turn = 23, stage = 3, strict = FALSE) |>
    add_units(14:16, "E1730") |>
    edit_unit("1st Armored Bde HQ", heavy = 20)
  row <- which(game$strength$unit_id == 15)[1]
  game$strength <- game$strength[-setdiff(which(game$strength$unit_id == 15), row), ]
  game$strength[row, ] <- dplyr::mutate(strength_of("Matilda Mk.II", 8, "Commonwealth"), unit_id = 15L, .before = 1)[names(game$strength)]
  gone <- withdraw_formations(game)
  gone$clock[c("turn", "stage")] <- list(31, 1)
  back <- return_formations(gone)$strength
  expect_equal(back$model[back$unit_id == 15], "Matilda Mk.II")
  expect_equal(back$toe[back$unit_id == 15], 10)
  other <- return_formations(gone, refit = c("4th Hussars" = "A13 Cruiser"))$strength
  expect_equal(other$model[other$unit_id == 15], "A13 Cruiser")
  expect_error(return_formations(gone, refit = c("4th Hussars" = "Grant M3")), class = "rule_violation")
  expect_error(return_formations(gone, refit = c("4th Hussars" = "25-pounder Gun")), class = "rule_violation")
  expect_error(return_formations(gone, refit = c("1st Armored Bde HQ" = "Valentine Mk.II")), class = "rule_violation")
})

test_that("a returning reconnaissance unit has its upgrade, not one of an infantry division (note of chart 4.43a, 20.51)", {
  game <- game_new(example_map(), turn = 58, strict = FALSE) |> add_units(255, "E1730")
  full <- unit_strength(255, 58)
  alone <- game
  alone$units$assigned_to <- NA_integer_
  expect_equal(unique(upgraded_recce(alone, full, 255)$anti_armor), 1)
  division <- add_units(game, 242, "E1730")
  expect_equal(upgraded_recce(division, full, 255), full)
})

test_that("two tank regiments return with Scorpions in game-turn 99 (chart 4.43a)", {
  game <- game_new(example_map(), turn = 99, strict = FALSE) |> add_units(100:101, "E1730") |> set_mark(100:101, "sent away", 1, "game")
  game$clock$stage <- 1
  back <- return_formations(leave_play(game, 100:101))
  expect_equal(back$strength$model, rep("Scorpion", 2))
  expect_equal(back$strength$toe, c(10, 10))
})

test_that("the infantry of the Sabratha division is rebuilt with replacements in the games of section 61 (61.41)", {
  game <- game_new(example_map(), turn = 26, strict = FALSE) |>
    add_custom_unit("Drafts", "Italian", "C2002", strength_of("u", 9, "Italian"), category = "replacement", stacking = 0) |>
    edit_unit("Drafts", training = 9)
  expect_error(absorb_replacements(game, "I/85 Infantry Bn", "Drafts", 3))
  game$options$group <- 2
  back <- absorb_replacements(game, "I/85 Infantry Bn", "Drafts", 3)
  unit <- unit_of(back, "I/85 Infantry Bn")
  expect_true(unit$active)
  expect_equal(unit$hex, hex_id("C2002"))
  expect_equal(sum(strength_in(back, unit$unit_id)$toe), 3)
  expect_equal(sum(strength_in(back, unit_of(back, "Drafts")$unit_id)$toe), 6)
  expect_error(absorb_replacements(leave_play(back, unit$unit_id), "I/85 Infantry Bn", "Drafts", 1), class = "rule_violation")
})

test_that("the battalions of the Ramcke Brigade are infantry as targets (sheet)", {
  game <- game_new(example_map(), turn = 95, strict = FALSE) |> add_units(c(967, 973), "C2002")
  expect_equal(class_as_target(game, unit_of(game, 967)), "infantry")
  expect_equal(target_class(strength_in(game, 967), "infantry"), "gun")
})

test_that("a unit of one or two points is rebuilt, and independent if its place is taken (addendum to 19.62, F45)", {
  coy <- unit_no("14th Bde Anti-tank Coy")
  game <- game_new(example_map(), turn = 60, strict = FALSE) |>
    add_units(c(unit_no("14th Infantry Bde HQ"), coy), "C2002") |>
    add_custom_unit("Guns", "Commonwealth", "C2002", strength_of("2-pounder", 4), category = "replacement", stacking = 0) |>
    edit_unit("Guns", training = 9)
  lost <- lose_toe(game, coy, 9)
  expect_false(unit_of(lost, coy)$active)
  back <- absorb_replacements(lost, coy, "Guns", 2)
  expect_true(unit_of(back, coy)$active)
  expect_equal(unit_of(back, coy)$assigned_to, unit_no("14th Infantry Bde HQ"))
  brigade <- add_units(game, 124:126, "C2002")
  small <- leave_play(edit_unit(brigade, coy, category = "infantry", id_code = "m", stacking = 1), coy)
  expect_true(place_taken(small, unit_of(small, coy)))
  small$units$active[small$units$unit_id == 124] <- FALSE
  expect_false(place_taken(small, unit_of(small, coy)))
  lost$rulings <- list(F45 = "B")
  expect_error(absorb_replacements(lost, coy, "Guns", 2), class = "rule_violation")
})

test_that("sheet of the 22nd Guards Brigade: a motor brigade group under an armored division", {
  guards <- sheet_unit("22nd Guards Bde HQ")
  under <- function(division, turn) {
    game_new(example_map(), turn = turn, strict = FALSE) |>
      add_units(c(sheet_unit(division), guards), "C2002") |>
      attach_unit(guards, sheet_unit(division))
  }
  places <- function(state) with(free_slots(state, guards), rlang::set_names(count, unit))
  armored <- assign_unit(under("7th Armored Div HQ", 75), guards, sheet_unit("7th Armored Div HQ"))
  expect_false("support group" %in% filter(free_slots(armored, "7th Armored Div HQ"), .data$count > 0)$unit)
  with_guns <- armored |>
    add_custom_unit("Guns", "Commonwealth", "C2002", strength_of("25-pounder Gun", 6)) |>
    edit_unit("Guns", attached_to = guards) |>
    assign_unit("Guns", guards)
  expect_equal(unit_of(with_guns, "Guns")$assigned_to, guards)
  expect_equal(places(with_guns)[["infantry battalion"]], 3)
  indian <- assign_unit(under("10th Indian Div HQ", 75), guards, sheet_unit("10th Indian Div HQ")) |>
    add_custom_unit("Guns", "Commonwealth", "C2002", strength_of("25-pounder Gun", 6)) |>
    edit_unit("Guns", attached_to = guards)
  err <- expect_error(assign_unit(indian, "Guns", guards), class = "rule_violation")
  expect_equal(err$case, "19.21")
})

test_that("sheet of the 10th Indian Division: the artillery of its brigades counts against the three", {
  division <- sheet_unit("10th Indian Div HQ")
  brigades <- sheet_unit(c("20th Indian Bde Group HQ", "21st Indian Bde Group HQ", "25th Indian Bde Group HQ"))
  guns <- sheet_unit(c("97th Field Artillery Regt", "157th Field Arty Regt", "164th Field Arty Regt"))
  game <- game_new(example_map(), turn = 88, strict = FALSE) |>
    add_units(c(division, brigades, guns), "C2002") |>
    add_custom_unit("Guns", "Commonwealth", "C2002", strength_of("25-pounder Gun", 6)) |>
    edit_unit("Guns", attached_to = division)
  expect_equal(unit_of(game, brigades[1])$assigned_to, division)
  expect_equal(unit_of(game, guns[1])$assigned_to, brigades[1])
  err <- expect_error(assign_unit(game, "Guns", division), class = "rule_violation")
  expect_equal(err$case, "19.21")
  one_lost <- edit_unit(game, guns[1], active = FALSE)
  expect_equal(unit_of(assign_unit(one_lost, "Guns", division), "Guns")$assigned_to, division)
})
