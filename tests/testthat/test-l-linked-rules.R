case_of <- function(expr) tryCatch({ expr; NA_character_ }, rule_violation = function(refused) refused$case)

truck_check <- function(enemy_stacking = 2, screen = FALSE) {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Tanks", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 10)) |>
    add_custom_unit("Column", "Commonwealth", "C2003", trucks = c(0, 100, 0)) |>
    add_custom_unit("Foe", "Italian", "C2005", strength_of("s", 6, "Italian"), stacking = enemy_stacking)
  if (screen) game <- add_custom_unit(game, "Screen", "Commonwealth", "C2004", strength_of("m", 4, "Commonwealth"))
  game <- advance_to(game, "movement")
  id <- game$units$unit_id[1]
  sandfront:::note_start_hex(game, game$units[1, ], id, "C2003") |> edit_unit("Tanks", hex = "C2001", bp = 40)
}

test_that("21.41: half of the breakdowns stay where the unit began near a large enemy", {
  down <- function(game) {
    game <- check_breakdowns(advance_to(game, "breakdown"), "Tanks", rolls = 66)
    rlang::set_names(game$vehicles$toe, game$vehicles$hex)
  }
  near <- down(truck_check())
  expect_setequal(names(near), c("C2001", "C2003"))
  expect_equal(near[["C2003"]], ceiling(sum(near) / 2))
  expect_named(down(truck_check(enemy_stacking = 1)), "C2001")
  expect_named(down(truck_check(screen = TRUE)), "C2001")
})

test_that("21.64, 21.67: towing heads for the nearest facility and leaves enemy hexes alone", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Workshop", "Commonwealth", "C2003", strength_of("m", 4, "Commonwealth"))
  game$vehicles <- tibble::tibble(hex = "C2003", nation = "Commonwealth", holder = "commonwealth", model = "Matilda Mk.II", status = "broken down", toe = 2,
                                  towed_stage = FALSE, towed_phase = FALSE)
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2001", kind = "temporary repair facility", level = 1, max_level = 1, side = "commonwealth"))
  game <- advance_to(game, "towing")
  expect_equal(tow_vehicles(game, "C2003", "Matilda Mk.II", c("C2003", "C2002"))$vehicles$hex, "C2002")
  expect_equal(case_of(tow_vehicles(game, "C2003", "Matilda Mk.II", c("C2003", "C2004"))), "21.67")
  held <- add_custom_unit(game, "Foe", "Italian", "C2102", strength_of("s", 6, "Italian"), stacking = 2)
  expect_equal(case_of(tow_vehicles(held, "C2003", "Matilda Mk.II", c("C2003", "C2002"))), "21.64")
})

test_that("16.46: assaults and anti-armor fire remove a dummy tank battalion", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Panzer", "German", "C2003", strength_of("Pz III H", 8)) |>
    add_custom_unit("Foot", "Commonwealth", "C2004", strength_of("m", 6, "Commonwealth"))
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2004", kind = "dummy tanks", level = 1, max_level = 1, side = "commonwealth"))
  shot <- fire_anti_armor(advance_to(game, "anti-armor"), "Panzer", "C2004", roll = 11)
  expect_false("dummy tanks" %in% shot$works$kind)
  expect_false("14.23" %in% shot$log$case)
  hit <- close_assault(advance_to(game, "assault"), "Panzer", "C2004", attacker_roll = 33, defender_roll = 33)
  expect_false("dummy tanks" %in% hit$works$kind)
  armored <- add_custom_unit(game, "Tanks", "Commonwealth", "C2004", strength_of("Matilda Mk.II", 8))
  expect_true("dummy tanks" %in% fire_anti_armor(advance_to(armored, "anti-armor"), "Panzer", "C2004", roll = 11)$works$kind)
})

test_that("36.4: artillery does not harm an alighting area", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Guns", "German", "C2003", strength_of("10.5cm (leFH18) Light Field Howitzer", 6), category = "artillery")
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2004", kind = "alighting area", level = 1, max_level = 1, side = "commonwealth"))
  expect_equal(case_of(barrage_facility(advance_to(game, "barrage"), "Guns", "C2004", "air facility")), "36.4")
})

test_that("6.11: guns printed with an allowance of 0 count as 10 outside movement", {
  game <- game_new(example_map(), strict = FALSE) |> add_custom_unit("Guns", "Italian", "C2003", strength_of("75/27 Gun", 6), category = "artillery")
  id <- game$units$unit_id
  expect_equal(sandfront:::spend_cp(game, id, 3, cpa = 0)$units$cohesion, 0)
  expect_lt(sandfront:::spend_cp(game, id, 12, cpa = 0)$units$cohesion, 0)
})

test_that("19.63: an eliminated headquarters is revived with two infantry points", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Bde HQ", "Commonwealth", "C2002", category = "headquarters", stacking = 2) |>
    add_custom_unit("1 Bn", "Commonwealth", "C2003", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("2 Bn", "Commonwealth", "C2003", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Drafts", "Commonwealth", "C2001", strength_of("m", 3, "Commonwealth"), category = "replacement", stacking = 0) |>
    edit_unit("Drafts", training = 3) |>
    advance_to("reorganization")
  game <- edit_unit(game, c("1 Bn", "2 Bn"), assigned_to = game$units$unit_id[1])
  expect_equal(case_of(restore_headquarters(game, "Bde HQ", "Drafts")), "19.63")
  lost <- surrender_units(game, "Bde HQ", "axis")
  back <- restore_headquarters(lost, "Bde HQ", "Drafts")
  expect_true(back$units$active[1])
  expect_equal(back$units$hex[1], "C2001")
  expect_equal(back$strength$toe[back$strength$unit_id == back$units$unit_id[4]], 1)
  gone <- surrender_units(lost, c("1 Bn", "2 Bn"), "axis")
  expect_equal(case_of(restore_headquarters(gone, "Bde HQ", "Drafts")), "19.63")
})

test_that("27.76, 27.89: a commando point takes three infantry points trained for 12 stages", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Special Air Service Bde", "Commonwealth", "C2002", strength_of("m", 4, "Commonwealth")) |>
    add_custom_unit("Drafts", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth"), category = "replacement", stacking = 0) |>
    edit_unit("Special Air Service Bde", max_toe = 8) |>
    edit_unit("Drafts", training = 11) |>
    advance_to("reorganization")
  expect_equal(case_of(absorb_replacements(game, "Special Air Service Bde", "Drafts", 1)), "27.89")
  trained <- edit_unit(game, "Drafts", training = 12)
  expect_equal(absorb_replacements(trained, "Special Air Service Bde", "Drafts", 2)$strength$toe, c(6, 0))
  expect_equal(case_of(absorb_replacements(trained, "Special Air Service Bde", "Drafts", 3)), "27.89")
  layforce <- edit_unit(trained, "Special Air Service Bde", name = "Layforce")
  expect_equal(case_of(absorb_replacements(layforce, "Layforce", "Drafts", 1)), "27.76")
})

test_that("59.66: motorization points start loaded and the load is used first", {
  game <- scenario_game("Operation Crusader", printed_map()) |>
    add_custom_unit("Column", "German", "C4210", trucks = c(0, 25, 10)) |>
    add_custom_unit("Battery", "German", "C4210", strength_of("10.5cm (leFH18) Light Field Howitzer", 2), category = "artillery", trucks = c(0, 10, 0))
  loaded <- load_starting_points(game, "Column")
  expect_equal(supply_units(loaded, "axis", "C4210")$motorization, 30)
  expect_equal(case_of(load_starting_points(loaded, "Column")), "59.66")
  expect_equal(case_of(load_starting_points(game, "Column", depot = TRUE)), "59.66")
  expect_equal(case_of(load_starting_points(loaded, "Battery", ammunition = 9)), "59.66")
  armed <- load_starting_points(loaded, "Battery", ammunition = 2, fuel = 18)
  before <- supply_units(armed, "axis", "C4210")
  spent <- spend_abstract_ammunition(armed, "Battery", "barrage", phasing = FALSE)
  expect_equal(supply_units(spent, "axis", "C4210"), before)
  expect_true("59.66" %in% tail(spent$log$case, 2))
  drained <- spend_abstract_ammunition(spent, "Battery", "barrage", phasing = FALSE)
  expect_lt(supply_units(drained, "axis", "C4210")$ammunition, before$ammunition)
})

test_that("32.8: a scenario without the air game starts without the anti-aircraft units", {
  game <- scenario_game("Operation Crusader", printed_map())
  guns <- function(state) sum(state$units$active & state$units$side == "commonwealth" & state$units$category == "anti-air")
  expect_gt(guns(game), 0)
  expect_equal(guns(sandfront:::leave_step(remove_anti_air(game))), 0)
  set.seed(2)
  ready <- setup_player(place_free_setup(game)$state)$state
  expect_equal(guns(sandfront:::start_game(ready)), 0)
})

test_that("43.1, 43.22: German bombers keep to the Mediterranean and refit in groups", {
  game <- game_new(example_map(), turn = 30, air = TRUE, strict = FALSE) |>
    add_planes("He. 111", 26, "Sicily", "German", "KG 26")
  game$planes$refitted <- 0
  ready <- ready_planes(advance_to(game, "air maintenance"), "KG 26", roll = c(1, 6, 6))
  expect_equal(ready$planes$refitted, sum(sandfront:::refit_squadron(refit_groups(26)[1], "German", FALSE, 1),
                                          sandfront:::refit_squadron(refit_groups(26)[2], "German", FALSE, 6),
                                          sandfront:::refit_squadron(refit_groups(26)[3], "German", FALSE, 6)))
  field <- game
  field$planes$refitted <- 26
  field$planes$fuelled <- 26
  field$works <- dplyr::bind_rows(field$works, tibble::tibble(hex = "C2004", kind = "airfield", level = 6, max_level = 6, side = "axis"))
  field <- advance_to(field, "air assignment")
  expect_equal(case_of(fly_mission(field, "KG 26", "C2004", "transfer", count = 20, distance = 10)), "43.1")
  expect_equal(fly_mission(field, "KG 26", "C2004", "transfer", count = 6, distance = 10)$planes$count, c(20, 6))
})

test_that("55.27: mines laid from the air lower the port and can be swept", {
  game <- game_new(example_map(), strict = FALSE) |> mine_port("Tobruk", 2)
  full <- port_spec("Tobruk")$level
  expect_equal(game$ports$level[game$ports$port == "Tobruk"], full - 2)
  air <- game_new(example_map(), air = TRUE, strict = FALSE) |>
    add_planes("He. 111", 12, "C2009", "German", "KG 26") |>
    advance_to("air assignment") |>
    fly_mission("KG 26", "Tobruk", "mine", distance = 40) |>
    advance_to("air missions") |>
    lay_mines("KG 26", rolls = c(1, 6))
  expect_equal(air$ports$level[air$ports$port == "Tobruk"], full - 1)
  expect_equal(sandfront:::get_mark(air, "Tobruk", "mines"), 1)
})

test_that("27.74, 27.84: landed commandos fight for three stages without supplies", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Layforce", "Commonwealth", "C2003", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 3, "Italian")) |>
    advance_to("assault")
  expect_equal(case_of(close_assault(game, "Layforce", "C2004", attacker_roll = 33, defender_roll = 33)), "50.15")
  id <- game$units$unit_id[1]
  ashore <- sandfront:::set_mark(game, id, "landed", sandfront:::repair_stage_index(game), "game")
  expect_true(is.na(case_of(close_assault(ashore, "Layforce", "C2004", attacker_roll = 33, defender_roll = 33))))
  expect_equal(sandfront:::spend_water(ashore)$units$no_water[1], 0)
  expect_equal(sandfront:::spend_stores(ashore)$units$no_stores[1], 0)
  late <- sandfront:::set_mark(game, id, "landed", sandfront:::repair_stage_index(game) - 3, "game")
  expect_equal(sandfront:::spend_stores(late)$units$no_stores[1], 1)
})

test_that("23.12: an eliminated engineer unit is rebuilt, an infantry unit is not", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Sappers", "Commonwealth", "C2002", strength_of("m", 2, "Commonwealth"), category = "engineer") |>
    add_custom_unit("Foot", "Commonwealth", "C2002", strength_of("m", 2, "Commonwealth")) |>
    add_custom_unit("Drafts", "Commonwealth", "C2001", strength_of("m", 4, "Commonwealth"), category = "replacement", stacking = 0) |>
    edit_unit("Drafts", training = 3) |>
    advance_to("reorganization") |>
    surrender_units(c("Sappers", "Foot"), "axis")
  back <- absorb_replacements(game, "Sappers", "Drafts", 1)
  expect_true(back$units$active[1])
  expect_equal(back$units$hex[1], "C2001")
  expect_equal(case_of(absorb_replacements(game, "Foot", "Drafts", 1)), "19.62")
})
