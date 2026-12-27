test_that("4.44: the aircraft chart holds the corrections of the 1979 errata", {
  expect_equal(plane_spec("Gladiator Mk. II")$fuel, 1)
  expect_equal(plane_spec("Cant Z. 506B Airone/35")$range, 110)
  expect_false(mission_capable("Bf. 109E", "strafe and bomb"))
  expect_false(mission_capable("Bf. 109E", "bomb"))
  expect_true(mission_capable("Bf. 109E", "strafe"))
  expect_equal(plane_maneuver("Bf. 110"), 30)
  expect_equal(plane_maneuver("Bf. 110", night = TRUE), 32)
  expect_false(anyNA(aircraft$range))
  expect_false(anyNA(aircraft$fuel))
})

test_that("4.43, 4.45: the unit sheets hold the corrections of the 1979 errata", {
  sheet <- function(name) order_of_battle[order_of_battle$name == name, ]
  expect_equal(sheet("42nd Royal Tank Regt")$weapons[[1]]$count, 10)
  trucks <- filter(reinforcements, .data$turn == 28, .data$stage == 2, .data$action == "arrive", .data$side == "commonwealth")$trucks[[1]]
  expect_equal(trucks$medium, 4)
  expect_equal(sheet("1st Buffs")$parent, "Matruh Garrison HQ")
  expect_equal(sheet("1st Hampshire")$parent, "Matruh Garrison HQ")
  expect_true(sheet("1st Company, Fr Mtr Marine")$deployed)
  expect_true(is.na(sheet("1st Company, Fr Mtr Marine")$arrives_turn))
  expect_equal(sheet("362 Artillery Bty")$id_code, "x")
})

test_that("every correction that the raw files hold beside a printed value is read by the build", {
  folder <- test_path("..", "..", "data-raw", "json")
  skip_if_not(dir.exists(folder))
  marks <- function(x, inside = "") {
    if (!is.list(x)) return(character())
    named <- names(x) %||% rep("", length(x))
    fields <- unlist(map(which(named %in% c("erratum", "errata_1979") & map_lgl(x, \(value) is.list(value) && !is.null(names(value)))), \(i) paste(named[i], names(x[[i]]))))
    c(fields, unlist(map(unname(x), marks)))
  }
  found <- map(set_names(c("aircraft.json", "units.json", "unit_types.json", "weapons.json", "reinforcements.json", "scenarios.json", "tables_01.json", "log_sheets.json", "locations.json")),
               \(file) sort(unique(marks(jsonlite::fromJSON(file.path(folder, file), simplifyVector = FALSE)))))
  expect_equal(compact(found), list(
    `aircraft.json` = c("erratum fuel", "erratum maneuver_day", "erratum maneuver_night", "erratum note", "erratum range", "erratum remove_mission"),
    `units.json` = c("errata_1979 arrives", "errata_1979 assigned_to")
  ))
})

test_that("22.61, 22.7: the tank delivery and recovery squadrons are in the games", {
  squads <- function(game) {
    here <- game$units[game$units$category == "tank recovery", ]
    set_names(here$hex, here$name)
  }
  expect_length(squads(scenario_game("The Italian Campaign", printed_map())), 0)
  expect_equal(squads(scenario_game("The Race for Tobruk", printed_map())), c(`Tank Recovery Squadron` = "Tripoli"))
  expect_equal(squads(scenario_game("Short campaign", printed_map())), c(`Tank Recovery Squadron` = "Tripoli"))
  for (name in c("Operation Crusader", "The Last Chance")) {
    found <- squads(scenario_game(name, printed_map()))
    expect_equal(found[["Tank Recovery Squadron"]], "A4827")
    expect_true(all(found[paste("Tank Delivery Squadron", LETTERS[1:3])] %in% sandfront:::hexes_of("Cairo")))
  }
  landed <- arrive(advance_to(game_new(example_map(), turn = 29, stage = 2, strict = FALSE), "arrival"))
  expect_equal(unname(squads(landed)), rep("E1730", 3))
  expect_length(squads(arrive(landed)), 3)
  expect_equal(unname(squads(arrive(advance_to(game_new(example_map(), turn = 24, stage = 3, strict = FALSE), "arrival")))), "Tripoli")
})

test_that("63.3, 63.33: the Commonwealth places two airfields before El Alamein, Dekheila has one ground support unit, Wadi Natrun a landing strip", {
  skip_on_cran()
  game <- scenario_game("The Last Chance", air = TRUE)
  expect_identical(game$setup_crews[["Commonwealth"]], 37)
  expect_identical(game$setup_pools$real[game$setup_pools$case %in% "63.33" & game$setup_pools$kind %in% "airfield"], 2)
  expect_identical(game$works$kind[game$works$hex %in% hex_id("E2418")], "landing strip")
})

test_that("49.4: tanks without fuel do not assault, and tanks without fuel in defence give the attacker two columns", {
  battle <- function(axis_fuel, fuel) {
    game <- game_new(example_map(), turn = 50, logistics = TRUE, strict = FALSE) |>
      add_custom_unit("Pz", "German", "C2004", strength_of("Pz III H", 8)) |>
      add_custom_unit("Foot", "German", "C2004", strength_of("m", 8, "German")) |>
      add_custom_unit("RTR", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 6)) |>
      add_dump("C2004", "axis", ammunition = 500, fuel = axis_fuel, stores = 50, water = 50) |>
      add_dump("C2003", "commonwealth", ammunition = 500, fuel = fuel, stores = 50, water = 50)
    game$weather <- list(kind = "normal", sections = LETTERS[1:5])
    game
  }
  refused <- expect_error(close_assault(battle(0, 50), "Pz", "C2003"), class = "rule_violation")
  expect_equal(refused$case, "49.4")
  steps <- function(fuel) {
    done <- close_assault(battle(50, fuel), c("Pz", "Foot"), "C2003", attacker_roll = 33, defender_roll = 33, morale_rolls = c(33, 33))
    paste(done$log$text, collapse = " ")
  }
  expect_false(identical(steps(0), steps(50)))
  expect_no_error(close_assault(battle(0, 50), "Foot", "C2003", attacker_roll = 33, defender_roll = 33, morale_rolls = c(33, 33)))
})

test_that("Map erratum: hexside D2228/D2328 is an escarpment, and D2328 is the upper hex as on both sides of it", {
  expect_equal(hexside(printed_map(), "D2328", "D2228")$feature, hexside(printed_map(), "D2328", "D2227")$feature)
  expect_true(any(str_detect(hexside(printed_map(), "D2328", "D2228")$feature, "escarpment")))
})

test_that("3.36, 3.4: strengths in parentheses defend a lone headquarters and do not attack beside a unit with plain strengths", {
  staff <- strength_of("b", 1, "Italian")
  expect_true(staff$close_assault_defense_paren)
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Staff", "Italian", "C2005", staff, category = "headquarters") |>
    add_custom_unit("Clerks", "Italian", "C2007", category = "headquarters") |>
    add_custom_unit("Brigade", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 6), stacking = 3)
  game$clock$player_a <- "commonwealth"
  near <- move_unit(game, "Brigade", "C2004")
  expect_true(near$units$active[near$units$name == "Staff"])
  gunless <- game
  gunless$strength$close_assault_defense[gunless$strength$model == "b"] <- 0
  gone <- move_unit(gunless, "Brigade", "C2004")
  expect_false(gone$units$active[gone$units$name == "Staff"])
  paren <- strength_of("m", 3, "Italian")
  paren$close_assault_attack_paren <- TRUE
  beside <- add_custom_unit(game, "Soft", "Italian", "C2103", paren)
  expect_false(sandfront:::plain_rating(beside, "C2103", "axis", "close_assault_attack"))
  beside <- add_custom_unit(beside, "Foot", "Italian", "C2103", strength_of("m", 3, "Italian"))
  expect_true(sandfront:::plain_rating(beside, "C2103", "axis", "close_assault_attack"))
})

test_that("30.55, 30.57: a barraged unit goes by sea, and troops need room in a port that took in supplies", {
  game <- game_new(printed_map(), turn = 40, logistics = TRUE, strict = FALSE) |>
    set_port("Tobruk", 5) |>
    add_custom_unit("Foot", "Commonwealth", "E3613", strength_of("m", 5, "Commonwealth"), stacking = 1)
  game$clock$player_a <- "commonwealth"
  id <- game$units$unit_id[game$units$name == "Foot"]
  tired <- sandfront:::set_units(game, id, cp_spent = 3)
  expect_error(move_by_sea(tired, "Foot"), class = "rule_violation")
  barraged <- sandfront:::set_mark(tired, id, "barraged cp", 3, "stage")
  expect_equal(move_by_sea(barraged, "Foot")$units$hex, "C4807")
  room <- port_capacity("Tobruk", 5)$tons
  full <- expect_error(move_by_sea(sandfront:::set_mark(game, "Tobruk", "tons in", room, "stage"), "Foot"), class = "rule_violation")
  expect_equal(full$case, "30.57")
  expect_false(sea_transfer_allowed("Alexandria", "Tobruk", 3, 5, 5, tons = room) && !sea_transfer_allowed("Alexandria", "Tobruk", 3, 5, 5))
})

test_that("23.11: engineers enter an enemy zone of control where a friendly unit stands", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Sappers", "Commonwealth", "C2003", category = "engineer") |>
    add_custom_unit("Pz", "German", "C2005", strength_of("Pz III H", 8), stacking = 3)
  expect_error(move_unit(game, "Sappers", "C2004"), class = "rule_violation")
  held <- add_custom_unit(game, "Staff", "Commonwealth", "C2004", category = "headquarters")
  expect_equal(move_unit(held, "Sappers", "C2004")$units$hex[1], "C2004")
})

test_that("3.4, key of chart 4.46: a unit without ammunition stops a rating in parentheses unless ruling F216 is B", {
  paren <- strength_of("m", 3, "Italian")
  paren$close_assault_attack_paren <- TRUE
  game <- game_new(example_map(), turn = 50, logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Soft", "Italian", "C2103", paren) |>
    add_custom_unit("Foot", "Italian", "C2103", strength_of("m", 3, "Italian"))
  plain <- \(state) {
    sandfront:::local_rulings(state)
    sandfront:::plain_rating(state, "C2103", "axis", "close_assault_attack")
  }
  expect_true(plain(game))
  expect_false(plain(set_rulings(game, F216 = "B")))
  stocked <- add_dump(game, "C2103", "axis", ammunition = 10)
  expect_true(plain(set_rulings(stocked, F216 = "B")))
  expect_false(plain(set_rulings(edit_unit(stocked, "Foot", category = "replacement"), F216 = "B")))
})
