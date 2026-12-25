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
