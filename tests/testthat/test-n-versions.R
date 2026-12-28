test_that("the base version changes no reading and every version names known sources", {
  listed <- versions()
  expect_identical(listed$version[1], "spi-1979")
  expect_identical(listed$readings[1], 0L)
  expect_identical(version_rulings("spi-1979"), list())
  expect_true(all(unlist(strsplit(listed$sources, ", ")) %in% rule_sources$source))
  expect_error(version_rulings("house"), class = "unknown_version")
})

test_that("every reading of a version is held by its source and read by a function", {
  held <- dplyr::semi_join(version_readings, dplyr::filter(rule_holders, role == "decides"), by = c("flag", "reading", "source"))
  expect_identical(nrow(held), nrow(version_readings))
  expect_identical(versions()$played, versions()$readings)
})

test_that("a game of a version carries its readings and takes single rulings on top", {
  game <- game_new(version = "vassal-2.1.0")
  expect_identical(game$version, "vassal-2.1.0")
  expect_identical(rulings(game)$choice[rulings(game)$flag == "F130"], "B")
  expect_identical(rulings(set_rulings(game, F130 = "A"))$choice[rulings(game)$flag == "F130"], "A")
  expect_identical(rulings(game_new())$choice[rulings()$flag == "F130"], "A")
})

test_that("11.32 as the edition of 2021 reads it multiplies raw points", {
  expect_identical(actual_points(c(108, 65, 4)), c(11, 7, 0))
  local_rulings(game_new(version = "vassal-2.1.0"))
  expect_identical(actual_points(c(108, 65, 4)), c(1080, 650, 0))
  expect_gt(anti_armor_fire(8, roll = 35), 1)
})

test_that("the same seed plays differently under the Vassal version", {
  base <- simulate_game(stages = 2, seed = 4, logistics = FALSE, air = FALSE)
  other <- simulate_game(stages = 2, seed = 4, logistics = FALSE, air = FALSE, version = "vassal-2.1.0")
  expect_identical(base$settings$version, "spi-1979")
  expect_identical(other$settings$version, "vassal-2.1.0")
  expect_false(identical(base$settings$rules_hash, other$settings$rules_hash))
  shots <- \(run) grep("raw points on .* damage", run$game$log$text, value = TRUE)
  expect_false(identical(shots(base), shots(other)))
  alone <- simulate_game(stages = 2, seed = 4, logistics = FALSE, air = FALSE, rulings = list(F130 = "B"))
  expect_identical(shots(alone), shots(other))
  expect_false(identical(alone$settings$rules_hash, other$settings$rules_hash))
})

test_that("every cell of a version lies over a table that still holds the value of the print", {
  expect_true(all(version_overlays$version %in% rule_versions$version))
  expect_true(all(version_overlays$table %in% names(sandfront:::version_tables())))
  expect_identical(versions()$cells[versions()$version == "spi-1979"], 0L)
  for (version in unique(version_overlays$version)) {
    withr::local_options(sandfront.version = version)
    for (table in unique(version_overlays$table[version_overlays$version == version])) expect_no_error(sandfront:::tab(table))
  }
  stale <- dplyr::mutate(version_overlays[1, ], base_value = "0")
  expect_error(sandfront:::overlaid(sandfront:::version_tables()[[stale$table]], stale), class = "stale_overlay")
})

test_that("a game of the Vassal version sets up the Tripoli box with the flak points of the module", {
  flak <- \(state) sandfront:::get_mark(state, c("Tunis", "Gabes", "Tripoli", "Tripolitania"), "flak points")
  base <- scenario_game("Graziani's Offensive", air = TRUE)
  other <- scenario_game("Graziani's Offensive", air = TRUE, version = "vassal-2.1.0")
  expect_identical(flak(base), c(15, 10, 26, 10))
  expect_identical(flak(other), c(15, 10, 25, 10))
  expect_identical(sandfront:::tab("box_flak")$points, c(15, 10, 26, 10))
})

test_that("a game of the Vassal version starts Tobruk at level 5 in the Italian campaign, and a ruling on F69 goes on top", {
  tobruk <- \(state) state$ports$level[state$ports$port == "Tobruk"]
  expect_identical(tobruk(scenario_game("Graziani's Offensive")), 2)
  expect_identical(tobruk(scenario_game("Graziani's Offensive", version = "vassal-2.1.0")), 5)
  expect_identical(tobruk(scenario_game("Graziani's Offensive", version = "vassal-2.1.0", rulings = list(F69 = "A"))), 7)
  expect_identical(tobruk(scenario_game("The Race for Tobruk", version = "vassal-2.1.0")), 2)
})

test_that("a game of the Vassal version sets up the 2nd South African Division where the module has it", {
  home <- \(version) {
    game <- scenario_game("Operation Crusader", map = printed_map(), version = version)
    unique(game$units$hex[game$units$unit_id %in% scenario_setup("Operation Crusader")$units[[which(scenario_setup("Operation Crusader")$at %in% "C3532")]]])
  }
  expect_identical(home("spi-1979"), "C3532")
  expect_identical(home("vassal-2.1.0"), "C3522")
})

test_that("a game of the Vassal version brings seven units on in the stage of their piece on its game track", {
  dated <- \(game) {
    sandfront:::local_rulings(game)
    dates <- arrival_dates()
    row <- match(c("22nd Armored Bde HQ", "22nd Guards Bde HQ", "1st Free French Bde HQ", "5th Panzer Regt HQ", "I/5 Panzer Bn", "II/5 Panzer Bn",
                   "2nd Machinegewehr Bn", "102nd Anti-tank Regt"), dates$name)
    dates$arrives_turn[row] * 10 + dates$arrives_stage[row]
  }
  base <- game_new(example_map(), strict = FALSE)
  module <- game_new(example_map(), strict = FALSE, version = "vassal-2.1.0")
  expect_identical(dated(base), c(512, 203, 622, 221, 222, 242, 253, 431))
  expect_identical(dated(module), c(203, 213, 621, 212, 221, 222, 242, 431))
  expect_identical(dated(set_rulings(module, F90 = "B")), c(203, 203, 622, 212, 221, 222, 242, 451))
  landed <- \(version) {
    game <- game_new(example_map(), turn = 21, stage = 2, strict = FALSE, version = version)
    game$clock$step <- which(sequence_of_play(FALSE, FALSE)$key == "arrival" & sequence_of_play(FALSE, FALSE)$stage == 2)[1]
    "5th Panzer Regt HQ" %in% arrive(game)$units$name
  }
  expect_identical(c(landed("spi-1979"), landed("vassal-2.1.0")), c(FALSE, TRUE))
})

test_that("a game of the Vassal version gives six units the stacking points of the module's counters", {
  ids <- c(650, 722, 917, 1020, 421, 142)
  points <- \(version) {
    game <- add_units(game_new(example_map(), strict = FALSE, version = version), ids, "C2002")
    game$units$stacking[match(ids, game$units$unit_id)]
  }
  expect_identical(points("spi-1979"), c(3, 1, 2, 2, 2, 3))
  expect_identical(points("vassal-2.1.0"), c(5, 0, 3, 3, 3, 2))
})
