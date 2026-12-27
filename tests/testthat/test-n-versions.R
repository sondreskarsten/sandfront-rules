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
  expect_identical(simulate_game(stages = 2, seed = 4, logistics = FALSE, air = FALSE, rulings = list(F130 = "B"))$settings$rules_hash, other$settings$rules_hash)
})
