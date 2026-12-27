test_that("a function that takes a game plays by the rulings of the game and no others", {
  ruled <- function(state) {
    sandfront:::local_rulings(state)
    ruling("F16")
  }
  game <- game_new()
  base <- ruled(game)
  other <- setdiff(c("A", "B"), base)
  withr::local_options(sandfront.rulings = rlang::set_names(list(other), "F16"))
  expect_identical(ruling("F16"), other)
  expect_identical(ruled(game), base)
  expect_identical(ruled(set_rulings(game, F16 = other)), other)
  expect_identical(ruling("F16"), other)
})

test_that("a scenario is set up by the rulings it is given and records them", {
  game <- scenario_game("Graziani's Offensive", rulings = list(F16 = "B"))
  expect_identical(game$rulings, list(F16 = "B"))
  expect_identical(scenario_game("Graziani's Offensive")$rulings, list())
})

test_that("a simulated game stops on rulings that no game records", {
  withr::local_options(sandfront.rulings = list(F16 = "B"))
  expect_error(simulate_game(stages = 1), class = "ambient_rulings")
})

test_that("a simulated game records the choice at every point and a hash of them", {
  skip_on_cran()
  base <- simulate_game(stages = 1, seed = 1)
  other <- simulate_game(stages = 1, seed = 1, rulings = list(F16 = "B"))
  expect_setequal(names(base$settings$rulings), rulings()$flag)
  expect_identical(base$settings$rulings[["F16"]], "A")
  expect_identical(other$settings$rulings[["F16"]], "B")
  expect_identical(other$game$rulings, list(F16 = "B"))
  expect_false(identical(base$settings$rules_hash, other$settings$rules_hash))
  expect_identical(base$settings$rules_hash, simulate_game(stages = 1, seed = 2)$settings$rules_hash)
  expect_identical(sandfront:::rules_hash(c(F2 = "B", F1 = "A")), sandfront:::rules_hash(c(F1 = "A", F2 = "B")))
})
