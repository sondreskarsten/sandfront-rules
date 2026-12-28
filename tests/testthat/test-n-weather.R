small_game <- function() game_new(example_map(), strict = FALSE)

storm_over_e <- function(kind = "sandstorm") list(kind = kind, sections = c("D", "E"))

test_that("29.41, 29.46: a sandstorm spares the delta and the sea in every rule that asks for the weather", {
  game <- game_new(printed_map(), strict = FALSE)
  game$weather <- storm_over_e()
  expect_equal(weather_over(game, c("E0126", "E3211", "Deversoir", "Ismailia", "Abu Seier", "Malta", "Crete")),
               c("normal", "sandstorm", "sandstorm", "sandstorm", "sandstorm", "normal", "normal"))
  game$weather <- storm_over_e("rainstorm")
  expect_equal(weather_over(game, c("E0126", "E3211", "C2003")), c("rainstorm", "rainstorm", "normal"))
})

test_that("29.58: vehicles neither enter nor leave the delta off the roads in a rainstorm", {
  expect_false(step_cost("clear", leaving = "delta", weather = "rainstorm")$allowed)
  expect_equal(step_cost("clear", leaving = "delta", weather = "rainstorm")$case, "29.58")
  expect_true(step_cost("clear", route = "road", leaving = "delta", weather = "rainstorm")$allowed)
  expect_true(step_cost("clear", route = "railroad", leaving = "delta", weather = "rainstorm")$allowed)
  expect_true(step_cost("clear", mover = "foot", leaving = "delta", weather = "rainstorm")$allowed)
  expect_true(step_cost("clear", leaving = "delta", weather = "sandstorm")$allowed)
})

test_that("8.31, 8.37: a bridge frees men on foot from the river, a railroad cancels no other hexside", {
  expect_equal(step_cost("delta", "major river", "road", "foot")$cp, 1)
  expect_equal(step_cost("delta", "major river", "railroad", "foot")$cp, 2)
  expect_equal(step_cost("delta", "major river", "none", "foot")$cp, 10)
  expect_equal(step_cost("swamp", "minor river", "railroad", "motorized")$cp, 6.5)
  expect_equal(step_cost("swamp", "minor river", "railroad", "motorized")$breakdown, 1.5)
})

test_that("29.56, 8.31: no hex costs less than half a point, in rain either", {
  expect_equal(step_cost("major city", route = "road", weather = "rainstorm")$cp, 0.5)
  expect_equal(step_cost("major city", route = "track")$cp, 0.5)
})

test_that("21.37, 29.45: only the points of the phase decide the sandstorm shift", {
  game <- small_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2301", strength_of("Stuart M3", 10))
  game$weather <- list(kind = "sandstorm", sections = "C")
  moved <- move_unit(game, "Tanks", c("C2302", "C2303"))
  expect_equal(get_mark(moved, 10001, "storm cp"), get_mark(moved, 10001, "phase cp"))
  moved$weather$sections <- "A"
  again <- move_unit(moved, "Tanks", "C2304")
  expect_gt(get_mark(again, 10001, "phase cp"), get_mark(again, 10001, "storm cp"))
  steps <- sequence_of_play(again$options$logistics, again$options$air)
  again$clock$step <- which(steps$key == "movement" & steps$player == "B")[1]
  third <- note_storm(again, 10001, c("C2304", "C2305"), tibble::tibble(cp = 2, breakdown = 4))
  expect_equal(c(get_mark(third, 10001, "phase cp"), get_mark(third, 10001, "storm cp")), c(2, 0))
})

test_that("29.42, 29.54: no dump is built in a storm", {
  game <- small_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2301", strength_of("m", 6, "Commonwealth"), category = "infantry")
  expect_gt(nrow(build_dump(game, "Foot")$supplies), 0)
  for (kind in c("sandstorm", "rainstorm")) {
    game$weather <- list(kind = kind, sections = "C")
    expect_error(build_dump(game, "Foot"), class = "rule_violation")
  }
})

test_that("24.22: a stage does not count when the storm lies on the hex that is worked on", {
  game <- small_game() |>
    add_custom_unit("RE", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 1), category = "engineer")
  game$projects <- tibble::tibble(project = "road", hex = "C2004", side = "commonwealth", units = list(10001), done = 0, needed = 3)
  expect_equal(progress_construction(game)$projects$done, 1)
  game$weather <- list(kind = "sandstorm", sections = "C")
  expect_equal(progress_construction(game)$projects$done, 0)
})
