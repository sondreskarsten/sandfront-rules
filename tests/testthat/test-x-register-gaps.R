air_game <- function(...) game_new(example_map(), air = TRUE, strict = FALSE, ...)
case_of <- function(expr) tryCatch({ expr; "allowed" }, rule_violation = function(e) e$case)

test_that("45.16, 45.18, 45.32: the escort of an intercepted mission fights first and the larger side attacks", {
  raid <- function(escort) {
    air_game() |>
      add_planes("Ju. 87B", 3, "C2009", "German", "StG") |>
      add_planes("Bf. 109E", escort, "C2009", "German", "JG") |>
      add_planes("Hurricane Mk. I", 3, "C2002", squadron = "33 Sqn") |>
      fly_mission("33 Sqn", "C2006", "CAP-O") |>
      fly_mission("StG", "C2003", "bomb") |>
      fly_mission("JG", "C2003", "CAP-D")
  }
  path <- sprintf("C20%02d", 9:3)
  count <- function(game, name) sum(game$planes$count[game$planes$squadron == name])
  few <- intercept_mission(raid(1), "33 Sqn", "StG", path = path, rolls = rep(66, 30))
  fights <- game_log(few)$text[game_log(few)$case == "45.5"]
  expect_length(fights, 2)
  expect_match(fights[1], "33 Sqn loses 0 and JG 0")
  expect_match(fights[2], "33 Sqn loses 0 and StG 0")
  many <- intercept_mission(raid(6), "33 Sqn", "StG", path = path, rolls = rep(66, 30))
  expect_match(game_log(many)$text[game_log(many)$case == "45.5"], "^JG loses 0 and 33 Sqn 0")
  expect_equal(count(many, "StG"), 3)
  expect_no_error(intercept_mission(raid(6), "33 Sqn", "JG", path = path, rolls = rep(66, 30)))
})

test_that("22.31, 8.84, 8.89: the Axis tows vehicles from A2802 to the Tripoli box in six stages and repairs them there", {
  game <- game_new(printed_map(), logistics = TRUE, strict = FALSE)
  game$vehicles <- tibble::tibble(hex = "A2802", nation = "German", model = "Pz III H", status = "broken down", toe = 4, towed_stage = FALSE, towed_phase = FALSE)
  for (i in 1:6) {
    game <- tow_vehicles(game, game$vehicles$hex, "Pz III H", "Tripoli", side = "axis")
    if (i < 6) expect_equal(game$vehicles$hex, paste("in tow to Tripoli, stage", i, "of 6"))
    expect_equal(case_of(tow_vehicles(game, game$vehicles$hex, "Pz III H", "Tripoli", side = "axis")), "21.63")
    game$vehicles$towed_phase <- FALSE
    game$vehicles$towed_stage <- FALSE
  }
  expect_equal(game$vehicles$hex, "Tripoli")
  game <- add_dump(game, "Tripoli", "axis", fuel = 10, stores = 10)
  mended <- repair_vehicles(game, "Tripoli", "Pz III H", place = "major", side = "axis", roll = 1)
  expect_true("22.8" %in% game_log(mended)$case)
  game$vehicles$hex <- "A2703"
  expect_equal(case_of(tow_vehicles(game, "A2703", "Pz III H", "Tripoli", side = "axis")), "8.85")
  game$vehicles <- dplyr::mutate(game$vehicles, hex = "A2802", nation = "Commonwealth", model = "Matilda Mk.II")
  expect_equal(case_of(tow_vehicles(game, "A2802", "Matilda Mk.II", "Tripoli")), "8.82")
  other <- set_rulings(game, F214 = "B")
  other$vehicles <- dplyr::mutate(other$vehicles, nation = "German", model = "Pz III H")
  expect_equal(case_of(tow_vehicles(other, "A2802", "Pz III H", "Tripoli", side = "axis")), "21.63")
})
