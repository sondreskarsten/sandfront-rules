test_that("29.1: a roll of 53 in summer is hot weather", {
  summer <- date_turn(1941, 7, 1)
  expect_equal(turn_season(summer), "summer")
  expect_equal(weather_roll(summer, roll = 53)$kind, "hot")
})

test_that("29.1: seasons start in the third week of March, June, September and December", {
  expect_equal(turn_season(date_turn(1941, 3, 4)), "spring")
  expect_equal(turn_season(date_turn(1941, 6, 2)), "spring")
  expect_equal(turn_season(date_turn(1941, 6, 4)), "summer")
  expect_equal(turn_season(date_turn(1941, 9, 2)), "summer")
  expect_equal(turn_season(1), "fall")
  expect_equal(turn_season(date_turn(1941, 12, 2)), "fall")
  expect_equal(turn_season(date_turn(1941, 12, 3)), "winter")
  expect_equal(turn_season(date_turn(1942, 3, 2)), "winter")
})

test_that("29.1: spring runs to the second week of June in the rule and in its erratum", {
  seasons <- rules$params[[which(rules$id == "29.1")]]$seasons
  expect_equal(unlist(seasons$spring), c("March III", "June II"))
  expect_equal(seasons$spring, errata$params[[which(errata$id == "29.1")]]$spring)
  expect_equal(turn_season(date_turn(1941, 6, 2:3)), c("spring", "summer"))
})

test_that("29.61, 29.7: chart cells", {
  cells <- dplyr::filter(chart_results, chart == "29.61")
  expect_equal(cells$result[cells$part == "winter" & cells$low == 53], "rainstorm")
  expect_equal(chart_result("29.61", "spring", 1, 56), "sandstorm")
  expect_equal(chart_result("29.61", "fall", 1, 35), "normal")
  expect_equal(charts[["29.7"]]$rows[[6]][[2]], "B,C,D")
  expect_equal(weather_roll(5, roll = 58, location = 3)$sections, c("D", "E"))
})

test_that("29.1, 29.31, 29.41, 29.51: where the weather is", {
  storm <- list(kind = "sandstorm", sections = c("D", "E"))
  expect_equal(weather_at(storm, c("C4807", "D3714", "Tripoli", "Malta")), c("normal", "sandstorm", "normal", "normal"))
  expect_equal(weather_at(storm, "E1829", "delta"), "normal")
  expect_equal(weather_at(storm, "Deversoir"), "sandstorm")
  hot <- weather_roll(date_turn(1941, 7, 1), roll = 53)
  expect_equal(hot$sections, LETTERS[1:5])
  expect_equal(weather_at(hot, c("A2109", "E1829")), c("hot", "hot"))
})

test_that("29.2 to 29.58: effects of the weather", {
  expect_equal(unlist(weather_effects("normal")[c("movement_multiplier", "breakdown_shift", "water_multiplier", "evaporation")]),
               c(1, 0, 1, 0), ignore_attr = TRUE)
  hot <- weather_effects("hot")
  expect_equal(c(hot$construction_water, hot$breakdown_shift, hot$water_multiplier, hot$evaporation), c(10, 1, 2, 0.05))
  sand <- weather_effects("sandstorm")
  expect_false(sand$construction)
  expect_false(sand$flying)
  expect_equal(sand$movement_multiplier, 2)
  expect_equal(sand$storm_breakdown_share, 0.5)
  expect_true(sand$grounded_planes_at_risk)
  rain <- weather_effects("rainstorm")
  expect_false(rain$flying)
  expect_false(rain$construction)
  expect_true(rain$wells_refill)
  expect_false(rain$wadi_water)
  expect_true(rain$roads_as_tracks)
  expect_true(rain$rivers_need_bridge && rain$delta_needs_road && rain$wadis_need_road)
})

test_that("29.46, 29.52: a rainstorm reaches the sea, a sandstorm does not", {
  expect_true(storm_at_sea("rainstorm"))
  expect_false(storm_at_sea("sandstorm"))
})

test_that("29.34: hot weather takes 5% of fuel and water, not from wells or tanks", {
  expect_equal(hot_weather_loss(200, "dump"), 10)
  expect_equal(hot_weather_loss(200, "truck"), 10)
  expect_equal(hot_weather_loss(200, "well"), 0)
  expect_equal(hot_weather_loss(200, "in use"), 0)
  expect_equal(hot_weather_loss(200, "dump", "normal"), 0)
})

test_that("29.33, 29.45: breakdown shifts for heat and sandstorms", {
  expect_equal(breakdown_shift(0, "hot"), 1)
  expect_equal(breakdown_shift(0, "sandstorm", 0.5, 0.5), 1)
  expect_equal(breakdown_shift(0, "sandstorm", 0.4, 0.4), 0)
})

test_that("29.0: the weather is set when the weather step is reached", {
  game <- game_new(example_map(), turn = date_turn(1941, 7, 1)) |> advance_to("weather")
  expect_true("29.6" %in% game$log$case)
  expect_true(game$weather$kind %in% c("normal", "hot", "sandstorm"))
})
