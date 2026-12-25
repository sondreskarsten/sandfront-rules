violation_of <- function(code) tryCatch({ code; NA_character_ }, rule_violation = function(cnd) cnd$case)

men_of <- function(game) sum(game$strength$toe[game$strength$unit_id %in% game$units$unit_id[game$units$category == "replacement"]])

test_that("60.37, 61.44: the convoys a scenario starts with are planned before play", {
  italian <- scenario_game("Graziani's Offensive", logistics = TRUE)
  planned <- italian |> roll_convoy_tonnage(roll = 3) |> plan_convoy(2, stores = 5000) |> roll_convoy_tonnage(roll = 3, turn = 2) |> plan_convoy(3, stores = 1000, turn = 2)
  expect_equal(planned$convoys$turn, c(1, 2))
  expect_equal(violation_of(plan_convoy(italian, 2, stores = 10, turn = 3)), "56.21")
  rommel <- scenario_game("The Race for Tobruk", logistics = TRUE)
  expect_equal(violation_of(plan_convoy(rommel, 2, stores = 10, turn = 26)), "56.21")
  expect_equal(plan_convoy(rommel, 2, stores = 10)$convoys$turn, 27)
  expect_equal(plan_convoy(rommel, 2, stores = 10, turn = 28)$convoys$turn, 28)
  expect_equal(plan_convoy(scenario_game("Operation Crusader", logistics = TRUE), 2, stores = 10)$convoys$turn, 58)
})

test_that("60.37: the simulated player plans the first convoys and they land", {
  set.seed(4)
  ready <- setup_player(scenario_game("Graziani's Offensive", printed_map(), logistics = TRUE))
  expect_setequal(unique(ready$state$convoys$turn), 1:2)
  expect_true(all(is.na(ready$tally$case[ready$tally$action %in% c("roll_convoy_tonnage", "plan_convoy")])))
  begun <- advance_to(ready$state, "convoy schedule")
  expect_equal(violation_of(plan_convoy(begun, 2, stores = 10, turn = 1)), "56.21")
  before <- stock(begun, "Tripoli", "axis")$fuel
  expect_gt(stock(advance(advance_to(begun, "arrival")), "Tripoli", "axis")$fuel, before)
})

test_that("56.22, 20.61: cargo and replacement points are not negative", {
  game <- game_new(example_map(), turn = 40, logistics = TRUE, strict = FALSE)
  expect_equal(violation_of(plan_convoy(game, 2, stores = -20000)), "56.22")
  expect_equal(violation_of(plan_replacements(game, "German", "Infantry", -5)), "20.61")
  expect_equal(violation_of(plan_replacements(game, "German", "Infantry", 0)), "20.61")
})

test_that("56.24, 20.66: truck replacement points take 45, 80 and 150 tons", {
  game <- game_new(example_map(), turn = 53, logistics = TRUE, strict = FALSE) |>
    plan_replacements("trucks", "Light", 10) |>
    plan_replacements("trucks", "Medium", 50) |>
    plan_replacements("trucks", "Heavy", 8) |>
    plan_replacements("German", "Infantry", 12)
  expect_equal(sandfront:::convoy_replacement_tons(game, 55), 450 + 4000 + 1200 + 360)
})

test_that("56.25 (erratum): the tonnage of a lane goes to several stages, and each part takes its losses", {
  game <- game_new(example_map(), turn = 40, logistics = TRUE, air = TRUE, strict = FALSE) |>
    plan_convoy(2, stores = 1000, stage = 1) |>
    plan_convoy(2, stores = 500, stage = 3)
  while (game$clock$turn < 41) game <- advance(game)
  game <- sail_convoys(game, 2, percent = 20) |> advance_to("arrival")
  expect_equal(stock(game, "Tripoli", "axis")$stores, 800)
  expect_equal(game$convoys$arrived, c(TRUE, FALSE))
  repeat {
    game <- advance(game)
    if (sandfront:::current_step(game)$key == "arrival" && sandfront:::current_step(game)$stage == 3) break
  }
  expect_equal(stock(game, "Tripoli", "axis")$stores, 1200)
})

test_that("55.3 (erratum): at shipping rate G Tripoli takes what is over the capacity of the ports", {
  game <- game_new(example_map(), turn = 103, logistics = TRUE, air = TRUE, strict = FALSE)
  expect_equal(plan_convoy(game, 2, stores = 50000)$convoys$tons, 50000)
  expect_equal(violation_of(plan_convoy(game, 3, stores = 40000)), "56.27")
  sent <- plan_convoy(game, 3, stores = 40000, overflow = TRUE)
  sent$clock$turn <- 104
  landed <- sandfront:::land_convoys(sent)
  expect_equal(stock(landed, "Tripoli", "axis")$stores + stock(landed, "A4827", "axis")$stores, 40000)
  expect_true(landed$convoys$arrived)
})

test_that("51.23: half rations are judged by all units in the hex and stop when the stores go round", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("One", "German", "C1903", strength_of("m", 6, "German")) |>
    add_custom_unit("Two", "German", "C1903", strength_of("m", 6, "German")) |>
    add_dump("C1903", "axis", stores = 36)
  one <- set_half_rations(game, "One")
  expect_equal(violation_of(set_half_rations(one, "Two")), "51.23")
  after <- sandfront:::spend_stores(one)
  expect_equal(after$units$no_stores, c(0, 0))
  expect_equal(stock(after, "C1903", "axis")$stores, 0)
  exact <- add_dump(game, "C1903", "axis", stores = 12)
  expect_equal(violation_of(set_half_rations(exact, "One")), "51.23")
  expect_equal(sandfront:::random_orders$set_half_rations(exact, "axis"), list())
  expect_gt(length(sandfront:::random_orders$set_half_rations(game, "axis")), 0)
})

test_that("48.0, 52.6: the pasta water is issued before fuel and water are reduced", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Fanti", "Italian", "C1903", strength_of("m", 6, "Italian")) |>
    add_dump("C1903", "axis", stores = 100, water = 35)
  expect_equal(stock(sandfront:::spend_stores(game), "C1903", "axis")$water, 32)
})

test_that("29.34: a hot stage spares the fuel in the tanks and takes that of dumps", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Pz", "German", "C1903", strength_of("Pz III H", 5))
  full <- game |> add_dump("C1903", "axis", fuel = 1000) |> fill_tanks("Pz")
  tanks <- \(x) sum(x$supplies$fuel[x$supplies$kind == "load"])
  dump <- \(x) sum(x$supplies$fuel[x$supplies$kind == "dump"])
  hot <- sandfront:::start_weather(full, c(66, 1))
  if (hot$weather$kind != "hot") {
    full$clock$turn <- date_turn(1941, 7, 1)
    hot <- purrr::detect(purrr::map(c(11:16, 21:26, 31:36, 41:46, 51:56, 61:66), \(r) sandfront:::start_weather(full, c(r, 1))), \(g) g$weather$kind == "hot")
  }
  expect_gt(tanks(full), 0)
  expect_equal(tanks(hot), tanks(full))
  expect_equal(dump(hot), floor(dump(full)) - floor(dump(full) * 0.05))
})

test_that("55.3, 20.45, 30.57 (erratum): replacement points land at the port of their lane, use its stacking and cut its tonnage", {
  sail <- function(points, port = 3) {
    game <- game_new(example_map(), turn = 53, logistics = TRUE, air = TRUE, strict = FALSE)
    for (n in points) game <- plan_replacements(game, "German", "Infantry", n)
    game$clock$turn <- 54
    game <- plan_convoy(game, port, stores = 5000, limit = 21000, replacements = TRUE)
    game$clock$turn <- 55
    game
  }
  landed <- arrive(advance_to(sail(5), "arrival"))
  expect_equal(stock(landed, "A4827", "axis")$stores, 2250)
  men <- dplyr::filter(landed$units, category == "replacement")
  expect_equal(men$hex, "A4827")
  expect_true(landed$pool$arrived)
  crowded <- advance_to(sail(12), "arrival")
  expect_equal(stock(crowded, "A4827", "axis")$stores, 2000)
  first <- arrive(crowded)
  expect_equal(men_of(first), 10)
  expect_false(first$pool$arrived)
  first <- advance_to(advance(first), "arrival")
  expect_equal(stock(first, "A4827", "axis")$stores, 4400)
  second <- arrive(first)
  expect_equal(men_of(second), 12)
  expect_true(second$pool$arrived)
})

test_that("20.64, 41.67: points in a bombed convoy land after their losses, in Tripoli as in any port", {
  game <- game_new(example_map(), turn = 53, logistics = TRUE, air = TRUE, strict = FALSE) |>
    plan_replacements("German", "Infantry", 10) |>
    plan_replacements("trucks", "Medium", 20)
  game$clock$turn <- 54
  game <- plan_convoy(game, 2, stores = 100, limit = 21000, replacements = TRUE)
  game$clock$turn <- 55
  landed <- sail_convoys(game, 2, percent = 20) |> advance_to("arrival") |> arrive()
  expect_equal(men_of(landed), 8)
  expect_equal(sum(landed$units$medium), 16)
  expect_true(all(landed$pool$arrived))
})
