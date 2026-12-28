case_of <- function(expr) expect_error(expr, class = "rule_violation")$case
arrival <- function(turn, stage, ...) {
  game <- game_new(example_map(), turn = turn, stage = stage, strict = FALSE, ...)
  steps <- sequence_of_play(game$options$logistics, game$options$air)
  game$clock$step <- which(steps$key == "arrival" & steps$stage == stage)[1]
  game
}
trucks_in <- function(game) colSums(game$units[game$units$active, c("light", "medium", "heavy")])

test_that("4.43: the truck points of the reinforcement track arrive with their units, once", {
  before <- add_units(arrival(5, 1, logistics = TRUE, air = TRUE), arrival_dates()$unit_id[arrival_dates()$arrives_turn == 5 & arrival_dates()$arrives_stage == 1], "E1730")
  own <- trucks_in(before)
  landed <- arrive(arrival(5, 1, logistics = TRUE, air = TRUE))
  expect_equal(unname(trucks_in(landed) - own), c(5, 20, 0))
  expect_equal(trucks_in(arrive(landed)), trucks_in(landed))
})

test_that("4.43: German trucks without units stand alone in Tripoli", {
  landed <- arrive(arrival(27, 3, air = TRUE))
  alone <- landed$units[landed$units$category == "truck" & landed$units$nation == "German", ]
  expect_equal(alone$medium, 40)
  expect_equal(alone$hex, "Tripoli")
})

test_that("20.14: the Tiger convoy brings 47 tank points to Alexandria", {
  landed <- arrive(arrival(32, 3))
  tanks <- landed$units$unit_id[landed$units$category == "replacement"]
  rows <- landed$strength[landed$strength$unit_id %in% tanks, ]
  expect_equal(sum(rows$toe), 47)
  expect_false(anyNA(rows$armor_protection))
})

test_that("20.73, 20.78: the diced production of the Commonwealth arrives four game-turns later", {
  game <- game_new(example_map(), turn = 35, strict = FALSE, logistics = TRUE, air = TRUE) |> roll_production(truck_rolls = c(3, 4, 5), infantry_roll = 5)
  made <- infantry_and_trucks(35, c(3, 4, 5), 5)
  expect_equal(sum(game$pool$points), sum(made[1:4]))
  expect_equal(unique(game$pool$arrives_turn), 39)
  expect_equal(case_of(roll_production(game)), "20.73")
  for (stage in 1:3) {
    now <- arrival(39, stage, logistics = TRUE, air = TRUE)
    game$clock <- now$clock
    game <- arrive(game, units = integer())
  }
  drafts <- game$units$unit_id[game$units$category == "replacement"]
  expect_equal(sum(game$strength$toe[game$strength$unit_id %in% drafts]), made$infantry)
  expect_equal(sum(game$pool$arrived), nrow(game$pool))
})

test_that("20.72, F128: under readings B and C the Commonwealth plans eight or two game-turns ahead", {
  game <- game_new(example_map(), turn = 35, strict = FALSE, logistics = TRUE, air = TRUE)
  due <- \(state) unique(roll_production(state, truck_rolls = c(3, 4, 5), infantry_roll = 5)$pool$arrives_turn)
  expect_equal(due(game), 39)
  expect_equal(due(set_rulings(game, F128 = "B")), 43)
  expect_equal(due(set_rulings(game, F128 = "C")), 37)
})

test_that("58.43: a tenth of the trucks of the tables supplies the air facilities without the air game", {
  landed <- sandfront:::add_replacements(game_new(example_map()), "trucks", "Medium", 25, "Tripoli")
  expect_equal(landed$units$medium, 22)
  expect_equal(sandfront:::add_replacements(game_new(example_map(), air = TRUE), "trucks", "Medium", 25, "Tripoli")$units$medium, 25)
})

test_that("20.66, 20.78: every item of the production charts becomes a weapon with ratings", {
  for (nation in c("Commonwealth", "Italian", "German")) {
    items <- unique(unlist(lapply(1:110, \(turn) replacement_limits(nation, turn)$item)))
    items <- items[!grepl("(?i)infantry$|recce", items, perl = TRUE)]
    expect_true(all(sandfront:::production_weapon(nation, items[1]) %in% weapons$weapon))
    for (item in items) expect_true(sandfront:::production_weapon(nation, item) %in% weapons$weapon, info = paste(nation, item))
  }
})

test_that("64.53, 64.54, 63.38, 63.47: the scenarios limit the pools", {
  total <- function(name, group, ...) {
    game <- game_new(example_map())
    game$options$scenario <- name
    game$options$group <- group
    sandfront:::pool_total(game, ...)
  }
  expect_equal(total("Short campaign", 5, "Commonwealth", "Matilda", 25), 20)
  expect_equal(total("Short campaign", 5, "Commonwealth", "25-pounder", 250), 230)
  expect_equal(total("Short campaign", 5, "trucks", "Light", 835), 800)
  expect_equal(total("Full campaign", 5, "trucks", "Light", 835), 835)
  expect_equal(total("The Long Retreat", 4, "Commonwealth", "Sherman", 35), 4)
  expect_equal(total("The Long Retreat", 4, "German", "Pz II", 35), 1)
})

test_that("60.45, 60.47, 63.5: the scenario holds actions back", {
  game <- game_new(example_map(), turn = 1, strict = FALSE) |> add_ship("Warspite", "BB", hex = "Alexandria")
  game$options$scenario <- "Graziani's Offensive"
  game$options$group <- 1
  expect_equal(case_of(sail(game, "Warspite", "E3714")), "60.45")
  expect_equal(case_of(plan_replacements(game, "Commonwealth", "Mark VI Light", 1)), "60.47")
  expect_equal(case_of(ready_planes(add_planes(game, "C.R. 42 Falco", 5, "C2002", "Italian", "Sqn"), "Sqn")), "59.36")
  late <- game_new(example_map(), turn = 102, strict = FALSE) |> add_custom_unit("LRDG 1", "Commonwealth", "C2002", category = "raider")
  late$options$scenario <- "The Long Retreat"
  late$options$group <- 4
  expect_equal(case_of(raid_on_rommel(late, "LRDG 1")), "63.5")
})

test_that("22.13: recce vehicles known by the code of their unit are repaired", {
  game <- game_new(example_map(), strict = FALSE)
  game$vehicles <- tibble::tibble(hex = "C2002", nation = "Commonwealth", model = "ll", status = "broken down", toe = 2, towed_stage = FALSE, towed_phase = FALSE)
  game <- add_work(game, "C2002", "major repair facility", 2, "commonwealth")
  mended <- repair_vehicles(game, "C2002", "ll", place = "major", roll = 6)
  expect_equal(mended$strength$class, "recce")
})

test_that("20.15: Benghazi takes one battalion while no Commonwealth unit is west of Mersa Matruh", {
  game <- arrival(24, 2)
  due <- arrival_dates()$unit_id[arrival_dates()$arrives_turn == 24 & arrival_dates()$arrives_stage == 2 & arrival_dates()$nation == "German"]
  game$ports <- dplyr::bind_rows(game$ports[game$ports$port != "Benghazi", ], tibble::tibble(port = "Benghazi", level = 3))
  expect_true("Benghazi" %in% arrive(game, axis = "Benghazi", units = due[1])$units$hex)
  near <- add_custom_unit(game, "Patrol", "Commonwealth", "C2105", strength_of("m", 6, "Commonwealth"))
  expect_equal(case_of(arrive(near, axis = "Benghazi", units = due[1])), "20.15")
})

test_that("21.61, 21.66: vehicles are not towed from an enemy zone or after a failed field repair", {
  game <- game_new(example_map(), strict = FALSE)
  game$vehicles <- tibble::tibble(hex = "C2102", nation = "Commonwealth", model = "Matilda Mk.II", status = "broken down", toe = 2, towed_stage = FALSE, towed_phase = FALSE)
  expect_equal(tow_vehicles(game, "C2102", "Matilda Mk.II", "C2103")$vehicles$hex, "C2103")
  failed <- repair_vehicles(game, "C2102", "Matilda Mk.II", place = "field", roll = 1)
  if (nrow(failed$units) == 0) expect_equal(case_of(tow_vehicles(failed, "C2102", "Matilda Mk.II", "C2103")), "21.66")
  near <- add_custom_unit(game, "Panzer", "German", "C2101", strength_of("Pz III H", 10), stacking = 3)
  expect_equal(case_of(tow_vehicles(near, "C2102", "Matilda Mk.II", "C2103")), "21.61")
})

test_that("20.66: a limit per two weeks runs over the first and second, and the third and fourth, weeks of a month", {
  game <- game_new(turn = 47, logistics = TRUE, strict = FALSE) |> plan_replacements("German", "Armored recce", 2)
  second <- game
  second$clock$turn <- 48
  expect_error(plan_replacements(second, "German", "Armored recce", 1), class = "rule_violation")
  third <- game
  third$clock$turn <- 48
  third <- suppressWarnings(tryCatch(plan_replacements(third, "German", "Armored recce", 1), error = \(e) third))
  third$clock$turn <- 49
  third$pool$arrives_turn[third$pool$item == "Armored recce"] <- 48 + sandfront:::replacement_lead("German")
  expect_no_error(plan_replacements(third, "German", "Armored recce", 2))
  expect_error(plan_replacements(third, "German", "Armored recce", 3), class = "rule_violation")
})

test_that("20.3, key f: an eliminated construction unit comes back in the sixth operations stage after", {
  game <- arrival(60, 1) |> add_units(366, "D3020")
  lost <- game
  lost$strength$toe[lost$strength$unit_id == 366] <- 0
  lost <- sandfront:::check_eliminated(lost, 366)
  expect_false(lost$units$active[lost$units$unit_id == 366])
  expect_equal(sandfront:::get_mark(lost, 366, "comes back"), sandfront:::stage_index(game) + 6)
  early <- lost
  early$clock$turn <- 61
  early <- arrive(early, units = integer())
  expect_false(early$units$active[early$units$unit_id == 366])
  late <- lost
  late$clock$turn <- 62
  late <- arrive(late, units = integer())
  back <- late$units[late$units$unit_id == 366, ]
  expect_true(back$active)
  expect_equal(back$hex, "E1730")
  expect_equal(sum(late$strength$toe[late$strength$unit_id == 366]), 1)
  expect_match(tail(game_log(late)$text[game_log(late)$case == "20.3"], 1), "comes back")
  foot <- add_custom_unit(game, "Points", "Commonwealth", "D3020", strength_of("m", 3, "Commonwealth"), category = "replacement", stacking = 0)
  expect_false(replacement_fits("infantry", foot$units$category[foot$units$unit_id == 366]))
})
