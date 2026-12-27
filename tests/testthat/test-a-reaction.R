foot <- function(n = 6) strength_of("m", n, "Commonwealth")
tanks <- function(n = 9) strength_of("Pz III H", n)
matilda <- function(n = 4) strength_of("Matilda Mk.II", n)
base_game <- function() game_new(example_map(), strict = FALSE)

test_that("8.51, 8.52: a motorized unit reacts to an enemy combat unit that moved adjacent and pays no points for breaking off", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2303", matilda()) |>
    add_custom_unit("Brigade", "German", "C2304", tanks(), stacking = 2)
  gone <- react(game, "Tanks", "C2302", approached_by = "Brigade")
  expect_equal(gone$units$hex[1], "C2302")
  expect_equal(gone$units$cp_spent[1], 2)
  expect_equal(tail(gone$log$case, 1), "8.51")
  far <- edit_unit(game, "Brigade", hex = "C2306")
  err <- expect_error(react(far, "Tanks", "C2302", approached_by = "Brigade"), class = "rule_violation")
  expect_equal(err$case, "8.51")
})

test_that("8.53: units on foot never react", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2303", foot()) |>
    add_custom_unit("Brigade", "German", "C2304", tanks(), stacking = 2)
  err <- expect_error(react(game, "Foot", "C2302", approached_by = "Brigade"), class = "rule_violation")
  expect_equal(err$case, "8.53")
})

test_that("8.53: a truck convoy reacts only when stacked with a friendly combat unit", {
  game <- base_game() |>
    add_custom_unit("Convoy", "Commonwealth", "C2303", trucks = c(10, 0, 0)) |>
    add_custom_unit("Brigade", "German", "C2304", tanks(), stacking = 2)
  err <- expect_error(react(game, "Convoy", "C2302", approached_by = "Brigade", close_assault_declared = TRUE), class = "rule_violation")
  expect_equal(err$case, "8.53")
  escorted <- add_custom_unit(game, "Tanks", "Commonwealth", "C2303", matilda())
  expect_equal(unit_cpa(escorted, "Convoy"), 40)
  gone <- react(escorted, "Convoy", "C2302", approached_by = "Brigade", close_assault_declared = TRUE)
  expect_equal(gone$units$hex[1], "C2302")
})

test_that("8.53: an enemy six points faster that announces a close assault pins the unit", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2303", matilda()) |>
    add_custom_unit("Panzer", "German", "C2304", tanks())
  slow <- unit_cpa(game, "Tanks")
  fast <- unit_cpa(game, "Panzer")
  expect_gte(fast - slow, 6)
  err <- expect_error(react(game, "Tanks", "C2302", approached_by = "Panzer", close_assault_declared = TRUE), class = "rule_violation")
  expect_equal(err$case, "8.53")
  expect_no_error(react(game, "Tanks", "C2302", approached_by = "Panzer", close_assault_declared = FALSE))
})

test_that("8.53: a motorized battalion with an allowance of 20 reacts to tanks with 25", {
  game <- base_game() |>
    add_custom_unit("Lorried", "Commonwealth", "C2303", foot(), trucks = c(0, 6, 0)) |>
    add_custom_unit("Panzer", "German", "C2304", tanks())
  expect_equal(unit_cpa(game, "Lorried"), 20)
  expect_lt(unit_cpa(game, "Panzer") - 20, 6)
  gone <- react(game, "Lorried", "C2302", approached_by = "Panzer", close_assault_declared = TRUE)
  expect_equal(gone$units$hex[1], "C2302")
})

test_that("8.54: a battalion does not pin a division and a company not a brigade", {
  game <- base_game() |>
    add_custom_unit("Division", "Commonwealth", "C2303", matilda(), stacking = 5) |>
    add_custom_unit("Panzer", "German", "C2304", tanks())
  expect_no_error(react(game, "Division", "C2302", approached_by = "Panzer", close_assault_declared = TRUE))
  brigade <- edit_unit(game, "Division", stacking = 2)
  expect_error(react(brigade, "Division", "C2302", approached_by = "Panzer", close_assault_declared = TRUE), class = "rule_violation")
  company <- edit_unit(brigade, "Panzer", stacking = 0)
  expect_no_error(react(company, "Division", "C2302", approached_by = "Panzer", close_assault_declared = TRUE))
})

test_that("8.53: a unit that is engaged or already in an enemy zone of control does not react", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2303", matilda()) |>
    add_custom_unit("Brigade", "German", "C2304", tanks(), stacking = 2) |>
    add_custom_unit("Other", "German", "C2302", tanks(), stacking = 2)
  err <- expect_error(react(game, "Tanks", "C2203", approached_by = "Brigade"), class = "rule_violation")
  expect_equal(err$case, "8.53")
  engaged <- game |>
    edit_unit("Other", hex = "C2310") |>
    edit_unit("Tanks", engaged = TRUE)
  expect_error(react(engaged, "Tanks", "C2302", approached_by = "Brigade"), class = "rule_violation")
})

test_that("8.55: a reacting unit never enters an enemy zone of control", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2303", matilda()) |>
    add_custom_unit("Brigade", "German", "C2304", tanks(), stacking = 2) |>
    add_custom_unit("Other", "German", "C2301", tanks(), stacking = 2)
  expect_false("C2303" %in% controlled_hexes(edit_unit(game, "Brigade", active = FALSE), "axis"))
  err <- expect_error(react(game, "Tanks", "C2302", approached_by = "Brigade"), class = "rule_violation")
  expect_equal(err$case, "8.55")
})

test_that("8.56: an attached unit pays the point for detachment and reacts", {
  game <- base_game() |>
    add_custom_unit("Bde HQ", "Commonwealth", "C2303", category = "headquarters", stacking = 2) |>
    add_custom_unit("Tanks", "Commonwealth", "C2303", matilda()) |>
    add_custom_unit("Brigade", "German", "C2304", tanks(), stacking = 2)
  ids <- game$units$unit_id
  game <- edit_unit(game, ids[2], attached_to = ids[1], assigned_to = ids[1])
  gone <- react(game, "Tanks", "C2302", approached_by = "Brigade")
  expect_equal(gone$units$hex[1:2], c("C2303", "C2302"))
  expect_true(is.na(gone$units$attached_to[2]))
  expect_equal(gone$units$cp_spent[1:2], c(1, 1 + 2))
  expect_true("8.56" %in% gone$log$case)
})

test_that("13.0: a retreat before assault marks the hex as left", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2303", matilda()) |>
    add_custom_unit("Brigade", "German", "C2304", tanks(), stacking = 2)
  gone <- retreat_before_assault(game, "Tanks", "C2302")
  expect_true(gone$units$retreated[1])
  expect_equal(gone$units$cp_spent[1], 2 + 2)
  expect_equal(gone$marks$value[gone$marks$mark == "vacated"], 1)
})

test_that("10.36: a unit that can neither assault nor hold off retreats three hexes and earns three disorganization points", {
  game <- base_game() |>
    add_custom_unit("Guns", "Commonwealth", "C2305", matilda()) |>
    add_custom_unit("Brigade", "German", "C2306", tanks(), stacking = 2)
  back <- fall_back(game, "Guns", c("C2304", "C2303", "C2302"))
  expect_equal(back$units$hex[1], "C2302")
  expect_equal(back$units$cp_spent[1], 6 + 2)
  expect_equal(back$units$cohesion[1], -3)
  expect_equal(tail(back$log$case, 1), "10.36")
  err <- expect_error(fall_back(game, "Guns", c("C2304", "C2303")), class = "rule_violation")
  expect_equal(err$case, "10.36")
  expect_error(fall_back(game, "Guns", c("C2304", "C2303", "C2304")), class = "rule_violation")
  expect_error(fall_back(game, "Guns", c("C2205", "C2206", "C2207")), class = "rule_violation")
})

test_that("10.36, 52.52: infantry without water may not choose to pass its allowance, but does so in a retreat it is forced into", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Foot", "Commonwealth", "C2305", foot()) |>
    add_custom_unit("Brigade", "German", "C2306", tanks(), stacking = 2)
  game$units$no_water[1] <- 1
  game$units$cp_spent[1] <- unit_cpa(game, "Foot")
  expect_equal(expect_error(move_unit(game, "Foot", c("C2304", "C2303", "C2302")), class = "rule_violation")$case, "52.52")
  expect_equal(fall_back(game, "Foot", c("C2304", "C2303", "C2302"))$units$hex[1], "C2302")
})

test_that("10.36: where the terrain bars the assault the retreat is one hex (ruling F13)", {
  game <- base_game() |>
    add_custom_unit("Guns", "Commonwealth", "C2305", matilda()) |>
    add_custom_unit("Brigade", "German", "C2306", tanks(), stacking = 2)
  back <- fall_back(game, "Guns", "C2304", barred = TRUE)
  expect_equal(back$units$hex[1], "C2304")
  expect_equal(back$units$cohesion[1], 0)
  three <- set_rulings(game, F13 = "B")
  expect_error(fall_back(three, "Guns", "C2304", barred = TRUE), class = "rule_violation")
})

test_that("10.36: a unit that cannot retreat without entering an enemy zone surrenders", {
  game <- base_game() |>
    add_custom_unit("Guns", "Commonwealth", "C2305", foot()) |>
    add_custom_unit("Brigade", "German", "C2306", tanks(), stacking = 2)
  lost <- fall_back(game, "Guns")
  expect_false(lost$units$active[1])
  expect_equal(tail(lost$log$case, 1), "10.36")
})

test_that("21.52: a battalion that moves next to broken down enemy vehicles captures them", {
  game <- base_game() |>
    add_custom_unit("Panzer", "German", "C2308", tanks())
  game$vehicles <- tibble::tibble(hex = "C2305", nation = "Commonwealth", model = "Matilda Mk.II", status = "broken down", toe = 3,
                                  towed_stage = FALSE, towed_phase = FALSE)
  taken <- move_unit(game, "Panzer", c("C2307", "C2306"))
  expect_equal(taken$vehicles$holder, "axis")
  expect_true("21.52" %in% taken$log$case)
  company <- edit_unit(game, "Panzer", stacking = 0)
  expect_equal(move_unit(company, "Panzer", c("C2307", "C2306"))$vehicles$nation, "Commonwealth")
})

test_that("21.53: vehicles stacked with a combat unit of their side or in a hex it controls are not captured", {
  game <- base_game() |>
    add_custom_unit("Panzer", "German", "C2308", tanks()) |>
    add_custom_unit("Guard", "Commonwealth", "C2305", foot())
  game$vehicles <- tibble::tibble(hex = "C2305", nation = "Commonwealth", model = "Matilda Mk.II", status = "broken down", toe = 3,
                                  towed_stage = FALSE, towed_phase = FALSE)
  expect_equal(move_unit(game, "Panzer", c("C2307", "C2306"))$vehicles$nation, "Commonwealth")
  zone <- game |>
    edit_unit("Guard", hex = "C2204", stacking = 2)
  expect_true("C2305" %in% controlled_hexes(zone, "commonwealth"))
  expect_equal(move_unit(zone, "Panzer", c("C2307", "C2306"))$vehicles$nation, "Commonwealth")
  expect_true(may_capture_vehicles("battalion"))
  expect_false(may_capture_vehicles("company"))
  expect_false(may_capture_vehicles("brigade", friendly_present = TRUE))
  expect_false(may_capture_vehicles("brigade", friendly_zoc = TRUE))
})

test_that("21.54: tanks below an escarpment do not capture vehicles on top of it", {
  game <- base_game() |>
    add_custom_unit("Panzer", "German", "C2209", tanks())
  game$map$routes <- dplyr::filter(game$map$routes, !(from == "C2207" & to == "C2208"))
  game$vehicles <- tibble::tibble(hex = "C2207", nation = "Commonwealth", model = "Matilda Mk.II", status = "broken down", toe = 3,
                                  towed_stage = FALSE, towed_phase = FALSE)
  expect_equal(hexside(game$map, "C2208", "C2207")$feature, "up escarpment")
  expect_equal(move_unit(game, "Panzer", "C2208")$vehicles$nation, "Commonwealth")
})

test_that("21.55: captured vehicles are placed up to three hexes away at the instant of capture, at no cost", {
  game <- base_game() |>
    add_custom_unit("Panzer", "German", "C2308", tanks())
  game$vehicles <- tibble::tibble(hex = "C2305", nation = "Commonwealth", model = "Matilda Mk.II", status = "broken down", toe = 3,
                                  towed_stage = FALSE, towed_phase = FALSE)
  taken <- move_unit(game, "Panzer", c("C2307", "C2306"))
  spent <- taken$units$cp_spent
  towed <- tow_captured(taken, "Panzer", "C2305", "Matilda Mk.II", c("C2306", "C2307", "C2308"))
  expect_equal(towed$vehicles$hex, "C2308")
  expect_equal(towed$units$cp_spent, spent)
  expect_equal(tail(towed$log$case, 1), "21.55")
  err <- expect_error(tow_captured(taken, "Panzer", "C2305", "Matilda Mk.II", c("C2306", "C2307", "C2308", "C2309")), class = "rule_violation")
  expect_equal(err$case, "21.55")
  later <- taken
  later$marks <- later$marks[later$marks$until != "segment", ]
  expect_error(tow_captured(later, "Panzer", "C2305", "Matilda Mk.II", "C2306"), class = "rule_violation")
})
