skip_on_cran()

graziani <- scenario_game("Graziani's Offensive", printed_map(), logistics = TRUE, air = TRUE)

test_that("4.25, 59.2: units of a set-up entry start attached and assigned to their formation", {
  units <- graziani$units
  host_of <- function(name) units$name[match(units$attached_to[match(name, units$name)], units$unit_id)]
  expect_equal(host_of("I(M) Tank Bn"), "1st CCNN Div HQ")
  expect_gt(sum(graziani$strength$toe[graziani$strength$unit_id == units$unit_id[units$name == "I(M) Tank Bn"]]), 0)
  expect_false(any(duplicated(unlist(graziani$setup$units))))
})

test_that("59.31: planes, pilots and ships of the set-up are waiting to be placed", {
  expect_gt(nrow(setup_planes(graziani)), 0)
  expect_gt(sum(setup_planes(graziani)$left), 0)
  expect_gt(nrow(graziani$ships), 0)
  placed <- place_setup_planes(graziani, "axis", "C.R. 42 Falco", "C4507")
  expect_equal(sum(placed$planes$count) - sum(graziani$planes$count), sum(graziani$setup_planes$left) - sum(placed$setup_planes$left))
})

test_that("49.14, 49.16: a unit fills its own tanks and burns that fuel before any other", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Tanks", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4)) |>
    add_dump("C2002", "commonwealth", fuel = 200) |>
    advance_to("movement") |>
    fill_tanks("Tanks")
  full <- fuel_load(game, "Tanks")
  held <- function(state, kind) sum(state$supplies$fuel[state$supplies$kind == kind])
  expect_equal(held(game, "load"), full)
  moved <- move_unit(game, "Tanks", "C2003")
  expect_lt(held(moved, "load"), full)
  expect_equal(held(moved, "dump"), held(game, "dump"))
})

test_that("59.45, 53.11: first line trucks may start loaded, and then carry fewer men", {
  id <- graziani$units$unit_id[graziani$units$name == "129th Infantry Bn"]
  ready <- setup_trucks(graziani, "1st CCNN Div HQ", id, c(0, 5, 0))
  loaded <- setup_load(ready, id, c(fuel = 5 * truck_load("medium", "fuel")))
  expect_equal(sum(loaded$supplies$fuel[loaded$supplies$kind == "cargo" & loaded$supplies$holder == as.character(id)]), 5 * truck_load("medium", "fuel"))
  expect_error(setup_load(loaded, id, c(fuel = 100)), class = "rule_violation")
  alone <- \(state) unit_cpa(set_units(state, id, attached_to = NA_integer_), id)
  expect_lt(alone(loaded), alone(ready))
})

test_that("54.34: a closed railway stays closed for one stage of the month", {
  game <- advance_to(game_new(example_map(), stage = 1, logistics = TRUE, strict = FALSE), "rail")
  expect_true(railway_closed(close_railway(game)))
  expect_error(close_railway(close_railway(game)), class = "rule_violation")
})

test_that("62.32: a game made without a scenario enters game-turn 58", {
  expect_no_error(stage_events(game_new(example_map(), turn = 58, strict = FALSE)))
})

test_that("every action of the players exists, belongs to a step of the game and has a generator", {
  actions <- game_actions()
  expect_true(all(actions$step %in% union(sequence_of_play(TRUE, TRUE)$key, sequence_of_play(FALSE, TRUE)$key)))
  expect_setequal(unique(actions$action), names(sandfront:::random_orders))
})

test_that("a game with a part of the units keeps no supplies of the units left out", {
  run <- simulate_game("The Race for Tobruk", stages = 1, seed = 1, moves = 1, max_units = 12)
  expect_true(run$ok)
  expect_true(all(c("supply distribution", "movement") %in% run$orders$step))
  held <- run$game$supplies$holder[run$game$supplies$kind %in% c("cargo", "load")]
  expect_true(all(held %in% as.character(run$game$units$unit_id)))
})

test_that("19.46, 19.62, 9.31: units attached to a lost headquarters go to the formation above it, or stand by themselves", {
  division <- graziani$units$unit_id[graziani$units$name == "1st CCNN Div HQ"]
  under <- graziani$units$unit_id[graziani$units$attached_to %in% division]
  hex <- graziani$units$hex[graziani$units$unit_id == division]
  lost <- sandfront:::leave_play(graziani, division)
  expect_true(all(is.na(lost$units$attached_to[lost$units$unit_id %in% under])))
  expect_gt(stack_points(lost, hex), 5)
  expect_equal(nrow(sandfront:::movement_overstacks(lost)), 0)
  regiment <- graziani$units |> dplyr::filter(headquarters, attached_to == division) |> dplyr::pull(unit_id)
  below <- graziani$units$unit_id[graziani$units$attached_to %in% regiment[1]]
  part <- sandfront:::leave_play(graziani, regiment[1])
  expect_true(all(part$units$attached_to[part$units$unit_id %in% below] == division))
})

test_that("63.31: The Last Chance places the brigades and amalgamated regiments that its set-up lists in brackets", {
  chance <- scenario_game("The Last Chance")
  listed <- order_of_battle$name[match(unlist(chance$setup$units), order_of_battle$unit_id)]
  placed <- chance$units$name
  expect_true(all(c("2nd KRRC", "7th Rifle Brigade", "4/7 Rajput Regt", "3/7 Rajput Regt", "14th Sherwood Forresters", "1st Buffs", "6th Rajputana Rifles Bn", "8th Hussars", "4th SA Armored Car Regt") %in% listed))
  expect_equal(chance$units$max_toe[match(c("8th Hussars", "4th SA Armored Car Regt"), placed)], c(10, 8))
  expect_false(any(duplicated(unlist(chance$setup$units))))
})
