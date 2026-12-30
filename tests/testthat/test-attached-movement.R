at_step <- function(game, key, side = "commonwealth") {
  game$options$strict <- TRUE
  game$clock$player_a <- side
  game$clock$step <- which(sequence_of_play()$key == key)[1]
  game$clock$stage <- 1
  game
}

group <- function(hex = "C2002", nation = "Commonwealth", trucks = c(0, 10, 0)) {
  game_new(example_map(), strict = FALSE) |>
    add_custom_unit("HQ", nation, hex, category = "headquarters", stacking = 2) |>
    add_custom_unit("Bn", nation, hex, if (nation == "German") strength_of("Pz III H", 4) else strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Lorries", nation, hex, trucks = trucks) |>
    add_custom_unit("Crew", nation, hex, category = "sgsu", stacking = 0)
}

under <- function(game, unit, parent) edit_unit(game, unit, attached_to = game$units$unit_id[game$units$name == parent])
where <- function(game, unit) game$units$hex[game$units$name == unit]
case_of <- function(code) tryCatch({ code; NA_character_ }, rule_violation = \(e) e$case)

test_that("8.18, 8.98, 53.21: trucks attached to a unit move with it and not in the truck convoy phase", {
  held <- under(group(), "Lorries", "Bn")
  expect_equal(case_of(move_unit(at_step(held, "truck convoy"), "Lorries", "C2003")), "8.98")
  expect_equal(where(move_unit(at_step(held, "movement"), "Bn", "C2003"), "Lorries"), "C2003")
  expect_equal(where(move_unit(at_step(group(), "truck convoy"), "Lorries", "C2003"), "Lorries"), "C2003")
})

test_that("35.15, 19.12: trucks attached to a ground support unit move with it in the truck convoy phase", {
  held <- at_step(under(group(), "Lorries", "Crew"), "truck convoy")
  expect_equal(case_of(move_unit(held, "Lorries", "C2003")), "8.98")
  expect_equal(where(move_unit(held, "Crew", "C2003"), "Lorries"), "C2003")
  expect_equal(case_of(move_unit(at_step(under(group(), "Crew", "Bn"), "truck convoy"), "Crew", "C2003")), "19.12")
})

test_that("19.12, 19.13: an attached unit goes by no other way without its parent", {
  rail <- at_step(under(group(), "Bn", "HQ"), "rail")
  expect_equal(case_of(rail_move(rail, "Bn", c("C2002", "C2003"))), "19.12")
  expect_equal(where(rail_move(rail, "HQ", c("C2002", "C2003")), "Bn"), "C2003")
  expect_equal(where(rail_move(at_step(under(group(), "Lorries", "Bn"), "rail"), c("Bn", "Lorries"), c("C2002", "C2003")), "Lorries"), "C2003")
  sea <- at_step(under(group("Alexandria"), "Bn", "HQ"), "truck convoy")
  expect_equal(case_of(move_by_sea(sea, "Bn")), "19.12")
  boxes <- under(group("Tripoli", "German"), "Bn", "HQ")
  expect_equal(case_of(off_map_move(at_step(boxes, "movement", "axis"), "Bn", "Tripolitania")), "19.12")
  expect_equal(where(off_map_move(at_step(boxes, "movement", "axis"), "HQ", "Tripolitania"), "Bn"), "Tripolitania")
  expect_equal(case_of(retreat_before_assault(at_step(under(group(nation = "German"), "Bn", "HQ"), "retreat"), "Bn", "C2003")), "19.12")
})

test_that("8.97: truck units join and leave a unit in the reorganization segment only, and none leaves at cohesion -5", {
  held <- under(group(), "Lorries", "Bn")
  expect_equal(case_of(detach_unit(at_step(held, "movement"), "Lorries")), "5.2")
  expect_equal(case_of(detach_unit(at_step(held, "truck convoy"), "Lorries")), "5.2")
  loose <- detach_unit(at_step(held, "reorganization"), "Lorries")
  expect_true(is.na(loose$units$attached_to[loose$units$name == "Lorries"]))
  expect_equal(case_of(detach_unit(at_step(edit_unit(held, "Bn", cohesion = -5), "reorganization"), "Lorries")), "8.97")
  expect_equal(case_of(attach_unit(at_step(group(), "movement"), "Lorries", "Bn")), "5.2")
})

test_that("8.97, 19.47: a unit detached in the movement segment takes trucks of its parent along", {
  both <- at_step(under(under(group(), "Lorries", "HQ"), "Bn", "HQ"), "movement")
  parted <- detach_together(both, c("Bn", "Lorries"))
  units <- parted$units
  expect_equal(units$attached_to[units$name == "Lorries"], units$unit_id[units$name == "Bn"])
  expect_true(is.na(units$attached_to[units$name == "Bn"]))
})

test_that("27.59: trucks attached to a unit are no truck convoy", {
  game <- under(group(nation = "German"), "Lorries", "Bn") |>
    add_custom_unit("LRDG 1", "Commonwealth", "C2003", strength_of("s", 1, "Commonwealth"), "raider", stacking = 0)
  err <- expect_error(intercept_convoy(at_step(game, "truck convoy", "axis"), "LRDG 1", "Lorries"), class = "rule_violation")
  expect_match(conditionMessage(err), "no truck convoy")
})

test_that("8.97, 32.32: trucks pass between units of one side, and a supply unit gets them from a truck counter", {
  game <- group(trucks = c(0, 40, 0)) |>
    add_custom_unit("Foe", "German", "C2002", trucks = c(0, 10, 0)) |>
    add_supply_unit("C2002", "commonwealth", name = "S1")
  org <- at_step(game, "reorganization")
  expect_equal(case_of(split_trucks(org, "Bn", "Foe", c(0, 5, 0))), "8.97")
  held <- split_trucks(org, "Bn", "Lorries", c(0, 30, 0))
  expect_equal(case_of(motorize_supply_unit(held, "S1", "Bn", 30)), "32.32")
  back <- split_trucks(held, "Bn", "Lorries", c(0, -30, 0))
  expect_no_error(motorize_supply_unit(back, "S1", "Lorries", 30))
})
