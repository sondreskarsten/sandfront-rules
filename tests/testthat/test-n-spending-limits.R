foot <- function(n = 6) strength_of("m", n, "Commonwealth")
guns <- function(n = 6) strength_of("25-pounder Gun", n)
base_game <- function(...) game_new(example_map(), strict = FALSE, ...)
at_step <- function(game, key, side = "commonwealth") {
  game$options$strict <- TRUE
  game$clock$player_a <- side
  game$clock$step <- which(sequence_of_play()$key == key)[1]
  game$clock$stage <- 1
  game
}
id_of <- function(game, unit) game$units$unit_id[match(unit, game$units$name)]
facing <- function() {
  base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2002", foot()) |>
    add_custom_unit("Enemy", "German", "C2003", strength_of("Pz III H", 4))
}

test_that("18.22: a unit in Reserve I moves one hex in a movement segment, not one hex at a time", {
  game <- base_game() |>
    add_custom_unit("Tanks", "Commonwealth", "C2204", strength_of("Matilda Mk.II", 4)) |>
    edit_unit("Tanks", reserve = 1) |>
    at_step("movement")
  once <- move_unit(game, "Tanks", "C2304")
  expect_equal(once$units$hex, "C2304")
  err <- expect_error(move_unit(once, "Tanks", "C2404"), class = "rule_violation")
  expect_equal(err$case, "18.22")
  expect_equal(legal_moves(once, "Tanks")$hex, "C2304")
})

test_that("8.17: a formation does not carry a battalion on foot past its own limit", {
  game <- base_game() |>
    add_custom_unit("HQ", "Commonwealth", "C2102", category = "headquarters", stacking = 2) |>
    add_custom_unit("Bn", "Commonwealth", "C2102", foot())
  game <- edit_unit(game, "Bn", attached_to = id_of(game, "HQ"))
  own <- unit_cpa(game, "Bn")
  tired <- edit_unit(game, "Bn", cp_spent = floor(1.5 * own))
  err <- expect_error(move_unit(tired, "HQ", "C2103"), class = "rule_violation")
  expect_equal(err$case, "8.17")
  expect_equal(nrow(legal_moves(tired, "HQ")), 1)
  expect_no_error(move_unit(game, "HQ", "C2103"))
})

test_that("8.17: what a unit on foot spends in the other player's part stays outside its limit", {
  game <- facing()
  own <- unit_cpa(game, "Foot")
  id <- id_of(game, "Foot")
  waiting <- at_step(game, "assault", "axis")
  expect_equal(voluntary_left(spend_cp(waiting, id, 3), id), floor(1.5 * own))
  expect_equal(voluntary_left(spend_cp(at_step(game, "assault"), id, 3), id), floor(1.5 * own) - 3)
  # 6.14, 18.23: the allowance of a released unit covers both parts.
  released <- set_mark(waiting, id, "released from", 1, "stage")
  expect_equal(voluntary_left(spend_cp(released, id, 3), id), own - 3)
})

test_that("8.17, 18.23, 18.24: a unit does not choose a fight past its limit", {
  game <- facing()
  own <- unit_cpa(game, "Foot")
  tired <- edit_unit(game, "Foot", cp_spent = floor(1.5 * own) - 4)
  err <- expect_error(close_assault(tired, "Foot", "C2003"), class = "rule_violation")
  expect_equal(err$case, "8.17")
  expect_no_error(close_assault(tired, "Foot", "C2003", toe = 1))
  expect_no_error(close_assault(game, "Foot", "C2003"))
  for (from in 1:2) {
    held <- set_mark(game, id_of(game, "Foot"), "released from", from, "stage") |>
      edit_unit("Foot", cp_spent = floor(own / from) - 4)
    err <- expect_error(close_assault(held, "Foot", "C2003"), class = "rule_violation")
    expect_equal(err$case, c("18.23", "18.24")[from])
  }
})

test_that("18.24: guns released from Reserve II do not barrage past half their allowance", {
  game <- base_game() |>
    add_custom_unit("Guns", "Commonwealth", "C2002", guns()) |>
    add_custom_unit("Enemy", "German", "C2003", strength_of("Pz III H", 4))
  game <- set_mark(game, id_of(game, "Guns"), "released from", 2, "stage")
  half <- floor(unit_cpa(game, "Guns") / 2)
  expect_no_error(fire_barrage(edit_unit(game, "Guns", cp_spent = half - 5), "Guns", "Enemy"))
  err <- expect_error(fire_barrage(edit_unit(game, "Guns", cp_spent = half - 4), "Guns", "Enemy"), class = "rule_violation")
  expect_equal(err$case, "18.24")
})

test_that("49.13: each unit pays fuel for the distance it has moved itself", {
  game <- base_game(logistics = TRUE) |>
    add_custom_unit("HQ", "Commonwealth", "C2102", category = "headquarters", stacking = 2) |>
    add_custom_unit("Tanks", "Commonwealth", "C2102", strength_of("Matilda Mk.II", 4)) |>
    add_dump("C2102", "commonwealth", fuel = 500, water = 100, stores = 100)
  game <- edit_unit(game, "Tanks", attached_to = id_of(game, "HQ"), cp_moved = 4)
  rate <- fuel_use(strength_of("Matilda Mk.II", 4), 5)
  used <- \(cp) 500 - sum(burn_fuel(game, unit_of(game, "HQ"), game$units$unit_id, cp)$supplies$fuel)
  expect_equal(used(1), 0)
  expect_equal(used(2), rate)
})

test_that("49.12: a headquarters with its strength in parentheses and motorcycles use no fuel", {
  expect_equal(strength_of("b", 1, "Italian")$fuel_rate, 0)
  expect_equal(strength_of("e", 4, "Italian")$fuel_rate, 1)
  expect_equal(strength_of("bbb", 1, "Italian")$fuel_rate, 1)
})

test_that("3.4, 8.45, 49.12: units with the motorcycle symbol use no fuel and never enter desert", {
  riders <- order_of_battle$unit_id[order_of_battle$symbol %in% c("mcinf", "mcrec")]
  expect_length(riders, 10)
  game <- base_game() |> add_units(riders, "C2004")
  as_what <- purrr::map_chr(riders, \(id) unit_mover(game, id))
  expect_setequal(as_what, c("motorcycle", "motorcycle recce"))
  expect_true(all(purrr::map_dbl(riders, \(id) sum(sandfront:::fuelled_strength(game, id)$fuel_rate)) == 0))
  expect_false(step_cost("desert", mover = as_what[1])$allowed)
})
