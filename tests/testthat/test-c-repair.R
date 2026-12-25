wreck <- function(game, hex, model, toe, status = "broken down", nation = "Commonwealth", towed = FALSE) {
  game$vehicles <- dplyr::bind_rows(game$vehicles, tibble::tibble(hex = hex, nation = nation, model = model, status = status, toe = toe,
                                                                  towed_stage = towed, towed_phase = towed))
  game
}

repair_game <- function(...) {
  game_new(example_map(), strict = FALSE, ...) |>
    add_custom_unit("1 Test", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 4))
}

test_that("22.25: Pz II and Pz IV Specials in one hex take one roll for each type", {
  groups <- repair_groups(tibble::tibble(nation = "German", model = c("Pz II", "Pz IV F2 (Special)"), status = "broken down", toe = c(2, 3)), "axis")
  expect_equal(groups$roll, c(1, 2))
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Panzer", "German", "C2003", strength_of("Pz II", 4)) |>
    wreck("C2003", "Pz II", 4, nation = "German") |>
    wreck("C2003", "Pz IV F2 (Special)", 4, nation = "German")
  after <- repair_hex(game, "C2003", "axis", rolls = c(1, 5))
  expect_equal(after$vehicles$toe[after$vehicles$model == "Pz II"], 3)
  expect_equal(after$vehicles$toe[after$vehicles$model == "Pz IV F2 (Special)"], 4)
})

test_that("22.8, 22.44: chart cells", {
  expect_equal(as.character(charts[["22.8"]]$rows[[1]][[6]]), "75")
  expect_equal(as.character(charts[["22.8"]]$rows[[2]][[4]]), "10*")
  expect_equal(charts[["22.44"]]$rows[[3]][[3]], "R")
  expect_equal(charts[["22.44"]]$rows[[5]][[4]], "J")
  expect_equal(repair("tank", place = "major", toe = 4, roll = 1)$repaired, 3)
  expect_equal(repair("tank", place = "field", toe = 1, roll = 2)$repaired, 0)
  expect_equal(repair("tank", "destroyed", "major", toe = 3, roll = c(1, 4, 6)), tibble::tibble(repaired = 1, junked = 1))
})

test_that("22.31: major facilities are Tripoli, Tobruk for its holder, Alexandria and Cairo", {
  expect_equal(repair_place("Tripoli"), "major")
  expect_equal(repair_place("C4807"), "major")
  expect_equal(repair_place("C4807", holds_tobruk = FALSE), "field")
  expect_equal(repair_place("E1829"), "major")
  expect_equal(repair_place("C2003", temporary = TRUE), "temporary")
  expect_equal(repair_place("C2003"), "field")
})

test_that("22.21, 22.22, 22.27: field repair", {
  expect_true(field_repair_ok("broken down"))
  expect_false(field_repair_ok("destroyed"))
  expect_true(field_repair_ok("destroyed", squad = TRUE))
  expect_false(field_repair_ok("broken down", friendly_unit = FALSE))
  expect_false(field_repair_ok("broken down", enemy_zoc = TRUE))
  expect_false(field_repair_ok("broken down", weather = "rainstorm"))
  expect_false(field_repair_ok("broken down", towed_this_phase = TRUE))
  game <- repair_game() |> wreck("C2005", "Matilda Mk.II", 2)
  expect_error(repair_hex(game, "C2005", rolls = 1), class = "rule_violation")
  expect_error(repair_hex(game, "C2003", rolls = 1), class = "rule_violation")
  storm <- repair_game() |> wreck("C2003", "Matilda Mk.II", 2)
  storm$weather <- list(kind = "sandstorm", sections = "C")
  expect_error(repair_hex(storm, "C2003", rolls = 1), class = "rule_violation")
  with_sgsu <- game |> add_custom_unit("Ground crew", "Commonwealth", "C2005", category = "sgsu")
  expect_equal(nrow(repair_hex(with_sgsu, "C2005", rolls = 1)$vehicles), 1)
})

test_that("22.13: no field repair in an enemy zone of control", {
  game <- repair_game() |>
    add_custom_unit("Panzer", "German", "C2004", strength_of("Pz III H", 12), stacking = 2) |>
    wreck("C2003", "Matilda Mk.II", 2)
  expect_error(repair_hex(game, "C2003", rolls = 1), class = "rule_violation")
})

test_that("22.23: field repair of trucks", {
  expect_equal(field_truck_repair(2, light = 3, medium = 0, heavy = 2), tibble::tibble(light = 1, medium = 0, heavy = 0))
  expect_equal(field_truck_repair(1, light = 3, medium = 1, heavy = 0), tibble::tibble(light = 1, medium = 1, heavy = 0))
  expect_equal(field_truck_repair(1, light = 0, medium = 0, heavy = 2), tibble::tibble(light = 0, medium = 0, heavy = 1))
  expect_equal(sum(field_truck_repair(3, 5, 5, 5)), 0)
  game <- repair_game(logistics = TRUE) |> wreck("C2003", "light truck", 3) |> wreck("C2003", "medium truck", 2)
  after <- repair_hex(game, "C2003", rolls = 1)
  expect_equal(sum(after$vehicles$toe), 3)
  expect_equal(sum(after$units$medium[after$units$category == "truck"]), 2)
  expect_true("22.5" %in% after$log$case)
})

test_that("22.24: one armored car or recce point on a roll of 1", {
  game <- repair_game() |> wreck("C2003", "armored car", 3)
  expect_equal(repair_hex(game, "C2003", rolls = 1)$vehicles$toe, 2)
  expect_equal(repair_hex(game, "C2003", rolls = 2)$vehicles$toe, 3)
})

test_that("22.26: a tank point in the field needs a fuel point before the roll", {
  expect_equal(repair_attempts("tank", "broken down", "field", toe = 4, stores = 0, fuel = 2), 2)
  expect_equal(repair_attempts("truck", "broken down", "field", toe = 4, stores = 0, fuel = 0), 4)
  expect_equal(repair_attempts("tank", "broken down", "field", toe = 4, stores = 0, fuel = 0, logistics = FALSE), 4)
  game <- repair_game(logistics = TRUE) |> wreck("C2003", "Matilda Mk.II", 4) |> add_dump("C2003", "commonwealth", fuel = 2)
  after <- repair_hex(game, "C2003", rolls = 1)
  expect_equal(stock(after, "C2003")$fuel, 0)
  expect_equal(after$vehicles$toe, 3)
  expect_true("22.8" %in% after$log$case)
})

test_that("22.34: bombing of a facility", {
  expect_equal(facility_state(TRUE, 1)$modifier, 1)
  expect_equal(facility_state(TRUE, 2)$modifier, 2)
  expect_equal(facility_state(TRUE, 3)$modifier, 2)
  expect_true(facility_state(FALSE, 1)$neutralized)
  expect_false(facility_state(TRUE, 2)$neutralized)
  expect_false(facility_repair_ok("temporary", in_city = FALSE, levels_lost = 1))
  expect_true(facility_repair_ok("major", enemy_zoc = TRUE, weather = "sandstorm"))
})

test_that("22.32, 22.35, 22.37: repair at a temporary facility", {
  game <- repair_game(logistics = TRUE) |>
    add_custom_unit("2 Test", "Commonwealth", "C2006", strength_of("Matilda Mk.II", 4)) |>
    wreck("C2006", "Matilda Mk.II", 4) |>
    add_dump("C2006", "commonwealth", stores = 3, fuel = 10)
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2006", kind = "temporary repair facility", level = 1, max_level = 1, side = "commonwealth"))
  after <- repair_hex(game, "C2006", rolls = 1)
  expect_equal(stock(after, "C2006")$stores, 0)
  expect_equal(stock(after, "C2006")$fuel, 7)
  expect_equal(after$vehicles$toe, 2)
  hit <- set_mark(game, "C2006", "facility hit", 1, until = "stage")
  expect_error(repair_hex(hit, "C2006", rolls = 1), class = "rule_violation")
  expect_false(facility_repair_ok("temporary", in_city = FALSE, enemy_zoc = TRUE))
  expect_true(facility_repair_ok("temporary", in_city = TRUE, enemy_zoc = TRUE))
  expect_false(facility_repair_ok("temporary", weather = "rainstorm"))
  towed <- game
  towed$vehicles$towed_stage <- TRUE
  expect_equal(repair_hex(towed, "C2006", rolls = 1)$vehicles$toe, 4)
})

test_that("22.41, 22.42, 22.43: destroyed tanks", {
  expect_equal(repair_cost("tank", "destroyed", "major", 3), tibble::tibble(stores = 6, fuel = 6))
  expect_equal(repair_attempts("tank", "destroyed", "major", toe = 5, stores = 6, fuel = 20), 3)
  expect_error(repair("tank", "destroyed", "field", 1, 1), class = "rule_violation")
  game <- repair_game(logistics = TRUE) |>
    add_custom_unit("2 Test", "Commonwealth", "C2006", strength_of("Matilda Mk.II", 4)) |>
    wreck("C2006", "Matilda Mk.II", 3, "destroyed") |>
    add_dump("C2006", "commonwealth", stores = 10, fuel = 10)
  field <- repair_hex(game, "C2006", rolls = c(1, 1, 1))
  expect_equal(field$vehicles$toe, 3)
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2006", kind = "temporary repair facility", level = 1, max_level = 1, side = "commonwealth"))
  after <- repair_hex(game, "C2006", attempts = c(`Matilda Mk.II` = 2), rolls = c(1, 5))
  expect_equal(stock(after, "C2006")$stores, 6)
  expect_equal(after$vehicles$toe, 1)
  expect_true("22.43" %in% after$log$case)
  back <- after$units[after$units$category == "replacement", ]
  expect_equal(back$training, 99)
})

test_that("22.14, 22.33: Axis repairs by nation, captured vehicles apart", {
  mixed <- tibble::tibble(nation = c("German", "Italian", "German"), model = c("light truck", "light truck", "medium truck"),
                          status = c("broken down", "broken down", "captured"), toe = 2)
  expect_equal(repair_groups(mixed, "axis")$roll, c(1, 2, 3))
  expect_equal(repair_groups(dplyr::mutate(mixed, status = "broken down"), "commonwealth")$roll, c(1, 1, 1))
  expect_equal(repair_groups(mixed[1:2, ], "axis", "major")$roll, c(1, 2))
})

test_that("22.5: what comes back", {
  expect_equal(repaired_as("light truck"), "truck points")
  expect_equal(repaired_as("Pz II"), "replacement points without training")
})

test_that("22.61 to 22.66, 22.7: tank delivery squadrons", {
  values <- tank_delivery_squadron()
  expect_equal(values$units, c(3, 1))
  expect_equal(values$cpa[1], 25)
  expect_equal(c(values$reserve_toe[1], values$tow_toe[1], values$tow_cp[1], values$return_turns[1]), c(3, 3, 20, 8))
  expect_true(squadron_may_repair("Commonwealth", "Commonwealth"))
  expect_false(squadron_may_repair("Commonwealth", "German"))
  expect_false(squadron_may_repair("German", "Italian"))
  expect_false(squadron_may_repair("Commonwealth", "Commonwealth", towed = TRUE))
  expect_false(squadron_may_repair("Commonwealth", "Commonwealth", overextended = TRUE))
  expect_true(squadron_eliminated(TRUE, TRUE))
  expect_false(squadron_eliminated(FALSE, TRUE))
})

test_that("22.62, 22.65: a squadron repairs in the field and tows", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("1 TDS", "Commonwealth", "C2003", strength_of()[0, ], "tank recovery", 0) |>
    wreck("C2003", "Matilda Mk.II", 2, "destroyed") |>
    wreck("C2003", "Matilda Mk.II", 4)
  after <- repair_hex(game, "C2003", rolls = c(1, 2, 2))
  expect_equal(after$vehicles$toe[after$vehicles$status == "broken down"], 3)
  expect_equal(after$vehicles$toe[after$vehicles$status == "destroyed"], 1)
  towed <- squadron_tow(game, "1 TDS", "Matilda Mk.II", c("C2004", "C2005"), toe = 2)
  expect_equal(unit_of(towed, "1 TDS")$hex, "C2005")
  expect_equal(sum(towed$vehicles$toe[towed$vehicles$hex == "C2005"]), 2)
  expect_true("22.65" %in% towed$log$case)
  expect_error(squadron_tow(towed, "1 TDS", "Matilda Mk.II", "C2006", toe = 2), class = "rule_violation")
  expect_error(squadron_tow(game, "1 TDS", "Matilda Mk.II", "C2004", toe = 4), class = "rule_violation")
  late <- towed
  late$vehicles$towed_phase <- FALSE
  late$vehicles$towed_stage <- FALSE
  fixed <- repair_hex(late, "C2005", rolls = c(1, 1))
  expect_equal(fixed$vehicles$toe[fixed$vehicles$hex == "C2005"], 2)
})

test_that("22.62, 22.7: two squadrons in one hex repair like one, each only tanks of its own nation", {
  wrecked <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("1 TDS", "Commonwealth", "C2003", strength_of()[0, ], "tank recovery", 0) |>
    wreck("C2003", "Matilda Mk.II", 2, "destroyed")
  one <- repair_hex(wrecked, "C2003", rolls = c(1, 2))
  two <- add_custom_unit(wrecked, "2 TDS", "Commonwealth", "C2003", strength_of()[0, ], "tank recovery", 0)
  expect_identical(repair_hex(two, "C2003", rolls = c(1, 2))$vehicles, one$vehicles)
  expect_equal(squadron_may_repair(c("Commonwealth", "German"), "German"), c(FALSE, TRUE))
  expect_false(any(squadron_may_repair(c("Commonwealth", "German"), "German", captured = TRUE)))
})

test_that("22.63, 22.66: a squadron alone in an enemy zone of control is lost for eight game-turns", {
  game <- game_new(example_map(), turn = 10, strict = FALSE) |>
    add_custom_unit("1 TDS", "Commonwealth", "C2003", strength_of()[0, ], "tank recovery", 0) |>
    add_custom_unit("2 TDS", "Commonwealth", "C2008", strength_of()[0, ], "tank recovery", 0) |>
    add_custom_unit("Panzer", "German", "C2004", strength_of("Pz III H", 12), stacking = 2) |>
    edit_unit("2 TDS", cp_spent = 30)
  after <- check_squadrons(game)
  expect_false(unit_of(after, "1 TDS")$active)
  expect_true(all(c("22.63", "22.66") %in% after$log$case))
  expect_error(return_squadron(after, "1 TDS", "C2002"), class = "rule_violation")
  after$clock$turn <- 18
  expect_true(unit_of(return_squadron(after, "1 TDS", "C2002"), "1 TDS")$active)
})
