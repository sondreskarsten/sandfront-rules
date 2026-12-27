foreign_cases <- c("29.61")

sound <- function(run) {
  checks <- run$invariants
  cases <- checks$check == "logged cases are known"
  unknown <- unlist(strsplit(checks$detail[cases & !checks$ok], ", "))
  all(checks$ok[!cases]) && all(unknown %in% foreign_cases)
}

for (name in scenario_list()$name) {
  test_that(paste0("59.11: one operations stage of ", name, " keeps every invariant"), {
    skip_on_cran()
    run <- simulate_game(name, stages = 1, seed = 7, moves = 2, budget = 3, max_units = 12, combat = FALSE, logistics = FALSE, air = FALSE)
    expect_equal(run$stages, 1)
    expect_setequal(unique(run$invariants$check),
                    c("unit numbers are unique", "no strength below zero", "no supplies below zero", "units on the map or in a box",
                      "one side in a hex", "stacking limits hold", "clock moves forward", "cargo fits its trucks",
                      "no supplies with a unit out of play", "no more planes ready than there are", "logged cases are known"))
    expect_true(sound(run), info = paste(run$invariants$check[!run$invariants$ok], run$invariants$detail[!run$invariants$ok], collapse = "; "))
    expect_gt(sum(run$units$on_map + run$units$in_box), 0)
    expect_equal(sum(run$units$set_aside), 0)
    expect_true(all(run$game$log$case[!run$game$log$case %in% foreign_cases] %in% rules$id |
                      sub("\\.0$", "", run$game$log$case[!run$game$log$case %in% foreign_cases]) %in% as.character(rules$section)))
  })
}

test_that("59.11: the same seed gives the same game", {
  one <- simulate_game("The Race for Tobruk", seed = 3, moves = 2, budget = 3, max_units = 8, combat = FALSE, logistics = FALSE, air = FALSE)
  two <- simulate_game("The Race for Tobruk", seed = 3, moves = 2, budget = 3, max_units = 8, combat = FALSE, logistics = FALSE, air = FALSE)
  expect_equal(one$game$units$hex, two$game$units$hex)
  expect_equal(one$moves, two$moves)
})

test_that("59.11: on the invented example map the scenario units are set aside, not played", {
  run <- simulate_game("The Race for Tobruk", map = example_map(), moves = 1, budget = 2, max_units = 8, combat = FALSE, logistics = FALSE, air = FALSE)
  expect_lte(sum(run$units$on_map), sum(run$orders$played[run$orders$action == "place_setup_trucks"]))
  expect_false(any(run$game$units$category != "truck" & run$game$units$hex %in% run$game$map$hexes$hex))
  expect_gt(sum(run$units$set_aside), 0)
  expect_gt(run$units$in_box[run$units$side == "axis"], 0)
  expect_true(sound(run))
})

test_that("59.11: each invariant reports the state that breaks it", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Foot", "Italian", "C2002", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Tanks", "Commonwealth", "C2004", strength_of("Matilda Mk.II", 4)) |>
    add_dump("C2004", "commonwealth", stores = 5)
  failed <- function(state, since = NULL) {
    found <- game_invariants(state, since)
    found$check[!found$ok]
  }
  expect_equal(failed(game), character())
  twin <- game
  twin$units$unit_id[2] <- twin$units$unit_id[1]
  expect_true("unit numbers are unique" %in% failed(twin))
  weak <- game
  weak$strength$toe[1] <- -1
  expect_equal(failed(weak), "no strength below zero")
  dry <- game
  dry$supplies$stores[1] <- -2
  expect_equal(failed(dry), "no supplies below zero")
  lost <- game
  lost$units$hex[1] <- "C9999"
  expect_equal(failed(lost), "units on the map or in a box")
  boxed <- game
  boxed$units$hex[1] <- "Tripoli"
  expect_equal(failed(boxed), character())
  mixed <- game
  mixed$units$hex[2] <- "C2002"
  expect_equal(failed(mixed), "one side in a hex")
  crowd <- game
  crowd$units$stacking[1] <- 60
  expect_equal(failed(crowd), "stacking limits hold")
  expect_equal(failed(game, since = game), "clock moves forward")
  column <- game |>
    add_custom_unit("Column", "Commonwealth", "C2004", category = "truck", trucks = c(0, 2, 0)) |>
    add_dump("C2004", "commonwealth", fuel = 240)
  loaded <- load_supplies(column, "Column", fuel = 240)
  expect_equal(failed(loaded), character())
  heavy <- loaded
  heavy$units$medium[heavy$units$name == "Column"] <- 1
  expect_equal(failed(heavy), "cargo fits its trucks")
  gone <- loaded
  gone$units$active[gone$units$name == "Column"] <- FALSE
  expect_equal(failed(gone), "no supplies with a unit out of play")
  winged <- add_planes(game, "Hurricane Mk. I", 4, "C2004")
  winged$planes$armed <- 5
  expect_equal(failed(winged), "no more planes ready than there are")
  expect_equal(failed(advance(game), since = game), character())
  odd <- sandfront:::note(game, "99.99", "no such case")
  expect_equal(failed(odd), "logged cases are known")
  found <- game_invariants(odd)
  expect_equal(found$detail[found$check == "logged cases are known"], "99.99")
  expect_equal(failed(sandfront:::note(game, "59.0", "a section")), character())
})

test_that("59.2: the open map gives every starting hex clear ground around it", {
  game <- scenario_game("The Race for Tobruk")
  open <- open_map(game)
  starts <- unique(game$units$hex[grepl("^[A-E][0-9]{4}$", game$units$hex)])
  expect_true(all(starts %in% open$hexes$hex))
  expect_true(all(open$hexes$terrain %in% c("clear", "major city")))
  expect_equal(unique(open$hexes$region), "open map, not the game map")
})

test_that("9.33: a random move goes off a full road instead of over it", {
  game <- game_new(example_map(), strict = FALSE)
  road <- example_map()$routes
  hex <- road$to[road$type == "road"][1]
  from <- road$from[road$type == "road"][1]
  for (i in 1:3) game <- add_custom_unit(game, paste("Block", i), "German", hex, strength_of("Pz III H", 6), stacking = 2)
  game <- add_custom_unit(game, "Mover", "German", from, strength_of("Pz III H", 6))
  expect_equal(sandfront:::crowded_roads(game, "Mover", hex), hex)
  expect_error(move_unit(game, "Mover", c(from, hex)), class = "rule_violation")
  expect_no_error(move_unit(game, "Mover", c(from, hex), off_road = hex))
})
