mined <- function() {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Panzer", "German", "C2003", strength_of("Pz III H", 5))
  game$works <- tibble::tibble(hex = "C2004", kind = "minefield", level = 1, max_level = 1, side = "commonwealth")
  game
}

test_that("26.15, 26.25: moving into an enemy minefield rolls for losses inside move_unit", {
  hit <- move_unit(mined(), "Panzer", c("C2003", "C2004"), rolls = 5)
  expect_equal(hit$units$hex, "C2004")
  expect_equal(sum(strength_in(hit, find_unit(hit, "Panzer"))$toe), 4)
  expect_true(all(c("26.15", "26.25") %in% hit$log$case))
  safe <- move_unit(mined(), "Panzer", c("C2003", "C2004"), rolls = 4)
  expect_equal(sum(strength_in(safe, find_unit(safe, "Panzer"))$toe), 5)
  led <- move_unit(add_custom_unit(mined(), "Pioniere", "German", "C2003", strength_of("m", 3, "German"), category = "engineer"),
                   "Panzer", c("C2003", "C2004"), engineers = TRUE, rolls = 6)
  expect_equal(sum(strength_in(led, find_unit(led, "Panzer"))$toe), 5)
  own <- mined()
  own$works$side <- "axis"
  free <- move_unit(own, "Panzer", c("C2003", "C2004"), rolls = 6)
  expect_false("26.25" %in% free$log$case)
})

test_that("8.72: move_by_rail works where road and railroad share a hexside", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Foot", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth"))
  path <- sprintf("C20%02d", 2:9)
  expect_true(all(c("road", "railroad") %in% example_map()$routes$type[example_map()$routes$from == "C2002"]))
  there <- move_by_rail(game, "Foot", path)
  expect_equal(there$units$hex, "C2009")
  expect_equal(there$units$cp_spent, 0)
  expect_equal(there$units, rail_move(game, "Foot", path)$units)
})

test_that("8.74, F135: a train passes friendly units on the line under A and none under B", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Foot", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Guard", "Commonwealth", "C2005", strength_of("m", 6, "Commonwealth"))
  path <- sprintf("C20%02d", 2:9)
  expect_equal(move_by_rail(game, "Foot", path)$units$hex[1], "C2009")
  expect_error(move_by_rail(set_rulings(game, F135 = "B"), "Foot", path), class = "rule_violation")
  expect_equal(move_by_rail(set_rulings(game, F135 = "B"), "Foot", sprintf("C20%02d", 2:5))$units$hex[1], "C2005")
})

test_that("9.0: overstacked() names exactly the hexes that stack_ok() refuses", {
  game <- game_new(example_map(), strict = FALSE)
  for (i in 1:9) game <- add_custom_unit(game, paste("Div", i), "German", "C2004", strength_of("Pz III H", 5), stacking = 5)
  game <- add_custom_unit(game, "Lone", "German", "C2006", strength_of("Pz III H", 5), stacking = 1)
  expect_false(stack_ok(game, "C2004"))
  expect_true(stack_ok(game, "C2006"))
  expect_equal(overstacked(game)$hex, "C2004")
})

test_that("the printed map places every named location on land and every port on the coast", {
  spots <- tidyr::unnest_longer(locations, "hex")
  spots <- spots[grepl("^[A-E][0-9]{4}$", spots$hex), ]
  found <- map_hexes[match(spots$hex, map_hexes$hex), ]
  expect_equal(nrow(spots), 36)
  expect_false(anyNA(found$terrain))
  expect_true(all(found$coastal[spots$port]))
  expect_true(all(found$terrain[spots$major_city] == "major city"))
})

test_that("the printed map is a map the engine reads", {
  map <- printed_map()
  expect_s3_class(map, "sandfront_map")
  expect_equal(nrow(map$hexes), nrow(map_hexes))
  expect_true(all(map$hexes$terrain %in% terrain$terrain[terrain$kind == "hex"]))
  expect_true(all(c(map$routes$from, map$routes$to) %in% map$hexes$hex))
  expect_true(all(map$sides$from %in% map$hexes$hex | map$sides$to %in% map$hexes$hex))
  expect_true(all(hex_distance(map$sides$from, map$sides$to) == 1))
  expect_true(all(hex_distance(map$routes$from, map$routes$to) == 1))
  expect_setequal(unique(map$sides$feature), c("escarpment", "slope", "ridge", "wadi", "major river", "minor river", "lake", "sea"))
  expect_equal(hex_terrain(map, "C4807"), "major city")
  expect_true(hex_same("A4834", "B4801"))
  expect_equal(sum(map$hexes$hex == "B4801"), 1)
  expect_equal(nrow(printed_map("C")$hexes), sum(map_hexes$section == "C"))
  step <- hexside(map, map_sides$from[map_sides$feature == "escarpment"][1], map_sides$to[map_sides$feature == "escarpment"][1])
  expect_true("down escarpment" %in% step$feature)
})

test_that("59.11: a scenario plays an operations stage on the printed map", {
  skip_on_cran()
  run <- simulate_game("Operation Crusader", stages = 1, seed = 2, map = printed_map(), moves = 2, budget = 3, max_units = 10, combat = FALSE, logistics = FALSE, air = FALSE)
  expect_equal(run$stages, 1)
  expect_true(run$ok, info = paste(run$invariants$check[!run$invariants$ok], run$invariants$detail[!run$invariants$ok], collapse = "; "))
  expect_gt(sum(run$units$on_map), 0)
})

test_that("59.11, 64.0: a scenario plays to its last stage and gets a result", {
  skip_on_cran()
  run <- simulate_game("The Last Chance", stages = Inf, seed = 1, max_units = 12, combat = TRUE, logistics = FALSE, air = FALSE)
  expect_true(run$finished)
  expect_equal(run$stages, 3)
  expect_true(run$ok, info = paste(run$invariants$check[!run$invariants$ok], run$invariants$detail[!run$invariants$ok], collapse = "; "))
  expect_gt(run$combats, 0)
  expect_true("winner" %in% names(run$result))
})

test_that("41.37, 22.34: bombing a fortification outside a major city marks the hex for repair", {
  game <- game_new(example_map(), air = TRUE, strict = FALSE) |>
    add_planes("He. 111", 12, "C2009", "German", "KG 26") |>
    add_planes("He. 111", 12, "C2009", "German", "KG 27")
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2004", kind = "fortification", level = 2, max_level = 2, side = "commonwealth"))
  field <- fly_mission(game, "KG 26", "C2004", "bomb") |> drop_bombs("KG 26", "fortification", roll = 66)
  expect_equal(sandfront:::get_mark(field, "C2004", "facility hit"), 1)
  city <- fly_mission(game, "KG 27", "C2001", "bomb") |> drop_bombs("KG 27", "fortification", roll = 66)
  expect_equal(sandfront:::get_mark(city, "C2001", "facility hit"), 0)
})

test_that("47.23: without the logistics game a readied squadron draws abstract supply once a stage", {
  game <- game_new(example_map(), air = TRUE, strict = FALSE) |>
    add_supply_unit("C2002", "commonwealth", kind = "depot", name = "D1") |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn", refitted = 0, fuelled = 0) |>
    add_sgsu("33 Sqn", "C2002")
  before <- supply_units(game)$fuel
  once <- ready_planes(game, "33 Sqn", roll = 3)
  expect_true("47.23" %in% once$log$case)
  expect_lt(supply_units(once)$fuel, before)
  expect_equal(sandfront:::get_mark(once, "33 Sqn", "abstract supply"), 1)
  again <- ready_planes(once, "33 Sqn", roll = 3)
  expect_equal(sum(again$log$case == "47.23"), 1)
})

test_that("the traced roads of the printed map are one connected network", {
  roads <- map_routes[map_routes$type == "road", ]
  reached <- roads$from[1]
  repeat {
    more <- unique(c(reached, roads$to[roads$from %in% reached], roads$from[roads$to %in% reached]))
    if (length(more) == length(reached)) break
    reached <- more
  }
  expect_setequal(reached, unique(c(roads$from, roads$to)))
  expect_true(all(c("unbuilt", "open") %in% map_routes$state))
  tracks <- map_routes[map_routes$type == "track", ]
  expect_true(all(hex_distance(tracks$from, tracks$to) == 1))
  expect_true(all(c("swamp", "heavy vegetation") %in% map_hexes$terrain))
  expect_true(all(c("village", "bir", "oasis") %in% map_hexes$place))
})

test_that("the dotted line of sheet C divides the map into Libya and Egypt", {
  region <- function(hex) map_hexes$region[match(hex, map_hexes$hex)]
  expect_equal(region(c("A2629", "C4807", "C4021", "D3714", "E1930")), c("Libya", "Libya", "Egypt", "Egypt", "Egypt"))
  expect_false(anyNA(map_hexes$region))
})

test_that("8.42: the ruling on roads over escarpments is asked anew in each game", {
  map <- example_map()
  map$routes <- rbind(map$routes, tibble::tibble(from = "C2208", to = "C2207", type = "road", state = "open"))
  ask <- function(choice) rlang::with_options(sandfront.rulings = list(F102 = choice), path_cost(map, c("C2208", "C2207"), "motorized")$allowed)
  expect_false(ask("B"))
  expect_true(ask("A"))
  expect_false(ask("B"))
})

test_that("61.8: villages printed in Egypt count towards the two of a strategic victory", {
  game <- game_new(printed_map(), strict = FALSE)
  game$options$scenario <- "The Race for Tobruk"
  for (hex in c("C4807", "C4321", "A4827")) game <- add_custom_unit(game, paste("At", hex), "German", hex, strength_of("Pz III H", 6))
  spots <- map_hexes$hex[map_hexes$place %in% "village" & map_hexes$region == "Egypt" & !map_hexes$hex %in% unlist(locations$hex)][1:2]
  expect_equal(victory(game)$level, "decisive")
  for (hex in spots) game <- add_custom_unit(game, paste("At", hex), "German", hex, strength_of("Pz III H", 6))
  expect_equal(victory(game)$level, "strategic")
})

test_that("the first column of sheet B is read from sheet B, not from the paper edge of sheet A", {
  seam <- map_hexes[map_hexes$hex %in% c("B0201", "B0401", "B0601", "B1001"), ]
  expect_equal(unique(seam$terrain), "desert")
})
