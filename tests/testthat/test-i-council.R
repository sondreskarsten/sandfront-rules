link <- function(map, a, b, type) map$routes$state[map$routes$type == type & ((map$routes$from == a & map$routes$to == b) | (map$routes$from == b & map$routes$to == a))]

test_that("61.6, 62.5, 63.71, 63.72: each scenario starts with its roads and railroad", {
  at <- function(name) scenario_game(name, printed_map(), strict = FALSE)
  graziani <- at("Graziani's Offensive")
  expect_equal(link(graziani$map, "C4021", "C3922", "road"), "unbuilt")
  race <- at("The Race for Tobruk")
  expect_equal(link(race$map, "C4021", "C3922", "road"), "open")
  expect_equal(link(race$map, "C4807", "C4707", "road"), "open")
  expect_equal(link(race$map, "D2001", "D2002", "road"), "unbuilt")
  expect_false(sandfront:::rail_connected(race, "D3714", "C3531"))
  crusader <- at("Operation Crusader")
  expect_equal(link(crusader$map, "D2001", "D2002", "road"), "open")
  expect_equal(link(crusader$map, "D1901", "D2001", "road"), "unbuilt")
  expect_true(sandfront:::rail_connected(crusader, "D3714", "C3430"))
  expect_false(sandfront:::rail_connected(crusader, "C3430", "C3429"))
  expect_equal(water_source(crusader, "C3029", "commonwealth"), "unlimited")
  retreat <- at("The Long Retreat")
  expect_false("unbuilt" %in% retreat$map$routes$state)
  expect_false(sandfront:::rail_connected(retreat, "D3714", "E3002"))
  expect_setequal(retreat$works$hex[retreat$works$kind == "destroyed railroad"], c("E3001", "E3101", "D3133"))
})

test_that("24.51, 24.52: a bombed road is a track until it is rebuilt", {
  game <- game_new(example_map(), strict = FALSE)
  road <- example_map()$routes
  road <- road[road$type == "road", ]
  hex <- road$to[1]
  torn <- sandfront:::tear_road(game, hex)
  torn$works <- dplyr::bind_rows(torn$works, tibble::tibble(hex = hex, kind = "destroyed road", level = 0, max_level = 1, side = "axis"))
  expect_equal(route_between(torn$map, road$from[1], hex), "track")
  expect_equal(sandfront:::line_state(torn, hex, "road"), "destroyed")
  expect_equal(route_between(sandfront:::open_road(torn, hex)$map, road$from[1], hex), "road")
})

test_that("24.53: a stretch of road opens only between hexes that are both built", {
  game <- game_new(printed_map(), strict = FALSE)
  middle <- sandfront:::open_road(game, "C3823")
  expect_equal(link(middle$map, "C3822", "C3823", "road"), "unbuilt")
  both <- sandfront:::open_road(middle, "C3822")
  expect_equal(link(both$map, "C3822", "C3823", "road"), "open")
  expect_equal(link(both$map, "C3823", "C3824", "road"), "unbuilt")
  expect_equal(link(sandfront:::open_road(game, "C3922")$map, "C4021", "C3922", "road"), "open")
})

test_that("8.71, 52.22: the line from Benghazi to Barce does not work", {
  game <- game_new(printed_map(), strict = FALSE)
  expect_false("A4429" %in% sandfront:::rail_hexes(game))
  expect_true("D3714" %in% sandfront:::rail_hexes(game))
})

test_that("29.56: a road through swamp costs a track in a rainstorm, or is closed under F163", {
  wet <- step_cost("swamp", route = "road", weather = "rainstorm")
  expect_equal(c(wet$cp, wet$breakdown), c(1, 2))
  local_rulings(list(F163 = "B"))
  expect_false(step_cost("swamp", route = "road", weather = "rainstorm")$allowed)
})

test_that("8.15, 18.22: legal_moves() offers only what move_unit() takes", {
  where <- function(game) game$units$hex[game$units$name == "Me"]
  mover <- function(hex) add_custom_unit(game_new(example_map(), strict = FALSE), "Me", "Commonwealth", hex, strength_of("Matilda Mk.II", 4))
  caught <- mover("C1801") |> add_custom_unit("Foe", "German", "C1902", strength_of("Pz III H", 6), stacking = 2)
  expect_false(any(c("C1802", "C1901") %in% legal_moves(caught, "Me", 5)$hex))
  open <- mover("C2005") |> add_custom_unit("Foe", "German", "C2003", strength_of("Pz III H", 6), stacking = 2)
  for (game in list(caught, open)) {
    offered <- setdiff(legal_moves(game, "Me", 6)$hex, where(game))
    near <- offered[hex_distance(where(game), offered) == 1]
    near <- near[purrr::map_lgl(near, \(h) path_cost(game$map, c(where(game), h))$allowed)]
    for (hex in near) expect_no_error(move_unit(game, "Me", c(where(game), hex)))
  }
  reserve <- edit_unit(mover("C2001"), "Me", reserve = 1)
  expect_true(all(hex_distance("C2001", legal_moves(reserve, "Me")$hex) <= 1))
  expect_equal(legal_moves(edit_unit(mover("C2001"), "Me", reserve = 2), "Me")$hex, "C2001")
})

test_that("59.2: set-up stays on land and away from the enemy", {
  race <- scenario_game("The Race for Tobruk", printed_map())
  expect_error(place_setup(race, 1, "A1916"), class = "rule_violation")
  foe <- add_custom_unit(race, "Foe", "Commonwealth", "A1816", strength_of("Matilda Mk.II", 4))
  expect_error(place_setup(foe, 1, "A1816", race$setup$units[[1]][1]), "8.13", class = "rule_violation")
})

test_that("20.11: reinforcements arrive in a simulated game", {
  game <- game_new(printed_map(), turn = 28, stage = 2)
  while (sandfront:::current_step(game)$key != "arrival") game <- advance(game)
  all <- sandfront:::random_arrivals(game)
  expect_gt(nrow(all$units), 0)
  expect_equal(nrow(overstacked(all)), 0)
  none <- sandfront:::random_arrivals(game, c(axis = 0, commonwealth = 0))
  expect_equal(unique(none$units$category), "truck")
})

test_that("9.33: random moves of a simulated game leave a full road instead of stopping", {
  skip_on_cran()
  run <- simulate_game("Operation Crusader", stages = 1, seed = 1, moves = 40, budget = 8, combat = FALSE, logistics = FALSE, air = FALSE)
  expect_true(run$ok)
})

test_that("64.72: an Axis unit in Tripoli stands on its own line of supply", {
  game <- game_new(example_map(), turn = 40, strict = FALSE, logistics = TRUE)
  expect_false(sandfront:::axis_in_supply(game))
  expect_true(sandfront:::axis_in_supply(add_custom_unit(game, "Landed", "German", "Tripoli", strength_of("Pz III H", 6))))
})

test_that("8.85: units landed in Tripoli march onto the map in a simulated game", {
  game <- game_new(printed_map(), turn = 30, strict = FALSE) |> add_custom_unit("Landed", "German", "Tripoli", strength_of("Pz III H", 6))
  expect_match(sandfront:::carry_out(game, sandfront:::random_orders$move_to_map(game, "axis")[[1]])$state$units$hex, "^in transit|^A28")
})

test_that("a unit without strength points of its own joins the game without a warning", {
  bare <- order_of_battle$unit_id[!order_of_battle$unit_id %in% sandfront:::unit_strength(order_of_battle$unit_id, 111)$unit_id][1]
  expect_no_warning(game <- add_units(game_new(example_map()), bare))
  expect_equal(game$units$max_toe, 0)
})

test_that("64.71: with logistics the capitals need a dump within 90 truck movement points", {
  game <- game_new(printed_map(), turn = 50, strict = FALSE, logistics = TRUE)
  game$options$scenario <- "Full campaign"
  game <- sandfront:::set_mark(game, "axis", "capitals held", 2, "game") |> add_custom_unit("Pz", "German", "E3613", strength_of("Pz III H", 6))
  expect_false(victory(game, axis_supply_line = TRUE)$level == "outright")
  expect_equal(victory(add_dump(game, "E1930", "axis", stores = 5) |> add_dump("E3613", "axis", stores = 5), axis_supply_line = TRUE)$level, "outright")
})
