foot <- function(n = 6) strength_of("m", n, "Commonwealth")
tanks <- function(n = 9) strength_of("Pz III H", n)
at_step <- function(game, key, side = "commonwealth") {
  game$options$strict <- TRUE
  game$clock$player_a <- side
  game$clock$step <- which(sequence_of_play()$key == key & sequence_of_play()$player %in% "A")[1]
  game$clock$stage <- 1
  game
}
base_game <- function() game_new(example_map(), strict = FALSE)

test_that("8.72: a Commonwealth stack goes any distance along the railroad in the rail movement phase", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2002", foot())
  path <- sprintf("C20%02d", 2:9)
  there <- rail_move(game, "Foot", path)
  expect_equal(there$units$hex, "C2009")
  expect_equal(there$units$cp_spent, 0)
  expect_equal(tail(there$log$case, 1), "8.72")
  expect_equal(there$marks$value[there$marks$mark == "by rail"], 1)
  expect_error(rail_move(at_step(game, "movement"), "Foot", path), class = "rule_violation")
  expect_no_error(rail_move(at_step(game, "rail"), "Foot", path))
})

test_that("8.71: only the Commonwealth moves units on the railroad", {
  game <- base_game() |>
    add_custom_unit("Panzer", "German", "C2002", tanks())
  err <- expect_error(rail_move(game, "Panzer", c("C2002", "C2003")), class = "rule_violation")
  expect_equal(err$case, "8.71")
})

test_that("8.73: the units start on the line, have spent nothing and meet no enemy", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2002", foot())
  err <- expect_error(rail_move(edit_unit(game, "Foot", cp_spent = 1), "Foot", c("C2002", "C2003")), class = "rule_violation")
  expect_equal(err$case, "8.73")
  expect_error(rail_move(game, "Foot", c("C2003", "C2004")), class = "rule_violation")
  foe <- add_custom_unit(game, "Brigade", "German", "C2106", tanks(), stacking = 2)
  expect_true("C2006" %in% controlled_hexes(foe, "axis"))
  err <- expect_error(rail_move(foe, "Foot", sprintf("C20%02d", 2:6)), class = "rule_violation")
  expect_equal(err$case, "8.73")
  expect_no_error(rail_move(foe, "Foot", sprintf("C20%02d", 2:4)))
})

test_that("8.74: one stack goes east and one west in a stage", {
  game <- base_game() |>
    add_custom_unit("One", "Commonwealth", "C2002", foot()) |>
    add_custom_unit("Two", "Commonwealth", "C2003", foot()) |>
    add_custom_unit("Three", "Commonwealth", "C2008", foot()) |>
    rail_move("One", c("C2002", "C2003", "C2004"))
  err <- expect_error(rail_move(game, "Two", c("C2003", "C2004")), class = "rule_violation")
  expect_equal(err$case, "8.74")
  expect_equal(rail_move(game, "Three", c("C2008", "C2007"))$units$hex[3], "C2007")
})

test_that("8.77, 9.31: a train sets no unit down in a full hex", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2002", foot())
  limit <- stacking_limit(example_map()$hexes$terrain[example_map()$hexes$hex == "C2004"])
  game <- add_custom_unit(game, "Division", "Commonwealth", "C2004", foot(), stacking = limit)
  err <- expect_error(rail_move(game, "Foot", c("C2002", "C2003", "C2004")), class = "rule_violation")
  expect_equal(err$case, "9.31")
  expect_equal(unit_of(rail_move(game, "Foot", c("C2002", "C2003")), "Foot")$hex, "C2003")
})

test_that("8.75: rail movement carries at most two stacking points", {
  game <- base_game() |>
    add_custom_unit("Big", "Commonwealth", "C2002", foot(), stacking = 3) |>
    add_custom_unit("One", "Commonwealth", "C2002", foot()) |>
    add_custom_unit("Two", "Commonwealth", "C2002", foot())
  err <- expect_error(rail_move(game, "Big", c("C2002", "C2003")), class = "rule_violation")
  expect_equal(err$case, "8.75")
  expect_equal(rail_move(game, c("One", "Two"), c("C2002", "C2003"))$units$hex, c("C2002", "C2003", "C2003"))
})

test_that("8.76: destroyed and unbuilt rail hexes carry no trains", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2002", foot())
  err <- expect_error(rail_move(game, "Foot", c("C2002", "C2102")), class = "rule_violation")
  expect_equal(err$case, "8.76")
  torn <- game
  torn$works <- dplyr::bind_rows(torn$works, tibble::tibble(hex = "C2003", kind = "destroyed railroad", level = 1, max_level = 1, side = "axis"))
  expect_error(rail_move(torn, "Foot", c("C2002", "C2003", "C2004")), class = "rule_violation")
  unbuilt <- game
  unbuilt$map$routes$state[unbuilt$map$routes$type == "railroad" & unbuilt$map$routes$from == "C2003"] <- "unbuilt"
  expect_error(rail_move(unbuilt, "Foot", c("C2002", "C2003", "C2004")), class = "rule_violation")
})

test_that("8.78: no rail hex west of one held by an Axis combat unit is used", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2002", foot()) |>
    add_custom_unit("East", "Commonwealth", "C2009", foot()) |>
    add_custom_unit("Panzer", "German", "C2007", tanks())
  err <- expect_error(rail_move(game, "Foot", c("C2002", "C2003")), class = "rule_violation")
  expect_equal(err$case, "8.78")
  expect_equal(rail_move(game, "East", c("C2009", "C2010"))$units$hex[2], "C2010")
})

test_that("8.89: stages between the boxes follow the chart", {
  rows <- charts[["8.89"]]$rows
  expect_equal(unlist(rows[[1]][1:2]), c("Tunis", "Gabes"))
  expect_equal(off_map_stages("Tunis", "Gabes", cpa = 25), rows[[1]][[3]][[1]])
  expect_equal(off_map_stages("Tunis", "Gabes", cpa = 20), rows[[1]][[3]][[2]])
  expect_equal(off_map_stages("Tunis", "Gabes", cpa = 10), rows[[1]][[3]][[3]])
  expect_equal(off_map_stages("Tunis", "Tripoli", cpa = 14), 8)
})

test_that("8.83, 8.84: a unit that covers the distance in one stage is placed there and spends its allowance", {
  game <- base_game() |>
    add_custom_unit("Pz", "German", "Tripoli", tanks(5))
  cpa <- unit_cpa(game, "Pz")
  moved <- off_map_move(game, "Pz", "Tripolitania")
  expect_equal(moved$units$hex, "Tripolitania")
  expect_equal(moved$units$cp_spent, cpa)
  expect_equal(moved$units$cohesion, 0)
  expect_equal(moved$units$bp, 0)
  expect_equal(tail(moved$log$case, 1), "8.84")
  err <- expect_error(off_map_move(moved, "Pz", "Nofilia"), class = "rule_violation")
  expect_equal(err$case, "8.83")
})

test_that("8.84: a slower unit waits in transit, may turn back, and arrives after the stages of the chart", {
  game <- base_game() |>
    add_custom_unit("Foot", "Italian", "Gabes", strength_of("s", 6, "Italian"))
  expect_equal(off_map_stages("Gabes", "Tripoli", cpa = unit_cpa(game, "Foot")), 3)
  rested <- function(g) edit_unit(g, "Foot", cp_spent = 0)
  one <- off_map_move(game, "Foot", "Tripoli")
  expect_equal(one$units$hex, "in transit from Gabes to Tripoli")
  expect_equal(in_transit(one, "Foot")$done, 1)
  expect_equal(in_transit(one, "Foot")$needed, 3)
  back <- off_map_move(rested(one), "Foot", "Gabes")
  expect_equal(back$units$hex, "Gabes")
  three <- one |> rested() |> off_map_move("Foot", "Tripoli") |> rested() |> off_map_move("Foot", "Tripoli")
  expect_equal(three$units$hex, "Tripoli")
  expect_equal(nrow(in_transit(three, "Foot")), 0)
  err <- expect_error(off_map_move(rested(one), "Foot", "Tunis"), class = "rule_violation")
  expect_equal(err$case, "8.84")
})

test_that("8.82: no Commonwealth land unit enters the boxes", {
  game <- base_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2002", foot())
  err <- expect_error(off_map_move(game, "Foot", "Tripolitania"), class = "rule_violation")
  expect_equal(err$case, "8.82")
})

test_that("8.85: units leave the map from A2802 and enter there, five stacking points to a hex", {
  hexes <- tibble::tibble(hex = sprintf("A28%02d", 2:6), terrain = "clear")
  road <- tibble::tibble(from = c("A2802", "A2803"), to = c("A2803", "A2804"), type = "road")
  game <- game_new(campaign_map(hexes, routes = road), strict = FALSE) |>
    add_custom_unit("Leaver", "German", "A2803", tanks(5)) |>
    add_custom_unit("Comer", "German", "Tripolitania", tanks(5)) |>
    add_custom_unit("Division", "German", "A2802", tanks(5), stacking = 5)
  err <- expect_error(off_map_move(game, "Leaver", "Tripolitania"), class = "rule_violation")
  expect_equal(err$case, "8.85")
  out <- off_map_move(edit_unit(game, "Leaver", hex = "A2802"), "Leaver", "Tripolitania")
  expect_equal(out$units$hex[1], "Tripolitania")
  inward <- off_map_move(game, "Comer", "Nofilia")
  expect_equal(inward$units$hex[2], "A2803")
  empty <- off_map_move(edit_unit(game, "Division", hex = "A2806"), "Comer", "Nofilia")
  expect_equal(empty$units$hex[2], "A2802")
})

test_that("8.85: an entering unit goes on along the road until a hex has room, short of the enemy", {
  hexes <- tibble::tibble(hex = sprintf("A28%02d", 2:20), terrain = "clear")
  road <- tibble::tibble(from = sprintf("A28%02d", 2:19), to = sprintf("A28%02d", 3:20), type = "road")
  game <- game_new(campaign_map(hexes, routes = road), strict = FALSE) |>
    add_custom_unit("Comer", "German", "Tripolitania", tanks(5))
  for (hex in sprintf("A28%02d", 2:14)) game <- add_custom_unit(game, hex, "German", hex, tanks(5), stacking = 5)
  expect_equal(unit_of(off_map_move(game, "Comer", "Nofilia"), "Comer")$hex, "A2815")
  blocked <- add_custom_unit(game, "Foe", "Commonwealth", "A2815", tanks(5))
  err <- expect_error(off_map_move(blocked, "Comer", "Nofilia"), class = "rule_violation")
  expect_equal(err$case, "8.85")
})

test_that("8.87: the boxes have no stacking limit", {
  game <- base_game()
  for (i in 1:9) game <- add_custom_unit(game, paste("Div", i), "German", "Tripoli", tanks(5), stacking = 5)
  expect_true(stack_ok(game, "Tripoli"))
  expect_equal(nrow(overstacked(game)), 0)
})

test_that("8.89: distances between the boxes are read by allowance", {
  expect_equal(off_map_stages("Tripoli", "Tripolitania", cpa = 25), 1)
  expect_equal(off_map_stages("Tripoli", "Tripolitania", cpa = 8), 3)
})

test_that("8.83, 8.84, 8.88: a motorized unit takes the fuel of the whole way from the dump of its box", {
  rested <- function(g) edit_unit(g, "Pz", cp_spent = 0)
  start <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Pz", "German", "Tripoli", strength_of("Pz III H", 5))
  game <- add_dump(start, "Tripoli", "axis", fuel = 1000)
  fuel <- function(state) sum(state$supplies$fuel)
  one <- fuel(game) - fuel(off_map_move(game, "Pz", "Tripolitania"))
  moved <- off_map_move(game, "Pz", "Nofilia")
  expect_gt(one, 0)
  expect_equal(fuel(game) - fuel(moved), 2 * one)
  expect_equal(fuel(off_map_move(rested(moved), "Pz", "Nofilia")), fuel(moved))
  expect_equal(fuel(off_map_move(rested(moved), "Pz", "Tripoli")), fuel(moved))
  expect_error(off_map_move(start, "Pz", "Nofilia"), class = "rule_violation")
})
