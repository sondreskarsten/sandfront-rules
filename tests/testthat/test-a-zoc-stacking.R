foot <- function(n = 6) strength_of("m", n, "Commonwealth")
tanks <- function(n = 9) strength_of("Pz III H", n)
base_game <- function() game_new(example_map(), strict = FALSE)

test_that("10.11, 10.14, 10.15: who exerts a zone of control", {
  expect_true(exerts_zoc(stacking = 2, raw_defence = 10))
  expect_false(exerts_zoc(stacking = 1, raw_defence = 50))
  expect_false(exerts_zoc(stacking = 5, raw_defence = 9))
  expect_false(exerts_zoc(stacking = 2, raw_defence = 30, cohesion = -26))
  expect_true(exerts_zoc(stacking = 2, raw_defence = 30, cohesion = -25))
})

test_that("10.0: the zone of control is the six hexes around the unit", {
  game <- base_game() |>
    add_custom_unit("Brigade", "German", "C2104", tanks(), stacking = 2)
  expect_setequal(controlled_hexes(game, "axis"), hex_neighbours("C2104"))
  expect_true(exerts_zoc_into(game, "C2103", "axis"))
  expect_false(exerts_zoc_into(game, "C2101", "axis"))
})

test_that("10.11: two battalions in a hex exert a zone, one does not, and truck convoys never do", {
  game <- base_game() |>
    add_custom_unit("I", "German", "C2104", tanks())
  expect_length(controlled_hexes(game, "axis"), 0)
  two <- add_custom_unit(game, "II", "German", "C2104", tanks())
  expect_length(controlled_hexes(two, "axis"), 6)
  trucks <- add_custom_unit(game, "Convoy", "German", "C2104", trucks = c(0, 30, 0))
  expect_length(controlled_hexes(trucks, "axis"), 0)
})

test_that("10.11: a headquarters exerts a zone only with combat units attached", {
  game <- base_game() |>
    add_custom_unit("HQ", "German", "C2104", category = "headquarters", stacking = 2) |>
    add_custom_unit("I", "German", "C2104", tanks())
  expect_length(controlled_hexes(edit_unit(game, "I", hex = "C2110"), "axis"), 0)
  ids <- game$units$unit_id
  joined <- edit_unit(game, ids[2], attached_to = ids[1])
  expect_length(controlled_hexes(joined, "axis"), 6)
})

test_that("10.14: units at cohesion -26 exert no zone of control", {
  game <- base_game() |>
    add_custom_unit("Brigade", "German", "C2104", tanks(), stacking = 2) |>
    edit_unit("Brigade", cohesion = -26)
  expect_length(controlled_hexes(game, "axis"), 0)
})

test_that("10.21: zones do not cross escarpments or reach where the unit cannot go", {
  game <- base_game() |>
    add_custom_unit("Brigade", "German", "C2208", tanks(), stacking = 2)
  expect_false("C2207" %in% controlled_hexes(game, "axis"))
  marsh <- base_game() |>
    add_custom_unit("Brigade", "German", "C1805", tanks(), stacking = 2)
  expect_false("C1905" %in% controlled_hexes(marsh, "axis"))
  track <- base_game() |>
    add_custom_unit("Brigade", "German", "C1904", tanks(), stacking = 2)
  expect_true("C1905" %in% controlled_hexes(track, "axis"))
})

test_that("10.26: a friendly combat unit cancels an enemy zone of control for movement", {
  game <- base_game() |>
    add_custom_unit("Brigade", "German", "C2104", tanks(), stacking = 2) |>
    add_custom_unit("Foot", "Commonwealth", "C2103", foot())
  expect_true("C2103" %in% controlled_hexes(game, "axis"))
  expect_false("C2103" %in% enemy_controlled(game, "commonwealth"))
  expect_true("C2105" %in% enemy_controlled(game, "commonwealth"))
  expect_false("C2105" %in% enemy_controlled(game, "axis"))
})

test_that("10.27: opposing units may each be in the zone of the other", {
  game <- base_game() |>
    add_custom_unit("Brigade", "German", "C2104", tanks(), stacking = 2) |>
    add_custom_unit("Tank Bde", "Commonwealth", "C2105", strength_of("Matilda Mk.II", 6), stacking = 2)
  game$map$sides <- game$map$sides[0, ]
  expect_true("C2105" %in% controlled_hexes(game, "axis"))
  expect_true("C2104" %in% controlled_hexes(game, "commonwealth"))
})

test_that("10.32: artillery, pinned units and the non-phasing player have no duty to attack", {
  expect_true(must_attack("infantry"))
  expect_false(must_attack("artillery"))
  expect_false(must_attack("anti-tank"))
  expect_false(must_attack("headquarters"))
  expect_false(must_attack("tank", pinned = TRUE))
  expect_false(must_attack("tank", phasing = FALSE))
})

test_that("10.31, 10.33, 10.35: what meets the duty to attack a hex", {
  expect_false(duty_met())
  expect_true(duty_met(held_off = TRUE))
  expect_true(duty_met(assaulted = TRUE))
  expect_true(duty_met(barraged = TRUE))
  expect_true(duty_met(probe_differential = -4))
  expect_false(duty_met(probe_differential = -5))
})

test_that("10.34: eleven battalions need eleven barrage points to be held off", {
  expect_true(holds_off(points = 11, stacking = rep(1, 11), category = rep("infantry", 11)))
  expect_false(holds_off(points = 10, stacking = rep(1, 11), category = rep("infantry", 11)))
})

test_that("9.12, 9.16: what a counter counts for stacking", {
  expect_equal(stacking_value(5, headquarters = TRUE, attached = 0), 0)
  expect_equal(stacking_value(5, headquarters = TRUE, attached = 9), 5)
  expect_equal(stacking_value(1, garrison_here = TRUE), 0)
  expect_equal(stacking_value(1, garrison_here = FALSE), 1)
  expect_equal(stacking_value(1, unmotorized_guns = TRUE), 0)
  expect_equal(free_anti_air("major city"), Inf)
  expect_equal(free_anti_air("airfield"), 3)
  expect_equal(free_anti_air("landing strip"), 1)
  expect_equal(free_anti_air("other"), 0)
  expect_equal(zero_point_limit(), 5)
  expect_equal(zero_point_limit(major_city = TRUE), Inf)
})

test_that("8.37: stacking limits of the terrain chart", {
  rows <- charts[["8.37"]]$rows
  limit <- function(name) purrr::detect(rows, \(r) r$terrain == name)$stacking
  expect_equal(stacking_limit("clear"), limit("clear"))
  expect_equal(stacking_limit("mountain"), limit("mountain"))
  expect_equal(stacking_limit("major city"), limit("major city"))
  expect_equal(stacking_limit("road"), 5)
})

test_that("9.26: a division with one of two brigades is a shell", {
  expect_true(formation_is_shell("division", allowed = 2, present = 1))
  expect_false(formation_is_shell("division", allowed = 3, present = 2))
  expect_true(formation_is_shell("brigade", allowed = 3, present = 1))
  expect_false(formation_is_shell("brigade", allowed = 3, present = 2))
  expect_false(formation_is_shell("brigade", allowed = 2, present = 2, shells = 1))
  expect_true(formation_is_shell("brigade", allowed = 2, present = 2, shells = 2))
  expect_true(formation_is_shell("brigade", allowed = 2, present = 1))
  expect_true(is_shell("battalion", 0.49))
  expect_false(is_shell("battalion", 0.3, "artillery"))
  expect_true(is_shell("battalion", 0.24, "artillery"))
})

test_that("9.27: a division with three brigades of which two are shells is a shell", {
  expect_true(formation_is_shell("division", allowed = 3, present = 3, shells = 2))
  expect_false(formation_is_shell("division", allowed = 3, present = 3, shells = 1))
})

test_that("9.28: a shell counts one size lower", {
  expect_equal(effective_size("division", shell = TRUE), "large brigade")
  expect_equal(effective_size("brigade", shell = TRUE), "battalion")
  expect_equal(effective_size("battalion", shell = TRUE), "company")
})

test_that("9.26, 9.27, 9.28: shells in a game", {
  game <- base_game() |>
    add_custom_unit("Bde HQ", "Commonwealth", "C2102", category = "headquarters", stacking = 2) |>
    add_custom_unit("1 Bn", "Commonwealth", "C2102", foot()) |>
    add_custom_unit("2 Bn", "Commonwealth", "C2102", foot()) |>
    add_custom_unit("3 Bn", "Commonwealth", "C2102", foot())
  ids <- game$units$unit_id
  game <- edit_unit(game, ids[2:4], assigned_to = ids[1], attached_to = ids[1])
  expect_false(unit_is_shell(game, "Bde HQ"))
  expect_equal(unit_level(game, "Bde HQ"), 2)
  weak <- game
  weak$strength$toe[weak$strength$unit_id %in% ids[2:3]] <- 2
  expect_true(unit_is_shell(weak, "1 Bn"))
  expect_equal(unit_level(weak, "1 Bn"), 0)
  expect_true(unit_is_shell(weak, "Bde HQ"))
  expect_equal(unit_level(weak, "Bde HQ"), 1)
  away <- edit_unit(game, ids[3:4], attached_to = NA_integer_)
  expect_true(unit_is_shell(away, "Bde HQ"))
})

test_that("19.98: anti-tank points do not count when a battalion is tested for a shell", {
  game <- base_game() |>
    add_custom_unit("1 Bn", "Commonwealth", "C2102", foot())
  id <- game$units$unit_id
  game$strength$toe <- 2
  guns <- dplyr::mutate(strength_of("2-pounder", 2), unit_id = id, .before = 1)
  expect_equal(guns$class, "anti-tank")
  game$strength <- dplyr::bind_rows(game$strength, guns)
  expect_true(unit_is_shell(game, "1 Bn"))
})

test_that("9.21, 9.29: attached units and trucks take no room, convoys only on a road", {
  game <- base_game() |>
    add_custom_unit("Bde HQ", "Commonwealth", "C2102", category = "headquarters", stacking = 2) |>
    add_custom_unit("1 Bn", "Commonwealth", "C2102", foot(), trucks = c(0, 6, 0)) |>
    add_custom_unit("2 Bn", "Commonwealth", "C2102", foot()) |>
    add_custom_unit("Convoy", "Commonwealth", "C2102", trucks = c(0, 12, 0))
  ids <- game$units$unit_id
  expect_equal(stack_points(game, "C2102"), 2)
  joined <- edit_unit(game, ids[2:3], attached_to = ids[1])
  expect_equal(stack_points(joined, "C2102"), 2)
  expect_equal(stack_points(joined, "C2102", road = TRUE), 2 + 1.5)
  expect_equal(stack_points(joined, "C2101"), 0)
})

test_that("9.16: a garrison in its place and anti-aircraft units in a major city stack free", {
  game <- base_game() |>
    add_custom_unit("Garrison", "Italian", "C2001", strength_of("s", 4, "Italian")) |>
    add_custom_unit("Flak", "Italian", "C2001", strength_of("s", 4, "Italian"), category = "anti-air") |>
    add_custom_unit("Line", "Italian", "C2001", strength_of("s", 4, "Italian")) |>
    edit_unit("Garrison", garrison = "C2001")
  expect_equal(stack_points(game, "C2001"), 1)
  moved <- game
  moved$units$hex <- "C2102"
  expect_equal(stack_points(moved, "C2102"), 3)
})

test_that("20.45: five replacement points count as a battalion", {
  game <- base_game() |>
    add_custom_unit("Drafts", "Commonwealth", "C2102", foot(11), category = "replacement", stacking = 0)
  expect_equal(stack_points(game, "C2102"), 3)
  expect_equal(replacement_battalions(10), 2)
})

test_that("9.14, 9.25: a hex holds the stacking points of its terrain and five units worth nothing", {
  game <- base_game()
  for (i in 1:6) game <- add_custom_unit(game, paste("Bn", i), "Commonwealth", "C2102", foot())
  expect_true(stack_ok(game, "C2102"))
  expect_false(stack_ok(game, "C2102", extra = 1))
  small <- base_game()
  for (i in 1:6) small <- add_custom_unit(small, paste("Coy", i), "Commonwealth", "C2102", foot(1), stacking = 0)
  expect_false(stack_ok(small, "C2102"))
  small$units$hex <- "C2001"
  expect_true(stack_ok(small, "C2001"))
  hill <- base_game()
  for (i in 1:4) hill <- add_custom_unit(hill, paste("Bn", i), "Commonwealth", "C2203", foot())
  expect_false(stack_ok(hill, "C2203"))
})

test_that("9.33: five points fit on a road or track", {
  expect_true(road_room(on_road = 4, entering = 1))
  expect_false(road_room(on_road = 4, entering = 2))
  expect_true(road_room(on_road = 0, entering = 6))
})
