v1_matilda <- function(n = 4) strength_of("Matilda Mk.II", n)
v1_panzer <- function(n = 9) strength_of("Pz III H", n)
v1_foot <- function(n = 6, nation = "Commonwealth") strength_of("m", n, nation)
v1_base <- function() game_new(example_map(), strict = FALSE)
v1_at <- function(game, key, side = "commonwealth", strict = TRUE) {
  game$options$strict <- strict
  game$clock$player_a <- side
  game$clock$step <- which(sequence_of_play()$key == key)[1]
  game$clock$stage <- 1
  game
}
v1_unit <- function(game, name) game$units[game$units$name == name, ]
v1_case <- function(code) tryCatch({
  code
  "none"
}, rule_violation = function(e) e$case)
v1_mark <- function(game, unit, mark, value = 1, until = "stage") {
  game$marks <- dplyr::bind_rows(game$marks, tibble::tibble(subject = as.character(find_unit(game, unit)), mark = mark, value = value, until = until))
  game
}
v1_attach <- function(game, unit, parent) edit_unit(game, unit, attached_to = find_unit(game, parent))

test_that("8.23 (V401, V403): a unit that sat still far from the enemy does not move in a later movement segment", {
  game <- game_new(example_map()) |>
    add_custom_unit("Still", "Commonwealth", "C2301", v1_matilda()) |>
    add_custom_unit("Mover", "Commonwealth", "C2101", v1_matilda()) |>
    add_custom_unit("Near", "Commonwealth", "C2008", v1_matilda()) |>
    add_custom_unit("Kept", "Commonwealth", "C2201", v1_matilda()) |>
    add_custom_unit("Foe", "German", "C2010", v1_panzer(), stacking = 2) |>
    advance_to("declaration") |>
    choose_player_a("commonwealth") |>
    advance_to("movement")
  expect_equal(v1_case(move_unit(game, "Still", "C2302")), "none")
  second <- game |>
    move_unit("Mover", "C2102") |>
    advance_to("release") |>
    repeat_movement()
  expect_equal(current_step(second)$key, "movement")
  expect_false(v1_unit(second, "Still")$moved_now)
  expect_equal(v1_case(move_unit(second, "Still", "C2302")), "8.23")
  expect_equal(v1_case(move_unit(second, "Mover", "C2103")), "8.23")
  expect_equal(v1_case(move_unit(second, "Near", "C2007")), "none")
  expect_equal(v1_case(move_unit(edit_unit(second, "Kept", released = TRUE), "Kept", "C2202")), "none")
  expect_equal(v1_case(move_unit(edit_unit(second, "Kept", reserve = 1), "Kept", "C2202")), "none")
  third <- second |>
    move_unit("Near", "C2007") |>
    advance_to("release") |>
    repeat_movement()
  expect_equal(v1_case(move_unit(third, "Still", "C2302")), "8.23")
  expect_equal(v1_case(move_unit(third, "Near", "C2006")), "8.23")
  expect_equal(v1_case(move_unit(edit_unit(third, "Near", hex = "C2008", near_enemy = TRUE), "Near", "C2007")), "none")
})

test_that("8.23, 10.23 (X06): a unit moves in several calls in its first segment, and 10.23 reports the stop in a zone", {
  game <- v1_base() |>
    add_custom_unit("Tanks", "Commonwealth", "C2101", v1_matilda()) |>
    add_custom_unit("Scout", "Commonwealth", "C2007", v1_matilda()) |>
    add_custom_unit("Foe", "German", "C2010", v1_panzer(), stacking = 2) |>
    v1_at("movement")
  once <- move_unit(game, "Tanks", "C2102")
  twice <- move_unit(once, "Tanks", "C2103")
  expect_equal(v1_unit(twice, "Tanks")$hex, "C2103")
  expect_equal(v1_unit(twice, "Tanks")$cp_spent, 4)
  stopped <- move_unit(game, "Scout", c("C2008", "C2009"))
  expect_equal(v1_case(move_unit(stopped, "Scout", "C2008")), "10.23")
})

test_that("12.44 (V484): a parent does not move, react or retreat before assault with a pinned attached battalion", {
  game <- v1_base() |>
    add_custom_unit("Div HQ", "German", "C2004", category = "headquarters", stacking = 2) |>
    add_custom_unit("Bn A", "German", "C2004", v1_panzer(5)) |>
    add_custom_unit("Bn B", "German", "C2004", v1_panzer(5)) |>
    add_custom_unit("Guns", "Commonwealth", "C2003", strength_of("25-pounder Gun", 6)) |>
    add_custom_unit("Panzer", "Commonwealth", "C2003", v1_matilda(8), stacking = 2) |>
    v1_attach("Bn A", "Div HQ") |>
    v1_attach("Bn B", "Div HQ") |>
    v1_at("barrage", "commonwealth", strict = FALSE)
  free <- v1_at(game, "retreat", "commonwealth", strict = FALSE)
  expect_equal(v1_unit(retreat_before_assault(free, "Div HQ", "C2005"), "Bn A")$hex, "C2005")
  pinned <- fire_barrage(game, "Guns", "Bn A", roll = 51) |>
    v1_at("retreat", "commonwealth", strict = FALSE)
  expect_true(v1_unit(pinned, "Bn A")$pinned)
  expect_false(v1_unit(pinned, "Div HQ")$pinned)
  expect_equal(v1_case(retreat_before_assault(pinned, "Div HQ", "C2005")), "12.44")
  expect_equal(v1_case(retreat_before_assault(pinned, "Bn A", "C2005")), "13.1")
  expect_equal(v1_case(move_unit(pinned, "Div HQ", "C2005")), "12.44")
  expect_equal(v1_case(react(pinned, "Div HQ", "C2005", approached_by = "Panzer")), "12.44")
  expect_equal(v1_case(react(edit_unit(pinned, "Bn A", attached_to = NA_integer_), "Bn A", "C2005", approached_by = "Panzer")), "12.44")
  apart <- detach_unit(pinned, "Bn A")
  left <- retreat_before_assault(apart, "Div HQ", "C2005")
  expect_equal(v1_unit(left, "Div HQ")$hex, "C2005")
  expect_equal(v1_unit(left, "Bn B")$hex, "C2005")
  expect_equal(v1_unit(left, "Bn A")$hex, "C2004")
})

test_that("12.44, F151: under reading B a pinned battalion holds its formation from the assault", {
  game <- v1_base() |>
    add_custom_unit("Div HQ", "German", "C2004", category = "headquarters", stacking = 2) |>
    add_custom_unit("Bn A", "German", "C2004", v1_panzer(5)) |>
    add_custom_unit("Bn B", "German", "C2004", v1_panzer(5)) |>
    add_custom_unit("Bn C", "German", "C2004", v1_panzer(5)) |>
    add_custom_unit("Panzer", "Commonwealth", "C2003", v1_matilda(8), stacking = 2) |>
    v1_attach("Bn A", "Div HQ") |>
    v1_attach("Bn B", "Div HQ") |>
    edit_unit("Bn A", pinned = TRUE) |>
    v1_at("assault", "axis", strict = FALSE)
  assault <- \(state, unit) v1_case(close_assault(state, unit, "C2003", attacker_roll = 34, defender_roll = 42, morale_rolls = c(33, 33)))
  expect_false(assault(game, "Bn B") %in% "12.44")
  other <- set_rulings(game, F151 = "B")
  expect_equal(assault(other, "Bn B"), "12.44")
  expect_false(assault(other, "Bn C") %in% "12.44")
})

test_that("41.91 (V344): a unit pinned from the air in an enemy zone of control may not leave it", {
  game <- v1_base() |>
    add_custom_unit("Pinned", "Commonwealth", "C2004", v1_matilda()) |>
    add_custom_unit("Foe", "Italian", "C2005", v1_panzer(), stacking = 2) |>
    v1_at("movement", strict = FALSE)
  expect_true("C2004" %in% controlled_hexes(game, "axis"))
  expect_equal(v1_unit(move_unit(game, "Pinned", "C2003"), "Pinned")$hex, "C2003")
  bombed <- edit_unit(game, "Pinned", air_pinned = TRUE)
  expect_equal(v1_case(move_unit(bombed, "Pinned", "C2003")), "41.91")
  away <- edit_unit(bombed, "Foe", hex = "C2008")
  expect_equal(v1_unit(move_unit(away, "Pinned", "C2003"), "Pinned")$hex, "C2003")
  came_later <- edit_unit(bombed, "Foe", moved_now = TRUE)
  expect_equal(v1_unit(move_unit(came_later, "Pinned", "C2003"), "Pinned")$hex, "C2003")
})

test_that("41.92 (V344): player B's unit pinned from the air neither reacts nor retreats before assault in player A's part", {
  game <- v1_base() |>
    add_custom_unit("Tanks", "Commonwealth", "C2303", v1_matilda()) |>
    add_custom_unit("Brigade", "German", "C2304", v1_panzer(), stacking = 2)
  a_part <- v1_at(game, "movement", "axis", strict = FALSE)
  expect_equal(current_step(a_part)$player, "A")
  expect_equal(v1_unit(react(a_part, "Tanks", "C2302", approached_by = "Brigade"), "Tanks")$hex, "C2302")
  bombed <- edit_unit(a_part, "Tanks", air_pinned = TRUE)
  expect_equal(v1_case(react(bombed, "Tanks", "C2302", approached_by = "Brigade")), "41.92")
  retreat <- v1_at(bombed, "retreat", "axis", strict = FALSE)
  expect_equal(v1_case(retreat_before_assault(retreat, "Tanks", "C2302")), "41.92")
  expect_equal(v1_unit(retreat_before_assault(edit_unit(retreat, "Tanks", air_pinned = FALSE), "Tanks", "C2302"), "Tanks")$hex, "C2302")
  b_part <- bombed
  b_part$clock$player_a <- "commonwealth"
  b_part$clock$step <- which(sequence_of_play()$key == "movement")[2]
  expect_equal(current_step(b_part)$player, "B")
  expect_equal(v1_unit(react(b_part, "Tanks", "C2302", approached_by = "Brigade"), "Tanks")$hex, "C2302")
})

test_that("10.29 (V418): a headquarters with its combat units attached enters an enemy zone of control, a bare one does not", {
  game <- v1_base() |>
    add_custom_unit("Div HQ", "Commonwealth", "C2003", category = "headquarters", stacking = 5) |>
    add_custom_unit("Bn A", "Commonwealth", "C2003", v1_matilda()) |>
    add_custom_unit("Convoy", "Commonwealth", "C2003", trucks = c(0, 5, 0)) |>
    add_custom_unit("Foe", "Italian", "C2005", v1_panzer(), stacking = 2)
  expect_true("C2004" %in% enemy_controlled(game, "commonwealth"))
  expect_equal(v1_case(move_unit(game, "Div HQ", "C2004")), "10.29")
  expect_equal(v1_case(move_unit(v1_attach(game, "Convoy", "Div HQ"), "Div HQ", "C2004")), "10.29")
  formed <- v1_attach(game, "Bn A", "Div HQ")
  moved <- move_unit(formed, "Div HQ", "C2004")
  expect_equal(v1_unit(moved, "Div HQ")$hex, "C2004")
  expect_equal(v1_unit(moved, "Bn A")$hex, "C2004")
  expect_equal(get_mark(moved, find_unit(moved, "Div HQ"), "stopped"), 1)
})

test_that("52.6 (V154): an Italian battalion without its pasta point does not choose to exceed its allowance", {
  game <- v1_base() |>
    add_custom_unit("Fanteria", "Italian", "C2101", v1_foot(6, "Italian")) |>
    add_custom_unit("Brigade", "Commonwealth", "C2304", v1_matilda(8), stacking = 2)
  cpa <- unit_cpa(game, "Fanteria")
  path <- sprintf("C21%02d", 2:6)
  fed <- move_unit(game, "Fanteria", path)
  expect_gt(v1_unit(fed, "Fanteria")$cp_spent, cpa)
  hungry <- v1_mark(game, "Fanteria", "no pasta", 1, "turn")
  expect_equal(v1_case(move_unit(hungry, "Fanteria", path)), "52.6")
  within <- move_unit(hungry, "Fanteria", c("C2102", "C2103"))
  expect_lte(v1_unit(within, "Fanteria")$cp_spent, cpa)
  other <- v1_mark(add_custom_unit(game, "Rifles", "Commonwealth", "C2101", v1_foot()), "Rifles", "no pasta", 1, "turn")
  expect_equal(v1_case(move_unit(other, "Rifles", path)), "none")
  tired <- edit_unit(hungry, "Fanteria", hex = "C2203", cp_spent = cpa) |> v1_at("retreat", "commonwealth", strict = FALSE)
  expect_equal(v1_case(retreat_before_assault(tired, "Fanteria", "C2202")), "52.6")
})

test_that("9.31 (V200): a retreat before assault or a reaction does not end in a hex over its stacking limit", {
  game <- v1_base() |>
    add_custom_unit("Division", "Commonwealth", "C2302", v1_foot(), stacking = 5) |>
    add_custom_unit("Tanks", "Commonwealth", "C2303", v1_matilda(), stacking = 2) |>
    add_custom_unit("Brigade", "German", "C2304", v1_panzer(), stacking = 2)
  expect_false(stack_ok(game, "C2302", extra = 2))
  retreat <- v1_at(game, "retreat", "axis", strict = FALSE)
  expect_equal(v1_case(retreat_before_assault(retreat, "Tanks", "C2302")), "9.31")
  expect_equal(v1_case(react(game, "Tanks", "C2302", approached_by = "Brigade")), "9.31")
  room <- edit_unit(game, "Division", stacking = 4)
  expect_equal(v1_unit(retreat_before_assault(v1_at(room, "retreat", "axis", strict = FALSE), "Tanks", "C2302"), "Tanks")$hex, "C2302")
  expect_equal(v1_unit(react(room, "Tanks", "C2302", approached_by = "Brigade"), "Tanks")$hex, "C2302")
})

test_that("26.24, 26.25 (V217): engineers go along through a minefield only if they are in the stack", {
  mined <- function(game) {
    game$works <- tibble::tibble(hex = "C2004", kind = "minefield", level = 1, max_level = 1, side = "commonwealth")
    game
  }
  game <- v1_base() |>
    add_custom_unit("Panzer", "German", "C2003", strength_of("Pz III H", 5)) |>
    mined()
  alone <- move_unit(game, "Panzer", "C2004", rolls = 4)
  expect_equal(v1_case(move_unit(game, "Panzer", "C2004", engineers = TRUE, rolls = 6)), "26.24")
  stacked <- add_custom_unit(game, "Pioniere", "German", "C2003", v1_foot(3, "German"), category = "engineer")
  led <- move_unit(stacked, "Panzer", "C2004", engineers = TRUE, rolls = 6)
  expect_lt(v1_unit(led, "Panzer")$cp_spent, v1_unit(alone, "Panzer")$cp_spent)
  expect_false("26.25" %in% led$log$case)
  expect_equal(v1_unit(move_unit(stacked, "Panzer", "C2004", rolls = 4), "Panzer")$cp_spent, v1_unit(alone, "Panzer")$cp_spent)
  elsewhere <- edit_unit(stacked, "Pioniere", hex = "C2001")
  expect_equal(v1_case(move_unit(elsewhere, "Panzer", "C2004", engineers = TRUE, rolls = 6)), "26.24")
  inside <- v1_base() |>
    add_custom_unit("Regiment", "German", "C2003", category = "headquarters", stacking = 2) |>
    add_custom_unit("Panzer", "German", "C2003", strength_of("Pz III H", 5)) |>
    add_custom_unit("Pioniere", "German", "C2003", strength_of("Pz III H", 2), category = "engineer") |>
    v1_attach("Panzer", "Regiment") |>
    v1_attach("Pioniere", "Regiment") |>
    mined()
  with <- move_unit(inside, "Regiment", "C2004", rolls = 6)
  expect_equal(v1_unit(with, "Panzer")$cp_spent, v1_unit(led, "Panzer")$cp_spent)
  expect_false("26.25" %in% with$log$case)
  expect_equal(v1_case(move_unit(game, "Panzer", "C2002", engineers = TRUE)), "none")
})

test_that("15.93, 8.65 (V512): a unit marked as not in contact after a probe pays nothing to break off, once", {
  game <- v1_base() |>
    add_custom_unit("Tanks", "Commonwealth", "C2004", v1_matilda(8), stacking = 2) |>
    add_custom_unit("Foe", "Italian", "C2005", v1_panzer(), stacking = 2)
  expect_equal(v1_unit(move_unit(game, "Tanks", "C2003"), "Tanks")$cp_spent, 2.5)
  probed <- v1_mark(game, "Tanks", "no contact", 1, "turn")
  back <- move_unit(probed, "Tanks", "C2003")
  expect_equal(v1_unit(back, "Tanks")$cp_spent, 0.5)
  expect_equal(get_mark(back, find_unit(back, "Tanks"), "no contact"), 0)
  expect_equal(v1_unit(move_unit(edit_unit(probed, "Tanks", engaged = TRUE), "Tanks", "C2003"), "Tanks")$cp_spent, 4.5)
  defender <- v1_mark(game, "Foe", "no contact", 1, "turn") |> v1_at("retreat", "commonwealth", strict = FALSE)
  gone <- retreat_before_assault(defender, "Foe", "C2006")
  plain <- retreat_before_assault(v1_at(game, "retreat", "commonwealth", strict = FALSE), "Foe", "C2006")
  expect_equal(v1_unit(plain, "Foe")$cp_spent - v1_unit(gone, "Foe")$cp_spent, 2)
  expect_equal(get_mark(gone, find_unit(gone, "Foe"), "no contact"), 0)
})

test_that("54.2 note (V440): light trucks of a unit that does not move as light trucks gain a breakdown point for each hex off the road", {
  game <- v1_base() |>
    add_custom_unit("Tanks", "Commonwealth", "C2101", v1_matilda(), trucks = c(4, 4, 0))
  id <- find_unit(game, "Tanks")
  expect_equal(unit_mover(game, "Tanks"), "motorized")
  off <- move_unit(game, "Tanks", c("C2102", "C2103", "C2104", "C2105", "C2106"))
  expect_equal(get_mark(off, id, "light bp"), 5 + 1) # five hexes and the ridge hexside C2104/C2105
  on <- move_unit(edit_unit(game, "Tanks", hex = "C2001"), "Tanks", c("C2002", "C2003"))
  expect_equal(get_mark(on, id, "light bp"), 0)
  round <- move_unit(edit_unit(game, "Tanks", hex = "C2001"), "Tanks", c("C2002", "C2003"), off_road = "C2003")
  expect_equal(get_mark(round, id, "light bp"), 1)
  none <- move_unit(edit_unit(game, "Tanks", light = 0), "Tanks", c("C2102", "C2103"))
  expect_equal(get_mark(none, id, "light bp"), 0)
  short <- edit_unit(off, "Tanks", bp = 18)
  roll <- 63
  expect_equal(breakdown_check(18, breakdown_shift(-2, "normal", 0, 0), 4, roll)$lost, 0)
  expect_gt(breakdown_check(23, breakdown_shift(-2, "normal", 0, 0), 4, roll)$lost, 0)
  checked <- check_breakdowns(short, "Tanks", rolls = roll)
  expect_lt(v1_unit(checked, "Tanks")$light, 4)
  expect_equal(v1_unit(checked, "Tanks")$medium, 4)
})
