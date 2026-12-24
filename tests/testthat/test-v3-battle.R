# Round 3, battle lane: the fall back of 10.36 for a unit that cannot pay for it, formations that fall back as one,
# and the dummy minefield under ruling F125.

v3b_to <- function(game, key, side = NULL) {
  steps <- sequence_of_play(game$options$logistics, game$options$air)
  repeat {
    coming <- steps$key[game$clock$step %% nrow(steps) + 1]
    game <- advance(game, rolls = if (coming == "weather") c(33, 1))
    now <- current_step(game)
    if (now$key == key && (is.null(side) || now$side %in% side)) return(game)
  }
}
v3b_unit <- function(game, name) game$units[game$units$name == name, ]
v3b_log <- function(game, case) game_log(game)$text[game_log(game)$case == case]

# V416 ----------------------------------------------------------------------

test_that("10.36, 49.16 (V416): a unit in contact without fuel for the fall back stays and does not surrender", {
  game <- game_new(example_map(), turn = 50, logistics = TRUE) |>
    add_custom_unit("Tanks", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 4), stacking = 3) |>
    add_custom_unit("Panzer", "German", "C2004", strength_of("Pz III H", 9), stacking = 3) |>
    add_dump("C2003", "commonwealth", fuel = 0, stores = 50, water = 50, ammunition = 50) |>
    add_dump("C2004", "axis", fuel = 0, stores = 50, water = 50, ammunition = 50)
  game <- set_rulings(game, F144 = "A")
  game$clock$initiative <- "axis"
  game <- v3b_to(game, "assault", "axis")
  expect_equal(unmet_duty(game), "C2003")
  after <- advance(game)
  me <- v3b_unit(after, "Panzer")
  expect_true(me$active)
  expect_equal(me$hex, "C2004")
  expect_equal(me$cohesion, v3b_unit(game, "Panzer")$cohesion)
  expect_equal(sum(after$prisoners$points), 0)
  expect_false(any(grepl("surrenders", game_log(after)$text)))
  expect_match(tail(v3b_log(after, "10.36"), 1), "Panzer owes a retreat of 3 hexes and cannot make it: \\[49\\.16\\].*It stays in C2004")
  # With fuel in the hex the same unit makes the retreat.
  fuelled <- add_dump(game, "C2004", "axis", fuel = 500)
  moved <- advance(fuelled)
  expect_equal(hex_distance(v3b_unit(moved, "Panzer")$hex, "C2004"), 3)
  expect_equal(v3b_unit(moved, "Panzer")$cohesion, v3b_unit(game, "Panzer")$cohesion - 3)
})

test_that("10.36#3 (V416): a unit whose every way out lies in an enemy zone of control still surrenders", {
  game <- game_new(example_map(), turn = 50, logistics = TRUE) |>
    add_custom_unit("Panzer", "German", "C2004", strength_of("Pz III H", 9), stacking = 3) |>
    add_dump("C2004", "axis", fuel = 0, stores = 50, water = 50, ammunition = 50)
  ring <- c("C2003", "C2005", "C1904", "C2104", "C1905", "C2105", "C1903", "C2103")
  ring <- intersect(ring, hex_neighbours("C2004"))
  for (i in seq_along(ring)) {
    game <- add_custom_unit(game, paste("Tanks", i), "Commonwealth", ring[i], strength_of("Matilda Mk.II", 4), stacking = 3) |>
      add_dump(ring[i], "commonwealth", fuel = 50, stores = 50, water = 50, ammunition = 50)
  }
  game <- set_rulings(game, F144 = "A")
  game$clock$initiative <- "axis"
  game <- v3b_to(game, "assault", "axis")
  after <- advance(game)
  expect_false(v3b_unit(after, "Panzer")$active)
  expect_match(tail(v3b_log(after, "10.36"), 1), "Panzer cannot retreat without entering an enemy zone of control and surrenders")
})

# R2-A-02, second half -------------------------------------------------------

test_that("10.36, 19.12, 19.13 (R2-A-02): a formation that owes the fall back retreats as one, headquarters included", {
  game <- game_new(example_map(), strict = TRUE) |>
    add_custom_unit("HQ", "Commonwealth", "C2004", strength_of("b", 1, "Commonwealth"), category = "headquarters", stacking = 5) |>
    add_custom_unit("Bn A", "Commonwealth", "C2004", strength_of("Matilda Mk.II", 4), stacking = 1) |>
    add_custom_unit("Bn B", "Commonwealth", "C2004", strength_of("Matilda Mk.II", 4), stacking = 1) |>
    add_custom_unit("Foe", "German", "C2005", strength_of("Pz III H", 20), stacking = 2)
  hq <- find_unit(game, "HQ")
  game <- edit_unit(game, c("Bn A", "Bn B"), attached_to = hq, assigned_to = hq)
  game <- set_rulings(game, F144 = "A")
  game$clock$initiative <- "commonwealth"
  game <- v3b_to(game, "assault", "commonwealth")
  expect_equal(unmet_duty(game), "C2005")
  after <- advance(game)
  three <- after$units[after$units$name %in% c("HQ", "Bn A", "Bn B"), ]
  expect_true(all(three$active))
  expect_equal(length(unique(three$hex)), 1)
  expect_equal(hex_distance(three$hex[1], "C2004"), 3)
  expect_equal(three$attached_to[three$name != "HQ"], c(hq, hq))
  expect_equal(three$cohesion, v3b_unit(game, "HQ")$cohesion - c(3, 3, 3))
  expect_equal(sum(grepl("earns 3 disorganization points", v3b_log(after, "10.36"))), 1)
  expect_match(v3b_log(after, "10.36")[grepl("earns", v3b_log(after, "10.36"))], "^HQ ")
})

# F125 ----------------------------------------------------------------------

v3b_mines <- function(reading = NULL) {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Panzer", "German", "C2004", strength_of("Pz III H", 5)) |>
    add_custom_unit("Guard", "Commonwealth", "C2010", strength_of("Matilda Mk.II", 4))
  game$works <- tibble::tibble(hex = "C2004", kind = "minefield", level = 1, max_level = 1, side = "commonwealth")
  game <- set_mark(game, "C2004", "dummy minefield", 1, until = "game")
  if (!is.null(reading)) game <- set_rulings(game, F125 = reading)
  game$clock$initiative <- "axis"
  v3b_to(game, "movement", "axis")
}

test_that("26.23, 26.14 (F125 B, the default): a dummy minefield stays until its movement and combat phase is over", {
  expect_equal(open_points$default[open_points$flag == "F125"], "B")
  shown <- enter_minefield(v3b_mines(), "Panzer", rolls = 6)
  expect_match(tail(v3b_log(shown, "26.23"), 1), "goes at the end of the movement and combat phase")
  left <- advance(shown)
  expect_equal(nrow(left$works), 1)
  expect_false("26.14" %in% game_log(left)$case)
  # 26.23#4: in a second movement segment of the same phase the field is still there.
  again <- repeat_movement(v3b_to(left, "release", "axis"))
  expect_equal(current_step(again)$key, "movement")
  expect_equal(nrow(again$works), 1)
  expect_equal(nrow(advance(again)$works), 1)
  # The stage ends and the mark outlives it; the first movement segment after the phase takes the field off.
  other <- v3b_to(left, "movement", "commonwealth")
  expect_equal(nrow(advance(other)$works), 0)
  expect_match(tail(v3b_log(advance(other), "26.14"), 1), "dummy minefields removed: C2004")
  expect_equal(nrow(remove_dummy_minefields(left, phase_over = TRUE)$works), 0)
})

test_that("26.14 (F125 A): the dummy minefield goes when the movement segment ends", {
  shown <- enter_minefield(v3b_mines("A"), "Panzer", rolls = 6)
  expect_match(tail(v3b_log(shown, "26.23"), 1), "goes at the end of the movement segment")
  left <- advance(shown)
  expect_equal(nrow(left$works), 0)
  expect_match(tail(v3b_log(left, "26.14"), 1), "dummy minefields removed: C2004")
})
