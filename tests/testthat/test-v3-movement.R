v3_matilda <- function(n = 4) strength_of("Matilda Mk.II", n)
v3_panzer <- function(n = 9) strength_of("Pz III H", n)
v3_at <- function(game, key, side = "commonwealth", strict = TRUE) {
  game$options$strict <- strict
  game$clock$player_a <- side
  game$clock$step <- which(sequence_of_play(game$options$logistics, game$options$air)$key == key)[1]
  game$clock$stage <- 1
  game
}
v3_unit <- function(game, name) game$units[game$units$name == name, ]
v3_case <- function(code) tryCatch({
  code
  "none"
}, rule_violation = function(e) e$case)
v3_formation <- function() {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("HQ", "Commonwealth", "C2004", strength_of("b", 1, "Commonwealth"), category = "headquarters", stacking = 5) |>
    add_custom_unit("Bn A", "Commonwealth", "C2004", v3_matilda(), stacking = 1) |>
    add_custom_unit("Bn B", "Commonwealth", "C2004", v3_matilda(), stacking = 1) |>
    add_custom_unit("Foe", "German", "C2005", v3_panzer(20), stacking = 2)
  hq <- find_unit(game, "HQ")
  edit_unit(game, c("Bn A", "Bn B"), attached_to = hq, assigned_to = hq)
}

test_that("19.41, F113 reading A (V497): a battalion that retreated alone is not carried by its parent from another hex", {
  game <- v3_formation() |>
    v3_at("retreat", side = "axis", strict = FALSE) |>
    edit_unit("Bn A", pinned = TRUE)
  expect_equal(ruling("F113"), "A")
  apart <- retreat_before_assault(game, "Bn B", "C2003")
  expect_equal(v3_unit(apart, "Bn B")$hex, "C2003")
  # the print says nothing about the attachment, so it stands
  expect_equal(v3_unit(apart, "Bn B")$attached_to, find_unit(apart, "HQ"))
  later <- apart |>
    edit_unit("Bn A", pinned = FALSE) |>
    edit_unit("Foe", hex = "C2012") |>
    v3_at("movement", strict = FALSE)
  moved <- move_unit(later, "HQ", "C2104")
  expect_equal(v3_unit(moved, "HQ")$hex, "C2104")
  expect_equal(v3_unit(moved, "Bn A")$hex, "C2104")
  expect_equal(v3_unit(moved, "Bn B")$hex, "C2003")
  expect_equal(v3_unit(moved, "Bn B")$cp_spent, v3_unit(later, "Bn B")$cp_spent)
  expect_equal(v3_unit(moved, "Bn B")$cp_moved, v3_unit(later, "Bn B")$cp_moved)
  log <- game_log(moved)
  expect_match(log$text[log$case == "19.41"], "Bn B is attached to the formation of HQ but stands in C2003")
  # the battalion moves by itself, and is carried again once it is back in the hex of its parent
  back <- move_unit(moved, "Bn B", c("C2103", "C2104"))
  expect_equal(v3_unit(back, "Bn B")$hex, "C2104")
  expect_equal(v3_unit(back, "HQ")$cp_spent, v3_unit(moved, "HQ")$cp_spent)
  together <- move_unit(back, "HQ", "C2204")
  expect_equal(v3_unit(together, c("HQ"))$hex, "C2204")
  expect_equal(v3_unit(together, "Bn B")$hex, "C2204")
  expect_false("19.41" %in% tail(game_log(together)$case, 1))
})

test_that("19.41, 12.44 (V497): a pinned battalion in another hex does not hold its parent, one in its hex does", {
  game <- v3_formation() |>
    edit_unit("Foe", hex = "C2012") |>
    v3_at("movement", strict = FALSE)
  expect_equal(v3_case(move_unit(edit_unit(game, "Bn B", pinned = TRUE), "HQ", "C2104")), "12.44")
  apart <- edit_unit(game, "Bn B", hex = "C2003", pinned = TRUE)
  moved <- move_unit(apart, "HQ", "C2104")
  expect_equal(v3_unit(moved, "HQ")$hex, "C2104")
  expect_equal(v3_unit(moved, "Bn B")$hex, "C2003")
  # 10.36: the fall back of the parent takes the units in its hex only
  pressed <- edit_unit(apart, "Bn B", pinned = FALSE) |> edit_unit("Foe", hex = "C2005")
  fallen <- fall_back(pressed, "HQ", c("C2104", "C2204", "C2304"))
  expect_equal(v3_unit(fallen, "Bn A")$hex, "C2304")
  expect_equal(v3_unit(fallen, "Bn B")$hex, "C2003")
  expect_equal(v3_unit(fallen, "Bn B")$cohesion, v3_unit(pressed, "Bn B")$cohesion)
  expect_lt(v3_unit(fallen, "Bn A")$cohesion, v3_unit(pressed, "Bn A")$cohesion)
})

test_that("35.12#5, 35.12#6 (R2-L-40): a ground support unit that does not react to an enemy combat unit passing next to it is eliminated", {
  game <- game_new(example_map(), air = TRUE, strict = FALSE, turn = 30) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    add_sgsu("33 Sqn", "C2002") |>
    add_custom_unit("Panzer", "German", "C2005", v3_panzer(5)) |>
    v3_at("movement", side = "axis", strict = FALSE)
  passed <- move_unit(game, "Panzer", c("C2004", "C2003", "C2103", "C2203"))
  expect_equal(v3_unit(passed, "Panzer")$hex, "C2203")
  expect_true(v3_unit(passed, "33 Sqn")$active)
  passed <- advance(passed)
  expect_false(v3_unit(passed, "33 Sqn")$active)
  expect_true(all(c("35.12", "35.27") %in% game_log(passed)$case))
  expect_equal(passed$planes$side, "axis")
  # a path that never touches a hex next to it leaves it alone
  wide <- move_unit(game, "Panzer", c("C2105", "C2205"))
  expect_true(v3_unit(wide, "33 Sqn")$active)
  # the hex the unit starts from is no hex it moved into
  beside <- edit_unit(game, "Panzer", hex = "C2003") |> move_unit("Panzer", c("C2104", "C2204"))
  expect_true(v3_unit(beside, "33 Sqn")$active)
  # with a friendly combat unit in its hex it stays (8.53#2 lets it react)
  guarded <- add_custom_unit(game, "Guard", "Commonwealth", "C2002", v3_matilda(), stacking = 0) |>
    move_unit("Panzer", c("C2105", "C2104", "C2103", "C2203"))
  expect_true(v3_unit(guarded, "33 Sqn")$active)
})
