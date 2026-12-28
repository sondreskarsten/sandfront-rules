# Round 1 fixes of the sequence lane. The last two tests read open_points and
# sequence_steps and need the data rebuilt with data-raw/build.R.

test_that("60.6, 61.5, 63.6: the scenario gives the first initiative, and the holder is player A by default (7.11)", {
  for (name in c("Graziani's Offensive", "The Race for Tobruk", "The Last Chance")) {
    game <- scenario_game(name)
    expect_equal(game$clock$initiative, "axis", info = name)
    game <- advance_to(game, "reserve")
    expect_equal(game$clock$initiative, "axis", info = name)
    expect_equal(game$clock$player_a, "axis", info = name)
  }
  crusader <- scenario_game("Operation Crusader") |> advance_to("reserve")
  expect_equal(crusader$clock$initiative, "commonwealth")
})

test_that("7.14: the initiative of the first game-turn is rolled when the first step is left", {
  game <- game_new(turn = 50) |> advance()
  expect_false(is.na(game$clock$initiative))
  expect_true("7.14" %in% game_log(game)$case)
  later <- game_new(turn = 50, stage = 2) |> advance_to("reserve")
  expect_false(is.na(later$clock$initiative))
  expect_equal(later$clock$player_a, later$clock$initiative)
})

rommel_game <- function() {
  game_new(example_map(), turn = 50) |>
    add_custom_unit("Rommel", "German", "C2004", category = "leader") |>
    add_custom_unit("Pz", "German", "C2004", strength_of("Pz III H", 5)) |>
    add_custom_unit("Brits", "Commonwealth", "C2010", strength_of("Matilda Mk.II", 4)) |>
    advance_to("turn end")
}

test_that("31.0: on a 12 Rommel is in Germany and the Axis initiative rating is 3 for the game-turn", {
  expect_equal(initiative_rating("axis", 51, rommel = TRUE), 6)
  expect_equal(initiative_rating("axis", 51, rommel = TRUE, recalled = TRUE), 3)
  game <- rommel_game()
  here <- advance(game, rolls = c(1, 1), recall = c(6, 5))
  expect_equal(here$clock$initiative, "axis")
  expect_equal(here$units$hex[here$units$name == "Rommel"], "C2004")
  away <- advance(game, rolls = c(1, 1), recall = c(6, 6))
  expect_equal(away$clock$initiative, "commonwealth")
  expect_equal(away$units$hex[away$units$name == "Rommel"], "Germany")
  expect_true("31.0" %in% game_log(away)$case)
  expect_equal(advance_to(away, "reserve")$units$hex[away$units$name == "Rommel"], "Germany")
})

test_that("31.0: Rommel is back the next game-turn unless another 12 is rolled", {
  away <- rommel_game() |> advance(rolls = c(1, 1), recall = c(6, 6)) |> advance_to("turn end")
  back <- advance(away, rolls = c(1, 1), recall = c(1, 1))
  expect_equal(back$units$hex[back$units$name == "Rommel"], "C2004")
  expect_equal(back$clock$initiative, "axis")
  again <- advance(away, rolls = c(1, 1), recall = c(6, 6))
  expect_equal(again$units$hex[again$units$name == "Rommel"], "Germany")
  expect_equal(again$clock$initiative, "commonwealth")
})

test_that("31.0, F136: under reading B Rommel returns to the Axis unit the Axis player names", {
  game <- rommel_game() |> add_custom_unit("Recce", "German", "C2006", strength_of("Pz III H", 2))
  away <- advance(game, rolls = c(1, 1), recall = c(6, 6))
  expect_error(rommel_returns_to(away, "Recce"), class = "rule_violation")
  chosen <- set_rulings(away, F136 = "B") |> rommel_returns_to("Recce") |> advance_to("turn end") |> advance(rolls = c(1, 1), recall = c(1, 1))
  expect_equal(chosen$units$hex[chosen$units$name == "Rommel"], "C2006")
  plain <- set_rulings(away, F136 = "B") |> advance_to("turn end") |> advance(rolls = c(1, 1), recall = c(1, 1))
  expect_equal(plain$units$hex[plain$units$name == "Rommel"], "C2004")
})

test_that("31.0: the recall is rolled for a game that starts on its first step", {
  game <- game_new(example_map(), turn = 50) |>
    add_custom_unit("Rommel", "German", "C2004", category = "leader") |>
    add_custom_unit("Pz", "German", "C2004", strength_of("Pz III H", 5)) |>
    advance(recall = c(6, 6))
  expect_equal(game$units$hex[game$units$name == "Rommel"], "Germany")
})

test_that("21.24: leaving the breakdown segment checks every unit of both sides that owes a check (48.0 H.2)", {
  game <- game_new(example_map(), turn = 30) |>
    add_custom_unit("Tanks", "Commonwealth", "C2301", strength_of("Crusader Mk.I", 20)) |>
    add_custom_unit("Panzer", "German", "C2309", strength_of("Pz III H", 10)) |>
    advance_to("movement", "commonwealth") |>
    move_unit("Tanks", c("C2302", "C2303", "C2304", "C2305", "C2306")) |>
    edit_unit("Panzer", bp = 35) |>
    advance()
  expect_equal(current_step(game)$key, "breakdown")
  expect_equal(game$units$bp_checked, c(0, 0))
  after <- advance(game, leaving = 66)
  expect_equal(after$units$bp_checked, after$units$bp)
  expect_equal(sort(after$vehicles$nation[after$vehicles$status == "broken down"]), c("Commonwealth", "German"))
  expect_true(all(c("21.24", "21.3") %in% game_log(after)$case))
  idle <- game_new(example_map(), turn = 30) |>
    add_custom_unit("Tanks", "Commonwealth", "C2301", strength_of("Crusader Mk.I", 20)) |>
    advance_to("breakdown", "commonwealth")
  expect_false("21.24" %in% game_log(advance(idle))$case)
})

test_that("29.47, 38.37: a sandstorm undoes refits when the weather is determined in the air game", {
  set_up <- function(air) {
    game_new(example_map(), turn = 30, air = air, strict = FALSE) |>
      add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
      add_planes("Hurricane Mk. I", 4, "C2002", squadron = "80 Sqn") |>
      advance_to("declaration")
  }
  game <- set_up(TRUE)
  expect_equal(sum(game$planes$refitted), 16)
  storm <- advance(game, rolls = c(64, 2))
  expect_equal(storm$weather$kind, "sandstorm")
  expect_true("C" %in% storm$weather$sections)
  expect_equal(sum(storm$planes$refitted), 16 - ceiling(0.2 * 16))
  expect_true("38.37" %in% game_log(storm)$case)
  fair <- advance(game, rolls = c(11, 2))
  expect_equal(sum(fair$planes$refitted), 16)
})

test_that("31.0, 56.32, 12.44: the open points of round 1 are recorded with readings, default and basis", {
  new <- open_points[open_points$flag %in% paste0("F", 109:142), ]
  expect_equal(nrow(new), 34)
  expect_false(anyNA(new$question))
  expect_false(anyNA(new$a))
  expect_false(anyNA(new$default[new$flag != "F112"]))
  expect_false(anyNA(new$basis))
  expect_true(all(new$status %in% c("verified", "inferred", "unverifiable", "ruling needed")))
  expect_equal(ruling("F110"), "A")
  expect_match(new$basis[new$flag == "F110"], "56.32#1", fixed = TRUE)
  expect_match(new$basis[new$flag == "F113"], "12.44", fixed = TRUE)
  expect_equal(new$status[new$flag == "F136"], "ruling needed")
  expect_no_error(set_rulings(game_new(), F114 = "B"))
})

test_that("5.2, 33.0, 48.0: the printed places of rail movement and tactical shipping", {
  printed <- function(key) sequence_steps$printed[sequence_steps$key == key]
  expect_equal(printed("rail"), "5.2 J, 33.0 K, 48.0 K")
  expect_equal(printed("tactical shipping"), "5.2 II.B, 33.0 C.5, 48.0 C.7")
  expect_equal(printed("breakdown"), "5.2 G.2, 33.0 H.2, 48.0 H.2")
  expect_equal(printed("turn end"), "5.2 VI, 33.0 VIII, 48.0 IX")
})
