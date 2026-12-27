# Round 2 fixes of the sequence lane: the links that make advance() apply rules
# whose helpers exist. Every test drives a game with advance() or advance_to().

v2_gear <- function(model, class, toe, ...) {
  row <- strength_of("Matilda Mk.II", toe)
  row[1, 4:17] <- NA
  row$model <- model
  row$class <- class
  extra <- list(...)
  for (n in names(extra)) row[[n]] <- extra[[n]]
  row
}
v2_rifles <- function(toe = 6) v2_gear("infantry", "infantry", toe, close_assault_attack = 2, close_assault_defense = 2)
v2_foot <- function(toe = 6, nation = "Commonwealth") strength_of("m", toe, nation)
v2_unit <- function(game, name) game$units[game$units$name == name, ]
v2_case <- function(code) tryCatch({
  code
  "none"
}, rule_violation = function(e) e$case)
v2_at <- function(game, key, side = "commonwealth") {
  game$clock$player_a <- side
  game$clock$initiative <- side
  game$clock$step <- which(sequence_of_play(game$options$logistics, game$options$air)$key == key)[1]
  game$clock$stage <- 1
  game
}
# advance_to() with dice that give normal weather, so no test hangs on a sandstorm
v2_to <- function(game, key = "movement", side = NULL) {
  steps <- sequence_of_play(game$options$logistics, game$options$air)
  repeat {
    coming <- steps$key[game$clock$step %% nrow(steps) + 1]
    game <- advance(game, rolls = if (coming == "weather") c(33, 1))
    now <- current_step(game)
    if (now$key == key && (is.null(side) || now$side %in% side)) return(game)
  }
}
v2_contact <- function() {
  game_new(example_map(), turn = 50) |>
    add_custom_unit("Riflemen", "Commonwealth", "C2003", v2_rifles(), stacking = 3) |>
    add_custom_unit("Fanti", "Italian", "C2004", v2_rifles(), stacking = 3)
}

test_that("10.31, 10.36 (V416, R2-L-01, R2-A-02): leaving the assault segment without the attack that was owed, the unit falls back three hexes with 3 DP", {
  game <- v2_to(set_rulings(v2_contact(), F144 = "A"), "assault")
  side <- current_step(game)$side
  owing <- if (side == "commonwealth") "Riflemen" else "Fanti"
  from <- v2_unit(game, owing)$hex
  foe <- setdiff(c("C2003", "C2004"), from)
  expect_equal(unmet_duty(game), foe)
  after <- advance(game)
  expect_equal(current_step(after)$key, "release")
  expect_equal(hex_distance(from, v2_unit(after, owing)$hex), 3)
  expect_gte(hex_distance(foe, v2_unit(after, owing)$hex), 3)
  expect_equal(v2_unit(after, owing)$cohesion, -3)
  expect_true(all(c("10.31", "10.36") %in% game_log(after)$case))
  expect_equal(after$done, character())
  # the other side is not in contact any more and owes nothing in its own half
  later <- v2_to(after, "release", side = sandfront:::other_side(side))
  expect_equal(sum(game_log(later, 200)$case == "10.31"), 1)
})

test_that("10.36, 15.34 (V416): the fall back follows ruling F13 and the paths given to advance()", {
  game <- v2_to(set_rulings(v2_contact(), F144 = "A"), "assault")
  side <- current_step(game)$side
  owing <- if (side == "commonwealth") "Riflemen" else "Fanti"
  from <- v2_unit(game, owing)$hex
  one <- game
  one$rulings$F13 <- "A"
  one <- advance(one)
  expect_equal(hex_distance(from, v2_unit(one, owing)$hex), 1)
  expect_equal(v2_unit(one, owing)$cohesion, 0)
  chosen <- v2_unit(advance(game), owing)$hex
  routes <- list(Riflemen = c("C2103", "C2203", "C2303"), Fanti = c("C2005", "C2006", "C2007"))
  named <- advance(game, paths = routes)
  expect_equal(v2_unit(named, owing)$hex, tail(routes[[owing]], 1))
  expect_true(is.character(chosen))
})

test_that("10.31 (V416): a side with no enemy next to it leaves the assault segment as before", {
  game <- game_new(example_map(), turn = 50) |>
    add_custom_unit("Riflemen", "Commonwealth", "C2003", v2_foot(6)) |>
    add_custom_unit("Fanti", "Italian", "C2010", v2_foot(6, "Italian"), stacking = 3) |>
    advance_to("release")
  expect_equal(v2_unit(game, "Riflemen")$hex, "C2003")
  expect_equal(v2_unit(game, "Riflemen")$cohesion, 0)
  expect_false("10.31" %in% game_log(game, 100)$case)
})

v2_pipeline <- function(cp = 0) {
  game_new(example_map(), turn = 50, logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Pioniere", "German", "C2101", strength_of("m", 3, "German"), category = "engineer", stacking = 1) |>
    add_dump("C2101", "axis", stores = 50, water = 50, fuel = 50) |>
    start_project("pipeline", "Pioniere") |>
    edit_unit("Pioniere", cp_spent = cp)
}

test_that("24.12, 52.21 (R2-L-33): the end of the stage works on the projects once, before the capability points are cleared", {
  long <- v2_pipeline()
  long$projects$needed <- 3
  expect_equal(v2_to(long, "stage end")$projects$done, 1)
  expect_equal(v2_to(v2_pipeline(), "stage end")$projects$done, 1)
  # 24.11: finished at the start of the next construction segment
  built <- v2_pipeline() |> v2_to("stage end") |> v2_to("construction")
  expect_true(any(built$works$kind == "pipeline" & built$works$hex == "C2101"))
  expect_equal(nrow(built$projects), 0)
  expect_equal(v2_unit(built, "Pioniere")$cp_spent, 0)
  busy <- v2_to(v2_pipeline(cp = 9), "stage end")
  expect_false(any(busy$works$kind == "pipeline"))
  expect_equal(busy$projects$done, 0)
  expect_equal(v2_unit(busy, "Pioniere")$cp_spent, 0)
  # the crew rests in the second stage and the pipeline is built after it
  expect_true(any(v2_to(v2_to(busy, "stage end"), "construction")$works$kind == "pipeline"))
})

v2_airfield <- function(...) {
  game_new(example_map(), turn = 50, logistics = TRUE, air = TRUE, strict = FALSE) |>
    add_planes("Hurricane Mk. I", 6, "C2002", squadron = "33 Sqn") |>
    add_sgsu("33 Sqn", "C2002")
}

test_that("35.14 (R2-L-34): the ground support units draw their upkeep at the tactical maintenance of each stage", {
  game <- v2_airfield() |> add_dump("C2002", "commonwealth", fuel = 10, stores = 10, water = 10)
  crew <- v2_unit(game, "33 Sqn")$unit_id
  before <- stock(advance_to(game, "air missions"), "C2002", "commonwealth")
  first <- advance_to(game, "air maintenance")
  now <- stock(first, "C2002", "commonwealth")
  expect_equal(c(before$fuel - now$fuel, before$water - now$water, before$stores - now$stores), c(1, 1, 1))
  expect_equal(sandfront:::get_mark(first, crew, "unsupplied"), 0)
  second <- advance_to(first, "air missions")
  before <- stock(second, "C2002", "commonwealth")
  now <- stock(advance(second), "C2002", "commonwealth")
  expect_equal(c(before$fuel - now$fuel, before$water - now$water, before$stores - now$stores), c(1, 1, 0))
  dry <- advance_to(v2_airfield(), "air maintenance")
  expect_equal(sandfront:::get_mark(dry, v2_unit(dry, "33 Sqn")$unit_id, "unsupplied"), 1)
  expect_equal(tail(game_log(dry)$case, 1), "35.14")
})

test_that("35.14, F162: under reading B a ground support unit owes fuel and water at the strategic maintenance too", {
  game <- v2_airfield() |> add_dump("C2002", "commonwealth", fuel = 20, stores = 10, water = 20)
  left <- function(state) {
    held <- stock(advance_to(state, "strategic maintenance"), "C2002", "commonwealth")
    c(held$fuel, held$water, held$stores)
  }
  expect_equal(left(game) - left(set_rulings(game, F162 = "B")), c(1, 1, 0))
})

test_that("30.25 (V275, R2-L-02): a ship that bombarded is in Alexandria when the stage ends", {
  game <- game_new(example_map(), turn = 50, strict = FALSE) |>
    add_custom_unit("Foot", "Italian", "C2305", strength_of("s", 6, "Italian")) |>
    add_ship("Valiant", "BB", 6, 12) |>
    add_ship("Ajax", "CA", 4, 8) |>
    sail("Valiant", "C2305", 60) |>
    sail("Ajax", "C2305", 60) |>
    bombard_from_sea("Valiant", "Foot", roll = 33)
  ended <- advance_to(game, "stage end")
  expect_equal(ended$ships$hex, c("Alexandria", "C2305"))
  expect_equal(ended$ships$in_port, c(0, 0))
  expect_equal(ended$ships$at_sea, game$ships$at_sea + 1)
  expect_true("30.25" %in% game_log(ended)$case)
  expect_equal(advance_to(ended, "stage end")$ships$in_port, c(1, 0))
})

test_that("31.0 (V594, R2-L-12): the units stacked with Rommel when the game starts began the stage with him", {
  game <- game_new(example_map(), turn = 50) |>
    add_custom_unit("Rommel", "German", "C2004", category = "leader") |>
    add_custom_unit("Pz", "German", "C2004", strength_of("Pz III H", 5)) |>
    add_custom_unit("Far", "German", "C2006", strength_of("Pz III H", 5)) |>
    add_custom_unit("Brits", "Commonwealth", "C2010", strength_of("Matilda Mk.II", 4))
  first <- advance(game, recall = c(1, 1))
  expect_true(sandfront:::with_rommel(first, v2_unit(first, "Pz")$unit_id))
  expect_false(sandfront:::with_rommel(first, v2_unit(first, "Far")$unit_id))
  moving <- advance_to(first, "movement")
  expect_equal(moving$clock$stage, 1)
  expect_true(sandfront:::with_rommel(moving, v2_unit(moving, "Pz")$unit_id))
})

v2_camp <- function() {
  map <- example_map()
  map$hexes$name[map$hexes$hex == "C2002"] <- "Helwan"
  game_new(map, turn = 50, strict = FALSE) |>
    add_custom_unit("Recruits", "Commonwealth", "C2002", v2_foot(6), basic_morale = 1) |>
    add_custom_unit("Instructors", "Commonwealth", "C2002", v2_foot(6), basic_morale = 1) |>
    edit_unit("Recruits", morale = 0, training = 5) |>
    train_units("Recruits")
}

test_that("17.33 (V222, R2-L-15): a unit that trained and then spent capability points loses the stage of training", {
  game <- v2_camp()
  expect_equal(c(v2_unit(game, "Recruits")$training, v2_unit(game, "Recruits")$morale), c(6, 1))
  kept <- advance_to(game, "stage end")
  expect_equal(c(v2_unit(kept, "Recruits")$training, v2_unit(kept, "Recruits")$morale), c(6, 1))
  expect_false("17.33" %in% game_log(kept, 100)$case)
  lost <- advance_to(edit_unit(game, "Recruits", cp_spent = 2), "stage end")
  expect_equal(c(v2_unit(lost, "Recruits")$training, v2_unit(lost, "Recruits")$morale), c(5, 0))
  expect_true("17.33" %in% game_log(lost)$case)
})

test_that("17.33, F161: under reading B an interrupted stage starts the count of training stages again", {
  game <- set_rulings(v2_camp(), F161 = "B")
  lost <- advance_to(edit_unit(game, "Recruits", cp_spent = 2), "stage end")
  expect_equal(v2_unit(lost, "Recruits")$training, 0)
  expect_equal(v2_unit(advance_to(game, "stage end"), "Recruits")$training, 6)
})

test_that("59.0 (R2-L-35): advance() goes no further once the last stage of the scenario is over", {
  game <- game_new(example_map(), turn = 50)
  game$options$end <- c(50, 1)
  ended <- advance_to(game, "stage end")
  expect_false(scenario_over(ended))
  over <- advance(ended)
  expect_true(scenario_over(over))
  stopped <- advance(over)
  expect_equal(stopped$clock, over$clock)
  expect_match(tail(game_log(stopped)$text, 1), "goes no further")
  expect_equal(nrow(advance(stopped)$log), nrow(stopped$log))
  expect_equal(advance_to(over, "movement")$clock, over$clock)
  expect_equal(sum(grepl("goes no further", advance_to(over, "movement")$log$text)), 1)
  expect_equal(advance_to(game, "turn end")$clock[c("turn", "stage", "step")], over$clock[c("turn", "stage", "step")])
})

test_that("59.2, 60.34 (R2-L-36): a scenario does not leave its first step before the set-up is complete", {
  open <- scenario_game("Graziani's Offensive", logistics = TRUE)
  expect_equal(v2_case(require_setup_complete(open)), "60.34")
  expect_equal(v2_case(advance(open)), "60.34")
  ready <- scenario_game("Graziani's Offensive")
  expect_equal(v2_case(require_setup_complete(ready)), "none")
  expect_equal(current_step(advance(ready))$step, 2)
})

v2_trucks <- function(turn, ...) {
  game_new(example_map(), turn = turn, ...) |>
    add_custom_unit("Rear", "Commonwealth", "E2002", category = "truck", trucks = c(0, 100, 0)) |>
    add_custom_unit("Front", "Commonwealth", "C2002", category = "truck", trucks = c(0, 100, 0)) |>
    add_custom_unit("Colonna", "Italian", "A2002", category = "truck", trucks = c(0, 100, 0))
}

test_that("32.57, 47.51 (R2-L-38): the first convoy stage of a month takes the motorization points of the month", {
  turn <- date_turn(1940, 11, 1)
  game <- advance_to(v2_trucks(turn), "convoy schedule")
  expect_equal(game$units$medium, c(100 - truck_losses(turn, "commonwealth", 200), 100, 100 - truck_losses(turn, "axis", 100)))
  expect_equal(sum(game_log(game)$case == "32.57"), 2)
  expect_equal(v2_case(monthly_truck_losses(game, "axis")), "32.57")
  later <- advance_to(v2_trucks(turn + 1), "convoy schedule")
  expect_equal(later$units$medium, c(100, 100, 100))
  flown <- advance_to(v2_trucks(turn, air = TRUE), "convoy schedule")
  expect_equal(flown$units$medium, c(100, 100, 100))
  empty <- advance_to(game_new(example_map(), turn = turn), "convoy schedule")
  expect_false("32.57" %in% game_log(empty)$case)
})

test_that("58.42 (R2-L-38): with the logistics game and no air game the trucks are lost in the same stage", {
  turn <- date_turn(1940, 11, 1)
  game <- advance_to(v2_trucks(turn, logistics = TRUE), "convoy schedule")
  expect_lt(sum(game$units$medium), 300)
  expect_equal(sum(game_log(game)$case == "58.42"), 2)
})

test_that("7.14 (R2-A-07): the dice given on leaving the first step decide the first initiative", {
  game <- game_new(example_map(), turn = 50) |>
    add_custom_unit("Pz", "German", "C2004", strength_of("Pz III H", 5)) |>
    add_custom_unit("Brits", "Commonwealth", "C2010", strength_of("Matilda Mk.II", 4))
  for (i in 1:5) {
    expect_equal(advance(game, leaving = c(1, 6))$clock$initiative, "axis")
    expect_equal(advance(game, leaving = c(6, 1))$clock$initiative, "commonwealth")
    expect_equal(advance(game, rolls = c(1, 6))$clock$initiative, "axis")
  }
  later <- game_new(example_map(), turn = 50, stage = 2) |>
    add_custom_unit("Pz", "German", "C2004", strength_of("Pz III H", 5))
  expect_equal(advance(later, leaving = c(1, 6))$clock$initiative, "axis")
  expect_equal(advance(later, leaving = c(6, 1))$clock$initiative, "commonwealth")
})

v2_stacks <- function(scenario = FALSE) {
  game <- game_new(example_map(), turn = 50)
  if (scenario) {
    # a scenario with its set-up still open, and no units but the ones below
    game <- scenario_game("Graziani's Offensive")
    game$units <- game$units[0, ]
    game$strength <- game$strength[0, ]
  }
  for (i in 1:3) game <- add_custom_unit(game, paste("Fanti", i), "Italian", "C2004", v2_foot(6, "Italian"), stacking = 3)
  game |>
    add_custom_unit("Bersaglieri", "Italian", "C2006", v2_foot(6, "Italian"), stacking = 1) |>
    add_custom_unit("Riflemen", "Commonwealth", "C2012", v2_foot(6))
}

test_that("9.3, 9.31 (R2-A-03): the limit is tested for the hexes of the side whose movement segment ends", {
  game <- v2_stacks()
  expect_equal(overstacked(game)$hex, "C2004")
  axis <- advance_to(game, "movement", side = "axis")
  expect_equal(v2_case(advance(axis)), "9.31")
  fixed <- edit_unit(axis, "Fanti 3", hex = "C2005")
  expect_equal(current_step(advance(fixed))$key, "breakdown")
  other <- advance_to(v2_at(game, "reserve", "commonwealth"), "movement", side = "commonwealth")
  expect_equal(current_step(other)$side, "commonwealth")
  expect_equal(current_step(advance(other))$key, "breakdown")
})

test_that("9.31, 9.32 (R2-A-03): a stack of the printed set-up stands over the limit until a unit joins or leaves it", {
  game <- v2_stacks(scenario = TRUE)
  axis <- advance_to(v2_at(game, "reserve", "axis"), "movement", side = "axis")
  expect_equal(overstacked(axis)$hex, "C2004")
  expect_equal(current_step(advance(axis))$key, "breakdown")
  joined <- edit_unit(axis, "Bersaglieri", hex = "C2004")
  expect_equal(v2_case(advance(joined)), "9.31")
  left <- edit_unit(axis, "Fanti 3", hex = "C2005")
  expect_equal(current_step(advance(left))$key, "breakdown")
  # once it has changed it is a stack like any other: the unit that comes back is refused
  back <- advance_to(advance(left), "movement", side = "axis") |> edit_unit("Fanti 3", hex = "C2004")
  expect_equal(v2_case(advance(back)), "9.31")
  literal <- axis
  literal$rulings$F160 <- "B"
  expect_equal(v2_case(advance(literal)), "9.31")
})

test_that("9.31, 61.2 (R2-A-03): a strict Race for Tobruk with a printed stack over the limit leaves its movement segments", {
  game <- scenario_game("The Race for Tobruk", printed_map(), strict = TRUE)
  expect_gt(nrow(overstacked(game)), 0)
  moved <- advance_to(game, "breakdown", side = "commonwealth")
  expect_equal(current_step(moved)$key, "breakdown")
})

test_that("5.2: a quiet operations stage of a small scenario runs from the first step to the end of the stage", {
  game <- scenario_game("Graziani's Offensive")
  steps <- 0
  repeat {
    game <- advance(game)
    steps <- steps + 1
    if (current_step(game)$key == "stage end") break
  }
  expect_gte(steps, 30)
  expect_equal(game$clock$stage, 1)
  expect_equal(tail(game_log(game)$case, 1), "6.24")
  expect_false(any(c("10.31", "9.31") %in% game_log(game, 500)$case))
})
