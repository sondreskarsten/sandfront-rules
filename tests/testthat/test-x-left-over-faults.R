case_of <- function(code) {
  out <- tryCatch(code, rule_violation = \(e) e)
  if (inherits(out, "rule_violation")) out$case else NA_character_
}

air_game <- function(strict = FALSE, ...) {
  game <- game_new(example_map(), air = TRUE, strict = strict, ...)
  game$weather <- list(kind = "normal", sections = LETTERS[1:5])
  game
}

at_key <- function(game, key, side = "axis") {
  game$clock$player_a <- side
  steps <- sequence_of_play(game$options$logistics, game$options$air)
  game$clock$step <- which(steps$key == key)[1]
  game
}

test_that("28.17, 28.23: prisoners without a guard are gone when the stage ends", {
  game <- game_new(example_map(), strict = FALSE)
  game$prisoners <- tibble::tibble(hex = "C2004", side = "commonwealth", nation = "Italian", points = 6, guards = 0)
  ended <- sandfront:::end_stage(game)
  expect_equal(sum(ended$prisoners$points[ended$prisoners$side == "commonwealth"]), 0)
  game$prisoners$guards <- 2
  held <- sandfront:::end_stage(game)
  expect_equal(sum(held$prisoners$points[held$prisoners$side == "commonwealth"]), 6)
})

test_that("40.26: an offensive patrol attacks the planes that fly into its zone", {
  sky <- air_game() |>
    add_custom_unit("Foot", "Commonwealth", "C2004") |>
    add_planes("Bf. 109E", 12, "C2010", "German", "JG 27") |>
    add_planes("Blenheim Mk. IV", 12, "C2002", "Commonwealth", "55 Sqn") |>
    fly_mission("JG 27", "C2005", "CAP-O") |>
    fly_mission("55 Sqn", "C2004", "bomb")
  met <- sandfront:::meet_patrols(sky)
  expect_true("40.26" %in% game_log(met)$case)
  expect_true("45.5" %in% game_log(met)$case)
  far <- sky
  far$planes$target[far$planes$squadron == "55 Sqn"] <- "C2007"
  expect_false("45.5" %in% game_log(sandfront:::meet_patrols(far))$case)
  two <- sky
  two$planes$count[two$planes$squadron == "JG 27"] <- 2
  expect_false("45.5" %in% game_log(sandfront:::meet_patrols(two))$case)
  covered <- add_planes(sky, "Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    add_planes("Hurricane Mk. I", 6, "C2002", squadron = "73 Sqn") |> fly_mission("33 Sqn", "C2004", "CAP-D") |> fly_mission("73 Sqn", "C2004", "CAP-D")
  expect_true("45.5" %in% game_log(sandfront:::meet_patrols(covered))$case)
})

test_that("4.44, 40.54: only configuration 2 of the Hurricane IID strafes armor", {
  expect_equal(case_of(strafe(16, "armor", plane = "Hurricane Mk. IID", roll = 66, dice = c(1, 1, 1), configuration = 1)), "40.54")
  expect_true(is.na(case_of(strafe(16, "armor", plane = "Hurricane Mk. IID", roll = 66, dice = c(1, 1, 1)))))
})

test_that("41.12, 41.21: a bombing or strafing mission names its kind of target before the flight", {
  game <- air_game(strict = TRUE) |>
    add_custom_unit("Foot", "Italian", "C2004") |>
    add_planes("Blenheim Mk. IV", 12, "C2002", "Commonwealth", "55 Sqn") |>
    at_key("air assignment")
  expect_equal(case_of(fly_mission(game, "55 Sqn", "C2004", "bomb")), "41.12")
  sent <- fly_mission(game, "55 Sqn", "C2004", "bomb", aim = "units") |> at_key("air missions")
  expect_equal(case_of(drop_bombs(sent, "55 Sqn", "dump")), "41.12")
  expect_true("41.5" %in% game_log(drop_bombs(sent, "55 Sqn", "units", "Foot", roll = 66))$case)
  expect_equal(sandfront:::bombed_as(c("armor", "dump", "planes")), c("units", "dump", "air facility"))
})

test_that("50.2: flak short of ammunition fires the points it can pay for", {
  battery <- function(ammunition) {
    game_new(example_map(), air = TRUE, logistics = TRUE, strict = FALSE) |>
      add_custom_unit("Flak", "German", "C2004", strength_of("Heavy (88mm Flak)", 6, "German"), category = "anti-air") |>
      add_dump("C2004", "axis", ammunition = ammunition, fuel = 0, stores = 0, water = 0) |>
      add_planes("Blenheim Mk. IV", 12, "C2002", "Commonwealth", "55 Sqn") |>
      fly_mission("55 Sqn", "C2004", "bomb") |>
      fire_flak("C2004", "axis", rolls = c(11, 11))
  }
  points <- function(game) as.numeric(stringr::str_extract(tail(game_log(game)$text[game_log(game)$case == "46.3"], 1), "^\\d+"))
  expect_equal(points(battery(12)), 2 * points(battery(6)))
  expect_equal(sum(battery(7)$supplies$ammunition), 1)
  expect_equal(points(battery(1)), 0)
})

test_that("37.23: planes that crash land wait a stage, and the pilot of a lost plane dies or comes back", {
  wreck <- air_game() |>
    add_sgsu("33 Sqn", "C2002") |>
    add_planes("Hurricane Mk. I", 3, "C2002", squadron = "33 Sqn", pilot = 3) |>
    fly_mission("33 Sqn", "C2004", "CAP-O")
  wreck <- sandfront:::set_mark(wreck, "33 Sqn @ C2004", "crash", 1, "stage")
  down <- return_planes(wreck, rolls = c(5, 1, 2, 6, 3, 6))
  expect_equal(down$planes$count, 2)
  expect_true(down$pilots$alive)
  expect_equal(down$pilots$grounded, sandfront:::stage_index(down) + 2)
  expect_false(return_planes(wreck, rolls = c(5, 6, 2, 6, 3, 6))$pilots$alive)
  now <- ready_planes(down, "33 Sqn", roll = 1)
  expect_equal(now$planes$refitted, 0)
  expect_equal(now$planes$fuelled, 0)
  later <- down
  later$marks <- later$marks[!grepl("crash landed", later$marks$mark), ]
  expect_equal(ready_planes(later, "33 Sqn", roll = 1)$planes$fuelled, 2)
})

test_that("38.43: an abort does not multiply the armed planes", {
  game <- air_game() |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    fly_mission("33 Sqn", "C2004", "CAP-O")
  game$planes$armed <- 5
  split <- abort_mission(game, "33 Sqn", count = 4)
  expect_equal(sum(split$planes$armed), 5)
  expect_true(all(split$planes$armed <= split$planes$count))
})

test_that("19.43, 19.44: detaching an assigned unit stops nobody", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("HQ", "Commonwealth", "C2002", strength_of("A9 Cruiser", 1), category = "headquarters", stacking = 3) |>
    add_custom_unit("Bn", "Commonwealth", "C2002", strength_of("A13 Cruiser", 6), category = "tank")
  game <- edit_unit(game, "Bn", attached_to = game$units$unit_id[1], assigned_to = game$units$unit_id[1]) |> at_key("movement", "commonwealth")
  expect_false(any(detach_unit(game, "Bn")$units$halted))
  loose <- edit_unit(game, "Bn", assigned_to = NA)
  expect_true(any(detach_unit(loose, "Bn")$units$halted))
})

test_that("54.14: the side that is not phasing blows a dump only when it retreats", {
  game <- game_new(example_map(), logistics = TRUE) |>
    add_custom_unit("Pz", "German", "C2004", strength_of("Pz III H", 5)) |>
    add_dump("C2004", "axis", ammunition = 50)
  expect_equal(case_of(demolish_dump(at_key(game, "movement", "commonwealth"), "Pz", roll = 4)), "54.14")
  expect_true(is.na(case_of(demolish_dump(at_key(game, "movement", "axis"), "Pz", roll = 4))))
  expect_true(is.na(case_of(demolish_dump(at_key(game, "retreat", "commonwealth"), "Pz", roll = 4, retreating = TRUE))))
})

test_that("45.24: a defending plane fires at the attacker its owner names", {
  two <- tibble::tibble(tacair = c(4, 4), pilot = 0, maneuver = 30, fighter = TRUE, armed = TRUE)
  one <- two[1, ]
  aces <- function(replies) air_battle(two, one, c(1, 1), rolls = c(11, 66, 66), replies = replies)
  down <- function(out) which(out$shot_down[out$side == "attacker"])
  expect_equal(down(aces(NULL)), down(aces(1)))
  expect_equal(down(aces(2)), 2)
  expect_equal(case_of(aces(3)), "45.24")
})

test_that("33.0: both sides set squadrons aside before the Axis rolls for Malta", {
  game <- air_game(strict = TRUE) |>
    add_planes("Wellington Mk. I", 12, "C2002", squadron = "37 Sqn") |>
    at_key("air planning")
  expect_true(is.na(case_of(designate_strategic(game, "37 Sqn"))))
  rolled <- sandfront:::set_mark(game, "Malta", "raid level", 1, "turn")
  expect_equal(case_of(designate_strategic(rolled, "37 Sqn")), "33.0")
})

test_that("20.63, F129: arrivals are planned in the phase that the outline of the game names", {
  land <- game_new(example_map(), turn = 40)
  full <- game_new(example_map(), turn = 40, logistics = TRUE, air = TRUE)
  expect_true(is.na(case_of(plan_replacements(at_key(land, "convoy schedule"), "German", "Infantry", 1))))
  expect_equal(case_of(plan_replacements(at_key(land, "arrival"), "German", "Infantry", 1)), "5.2")
  expect_true(is.na(case_of(plan_replacements(at_key(full, "arrival"), "German", "Infantry", 1))))
  expect_equal(case_of(plan_replacements(at_key(full, "convoy schedule"), "German", "Infantry", 1)), "5.2")
})
