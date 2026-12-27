v2_matilda <- function(n = 4) strength_of("Matilda Mk.II", n)
v2_panzer <- function(n = 9) strength_of("Pz III H", n)
v2_foot <- function(n = 6, nation = "Commonwealth") strength_of("m", n, nation)
v2_base <- function(...) game_new(example_map(), strict = FALSE, ...)
v2_at <- function(game, key, side = "commonwealth", strict = TRUE, nth = 1) {
  game$options$strict <- strict
  game$clock$player_a <- side
  game$clock$step <- which(sequence_of_play(game$options$logistics, game$options$air)$key == key)[nth]
  game$clock$stage <- 1
  game
}
v2_unit <- function(game, name) game$units[game$units$name == name, ]
v2_case <- function(code) tryCatch({
  code
  "none"
}, rule_violation = function(e) e$case)
v2_mark <- function(game, unit, mark, value = 1, until = "stage") {
  game$marks <- dplyr::bind_rows(game$marks, tibble::tibble(subject = as.character(find_unit(game, unit)), mark = mark, value = value, until = until))
  game
}
v2_attach <- function(game, unit, parent) edit_unit(game, unit, attached_to = find_unit(game, parent))
v2_cases <- function(game) game_log(game)$case

test_that("41.91 (R2-L-04, V344): the mark made with the air pin says whether the unit was in an enemy zone", {
  game <- v2_base() |>
    add_custom_unit("Pinned", "Commonwealth", "C2004", v2_matilda()) |>
    add_custom_unit("Foe", "Italian", "C2005", v2_panzer(), stacking = 2) |>
    v2_at("movement", strict = FALSE) |>
    edit_unit("Pinned", air_pinned = TRUE)
  # pinned in the zone; the enemy has moved since and still stands next to the unit
  in_zone <- v2_mark(edit_unit(game, "Foe", moved_now = TRUE), "Pinned", "air pinned in zone", 1)
  expect_equal(v2_case(move_unit(in_zone, "Pinned", "C2003")), "41.91")
  # pinned outside any zone; the enemy that stands there now does not hold it
  outside <- v2_mark(game, "Pinned", "air pinned in zone", 0)
  expect_equal(v2_unit(move_unit(outside, "Pinned", "C2003"), "Pinned")$hex, "C2003")
  # F153 B: the zone the unit is in when it wants to move binds it, whenever it was pinned
  expect_equal(v2_case(move_unit(set_rulings(outside, F153 = "B"), "Pinned", "C2003")), "41.91")
  # without the mark the units that have not moved since decide
  expect_equal(v2_case(move_unit(game, "Pinned", "C2003")), "41.91")
  expect_equal(v2_unit(move_unit(edit_unit(game, "Foe", moved_now = TRUE), "Pinned", "C2003"), "Pinned")$hex, "C2003")
})

test_that("41.92 (R2-L-04): player B's pinned unit does not move in player A's part, and the case is 41.92", {
  game <- v2_base() |>
    add_custom_unit("Pinned", "Commonwealth", "C2004", v2_matilda()) |>
    v2_at("movement", side = "axis", strict = FALSE) |>
    edit_unit("Pinned", air_pinned = TRUE)
  expect_false(air_pin(20, "B", "A")$may_move)
  expect_equal(v2_case(move_unit(game, "Pinned", "C2003")), "41.92")
  own <- v2_at(game, "movement", side = "axis", strict = FALSE, nth = 2)
  expect_equal(current_step(own)$player, "B")
  expect_equal(v2_unit(move_unit(own, "Pinned", "C2003"), "Pinned")$hex, "C2003")
})

test_that("52.6 (R2-L-19, V153): an Italian battalion without pasta that falls to -10 in a retreat acts as at -26", {
  game <- v2_base(logistics = TRUE) |>
    add_custom_unit("Fanti", "Italian", "C2004", v2_foot(6, "Italian")) |>
    v2_at("assault", side = "commonwealth", strict = FALSE)
  id <- find_unit(game, "Fanti")
  # the three disorganization points of 10.36
  hungry <- v2_mark(edit_unit(game, "Fanti", cohesion = -7), "Fanti", "no pasta", 1, "turn")
  back <- fall_back(hungry, "Fanti", c("C2003", "C2002", "C2001"))
  expect_equal(v2_unit(back, "Fanti")$cohesion, -26)
  expect_equal(get_mark(back, id, "cohesion before pasta", missing = NA), -10)
  expect_true("52.6" %in% v2_cases(back))
  fed <- fall_back(edit_unit(game, "Fanti", cohesion = -7), "Fanti", c("C2003", "C2002", "C2001"))
  expect_equal(v2_unit(fed, "Fanti")$cohesion, -10)
  # the points for breaking contact go beyond the allowance, through spend_cp()
  pressed <- edit_unit(game, "Fanti", engaged = TRUE)
  step <- v2_unit(fall_back(pressed, "Fanti", "C2003", barred = TRUE), "Fanti")$cp_spent - 4
  late <- edit_unit(pressed, "Fanti", cohesion = -9, cp_spent = unit_cpa(pressed, "Fanti") - step)
  expect_equal(v2_unit(fall_back(late, "Fanti", "C2003", barred = TRUE), "Fanti")$cohesion, -13)
  starved <- fall_back(v2_mark(late, "Fanti", "no pasta", 1, "turn"), "Fanti", "C2003", barred = TRUE)
  expect_equal(v2_unit(starved, "Fanti")$cohesion, -26)
  expect_equal(get_mark(starved, id, "cohesion before pasta", missing = NA), -13)
})

test_that("51.23 (R2-L-20, V119): a unit on half rations does not choose to enter an enemy zone or to pass its allowance", {
  game <- v2_base(logistics = TRUE) |>
    add_custom_unit("Tanks", "Commonwealth", "C2003", v2_matilda()) |>
    add_custom_unit("Foe", "German", "C2006", v2_panzer(20), stacking = 2) |>
    add_dump("C2003", "commonwealth", ammunition = 100, fuel = 500, water = 100, stores = 100) |>
    add_dump("C2006", "axis", ammunition = 50) |>
    issue_ammunition() |>
    v2_at("movement", strict = FALSE)
  expect_true("C2005" %in% controlled_hexes(game, "axis"))
  expect_equal(v2_unit(move_unit(game, "Tanks", c("C2004", "C2005")), "Tanks")$hex, "C2005")
  hungry <- v2_mark(game, "Tanks", "half rations", 1, "turn")
  expect_false(supply_limits(hungry, "Tanks")$may_enter_zoc)
  expect_equal(v2_case(move_unit(hungry, "Tanks", c("C2004", "C2005"))), "51.23")
  expect_equal(v2_unit(move_unit(hungry, "Tanks", "C2004"), "Tanks")$hex, "C2004")
  # the allowance
  cpa <- unit_cpa(game, "Tanks")
  expect_equal(v2_unit(move_unit(edit_unit(game, "Tanks", cp_spent = cpa), "Tanks", "C2004"), "Tanks")$hex, "C2004")
  expect_equal(v2_case(move_unit(edit_unit(hungry, "Tanks", cp_spent = cpa), "Tanks", "C2004")), "51.23")
})

test_that("51.23 (R2-L-20): a reaction is a choice too, and stays within the allowance on half rations", {
  game <- v2_base(logistics = TRUE) |>
    add_custom_unit("Tanks", "Commonwealth", "C2003", v2_matilda()) |>
    add_custom_unit("Foe", "German", "C2004", v2_panzer(20), stacking = 2) |>
    add_dump("C2003", "commonwealth", fuel = 500, water = 100, stores = 100) |>
    v2_at("movement", side = "axis", strict = FALSE)
  game <- edit_unit(game, "Tanks", cp_spent = unit_cpa(game, "Tanks"))
  expect_equal(v2_unit(react(game, "Tanks", "C2002", approached_by = "Foe"), "Tanks")$hex, "C2002")
  hungry <- v2_mark(game, "Tanks", "half rations", 1, "turn")
  expect_equal(v2_case(react(hungry, "Tanks", "C2002", approached_by = "Foe")), "51.23")
})

test_that("48.0, segment 5 (R2-L-14, V222): a unit that trained does not move voluntarily in that operations stage", {
  map <- example_map()
  map$hexes$name[map$hexes$hex == "C2003"] <- "Helwan"
  game <- game_new(map) |>
    add_custom_unit("Recruits", "Commonwealth", "C2003", v2_matilda(), basic_morale = 2) |>
    add_custom_unit("Others", "Commonwealth", "C2003", v2_matilda(), basic_morale = 2) |>
    edit_unit("Recruits", morale = 0)
  game <- advance_to(game, "declaration") |> choose_player_a("commonwealth")
  game <- advance_to(game, "training") |> train_units("Recruits")
  id <- find_unit(game, "Recruits")
  expect_equal(get_mark(game, id, "trained"), 1)
  game <- advance_to(game, "movement")
  expect_equal(phasing_side(game), "commonwealth")
  expect_equal(v2_case(move_unit(game, "Recruits", "C2004")), "48.0")
  expect_equal(v2_unit(move_unit(game, "Others", "C2004"), "Others")$hex, "C2004")
  # the next operations stage
  later <- advance_to(advance_to(game, "stage end"), "movement")
  expect_equal(get_mark(later, id, "trained"), 0)
  if (identical(phasing_side(later), "commonwealth")) expect_equal(v2_unit(move_unit(later, "Recruits", "C2004"), "Recruits")$hex, "C2004")
})

test_that("21.24 (R2-L-21, V432): breakdown is checked in the breakdown step, by the sequence itself", {
  game <- game_new(example_map()) |>
    add_custom_unit("Tanks", "Commonwealth", "C2101", strength_of("Crusader Mk.I", 20))
  game <- advance_to(game, "declaration") |> choose_player_a("commonwealth")
  game <- advance_to(game, "movement") |> move_unit("Tanks", c("C2102", "C2103", "C2104"))
  bp <- v2_unit(game, "Tanks")$bp
  expect_gt(bp, 0)
  expect_equal(v2_case(check_breakdowns(game, "Tanks", rolls = 11)), "5.2")
  at <- advance(game)
  expect_equal(current_step(at)$key, "breakdown")
  expect_equal(v2_unit(check_breakdowns(at, "Tanks", rolls = 11), "Tanks")$bp_checked, bp)
  past <- advance(at, rolls = 11)
  expect_true("21.24" %in% v2_cases(past))
  expect_equal(v2_unit(past, "Tanks")$bp_checked, bp)
  expect_equal(v2_case(check_breakdowns(advance_to(past, "patrol"), "Tanks", rolls = 11)), "5.2")
})

v2_formation <- function(reading) {
  game <- v2_base() |>
    add_custom_unit("HQ", "Commonwealth", "C2004", strength_of("b", 1, "Commonwealth"), category = "headquarters", stacking = 5) |>
    add_custom_unit("Bn A", "Commonwealth", "C2004", v2_matilda(), stacking = 1) |>
    add_custom_unit("Bn B", "Commonwealth", "C2004", v2_matilda(), stacking = 1) |>
    add_custom_unit("Foe", "German", "C2006", v2_panzer(20), stacking = 2)
  hq <- find_unit(game, "HQ")
  game <- edit_unit(game, c("Bn A", "Bn B"), attached_to = hq, assigned_to = hq) |>
    edit_unit("Bn A", pinned = TRUE) |>
    v2_at("retreat", side = "axis", strict = FALSE)
  game$rulings$F113 <- reading
  game
}

test_that("12.44 erratum, 13.1, 19.43 (R2-L-22, V497): F113 read literally, no unit of a pinned battalion's formation retreats while attached", {
  game <- v2_formation("B")
  expect_equal(v2_case(retreat_before_assault(game, "Bn A", "C2003")), "13.1")
  expect_equal(v2_case(retreat_before_assault(game, "HQ", "C2003")), "12.44")
  expect_equal(v2_case(retreat_before_assault(game, "Bn B", "C2003")), "13.1")
  free <- detach_unit(game, "Bn B")
  gone <- retreat_before_assault(free, "Bn B", "C2003")
  expect_equal(v2_unit(gone, "Bn B")$hex, "C2003")
  expect_true(is.na(v2_unit(gone, "Bn B")$attached_to))
  expect_equal(v2_unit(gone, "Bn A")$hex, "C2004")
  # no pin in the formation: nothing changes
  calm <- edit_unit(game, "Bn A", pinned = FALSE)
  expect_equal(unique(retreat_before_assault(calm, "HQ", "C2003")$units$hex[1:3]), "C2003")
})

test_that("F113 (R2-L-22, V497): the code follows the recorded default of the open point", {
  game <- v2_formation("B")
  game$rulings$F113 <- NULL
  expect_equal(ruling("F113"), "A")
  expect_equal(v2_case(retreat_before_assault(game, "Bn B", "C2003")), "none")
  expect_equal(v2_case(retreat_before_assault(game, "HQ", "C2003")), "12.44")
  expect_equal(v2_case(retreat_before_assault(game, "Bn A", "C2003")), "13.1")
})

test_that("19.43 (R2-L-22, V497): under reading C of F113 what is not pinned retreats and the units that part are detached for 1 point each", {
  game <- v2_formation("C")
  hq <- find_unit(game, "HQ")
  plain <- v2_unit(retreat_before_assault(edit_unit(game, "Bn B", attached_to = NA_integer_), "Bn B", "C2003"), "Bn B")$cp_spent
  alone <- retreat_before_assault(game, "Bn B", "C2003")
  expect_equal(v2_unit(alone, "Bn B")$hex, "C2003")
  expect_true(is.na(v2_unit(alone, "Bn B")$attached_to))
  expect_equal(v2_unit(alone, "Bn B")$cp_spent, plain + 1)
  expect_equal(v2_unit(alone, "HQ")$cp_spent, 1)
  expect_true("19.43" %in% v2_cases(alone))
  rest <- retreat_before_assault(game, "HQ", "C2003")
  expect_equal(rest$units$hex[1:3], c("C2003", "C2004", "C2003"))
  expect_true(is.na(v2_unit(rest, "Bn A")$attached_to))
  expect_equal(v2_unit(rest, "Bn B")$attached_to, hq)
  expect_equal(v2_unit(rest, "Bn A")$cp_spent, 1)
  expect_equal(v2_case(retreat_before_assault(game, "Bn A", "C2003")), "13.1")
})

test_that("35.12, 35.27 (R2-L-40): a ground support unit without a combat unit is eliminated when an enemy combat unit moves next to it", {
  game <- game_new(example_map(), air = TRUE, strict = FALSE, turn = 30) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    add_sgsu("33 Sqn", "C2002") |>
    add_custom_unit("Panzer", "German", "C2005", v2_panzer(5)) |>
    v2_at("movement", side = "axis", strict = FALSE)
  far <- move_unit(game, "Panzer", "C2004")
  expect_true(v2_unit(far, "33 Sqn")$active)
  near <- move_unit(game, "Panzer", c("C2004", "C2003"))
  expect_true(v2_unit(near, "33 Sqn")$active)
  # F210: it gets away before the next move of the other side, or is lost
  fled <- react(near, "33 Sqn", "C2001", approached_by = "Panzer") |> advance()
  expect_true(v2_unit(fled, "33 Sqn")$active)
  expect_equal(fled$planes$side, "commonwealth")
  near <- advance(near)
  expect_false(v2_unit(near, "33 Sqn")$active)
  expect_true(all(c("35.12", "35.27") %in% v2_cases(near)))
  expect_equal(near$planes$side, "axis")
  guarded <- add_custom_unit(game, "Guard", "Commonwealth", "C2002", v2_matilda()) |> move_unit("Panzer", c("C2004", "C2003"))
  expect_true(v2_unit(guarded, "33 Sqn")$active)
  expect_equal(guarded$planes$side, "commonwealth")
  # a unit that is no combat unit eliminates nothing
  lorries <- add_custom_unit(game, "Lorries", "German", "C2005", trucks = c(0, 4, 0)) |>
    edit_unit("Panzer", hex = "C2010") |>
    v2_at("truck convoy", side = "axis", strict = FALSE) |>
    move_unit("Lorries", c("C2004", "C2003"))
  expect_true(v2_unit(lorries, "33 Sqn")$active)
})

test_that("28.25 (R2-L-40): escapees alone in a hex are recaptured when a unit of their captor moves into it", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 12, "Italian")) |>
    add_custom_unit("Rifles", "Commonwealth", "C2004", v2_foot()) |>
    surrender_units("Foot", "commonwealth") |>
    edit_unit("Rifles", hex = "C2006") |>
    release_unguarded() |>
    v2_at("movement", strict = FALSE)
  expect_equal(game$prisoners$side, "escaped from commonwealth")
  past <- move_unit(game, "Rifles", "C2005")
  expect_equal(past$prisoners$side, "escaped from commonwealth")
  caught <- move_unit(game, "Rifles", c("C2005", "C2004"))
  expect_equal(caught$prisoners$side, "commonwealth")
  expect_true("28.25" %in% v2_cases(caught))
  # their own side does not recapture them
  own <- add_custom_unit(game, "Fanti", "Italian", "C2003", v2_foot(6, "Italian")) |>
    v2_at("movement", side = "axis", strict = FALSE)
  met <- move_unit(own, "Fanti", "C2004")
  expect_false("28.25" %in% v2_cases(met))
})

test_that("26.24, addendum 23.15 (R2-L-10, V217): a tank battalion with six Scorpion points is its own engineer escort in a minefield", {
  game <- v2_base() |>
    add_custom_unit("42 RTR", "Commonwealth", "C2003", strength_of("Scorpion", 6)) |>
    add_custom_unit("Tanks", "Commonwealth", "C2003", v2_matilda()) |>
    v2_at("movement", strict = FALSE)
  game$works <- tibble::tibble(hex = "C2004", kind = "minefield", level = 1, max_level = 1, side = "axis")
  few <- game
  few$strength$toe[few$strength$model == "Scorpion"] <- 5
  flail <- move_unit(game, "42 RTR", "C2004", rolls = 6)
  plain <- move_unit(few, "42 RTR", "C2004", rolls = 6)
  expect_false("26.25" %in% v2_cases(flail))
  expect_true("26.25" %in% v2_cases(plain))
  expect_lt(v2_unit(flail, "42 RTR")$cp_spent, v2_unit(plain, "42 RTR")$cp_spent)
  # a unit stacked with it goes through behind it when the caller says so
  expect_equal(v2_case(move_unit(few, "Tanks", "C2004", engineers = TRUE, rolls = 1)), "26.24")
  led <- move_unit(game, "Tanks", "C2004", engineers = TRUE, rolls = 6)
  expect_false("26.25" %in% v2_cases(led))
})

v2_rommel <- function() {
  v2_base() |>
    add_custom_unit("Rommel", "German", "C2004", category = "headquarters", stacking = 0) |>
    add_custom_unit("Staff", "German", "C2001", category = "headquarters", stacking = 0)
}

test_that("31.0, item 1 (R2-L-13): the Rommel counter has a capability point allowance of 60", {
  game <- v2_rommel()
  expect_equal(unit_cpa(game, "Rommel"), 60)
  expect_equal(unit_cpa(game, "Staff"), 30)
  moved <- move_unit(v2_at(game, "movement", side = "axis", strict = FALSE), "Rommel", c("C2003", "C2002"))
  expect_equal(v2_unit(moved, "Rommel")$cohesion, 0)
})

test_that("31.0, item 2 (R2-L-13): Rommel reacts to any unit but the Long Range Desert Group", {
  game <- v2_rommel() |>
    add_custom_unit("Recce", "Commonwealth", "C2005", strength_of("Matilda Mk.II", 20), stacking = 2) |>
    add_custom_unit("Lorries", "Commonwealth", "C2104", trucks = c(0, 4, 0)) |>
    add_custom_unit("LRDG 1", "Commonwealth", "C2104", category = "raider") |>
    v2_at("movement", side = "commonwealth", strict = FALSE)
  game <- edit_unit(game, "Rommel", cp_spent = 0)
  expect_equal(v2_unit(react(game, "Rommel", "C2003", approached_by = "Recce"), "Rommel")$hex, "C2003")
  game <- edit_unit(game, "Recce", hex = "C2010")
  expect_equal(v2_unit(react(game, "Rommel", "C2003", approached_by = "Lorries"), "Rommel")$hex, "C2003")
  expect_equal(v2_case(react(game, "Rommel", "C2003", approached_by = "LRDG 1")), "31.0")
  expect_equal(v2_case(react(edit_unit(game, "Staff", hex = "C2004"), "Staff", "C2003", approached_by = "Lorries")), "8.51")
})

test_that("31.0, item 2 (R2-L-13): Rommel retreats before assault through enemy zones of control without penalty", {
  game <- v2_rommel() |>
    add_custom_unit("Tanks", "Commonwealth", "C2005", strength_of("Matilda Mk.II", 20), stacking = 2) |>
    add_custom_unit("More", "Commonwealth", "C2001", strength_of("Matilda Mk.II", 20), stacking = 2) |>
    edit_unit("Staff", hex = "C2004") |>
    v2_at("retreat", side = "commonwealth", strict = FALSE)
  hostile <- controlled_hexes(game, "commonwealth")
  expect_true(all(c("C2004", "C2002") %in% hostile))
  expect_false("C2003" %in% hostile)
  away <- retreat_before_assault(game, "Rommel", c("C2003", "C2002"))
  expect_equal(v2_unit(away, "Rommel")$hex, "C2002")
  plain <- retreat_before_assault(edit_unit(game, c("Tanks", "More"), hex = "C2010"), "Rommel", c("C2003", "C2002"))
  expect_equal(v2_unit(away, "Rommel")$cp_spent, v2_unit(plain, "Rommel")$cp_spent)
  expect_true(v2_case(retreat_before_assault(game, "Staff", c("C2003", "C2002"))) %in% c("10.29", "8.15"))
})
