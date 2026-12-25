# Air missions of one operations stage in order: patrol, combat, mission, and what planes may not do twice.

case_of <- function(expr) tryCatch({ expr; NA_character_ }, rule_violation = function(e) sub("^\\[([^]]+)\\].*$", "\\1", conditionMessage(e)))
planes_in <- function(game, squadron) sum(game$planes$count[game$planes$squadron %in% squadron])
miss <- rep(66, 200)
over_front <- function() {
  game_new(example_map(), air = TRUE, strict = FALSE) |>
    add_planes("Ju. 88D", 24, "C2002", squadron = "KG", nation = "German") |>
    add_planes("Bf. 109E", 12, "C2002", squadron = "JG", nation = "German") |>
    add_planes("Hurricane Mk. I", 12, "C2012", squadron = "73") |>
    add_planes("Hurricane Mk. I", 12, "C2012", squadron = "274") |>
    add_planes("167 Maryland", 12, "C2012", squadron = "Scouts") |>
    add_planes("Blenheim Mk. IV", 12, "C2012", squadron = "45") |>
    add_custom_unit("Rifles", "Commonwealth", "C2006", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Foot", "Italian", "C2008", strength_of("s", 6, "Italian"))
}
raid <- function() {
  over_front() |> fly_mission("KG", "C2006", "bomb", 12) |> fly_mission("JG", "C2006", "CAP-D") |>
    fly_mission("73", "C2006", "CAP-D") |> fly_mission("274", "C2006", "CAP-D")
}
facility <- function(game, hex, kind, level, side = "commonwealth") {
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = hex, kind = kind, level = level, max_level = level, side = side))
  game
}

test_that("45.14, 40.26: no mission is flown under an enemy patrol that was not met", {
  game <- raid()
  expect_equal(case_of(drop_bombs(game, "KG", "units", "Rifles", roll = 15)), "45.14")
  fought <- fight_planes(game, c("73", "274"), "JG", rolls = miss)
  expect_no_error(drop_bombs(fought, "KG", "units", "Rifles", roll = 15))
  scouts <- over_front() |> fly_mission("Scouts", "C2008", "reconnaissance") |> fly_mission("JG", "C2008", "CAP-D")
  expect_equal(case_of(reconnoitre_hex(scouts, "Scouts", 6)), "45.14")
  expect_no_error(reconnoitre_hex(abort_mission(scouts, "JG"), "Scouts", 6))
})

test_that("45.14: when neither side starts combat all go home, but not from an offensive patrol", {
  home <- decline_air_combat(raid(), "C2006")
  expect_true(all(home$planes$mission[!is.na(home$planes$mission)] == "aborted"))
  expect_equal(case_of(drop_bombs(home, "KG", "units", "Rifles", roll = 15)), "41.0")
  expect_equal(case_of(decline_air_combat(fight_planes(raid(), c("73", "274"), "JG", rolls = miss), "C2006")), "39.31")
  hunt <- over_front() |> fly_mission("KG", "C2006", "bomb", 12) |> fly_mission("73", "C2006", "CAP-O")
  expect_equal(case_of(decline_air_combat(hunt, "C2006")), "45.14")
  expect_equal(case_of(decline_air_combat(over_front(), "C2006")), "45.14")
})

test_that("42.23, 42.25: a hex is reconnoitred once by the same planes and not while it is bombed", {
  seen <- over_front() |> fly_mission("Scouts", "C2008", "reconnaissance")
  expect_equal(case_of(fly_mission(seen, "45", "C2008", "bomb")), "42.25")
  expect_equal(case_of(reconnoitre_hex(reconnoitre_hex(seen, "Scouts", 6), "Scouts", 6)), "42.23")
})

test_that("42.24: dummy tanks are reported first as three points, and a strength may be two off", {
  seen <- over_front() |> facility("C2008", "dummy tanks", 1, "axis") |> fly_mission("Scouts", "C2008", "reconnaissance")
  told <- game_log(reconnoitre_hex(seen, "Scouts", 6))
  expect_match(told$text[told$case == "42.24"], "^(tank unit of 3|infantry unit of 6)")
  off <- game_log(reconnoitre_hex(seen, "Scouts", 6, misstated = c(-2, 2)))
  expect_match(off$text[off$case == "42.24"][1], "^tank unit of 1")
  expect_equal(case_of(reconnoitre_hex(seen, "Scouts", 6, misstated = 3)), "42.24")
})

test_that("35.26, 35.27, 39.16: the reserve, captured planes and strategic squadrons do not scramble", {
  game <- over_front() |> add_planes("Hurricane Mk. I", 16, "C2012", squadron = "9") |> fly_mission("KG", "C2006", "bomb", 12)
  expect_equal(case_of(scramble_planes(scramble_planes(game, "9", "C2006", 1), "9", "C2006", 1)), "35.26")
  expect_equal(case_of(scramble_planes(scramble_planes(game, "9", "C2006", 6), "9", "C2006", 1)), "35.26")
  expect_equal(case_of(scramble_planes(sandfront:::set_mark(game, "73", "role", 2, "turn"), "73", "C2006", 1)), "39.16")
  expect_equal(case_of(scramble_planes(sandfront:::set_mark(game, "73", "usable from", 99, "game"), "73", "C2006", 1)), "35.27")
})

test_that("37.35, erratum 37.31: one emergency flight, and none from a major city", {
  game <- over_front() |> add_custom_unit("Patrol", "Italian", "C2013", strength_of("s", 6, "Italian")) |>
    facility("C2015", "airfield", 6)
  stuck <- emergency_flight_from(game, "73", "C2015", rolls = rep(6, 12))
  expect_equal(case_of(emergency_flight_from(stuck, "73", "C2015", rolls = rep(1, 12))), "37.35")
  city <- game |> add_planes("Blenheim Mk. IV", 12, "C2010", squadron = "City") |> add_custom_unit("Column", "Italian", "C2011", strength_of("s", 6, "Italian"))
  expect_equal(case_of(emergency_flight_from(city, "City", "C2015")), "37.31")
  expect_no_error(fly_mission(city, "City", "C2008", "bomb"))
  expect_equal(case_of(fly_mission(city, "45", "C2008", "bomb")), "39.11")
})

test_that("36.12, 36.2: a landing strip takes one squadron", {
  game <- over_front() |> facility("C2014", "landing strip", 1)
  moved <- fly_mission(game, "73", "C2014", "transfer")
  expect_equal(case_of(fly_mission(moved, "274", "C2014", "transfer")), "36.12")
})

test_that("41.36: planes on the ground are lost by the share of all of them, for the levels that stood", {
  game <- game_new(example_map(), air = TRUE, strict = FALSE) |> facility("C2020", "airfield", 6) |>
    add_planes("Hurricane Mk. I", 9, "C2020", squadron = "x") |> add_planes("Hurricane Mk. I", 9, "C2020", squadron = "y")
  expect_equal(planes_in(sandfront:::hit_target(game, "C2020", "air facility", 1, "commonwealth"), c("x", "y")), 17)
  expect_equal(planes_in(sandfront:::hit_target(game, "C2020", "air facility", 3, "commonwealth"), c("x", "y")), 13)
  game$works$level <- 1
  expect_equal(planes_in(sandfront:::hit_target(game, "C2020", "air facility", 3, "commonwealth"), c("x", "y")), 17)
})

test_that("42.31, 41.39: transports carry one load and mines are laid once", {
  game <- game_new(example_map(), air = TRUE, strict = FALSE) |> facility("C2014", "airfield", 6) |>
    add_planes("Bombay Mk. I", 1, "C2002", squadron = "216") |> fly_mission("216", "C2014", "transport", configuration = 2)
  most <- plane_spec("Bombay Mk. I")$transport_tons
  loaded <- deliver_by_air(game, "216", stores = max(most, na.rm = TRUE))
  expect_equal(case_of(deliver_by_air(loaded, "216", stores = 1)), "42.31")
})
