air_game <- function(...) game_new(example_map(), air = TRUE, strict = FALSE, ...)

last_case <- function(game) tail(game_log(game)$case, 1)

test_that("44.23 to 44.25: a raid on Malta commits a level once a game-turn", {
  based <- c("S.M. 79 Sparviero" = 12, "B.R. 20 Cicogna" = 6)
  game <- air_game() |> malta_raid(3, based, roll = 6)
  expect_equal(last_case(game), "44.25")
  expect_equal(sandfront:::get_mark(game, "Malta", "raid S.M. 79 Sparviero"), 18)
  expect_equal(sandfront:::get_mark(game, "Malta", "level 3 used"), 1)
  expect_error(malta_raid(game, 2, based, roll = 6), class = "rule_violation")
})

test_that("44.23: a level is used no more often than chart 44.41 allows", {
  game <- air_game()
  limit <- malta_commitment("Campaign Game (64.0, either)", 4)
  expect_equal(malta_commitment("Campaign Game (64.0, either)", 1), Inf)
  skip_if(!is.finite(limit), "level 4 is unlimited in this scenario")
  game <- sandfront:::set_mark(game, "Malta", "level 4 used", limit, "game")
  expect_error(malta_raid(game, 4, c("Ju. 88D" = 12), roll = 7), class = "rule_violation")
})

test_that("44.29: a raid called off still uses the level", {
  game <- air_game() |> malta_raid(3, c("S.M. 79 Sparviero" = 12), roll = 6) |> cancel_malta_raid()
  expect_equal(last_case(game), "44.29")
  expect_equal(sandfront:::get_mark(game, "Malta", "raid S.M. 79 Sparviero"), 0)
  expect_equal(sandfront:::get_mark(game, "Malta", "level 3 used"), 1)
  expect_error(cancel_malta_raid(air_game()), class = "rule_violation")
})

test_that("44.13: a field on Malta is rebuilt once a game-turn up to its standard", {
  game <- air_game()
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "Luqa", kind = "airfield", level = 3, max_level = 6, side = "commonwealth"))
  built <- charts[["44.5"]]$levels_built_or_repaired[[6]]
  game <- rebuild_air_facility(game, "Luqa", roll = 6)
  expect_equal(game$works$level, min(6, 3 + built))
  expect_equal(last_case(game), "44.13")
  expect_error(rebuild_air_facility(game, "Luqa", roll = 6), class = "rule_violation")
  expect_error(rebuild_air_facility(air_game(), "Gozo", roll = 6), class = "rule_violation")
  offmap <- rebuild_air_facility(air_game(), "off-map", roll = 6)
  expect_equal(last_case(offmap), "36.5")
  expect_equal(rebuild_malta(3, standard = 6, roll = 6), min(6, 3 + built))
})

test_that("44.14 and 44.15: planes change fields on Malta without a flight", {
  game <- air_game() |> add_planes("Hurricane Mk. I", 12, "Luqa", squadron = "261 Sqn")
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "Hal Far", kind = "airfield", level = 1, max_level = 6, side = "commonwealth"))
  moved <- move_on_malta(game, "261 Sqn", "Hal Far")
  expect_equal(moved$planes$base, "Hal Far")
  expect_equal(last_case(moved), "44.15")
  expect_error(move_on_malta(game, "261 Sqn", "C2002"), class = "rule_violation")
  full <- add_planes(game, "Hurricane Mk. I", 12, "Hal Far", squadron = "185 Sqn")
  expect_error(move_on_malta(full, "261 Sqn", "Hal Far"), class = "rule_violation")
})

test_that("44.16: planes on Malta are readied without ground units or supplies", {
  game <- game_new(example_map(), air = TRUE, logistics = TRUE, strict = FALSE) |>
    add_planes("Hurricane Mk. I", 12, "Luqa", squadron = "261 Sqn", refitted = 0, fuelled = 0) |>
    ready_planes("261 Sqn", roll = 1)
  expect_equal(game$planes$fuelled, 12)
  expect_equal(game$planes$refitted, 12)
})

test_that("44.18: one flak replacement point a month, a heavy one counts four", {
  game <- air_game() |> send_malta_flak("Luqa", heavy = 1)
  expect_equal(sandfront:::get_mark(game, "Malta", "flak points"), 4)
  expect_equal(sandfront:::get_mark(game, "Luqa", "flak points"), 4)
  expect_equal(last_case(game), "44.18")
  expect_error(send_malta_flak(game, "Luqa", light = 1), class = "rule_violation")
})

test_that("42.53 and 41.64: a convoy is bombed only after it is found", {
  game <- air_game(turn = 20) |>
    add_planes("167 Maryland", 4, "Luqa", squadron = "69 Sqn") |>
    add_planes("Wellington Mk. I", 12, "Luqa", squadron = "37 Sqn")
  game$convoys <- dplyr::bind_rows(game$convoys, tibble::tibble(turn = 20, lane = 2, tons = 4000, ammunition = 100, fuel = 100, stores = 100,
                                                               spotted = FALSE, lost_percent = 0, arrived = FALSE))
  game <- fly_mission(game, "69 Sqn", "lane 2", "convoy reconnaissance", distance = 50)
  expect_error(fly_mission(game, "37 Sqn", "lane 2", "bomb", configuration = 2, distance = 50), "41.65", fixed = TRUE, class = "rule_violation")
  missed <- reconnoitre_lane(game, "69 Sqn", 2, roll = 66)
  expect_false(missed$convoys$spotted)
  needed <- charts[["42.53"]]$success[[4]]
  game <- reconnoitre_lane(game, "69 Sqn", 2, roll = needed)
  expect_true(game$convoys$spotted)
  expect_true("42.53" %in% game$log$case)
  expect_equal(convoy_size_answers(4000), c("small", "medium"))
  expect_error(fly_mission(missed, "37 Sqn", "lane 2", "bomb", configuration = 2, distance = 50), "41.65", fixed = TRUE, class = "rule_violation")
  game <- fly_mission(game, "37 Sqn", "lane 2", "bomb", configuration = 2, distance = 50)
  game <- bomb_convoy(game, "37 Sqn", 2, roll = 66)
  expect_equal(last_case(game), "41.66")
  expect_equal(game$convoys$lost_percent, bombard("axis convoy", 12 * 23, roll = 66))
  expect_error(bomb_convoy(game, "37 Sqn", 2, roll = 66), "41.66", fixed = TRUE, class = "rule_violation")
})

test_that("42.54: planes that search for convoys are no target of flak", {
  expect_true(is.na(flak_group("convoy reconnaissance", "167 Maryland")))
})

test_that("40.24: Axis fighters in Africa fly no patrol over convoys", {
  game <- air_game() |> add_planes("Bf. 109E", 6, "C2009", "German", "JG 27") |> add_planes("G. 50 Freccia", 6, "Sicily", "Italian", "150a") |> located(2)
  expect_error(fly_mission(game, "JG 27", "lane 2", "CAP-D", distance = 30), class = "rule_violation")
  expect_no_error(fly_mission(game, "150a", "lane 2", "CAP-D", distance = 30))
})

test_that("44.11 and 44.12: Malta starts with the six facilities printed on sheet A", {
  game <- scenario_game("The Last Chance", air = TRUE, strict = FALSE)
  malta <- game$works[game$works$hex %in% c("Takali", "Luqa", "Safi", "Hal Far", "Kalafrana", "Valetta"), ]
  expect_setequal(malta$hex, c("Takali", "Luqa", "Safi", "Hal Far", "Kalafrana", "Valetta"))
  expect_equal(malta$max_level[match(c("Takali", "Luqa", "Safi", "Hal Far", "Kalafrana", "Valetta"), malta$hex)], c(6, 6, 6, 6, 3, 1))
  expect_equal(malta$level, malta$max_level)
  early <- scenario_game("Graziani's Offensive", air = TRUE, strict = FALSE)
  expect_equal(sum(early$works$level[early$works$hex %in% malta$hex]), 5)
  expect_equal(sandfront:::base_region("Safi"), "Malta")
})

test_that("8.87 and 46.21: the flak printed in the four off-map boxes fires at planes over them", {
  game <- scenario_game("Graziani's Offensive", air = TRUE, strict = FALSE)
  expect_equal(unname(vapply(c("Tunis", "Gabes", "Tripoli", "Tripolitania"), \(box) sandfront:::get_mark(game, box, "flak points"), 0)), c(15, 10, 26, 10))
  bare <- sandfront:::set_mark(game, "Gabes", "flak points", 0, "game")
  raid <- function(game) {
    game |>
      add_planes("Wellington Mk. I", 12, "Luqa", squadron = "37 Sqn") |>
      fly_mission("37 Sqn", "Gabes", "bomb") |>
      fire_flak("Gabes", "axis", rolls = c(66, 66))
  }
  shots <- function(game) game_log(game)$text[game_log(game)$case == "46.3"]
  expect_match(shots(raid(game)), "^10 flak points over Gabes")
  expect_match(shots(raid(bare)), "^0 flak points over Gabes")
})

test_that("54.12: each of the four boxes from Tripoli to Tunis is a dump without limit", {
  game <- air_game()
  expect_true(all(vapply(c("Tunis", "Gabes", "Tripoli", "Tripolitania"), \(box) all(is.infinite(unlist(dump_capacity(sandfront:::dump_place(game, box, "axis"))))), TRUE)))
})
