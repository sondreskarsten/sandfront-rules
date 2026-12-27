# Round 3 fixes of the air and sequence lane, each driven through advance().

quiet_to <- function(game, key, side = NULL, turn = NULL) {
  steps <- sequence_of_play(game$options$logistics, game$options$air)
  repeat {
    coming <- steps$key[game$clock$step %% nrow(steps) + 1]
    game <- advance(game, rolls = if (coming == "weather") c(33, 1))
    now <- current_step(game)
    if (now$key == key && (is.null(side) || now$side %in% side) && (is.null(turn) || game$clock$turn == turn)) return(game)
  }
}

test_that("35.14 (R2-L-34, F162): a ground support unit spends one stores point in a whole game-turn", {
  game <- game_new(example_map(), turn = 50, logistics = TRUE, air = TRUE, strict = FALSE) |>
    add_planes("Hurricane Mk. I", 6, "C2002", squadron = "33 Sqn") |>
    add_sgsu("33 Sqn", "C2002") |>
    add_dump("C2002", "commonwealth", fuel = 100, stores = 10, water = 10)
  after_stores <- quiet_to(game, "stores")
  expect_equal(stock(after_stores, "C2002", "commonwealth")$stores, 10)
  first <- quiet_to(after_stores, "air maintenance")
  expect_equal(stock(first, "C2002", "commonwealth")$stores, 9)
  done <- quiet_to(first, "turn end")
  expect_equal(stock(done, "C2002", "commonwealth")[c("stores", "water")], tibble::tibble(stores = 9, water = 7))
  expect_equal(sum(done$log$case == "35.14" & stringr::str_detect(done$log$text, "lacks")), 0)
})

test_that("35.14: without the air game the stores point is still taken in the stores step, once", {
  game <- game_new(example_map(), turn = 50, logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Ground crew", "Commonwealth", "C2002", category = "sgsu") |>
    add_dump("C2002", "commonwealth", stores = 10)
  expect_equal(stock(quiet_to(game, "turn end"), "C2002", "commonwealth")$stores, 9)
})

test_that("49.3 (F133): by default only fuel on the map evaporates; reading A takes it in the boxes too", {
  game <- game_new(example_map(), turn = 50, logistics = TRUE) |>
    add_dump("C2002", "commonwealth", fuel = 1000, water = 1000) |>
    add_dump("Tripoli", "axis", fuel = 1000, water = 1000) |>
    add_dump("Alexandria", "commonwealth", fuel = 1000, water = 1000)
  fuel <- function(g) g$supplies$fuel[match(c("C2002", "Tripoli", "Alexandria"), g$supplies$hex)]
  expect_equal(ruling("F133"), "B")
  expect_equal(fuel(quiet_to(game, "stores")), c(940, 1000, 1000))
  expect_equal(fuel(quiet_to(set_rulings(game, F133 = "A"), "stores")), c(940, 940, 940))
  hot <- function(g) {
    g$clock$turn <- 40
    advance(quiet_to(g, "declaration"), rolls = c(55, 1))
  }
  expect_equal(hot(game)$weather$kind, "hot")
  expect_equal(fuel(hot(game)), c(evaporate(evaporate(1000, "Commonwealth", 40), hot = TRUE), 1000, 1000))
  expect_equal(fuel(hot(set_rulings(game, F133 = "A")))[2], evaporate(940, hot = TRUE))
})

test_that("45.32, 45.25 (R2-A-05): the fighters in excess attack the screened planes once in the round", {
  fly_to <- function(game, key) {
    game <- quiet_to(game, key)
    game$weather <- list(kind = "normal", sections = LETTERS[1:5])
    game
  }
  left <- function(game, squadron) sum(game$planes$count[game$planes$squadron %in% squadron])
  game <- game_new(example_map(), air = TRUE, strict = TRUE) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "Hurri A") |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "Hurri B") |>
    add_planes("Bf. 109E", 12, "C2009", "German", "JG 27") |>
    add_planes("C.R. 42 Falco", 9, "C2009", "Italian", "150a") |>
    add_planes("Ju. 88D", 12, "C2009", "German", "KG 30") |>
    fly_to("air assignment") |>
    fly_mission("Hurri A", "C2005", "CAP-O") |>
    fly_mission("Hurri B", "C2005", "CAP-O") |>
    fly_mission("JG 27", "C2005", "CAP-D") |>
    fly_mission("150a", "C2005", "CAP-D") |>
    fly_mission("KG 30", "C2005", "bomb", aim = "units") |>
    fly_to("air combat")
  dice <- rep(c(66, 11), 30)
  game <- fight_planes(game, c("Hurri A", "Hurri B"), c("JG 27", "150a"), rolls = rep(66, 100))
  two <- fight_planes(game, "Hurri B", "KG 30", rolls = dice, count = 2)
  three <- fight_planes(two, "Hurri A", "KG 30", rolls = dice, count = 1)
  expect_lt(left(three, "KG 30"), 12)
  expect_error(fight_planes(three, "Hurri B", "KG 30", rolls = dice, count = 3), class = "rule_violation", regexp = "45.32")
  expect_error(fight_planes(three, "Hurri A", "KG 30", rolls = dice, count = 1), class = "rule_violation", regexp = "45.32")
  # the round ends with the step: the next stage has its own
  later <- three |> advance() |> advance()
  expect_equal(sandfront:::get_mark(later, "C2005 commonwealth", "attacked screened planes"), 0)
})

duty_game <- function(...) {
  rifles <- strength_of("Matilda Mk.II", 6)
  rifles[1, 4:17] <- NA
  rifles$model <- "infantry"
  rifles$class <- "infantry"
  rifles$close_assault_attack <- 2
  rifles$close_assault_defense <- 2
  # C1905 is the salt marsh of the example map; its zone of control reaches C1906 and C1904
  marsh <- "C1905"
  beside <- c("C1906", "C1904")
  game <- game_new(example_map(), turn = 50) |>
    add_custom_unit("Fanti", "Italian", marsh, rifles, stacking = 3) |>
    add_custom_unit("Riflemen", "Commonwealth", beside[1], rifles, stacking = 3) |>
    set_rulings(...)
  game$clock$player_a <- "commonwealth"
  game$clock$initiative <- "commonwealth"
  game$clock$step <- which(sequence_of_play(FALSE, FALSE)$key == "assault")[1]
  game$clock$stage <- 1
  list(game = game, marsh = marsh, beside = beside)
}

test_that("10.31 (F144): without a ruling a unit that could have attacked and did not is logged and stays", {
  set <- duty_game()
  expect_equal(current_step(set$game)$side, "commonwealth")
  expect_equal(unmet_duty(set$game), set$marsh)
  after <- advance(set$game)
  expect_equal(current_step(after)$key, "release")
  me <- after$units[after$units$name == "Riflemen", ]
  expect_equal(c(me$hex, me$cohesion, me$pinned), c(set$beside[1], 0, FALSE))
  said <- game_log(after, 50)
  expect_equal(sum(said$case == "10.31" & stringr::str_detect(said$text, "F144")), 1)
  expect_false("10.36" %in% said$case)
  expect_equal(after$done, character())
})

test_that("10.31, 10.36 (F144): reading A sends the unit back, reading B does not let the segment end", {
  a <- duty_game(F144 = "A")
  back <- advance(a$game)
  expect_equal(hex_distance(a$beside[1], back$units$hex[back$units$name == "Riflemen"]), 3)
  expect_true("10.36" %in% game_log(back, 50)$case)
  b <- duty_game(F144 = "B")
  err <- tryCatch(advance(b$game), rule_violation = function(e) e)
  expect_s3_class(err, "rule_violation")
  expect_equal(err$case, "10.31")
})

test_that("10.36, 15.34 (F144, F13): a unit the terrain barred from the assault still falls back without a ruling", {
  set <- duty_game()
  game <- add_custom_unit(set$game, "Tanks", "Commonwealth", set$beside[2], strength_of("Matilda Mk.II", 4))
  after <- advance(game)
  tanks <- after$units[after$units$name == "Tanks", ]
  foot <- after$units[after$units$name == "Riflemen", ]
  expect_equal(hex_distance(set$beside[2], tanks$hex), 1)
  expect_equal(c(foot$hex, foot$pinned), c(set$beside[1], FALSE))
  said <- game_log(after, 50)
  expect_true(any(said$case == "10.31" & stringr::str_detect(said$text, "Riflemen") & stringr::str_detect(said$text, "F144")))
  expect_false(any(stringr::str_detect(said$text, "Tanks, which could")))
})

test_that("20.12 (sequence): advance() names what is due in the arrival phase and lands nothing; a quiet turn advances", {
  dates <- arrival_dates()
  due <- sum(dates$arrives_turn == 28 & dates$arrives_stage == 2)
  expect_gt(due, 0)
  game <- game_new(example_map(), turn = 28, stage = 2)
  game$clock$player_a <- "commonwealth"
  game$clock$initiative <- "commonwealth"
  at <- quiet_to(game, "arrival")
  expect_equal(c(at$clock$turn, at$clock$stage), c(28, 2))
  said <- game_log(at, 20)
  expect_equal(sum(said$case == "20.12" & stringr::str_detect(said$text, "arrive\\(\\)")), 1)
  expect_match(said$text[said$case == "20.12"], paste0("^", due, " units"))
  expect_equal(nrow(at$units), 0)
  landed <- arrive(at)
  expect_equal(sum(landed$units$category != "truck"), due)
  # nothing is due: no line, and the game-turn runs to its end untouched
  free <- setdiff(40:99, dates$arrives_turn)[1]
  done <- quiet_to(game_new(example_map(), turn = free), "turn end")
  expect_false("20.12" %in% done$log$case)
  expect_equal(c(done$clock$turn, nrow(done$units)), c(free, 0))
})
