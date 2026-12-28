v1_step <- function(state, key, stage = NULL, strict = FALSE) {
  steps <- sequence_of_play(state$options$logistics, state$options$air)
  found <- which(steps$key == key & (is.null(stage) | steps$stage %in% stage))[1]
  state$clock$step <- found
  state$clock$stage <- steps$stage[found]
  state$options$strict <- strict
  state
}

v1_case <- function(code) {
  tryCatch({
    code
    NA_character_
  }, rule_violation = function(condition) condition$case)
}

# V459, V579 --------------------------------------------------------------

test_that("3.34: a headquarters that loses its last gun point stays as a non-combat headquarters", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Regt HQ", "Italian", "C2002", strength_of("65/17 Gun", 2), category = "headquarters") |>
    add_custom_unit("Gun Bn", "Italian", "C2002", strength_of("65/17 Gun", 2), category = "artillery")
  after <- sandfront:::lose_points(game, 10001, 2)
  expect_true(after$units$active[1])
  expect_equal(sum(after$strength$toe[after$strength$unit_id == 10001]), 0)
  expect_equal(tail(after$log$case, 1), "3.34")
  expect_false("19.62" %in% after$log$case)
  expect_equal(nrow(sandfront:::lose_points(after, 10001, 1)$log), nrow(after$log))
  expect_equal(unit_cpa(after, "Regt HQ"), 30)
  battalion <- sandfront:::lose_points(game, 10002, 2)
  expect_false(battalion$units$active[2])
  expect_equal(tail(battalion$log$case, 1), "19.62")
})

test_that("3.34, 19.62: a headquarters with a point of its own that loses everything is eliminated", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Bde HQ", "Commonwealth", "C2002", dplyr::bind_rows(strength_of("m", 1, "Commonwealth"), strength_of("25-pounder Gun", 2)),
                    category = "headquarters")
  after <- sandfront:::lose_points(game, 10001, 3)
  expect_false(after$units$active)
  expect_equal(tail(after$log$case, 1), "19.62")
})

test_that("3.34, F121: under reading B a headquarters survives the loss of any points of its own", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Bde HQ", "Commonwealth", "C2002", dplyr::bind_rows(strength_of("m", 1, "Commonwealth"), strength_of("25-pounder Gun", 2)),
                    category = "headquarters") |>
    add_custom_unit("Rifles", "Commonwealth", "C2002", strength_of("m", 3, "Commonwealth")) |>
    set_rulings(F121 = "B")
  local_rulings(game)
  after <- sandfront:::lose_points(game, 10001, 3)
  expect_true(after$units$active[1])
  expect_equal(tail(after$log$case, 1), "3.34")
  expect_false(sandfront:::lose_points(game, 10002, 3)$units$active[2])
})

# X01 ---------------------------------------------------------------------

test_that("11.13, weapons footnote: the 75/27 gets its anti-armor rating when game-turn 63 begins", {
  game <- game_new(example_map(), turn = 62, strict = FALSE) |>
    add_custom_unit("Guns", "Italian", "C2002", strength_of("75/27 Gun", 4, turn = 62)) |>
    add_custom_unit("Tanks", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 4))
  expect_equal(game$strength$anti_armor[1], 0)
  expect_equal(v1_case(fire_anti_armor(game, "Guns", "C2003", roll = 33)), "14.11")
  later <- advance(v1_step(game, "turn end"))
  expect_equal(later$clock$turn, 63)
  expect_equal(later$strength$anti_armor[1], 2)
  expect_equal(later$strength$toe, game$strength$toe)
  expect_equal(later$strength$anti_armor[2], game$strength$anti_armor[2])
  expect_true(is.na(v1_case(fire_anti_armor(later, "Guns", "C2003", roll = 33))))
})

test_that("21.12: German tanks get their later breakdown rating when game-turn 31 begins, and a rating set by hand stays", {
  game <- game_new(example_map(), turn = 30, strict = FALSE) |>
    add_custom_unit("Pz", "German", "C2002", strength_of("Pz III H", 5, turn = 30)) |>
    add_custom_unit("Odd", "German", "C2002", strength_of("Pz III H", 5, turn = 30))
  game$strength$bar[2] <- 7
  later <- advance(v1_step(game, "turn end"))
  expect_equal(later$strength$bar, c(strength_of("Pz III H", turn = 31)$bar, 7))
  expect_lt(later$strength$bar[1], game$strength$bar[1])
  expect_equal(refresh_ratings(later, 30)$strength$bar[1], game$strength$bar[1])
})

# V594 --------------------------------------------------------------------

test_that("31.0: a unit that Rommel begins the stage with and is still with has 5 more capability points", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Pz", "German", "C2002", strength_of("Pz III H", 5)) |>
    add_custom_unit("Rommel", "German", "C2002", category = "headquarters", stacking = 0) |>
    add_custom_unit("Far", "German", "C2004", strength_of("Pz III H", 5))
  plain <- unit_cpa(game, "Pz")
  begun <- advance(v1_step(game, "stage end"))
  expect_equal(unit_cpa(begun, "Pz"), plain + 5)
  expect_equal(unit_cpa(begun, "Far"), plain)
  expect_equal(unit_cpa(begun, "Rommel"), unit_cpa(game, "Rommel"))
  parted <- edit_unit(begun, "Rommel", hex = "C2004")
  expect_equal(unit_cpa(parted, "Pz"), plain)
  expect_equal(unit_cpa(parted, "Far"), plain)
  expect_equal(unit_cpa(advance(v1_step(begun, "stage end") |> edit_unit("Rommel", active = FALSE)), "Pz"), plain)
})

# V395, V490 --------------------------------------------------------------

load_game <- function() {
  game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Guns", "Commonwealth", "C2002", strength_of("25-pounder Gun", 6)) |>
    add_custom_unit("More guns", "Commonwealth", "C2003", strength_of("25-pounder Gun", 6)) |>
    add_custom_unit("Foe", "German", "C2004", strength_of("m", 6, "German")) |>
    add_dump("C2002", "commonwealth", ammunition = 40, fuel = 100, water = 100)
}

test_that("50.0, 50.17: a unit takes enough ammunition to fire once when supply distribution is over", {
  game <- load_game()
  expect_equal(ammunition_load(game, "Guns"), ammunition_use(6, "barrage"))
  expect_equal(ammunition_load(add_custom_unit(game, "Foot", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth")), "Foot"),
               ammunition_use(6, "assault"))
  issued <- advance(v1_step(game, "tactical shipping"))
  expect_equal(current_step(issued)$key, "arrival")
  load <- issued$supplies[issued$supplies$kind == "load", ]
  expect_equal(load$holder, "10001")
  expect_equal(load$ammunition, 24)
  expect_equal(issued$supplies$ammunition[issued$supplies$kind == "dump"], 16)
  expect_equal(stock(issued, "C2002", "commonwealth")$ammunition, 40)
  expect_true("50.17" %in% issued$log$case)
  expect_equal(advance(v1_step(issued, "tactical shipping"))$supplies$ammunition, issued$supplies$ammunition)
})

test_that("50.0, 50.15: a unit away from every dump fires once from its own load and not a second time", {
  issued <- advance(v1_step(load_game(), "tactical shipping"))
  issued$options$strict <- FALSE
  moved <- move_unit(issued, "Guns", "C2003")
  expect_equal(moved$supplies$hex[moved$supplies$kind == "load"], "C2003")
  expect_equal(stock(moved, "C2003", "commonwealth")$ammunition, 24)
  fired <- fire_barrage(moved, "Guns", "Foe", roll = 33)
  expect_equal(fired$supplies$ammunition[fired$supplies$kind == "load"], 0)
  expect_equal(fired$supplies$ammunition[fired$supplies$kind == "dump"], 16)
  expect_equal(v1_case(sandfront:::spend_ammunition(fired, sandfront:::unit_of(fired, "Guns"), 24, "barrage")), "50.15")
})

test_that("50.17: the load of a unit is its own, no other unit in the hex fires with it", {
  issued <- advance(v1_step(load_game(), "tactical shipping"))
  issued$options$strict <- FALSE
  moved <- move_unit(issued, "Guns", "C2003")
  expect_equal(v1_case(fire_barrage(moved, "More guns", "Foe", roll = 33)), "50.15")
  expect_true(is.na(v1_case(fire_barrage(moved, "Guns", "Foe", roll = 33))))
})

test_that("50.17: issue_ammunition() fills a named unit in the supply distribution segment only, up to what the hex holds", {
  game <- load_game() |> add_dump("C2003", "commonwealth", ammunition = 10)
  at <- v1_step(game, "supply distribution", strict = TRUE)
  filled <- issue_ammunition(at, "More guns")
  expect_equal(filled$supplies$ammunition[filled$supplies$kind == "load"], 10)
  expect_equal(stock(filled, "C2003", "commonwealth")$ammunition, 10)
  expect_equal(v1_case(issue_ammunition(v1_step(game, "movement", strict = TRUE), "More guns")), "5.2")
  plain <- game
  plain$options$logistics <- FALSE
  expect_equal(nrow(issue_ammunition(plain)$supplies), nrow(plain$supplies))
})

# V153 --------------------------------------------------------------------

pasta_game <- function() {
  game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Div HQ", "Italian", "C1903", strength_of("b", 1, "Italian"), category = "headquarters", stacking = 5) |>
    add_custom_unit("I Bn", "Italian", "C1903", strength_of("m", 6, "Italian"), stacking = 1) |>
    add_custom_unit("II Bn", "Italian", "C1903", strength_of("m", 6, "Italian"), stacking = 1) |>
    add_dump("C1903", "axis", stores = 100)
}

test_that("52.6: the pasta point is for battalions, one each, and not for a headquarters counter", {
  game <- pasta_game() |> edit_unit("I Bn", attached_to = 10001L)
  hungry <- sandfront:::spend_stores(game)
  expect_equal(sandfront:::get_mark(hungry, 10001:10003, "no pasta"), c(0, 1, 1))
  expect_false(any(grepl("Div HQ", hungry$log$text[hungry$log$case == "52.6"])))
  fed <- sandfront:::spend_stores(add_dump(game, "C1903", "axis", water = 100))
  expect_equal(stock(fed, "C1903", "axis")$water, evaporate(100 - 2, "German", 1))
  expect_equal(sandfront:::get_mark(fed, 10001:10003, "no pasta"), c(0, 0, 0))
})

test_that("52.6: a battalion without its pasta point may not choose to pass its allowance", {
  hungry <- sandfront:::spend_stores(pasta_game() |> add_dump("C1903", "axis", fuel = 100)) |> edit_unit("II Bn", cp_spent = 9)
  expect_false(supply_limits(hungry, "II Bn")$may_exceed_cpa)
  expect_equal(supply_limits(hungry, "II Bn")$case, "52.6")
  expect_equal(v1_case(move_unit(hungry, "II Bn", c("C1904", "C1905"))), "52.6")
  expect_equal(move_unit(edit_unit(hungry, "II Bn", cp_spent = 0), "II Bn", "C1904")$units$hex[3], "C1904")
  expect_true(supply_limits(hungry, "Div HQ")$may_exceed_cpa)
})

test_that("52.6: a battalion without pasta that falls to cohesion -10 later in the game-turn acts as at -26", {
  hungry <- sandfront:::spend_stores(pasta_game())
  expect_equal(hungry$units$cohesion[3], 0)
  worn <- sandfront:::check_pasta(edit_unit(hungry, "II Bn", cohesion = -11), 10001:10003)
  expect_equal(worn$units$cohesion[2:3], c(0, -26))
  fed <- sandfront:::spend_stores(add_dump(worn, "C1903", "axis", water = 100))
  expect_equal(fed$units$cohesion[3], -11)
})

# V164 --------------------------------------------------------------------

test_that("52.42: vehicles take their water in a stage where they use capability points, not before", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Tanks", "Commonwealth", "C1903", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Idle", "Commonwealth", "C1903", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Foot", "Commonwealth", "C1903", strength_of("m", 6, "Commonwealth")) |>
    add_dump("C1903", "commonwealth", water = 10, fuel = 100)
  stage <- sandfront:::spend_water(game)
  expect_equal(stage$units$no_water, c(0, 0, 0))
  expect_equal(stock(stage, "C1903", "commonwealth")$water, 9)
  moved <- move_unit(stage, "Tanks", "C1904")
  expect_equal(stock(moved, "C1903", "commonwealth")$water, 5)
  expect_true("52.42" %in% moved$log$case)
  again <- move_unit(moved, "Tanks", "C1905")
  expect_equal(stock(again, "C1903", "commonwealth")$water, 5)
  expect_equal(stock(again, "C1904", "commonwealth")$water, 0)
})

test_that("52.42, 52.51: water promised to one vehicle unit is not counted for the next", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("First", "Commonwealth", "C1903", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Second", "Commonwealth", "C1903", strength_of("Matilda Mk.II", 4)) |>
    add_dump("C1903", "commonwealth", water = 6, fuel = 100)
  stage <- sandfront:::spend_water(game)
  expect_equal(stage$units$no_water, c(0, 1))
  expect_equal(stock(stage, "C1903", "commonwealth")$water, 6)
  expect_equal(v1_case(move_unit(stage, "Second", "C1904")), "52.51")
})

# V165 --------------------------------------------------------------------

test_that("52.51, 52.52: what a unit without water may not do is read from the game", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Pz", "German", "C1903", strength_of("Pz III H", 5)) |>
    add_custom_unit("Foot", "German", "C1903", strength_of("m", 6, "German")) |>
    add_custom_unit("Wet", "German", "C2001", strength_of("m", 6, "German")) |>
    add_dump("C1903", "axis", fuel = 100)
  dry <- sandfront:::spend_water(game)
  tank <- supply_limits(dry, "Pz")
  expect_equal(c(tank$may_move, tank$may_assault, tank$defence_multiplier), c(0, 0, 0.5))
  expect_equal(tank$case, "52.51")
  foot <- supply_limits(dry, "Foot")
  expect_equal(c(foot$may_move, foot$may_assault, foot$may_exceed_cpa, foot$defence_multiplier), c(1, 0, 0, 0.5))
  expect_equal(foot$case, "52.52")
  wet <- supply_limits(dry, "Wet")
  expect_true(is.na(wet$lacks))
  expect_equal(c(wet$may_move, wet$may_assault, wet$may_exceed_cpa, wet$defence_multiplier), c(1, 1, 1, 1))
})

test_that("52.52: infantry without water may not choose to pass its allowance", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Foot", "German", "C1903", strength_of("m", 6, "German"))
  dry <- sandfront:::spend_water(game) |> edit_unit("Foot", cp_spent = 9)
  expect_equal(v1_case(move_unit(dry, "Foot", c("C1904", "C1905"))), "52.52")
  expect_equal(move_unit(edit_unit(dry, "Foot", cp_spent = 0), "Foot", "C1904")$units$hex, "C1904")
  watered <- edit_unit(dry, "Foot", no_water = 0)
  expect_true(is.na(v1_case(move_unit(watered, "Foot", c("C1904", "C1905")))))
})

test_that("51.23: half rations show in the limits of the unit", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Foot", "German", "C1903", strength_of("m", 6, "German")) |>
    add_dump("C1903", "axis", stores = 12) |>
    set_half_rations("Foot")
  limits <- supply_limits(game, "Foot")
  expect_equal(c(limits$may_exceed_cpa, limits$may_enter_zoc, limits$may_assault), c(FALSE, FALSE, TRUE))
  expect_equal(limits$case, "51.23")
})

# V086 --------------------------------------------------------------------

pool_game <- function(...) {
  game <- game_new(example_map(), turn = 10, strict = FALSE)
  game$pool <- tibble::tibble(...)
  game
}

landed <- function(game, nation = "Commonwealth") {
  ids <- game$units$unit_id[game$units$category == "replacement" & game$units$nation == nation]
  sum(game$strength$toe[game$strength$unit_id %in% ids])
}

test_that("20.74: the Commonwealth points of a game-turn arrive in three shares as even as possible", {
  game <- pool_game(nation = "Commonwealth", item = "Infantry", points = 20, arrives_turn = 10, arrived = FALSE)
  first <- arrive(v1_step(game, "arrival", 1))
  expect_equal(landed(first), 7)
  expect_false(first$pool$arrived)
  expect_equal(landed(arrive(first)), 7)
  second <- arrive(v1_step(first, "arrival", 2))
  expect_equal(landed(second), 14)
  third <- arrive(v1_step(second, "arrival", 3))
  expect_equal(landed(third), 20)
  expect_true(third$pool$arrived)
  expect_equal(third$pool$points, 20)
  expect_equal(landed(arrive(v1_step(game, "arrival", 3))), 20)
})

test_that("20.74: the even split is of the total of all types, and Axis points are not split", {
  game <- pool_game(nation = c("Commonwealth", "Commonwealth", "German"), item = c("Medium Truck", "Infantry", "Infantry"),
                    points = c(10, 10, 9), arrives_turn = 10, arrived = FALSE)
  first <- arrive(v1_step(game, "arrival", 1))
  expect_equal(landed(first), 7)
  expect_equal(landed(first, "German"), 9)
  expect_equal(first$pool$arrived, c(FALSE, FALSE, TRUE))
  second <- arrive(v1_step(first, "arrival", 2))
  expect_equal(second$pool$landed, c(10, 4, 9))
  third <- arrive(v1_step(second, "arrival", 3))
  expect_equal(third$pool$landed, c(10, 10, 9))
  expect_equal(landed(third, "German"), 9)
})

# V237, V238 --------------------------------------------------------------

training_game <- function(hex, nation = "Commonwealth", item = "Infantry") {
  game_new(example_map(), strict = FALSE) |>
    sandfront:::add_replacements(nation, item, 5, hex)
}

test_that("17.32, 20.43: Commonwealth replacement points train in the places of 17.32, not in any major city", {
  teacher <- function(game, hex) add_custom_unit(game, "Teachers", "Commonwealth", hex, strength_of("m", 6, "Commonwealth"), stacking = 1)
  town <- train_replacements(teacher(training_game("C2001"), "C2001"))
  expect_equal(town$units$training[1], 0)
  helwan <- train_replacements(teacher(training_game("E1430"), "E1430"))
  expect_equal(helwan$units$training[1], 1)
  cairo <- train_replacements(teacher(training_game("E1730"), "E1730"))
  expect_equal(cairo$units$training[1], 1)
  axis <- training_game("C2001", "German") |>
    add_custom_unit("Lehr", "German", "C2001", strength_of("m", 6, "German"), stacking = 1) |>
    train_replacements()
  expect_equal(axis$units$training[1], 1)
  box <- function(place, version) {
    game <- training_game(place, "German") |> add_custom_unit("Lehr", "German", place, strength_of("m", 6, "German"), stacking = 1)
    game$version <- version
    train_replacements(game)$units$training[1]
  }
  expect_equal(c(box("Tripoli", "spi-1979"), box("Gabes", "spi-1979")), c(1, 0))
  expect_equal(c(box("Tripoli", "vassal-2.1.0"), box("Gabes", "vassal-2.1.0")), c(0, 1))
})

test_that("17.35, 20.43: replacement points train only with a battalion of their kind in the hex", {
  alone <- train_replacements(training_game("E1430"))
  expect_equal(alone$units$training, 0)
  expect_true("17.35" %in% alone$log$case)
  taught <- training_game("E1430") |>
    add_custom_unit("Teachers", "Commonwealth", "E1430", strength_of("m", 6, "Commonwealth"), stacking = 1) |>
    train_replacements()
  expect_equal(taught$units$training[1], 1)
  tanks <- training_game("E1430", item = "Matilda Mk.II") |>
    add_custom_unit("Teachers", "Commonwealth", "E1430", strength_of("m", 6, "Commonwealth"), stacking = 1)
  expect_equal(train_replacements(tanks)$units$training[1], 0)
  armor <- add_custom_unit(tanks, "Tank Bn", "Commonwealth", "E1430", strength_of("Matilda Mk.II", 6), stacking = 1)
  expect_equal(train_replacements(armor)$units$training[1], 1)
  green <- training_game("E1430") |>
    add_custom_unit("Recruits", "Commonwealth", "E1430", strength_of("m", 6, "Commonwealth"), stacking = 1, basic_morale = 1) |>
    edit_unit("Recruits", morale = 0)
  expect_equal(train_replacements(green)$units$training[1], 0)
  guns <- train_replacements(training_game("E1430", item = "25-pounder Gun"))
  expect_equal(guns$units$training, 1)
})

# V184 --------------------------------------------------------------------

test_that("chart 19.5: '1 infantry or 1 tank' is one unit of either kind, 'and/or' one of each", {
  expect_true(attachment_kind_ok("tank", held = character(), "italian", "infantry division"))
  expect_false(attachment_kind_ok("tank", held = "infantry", "italian", "infantry division"))
  expect_false(attachment_kind_ok("infantry", held = "tank", "italian", "infantry division"))
  expect_true(attachment_kind_ok("artillery", held = "infantry", "italian", "infantry division"))
  expect_true(attachment_kind_ok("tank", held = "infantry", "allied", "armor division", turn = 68))
  expect_false(attachment_kind_ok("tank", held = "tank", "allied", "armor division", turn = 68))
})

test_that("19.42, chart 19.5: an Italian infantry division takes an infantry or a tank battalion, not both", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Div HQ", "Italian", "C2002", category = "headquarters", stacking = 5, strength = strength_of("b", 1, "Italian")) |>
    add_custom_unit("Inf Bn", "Italian", "C2002", strength_of("m", 6, "Italian"), stacking = 1) |>
    add_custom_unit("Tank Bn", "Italian", "C2002", strength_of("M 13/40", 6), stacking = 1) |>
    add_custom_unit("Gun Bn", "Italian", "C2002", strength_of("75/27 Gun", 6), stacking = 1)
  one <- attach_unit(game, "Inf Bn", "Div HQ")
  expect_equal(v1_case(attach_unit(one, "Tank Bn", "Div HQ")), "19.42")
  expect_equal(attach_unit(one, "Gun Bn", "Div HQ")$units$attached_to[4], 10001L)
})

# V260 --------------------------------------------------------------------

test_that("48.0, 55.13: the Commonwealth ships supplies from port to port within the tons both ports handle in a stage", {
  game <- game_new(printed_map(), logistics = TRUE, strict = FALSE) |>
    add_dump("E3613", "commonwealth", ammunition = 500, fuel = 8000, stores = 5000)
  at <- v1_step(game, "tactical shipping", strict = TRUE)
  shipped <- ship_supplies(at, "Alexandria", "Tobruk", ammunition = 100, fuel = 800, stores = 500)
  expect_equal(unlist(stock(shipped, "C4807", "commonwealth")), c(ammunition = 100, fuel = 800, stores = 500, water = 0))
  expect_equal(unlist(stock(shipped, "E3613", "commonwealth")), c(ammunition = 400, fuel = 7200, stores = 4500, water = 0))
  expect_equal(sandfront:::get_mark(shipped, "Tobruk", "tons in"), supply_tons(100, 800, 500))
  expect_equal(sandfront:::get_mark(shipped, "Alexandria", "tons out"), 1000)
  expect_equal(tail(shipped$log$case, 1), "48.0")
  room <- port_capacity("Tobruk")$tons
  expect_equal(v1_case(ship_supplies(shipped, "Alexandria", "Tobruk", stores = room - 999)), "55.13")
  expect_true(is.na(v1_case(ship_supplies(shipped, "Alexandria", "Tobruk", stores = room - 1000))))
  low <- set_port(at, "Tobruk", level = 1)
  expect_equal(v1_case(ship_supplies(low, "Alexandria", "Tobruk", stores = port_capacity("Tobruk", 1)$tons + 1)), "55.13")
  expect_equal(v1_case(ship_supplies(v1_step(game, "movement", strict = TRUE), "Alexandria", "Tobruk", stores = 10)), "5.2")
  expect_equal(v1_case(ship_supplies(at, "Alexandria", "Tobruk", water = 60)), "48.0")
  held <- add_custom_unit(at, "Foe", "German", "C4807", strength_of("m", 6, "German"))
  expect_equal(v1_case(ship_supplies(held, "Alexandria", "Tobruk", stores = 10)), "48.0")
  expect_equal(v1_case(ship_supplies(at, "Alexandria", "Mechili", stores = 10)), "48.0")
})

# V568 --------------------------------------------------------------------

test_that("28.24: prisoners left without guards in the deep desert are shown", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Captors", "Commonwealth", "C1903", strength_of("m", 6, "Commonwealth"))
  game$prisoners <- tibble::tibble(hex = c("C1903", "C1905", "C2006"), side = "commonwealth", points = c(12, 12, 12), guards = c(0, 1, 0))
  found <- stranded_prisoners(game)
  expect_equal(found$hex, "C1903")
  expect_equal(found$escaping, 12)
  near <- add_custom_unit(game, "Friends", "German", "C1906", strength_of("m", 6, "German"))
  expect_equal(nrow(stranded_prisoners(near)), 0)
})
