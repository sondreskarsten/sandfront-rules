test_that("3.1: without a reader the dice draw as before", {
  set.seed(4)
  rolled <- list(roll_d6(3), roll_2d6(2), roll_d66(2))
  set.seed(4)
  die <- \(n) sample.int(6L, n, replace = TRUE)
  expect_identical(rolled, list(die(3), die(2) + die(2), 10L * die(2) + die(2)))
})

test_that("3.1: a reader that fixes nothing leaves the dice and the generator as they were", {
  journal <- reenactment_journal(history_script(), "live")
  set.seed(4)
  plain <- list(roll_d6(3), roll_2d6(2), roll_d66(2), weather_roll(1))
  after <- .Random.seed
  dice_box$read <- dice_reader(journal)
  withr::defer(dice_box$read <- NULL)
  set.seed(4)
  read <- list(roll_d6(3), roll_2d6(2), roll_d66(2), weather_roll(1))
  expect_identical(read, plain)
  expect_identical(.Random.seed, after)
  expect_equal(length(journal$rolls), 5)
  expect_equal(journal$rolls[[4]]$site, "weather_roll")
})

test_that("3.1: a fixed roll is used once, at its site and stage, and only if the dice can show it", {
  journal <- reenactment_journal(history_script(), "live")
  journal$fixed <- tibble::tibble(turn = 1, stage = 1, site = "weather_roll", kind = "d66", value = c(67, 23), used = FALSE)
  dice_box$read <- dice_reader(journal)
  withr::defer(dice_box$read <- NULL)
  rolls <- function() roll_d66()
  set.seed(4)
  free <- rolls()
  set.seed(4)
  expect_equal(weather_roll(1, location = 1)$kind, weather_roll(1, 23, 1)$kind)
  expect_equal(journal$fixed$used, c(FALSE, TRUE))
  expect_equal(rolls(), free)
  expect_equal(sum(vapply(journal$rolls, \(roll) roll$scripted, logical(1))), 1)
})

test_that("59.2: the script names units of the scenario and hexes of the map", {
  skip_on_cran()
  script <- history_script()
  game <- scenario_game(script$scenario, printed_map())
  named <- unique(unlist(strsplit(script$orders$unit[!is.na(script$orders$unit)], "\\s*;\\s*")))
  known <- c(game$units$name, arrival_dates(script$scenario)$name)
  expect_equal(setdiff(named, known), character())
  expect_true(all(script$places$hex %in% printed_map()$hexes$hex))
  places <- c(script$orders$target, script$checkpoints$place, script$front$place)
  expect_equal(setdiff(places[!startsWith(places, "unit:")], script$places$place), character())
  expect_true(all(script$orders$action %in% c("move", "assault", "barrage", "weather")))
  expect_true(all(script$orders$outcome[script$orders$action == "assault"] %in% c("destroyed", "taken", "held")))
  expect_false(anyNA(script$orders$source))
  expect_false(anyDuplicated(script$orders$id) > 0)
})

test_that("59.11: a stage of the reenactment passes every order through the rules", {
  skip_on_cran()
  played <- reenact_game(stages = 1, moves = 2)
  expect_null(played$stall)
  expect_true(played$run$ok)
  expect_equal(played$run$stages, 1)
  expect_true(all(played$orders$result %in% c("played", "refused", "no order")))
  expect_true(all(played$orders$action %in% c("move_unit", "off_map_move", "move_supply_unit")))
  expect_gt(sum(played$orders$result == "played"), 0)
  expect_equal(nrow(played$measures), 1)
  expect_true(all(played$run$game$log$case %in% c(rules$id, names(charts), sentences$rule_id) | sub("\\.0$", "", played$run$game$log$case) %in% as.character(rules$section)))
  again <- reenact_game(stages = 1, moves = 2)
  expect_identical(again$run$game$units$hex, played$run$game$units$hex)
  expect_identical(again$orders, played$orders)
})

test_that("15.79: the search for the dice of an assault tries only faces and plays the order it found", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("1 Attack", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 6)) |>
    add_custom_unit("1 Defence", "Italian", "C2003", strength_of("m", 2, "Italian")) |>
    advance_to("assault", "commonwealth")
  journal <- reenactment_journal(history_script(), "scripted")
  line <- journal$script[1, ]
  line$action <- "assault"
  line$side <- "commonwealth"
  line$unit <- "1 Attack"
  line$target <- "C2003"
  line$outcome <- "taken"
  journal$script[1, ] <- line
  journal$script$status[1] <- "open"
  set.seed(2)
  before <- .Random.seed
  after <- reenact_order(game, line$id, "1 Attack", "assault", journal)
  rolls <- dplyr::bind_rows(journal$overrides) |> dplyr::filter(step == "assault")
  expect_true(all(rolls$value %in% d66_faces))
  expect_equal(rolls$chart, c("15.79 attacker", "15.79 defender", "17.4 attacker", "17.4 defender"))
  expect_equal(journal$orders[[1]]$result, "played")
  expect_equal(unique(rolls$reachable), journal$script$status[1] == "done")
  expect_true(any(grepl("^15\\.79", after$log$case)))
})

test_that("10.2: a scripted formation stops in an enemy zone of control only where it is going", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("1 March", "Commonwealth", "C2002", strength_of("m", 2, "Commonwealth")) |>
    add_custom_unit("1 Post", "Italian", "C2009", strength_of("m", 12, "Italian"), stacking = 2) |>
    advance_to("movement", "commonwealth")
  zones <- controlled_hexes(game, "axis")
  expect_true("C2008" %in% zones)
  past <- way_towards(game, find_unit(game, "1 March"), "C2016")
  expect_equal(tail(past$path, 1), "C2007")
  at_it <- way_towards(game, find_unit(game, "1 March"), "C2009")
  expect_equal(tail(at_it$path, 1), "C2008")
})

test_that("8.83, 59.2: a unit named in an assault moves with its headquarters, and one in a box is ordered to the map", {
  skip_on_cran()
  script <- history_script()
  game <- scenario_game(script$scenario, printed_map())
  expect_equal(leader_of(game, "11th Indian Bde HQ"), "4th Indian Div HQ")
  expect_equal(leader_of(game, "7th Royal Tank Regt"), "7th Royal Tank Regt")
  journal <- reenactment_journal(script, "live")
  line <- journal$script[journal$script$id == 20, ]
  game <- advance_to(game, "movement", "axis")
  moved <- reenact_move(game, line, "2nd CCNN Div HQ", journal)
  expect_equal(journal$orders[[1]]$action, "off_map_move")
  expect_equal(journal$orders[[1]]$result, "played")
  expect_match(unit_of(moved, "2nd CCNN Div HQ")$hex, "^in transit from Tripoli to Nofilia$")
})

test_that("8.3: the way left to a goal is counted in capability points along the cheapest way, and in hexes farther off", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("1 March", "Commonwealth", "C2002", strength_of("m", 2, "Commonwealth")) |>
    advance_to("movement", "commonwealth")
  near <- reachable_hexes(game$map, "C2009", 8, mover = "motorized", weather = game$weather, cpa = 4)
  near <- near[near$hex != "C2009", ]
  far <- setdiff(game$map$hexes$hex, c(near$hex, "C2009"))[1]
  left <- way_left(game, "C2009", c(near$hex, far), character(), "motorized", NULL, 4)
  expect_equal(left[seq_len(nrow(near))], near$cp)
  expect_equal(left[nrow(near) + 1], 1000 + hex_distance(far, "C2009"))
  held <- near$hex[1]
  round <- way_left(game, "C2009", near$hex[-1], held, "motorized", NULL, 4)
  expect_true(all(round >= near$cp[-1]))
})

test_that("10.29: a headquarters that brings combat units may be shown a hex in an enemy zone of control", {
  skip_on_cran()
  game <- scenario_game(history_script()$scenario, printed_map()) |> advance_to("movement", "commonwealth")
  id <- find_unit(game, "7th Armored Div HQ")
  here <- unit_of(game, id)$hex
  ring <- game$map$hexes$hex[hex_distance(game$map$hexes$hex, rep(here, nrow(game$map$hexes))) == 2]
  foe <- find_unit(game, "64th Catanzaro Div HQ")
  shown <- map_lgl(ring, \(there) {
    set <- set_units(game, with_attached(game, foe), hex = there)
    between <- intersect(intersect(hex_neighbours(here), hex_neighbours(there)), controlled_hexes(set, "axis"))
    length(between) > 0 && any(between %in% legal_moves(set, id)$hex)
  })
  expect_true(any(shown))
})

test_that("59.11: the script continues to game-turn 20 when asked, with a source and known units and places in each row", {
  skip_on_cran()
  script <- history_script()
  more <- history_script(continued = TRUE)
  expect_equal(max(script$orders$turn), 13)
  expect_equal(max(more$orders$turn), 20)
  expect_equal(more$orders[seq_len(nrow(script$orders)), ], script$orders)
  expect_false(anyDuplicated(more$orders$id) > 0)
  expect_false(anyNA(more$orders$source))
  expect_gt(nrow(more$checkpoints), nrow(script$checkpoints))
  expect_gt(nrow(more$front), nrow(script$front))
  keys <- utils::read.csv(system.file("history", "italian-campaign", "sources.csv", package = "sandfront"))$key
  expect_true(all(map_lgl(more$orders$source, \(cited) any(str_starts(cited, keys)))))
  named <- unique(str_squish(unlist(str_split(more$orders$unit[!is.na(more$orders$unit)], ";"))))
  expect_true(all(named %in% c(order_of_battle$name, scenario_game(script$scenario, printed_map())$units$name)))
  places <- setdiff(more$orders$target[!str_starts(more$orders$target, "unit:")], script$places$place)
  expect_true(all(map_int(places, \(place) length(hexes_of(place))) > 0))
})

test_that("32.32, 59.63, 59.64: the scripted player gathers 30 truck points in a hex for a supply unit, and none where the hex holds fewer", {
  start <- advance_to(reenact_game(stages = 0)$run$game, "reorganization")
  expect_length(supply_trucks(start, "commonwealth"), 0)
  start$units$medium[start$units$name == "commonwealth convoy 332"] <- 10
  orders <- supply_trucks(start, "commonwealth")
  expect_gt(length(orders), 1)
  expect_equal(unique(map_chr(orders, \(order) order$arguments[[1]])), "commonwealth supply 7")
  expect_equal(sum(map_dbl(orders, \(order) order$arguments[[3]])), 30)
  state <- start
  for (order in orders) {
    done <- carry_out(state, order)
    expect_true(is.na(done$case))
    state <- done$state
  }
  expect_equal(get_mark(state, "commonwealth supply 7", "motorization"), 30)
  expect_equal(sum((state$units$medium + state$units$heavy)[state$units$hex == "E3613" & state$units$category == "truck"]), 2)
  expect_length(supply_trucks(state, "commonwealth"), 0)
})

test_that("32.58, 32.24: a supply unit is sent only as far as its 15 points go through minefields, and not without fuel in its hex", {
  journal <- reenactment_journal(history_script())
  journal$script$status[which(journal$script$side == "commonwealth")[1]] <- "open"
  state <- advance_to(reenact_game(stages = 0)$run$game, "truck convoy", "commonwealth")
  order <- supply_follows(state, journal, "commonwealth")[[1]]
  expect_equal(order$arguments[[1]], "commonwealth supply 14")
  mined <- state
  mined$works <- bind_rows(mined$works, tibble(hex = hex_neighbours("E1829"), kind = "minefield", level = 1, max_level = 1, side = "commonwealth"))
  expect_equal(carry_out(mined, order)$case, "32.58")
  shorter <- supply_follows(mined, journal, "commonwealth")[[1]]
  expect_lt(length(shorter$arguments[[2]]), length(order$arguments[[2]]))
  expect_true(is.na(carry_out(mined, shorter)$case))
  dry <- state
  dry$supplies$fuel[dry$supplies$hex == "E1829"] <- 0
  expect_false("commonwealth supply 14" %in% map_chr(supply_follows(dry, journal, "commonwealth"), \(order) order$arguments[[1]]))
})

test_that("9.33: a scripted formation goes round road hexes that are full where the ground beside them is closed", {
  game <- game_new(printed_map(), strict = FALSE)
  game <- add_custom_unit(game, "Battalion", "Commonwealth", "E1730", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0))
  id <- find_unit(game, "Battalion")
  for (hex in c("E1829", "E1830")) for (i in 1:5) {
    game <- add_custom_unit(game, paste(hex, i), "Commonwealth", hex, strength_of("m", 6, "Commonwealth"))
  }
  game$clock$step <- which(sequence_of_play(FALSE, FALSE)$key == "movement")[1]
  game$clock$player_a <- "commonwealth"
  way <- way_towards(game, id, "D3714")
  expect_false(is.null(way$path))
  expect_false(any(c("E1829", "E1830") %in% way$path))
  expect_true(is.na(carry_out(game, order_of("move_unit", id, way$path, off_road = way$off_road))$case))
})

test_that("32.62: the scripted Axis player books the Benghazi lane first while no enemy unit stands in Benghazi", {
  state <- advance_to(reenact_game(stages = 0)$run$game, "convoy schedule")
  state <- set_mark(state, "axis", paste("supply units due", state$clock$turn + 1), 4, "game")
  lanes <- convoy_lanes(state$clock$turn + 1)
  orders <- supply_lanes(state)
  expect_equal(orders[[1]]$arguments[[1]], lanes$lane[lanes$port == "Benghazi"])
  expect_equal(map_dbl(orders, \(order) order$arguments$supply_units), c(3, 1, 0))
  for (order in orders) {
    done <- carry_out(state, order)
    expect_true(is.na(done$case))
    state <- done$state
  }
  taken <- add_custom_unit(state, "Raiders", "Commonwealth", port_hexes("Benghazi")[1], strength_of("m", 6, "Commonwealth"))
  expect_false(supply_lanes(taken)[[1]]$arguments[[1]] == lanes$lane[lanes$port == "Benghazi"])
})

test_that("19.1: units assigned to a scripted formation that stand apart from it are ordered where the formation goes", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Division", "Commonwealth", "E3613", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Brigade", "Commonwealth", "E3613", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Apart", "Commonwealth", "E3714", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("With", "Commonwealth", "E3613", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Other", "Commonwealth", "E3714", strength_of("m", 6, "Commonwealth"))
  ids <- set_names(game$units$unit_id, game$units$name)
  game <- game |>
    edit_unit("Brigade", attached_to = ids[["Division"]], assigned_to = ids[["Division"]]) |>
    edit_unit("Apart", assigned_to = ids[["Brigade"]]) |>
    edit_unit("With", attached_to = ids[["Division"]], assigned_to = ids[["Division"]])
  expect_equal(followers(game, "Division"), "Apart")
  expect_length(followers(game, "Other"), 0)
})

test_that("9.2: a unit that follows its formation stops beside the hex the formation is sent to", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("1 March", "Commonwealth", "C2002", strength_of("m", 2, "Commonwealth")) |>
    advance_to("movement", "commonwealth")
  id <- find_unit(game, "1 March")
  expect_equal(tail(way_towards(game, id, "C2004")$path, 1), "C2004")
  beside <- tail(way_towards(game, id, "C2004", beside = TRUE)$path, 1)
  expect_equal(hex_distance(beside, "C2004"), 1)
})

test_that("17.36, 48.0: units of an open row and their followers are left out of training", {
  script <- history_script(continued = TRUE)
  journal <- reenactment_journal(script, "scripted")
  state <- advance_to(reenact_game(stages = 0)$run$game, "training")
  expect_equal(script_training(state, journal), list(order_of("train_units")))
  green <- state$units$name[state$units$active & state$units$nation == "Commonwealth" & state$units$morale < state$units$basic_morale & !state$units$category %in% c("truck", "sgsu", "replacement")]
  skip_if(length(green) == 0)
  journal$script$unit[1] <- green[1]
  journal$script$side[1] <- "commonwealth"
  journal$script$action[1] <- "move"
  journal$script$index[1] <- 1
  orders <- script_training(state, journal)
  expect_false(find_unit(state, green[1]) %in% unlist(map(orders, \(order) order$arguments)))
  for (order in orders) expect_true(is.na(carry_out(state, order)$case))
})

test_that("32.16: a supply unit that stands with supplied units of the script is not sent to others", {
  journal <- reenactment_journal(history_script())
  state <- advance_to(reenact_game(stages = 0)$run$game, "truck convoy", "commonwealth")
  rows <- which(journal$script$side == "commonwealth" & journal$script$action == "move")[1:2]
  journal$script$status[rows] <- "open"
  journal$script$unit[rows] <- c("7th Armored Div HQ", "4th Indian Div HQ")
  ids <- find_unit(state, c("7th Armored Div HQ", "4th Indian Div HQ"))
  state$units$hex[match(ids[1], state$units$unit_id)] <- "C3922"
  state$units$hex[match(ids[2], state$units$unit_id)] <- "D2604"
  expect_equal(supply_follows(state, journal, "commonwealth")[[1]]$arguments[[1]], "commonwealth supply 14")
  state$supplies$fuel[state$supplies$hex == "D2604"] <- 0
  expect_true(in_supply(state, ids[1], ammunition = 1, fuel = 1))
  expect_false(in_supply(state, ids[2], ammunition = 1, fuel = 1))
  expect_false("commonwealth supply 13" %in% map_chr(supply_follows(state, journal, "commonwealth"), \(order) order$arguments[[1]]))
})

script_with_row <- function(unit, target = "Bardia") {
  journal <- reenactment_journal(history_script(continued = TRUE), "scripted")
  journal$script <- journal$script[1, ]
  journal$script$unit <- unit
  journal$script$side <- "commonwealth"
  journal$script$action <- "move"
  journal$script$target <- target
  journal$script$status <- "open"
  journal$script$index <- 1
  journal
}

at_step <- function(game, key) {
  game$clock$step <- which(sequence_of_play(FALSE, FALSE)$key == key)[1]
  game$clock$player_a <- "commonwealth"
  game
}

test_that("8.92, 8.97, 32.53: a scripted formation on foot takes the truck points it lacks from the truck units in its hex, and idle units give their spare ones", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Battalion", "Commonwealth", "E1930", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Idle", "Commonwealth", "E1930", strength_of("m", 6, "Commonwealth"), trucks = c(0, 11, 0)) |>
    add_custom_unit("Lorries", "Commonwealth", "E1930", category = "truck", trucks = c(0, 2, 0)) |>
    at_step("reorganization")
  journal <- script_with_row("Battalion")
  id <- find_unit(game, "Battalion")
  expect_equal(trucks_lacking(game, id), 6)
  expect_equal(unit_mover(game, id), "foot")
  orders <- script_trucks(game, journal)
  expect_equal(orders, list(order_of("split_trucks", id, find_unit(game, "Lorries"), c(0, 2, 0)), order_of("split_trucks", id, find_unit(game, "Idle"), c(0, 4, 0))))
  for (order in orders) {
    done <- carry_out(game, order)
    expect_true(is.na(done$case))
    game <- done$state
  }
  expect_equal(trucks_lacking(game, id), 0)
  expect_false(unit_mover(game, id) == "foot")
  expect_equal(unit_of(game, "Idle")$medium, 7)
  expect_length(script_trucks(game, journal), 0)
  expect_length(journal$on_foot, 0)
})

test_that("8.98, 9.29: truck units drive in the truck convoy phase to a scripted formation that lacks truck points, and one too small is left", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Battalion", "Commonwealth", "E2123", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Few", "Commonwealth", "E1829", category = "truck", trucks = c(0, 2, 0)) |>
    add_custom_unit("Lorries", "Commonwealth", "E1829", category = "truck", trucks = c(0, 8, 0)) |>
    add_custom_unit("Many", "Commonwealth", "E1829", category = "truck", trucks = c(0, 30, 0))
  journal <- script_with_row("Battalion")
  expect_length(script_trucks(at_step(game, "reorganization"), journal), 0)
  expect_equal(journal$fetch$name, "Battalion")
  expect_length(journal$on_foot, 0)
  expect_length(script_orders(at_step(game, "movement"), journal, "move", "commonwealth"), 1)
  orders <- script_convoys(at_step(game, "truck convoy"), journal)
  expect_length(orders, 1)
  expect_equal(orders[[1]]$arguments[[1]], find_unit(game, "Lorries"))
  done <- carry_out(at_step(game, "truck convoy"), orders[[1]])
  expect_true(is.na(done$case))
  expect_equal(unit_of(done$state, "Lorries")$hex, "E2123")
  expect_length(script_trucks(at_step(done$state, "reorganization"), journal), 1)
  bare <- edit_unit(game, "Lorries", medium = 1) |> edit_unit("Many", medium = 1)
  expect_length(script_trucks(at_step(bare, "reorganization"), journal), 0)
  expect_equal(journal$on_foot, "Battalion")
  expect_length(journal$fetch$name, 0)
})

test_that("8.72, 8.73, 8.75: scripted units on foot on the railway wait for the train and ride it, two stacking points a stage", {
  game <- game_new(printed_map(), strict = FALSE)
  for (name in c("First", "Second", "Third")) game <- add_custom_unit(game, name, "Commonwealth", "E1930", strength_of("m", 6, "Commonwealth"))
  journal <- script_with_row("First; Second; Third")
  queue <- rail_queue(at_step(game, "movement"), journal)
  expect_equal(queue$name, c("First", "Second", "Third"))
  expect_true(all(hex_distance(queue$ride, queue$goal) <= queue$far - 10))
  expect_length(script_orders(at_step(game, "movement"), journal, "move", "commonwealth"), 0)
  expect_length(script_rail(at_step(game, "truck convoy"), journal), 0)
  rail <- at_step(game, "rail")
  orders <- script_rail(rail, journal)
  expect_equal(orders[[1]]$arguments[[1]], find_unit(game, c("First", "Second")))
  done <- carry_out(rail, orders[[1]])
  expect_true(is.na(done$case))
  expect_equal(unit_of(done$state, "First")$hex, queue$ride[1])
  expect_equal(unit_of(done$state, "Third")$hex, "E1930")
  lorried <- edit_unit(game, "First", medium = 6)
  expect_equal(rail_queue(at_step(lorried, "assault"), journal)$name, c("Second", "Third"))
})

test_that("8.75, 19.43, 19.41: a scripted formation of more than two stacking points is broken down for the train and comes together again", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Division", "Commonwealth", "E1930", strength_of("m", 1, "Commonwealth"), stacking = 5) |>
    edit_unit("Division", headquarters = TRUE)
  for (name in c("One", "Two", "Three")) game <- add_custom_unit(game, name, "Commonwealth", "E1930", strength_of("m", 6, "Commonwealth"))
  over <- find_unit(game, "Division")
  for (name in c("One", "Two", "Three")) game <- edit_unit(game, name, attached_to = over, assigned_to = over)
  journal <- script_with_row("Division")
  expect_gt(transport_points(game, over), 2)
  expect_length(rail_queue(at_step(game, "movement"), journal)$name, 0)
  expect_length(script_detach(at_step(game, "reorganization"), journal), 0)
  expect_length(script_trucks(at_step(game, "reorganization"), journal), 0)
  expect_equal(journal$on_foot, "Division")
  apart <- at_step(game, "reorganization")
  orders <- script_detach(apart, journal)
  expect_length(orders, 3)
  for (order in orders) {
    done <- carry_out(apart, order)
    expect_true(is.na(done$case))
    apart <- done$state
  }
  expect_equal(followers(apart, "Division"), c("One", "Two", "Three"))
  expect_equal(join_hex(apart, journal, "Division", "C4608"), "E1930")
  ahead <- edit_unit(apart, "One", hex = "D3714")
  journal$rail <- NULL
  expect_equal(join_hex(ahead, journal, "Division", "C4608"), "D3714")
  expect_equal(join_hex(ahead, journal, "One", "C4608"), "D3714")
  expect_true(is.na(join_hex(ahead, journal, "Other", "C4608")))
  together <- edit_unit(ahead, "Division", hex = "D3714")
  journal$on_foot <- character()
  joins <- script_attach(at_step(together, "reorganization"), journal)
  expect_equal(joins, list(order_of("attach_unit", find_unit(game, "One"), over)))
  expect_true(is.na(carry_out(at_step(together, "reorganization"), joins[[1]])$case))
})

test_that("8.97, 32.53: a scripted unit with more truck points than its men need gives them to another in the hex that lacks them", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Lorried", "Commonwealth", "E1830", strength_of("m", 6, "Commonwealth"), trucks = c(0, 22, 0)) |>
    add_custom_unit("Battalion", "Commonwealth", "E1830", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Lorries", "Commonwealth", "E1830", category = "truck", trucks = c(0, 1, 0)) |>
    at_step("reorganization")
  for (order in script_trucks(game, script_with_row("Lorried; Battalion"))) {
    done <- carry_out(game, order)
    expect_true(is.na(done$case))
    game <- done$state
  }
  expect_equal(unit_of(game, "Battalion")$medium, 6)
  expect_equal(unit_of(game, "Lorried")$medium, 17)
  expect_equal(unit_of(game, "Lorries")$medium, 0)
})

test_that("32.37: the supply unit a side may fly goes to a scripted unit without supply on its way, and none flies without one", {
  start <- reenact_game(stages = 0)$run$game
  state <- advance_to(start, "reorganization")
  staff <- filter(active_units(state, "axis"), .data$headquarters, .data$stacking >= 2, on_map(.data$hex))
  staff <- staff[map_lgl(staff$hex, \(hex) place_of(state, hex) %in% c("major city", "village")), ]
  journal <- script_with_row(staff$name[1], "Bardia")
  journal$script$side <- "axis"
  goal <- place_hex(journal, "Bardia", state)
  expect_gt(hex_distance(staff$hex[1], goal), 2)
  state$supplies <- filter(state$supplies, .data$side != "axis" | .data$kind != "supply unit")
  state <- add_supply_unit(state, "Tripoli", "axis", name = "Flown", ammunition = 40, fuel = 60)
  expect_false(in_supply(state, find_unit(state, staff$name[1]), ammunition = 1, fuel = 1))
  orders <- script_flight(state, journal, "axis")
  expect_length(orders, 1)
  expect_equal(orders[[1]]$action, "fly_supply_unit")
  done <- carry_out(state, orders[[1]])
  expect_true(is.na(done$case))
  expect_true(in_supply(done$state, find_unit(state, staff$name[1]), ammunition = 1, fuel = 1))
  expect_length(script_flight(done$state, journal, "axis"), 0)
  journal$script$status <- "done"
  expect_length(script_flight(state, journal, "axis"), 0)
})

test_that("32.54: infantry motorized historically that has lost its trucks is served before a scripted formation, which is barred until then", {
  start <- reenact_game(stages = 0)$run$game
  foot <- filter(active_units(start, "commonwealth"), .data$category == "infantry", on_map(.data$hex))
  foot <- foot[historically_motorized(foot), ]
  expect_gt(nrow(foot), 0)
  state <- start
  state$units <- filter(state$units, .data$side != "commonwealth" | .data$unit_id %in% foot$unit_id)
  state <- edit_unit(state, foot$name[1], hex = "E1930", light = 0, medium = 0, heavy = 0, attached_to = NA_integer_)
  for (name in foot$name[-1]) state <- edit_unit(state, name, medium = 1)
  state <- add_custom_unit(state, "Battalion", "Commonwealth", "E1829", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Lorries", "Commonwealth", "E1829", category = "truck", trucks = c(0, 30, 0)) |>
    at_step("reorganization")
  expect_equal(expect_error(split_trucks(state, "Battalion", "Lorries", c(0, 6, 0)), class = "rule_violation")$case, "32.54")
  journal <- script_with_row("Battalion")
  expect_length(script_trucks(state, journal), 0)
  expect_equal(journal$on_foot, "Battalion")
  expect_equal(journal$fetch$name, c(foot$name[1], "Battalion"))
  state <- edit_unit(state, foot$name[1], hex = "E1829")
  orders <- script_trucks(state, journal)
  expect_equal(orders[[1]]$arguments[[1]], find_unit(state, foot$name[1]))
  for (order in orders) {
    done <- carry_out(state, order)
    expect_true(is.na(done$case))
    state <- done$state
  }
  expect_equal(trucks_lacking(state, find_unit(state, "Battalion")), 0)
})

test_that("32.34: supply units go by rail to the rail hex nearest to a scripted unit without supply", {
  state <- reenact_game(stages = 0)$run$game
  state$supplies <- filter(state$supplies, .data$side != "commonwealth" | .data$kind != "supply unit")
  state <- add_custom_unit(state, "Battalion", "Commonwealth", "E3001", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0)) |>
    add_supply_unit("E1829", "commonwealth", name = "By rail", ammunition = 40, fuel = 60) |>
    at_step("rail")
  journal <- script_with_row("Battalion")
  id <- find_unit(state, "Battalion")
  expect_false(in_supply(state, id, ammunition = 1, fuel = 1))
  orders <- script_rail_supply(state, journal)
  expect_equal(orders, list(order_of("rail_supply_units", "By rail", "E3001")))
  done <- carry_out(state, orders[[1]])
  expect_true(is.na(done$case))
  expect_true(in_supply(done$state, id, ammunition = 1, fuel = 1))
})

test_that("19.41: a scripted unit joins the headquarters it is assigned to where both are under way to one goal and stand together", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Brigade", "Commonwealth", "E1830", strength_of("m", 1, "Commonwealth"), trucks = c(0, 10, 0)) |>
    edit_unit("Brigade", headquarters = TRUE) |>
    add_custom_unit("With", "Commonwealth", "E1830", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Away", "Commonwealth", "E1829", strength_of("m", 6, "Commonwealth")) |>
    at_step("reorganization")
  over <- find_unit(game, "Brigade")
  game <- game |> edit_unit("With", assigned_to = over) |> edit_unit("Away", assigned_to = over)
  journal <- script_with_row("Brigade")
  orders <- script_attach(game, journal)
  expect_equal(orders, list(order_of("attach_unit", find_unit(game, "With"), over)))
  joined <- carry_out(game, orders[[1]])$state
  expect_length(script_attach(joined, journal), 0)
  journal <- script_with_row("Brigade; With; Away")
  names <- map_chr(script_orders(at_step(joined, "movement"), journal, "move", "commonwealth"), \(order) order$arguments[[2]])
  expect_equal(names, "Brigade")
  expect_equal(units_above(joined, find_unit(game, "With")), over)
})

test_that("32.32: truck units drive to a full supply unit without the points to move while units of the script are under way", {
  game <- reenact_game(stages = 0)$run$game
  game$supplies <- filter(game$supplies, .data$side != "commonwealth" | .data$kind != "supply unit")
  game$units <- filter(game$units, .data$side != "commonwealth")
  game <- game |>
    add_custom_unit("Battalion", "Commonwealth", "C4131", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0)) |>
    add_custom_unit("Lorries", "Commonwealth", "E1829", category = "truck", trucks = c(0, 30, 0)) |>
    add_supply_unit("E2123", "commonwealth", name = "Full", ammunition = 40, fuel = 60) |>
    add_supply_unit("E2122", "commonwealth", name = "Low", ammunition = 40, fuel = 20)
  journal <- script_with_row("Battalion")
  expect_length(script_trucks(at_step(game, "reorganization"), journal), 0)
  expect_equal(journal$stores$name, "Full")
  orders <- script_convoys(at_step(game, "truck convoy"), journal)
  expect_length(orders, 1)
  done <- carry_out(at_step(game, "truck convoy"), orders[[1]])
  expect_true(is.na(done$case))
  expect_equal(unit_of(done$state, "Lorries")$hex, "E2123")
  orders <- supply_trucks(at_step(done$state, "reorganization"), "commonwealth")
  expect_equal(orders[[1]]$arguments[[1]], "Full")
})
