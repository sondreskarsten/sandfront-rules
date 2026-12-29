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
  places <- c(script$orders$target[script$orders$action != "surrender"], script$checkpoints$place, script$front$place)
  expect_equal(setdiff(places[!startsWith(places, "unit:")], script$places$place), character())
  expect_true(all(script$orders$action %in% c("move", "assault", "barrage", "bombard", "surrender", "weather")))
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
  expect_true(all(named %in% c(order_of_battle$name, scenario_game(script$scenario, printed_map())$units$name, ship_arrivals()$ship)))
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

test_that("9.33: a scripted formation without a way round goes beside the full road as far as its points take it", {
  game <- game_new(printed_map(), strict = FALSE)
  game <- add_custom_unit(game, "Battalion", "Commonwealth", "B5925", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0))
  id <- find_unit(game, "Battalion")
  for (hex in c("B5924", "B5825")) for (i in 1:5) {
    game <- add_custom_unit(game, paste(hex, i), "Commonwealth", hex, strength_of("m", 6, "Commonwealth"))
  }
  game$clock$step <- which(sequence_of_play(FALSE, FALSE)$key == "movement")[1]
  game$clock$player_a <- "commonwealth"
  way <- way_towards(game, id, "A2629")
  expect_equal(way$path[1:2], c("B5925", "B5924"))
  expect_equal(way$off_road, "B5924")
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
  expect_equal(orders, list(order_of("split_trucks", id, find_unit(game, "Lorries"), c(0, 2, 0)), order_of("split_trucks", id, find_unit(game, "Idle"), c(0, 5, 0))))
  for (order in orders) {
    done <- carry_out(game, order)
    expect_true(is.na(done$case))
    game <- done$state
  }
  expect_equal(trucks_lacking(game, id), -1)
  expect_false(unit_mover(game, id) == "foot")
  expect_equal(unit_of(game, "Idle")$medium, 6)
  expect_length(script_trucks(game, journal), 0)
  expect_length(journal$on_foot, 0)
})

test_that("8.96, 32.54: infantry that was motorized historically takes two light points of its headquarters for each medium one, where no truck unit gets to it", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Comando", "Italian", "C0818", strength_of("b", 1, "Italian"), category = "headquarters", trucks = c(5, 0, 0)) |>
    add_custom_unit("Compagnia", "Italian", "C0818", strength_of("hh", 1, "Italian")) |>
    edit_unit("Compagnia", id_code = "hh")
  game <- edit_unit(game, "Compagnia", attached_to = find_unit(game, "Comando"))
  journal <- script_with_row("Nessuno")
  journal$script$side <- "axis"
  expect_true(historically_motorized(unit_of(game, "Compagnia")))
  orders <- script_trucks(at_step(game, "reorganization"), journal, "axis")
  expect_equal(orders, list(order_of("split_trucks", find_unit(game, "Compagnia"), find_unit(game, "Comando"), c(2, 0, 0))))
  done <- carry_out(at_step(game, "reorganization"), orders[[1]])
  expect_true(is.na(done$case))
  expect_equal(unit_of(done$state, "Comando")$light, 3)
  expect_length(script_trucks(at_step(done$state, "reorganization"), journal, "axis"), 0)
})

test_that("8.92, 8.98: the truck units of the Axis serve the formations of its script, and the notes of the two sides are kept apart", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Battaglione", "Italian", "E2123", strength_of("m", 6, "Italian")) |>
    add_custom_unit("Autocarri", "Italian", "E1829", category = "truck", trucks = c(0, 8, 0))
  journal <- script_with_row("Battaglione")
  journal$script$side <- "axis"
  journal$fetch <- "commonwealth"
  expect_length(script_trucks(at_step(game, "reorganization"), journal, "axis"), 0)
  expect_equal(transport_notes(journal, "axis")$fetch$name, "Battaglione")
  expect_equal(journal$fetch, "commonwealth")
  orders <- script_convoys(at_step(game, "truck convoy"), journal, "axis")
  expect_equal(orders[[1]]$arguments[[1]], find_unit(game, "Autocarri"))
  done <- carry_out(at_step(game, "truck convoy"), orders[[1]])
  expect_true(is.na(done$case))
  expect_length(script_trucks(at_step(done$state, "reorganization"), journal, "axis"), 1)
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
  expect_equal(unit_of(game, "Battalion")$medium, 8)
  expect_equal(unit_of(game, "Lorried")$medium, 15)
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
  expect_equal(trucks_lacking(state, find_unit(state, "Battalion")), -2)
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
    add_custom_unit("With", "Commonwealth", "E1830", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0)) |>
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

board <- new.env()

supply_board <- function() {
  if (is.null(board$game)) {
    game <- reenact_game(stages = 0)$run$game
    game$supplies <- filter(game$supplies, .data$side != "commonwealth" | .data$kind != "supply unit")
    game$units <- filter(game$units, .data$side != "commonwealth")
    board$game <- game
  }
  board$game
}

with_points <- function(game, name) set_mark(game, name, "motorization", 30, "game")

test_that("32.15: the supply units of a hex that can move are filled from those that stand, and none is emptied", {
  game <- supply_board() |>
    add_supply_unit("E2123", "commonwealth", name = "Moves", ammunition = 40, fuel = 5) |>
    add_supply_unit("E2123", "commonwealth", name = "Stands", ammunition = 0, fuel = 50) |>
    add_supply_unit("E2122", "commonwealth", name = "Elsewhere", ammunition = 40, fuel = 60) |>
    with_points("Moves") |>
    at_step("reorganization")
  orders <- fill_supply_units(game, "commonwealth")
  expect_equal(orders, list(order_of("rearrange_supply", "Stands", "Moves", ammunition = 0, fuel = 49)))
  done <- carry_out(game, orders[[1]])
  expect_true(is.na(done$case))
  expect_equal(done$state$supplies$fuel[match(c("Moves", "Stands"), done$state$supplies$holder)], c(54, 1))
  expect_length(fill_supply_units(supply_board(), "commonwealth"), 0)
})

test_that("32.33: a supply unit that has used up its fuel drives back to a store, one that others still draw on does not", {
  game <- supply_board() |>
    add_supply_unit("E2123", "commonwealth", name = "Empty", ammunition = 40, fuel = 3) |>
    add_supply_unit("E1829", "commonwealth", name = "Store", ammunition = 40, fuel = 60) |>
    with_points("Empty") |>
    at_step("truck convoy")
  orders <- supply_returns(game, "commonwealth")
  expect_equal(orders[[1]]$arguments[[1]], "Empty")
  done <- carry_out(game, orders[[1]])
  expect_true(is.na(done$case))
  expect_equal(done$state$supplies$hex[match("Empty", done$state$supplies$holder)], "E1829")
  last <- game
  last$supplies$fuel[match("Empty", last$supplies$holder)] <- 8
  expect_equal(supply_returns(last, "commonwealth")[[1]]$arguments[[1]], "Empty")
  last <- add_custom_unit(last, "Battalion", "Commonwealth", "E2123", strength_of("m", 6, "Commonwealth"))
  expect_length(supply_returns(last, "commonwealth"), 0)
  low <- game
  low$supplies$fuel[match("Store", low$supplies$holder)] <- 30
  expect_length(supply_returns(low, "commonwealth"), 0)
})

test_that("8.96: a truck unit drives to a hex where units hold spare truck points and no truck unit stands", {
  game <- supply_board() |>
    add_custom_unit("Battalion", "Commonwealth", "C4131", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0)) |>
    add_custom_unit("Idle", "Commonwealth", "E1930", strength_of("m", 6, "Commonwealth"), trucks = c(0, 28, 0)) |>
    add_custom_unit("Lorries", "Commonwealth", "E1829", category = "truck", trucks = c(0, 2, 0)) |>
    add_supply_unit("E2123", "commonwealth", name = "Full", ammunition = 40, fuel = 60)
  journal <- script_with_row("Battalion")
  expect_length(script_trucks(at_step(game, "reorganization"), journal), 0)
  expect_equal(journal$collect, "E1930")
  journal$stores <- NULL
  orders <- script_convoys(at_step(game, "truck convoy"), journal)
  done <- carry_out(at_step(game, "truck convoy"), orders[[1]])$state
  expect_equal(unit_of(done, "Lorries")$hex, "E1930")
  orders <- script_trucks(at_step(done, "reorganization"), journal)
  given <- carry_out(at_step(done, "reorganization"), orders[[1]])$state
  expect_equal(unit_of(given, "Lorries")$medium, 24)
})

test_that("a station of a march is done when all its units have gone through it", {
  journal <- script_with_row("One; Two", "Bardia")
  journal$script$status <- "superseded"
  journal$script$within <- 0
  game <- supply_board() |>
    add_custom_unit("One", "Commonwealth", "C4131", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Two", "Commonwealth", "C4131", strength_of("m", 6, "Commonwealth"))
  pass_stations(journal, game, "One", c("C4221", "C4321", "C4420"))
  expect_equal(journal$script$status, "superseded")
  pass_stations(journal, game, "Two", c("C4122", "C4221"))
  expect_equal(journal$script$status, "superseded")
  pass_stations(journal, game, "Two", c("C4221", "C4321"))
  expect_equal(journal$script$status, "done")
})

test_that("9.2: beside a hex the enemy holds, followers and units that are to stand farther off leave room", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("1 March", "Commonwealth", "C2001", strength_of("m", 2, "Commonwealth")) |>
    add_custom_unit("Garrison", "Italian", "C2004", strength_of("s", 6, "Italian")) |>
    advance_to("movement", "commonwealth")
  id <- find_unit(game, "1 March")
  end <- \(...) hex_distance(tail(way_towards(game, id, "C2004", ...)$path, 1), "C2004")
  expect_equal(end(), 1)
  expect_equal(end(beside = TRUE), 2)
  expect_equal(end(within = 1), 1)
  expect_equal(end(within = 2), 2)
})

test_that("19.12, 19.43: a unit with a row of its own to another place is detached from its formation", {
  game <- supply_board() |>
    add_custom_unit("Division", "Commonwealth", "C4708", strength_of("m", 1, "Commonwealth"), trucks = c(0, 10, 0)) |>
    edit_unit("Division", headquarters = TRUE) |>
    add_custom_unit("Brigade", "Commonwealth", "C4708", strength_of("m", 6, "Commonwealth")) |>
    at_step("reorganization")
  over <- find_unit(game, "Division")
  game <- edit_unit(game, "Brigade", assigned_to = over, attached_to = over)
  journal <- script_with_row("Brigade", "Derna")
  orders <- script_detach(game, journal)
  expect_equal(orders, list(order_of("detach_unit", find_unit(game, "Brigade"))))
  apart <- carry_out(game, orders[[1]])
  expect_true(is.na(apart$case))
  expect_length(script_detach(apart$state, journal), 0)
  expect_true(is.na(join_hex(apart$state, journal, "Brigade", "C5419")))
  journal$script <- bind_rows(journal$script, mutate(journal$script, id = 99, unit = "Division"))
  expect_length(script_detach(game, journal), 0)
})

test_that("6.15: a unit slower than its formation is attached to it near the goal and not on the march", {
  game <- supply_board() |>
    add_custom_unit("Column", "Commonwealth", "C4131", strength_of("m", 1, "Commonwealth"), trucks = c(0, 1, 0)) |>
    edit_unit("Column", headquarters = TRUE) |>
    add_custom_unit("Walkers", "Commonwealth", "C4131", strength_of("m", 6, "Commonwealth")) |>
    at_step("reorganization")
  over <- find_unit(game, "Column")
  game <- edit_unit(game, "Walkers", assigned_to = over)
  expect_lt(unit_cpa(game, "Walkers"), unit_cpa(game, "Column"))
  expect_length(script_attach(game, script_with_row("Column", "Bardia")), 0)
  expect_length(script_attach(game, script_with_row("Column", "Sidi Barrani")), 1)
})

test_that("30.15, 30.21, 30.25: the ships of a row stay in port until its stage, sail to the target and bombard it", {
  journal <- script_with_row("Barham; Valiant")
  journal$script$action <- "bombard"
  journal$script$status <- "waiting"
  journal$script$index <- 100
  game <- supply_board()
  game$clock$turn <- 15
  game$clock$stage <- 1
  fleet <- which(game$ships$ship == "Valiant")
  game$ships <- game$ships[rep(fleet, 2), ]
  game$ships$ship <- c("Valiant", "Barham")
  game$ships$hex <- "Alexandria"
  game$ships$in_port <- 9
  game$units <- filter(game$units, .data$name == "none")
  game <- add_custom_unit(game, "Garrison", "Italian", "C4321", strength_of("s", 6, "Italian"))
  sailing <- at_step(game, "fleet")
  expect_length(unlist(map(1:10, \(i) script_fleet(sailing, journal, "commonwealth"))), 0)
  journal$script$status <- "open"
  journal$script$index <- script_stage(15, 1)
  orders <- script_fleet(sailing, journal, "commonwealth")
  expect_equal(orders[[1]], order_of("sail", "Barham", "C4321", sea_hexes = 100))
  for (order in orders) sailing <- carry_out(sailing, order)$state
  expect_equal(sailing$ships$hex, c("C4321", "C4321"))
  firing <- at_step(sailing, "barrage")
  orders <- script_orders(firing, journal, "bombard", "commonwealth")
  expect_length(orders, 2)
  fired <- reenact_bombard(firing, journal$script, "Valiant", journal)
  expect_equal(fired$ships$fired, c(TRUE, FALSE))
  expect_true(unit_of(fired, "Garrison")$pinned || get_mark(fired, find_unit(game, "Garrison"), "combat barrage loss") > 0)
  settle_script(journal, fired)
  expect_equal(journal$script$result, "fired")
  again <- reenact_bombard(fired, journal$script, "Valiant", journal)
  expect_equal(again, fired)
})

test_that("12.3: a barrage row for guns that only marched is not done", {
  journal <- script_with_row("Guns")
  journal$script$action <- "barrage"
  journal$script$stages <- 1
  journal$script$patience <- 0
  game <- supply_board() |> add_custom_unit("Guns", "Commonwealth", "C4131", strength_of("m", 6, "Commonwealth"))
  game$clock$stage <- 1
  journal$orders <- list(tibble(row = journal$script$id, action = "move_unit", result = "played"))
  settle_script(journal, game)
  expect_equal(journal$script$result, "not fired")
})

test_that("32.21: supply units come up until the attackers have ammunition for two assaults", {
  game <- supply_board() |>
    add_custom_unit("Attackers", "Commonwealth", "C4131", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0)) |>
    add_custom_unit("Marchers", "Commonwealth", "D3714", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0)) |>
    add_supply_unit("C4131", "commonwealth", name = "There", ammunition = 1, fuel = 60) |>
    add_supply_unit("D3518", "commonwealth", name = "Next", ammunition = 40, fuel = 60) |>
    with_points("There") |>
    with_points("Next") |>
    at_step("truck convoy")
  journal <- script_with_row("Attackers", "Bardia")
  journal$script$action <- "assault"
  journal$script <- bind_rows(journal$script, mutate(journal$script, id = 99, action = "move", unit = "Marchers"))
  expect_equal(abstract_need(game, find_unit(game, "Attackers"), "assault"), 1)
  goes <- \(game) tail(supply_follows(game, journal, "commonwealth")[[1]]$arguments[[2]], 1)
  expect_lt(hex_distance(goes(game), "C4131"), hex_distance("D3714", "C4131"))
  game$supplies$ammunition[match("There", game$supplies$holder)] <- 2
  expect_equal(goes(game), "D3714")
})

test_that("units that several rows send against different formations take the nearest one, and other rows are left alone", {
  game <- supply_board() |>
    add_custom_unit("Division", "Commonwealth", "C4420", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Behind", "Italian", "C4221", strength_of("m", 6, "Italian")) |>
    add_custom_unit("Beside", "Italian", "C4320", strength_of("m", 6, "Italian"))
  rows <- script_with_row("Division")$script
  rows <- bind_rows(mutate(rows, id = 1, action = "assault", target = "unit:Behind"), mutate(rows, id = 2, action = "assault", target = "unit:Beside"),
                    mutate(rows, id = 3), mutate(rows, id = 4, action = "assault", target = "Bardia"), mutate(rows, id = 5, action = "assault", target = "unit:Behind", unit = "Other"))
  expect_equal(nearest_target(game, rows)$id, 2:5)
  game$units$hex[match("Beside", game$units$name)] <- "B5925"
  expect_equal(nearest_target(game, rows)$id, c(1, 3, 4, 5))
  expect_equal(nearest_target(game, rows[3, ]), rows[3, ])
})

test_that("19.12: a unit that was detached for a goal of its own is not attached again in the same phase", {
  game <- supply_board() |>
    add_custom_unit("Division", "Commonwealth", "C4420", strength_of("b", 1, "Commonwealth"), category = "headquarters", trucks = c(0, 6, 0)) |>
    add_custom_unit("Brigade", "Commonwealth", "C4420", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0)) |>
    at_step("reorganization")
  game <- edit_unit(game, "Brigade", assigned_to = find_unit(game, "Division"))
  journal <- script_with_row("Division", "Bardia")
  journal$detached <- "Brigade"
  expect_length(script_attach(game, journal), 1)
  journal$script <- bind_rows(journal$script, mutate(journal$script, id = 99, unit = "Brigade", target = "Tobruk"))
  expect_length(script_attach(game, journal), 0)
})

test_that("32.16: a supply unit that can move leaves a formation that a standing one feeds, and stays where there is no other", {
  game <- supply_board() |>
    add_custom_unit("Fed", "Commonwealth", "D3714", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0)) |>
    add_custom_unit("Hungry", "Commonwealth", "C4320", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0)) |>
    add_supply_unit("D3714", "commonwealth", name = "Standing", ammunition = 40, fuel = 60) |>
    add_supply_unit("D3714", "commonwealth", name = "Mobile", ammunition = 40, fuel = 60) |>
    with_points("Mobile") |>
    at_step("truck convoy")
  journal <- script_with_row("Fed; Hungry", "Bardia")
  order <- supply_follows(game, journal, "commonwealth")[[1]]
  expect_equal(order$arguments[[1]], "Mobile")
  expect_lt(hex_distance(tail(order$arguments[[2]], 1), "C4320"), hex_distance("D3714", "C4320"))
  game$supplies$fuel[match("Standing", game$supplies$holder)] <- 0
  expect_length(supply_follows(game, journal, "commonwealth"), 0)
})

test_that("32.16, 32.23: a large formation that sets out on a long way within two stages sends one supply unit ahead when the others hold fuel for a forced march", {
  game <- supply_board() |>
    add_custom_unit("Column", "Commonwealth", "B4922", strength_of("m", 6, "Commonwealth"), trucks = c(0, 12, 0)) |>
    add_supply_unit("B4922", "commonwealth", name = "First", ammunition = 40, fuel = 60) |>
    add_supply_unit("B4922", "commonwealth", name = "Second", ammunition = 40, fuel = 40) |>
    with_points("First") |>
    with_points("Second") |>
    at_step("truck convoy")
  for (i in 1:4) {
    game <- add_custom_unit(game, paste("Part", i), "Commonwealth", "B4922", strength_of("m", 2, "Commonwealth"), trucks = c(0, 2, 0)) |>
      edit_unit(paste("Part", i), attached_to = find_unit(game, "Column"))
  }
  journal <- script_with_row("Column", "Msus")
  journal$script$status <- "waiting"
  journal$script$index <- script_stage(game$clock$turn, game$clock$stage) + 1
  order <- supply_ahead(game, journal, "commonwealth")[[1]]
  expect_equal(order$arguments[[1]], "First")
  expect_true(is.na(carry_out(game, order)$case))
  goal <- place_hex(journal, "Msus", game)
  expect_lt(hex_distance(tail(order$arguments[[2]], 1), goal), hex_distance("B4922", goal))
  poor <- game
  poor$supplies$fuel[match("Second", poor$supplies$holder)] <- 2 * fuel_to_move(game, find_unit(game, "Column")) - 1
  expect_length(supply_ahead(poor, journal, "commonwealth"), 0)
  journal$script$index <- journal$script$index + 1
  expect_length(supply_ahead(game, journal, "commonwealth"), 1)
  journal$script$index <- journal$script$index + 1
  expect_length(supply_ahead(game, journal, "commonwealth"), 0)
})

test_that("10.29, 32.16, 32.21: a supply unit sets out for a goal that the enemy holds, and the others keep the ammunition for an assault", {
  game <- supply_board() |>
    add_custom_unit("Column", "Commonwealth", "C4804", strength_of("m", 6, "Commonwealth"), trucks = c(0, 12, 0)) |>
    add_custom_unit("Garrison", "Axis", "B5925", strength_of("m", 6, "Italian")) |>
    add_supply_unit("C4804", "commonwealth", name = "First", ammunition = 40, fuel = 60) |>
    add_supply_unit("C4804", "commonwealth", name = "Second", ammunition = 40, fuel = 60) |>
    with_points("First") |>
    with_points("Second") |>
    at_step("truck convoy")
  for (i in 1:4) {
    game <- add_custom_unit(game, paste("Part", i), "Commonwealth", "C4804", strength_of("m", 2, "Commonwealth"), trucks = c(0, 2, 0)) |>
      edit_unit(paste("Part", i), attached_to = find_unit(game, "Column"))
  }
  journal <- script_with_row("Column", "B5925")
  journal$script$status <- "waiting"
  journal$script$index <- script_stage(game$clock$turn, game$clock$stage) + 1
  order <- supply_ahead(game, journal, "commonwealth")[[1]]
  expect_true(is.na(carry_out(game, order)$case))
  expect_lt(hex_distance(tail(order$arguments[[2]], 1), "B5925"), hex_distance("C4804", "B5925"))
  journal$script <- bind_rows(journal$script, mutate(journal$script, id = max(.data$id) + 1, action = "assault", target = "C4801", index = script_stage(game$clock$turn, game$clock$stage)))
  expect_length(supply_ahead(game, journal, "commonwealth"), 1)
  due <- journal$script$index
  journal$script$index <- max(due)
  expect_length(supply_ahead(game, journal, "commonwealth"), 0)
  near <- journal$script$target
  journal$script$target <- "B5925"
  expect_length(supply_ahead(game, journal, "commonwealth"), 1)
  journal$script <- mutate(journal$script, index = due, target = near)
  game$supplies$ammunition <- abstract_need(game, find_unit(game, "Column"), "assault") - 1
  expect_length(supply_ahead(game, journal, "commonwealth"), 0)
})

test_that("32.16: a supply unit that went ahead of a formation waits for it, goes after it and is not called to others", {
  game <- supply_board() |>
    add_custom_unit("Column", "Commonwealth", "C4804", strength_of("m", 6, "Commonwealth"), trucks = c(0, 12, 0)) |>
    add_custom_unit("Others", "Commonwealth", "C4707", strength_of("m", 6, "Commonwealth"), trucks = c(0, 12, 0)) |>
    add_supply_unit("B5031", "commonwealth", name = "First", ammunition = 40, fuel = 30) |>
    with_points("First") |>
    at_step("truck convoy")
  journal <- script_with_row("Column", "B5925")
  journal$script <- bind_rows(journal$script, mutate(journal$script, id = max(.data$id) + 1, unit = "Others", target = "C4320"))
  expect_equal(supply_follows(game, journal, "commonwealth")[[1]]$arguments[[1]], "First")
  journal$sent <- c(First = journal$script$id[1])
  expect_length(supply_follows(game, journal, "commonwealth"), 0)
  passed <- edit_unit(game, "Column", hex = "B5824")
  order <- supply_follows(passed, journal, "commonwealth")[[1]]
  expect_equal(order$arguments[[1]], "First")
  expect_lt(hex_distance(tail(order$arguments[[2]], 1), "B5824"), hex_distance("B5031", "B5824"))
  journal$script$status[1] <- "done"
  expect_equal(nrow(sent_supply(game, journal, supply_units(game, "commonwealth"))), 0)
})

test_that("32.13: a supply unit near the enemy stops beside a unit of its own side, or in the hex farthest from the enemy", {
  board <- supply_board() |>
    add_supply_unit("C4708", "commonwealth", name = "Lone", ammunition = 40, fuel = 60) |>
    with_points("Lone") |>
    at_step("truck convoy")
  stop_at <- function(game) {
    order <- drive_supply(game, filter(supply_units(game, "commonwealth"), .data$name == "Lone"), "B5130", character(), minefields_for(game, "commonwealth"))
    tail(order$arguments[[2]], 1)
  }
  goal <- stop_at(board)
  expect_lte(hex_distance(goal, "B5130"), 2)
  threat <- setdiff(hex_ring(goal, 4), hex_ring(goal, 3))[1]
  risky <- add_custom_unit(board, "Raider", "Axis", threat, strength_of("m", 1, "Italian"))
  expect_gt(hex_distance(stop_at(risky), threat), 5)
  guarded <- add_custom_unit(risky, "Escort", "Commonwealth", goal, strength_of("m", 1, "Commonwealth"))
  expect_equal(stop_at(guarded), goal)
})

test_that("32.24, 32.33: a supply unit does not go along while a unit of the row that moves later draws its fuel there", {
  game <- supply_board() |>
    add_custom_unit("Leader", "Commonwealth", "C4804", strength_of("m", 2, "Commonwealth"), trucks = c(0, 2, 0)) |>
    add_custom_unit("Rear", "Commonwealth", "C4805", strength_of("m", 2, "Commonwealth"), trucks = c(0, 2, 0)) |>
    add_supply_unit("C4804", "commonwealth", name = "First", ammunition = 40, fuel = 60) |>
    with_points("First") |>
    at_step("movement")
  path <- drive_round(game, filter(supply_units(game, "commonwealth"), .data$name == "First"), "C3804", character(), minefields_for(game, "commonwealth"))$arguments[[2]]
  id <- find_unit(game, "Leader")
  away <- game
  away$units$hex[match(id, away$units$unit_id)] <- tail(path, 1)
  goes <- function(unit) {
    journal <- script_with_row(unit, "C3804")
    done <- supply_comes(away, journal$script[1, ], "Leader", id, path, journal)
    done$supplies$hex[match("First", done$supplies$holder)]
  }
  expect_equal(goes("Leader"), tail(path, 1))
  expect_equal(goes("Leader; Rear"), "C4804")
  expect_equal(goes("Rear; Leader"), tail(path, 1))
})

test_that("29.6, 32.16: a supply unit closes up when the script has a storm for the next stage that cuts the reach of the units", {
  game <- supply_board() |>
    add_custom_unit("Brigade", "Commonwealth", "C3830", strength_of("m", 3, "Commonwealth")) |>
    add_supply_unit("C3631", "commonwealth", name = "Near", ammunition = 40, fuel = 40) |>
    with_points("Near") |>
    at_step("truck convoy")
  game$weather <- list(kind = "normal", sections = LETTERS[1:5])
  journal <- script_with_row("Brigade", "Sidi Barrani")
  expect_length(supply_follows(game, journal, "commonwealth"), 0)
  storm <- mutate(journal$script, id = 900, action = "weather", unit = NA, outcome = "sandstorm", status = "waiting", index = script_stage(game$clock$turn, game$clock$stage) + 1)
  journal$script <- bind_rows(journal$script, storm)
  expect_equal(weather_ahead(game, journal)$weather$kind, "sandstorm")
  order <- supply_follows(game, journal, "commonwealth")[[1]]
  expect_equal(order$arguments[[1]], "Near")
  journal$script$index[2] <- journal$script$index[2] + 1
  expect_length(supply_follows(game, journal, "commonwealth"), 0)
})

test_that("32.16: a supply unit sets out for a large formation four stages before its long march", {
  game <- supply_board() |>
    add_custom_unit("Column", "Commonwealth", "B4922", strength_of("m", 6, "Commonwealth"), trucks = c(0, 12, 0)) |>
    add_supply_unit("C4803", "commonwealth", name = "Rear", ammunition = 40, fuel = 60) |>
    with_points("Rear") |>
    at_step("truck convoy")
  for (i in 1:4) {
    game <- add_custom_unit(game, paste("Part", i), "Commonwealth", "B4922", strength_of("m", 2, "Commonwealth"), trucks = c(0, 2, 0)) |>
      edit_unit(paste("Part", i), attached_to = find_unit(game, "Column"))
  }
  journal <- script_with_row("Column", "Msus")
  journal$script$status <- "waiting"
  journal$script$index <- script_stage(game$clock$turn, game$clock$stage) + 4
  order <- supply_follows(game, journal, "commonwealth")[[1]]
  expect_equal(order$arguments[[1]], "Rear")
  expect_lt(hex_distance(tail(order$arguments[[2]], 1), "B4922"), hex_distance("C4803", "B4922"))
  journal$script$index <- journal$script$index + 1
  expect_length(supply_follows(game, journal, "commonwealth"), 0)
})

test_that("15.34: an assault row keeps vehicles from a hex below an escarpment, and infantry on foot may stand there", {
  game <- supply_board() |>
    add_custom_unit("Column", "Italian", "A2628", strength_of("m", 6, "Italian")) |>
    add_custom_unit("Tanks", "Commonwealth", "A2528", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Foot", "Commonwealth", "A2528", strength_of("m", 6, "Commonwealth"))
  hexes <- hex_neighbours("A2628")
  closed <- hexes[no_attack_from(game, find_unit(game, "Tanks"), hexes, "A2628")]
  expect_setequal(closed, hexes[map_lgl(hexes, \(hex) assault_barred(hex_terrain(game$map, "A2628"), hexside(game$map, hex, "A2628")$feature, TRUE, hex_terrain(game$map, hex)))])
  expect_true("A2528" %in% closed)
  expect_false(any(no_attack_from(game, find_unit(game, "Foot"), hexes, "A2628")))
  expect_false(any(no_attack_from(game, find_unit(game, "Tanks"), hexes, "A2529")))
})

test_that("32.21: a unit without ammunition in reach stays out of an assault, and the others attack", {
  game <- supply_board() |>
    add_custom_unit("Column", "Italian", "C2020", strength_of("m", 1, "Italian")) |>
    add_custom_unit("Fed", "Commonwealth", "C2021", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Bare", "Commonwealth", "C2019", strength_of("m", 6, "Commonwealth")) |>
    at_step("assault")
  journal <- script_with_row("Fed; Bare", "unit:Column")
  journal$script$action <- "assault"
  journal$script$outcome <- "held"
  journal$dice <- "live"
  game <- set_mark(game, find_unit(game, "Fed"), "starting ammunition", 20, "game")
  reenact_assault(game, journal$script, journal)
  played <- bind_rows(journal$orders)
  expect_equal(played$result, "played")
  expect_equal(played$unit, "Fed")
})

test_that("32.21: a few points do not attack alone when the units beside them have no ammunition in reach", {
  game <- supply_board() |>
    add_custom_unit("Column", "Italian", "C2020", strength_of("m", 11, "Italian")) |>
    add_custom_unit("Fed", "Commonwealth", "C2021", strength_of("m", 1, "Commonwealth")) |>
    add_custom_unit("Bare", "Commonwealth", "C2019", strength_of("m", 6, "Commonwealth")) |>
    at_step("assault")
  journal <- script_with_row("Fed; Bare", "unit:Column")
  journal$script$action <- "assault"
  journal$script$outcome <- "held"
  journal$dice <- "live"
  game <- set_mark(game, find_unit(game, "Fed"), "starting ammunition", 20, "game")
  after <- reenact_assault(game, journal$script, journal)
  expect_equal(bind_rows(journal$orders)$result, "no order")
  expect_equal(unit_of(after, "Fed")$active, TRUE)
  expect_equal(journal$script$attempts, 1)
  game <- edit_unit(game, "Bare", hex = "C2321")
  reenact_assault(game, journal$script, journal)
  expect_equal(bind_rows(journal$orders)$result, c("no order", "played"))
})

test_that("32.16, 32.24: the units that set out together count together, and a part counts without the formation that stays", {
  game <- supply_board() |>
    add_custom_unit("Division", "Commonwealth", "C4708", category = "headquarters") |>
    add_custom_unit("Brigade", "Commonwealth", "C4708", category = "headquarters") |>
    add_custom_unit("Tanks", "Commonwealth", "C4707", strength_of("Matilda Mk.II", 4))
  for (i in 1:4) game <- add_custom_unit(game, paste("Part", i), "Commonwealth", "C4708", strength_of("m", 6, "Commonwealth"))
  for (i in 5:8) game <- add_custom_unit(game, paste("Part", i), "Commonwealth", "C4708", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0))
  game <- edit_unit(game, "Brigade", attached_to = find_unit(game, "Division"))
  for (i in 1:4) game <- edit_unit(game, paste("Part", i), attached_to = find_unit(game, "Brigade"))
  for (i in 5:8) game <- edit_unit(game, paste("Part", i), attached_to = find_unit(game, "Division"))
  journal <- script_with_row("Brigade; Part 1; Part 2; Part 3; Part 4", "Benghazi")
  journal$script$status <- "waiting"
  journal$script$index <- script_stage(game$clock$turn, game$clock$stage) + 1
  alone <- long_marches(game, journal, "commonwealth", 2)
  expect_equal(alone$id, find_unit(game, "Brigade"))
  expect_equal(alone$need, 2 * fuel_to_move(game, find_unit(game, "Brigade"), ride = TRUE))
  journal$script <- bind_rows(journal$script, mutate(journal$script, id = 900, unit = "Tanks"))
  both <- long_marches(game, journal, "commonwealth", 2)
  expect_equal(both$need[both$row == alone$row], alone$need + 2 * fuel_to_move(game, find_unit(game, "Tanks"), ride = TRUE))
})

test_that("17.5: a formation that gives itself up later in the stage is not assaulted before", {
  game <- supply_board() |>
    add_custom_unit("Column", "Italian", "C2020", strength_of("m", 1, "Italian")) |>
    add_custom_unit("Fed", "Commonwealth", "C2021", strength_of("m", 6, "Commonwealth")) |>
    at_step("assault")
  game <- set_mark(game, find_unit(game, "Fed"), "starting ammunition", 20, "game")
  game$clock$player_a <- "commonwealth"
  journal <- script_with_row("Fed", "unit:Column")
  journal$dice <- "live"
  line <- mutate(journal$script, action = "assault", outcome = "held")
  journal$script <- bind_rows(line, mutate(line, id = 900, action = "surrender", side = "axis", unit = "Column", target = NA))
  expect_identical(reenact_assault(game, line, journal), game)
  expect_equal(bind_rows(journal$orders)$result, "no order")
  game$clock$player_a <- "axis"
  expect_false(gives_up(game, journal, line))
})

test_that("32.33: a large formation that was brought a supply unit earlier in the phase does not draw a second one from another", {
  sent <- \(game, journal) tail(supply_follows(game, journal, "commonwealth")[[1]]$arguments[[2]], 1)
  game <- supply_board() |>
    add_custom_unit("Served", "Commonwealth", "C3830", strength_of("m", 6, "Commonwealth"), trucks = c(0, 12, 0)) |>
    add_custom_unit("Waiting", "Commonwealth", "C4027", strength_of("m", 6, "Commonwealth"), trucks = c(0, 12, 0)) |>
    add_supply_unit("C3830", "commonwealth", name = "Arrived", ammunition = 40, fuel = 60) |>
    add_supply_unit("C4029", "commonwealth", name = "Next", ammunition = 40, fuel = 60) |>
    with_points("Arrived") |>
    with_points("Next") |>
    at_step("truck convoy")
  for (place in c("Served", "Waiting")) {
    for (i in 1:4) {
      name <- paste(place, i)
      game <- add_custom_unit(game, name, "Commonwealth", unit_of(game, place)$hex, strength_of("m", 2, "Commonwealth"), trucks = c(0, 2, 0)) |>
        edit_unit(name, attached_to = find_unit(game, place))
    }
  }
  game <- set_mark(game, "Arrived", "moved in", 2)
  expect_gte(fuel_to_move(game, find_unit(game, "Served")), 4)
  expect_equal(sent(game, script_with_row("Served; Waiting", "Bardia")), "C4027")
})

test_that("6.21, 8.17: a formation that is due goes over its allowance when that brings it to its place, and pays in cohesion", {
  game <- supply_board() |>
    add_custom_unit("Column", "Commonwealth", "C4131", strength_of("m", 1, "Commonwealth"), trucks = c(0, 1, 0)) |>
    add_supply_unit("C4131", "commonwealth", name = "There", ammunition = 40, fuel = 60) |>
    at_step("movement")
  id <- find_unit(game, "Column")
  reach <- legal_moves(game, id, budget = unit_cpa(game, id) + 6)
  goal <- reach$hex[reach$cp > unit_cpa(game, id) + 3 & !reach$hex %in% legal_moves(game, id)$hex][1]
  journal <- script_with_row("Column")
  line <- mutate(journal$script, index = script_stage(game$clock$turn, game$clock$stage), stages = 1, within = 0)
  way <- way_towards(game, id, goal)
  expect_false(tail(way$path, 1) == goal)
  forced <- forced_march(game, line, id, goal, way, TRUE)
  expect_equal(tail(forced$path, 1), goal)
  expect_equal(forced_march(game, mutate(line, stages = 3), id, goal, way, TRUE), way)
  expect_equal(forced_march(edit_unit(game, "Column", cohesion = -15), line, id, goal, way, TRUE), way)
  gone <- carry_out(game, order_of("move_unit", id, forced$path, off_road = forced$off_road))
  expect_true(is.na(gone$case))
  expect_lt(unit_of(gone$state, id)$cohesion, 0)
})

test_that("10.29: a brigade beside a town that only lorries of the enemy hold goes round it, captures them and enters", {
  game <- supply_board()
  game$units <- filter(game$units, .data$hex != "A4827")
  game <- game |>
    add_custom_unit("Brigade", "Commonwealth", "A4828", strength_of("m", 10, "Commonwealth"), stacking = 2, trucks = c(0, 10, 0)) |>
    add_custom_unit("Lorries", "Italian", "A4827", category = "truck", trucks = c(0, 20, 0)) |>
    add_supply_unit("A4828", "commonwealth", name = "There", ammunition = 40, fuel = 60) |>
    at_step("movement")
  id <- find_unit(game, "Brigade")
  expect_equal(carry_out(game, order_of("move_unit", id, c("A4828", "A4827")))$case, "8.13")
  journal <- script_with_row("Brigade", "Benghazi")
  journal$script$within <- 0
  entered <- reenact_move(game, journal$script, "Brigade", journal)
  expect_equal(unit_of(entered, id)$hex, "A4827")
  expect_false(entered$units$active[match("Lorries", entered$units$name)])
  guarded <- add_custom_unit(game, "Garrison", "Italian", "A4827", strength_of("s", 6, "Italian"))
  expect_length(past_helpless(guarded, id, "A4827"), 0)
})

test_that("8.17: a unit that has marched too far stays out of an assault, which the others carry out", {
  game <- supply_board()
  game$units <- filter(game$units, .data$hex != "C4321")
  game <- game |>
    add_custom_unit("Fresh", "Commonwealth", "C4420", strength_of("m", 6, "Commonwealth"), stacking = 2) |>
    add_custom_unit("Tired", "Commonwealth", "C4420", strength_of("m", 6, "Commonwealth"), stacking = 1) |>
    add_custom_unit("Garrison", "Italian", "C4321", strength_of("s", 6, "Italian")) |>
    add_supply_unit("C4420", "commonwealth", name = "There", ammunition = 40, fuel = 60) |>
    at_step("assault")
  game <- edit_unit(game, "Tired", cp_spent = 14)
  both <- find_unit(game, c("Fresh", "Tired"))
  expect_equal(carry_out(game, order_of("close_assault", both, "C4321"))$case, "8.17")
  journal <- script_with_row("Fresh; Tired")
  journal$script$action <- "assault"
  journal$script$outcome <- "held"
  set.seed(1)
  reenact_assault(game, journal$script, journal)
  played <- bind_rows(journal$orders)
  expect_equal(played$unit, "Fresh")
  expect_equal(played$result, "played")
})

test_that("9.31, 9.33: marches come before approaches, the longest first", {
  game <- supply_board() |>
    add_custom_unit("Near", "Commonwealth", "C4131", strength_of("m", 1, "Commonwealth")) |>
    add_custom_unit("Far", "Commonwealth", "E1829", strength_of("m", 1, "Commonwealth"))
  journal <- script_with_row("Near")
  rows <- bind_rows(mutate(journal$script, id = 97, action = "assault"), mutate(journal$script, id = 98), mutate(journal$script, id = 99, unit = "Far"))
  expect_equal(marching_order(game, journal, rows)$id, c(99, 98, 97))
})

test_that("8.17, 32.13, 32.16, 20.42: units without room beside a place clear the unguarded supply units that feed it, and take them", {
  game <- supply_board()
  game$units <- filter(game$units, .data$hex != "C4419")
  game$supplies <- filter(game$supplies, .data$hex != "C4419")
  game <- game |>
    add_custom_unit("Division", "Commonwealth", "C4420", strength_of("m", 6, "Commonwealth"), stacking = 5) |>
    edit_unit("Division", headquarters = TRUE) |>
    add_custom_unit("Battalion", "Commonwealth", "C4520", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Points", "Italian", "C4419", strength_of("s", 1, "Italian"), category = "replacement", stacking = 0) |>
    add_supply_unit("C4419", "axis", name = "Dump", ammunition = 40, fuel = 50) |>
    add_supply_unit("C4520", "commonwealth", name = "There", ammunition = 40, fuel = 60)
  game <- edit_unit(game, "Battalion", assigned_to = find_unit(game, "Division"))
  journal <- script_with_row("Division")
  line <- mutate(journal$script, action = "assault")
  expect_equal(beside_store(game, line, "C4321", TRUE), "Battalion")
  expect_length(beside_store(game, line, "C4321", FALSE), 0)
  set.seed(1)
  cleared <- reenact_store(at_step(game, "assault"), line, "Battalion", journal)
  expect_false("C4419" %in% cleared$units$hex[cleared$units$active])
  expect_equal(beside_store(cleared, line, "C4321", FALSE), "Battalion")
  taken <- reenact_store(at_step(cleared, "movement"), line, "Battalion", journal)
  expect_equal(unit_of(taken, "Battalion")$hex, "C4419")
  expect_equal(taken$supplies$side[match("Dump", taken$supplies$holder)], "commonwealth")
  guarded <- add_custom_unit(game, "Garrison", "Italian", "C4419", strength_of("s", 6, "Italian"))
  expect_length(beside_store(guarded, line, "C4321", TRUE), 0)
})

test_that("a march to a place that the enemy has taken ends", {
  journal <- script_with_row("Late", "Tobruk")
  journal$script <- bind_rows(mutate(journal$script, side = "axis", stages = 20, patience = 9),
                              mutate(journal$script, id = 99, action = "assault", unit = "Winners", status = "done", closed = 2))
  game <- supply_board() |> add_custom_unit("Late", "Italian", "C4704", strength_of("s", 1, "Italian"))
  settle_script(journal, game)
  expect_equal(journal$script$status[1], "failed")
  expect_match(journal$script$result[1], "the place fell")
})

test_that("8.97: the battalions of a formation that stays lend their truck points to one that marches on from their hex", {
  game <- supply_board() |>
    add_custom_unit("Marching", "Commonwealth", "C4708", strength_of("m", 6, "Commonwealth"), trucks = c(0, 5, 0)) |>
    add_custom_unit("Division", "Commonwealth", "C4708", category = "headquarters") |>
    add_custom_unit("Staying", "Commonwealth", "C4708", strength_of("m", 6, "Commonwealth"), trucks = c(0, 12, 0)) |>
    at_step("reorganization")
  game <- edit_unit(game, "Staying", attached_to = find_unit(game, "Division"))
  journal <- script_with_row("Marching", "Benghazi")
  for (order in script_trucks(game, journal)) game <- carry_out(game, order)$state
  # 21.0: six carry it, and one more goes along for each two hexes of the way, as far as the others can lend them.
  expect_equal(ceiling(hex_distance("C4708", hexes_of("Benghazi")[1]) / 2), 24)
  expect_equal(unit_of(game, "Marching")$medium, 17)
  expect_equal(unit_of(game, "Staying")$medium, 0)
})

test_that("8.97, 21.0: the truck points lent for breakdown grow with the way: eleven for the 21 hexes to Mechili", {
  game <- supply_board() |>
    add_custom_unit("Marching", "Commonwealth", "C4708", strength_of("m", 6, "Commonwealth"), trucks = c(0, 5, 0)) |>
    add_custom_unit("Division", "Commonwealth", "C4708", category = "headquarters") |>
    add_custom_unit("Staying", "Commonwealth", "C4708", strength_of("m", 6, "Commonwealth"), trucks = c(0, 16, 0)) |>
    at_step("reorganization")
  game <- edit_unit(game, "Staying", attached_to = find_unit(game, "Division"))
  journal <- script_with_row("Marching", "Mechili")
  for (order in script_trucks(game, journal)) game <- carry_out(game, order)$state
  expect_equal(unit_of(game, "Marching")$medium, 17)
  expect_equal(unit_of(game, "Staying")$medium, 4)
})

test_that("32.14, 32.32: a supply unit without fuel beside a full store hands its motorization points to a truck unit, which takes them there", {
  game <- supply_board() |>
    add_supply_unit("E2123", "commonwealth", name = "Empty", ammunition = 40, fuel = 0)
  for (i in 1:3) game <- add_supply_unit(game, "E2122", "commonwealth", name = paste("Store", i), ammunition = 40, fuel = 60)
  game <- game |>
    with_points("Empty") |>
    add_custom_unit("Lorries", "Commonwealth", "E1829", category = "truck", trucks = c(0, 1, 0))
  expect_length(supply_lends(game, "commonwealth"), 0)
  journal <- script_with_row("Nobody")
  journal$fetch <- tibble(unit_id = integer(), lack = numeric())
  sent <- carry_out(at_step(game, "truck convoy"), script_convoys(at_step(game, "truck convoy"), journal)[[1]])$state
  expect_equal(unit_of(sent, "Lorries")$hex, "E2123")
  orders <- supply_lends(at_step(sent, "reorganization"), "commonwealth")
  lent <- carry_out(at_step(sent, "reorganization"), orders[[1]])
  expect_true(is.na(lent$case))
  expect_equal(unit_of(lent$state, "Lorries")$medium, 31)
  expect_equal(get_mark(lent$state, "Empty", "motorization"), 0)
  expect_length(supply_trucks(lent$state, "commonwealth"), 0)
  room <- game
  room$supplies$hex[match("Store 3", room$supplies$holder)] <- "E1829"
  expect_equal(nrow(supply_stranded(room, "commonwealth")), 0)
})

test_that("a unit that has marched off on a row of its own is not called back by an older row of its formation", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Division", "Commonwealth", "C4221", strength_of("m", 3, "Commonwealth"), trucks = c(0, 10, 0)) |>
    add_custom_unit("Brigade", "Commonwealth", "C4708", strength_of("m", 3, "Commonwealth"), trucks = c(0, 3, 0)) |>
    at_step("movement")
  game <- edit_unit(game, "Brigade", assigned_to = find_unit(game, "Division"))
  journal <- script_with_row("Division", "Bardia")
  now <- script_stage(game$clock$turn, game$clock$stage)
  own <- mutate(journal$script, id = 901, unit = "Brigade", target = "Tobruk", status = "done", index = now)
  journal$script <- bind_rows(mutate(journal$script, id = 900, index = now), own)
  called <- \(journal) map_chr(script_orders(game, journal, "move", "commonwealth"), \(order) order$arguments[[2]])
  expect_false("Brigade" %in% called(journal))
  journal$script$index[2] <- now - 1
  expect_true("Brigade" %in% called(journal))
})

test_that("19.12: a unit that sets out does not join a headquarters whose own row still waits", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Division", "Commonwealth", "C4221", category = "headquarters", trucks = c(0, 10, 0)) |>
    add_custom_unit("Brigade", "Commonwealth", "C4221", strength_of("m", 3, "Commonwealth"), trucks = c(0, 3, 0)) |>
    at_step("reorganization")
  game <- edit_unit(game, "Division", headquarters = TRUE)
  game <- edit_unit(game, "Brigade", assigned_to = find_unit(game, "Division"))
  journal <- script_with_row("Brigade", "Bardia")
  now <- script_stage(game$clock$turn, game$clock$stage)
  journal$script <- bind_rows(mutate(journal$script, id = 900, index = now), mutate(journal$script, id = 901, unit = "Division", status = "waiting", index = now, requires = "900"))
  expect_length(script_attach(game, journal), 0)
  journal$script$status[2] <- "open"
  expect_length(script_attach(game, journal), 1)
})

test_that("9.31: a scripted unit does not join its headquarters where the hex has no room for both", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Brigade", "Commonwealth", "E2122", strength_of("m", 1, "Commonwealth"), trucks = c(0, 10, 0)) |>
    edit_unit("Brigade", headquarters = TRUE) |>
    at_step("reorganization")
  for (name in c("With", "Guns 1", "Guns 2")) game <- add_custom_unit(game, name, "Commonwealth", "E2122", strength_of("m", 6, "Commonwealth"))
  game <- game |> edit_unit("Brigade", stacking = 4, category = "headquarters") |> edit_unit("With", assigned_to = find_unit(game, "Brigade"))
  game$strength <- filter(game$strength, .data$unit_id != find_unit(game, "Brigade"))
  journal <- script_with_row("Brigade; With", "E2122")
  expect_length(script_attach(game, journal), 1)
  full <- add_custom_unit(game, "Guns 3", "Commonwealth", "E2122", strength_of("m", 6, "Commonwealth"))
  expect_true(stack_ok(full, "E2122"))
  expect_length(script_attach(full, journal), 0)
})

test_that("a row that finishes off a formation is done at once when the formation is out of play", {
  state <- reenact_game(stages = 0)$run$game
  journal <- script_with_row("7th Armored Div HQ", "unit:Maletti Div HQ")
  journal$script$action <- "assault"
  journal$script$status <- "waiting"
  journal$script$index <- 0
  open_rows(journal, state)
  expect_equal(journal$script$status, "open")
  gone <- state
  gone$units$active[match("Maletti Div HQ", gone$units$name)] <- FALSE
  settle_script(journal, gone)
  expect_equal(c(journal$script$status, journal$script$result), c("done", "destroyed"))
  journal$script$status <- "waiting"
  open_rows(journal, gone)
  expect_equal(journal$script$status, "done")
})

test_that("32.33: in a pause between two operations supply units close up on the formation that marches next", {
  journal <- script_with_row("7th Armored Div HQ")
  state <- advance_to(reenact_game(stages = 0)$run$game, "truck convoy", "commonwealth")
  journal$script$status <- "waiting"
  journal$script$index <- 6
  journal$script$turn <- 2
  expect_length(supply_follows(state, journal, "commonwealth"), 0)
  expect_gt(length(supply_follows(state, journal, "commonwealth", ahead = 8)), 0)
})

test_that("the search for dice rates a garrison driven out above any loss, and a destroyed one above both", {
  found <- \(class, lost) list(class = class, attacker_lost = 0, attacker_toe = 20, defender_lost = lost, defender_toe = 40)
  expect_gt(outcome_score(found("taken", 2), "destroyed"), outcome_score(found("held", 30), "destroyed"))
  expect_gt(outcome_score(found("destroyed", 40), "destroyed"), outcome_score(found("taken", 30), "destroyed"))
  expect_gt(outcome_score(found("held", 0), "held"), outcome_score(found("taken", 0), "held"))
})

test_that("17.5, 17.52: units of a surrender row give themselves up to an enemy unit beside them once the assault has been made", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Column", "Italian", "A2629", strength_of("s", 6, "Italian")) |>
    add_custom_unit("Beside it", "Italian", "A2629", strength_of("s", 6, "Italian")) |>
    add_custom_unit("Force", "Commonwealth", "A2529", strength_of("m", 6, "Commonwealth")) |>
    at_step("movement")
  game$clock$player_a <- "axis"
  journal <- reenactment_journal(history_script(continued = TRUE), "scripted")
  journal$script <- filter(journal$script, .data$id %in% c(60, 82))
  journal$script$index <- 0
  journal$script$unit <- c("Force", "Column")
  journal$script$target[1] <- "unit:Column"
  journal$script$status <- c("open", "waiting")
  expect_length(script_surrenders(game, journal, "axis"), 0)
  journal$script$attempts[1] <- 1
  orders <- history_player(journal = journal)(game, "move_unit", "axis")
  expect_length(orders, 1)
  done <- carry_out(game, orders[[1]])
  expect_true(is.na(done$case))
  expect_length(in_play(done$state, c("Column", "Beside it")), 0)
  settle_script(journal, done$state)
  expect_equal(journal$script$status, c("done", "done"))
  away <- game
  away$units$hex[match("Force", away$units$name)] <- "A2229"
  journal$script$status <- c("open", "open")
  journal$asked <- character()
  expect_length(script_surrenders(away, journal, "axis"), 0)
})

test_that("32.16, 32.33: a supply unit in the hex beside the units that draw on it is not sent to a large formation far off", {
  game <- supply_board() |>
    add_custom_unit("Guns", "Commonwealth", "C4132", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0)) |>
    add_custom_unit("Far", "Commonwealth", "C3428", strength_of("m", 6, "Commonwealth"), trucks = c(0, 12, 0)) |>
    add_supply_unit("C4131", "commonwealth", name = "Beside", ammunition = 40, fuel = 60) |>
    with_points("Beside") |>
    at_step("truck convoy")
  for (i in 1:4) {
    game <- add_custom_unit(game, paste("Far", i), "Commonwealth", "C3428", strength_of("m", 2, "Commonwealth"), trucks = c(0, 2, 0)) |>
      edit_unit(paste("Far", i), attached_to = find_unit(game, "Far"))
  }
  expect_gte(fuel_to_move(game, find_unit(game, "Far")), 4)
  expect_length(supply_follows(game, script_with_row("Guns; Far", "Bardia"), "commonwealth"), 0)
  expect_length(supply_follows(game, script_with_row("Far", "Bardia"), "commonwealth"), 1)
})

test_that("8.3, 10.2: a formation shut in by enemy zones of control steps back to go round them", {
  game <- supply_board() |>
    add_custom_unit("Garrison", "Italian", "C4321", strength_of("m", 6, "Italian")) |>
    add_custom_unit("Second", "Italian", "C4320", strength_of("m", 6, "Italian")) |>
    add_custom_unit("Brigade", "Commonwealth", "C4420", strength_of("m", 6, "Commonwealth")) |>
    at_step("movement")
  brigade <- find_unit(game, "Brigade")
  zones <- controlled_hexes(game, "axis")
  expect_true("C4420" %in% zones)
  way <- way_towards(game, brigade, "C3926")
  expect_null(way$why)
  expect_false(way$path[2] %in% zones)
  expect_gte(hex_distance(tail(way$path, 1), "C3926"), hex_distance("C4420", "C3926"))
})

test_that("21.3: a breakdown roll leaves a unit the tanks that a source gives it, and stands where none is given", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("7th Royal Tank Regt", "Commonwealth", "C3923", strength_of("Matilda Mk.II", 6)) |>
    add_custom_unit("Other", "Commonwealth", "C2020", strength_of("Matilda Mk.II", 6)) |>
    edit_unit("7th Royal Tank Regt", bp = 30, bp_checked = 0) |>
    edit_unit("Other", bp = 30, bp_checked = 0) |>
    at_step("breakdown")
  game$clock$turn <- 14
  journal <- reenactment_journal(history_script(continued = TRUE), "scripted")
  reader <- dice_box$read
  on.exit(dice_box$read <- reader)
  left <- \(name, seed, journal) {
    dice_box$read <- dice_reader(journal)
    set.seed(seed)
    sum(strength_in(roll_breakdowns(game, find_unit(game, name)), find_unit(game, name))$toe)
  }
  live <- reenactment_journal(history_script(continued = TRUE), "live")
  expect_true(all(map_dbl(1:20, \(seed) left("7th Royal Tank Regt", seed, journal)) >= 5))
  expect_lt(min(map_dbl(1:20, \(seed) left("7th Royal Tank Regt", seed, live))), 5)
  expect_equal(map_dbl(1:20, \(seed) left("Other", seed, journal)), map_dbl(1:20, \(seed) left("Other", seed, live)))
  expect_true(all(bind_rows(journal$overrides)$chart[bind_rows(journal$overrides)$event == "breakdown, 7th Royal Tank Regt"] == "21.38"))
})

test_that("21.3: the armored cars that fought in a source keep a point through the breakdown rolls before it", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("11th Hussars", "Commonwealth", "C3923", strength_of("ll", 1, "Commonwealth"), category = "recce") |>
    edit_unit("11th Hussars", bp = 60, bp_checked = 0) |>
    at_step("breakdown")
  game$clock$turn <- 19
  reader <- dice_box$read
  on.exit(dice_box$read <- reader)
  left <- \(journal) map_dbl(1:40, \(seed) {
    dice_box$read <- dice_reader(journal)
    set.seed(seed)
    sum(strength_in(roll_breakdowns(game, find_unit(game, "11th Hussars")), find_unit(game, "11th Hussars"))$toe)
  })
  expect_equal(min(left(reenactment_journal(history_script(continued = TRUE), "live"))), 0)
  expect_equal(min(left(reenactment_journal(history_script(continued = TRUE), "scripted"))), 1)
})

test_that("17.5: the garrisons that surrendered in the sources have a surrender row after the assault on them", {
  script <- history_script(continued = TRUE)$orders
  given <- script[script$action == "surrender", ]
  expect_setequal(given$requires, c("29", "30", "34", "35", "45", "50", "60"))
  expect_true(all(script$action[match(given$requires, script$id)] == "assault"))
  expect_true(all(given$side == "axis" & !is.na(given$source)))
})

test_that("7.15: the holder of the initiative lets the side move first that the script names, and moves first itself elsewhere", {
  journal <- reenactment_journal(history_script(continued = TRUE), "scripted")
  player <- history_player(journal = journal)
  game <- game_new(example_map(), turn = 1, stage = 2, strict = FALSE) |>
    advance_to("declaration")
  game$clock[c("initiative", "turn", "stage")] <- list("axis", 1, 2)
  expect_length(player(game, "choose_player_a", "commonwealth"), 0)
  named <- carry_out(game, player(game, "choose_player_a", "axis")[[1]])$state
  expect_equal(named$clock$player_a, "commonwealth")
  expect_length(player(named, "choose_player_a", "axis"), 0)
  game$clock$stage <- 1
  expect_equal(carry_out(game, player(game, "choose_player_a", "axis")[[1]])$state$clock$player_a, "axis")
})

test_that("9.2: a formation does not stop in a hex that another is to reach in the stage, where it has another as near", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Passing", "Commonwealth", "C4131", strength_of("m", 1, "Commonwealth")) |>
    add_custom_unit("Going there", "Commonwealth", "C4128", strength_of("m", 1, "Commonwealth")) |>
    add_supply_unit("C4131", "commonwealth", name = "There", ammunition = 40, fuel = 60) |>
    at_step("movement")
  id <- find_unit(game, "Passing")
  first <- tail(way_towards(game, id, "C4021", within = 0)$path, 1)
  second <- tail(way_towards(game, id, "C4021", within = 0, leave = first)$path, 1)
  expect_false(second == first)
  expect_equal(tail(way_towards(game, id, first, within = 0, leave = first)$path, 1), first)
  journal <- script_with_row("Going there", "Sidi Barrani")
  journal$script$status <- "open"
  journal$script$within <- 0
  journal$script$index <- script_stage(game$clock$turn, game$clock$stage)
  journal$script$stages <- 1
  own <- mutate(journal$script, id = 98)
  expect_equal(due_goals(game, journal, own), place_hex(journal, "Sidi Barrani", game))
  expect_length(due_goals(game, journal, journal$script), 0)
  journal$script$stages <- 3
  expect_length(due_goals(game, journal, own), 0)
})

test_that("9.2: a formation that stands where another is sent leaves first", {
  game <- supply_board() |>
    add_custom_unit("There", "Commonwealth", "C4131", strength_of("m", 1, "Commonwealth")) |>
    add_custom_unit("Coming", "Commonwealth", "C4128", strength_of("m", 1, "Commonwealth"))
  journal <- script_with_row("Coming", "Sidi Barrani")
  rows <- bind_rows(mutate(journal$script, id = 98, within = 0), mutate(journal$script, id = 99, unit = "There", target = "Buq Buq", within = 0))
  expect_equal(marching_order(game, journal, rows)$id, c(99, 98))
  rows$unit[2] <- "Coming"
  expect_equal(marching_order(game, journal, rows)$id[1], 98)
})

test_that("an assault row is done when the place stands empty after the assault, also where the assault itself was held", {
  state <- reenact_game(stages = 0)$run$game
  journal <- script_with_row("7th Armored Div HQ", "Sidi Barrani")
  journal$script <- mutate(journal$script, action = "assault", status = "open", attempts = 1, result = "held")
  journal$script$index <- script_stage(state$clock$turn, state$clock$stage)
  hex <- place_hex(journal, "Sidi Barrani", state)
  garrison <- mutate(state$units, hex = if_else(.data$name == "Maletti Div HQ", .env$hex, .data$hex))
  held <- state
  held$units <- filter(garrison, .data$hex != .env$hex | .data$side == "commonwealth" | .data$name == "Maletti Div HQ")
  held$units$category[held$units$name == "Maletti Div HQ"] <- "infantry"
  settle_script(journal, held)
  expect_equal(journal$script$status, "open")
  empty <- held
  empty$units <- filter(empty$units, .data$hex != .env$hex | .data$side == "commonwealth")
  settle_script(journal, empty)
  expect_equal(c(journal$script$status, journal$script$result), c("done", "taken"))
})

test_that("10.29: a formation that takes the lorries in its way goes on in the same stage with the points it has left", {
  game <- supply_board()
  game$units <- filter(game$units, !.data$hex %in% c("A4827", "A4828"))
  game <- game |>
    add_custom_unit("Brigade", "Commonwealth", "C3823", strength_of("m", 10, "Commonwealth"), stacking = 2, trucks = c(0, 10, 0)) |>
    add_supply_unit("C3823", "commonwealth", name = "There", ammunition = 40, fuel = 60) |>
    at_step("movement")
  game <- add_custom_unit(game, "Lorries", "Italian", "C3922", category = "truck", trucks = c(0, 20, 0))
  id <- find_unit(game, "Brigade")
  journal <- script_with_row("Brigade", "Sollum")
  line <- mutate(journal$script, index = 1, stages = 3, within = 0)
  done <- reenact_move(game, line, "Brigade", journal)
  expect_false(find_unit(game, "Lorries") %in% active_units(done, "axis")$unit_id)
  expect_gte(length(journal$orders), 2)
  expect_equal(unit_of(done, id)$hex, place_hex(journal, "Sollum"))
  expect_true(all(bind_rows(journal$orders)$result == "played"))
  expect_true(road_opened(game, done, "C3923", "commonwealth"))
  expect_false(road_opened(done, done, "C3923", "commonwealth"))
})

test_that("8.96: a formation takes along the truck points for a unit that is to go on alone, and two more", {
  game <- supply_board() |>
    add_custom_unit("Division", "Commonwealth", "B4922", category = "headquarters", trucks = c(0, 1, 0)) |>
    add_custom_unit("Leaving", "Commonwealth", "B4922", strength_of("m", 3, "Commonwealth")) |>
    add_custom_unit("Column", "Commonwealth", "B4922", category = "truck", trucks = c(0, 20, 0)) |>
    at_step("organization")
  game <- edit_unit(game, "Leaving", attached_to = find_unit(game, "Division"))
  journal <- script_with_row("Leaving", "Msus")
  journal$script$status <- "waiting"
  journal$script$index <- script_stage(game$clock$turn, game$clock$stage) + 5
  expect_equal(parting_lack(game, journal, c("Division", "Column")), c(5, 0))
  carried <- edit_unit(game, "Leaving", medium = 3)
  expect_equal(parting_lack(carried, journal, "Division"), 0)
  journal$script$unit <- "Division; Leaving"
  expect_equal(parting_lack(game, journal, "Division"), 0)
  journal$script <- bind_rows(mutate(journal$script, id = 900, unit = "Leaving"), mutate(journal$script, id = 901, unit = "Division"))
  given <- \(journal) {
    orders <- keep(script_trucks(game, journal), \(order) order$action == "split_trucks" && order$arguments[[1]] == find_unit(game, "Division"))
    sum(map_dbl(orders, \(order) order$arguments[[3]][2]))
  }
  with <- given(journal)
  # The points it holds for them stay with it when a truck unit stands beside it.
  rich <- edit_unit(game, "Division", medium = 10) |>
    add_supply_unit("C4708", "commonwealth", name = "Standing", ammunition = 40, fuel = 60)
  back <- \(journal) sum(map_dbl(keep(script_trucks(rich, journal), \(order) any(unlist(order$arguments[[3]]) < 0)), \(order) order$arguments[[3]][2]))
  held <- back(journal)
  journal$script <- journal$script[2, ]
  expect_equal(with - given(journal), 5)
  expect_equal(held - back(journal), 5)
})

test_that("8.96, 8.97: a unit that leaves its formation takes the truck points it lacks from the headquarters, if the formation can spare them", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Division", "Commonwealth", "C4131", category = "headquarters", trucks = c(0, 1, 2)) |>
    add_custom_unit("Leaving", "Commonwealth", "C4131", strength_of("m", 3, "Commonwealth"))
  game$units$assigned_to[2] <- game$units$unit_id[1]
  movers <- tibble(name = "Leaving", unit_id = game$units$unit_id[2], hex = "C4131", short = 3)
  orders <- parting_trucks(game, movers)
  expect_equal(orders[[1]]$arguments[[3]], c(0, 1, 2))
  expect_equal(parting_trucks(edit_unit(game, "Division", heavy = 1), movers)[[1]]$arguments[[3]], c(0, 1, 1))
  after <- carry_out(at_step(game, "reorganization"), orders[[1]])
  expect_true(is.na(after$case))
  expect_lte(trucks_lacking(after$state, movers$unit_id), 0)
  expect_length(parting_trucks(edit_unit(game, "Division", heavy = 0), movers), 0)
  expect_length(parting_trucks(edit_unit(game, "Division", hex = "C4130"), movers), 0)
  expect_length(parting_trucks(edit_unit(game, "Leaving", assigned_to = 99999), movers), 0)
})

test_that("a row that waits for a march begins in the stage in which the march ends", {
  game <- supply_board() |>
    add_custom_unit("First", "Commonwealth", "C4131", strength_of("m", 1, "Commonwealth")) |>
    at_step("movement")
  journal <- script_with_row("First", "Sidi Barrani")
  row <- mutate(journal$script, id = 98, status = "open", within = 0, index = script_stage(game$clock$turn, game$clock$stage), requires = NA_character_)
  journal$script <- bind_rows(row, mutate(row, id = 99, target = "Buq Buq", status = "waiting", requires = "98"))
  away <- edit_unit(game, "First", hex = "C4128")
  settle_early(journal, away)
  expect_equal(journal$script$status, c("open", "waiting"))
  orders <- history_player(journal = journal)(game, "move_unit", "commonwealth")
  expect_equal(journal$script$status, c("done", "open"))
  expect_equal(orders[[1]]$arguments[[1]], 99)
  journal$script$status <- c("open", "waiting")
  journal$script$index[2] <- journal$script$index[1] + 1
  settle_early(journal, game)
  expect_equal(journal$script$status, c("open", "waiting"))
})

test_that("8.98, 9.33: a truck unit that cannot pay for the nearest hex on its way sets out for the next one", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Lorries", "Commonwealth", "E1930", category = "truck", trucks = c(0, 40, 0)) |>
    at_step("truck convoy")
  id <- find_unit(game, "Lorries")
  shut <- character()
  found <- reachable_hexes(game$map, "E1930", unit_cpa(game, id), shut, character(), step_movers(game, id), game$weather, minefields_for(game, "commonwealth"), cpa = unit_cpa(game, id))
  gap <- hex_distance(found$hex, rep("D3714", nrow(found)))
  nearest <- found$hex[order(gap, found$cp)][1]
  way <- convoy_way(game, id, "D3714", toward = TRUE)
  expect_equal(tail(way$path, 1), nearest)
  local_mocked_bindings(crowded_roads = function(state, id, path) if (nearest %in% path) setdiff(path, nearest) else character(), .package = "sandfront")
  round <- convoy_way(game, id, "D3714", toward = TRUE)
  expect_false(is.null(round))
  expect_false(tail(round$path, 1) == nearest)
})

test_that("9.33: truck units take the way by Alexandria when the road west of Cairo is full over many hexes", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Lorries", "Commonwealth", "E1931", category = "truck", trucks = c(0, 40, 0)) |>
    at_step("truck convoy")
  id <- find_unit(game, "Lorries")
  shut <- c("E1830", "E1829", "E1729")
  expect_true(any(shut %in% convoy_way(game, id, "D3714", toward = TRUE)$path))
  local_mocked_bindings(crowded_roads = function(state, id, path) intersect(path, shut), .package = "sandfront")
  way <- convoy_way(game, id, "D3714", toward = TRUE)
  expect_false(any(shut %in% way$path))
  expect_lt(hex_distance(tail(way$path, 1), "D3714"), hex_distance("E1931", "D3714"))
  expect_true(is.na(carry_out(game, order_of("move_unit", id, way$path, off_road = way$off_road))$case))
})

test_that("29.6: the weather rows of the script name a kind of weather and a source, one a stage", {
  orders <- history_script(continued = TRUE)$orders
  rows <- orders[orders$action == "weather", ]
  expect_true(all(rows$outcome %in% c("normal", "hot", "sandstorm", "rainstorm") & !is.na(rows$source)))
  expect_false(any(duplicated(script_stage(rows$turn, rows$stage))))
})

test_that("32.16, 32.24: a large formation keeps the fuel for its coming march beside it while it waits", {
  game <- supply_board() |>
    add_custom_unit("Division", "Commonwealth", "C4708", category = "headquarters", trucks = c(0, 30, 0)) |>
    at_step("truck convoy")
  id <- find_unit(game, "Division")
  for (name in paste("Part", 1:5)) {
    game <- add_custom_unit(game, name, "Commonwealth", "C4708", strength_of("m", 3, "Commonwealth"), trucks = c(0, 3, 0)) |>
      edit_unit(name, attached_to = id)
  }
  need <- 2 * fuel_to_move(game, id)
  expect_gte(need, 8)
  journal <- script_with_row("Division", "Benghazi")
  journal$script$status <- "waiting"
  journal$script$index <- script_stage(game$clock$turn, game$clock$stage) + 6
  units <- tibble(name = c("Empty", "Full", "Second", "Far"), hex = c("C4708", "C4708", "C4708", "C4131"), fuel = c(1, need, need - 1, 60))
  expect_equal(march_keeps(game, journal, "commonwealth", units), "Full")
  expect_equal(march_keeps(game, journal, "commonwealth", units[-2, ]), c("Second", "Empty"))
  journal$script$index <- journal$script$index + 5
  expect_length(march_keeps(game, journal, "commonwealth", units), 0)
  # A row that is open elsewhere does not draw the supply unit off either.
  game <- game |>
    add_custom_unit("Other", "Commonwealth", "C4131", strength_of("m", 3, "Commonwealth"), trucks = c(0, 3, 0)) |>
    add_supply_unit("C4708", "commonwealth", name = "Keeps", ammunition = 40, fuel = 60) |>
    with_points("Keeps")
  other <- journal$script
  other$unit <- "Other"
  other$status <- "open"
  other$index <- script_stage(game$clock$turn, game$clock$stage)
  journal$script <- bind_rows(mutate(journal$script, id = 999), other)
  expect_equal(supply_follows(game, journal, "commonwealth")[[1]]$arguments[[1]], "Keeps")
  journal$script$index[1] <- journal$script$index[1] - 5
  expect_length(supply_follows(game, journal, "commonwealth"), 0)
})

test_that("19.1, 32.16: a brigade that leaves its division gets the fullest supply unit beside it, and only one", {
  game <- supply_board() |>
    add_custom_unit("Division", "Commonwealth", "C4708", category = "headquarters") |>
    add_custom_unit("Brigade", "Commonwealth", "C4708", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0)) |>
    add_supply_unit("C4708", "commonwealth", name = "Low", ammunition = 40, fuel = 29) |>
    add_supply_unit("C4708", "commonwealth", name = "Full", ammunition = 40, fuel = 59) |>
    with_points("Low") |>
    with_points("Full") |>
    at_step("truck convoy")
  for (i in 1:4) {
    game <- add_custom_unit(game, paste("Part", i), "Commonwealth", "C4708", strength_of("m", 6, "Commonwealth")) |>
      edit_unit(paste("Part", i), attached_to = find_unit(game, "Brigade"))
  }
  game <- edit_unit(game, "Brigade", attached_to = find_unit(game, "Division"))
  journal <- script_with_row("Brigade; Part 1; Part 2; Part 3; Part 4", "Benghazi")
  journal$script$status <- "waiting"
  journal$script$index <- script_stage(game$clock$turn, game$clock$stage) + 1
  order <- supply_ahead(game, journal, "commonwealth", parts = TRUE)
  expect_equal(order[[1]]$arguments[[1]], "Full")
  expect_length(supply_ahead(game, journal, "commonwealth", parts = TRUE), 0)
  journal$sent <- NULL
  whole <- edit_unit(game, "Brigade", attached_to = NA)
  expect_length(supply_ahead(whole, journal, "commonwealth", parts = TRUE), 0)
})

test_that("32.16, 32.33: where the way of a formation is too long for its supply unit, that goes with another unit to a hex within reach", {
  game <- supply_board() |>
    add_custom_unit("Leader", "Commonwealth", "C4804", strength_of("m", 2, "Commonwealth"), trucks = c(0, 2, 0)) |>
    add_custom_unit("Second", "Commonwealth", "C4804", strength_of("m", 2, "Commonwealth"), trucks = c(0, 2, 0)) |>
    add_supply_unit("C4804", "commonwealth", name = "First", ammunition = 40, fuel = 60) |>
    with_points("First") |>
    at_step("movement")
  mines <- minefields_for(game, "commonwealth")
  path <- cheapest_path(game$map, "C4804", "C3804", 60, character(), character(), "truck", game$weather, mines, cpa = 15)
  spent <- cumsum(path_cost(game$map, path, "truck", game$weather, mines, cpa = 15)$cp)
  far <- min(which(spent > 15)) + 1
  path <- path[seq_len(far)]
  id <- find_unit(game, "Leader")
  away <- game
  away$units$hex[match(id, away$units$unit_id)] <- tail(path, 1)
  away$units$hex[match(find_unit(game, "Second"), away$units$unit_id)] <- path[far - 1]
  journal <- script_with_row("Leader", "C3804")
  alone <- supply_comes(away, journal$script[1, ], "Leader", id, path, journal)
  expect_equal(alone$supplies$hex[match("First", alone$supplies$holder)], "C4804")
  journal$departed <- tibble(key = paste(game$clock$turn, game$clock$stage), unit = "Second", hex = "C4804")
  done <- supply_comes(away, journal$script[1, ], "Leader", id, path, journal)
  expect_equal(done$supplies$hex[match("First", done$supplies$holder)], path[far - 1])
  expect_equal(tail(bind_rows(journal$orders)$result, 1), "played")
})

test_that("9.2, 10.2: a formation with parts in two assaults goes up to the nearer enemy", {
  game <- supply_board() |>
    add_custom_unit("Near", "Italian", "C4030", strength_of("m", 6, "Italian")) |>
    add_custom_unit("Far", "Italian", "C4131", strength_of("m", 6, "Italian")) |>
    add_custom_unit("Division", "Commonwealth", "C3830", category = "headquarters") |>
    add_custom_unit("One", "Commonwealth", "C3830", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Two", "Commonwealth", "C3830", strength_of("m", 6, "Commonwealth")) |>
    at_step("movement")
  for (part in c("One", "Two")) game <- edit_unit(game, part, attached_to = find_unit(game, "Division"))
  journal <- script_with_row("One", "unit:Far")
  journal$script$action <- "assault"
  journal$script <- bind_rows(journal$script, mutate(journal$script, id = 900, unit = "Two", target = "unit:Near"))
  asked <- map(script_orders(game, journal, "move", "commonwealth"), \(order) order$arguments[1:2])
  expect_equal(asked, list(list(900, "Division")))
  journal$script <- journal$script[1, ]
  expect_length(script_orders(game, journal, "move", "commonwealth"), 1)
})

test_that("10.11: the Support Group holds the way out of Tobruk to the west with a zone of control from 14 to 22 January", {
  orders <- history_script(continued = TRUE)$orders
  line <- orders[orders$target %in% "West of Tobruk", ]
  expect_equal(line$date, c("1941-01-14", "1941-01-21"))
  expect_equal(unique(line$unit), "1st KRRC; 4th Ryl Horse Arty")
  expect_equal(orders$date[orders$unit %in% line$unit[1] & orders$target %in% "Mechili"], "1941-01-25")
  expect_true(str_detect(orders$unit[orders$target %in% "unit:61st Sirte Div HQ"], line$unit[1]))
  state <- reenact_game(stages = 0)$run$game
  names <- row_units(line[1, ])
  hex <- place_hex(list(places = history_script()$places), "West of Tobruk")
  state$units <- mutate(state$units, attached_to = if_else(.data$name %in% names, NA, .data$attached_to), hex = if_else(.data$name %in% names, .env$hex, .data$hex))
  expect_true(all(c("C4704", "C4706") %in% enemy_controlled(state, "axis")))
  state$units$active[state$units$name == names[2]] <- FALSE
  expect_false(any(c("C4704", "C4706") %in% enemy_controlled(state, "axis")))
})

test_that("10.21: 19th Brigade on the heights above Derna leaves the coast road to the west open", {
  orders <- history_script(continued = TRUE)$orders
  expect_equal(sum(orders$target %in% "Heights above Derna"), 1)
  state <- reenact_game(stages = 0)$run$game
  shut <- \(hex) {
    state <- add_custom_unit(state, "Battalion", "Commonwealth", hex, strength_of("m", 6, "Commonwealth"))
    enemy_controlled(add_custom_unit(state, "Second Battalion", "Commonwealth", hex, strength_of("m", 6, "Commonwealth")), "axis")
  }
  expect_false("B5924" %in% shut(place_hex(list(places = history_script()$places), "Heights above Derna")))
  expect_true("B5924" %in% shut("B5824"))
})

test_that("15.83: the last strength point of a unit that another row needs is not named for the losses of an assault", {
  game <- supply_board() |>
    add_custom_unit("Cars", "Commonwealth", "C4131", strength_of("m", 1, "Commonwealth")) |>
    add_custom_unit("Battalion", "Commonwealth", "C4131", strength_of("m", 6, "Commonwealth")) |>
    add_supply_unit("C4131", "commonwealth", name = "Near", ammunition = 40, fuel = 60) |>
    add_supply_unit("C4132", "axis", name = "Far", ammunition = 40, fuel = 60) |>
    add_custom_unit("Column", "Italian", "C4132", strength_of("m", 6, "Italian")) |>
    at_step("assault")
  journal <- script_with_row("Cars; Battalion", "unit:Column")
  near <- find_unit(game, c("Cars", "Battalion"))
  expect_null(spare_last(game, journal, journal$script, near))
  journal$script <- bind_rows(journal$script, mutate(journal$script, id = 99, unit = "Cars", status = "waiting"))
  named <- spare_last(game, journal, journal$script[1, ], near)
  expect_equal(named, set_names(5, near[2]))
  left <- \(losses) map_dbl(near, \(id) toe_in(close_assault(game, near, "C4132", attacker_roll = 26, defender_roll = 11, morale_rolls = c(34, 34), attacker_losses = losses), id))
  expect_equal(left(named)[1], 1)
  expect_lt(sum(left(named)), 7)
  expect_equal(left(NULL)[1], 0)
})
