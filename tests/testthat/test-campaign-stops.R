# Positions in which a simulated campaign once stopped.

test_that("34.81: arriving Commonwealth planes go on to the next base when one is full", {
  game <- game_new(example_map(), strict = FALSE, air = TRUE)
  game$clock$turn <- 60
  fields <- sandfront:::off_map_fields
  room <- function(state) vapply(fields, \(base) sandfront:::base_room(state, base, "commonwealth"), 0)
  for (base in setdiff(fields, "Port Said")[1:3]) {
    for (i in seq_len(room(game)[[base]] - 1)) game <- sandfront:::add_planes(game, "Hurricane Mk. I", 1, base, "Commonwealth", paste("Holding", base, i))
  }
  landed <- sandfront:::land_planes(game, 60, 1)
  ours <- function(state) sum(state$planes$count[state$planes$nation == "Commonwealth"])
  due <- planes_arriving(60, "Commonwealth")
  expect_true(all(room(landed) >= 0))
  expect_equal(ours(landed) - ours(game), sum(due$this_turn[!is.na(vapply(due$plane, sandfront:::plane_model, ""))]))
})

test_that("34.81: with every squadron full, planes still arrive in Cairo or Alexandria and not over the capacity off the map", {
  game <- game_new(printed_map(), strict = FALSE, air = TRUE)
  game$clock$turn <- 60
  fields <- c(setdiff(sandfront:::off_map_fields, "Port Said"), sandfront:::hexes_of("Cairo"), sandfront:::hexes_of("Alexandria"))
  room <- function(state) vapply(fields, \(base) sandfront:::base_room(state, base, "commonwealth"), 0)
  size <- sum(sandfront:::squadron_capacity("Commonwealth", 60))
  for (base in fields) for (i in seq_len(max(1, room(game)[[base]]))) {
    game <- sandfront:::add_planes(game, "Hurricane Mk. I", size, base, "Commonwealth", paste("Holding", base, i))
  }
  landed <- sandfront:::land_planes(game, 60, 1)
  new <- setdiff(landed$planes$squadron[landed$planes$side == "commonwealth"], game$planes$squadron)
  expect_gt(length(new), 0)
  expect_true(all(landed$planes$base[landed$planes$squadron %in% new] %in% c("Port Said", fields[sandfront:::on_map(fields)])))
  expect_error(sandfront:::station_planes(game, "commonwealth", "Commonwealth", "Hurricane Mk. I", "Fayid", 5), "34.81", class = "rule_violation")
})

test_that("20.14, 20.76: arrivals take room inside Cairo and Alexandria and nowhere else", {
  game <- game_new(printed_map(), strict = FALSE)
  battalion <- strength_of("m", 6, "Commonwealth")
  cairo <- sandfront:::hexes_of("Cairo")
  alexandria <- sandfront:::hexes_of("Alexandria")
  stay <- function(state, hexes) {
    for (hex in hexes) for (i in seq_len(8)) state <- add_custom_unit(state, paste(hex, i), "Commonwealth", hex, battalion)
    state
  }
  full <- stay(game, setdiff(cairo, "E1830"))
  land <- function(state) {
    state <- add_custom_unit(state, "Battalion", "Commonwealth", "E1730", battalion)
    state <- add_custom_unit(state, "Points", "Commonwealth", "E1730", strength_of("m", 5, "Commonwealth"), category = "replacement", stacking = 0)
    sandfront:::place_arrivals(state, tail(state$units$unit_id, 2))
  }
  one <- land(full)
  expect_equal(tail(one$units$hex, 2), c("E1830", "E1830"))
  none <- land(stay(game, cairo))
  expect_equal(tail(none$units$hex, 2)[1], "E1730")
  expect_true(tail(none$units$hex, 1) %in% alexandria)
  expect_equal(head(none$units$hex, -2), rep(cairo, each = 8))
})

test_that("20.76, 9.14: points that fit in no hex of Cairo or Alexandria are divided among them", {
  game <- game_new(printed_map(), strict = FALSE)
  battalion <- strength_of("m", 6, "Commonwealth")
  cities <- c(sandfront:::hexes_of("Cairo"), sandfront:::hexes_of("Alexandria"))
  for (hex in cities) for (i in seq_len(7)) game <- add_custom_unit(game, paste(hex, i), "Commonwealth", hex, battalion)
  game <- sandfront:::add_replacements(game, "Commonwealth", "Infantry", 20, "E1730")
  expect_equal(overstacked(game)$hex, "E1730")
  landed <- sandfront:::place_arrivals(game, tail(game$units$unit_id, 1))
  lots <- landed$units[landed$units$category == "replacement", ]
  toe <- landed$strength$toe[match(lots$unit_id, landed$strength$unit_id)]
  expect_equal(nrow(overstacked(landed)), 0)
  expect_equal(toe, rep(5, 4))
  expect_true(all(lots$hex %in% cities) && !anyDuplicated(lots$hex))
  expect_equal(lots$basic_morale, rep(-3, 4))
})

test_that("20.44, 20.46, 17.32: trained points go to a unit that needs them, and points in training leave a full hex for Helwan", {
  game <- game_new(printed_map(), strict = FALSE)
  battalion <- strength_of("m", 6, "Commonwealth")
  weak <- battalion
  weak$toe <- 3
  game <- add_custom_unit(game, "Weak battalion", "Commonwealth", "E1831", weak)
  game$units$max_toe[1] <- 6
  for (i in seq_len(7)) game <- add_custom_unit(game, paste("Battalion", i), "Commonwealth", "E1730", battalion)
  game$units$max_toe[-1] <- 6
  game <- sandfront:::add_replacements(game, "Commonwealth", "Infantry", 3, "E1730")
  game <- sandfront:::add_replacements(game, "Commonwealth", "Infantry", 3, "E1730")
  lots <- tail(game$units$unit_id, 2)
  game$units$training[game$units$unit_id == lots[1]] <- 3
  steps <- sequence_of_play(FALSE, FALSE)
  game$clock$step <- which(steps$key == "truck convoy")[1]
  game$clock$player_a <- "commonwealth"
  orders <- sandfront:::random_orders$march_points(game, "commonwealth")
  after <- purrr::reduce(orders, \(state, order) sandfront:::carry_out(state, order)$state, .init = game)
  expect_equal(after$units$hex[match(lots, after$units$unit_id)], c("E1831", "E1430"))
})

test_that("9.14, 20.46, 20.76: surplus points leave a full Cairo in the truck convoy phase, so arrivals find room", {
  game <- game_new(printed_map(), strict = FALSE)
  cairo <- sandfront:::hexes_of("Cairo")
  for (hex in cairo) for (i in 1:8) {
    game <- add_custom_unit(game, paste(hex, i), "Commonwealth", hex, strength_of("m", 5, "Commonwealth"), category = "replacement", stacking = 0)
  }
  game <- edit_unit(game, "E1730 1", training = 3)
  game$clock$step <- which(sequence_of_play(FALSE, FALSE)$key == "truck convoy")[1]
  game$clock$player_a <- "commonwealth"
  expect_false(any(sandfront:::stack_ok(game, "E1730", 1)))
  orders <- sandfront:::random_orders$march_points(game, "commonwealth")
  after <- purrr::reduce(orders, \(state, order) sandfront:::carry_out(state, order)$state, .init = game)
  expect_true(all(vapply(cairo, \(hex) sandfront:::stack_ok(after, hex, 2), logical(1))))
  expect_equal(nrow(overstacked(after)), 0)
  expect_equal(sum(after$strength$toe), sum(game$strength$toe))
})

test_that("9.14, 20.12: units that found no room in Cairo march out in the movement segment", {
  game <- game_new(printed_map(), strict = FALSE)
  battalion <- strength_of("m", 6, "Commonwealth")
  for (i in seq_len(11)) game <- add_custom_unit(game, paste("Battalion", i), "Commonwealth", "E1730", battalion, trucks = c(0, 6, 0))
  steps <- sequence_of_play(FALSE, FALSE)
  game$clock$step <- which(steps$key == "movement")[1]
  game$clock$player_a <- "commonwealth"
  game$options$play <- list(budget = Inf, combat = TRUE, tries = 3)
  expect_equal(overstacked(game)$hex, "E1730")
  orders <- sandfront:::random_orders$unstack(game, "commonwealth")
  expect_length(orders, 3)
  after <- purrr::reduce(orders, \(state, order) sandfront:::carry_out(state, order)$state, .init = game)
  expect_equal(nrow(overstacked(after)), 0)
  expect_true(all(after$units$cp_spent[after$units$hex != "E1730"] > 0))
})

test_that("9.33: where the road is full and the Nile closed beside it, a unit leaves Cairo another way", {
  game <- game_new(printed_map(), strict = FALSE)
  game <- add_custom_unit(game, "Battalion", "Commonwealth", "E1730", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0))
  id <- find_unit(game, "Battalion")
  for (hex in c("E1829", "E1830")) for (i in 1:5) {
    game <- add_custom_unit(game, paste(hex, i), "Commonwealth", hex, strength_of("m", 6, "Commonwealth"))
  }
  game$clock$step <- which(sequence_of_play(FALSE, FALSE)$key == "movement")[1]
  game$clock$player_a <- "commonwealth"
  reach <- legal_moves(game, id, 15)
  way <- sandfront:::way_to(game, id, "E1729", 15, reach)
  expect_equal(tail(way$path, 1), "E1729")
  moved <- sandfront:::carry_out(game, list(action = "move_unit", arguments = list(id, way$path, off_road = way$off_road)))
  expect_equal(moved$case, NA_character_)
  expect_equal(unit_of(moved$state, id)$hex, "E1729")
})

test_that("9.14, 49.13: a unit without fuel for its whole allowance still leaves a full hex", {
  game <- game_new(printed_map(), logistics = TRUE, strict = FALSE)
  for (i in seq_len(9)) game <- add_custom_unit(game, paste("Tanks", i), "Commonwealth", "E1730", strength_of("Pz III H", 6))
  game <- add_dump(game, "E1730", "commonwealth", fuel = 25)
  game$clock$step <- which(sequence_of_play(TRUE, FALSE)$key == "movement")[1]
  game$clock$player_a <- "commonwealth"
  game$options$play <- list(budget = Inf, combat = TRUE, tries = 3)
  id <- game$units$unit_id[1]
  expect_false(sandfront:::can_run(game, id, unit_cpa(game, id)))
  orders <- sandfront:::random_orders$unstack(game, "commonwealth")
  expect_length(orders, 1)
  expect_equal(nrow(overstacked(sandfront:::carry_out(game, orders[[1]])$state)), 0)
})

test_that("9.4, 9.28, 19.41: a shell stacks at the value of the next lower size", {
  tobruk <- simulate_game("Short campaign", 0, 7)$game
  division <- tobruk$units$unit_id[tobruk$units$name == "9th Australian Div HQ"]
  where <- tobruk$units$hex[tobruk$units$unit_id == division]
  expect_true(unit_is_shell(tobruk, division))
  expect_equal(stack_points(tobruk, where, units = division), 3)
  expect_true(stack_ok(tobruk, where))
  weak <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Whole", "Commonwealth", "C1907", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Shell", "Commonwealth", "C1907", strength_of("m", 6, "Commonwealth"))
  weak$strength$toe[weak$strength$unit_id == weak$units$unit_id[2]] <- 2
  expect_equal(stack_points(weak, "C1907"), 1)
})

test_that("9.28, 10.11, 10.34: a shell exerts a zone, and is held off, at the next lower size", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Regiment", "German", "C2004", strength_of("Pz III H", 12), category = "tank", stacking = 2)
  zone <- function(state) length(controlled_hexes(state, "axis"))
  expect_gt(zone(game), 0)
  weak <- game
  weak$units$max_toe <- 30
  expect_true(unit_is_shell(weak, "Regiment"))
  expect_equal(unit_level(weak, "Regiment"), 1)
  expect_equal(zone(weak), 0)
  # A battalion beside it makes two stacking points; a shell of one does not.
  beside <- add_custom_unit(weak, "Battalion", "German", "C2004", strength_of("Pz III H", 6), category = "tank")
  expect_gt(zone(beside), 0)
  beside$units$max_toe[2] <- 30
  expect_equal(zone(beside), 0)
})

test_that("59.2, F160: a set-up stack over the limit is no fault before play begins", {
  game <- scenario_game("Operation Crusader")
  expect_equal(stack_points(game, "C4507"), 7)
  checks <- game_invariants(game)
  expect_true(checks$ok[checks$check == "stacking limits hold"])
})

test_that("9.14, 9.31, 22.5: points repaired after the movement segment break no stacking limit before the next one", {
  game <- game_new(example_map(), turn = 10, strict = FALSE) |>
    add_custom_unit("Holder", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 4), stacking = stacking_limit("clear"))
  terrain <- game$map$hexes$terrain[game$map$hexes$hex == "C2003"]
  game$units$stacking <- stacking_limit(terrain)
  game$vehicles <- tibble::tibble(hex = "C2003", nation = "Commonwealth", model = "Matilda Mk.II",
                                  status = "broken down", toe = 4, towed_stage = FALSE, towed_phase = FALSE)
  holds <- function(state) with(game_invariants(state), ok[check == "stacking limits hold"])
  mended <- repair_hex(game, "C2003", rolls = 1)
  expect_equal(sum(mended$units$category == "replacement"), 1)
  expect_gt(stack_points(mended, "C2003"), stacking_limit(terrain))
  expect_true(holds(mended))
  mended$clock$turn <- 11
  expect_false(holds(mended))
})

test_that("53.11, 19.71: a disbanded battle group leaves its trucks and their load behind as a convoy", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("I Pz", "German", "C2003", strength_of("Pz III H", 5), "tank", 1) |>
    add_custom_unit("KG Test", "German", "C2003", strength_of()[0, ], "headquarters", 0, trucks = c(0, 10, 4))
  head <- find_unit(game, "KG Test")
  game <- sandfront:::set_mark(game, head, "battle group", 1, "game")
  game <- sandfront:::put_cargo(game, "C2003", "axis", "cargo", as.character(head), c(ammunition = 0, fuel = 0, stores = 0, water = 16))
  after <- sandfront:::disband_battle_group(game, "KG Test")
  expect_false(after$units$active[after$units$unit_id == head])
  convoy <- unit_of(after, "trucks of KG Test")
  expect_equal(c(convoy$category, convoy$medium, convoy$heavy), c("truck", 10, 4))
  expect_equal(sandfront:::cargo_of(after, convoy$unit_id)[["water"]], 16)
  expect_true(all(sandfront:::game_invariants(after)$ok))
})

test_that("28.22: guards that go back bring their trucks along", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Home", "German", "C2003", strength_of("m", 5, "German"), "infantry", 1) |>
    add_custom_unit("Guards 1", "German", "C2003", strength_of("m", 1, "German"), "infantry", 0, trucks = c(0, 1, 0))
  game <- sandfront:::set_mark(game, find_unit(game, "Guards 1"), "guards of", find_unit(game, "Home"), until = "game")
  after <- return_guards(game, "Guards 1")
  expect_equal(unit_of(after, "Home")$medium, 1)
  expect_equal(after$units$active[after$units$name == "Guards 1"], FALSE)
})

at_convoys <- function(state) {
  state$clock$step <- which(sequence_of_play(TRUE, FALSE)$key == "truck convoy")[1]
  state$clock$player_a <- "commonwealth"
  state
}

test_that("53.12, 54.16: the convoys of one phase spread over the hexes in need and unload there", {
  game <- at_convoys(game_new(printed_map(), logistics = TRUE, strict = FALSE)) |>
    add_custom_unit("Foot 1", "Commonwealth", "E3613", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("Foot 2", "Commonwealth", "E3516", strength_of("m", 6, "Commonwealth")) |>
    add_dump("E3714", "commonwealth", ammunition = 60, stores = 200, fuel = 500, water = 200)
  for (id in paste("Convoy", 1:3)) {
    game <- add_custom_unit(game, id, "Commonwealth", "E3714", category = "truck", trucks = c(0, 20, 0)) |>
      load_supplies(id, ammunition = 10, stores = 30, fuel = 80, water = 20)
  }
  game$units$cp_spent <- 0
  orders <- sandfront:::random_orders$haul_supplies(game, "commonwealth")
  after <- purrr::reduce(orders, \(state, order) sandfront:::carry_out(state, order)$state, .init = game)
  convoys <- after$units[after$units$category == "truck", ]
  expect_true(all(convoys$hex != "E3714"))
  expect_setequal(convoys$hex, c("E3613", "E3516"))
  expect_gt(stock(after, "E3613", "commonwealth")$stores, 0)
  expect_lte(stock(after, "E3516", "commonwealth")$stores, 50)
  expect_gt(stock(after, "E3516", "commonwealth")$stores, 0)
})

test_that("54.13, 54.35: trains go to a built dump on the connected line, with no more than the dump takes", {
  game <- game_new(printed_map(), logistics = TRUE, strict = FALSE) |>
    add_dump("E3613", "commonwealth", fuel = 20000, stores = 2000, ammunition = 2000) |>
    sandfront:::put_supplies("E3209", "commonwealth", "dump", NA_character_, stores = 10)
  game$clock$step <- which(sequence_of_play(TRUE, FALSE)$key == "rail")[1]
  game$clock$player_a <- "commonwealth"
  send <- function(state) sandfront:::random_orders$rail_supplies(state, "commonwealth")
  expect_length(send(game), 0)
  game <- add_dump(game, "E3311", "commonwealth", stores = 10)
  for (seed in 1:5) {
    set.seed(seed)
    order <- send(game)[[1]]
    expect_equal(order$arguments[[2]], "E3311")
    expect_true(is.na(sandfront:::carry_out(game, order)$case))
  }
  torn <- game
  torn$map$routes$state[torn$map$routes$type == "railroad" & (torn$map$routes$from == "E3312" | torn$map$routes$to == "E3312")] <- "destroyed"
  expect_length(send(torn), 0)
})

test_that("54.13, 55.1: a ship brings no more than the dump in the port takes", {
  game <- game_new(printed_map(), logistics = TRUE, strict = FALSE) |>
    add_dump("Alexandria", "commonwealth", ammunition = 5000, fuel = 50000, stores = 5000)
  sent <- 0
  for (step in unique(sequence_of_play(TRUE, FALSE)$key)) {
    game$clock$step <- which(sequence_of_play(TRUE, FALSE)$key == step)[1]
    for (seed in 1:5) {
      set.seed(seed)
      for (order in sandfront:::random_orders$ship_supplies(game, "commonwealth")) {
        tried <- sandfront:::carry_out(game, order)
        expect_false(tried$case %in% "54.13")
        sent <- sent + is.na(tried$case)
      }
    }
  }
  expect_gt(sent, 0)
})

test_that("24.66, 24.63: engineers tear up railroad only near the enemy and rebuild it where it is torn", {
  game <- game_new(printed_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("RE", "Commonwealth", "E3311", strength_of("m", 1, "Commonwealth"), category = "engineer") |>
    add_dump("E3311", "commonwealth", stores = 1000, ammunition = 1000)
  game$clock$step <- which(sequence_of_play(TRUE, FALSE)$key == "construction")[1]
  game$clock$player_a <- "commonwealth"
  asked <- function(state) {
    unique(unlist(lapply(1:80, \(seed) {
      set.seed(seed)
      vapply(sandfront:::random_orders$begin_construction(state, "commonwealth"), \(order) order$arguments[[1]], "")
    })))
  }
  expect_false(any(c("destroy railroad", "rebuild railroad") %in% asked(game)))
  near <- add_custom_unit(game, "Pz", "German", "E3209", strength_of("Pz III H", 5))
  expect_true("destroy railroad" %in% asked(near))
  torn <- game
  torn$map$routes$state[torn$map$routes$type == "railroad" & (torn$map$routes$from == "E3311" | torn$map$routes$to == "E3311")] <- "destroyed"
  expect_true("rebuild railroad" %in% asked(torn))
})

test_that("56.34: coastal ships carry ammunition, fuel and stores, one kind at a time", {
  game <- game_new(printed_map(), logistics = TRUE, strict = FALSE) |>
    add_dump("Tripoli", "axis", ammunition = 2000, fuel = 20000, stores = 2000) |>
    sandfront:::set_port("Tripoli", 5) |>
    sandfront:::set_port("Benghazi", 5) |>
    add_coastal_ship("Coaster", "Tripoli")
  game$clock$step <- which(sequence_of_play(TRUE, FALSE)$key == "truck convoy")[1]
  kinds <- vapply(1:40, \(seed) {
    set.seed(seed)
    order <- sandfront:::random_orders$sail_coastal(game, "axis")[[1]]
    if (order$arguments[[2]] == "Benghazi") expect_length(order$arguments$load, 1)
    paste(names(order$arguments$load), collapse = "")
  }, "")
  expect_setequal(setdiff(kinds, ""), c("ammunition", "fuel", "stores"))
})

test_that("54.16: a convoy with water alone goes back to a dump with ammunition and stores", {
  game <- at_convoys(game_new(printed_map(), logistics = TRUE, strict = FALSE)) |>
    add_custom_unit("Foot", "Italian", "C4120", strength_of("s", 6, "Italian")) |>
    add_dump("C4321", "axis", ammunition = 500, stores = 500, fuel = 500, water = 500) |>
    add_custom_unit("Convoy", "Italian", "C4120", category = "truck", trucks = c(0, 20, 0))
  game$clock$player_a <- "axis"
  game <- add_dump(game, "C4120", "axis", water = 20, fuel = 400) |> load_supplies("Convoy", water = 20, fuel = 400)
  game$units$cp_spent <- 0
  expect_equal(sandfront:::rich_dumps(game, "axis"), "C4321")
  orders <- sandfront:::random_orders$haul_supplies(game, "axis")
  expect_length(orders, 1)
  expect_equal(tail(orders[[1]]$arguments[[2]], 1), "C4321")
})

test_that("52.42, 52.45, 52.51: a convoy takes water for its trucks from its own load", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_dump("C2002", "axis", water = 30, fuel = 200) |>
    add_custom_unit("Convoy", "Italian", "C2002", category = "truck", trucks = c(0, 10, 0)) |>
    load_supplies("Convoy", water = 30, fuel = 200)
  game$units$cp_spent <- 0
  dry <- edit_unit(game, "Convoy", no_water = 3)
  wet <- sandfront:::spend_water(dry)
  convoy <- wet$units$unit_id[wet$units$name == "Convoy"]
  expect_equal(wet$units$no_water, 0)
  expect_equal(sandfront:::cargo_of(wet, convoy)[["water"]], 30)
  expect_equal(sandfront:::cargo_of(sandfront:::charge_vehicle_water(wet, convoy), convoy)[["water"]], 20)
  little <- sandfront:::take_from_rows(dry, sandfront:::cargo_rows(dry, convoy), "water", 25)
  expect_equal(sandfront:::spend_water(little)$units$no_water, 4)
})

test_that("8.84, 8.85, 8.88: an empty Axis convoy fetches supplies in Tripoli and brings them to the map", {
  game <- at_convoys(game_new(printed_map(), logistics = TRUE, strict = FALSE)) |>
    add_custom_unit("Foot", "Italian", "A2704", strength_of("s", 6, "Italian")) |>
    add_custom_unit("Convoy", "Italian", "A2802", category = "truck", trucks = c(0, 20, 0)) |>
    add_dump("Tripoli", "axis", ammunition = 5000, stores = 5000, fuel = 50000)
  game$clock$player_a <- "axis"
  game <- add_dump(game, "A2802", "axis", water = 20, fuel = 400) |> load_supplies("Convoy", water = 20, fuel = 400)
  next_stage <- function(state) {
    state$units$cp_spent <- 0
    state$units$cp_moved <- 0
    state$units$moved_now <- FALSE
    sandfront:::clear_marks(state, "stage")
  }
  ask <- function(state, action) {
    orders <- sandfront:::random_orders[[action]](state, "axis")
    purrr::reduce(orders, \(state, order) sandfront:::carry_out(state, order)$state, .init = state)
  }
  at <- function(state) sandfront:::unit_of(state, "Convoy")$hex
  game <- ask(next_stage(game), "haul_supplies")
  expect_false(sandfront:::on_map(at(game)))
  for (i in 1:6) if (at(game) != "Tripoli") game <- ask(next_stage(game), "move_to_map")
  expect_equal(at(game), "Tripoli")
  game <- ask(next_stage(game), "load_supplies")
  expect_true(sandfront:::laden(game, sandfront:::unit_of(game, "Convoy")$unit_id))
  for (i in 1:6) if (!sandfront:::on_map(at(game))) game <- ask(next_stage(game), "move_to_map")
  expect_equal(at(game), "A2802")
})

test_that("9.31, 22.11, 22.5: tanks are repaired only where the points they become find room", {
  game <- game_new(printed_map(), logistics = TRUE, strict = FALSE)
  for (i in 1:8) game <- add_custom_unit(game, paste("Battalion", i), "Commonwealth", "E3714", strength_of("m", 6, "Commonwealth"))
  game$vehicles <- tibble::tibble(hex = "E3714", nation = "Commonwealth", holder = "commonwealth", model = "A10 Cruiser", status = "broken down", toe = 3, towed_stage = FALSE, towed_phase = FALSE)
  game$clock$step <- which(sequence_of_play(TRUE, FALSE)$key == "maintenance")[1]
  game$clock$player_a <- "commonwealth"
  asked <- function(state) unlist(lapply(c("repair_hex", "repair_vehicles"), \(action) sandfront:::random_orders[[action]](state, "commonwealth")), recursive = FALSE)
  expect_true(stack_ok(game, "E3714"))
  expect_length(asked(game), 0)
  game$units <- game$units[-1, ]
  expect_length(asked(game), 2)
})

test_that("8.22, 8.23: one unit without a way does not end the movement of the segment", {
  game <- game_new(printed_map(), logistics = TRUE, strict = FALSE)
  for (i in 1:6) game <- add_custom_unit(game, paste("Stuck", i), "Commonwealth", "E1730", strength_of("Pz III H", 6))
  game <- add_custom_unit(game, "Foot", "Commonwealth", "E3311", strength_of("m", 6, "Commonwealth"))
  game$clock$step <- which(sequence_of_play(TRUE, FALSE)$key == "movement")[1]
  game$clock$player_a <- "commonwealth"
  game$options$play <- list(budget = Inf, combat = TRUE, tries = 3)
  foot <- sandfront:::unit_of(game, "Foot")$unit_id
  for (seed in 1:5) {
    set.seed(seed)
    orders <- sandfront:::random_orders$move_unit(game, "commonwealth")
    expect_equal(orders[[1]]$arguments[[1]], foot)
  }
  later <- sandfront:::set_mark(game, "commonwealth", "movement segments", 1, "stage")
  expect_length(sandfront:::random_orders$move_unit(later, "commonwealth"), 0)
})

test_that("8.85, 9.25: units without stacking points that enter the map go on along the road after five", {
  game <- game_new(printed_map(), logistics = FALSE, strict = FALSE)
  company <- strength_of("s", 1, "Italian")
  for (i in 1:5) game <- add_custom_unit(game, paste("Company", i), "Italian", "A2802", company, stacking = 0)
  game <- add_custom_unit(game, "Company 6", "Italian", "Tripolitania", company, stacking = 0)
  game$clock$step <- which(sequence_of_play(FALSE, FALSE)$key == "movement")[1]
  game$clock$player_a <- "axis"
  for (i in 1:6) {
    if (sandfront:::on_map(sandfront:::unit_of(game, "Company 6")$hex)) break
    game$units$cp_spent <- 0
    game <- off_map_move(game, "Company 6", "Nofilia")
  }
  expect_true(sandfront:::on_map(sandfront:::unit_of(game, "Company 6")$hex))
  expect_false(sandfront:::unit_of(game, "Company 6")$hex == "A2802")
  expect_equal(nrow(overstacked(game)), 0)
})

test_that("9.25, 9.31: a unit without stacking points leaves a hex that has six of them", {
  game <- game_new(printed_map(), logistics = FALSE, strict = FALSE)
  for (i in 1:6) game <- add_custom_unit(game, paste("Company", i), "Italian", "A2802", strength_of("s", 1, "Italian"), stacking = 0)
  game <- add_custom_unit(game, "Battalion", "Italian", "A2802", strength_of("s", 6, "Italian"))
  game$clock$step <- which(sequence_of_play(FALSE, FALSE)$key == "movement")[1]
  game$clock$player_a <- "axis"
  game$options$play <- list(budget = Inf, combat = TRUE, tries = 3)
  expect_equal(overstacked(game)$hex, "A2802")
  orders <- sandfront:::random_orders$unstack(game, "axis")
  after <- purrr::reduce(orders, \(state, order) sandfront:::carry_out(state, order)$state, .init = game)
  expect_length(orders, 1)
  expect_equal(nrow(overstacked(after)), 0)
  expect_equal(sandfront:::unit_of(after, "Battalion")$hex, "A2802")
})

test_that("35.12: a ground support unit that reacts alone leaves out enemy units in a box off the map", {
  game <- game_new(printed_map(), logistics = FALSE, strict = FALSE) |>
    add_custom_unit("Ground crew", "Commonwealth", "C2007", category = "sgsu") |>
    add_custom_unit("Panzer", "German", "C2008", strength_of("s", 6, "German")) |>
    add_custom_unit("Company", "Italian", "Tripoli", strength_of("s", 1, "Italian"))
  crew <- sandfront:::unit_of(game, "Ground crew")$unit_id
  game <- sandfront:::set_mark(game, crew, "exposed", 1, "segment")
  expect_silent(orders <- sandfront:::random_orders$react(game, "commonwealth"))
  expect_equal(orders[[1]]$arguments[[1]], crew)
  expect_equal(hex_distance(orders[[1]]$arguments[[2]], "C2007"), 1)
  expect_gt(hex_distance(orders[[1]]$arguments[[2]], "C2008"), 1)
  expect_equal(orders[[1]]$arguments[[3]], sandfront:::unit_of(game, "Panzer")$unit_id)
})

test_that("22.31, 22.65: the simulated player repairs vehicles in the Tripoli box and does not tow them out of it", {
  game <- game_new(printed_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Tank Recovery Squadron", "German", "Tripoli", strength_of()[0, ], "tank recovery", 0) |>
    add_dump("Tripoli", "axis", fuel = 10, stores = 10)
  game$vehicles <- tibble::tibble(hex = "Tripoli", nation = "Italian", model = "M 13/40", status = "broken down", toe = 4, towed_stage = FALSE, towed_phase = FALSE)
  expect_equal(sandfront:::random_orders$squadron_tow(game, "axis"), list())
  orders <- sandfront:::random_orders$repair_hex(game, "axis")
  expect_length(orders, 1)
  expect_equal(orders[[1]]$arguments[[1]], "Tripoli")
  expect_equal(sandfront:::random_orders$repair_hex(game, "commonwealth"), list())
  mended <- repair_hex(game, "Tripoli", "axis")
  expect_equal(sandfront:::random_orders$repair_hex(mended, "axis"), list())
})

test_that("59.41, 61.33, 61.42, 61.43, 61.6: the simulated player places every pool of the set-up, also after one that is full", {
  skip_on_cran()
  game <- scenario_game("Short campaign", printed_map(), logistics = TRUE, air = TRUE)
  game <- setup_player(sandfront:::place_free_setup(game)$state)$state
  counts <- c("real", "dummy", "ammunition", "fuel", "stores", "water", "light", "medium", "heavy")
  expect_equal(sum(as.matrix(setup_pools(game)[counts]), na.rm = TRUE), 0)
  axis <- dplyr::filter(game$works, side == "axis")
  expect_setequal(axis$kind, c("airfield", "landing strip"))
  expect_true(all(hex_xy(axis$hex)$x < hex_xy("A1816")$x))
  forts <- game$works$hex[game$works$kind == "fortification" & game$works$level > 0]
  expect_gte(sum(hex_distance(forts, rep("C4807", length(forts))) <= 2), 4)
  convoys <- dplyr::filter(game$units, category == "truck", side == "commonwealth")
  expect_equal(c(sum(convoys$light), sum(convoys$medium), sum(convoys$heavy)), c(70, 275, 60))
})

test_that("62.34: the trucks near Tobruk are a limit on the listed trucks and no pool of their own", {
  pools <- setup_pools(scenario_game("Operation Crusader", printed_map(), logistics = TRUE, air = TRUE))
  expect_false(any(grepl("max_within", pools$pool)))
  trucks <- dplyr::filter(pools, side == "commonwealth", kind == "trucks")
  expect_equal(c(sum(trucks$light), sum(trucks$medium), sum(trucks$heavy)), c(150, 480, 170))
})

test_that("63.76, 63.77: the simulated player lays all minefields of The Last Chance, also those listed in rough hexes", {
  skip_on_cran()
  game <- sandfront:::place_free_setup(scenario_game("The Last Chance", printed_map(), logistics = TRUE, air = TRUE))$state
  game$setup_pools <- dplyr::filter(game$setup_pools, kind == "minefield")
  repeat {
    orders <- sandfront:::setup_orders$works(game)
    if (length(orders) == 0) break
    game <- sandfront:::carry_out(game, orders[[1]])$state
  }
  expect_equal(sum(game$setup_pools$real + game$setup_pools$dummy), 0)
  mines <- dplyr::filter(game$works, grepl("minefield", kind))
  expect_equal(c(table(mines$kind, mines$side)), c(7, 18, 5, 10))
  listed <- c("D3233", "D3133", "D3032", "D2933", "D2833", "D2733", "D2632", "D2633", "D2533", "D2429", "D2433", "D2831", "D2832", "D2731")
  expect_true(all(listed %in% mines$hex[mines$side == "axis"]))
  expect_equal(construction_site_ok("minefield", "rough"), FALSE)
})
