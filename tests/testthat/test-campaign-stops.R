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
  expect_equal(tobruk$units$hex[tobruk$units$unit_id == division], "C4807")
  expect_true(unit_is_shell(tobruk, division))
  expect_equal(stack_points(tobruk, "C4807", units = division), 3)
  expect_true(stack_ok(tobruk, "C4807"))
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
