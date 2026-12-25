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
