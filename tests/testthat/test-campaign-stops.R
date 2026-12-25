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

test_that("9.31: a unit moved out of a full hex does not fill the next one over the limit", {
  game <- game_new(example_map(), strict = FALSE)
  limit <- function(hex) stacking_limit(game$map$hexes$terrain[match(hex, game$map$hexes$hex)])
  centre <- "C1907"
  ring <- sandfront:::hex_neighbours(centre)
  battalion <- strength_of("m", 6, "Commonwealth")
  open <- ring[1]
  game <- add_custom_unit(game, "Points", "Commonwealth", open, strength_of("m", 10, "Commonwealth"), category = "replacement", stacking = 0)
  for (hex in ring) for (i in seq_len(limit(hex) - 2 * (hex %in% open))) game <- add_custom_unit(game, paste(hex, i), "Commonwealth", hex, battalion)
  for (i in seq_len(limit(centre) + 1)) game <- add_custom_unit(game, paste("Centre", i), "Commonwealth", centre, battalion)
  expect_equal(overstacked(game)$hex, centre)
  thinned <- sandfront:::thin_stacks(game)
  expect_false(any(ring %in% overstacked(thinned)$hex))
  expect_equal(overstacked(thinned)$hex, centre)
})
