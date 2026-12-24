test_that("8.37: hex costs for motorized and non-motorized units follow the chart", {
  chart <- sandfront::terrain
  for (name in c("clear", "gravel", "rough", "mountain", "delta", "heavy vegetation")) {
    row <- chart[chart$terrain == name, ]
    expect_equal(step_cost(name, mover = "motorized")$cp, row$cp_motorized_value)
    expect_equal(step_cost(name, mover = "foot")$cp, row$cp_non_motorized_value)
    expect_equal(step_cost(name, mover = "motorized")$breakdown, row$breakdown_value)
    expect_equal(step_cost(name, mover = "foot")$breakdown, 0)
  }
})

test_that("8.37: cells of the terrain chart", {
  rows <- charts[["8.37"]]$rows
  rough <- purrr::detect(rows, \(r) r$terrain == "rough")
  expect_equal(step_cost("rough", mover = "motorized")$cp, rough$cp_motorized)
  expect_equal(step_cost("rough", mover = "foot")$cp, rough$cp_non_motorized)
  expect_equal(step_cost("rough", mover = "motorized")$breakdown, rough$breakdown)
  mountain <- purrr::detect(rows, \(r) r$terrain == "mountain")
  expect_equal(step_cost("mountain", mover = "motorized")$cp, mountain$cp_motorized)
})

test_that("8.31: a road costs a motorized unit half a point and a vehicle going down an escarpment by track 8", {
  expect_equal(step_cost("rough", route = "road", mover = "motorized")$cp, 0.5)
  expect_equal(step_cost("rough", route = "road", mover = "foot")$cp, 1)
  down <- step_cost("clear", "down escarpment", route = "track", mover = "motorized")
  expect_equal(down$cp, 1 + 8)
  expect_equal(step_cost("clear", "major river", mover = "foot")$cp, 2 + 8)
})

test_that("8.33: a road cancels the terrain of the hex and of the hexside", {
  expect_equal(step_cost("mountain", "ridge", route = "road", mover = "motorized")$cp, 0.5)
  expect_equal(step_cost("mountain", "ridge", route = "road", mover = "motorized")$breakdown, 0.5)
})

test_that("8.35: slopes have two directions and ridges none", {
  map <- example_map()
  expect_equal(hexside(map, "C2107", "C2108")$feature, "down slope")
  expect_equal(hexside(map, "C2108", "C2107")$feature, "up slope")
  expect_equal(hexside(map, "C2104", "C2105")$feature, hexside(map, "C2105", "C2104")$feature)
  expect_equal(step_cost("clear", "up slope")$cp, 2 + 4)
  expect_equal(step_cost("clear", "down slope")$cp, 2 + 2)
  expect_equal(step_cost("clear", "ridge")$cp, 2 + 4)
})

test_that("8.41: a wadi costs points and 8 breakdown points, 4 by track and the road rate by road", {
  expect_equal(step_cost("clear", "wadi", mover = "motorized")$cp, 2 + 4)
  expect_equal(step_cost("clear", "wadi", mover = "foot")$cp, 2 + 1)
  expect_equal(step_cost("clear", "wadi", mover = "motorized")$breakdown, 4 + 8)
  expect_equal(step_cost("clear", "wadi", route = "track", mover = "motorized")$breakdown, 2 + 4)
  expect_equal(step_cost("clear", "wadi", route = "track", mover = "motorized")$cp, 1 + 2)
  expect_equal(step_cost("clear", "wadi", route = "road", mover = "motorized")$breakdown, 0.5)
  expect_equal(step_cost("clear", "wadi", route = "road", mover = "motorized")$cp, 0.5)
})

test_that("8.41: in a rainstorm a wadi is crossed only by road, for 2 points more", {
  expect_false(step_cost("clear", "wadi", weather = "rainstorm")$allowed)
  expect_false(step_cost("clear", "wadi", route = "track", weather = "rainstorm")$allowed)
  wet <- step_cost("clear", "wadi", route = "road", weather = "rainstorm")
  dry <- step_cost("clear", route = "road", weather = "rainstorm")
  expect_true(wet$allowed)
  expect_equal(wet$cp, dry$cp + 2)
  expect_equal(wet$breakdown, 0.5)
})

test_that("8.42: no vehicle goes up an escarpment, and down only by track for 8 points and 6 breakdown points", {
  expect_false(step_cost("clear", "up escarpment", mover = "motorized")$allowed)
  expect_equal(step_cost("clear", "up escarpment", mover = "motorized")$case, "8.42")
  expect_false(step_cost("clear", "up escarpment", route = "track", mover = "motorized")$allowed)
  expect_false(step_cost("clear", "down escarpment", mover = "motorized")$allowed)
  down <- step_cost("clear", "down escarpment", route = "track", mover = "motorized")
  expect_true(down$allowed)
  expect_equal(down$breakdown, 2 + 6)
  expect_equal(step_cost("clear", "up escarpment", mover = "foot")$cp, 2 + 6)
  expect_equal(step_cost("clear", "down escarpment", mover = "foot")$cp, 2 + 4)
})

test_that("8.44: vehicles enter and leave a salt marsh only by road or track, light trucks and recce units freely", {
  expect_false(step_cost("salt marsh", mover = "motorized")$allowed)
  expect_equal(step_cost("salt marsh", mover = "truck")$case, "8.44")
  expect_true(step_cost("salt marsh", route = "track", mover = "motorized")$allowed)
  expect_true(step_cost("salt marsh", mover = "light truck")$allowed)
  expect_true(step_cost("salt marsh", mover = "recce")$allowed)
  expect_true(step_cost("salt marsh", mover = "foot")$allowed)
  expect_false(step_cost("clear", mover = "motorized", leaving = "salt marsh")$allowed)
  expect_true(step_cost("clear", route = "track", mover = "motorized", leaving = "salt marsh")$allowed)
})

test_that("8.45: light trucks and motorcycles never enter desert, with or without a track", {
  expect_false(step_cost("desert", mover = "light truck")$allowed)
  expect_false(step_cost("desert", route = "track", mover = "motorcycle")$allowed)
  expect_false(step_cost("desert", mover = "motorcycle recce")$allowed)
  expect_true(step_cost("desert", mover = "motorized")$allowed)
})

test_that("8.46: a track halves the cost and the breakdown points of the hex and the hexside", {
  expect_equal(step_cost("rough", "ridge", route = "track", mover = "motorized")$cp, (4 + 4) / 2)
  expect_equal(step_cost("rough", "ridge", route = "track", mover = "motorized")$breakdown, (8 + 2) / 2)
  expect_equal(step_cost("clear", route = "track", mover = "foot")$cp, 1)
})

test_that("8.47: a road that is not built is a track and a railroad that is not built is nothing", {
  hexes <- tibble::tibble(hex = c("C2001", "C2002", "C2003"), terrain = "rough")
  routes <- tibble::tibble(from = c("C2001", "C2002"), to = c("C2002", "C2003"), type = c("road", "railroad"), state = "unbuilt")
  map <- campaign_map(hexes, routes = routes)
  expect_equal(route_between(map, "C2001", "C2002"), "track")
  expect_equal(route_between(map, "C2002", "C2003"), "none")
  expect_equal(path_cost(map, c("C2001", "C2002"))$cp, 2)
})

test_that("8.13: a path goes through hexes that touch", {
  jump <- path_cost(example_map(), c("C2001", "C2003"))
  expect_false(jump$allowed)
  expect_equal(jump$case, "8.13")
})

test_that("8.34: a hex entered off the road costs its terrain", {
  map <- example_map()
  on <- path_cost(map, c("C2002", "C2003"))
  off <- path_cost(map, c("C2002", "C2003"), off_road = "C2003")
  expect_equal(on$cp, 0.5)
  expect_equal(off$cp, 2)
  expect_equal(off$breakdown, 4)
})

test_that("21.23: two road hexes, rough, a ridge and clear give 15 breakdown points", {
  steps <- dplyr::bind_rows(
    step_cost("clear", route = "road"), step_cost("clear", route = "road"),
    step_cost("rough"), step_cost("clear", "ridge")
  )
  expect_equal(sum(steps$breakdown), 15)
})

test_that("21.37: in a rainstorm a road gives the breakdown points of a track", {
  expect_equal(step_cost("rough", route = "road", weather = "rainstorm")$breakdown, step_cost("rough", route = "track")$breakdown)
})

test_that("8.36: terrain shifts combat", {
  expect_equal(barrage_shift("rough"), -1)
  expect_equal(close_assault_shift("mountain"), -3)
  expect_true(assault_barred("salt marsh", motorized = TRUE))
  expect_false(assault_barred("salt marsh", motorized = FALSE))
})
