scan_sides <- function(map, a, b) {
  rows <- map$sides[(map$sides$from == a & map$sides$to == b) | (map$sides$from == b & map$sides$to == a), ]
  sloped <- rows$feature %in% c("slope", "escarpment")
  as.character(ifelse(sloped, paste(ifelse(rows$from == a, "down", "up"), rows$feature), rows$feature))
}

scan_route <- function(map, a, b) {
  rows <- map$routes[(map$routes$from == a & map$routes$to == b) | (map$routes$from == b & map$routes$to == a), ]
  type <- ifelse(rows$state == "open", rows$type, ifelse(rows$type == "road", "track", NA))
  c(intersect(c("road", "track", "railroad"), type), "none")[1]
}

neighbour_pairs <- function(map, hexes) {
  purrr::map(hexes, \(a) tibble::tibble(a = a, b = intersect(hex_neighbours(a), map$hexes$hex))) |> purrr::list_rbind()
}

test_that("hex names, columns and rows keep their values", {
  expect_identical(hex_xy(c("C4807", "A4834", "B4801")), tibble::tibble(x = c(73, 34, 34), y = c(48L, 48L, 48L)))
  expect_identical(hex_name(c(73, 34, 1, 165), c(48, 48, 0, 60)), c("C4807", "B4801", "A0001", "E6033"))
  expect_identical(hex_id(c("A4834", "B4801", "D0134", "E0134", "Cairo", NA, "C480")), c("B4801", "B4801", "E0101", "E0134", "Cairo", NA, "C480"))
  expect_identical(hex_id(character()), character())
  expect_identical(hex_distance(c("A4834", "C4807", "E0101"), c("B4801", "C4321", "A0101")), c(0, 16, 132))
  expect_identical(hex_neighbours("A4834"), c("B4802", "B4902", "B4901", "A4833", "B4701", "B4702"))
  expect_identical(hex_ring("C2001", 1), c("B2033", "C1901", "C2001", "C2101", "C1902", "C2002", "C2102"))
  expect_identical(hex_ring("C2001", 0), "C2001")
})

test_that("every hex is one step from its neighbours and rings hold the hexes within the radius", {
  set.seed(5)
  hexes <- sprintf("%s%02d%02d", sample(LETTERS[2:4], 200, TRUE), sample(1:60, 200, TRUE), sample(1:34, 200, TRUE))
  for (hex in hexes[1:60]) {
    around <- hex_neighbours(hex)
    expect_length(around, 6)
    expect_true(all(hex_distance(hex, around) == 1))
    expect_setequal(hex_ring(hex, 1), c(hex_id(hex), around))
  }
  expect_identical(hex_distance(hexes, rev(hexes)), hex_distance(rev(hexes), hexes))
  expect_identical(hex_id(hex_id(hexes)), hex_id(hexes))
  expect_true(all(hex_same(hexes, hex_id(hexes))))
})

test_that("hexsides and routes of the example map equal a plain search of its tibbles", {
  map <- example_map()
  pairs <- neighbour_pairs(map, map$hexes$hex)
  expect_identical(purrr::map2(pairs$a, pairs$b, \(a, b) hexside(map, a, b)$feature), purrr::map2(pairs$a, pairs$b, \(a, b) scan_sides(map, a, b)))
  expect_identical(purrr::map2_chr(pairs$a, pairs$b, \(a, b) route_between(map, a, b)), purrr::map2_chr(pairs$a, pairs$b, \(a, b) scan_route(map, a, b)))
  expect_identical(hexside(map, "C2104", "C2105"), tibble::tibble(feature = "ridge"))
  expect_identical(hexside(map, "C2108", "C2107")$feature, "up slope")
  expect_identical(hexside(map, "C2207", "C2208")$feature, "down escarpment")
  expect_identical(hexside(map, "C2001", "C2310"), tibble::tibble(feature = character()))
  expect_identical(route_between(map, "C2003", "C2002"), "road")
  expect_identical(route_between(map, "C2208", "C2207"), "track")
  expect_identical(route_between(map, "C2101", "C2102"), "none")
  expect_identical(hex_terrain(map, c("C2106", "C1905", "C2001")), c("rough", "salt marsh", "major city"))
  expect_error(hex_terrain(map, "C4807"), "The map has no hex C4807.")
})

test_that("hexsides and routes of the printed map equal a plain search of its tibbles", {
  map <- printed_map()
  sides <- map$sides[unique(round(seq(1, nrow(map$sides), length.out = 40))), ]
  links <- map$routes[unique(round(seq(1, nrow(map$routes), length.out = 40))), ]
  pairs <- dplyr::bind_rows(
    tibble::tibble(a = c(sides$from, sides$to, links$from, links$to), b = c(sides$to, sides$from, links$to, links$from)),
    neighbour_pairs(map, map$hexes$hex[unique(round(seq(1, nrow(map$hexes), length.out = 30)))])
  )
  expect_identical(purrr::map2(pairs$a, pairs$b, \(a, b) hexside(map, a, b)$feature), purrr::map2(pairs$a, pairs$b, \(a, b) scan_sides(map, a, b)))
  expect_identical(purrr::map2_chr(pairs$a, pairs$b, \(a, b) route_between(map, a, b)), purrr::map2_chr(pairs$a, pairs$b, \(a, b) scan_route(map, a, b)))
  some <- map$hexes[unique(round(seq(1, nrow(map$hexes), length.out = 50))), ]
  expect_identical(purrr::map_chr(some$hex, \(hex) hex_terrain(map, hex)), some$terrain)
  expect_identical(hex_terrain(map, some$hex), some$terrain)
})

test_that("a changed map is looked up afresh", {
  map <- example_map()
  expect_identical(route_between(map, "C2002", "C2003"), "road")
  unbuilt <- map
  unbuilt$routes$state[unbuilt$routes$from == "C2002" & unbuilt$routes$type == "road"] <- "unbuilt"
  expect_identical(route_between(unbuilt, "C2002", "C2003"), "track")
  expect_identical(path_cost(unbuilt, c("C2002", "C2003"))$cp, 1)
  gone <- unbuilt
  gone$routes$state[gone$routes$from == "C2002"] <- "destroyed"
  expect_identical(route_between(gone, "C2002", "C2003"), "track")
  bare <- map
  bare$routes <- bare$routes[0, ]
  expect_identical(route_between(bare, "C2002", "C2003"), "none")
  expect_identical(path_cost(bare, c("C2002", "C2003"))$cp, 2)
  ridged <- map
  ridged$sides$feature[1] <- "escarpment"
  expect_identical(hexside(ridged, "C2105", "C2104")$feature, "up escarpment")
  expect_identical(path_cost(ridged, c("C2105", "C2104"))$case, "8.42")
  rough <- map
  rough$hexes$terrain[rough$hexes$hex == "C2003"] <- "rough"
  expect_identical(hex_terrain(rough, "C2003"), "rough")
  for (other in list(unbuilt, gone, bare, ridged, rough, map)) {
    expect_identical(route_between(map, "C2002", "C2003"), "road")
    expect_identical(path_cost(map, c("C2002", "C2003"))$cp, 0.5)
    expect_identical(hex_terrain(other, "C2001"), "major city")
  }
})

test_that("path costs on the example map keep their values", {
  map <- example_map()
  path <- c("C1902", "C1903", "C1904", "C1905", "C1906", "C1907", "C2007", "C2107", "C2108", "C2208", "C2207")
  on_foot <- path_cost(map, path, "foot")
  expect_identical(on_foot$from, head(path, -1))
  expect_identical(on_foot$to, tail(path, -1))
  expect_identical(on_foot$cp, c(2.5, 1, 1.5, 1, 1.5, 2, 2, 3, 2, 4.5))
  expect_identical(on_foot$breakdown, rep(0, 10))
  expect_identical(on_foot$allowed, rep(TRUE, 10))
  expect_identical(on_foot$case, rep(NA_character_, 10))
  motorized <- path_cost(map, path, "motorized")
  expect_identical(motorized$cp, c(4, 1, 1, 1, 3, 2, 2, 4, 2, NA))
  expect_identical(motorized$breakdown, c(2.5, 3, 3, 2, 6, 4, 4, 6, 4, NA))
  expect_identical(motorized$case, c(rep(NA, 9), "8.42"))
  expect_identical(path_cost(map, path, "light truck")$breakdown, c(2.5, 3, 3, 2, 6, 5, 5, 8, 5, NA))
  storm <- path_cost(map, path, "truck", list(kind = "rainstorm", sections = "C"),
                     tibble::tibble(hex = c("C1904", "C2107"), kind = c("enemy", "friendly")), cpa = 15, off_road = "C1903")
  expect_identical(storm$cp, c(NA, 16, 1, 1, NA, 2, 6, 4, 2, NA))
  expect_identical(storm$breakdown, c(NA, 5, 3, 2, NA, 4, 4, 6, 4, NA))
  expect_identical(storm$case, c("29.57", NA, NA, NA, "29.55", NA, NA, NA, NA, "8.42"))
  expect_identical(path_cost(map, path, "motorized"), motorized)
  expect_identical(path_cost(map, "C2001"), tibble::tibble(from = character(), to = character(), cp = numeric(), breakdown = numeric(),
                                                           allowed = logical(), case = character()))
  expect_identical(path_cost(map, c("B2034", "C2003"))[c("from", "cp", "allowed", "case")],
                   tibble::tibble(from = "C2001", cp = NA_real_, allowed = FALSE, case = "8.13"))
})

test_that("reachable hexes and cheapest paths on the example map keep their values", {
  map <- example_map()
  reach <- reachable_hexes(map, "C2004", 3, avoid = "C2104", stop_at = "C2005")
  expect_identical(reach$hex, c("C2004", "C2005", "C2003", "C2002", "C2001", "C2105", "C1904", "C2103", "C1903", "C2102", "C1902", "C1905"))
  expect_identical(reach$cp, c(0, 0.5, 0.5, 1, 1.5, 2, 2, 2.5, 2.5, 3, 3, 3))
  expect_identical(cheapest_path(map, "C1801", "C2310", mover = "truck"),
                   c("C1801", "C1902", "C2001", "C2002", "C2003", "C2004", "C2005", "C2006", "C2007", "C2008", "C2109", "C2209", "C2310"))
  expect_null(cheapest_path(map, "C2001", "C2010", budget = 2))
  steps <- path_cost(map, cheapest_path(map, "C2004", "C1902"))
  expect_identical(sum(steps$cp), reach$cp[reach$hex == "C1902"])
})

test_that("zones of control follow the game and repeat for an unchanged game", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Brigade", "German", "C2104", strength_of("Pz III H", 9), stacking = 2)
  first <- controlled_hexes(game, "axis")
  expect_setequal(first, hex_neighbours("C2104"))
  expect_identical(controlled_hexes(game, "axis"), first)
  expect_length(controlled_hexes(game, "commonwealth"), 0)
  moved <- edit_unit(game, "Brigade", hex = "C2208")
  expect_setequal(controlled_hexes(moved, "axis"), setdiff(hex_neighbours("C2208"), "C2207"))
  expect_length(controlled_hexes(edit_unit(game, "Brigade", cohesion = -26), "axis"), 0)
  expect_identical(controlled_hexes(game, "axis"), first)
  stormy <- game
  stormy$weather <- list(kind = "rainstorm", sections = "C")
  wet <- game
  wet$map$sides <- dplyr::bind_rows(wet$map$sides, tibble::tibble(from = "C2104", to = "C2103", feature = "wadi"))
  expect_setequal(controlled_hexes(wet, "axis"), first)
  wet$weather <- stormy$weather
  expect_setequal(controlled_hexes(wet, "axis"), setdiff(first, "C2103"))
  expect_setequal(controlled_hexes(stormy, "axis"), first)
  logged <- game
  logged$log <- dplyr::bind_rows(logged$log, logged$log[0, ])
  expect_identical(controlled_hexes(logged, "axis"), first)
})
