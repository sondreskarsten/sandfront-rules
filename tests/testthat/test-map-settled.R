settled_map <- function(file = test_path("settled-map.csv")) read.csv(file, colClasses = "character", na.strings = "")

side_kind <- function(feature) {
  dplyr::case_when(
    grepl("river", feature) ~ "river",
    grepl("railroad", feature) ~ "railroad",
    grepl("road", feature) ~ "road",
    feature %in% c("slope", "ridge", "escarpment") ~ "height",
    .default = feature
  )
}

pair_of <- function(from, to) paste(pmin(from, to), pmax(from, to))

test_that("every place settled on the printed sheets stands so in the map (4.6, 8.3)", {
  settled <- settled_map()
  hexes <- settled[settled$kind == "terrain", ]
  terrain <- map_hexes$terrain[match(hexes$from, map_hexes$hex)]
  expect_equal(gsub(" ", "-", terrain), hexes$printed)
  coast <- settled[settled$kind == "coastal", ]
  expect_equal(as.character(map_hexes$coastal[match(coast$from, map_hexes$hex)]), coast$printed)
  sides <- settled[!settled$kind %in% c("terrain", "coastal"), ]
  drawn <- rbind(
    data.frame(key = pair_of(map_sides$from, map_sides$to), feature = gsub(" ", "-", map_sides$feature)),
    data.frame(key = pair_of(map_routes$from, map_routes$to), feature = paste0(ifelse(map_routes$state == "unbuilt", "unfinished-", ""), map_routes$type))
  )
  drawn$kind <- side_kind(drawn$feature)
  found <- drawn$feature[match(paste(pair_of(sides$from, sides$to), sides$kind), paste(drawn$key, drawn$kind))]
  found[is.na(found)] <- "none"
  expect_equal(found, sides$printed)
})

test_that("no zone of control and no unit crosses a hexside that lies in the sea (10.21, 8.32)", {
  wet <- map_sides[map_sides$feature == "sea", ]
  expect_true(all(wet$from %in% map_hexes$hex & wet$to %in% map_hexes$hex))
  expect_true(all(map_hexes$coastal[match(c(wet$from, wet$to), map_hexes$hex)]))
  expect_false(any(pair_of(wet$from, wet$to) %in% pair_of(map_routes$from, map_routes$to)))
  map <- printed_map("D")
  step <- hexside(map, "D3424", "D3425")
  expect_false(step_cost("clear", step$feature)$allowed)
})

test_that("a coastal ship reaches every port on the map (30.14, 56.31)", {
  ports <- purrr::map_chr(locations$place[locations$port], \(port) sandfront:::port_hexes(port)[1])
  ways <- purrr::map_dbl(ports[ports %in% map_hexes$hex], \(hex) sandfront:::sea_points("Tripoli", hex))
  expect_true(all(is.finite(ways)))
})
