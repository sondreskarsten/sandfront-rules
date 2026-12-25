test_that("hexes on two map sheets get one name", {
  hexes <- c(outer(outer(LETTERS[1:5], sprintf("%02d", c(0, 1, 34, 60)), paste0), sprintf("%02d", 0:99), paste0), "Malta", NA)
  known <- grepl("^[A-E]\\d{4}$", hexes)
  named <- hexes
  named[known] <- sandfront:::hex_name(sandfront:::hex_column(hexes[known]), sandfront:::hex_row(hexes[known]))
  expect_identical(sandfront:::hex_id(hexes), named)
})

test_that("travel costs kept from one kind of weather do not serve another", {
  map <- example_map()
  skies <- list(list(kind = "normal", sections = LETTERS[1:5]), list(kind = "rainstorm", sections = "C"), list(kind = "sandstorm", sections = "C"),
                list(kind = "rainstorm", sections = "A"), list(kind = "sandstorm", sections = c("A", "D")))
  fields <- tibble::tibble(hex = c("C2002", "C2103"), kind = c("enemy", "friendly"))
  alone <- function(weather, minefields, mover) {
    fresh <- map
    fresh$hexes$name[1] <- paste("fresh", stats::runif(1))
    reachable_hexes(fresh, "C2002", 12, mover = mover, weather = weather, minefields = minefields, cpa = 15)
  }
  for (mover in c("foot", "motorized", "truck")) {
    for (mines in list(NULL, fields, fields[2, ])) {
      for (weather in skies) {
        expect_identical(reachable_hexes(map, "C2002", 12, mover = mover, weather = weather, minefields = mines, cpa = 15), alone(weather, mines, mover))
      }
    }
  }
  storm <- path_cost(map, c("C2002", "C2003"), "motorized", skies[[3]])$cp
  expect_true(storm > path_cost(map, c("C2002", "C2003"), "motorized", skies[[1]])$cp)
})

test_that("an enemy minefield costs each unit its own allowance", {
  map <- example_map()
  mines <- tibble::tibble(hex = "C2003", kind = "enemy")
  slow <- path_cost(map, c("C2002", "C2003"), "motorized", minefields = mines, cpa = 15)$cp
  fast <- path_cost(map, c("C2002", "C2003"), "motorized", minefields = mines, cpa = 30)$cp
  expect_identical(fast - slow, 15)
})

test_that("the front line follows the Axis units", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("One", "German", "C2104", strength_of("m", 6, "German")) |>
    add_custom_unit("Two", "German", "C2208", strength_of("m", 6, "German"))
  line <- function(state) {
    axis <- unique(state$units$hex[state$units$active])
    east <- unlist(purrr::map(axis, \(hex) Filter(\(near) hex_xy(near)$x > hex_xy(hex)$x, hex_neighbours(hex))))
    union(setdiff(unique(east), axis), c("E3002", "E2805", "E2403"))
  }
  expect_identical(sandfront:::front_line(game), line(game))
  moved <- edit_unit(game, "Two", hex = "C2105")
  expect_identical(sandfront:::front_line(moved), line(moved))
  gone <- edit_unit(game, "One", active = FALSE)
  expect_identical(sandfront:::front_line(gone), line(gone))
  expect_identical(sandfront:::front_line(game), line(game))
})

test_that("facts change with cargo, Rommel and the hex of a unit", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Foot", "German", "C2104", strength_of("m", 6, "German"), trucks = c(0, 6, 0)) |>
    add_custom_unit("Rommel", "German", "C2104", category = "headquarters", stacking = 0)
  foot <- game$units$unit_id[1]
  expect_identical(unit_mover(game, foot), "motorized")
  loaded <- game
  loaded$supplies <- tibble::add_row(loaded$supplies, hex = "C2104", side = "axis", kind = "cargo", holder = as.character(foot),
                                     ammunition = 0, fuel = 0, stores = 1000, water = 0)
  expect_identical(unit_mover(loaded, foot), "foot")
  led <- sandfront:::mark_rommel_stack(game)
  expect_identical(unit_cpa(led, foot), unit_cpa(game, foot) + 5)
  led$units$hex[1] <- "C2208"
  expect_identical(unit_cpa(led, foot), unit_cpa(game, foot))
  expect_identical(unit_mover(game, foot), "motorized")
})
