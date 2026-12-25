stocked_state <- function(seed) {
  set.seed(seed)
  map <- example_map()
  game <- game_new(map, strict = FALSE, logistics = TRUE)
  spots <- sample(map$hexes$hex, 6)
  classes <- c("tank", "infantry", "headquarters", "anti-air", "recce", "engineer", "artillery", "sgsu")
  for (i in 1:16) {
    nation <- sample(c("German", "Italian", "Commonwealth"), 1)
    model <- if (nation == "Commonwealth") sample(c("Matilda Mk.II", "m"), 1) else sample(c("Pz III H", "m"), 1)
    game <- add_custom_unit(game, paste(sample(c("Unit", "MG", "Heavy Weapons"), 1), i), nation, sample(spots, 1),
                            strength_of(model, sample(0:9, 1), if (model == "Pz III H") "German" else nation), category = sample(classes, 1),
                            stacking = sample(c(0, 1, 2, 3, 5), 1), trucks = sample(0:3, 3, TRUE))
  }
  for (i in 1:3) game <- add_custom_unit(game, paste("Convoy", i), "German", sample(spots, 1), trucks = sample(1:9, 3, TRUE))
  n <- nrow(game$units)
  game$units$active[sample(n, 3)] <- FALSE
  game$units$attached_to[1:4] <- game$units$unit_id[5:8]
  game$units$assigned_to[1:4] <- game$units$unit_id[5:8]
  holders <- c(NA, NA, game$units$unit_id, "Dump 1")
  rows <- 40
  game$supplies <- tibble::tibble(
    hex = sample(spots, rows, TRUE), side = sample(c("axis", "commonwealth"), rows, TRUE),
    kind = sample(c("dump", "cargo", "load", "load", "dummy", "ship", "wreck", sandfront:::supply_kinds[1]), rows, TRUE),
    holder = as.character(sample(holders, rows, TRUE)), ammunition = sample(c(0, 3, 20, Inf), rows, TRUE),
    fuel = sample(0:9, rows, TRUE) + 0, stores = sample(0:9, rows, TRUE) + 0, water = sample(0:9, rows, TRUE) + 0
  )
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = spots[1:3], kind = c("pipeline", "pipeline", "destroyed railroad"), side = "axis"))
  game
}

row_usable <- function(state, hex, side) {
  convoys <- as.character(state$units$unit_id[state$units$category == "truck"])
  which(state$supplies$hex == hex & state$supplies$side == side & !state$supplies$holder %in% convoys &
          !state$supplies$kind %in% c(sandfront:::supply_kinds, "ship", "dummy", "load", "wreck"))
}

row_stock <- function(state, hex, side) {
  here <- state$units$unit_id[state$units$active & state$units$hex == hex & state$units$side == side]
  loads <- which(state$supplies$kind == "load" & state$supplies$holder %in% as.character(here))
  rows <- state$supplies[c(row_usable(state, hex, side), loads), ]
  tibble::tibble(ammunition = sum(rows$ammunition), fuel = sum(rows$fuel), stores = sum(rows$stores), water = sum(rows$water))
}

row_load <- function(state, id) {
  me <- state$units[state$units$unit_id == id, ]
  if (me$category %in% c("truck", "sgsu", "replacement", "raider")) return(0)
  table <- dplyr::filter(state$strength, .data$unit_id == id, .data$toe > 0)
  if (nrow(table) == 0) return(0)
  heavy <- me$category == "infantry" && grepl("MG|Heavy Weapons", me$name)
  can <- \(rating) dplyr::coalesce(table[[rating]], 0) > 0
  sum(table$toe * pmax(can("barrage") * 4, can("anti_armor") * 3, can("anti_air") * 2,
                       (can("close_assault_attack") | can("close_assault_defense")) * ammunition_use(1, "assault", table$class, heavy)))
}

states <- purrr::map(1:12, stocked_state)

test_that("stock and armed hexes equal a reading row by row", {
  for (game in states) {
    hexes <- unique(game$units$hex)
    for (side in c("axis", "commonwealth")) {
      expected <- purrr::map(hexes, \(hex) row_stock(game, hex, side))
      expect_identical(purrr::map(hexes, \(hex) stock(game, hex, side)), expected)
      expect_identical(sandfront:::armed_hexes(game, hexes, side), purrr::map_dbl(expected, "ammunition") > 0)
    }
  }
})

test_that("ammunition loads and water sources equal those of each unit", {
  for (game in states) {
    units <- game$units
    loads <- purrr::map_dbl(units$unit_id, \(id) row_load(game, id))
    expect_equal(sandfront:::ammunition_loads(game, units$unit_id), loads)
    expect_equal(purrr::map_dbl(units$unit_id, \(id) ammunition_load(game, id)), loads)
    expect_identical(sandfront:::water_flows(game, units$hex, units$side),
                     purrr::map2_lgl(units$hex, units$side, \(hex, side) water_source(game, hex, side) %in% "unlimited"))
  }
})

test_that("issued ammunition is taken unit by unit from what the hex holds", {
  for (game in states) {
    game$supplies$ammunition[is.infinite(game$supplies$ammunition)] <- 7
    loads <- game$supplies$kind == "load"
    game$supplies <- game$supplies[!loads | !duplicated(game$supplies$holder) & !is.na(game$supplies$holder), ]
    given <- issue_ammunition(game)
    expect_equal(sum(given$supplies$ammunition), sum(game$supplies$ammunition))
    left <- game
    for (id in game$units$unit_id[game$units$active & !game$units$category %in% c("truck", "sgsu")]) {
      me <- left$units[left$units$unit_id == id, ]
      mine <- which(left$supplies$kind == "load" & left$supplies$holder %in% as.character(id))
      left$supplies$hex[mine] <- me$hex
      want <- row_load(left, id) - sum(left$supplies$ammunition[mine])
      shared <- row_usable(left, me$hex, me$side)
      part <- min(want, sum(left$supplies$ammunition[shared]))
      if (part <= 0) next
      due <- part
      for (row in shared[order(!is.na(left$supplies$holder[shared]))]) {
        gone <- min(due, left$supplies$ammunition[row])
        left$supplies$ammunition[row] <- left$supplies$ammunition[row] - gone
        due <- due - gone
      }
      same <- mine[left$supplies$side[mine] == me$side]
      if (length(same) > 0) left$supplies$ammunition[same] <- left$supplies$ammunition[same] + part
      else left$supplies <- dplyr::add_row(left$supplies, hex = me$hex, side = me$side, kind = "load", holder = as.character(id),
                                           ammunition = part, fuel = 0, stores = 0, water = 0)
    }
    expect_equal(given$supplies, left$supplies)
  }
})

test_that("marks, log entries and table rows are those of dplyr", {
  game <- stocked_state(1)
  game <- sandfront:::set_mark(game, c(3, 5, 7), "off road", c(1, 0, 1), "game")
  kept <- dplyr::filter(game$marks, !(.data$subject %in% c("5", "9") & .data$mark == "off road"))
  added <- dplyr::bind_rows(kept, tibble::tibble(subject = c("5", "9"), mark = "off road", value = 2, until = "stage"))
  expect_identical(sandfront:::set_mark(game, c(5, 9), "off road", 2, "stage")$marks, added)
  expect_identical(sandfront:::set_mark(game, integer(), "off road", 2, "stage")$marks, game$marks)
  expect_identical(tail(sandfront:::set_mark(game, 5, "stopped")$marks$until, 1), "segment")
  expect_error(sandfront:::set_mark(game, 5, "stopped", 1, "week"))
  logged <- sandfront:::note(game, "8.0", c("one", "two"), " lines")
  expect_identical(nrow(logged$log), nrow(game$log) + 2L)
  expect_identical(tail(logged$log$text, 2), c("one lines", "two lines"))
  rows <- c(4, NA, 2)
  expect_identical(sandfront:::pick_rows(game$units, rows), game$units[rows, ])
  expect_identical(sandfront:::pick_rows(game$units, integer()), game$units[0, ])
  changed <- game$units
  changed$hex[2:3] <- "C2001"
  expect_identical(sandfront:::set_cells(game$units, "hex", 2:3, "C2001"), changed)
  wider <- list(hex = "C2001", extra = 1)
  expect_identical(sandfront:::add_rows(game$supplies, wider), dplyr::bind_rows(game$supplies, tibble::as_tibble(wider)))
})

test_that("rulings given to a function last until it returns", {
  ruled <- function(state) {
    sandfront:::local_rulings(state)
    sandfront:::active_rulings()$F102
  }
  game <- set_rulings(stocked_state(1), F102 = "B")
  before <- sandfront:::active_rulings()
  expect_identical(ruled(game), "B")
  expect_identical(sandfront:::active_rulings(), before)
})

test_that("a zone of control follows ammunition and the hexes around it", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Foot", "German", "C2104", strength_of("m", 9, "German"), stacking = 3)
  expect_identical(controlled_hexes(game, "axis"), character())
  armed <- add_dump(game, "C2104", "axis", ammunition = 5)
  expect_true(length(controlled_hexes(armed, "axis")) > 0)
  carried <- game
  carried$supplies <- tibble::add_row(carried$supplies, hex = "C2001", side = "axis", kind = "load", holder = as.character(game$units$unit_id), ammunition = 5, fuel = 0, stores = 0, water = 0)
  expect_identical(controlled_hexes(carried, "axis"), controlled_hexes(armed, "axis"))
  shut <- armed
  shut$map$sides <- dplyr::bind_rows(shut$map$sides, tibble::tibble(from = "C2104", to = hex_neighbours("C2104"), feature = "sea"))
  expect_identical(controlled_hexes(shut, "axis"), character())
  expect_identical(controlled_hexes(armed, "axis"), controlled_hexes(carried, "axis"))
})
