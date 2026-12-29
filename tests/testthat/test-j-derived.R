# 9.21, 19.12, 19.13: attached is what shares the hex of its parent
row_beside <- function(state) {
  purrr::map_lgl(seq_len(nrow(state$units)), \(i) {
    over <- match(state$units$attached_to[i], state$units$unit_id)
    !is.na(over) && state$units$hex[over] == state$units$hex[i]
  })
}

row_attached <- function(state, id) {
  beside <- row_beside(state)
  repeat {
    more <- state$units$unit_id[state$units$active & beside & state$units$attached_to %in% id]
    all <- union(id, more)
    if (length(all) == length(id)) return(id)
    id <- all
  }
}

row_top <- function(state, id) {
  units <- state$units
  for (step in seq_len(nrow(units))) {
    row <- match(id, units$unit_id)
    over <- match(units$attached_to[row], units$unit_id)
    if (is.na(over) || !units$active[row] || units$hex[over] != units$hex[row]) return(id)
    id <- units$unit_id[over]
  }
  id
}

row_walkers <- function(state, id) {
  dplyr::filter(state$strength, .data$unit_id == id, .data$toe > 0, .data$class %in% c("infantry", "engineer", "construction") & .data$cpa <= 10 | .data$cpa == 0)
}

# 8.95, 8.96: hand out the trucks of the highest formation in the hex one after the other, guns first
row_formation_trucks <- function(state, id) {
  top <- row_top(state, id)
  family <- purrr::keep(state$units$unit_id, \(other) row_top(state, other) == top)
  rows <- state$units[match(family, state$units$unit_id), ]
  walkers <- purrr::map(family, \(other) row_walkers(state, other))
  towed <- purrr::map_lgl(walkers, \(table) nrow(table) > 0 && all(table$cpa == 0))
  toe <- purrr::map_dbl(walkers, \(table) sum(table$toe))
  left <- c(light = sum(rows$light), medium = sum(rows$medium), heavy = sum(rows$heavy))
  all_points <- left
  for (type in c("medium", "heavy")) {
    used <- min(left[[type]], max(0, sum(toe[towed]) - (sum(all_points[c("medium", "heavy")]) - sum(left[c("medium", "heavy")]))))
    left[[type]] <- left[[type]] - used
  }
  towing <- sum(all_points[c("medium", "heavy")]) - sum(left[c("medium", "heavy")])
  list(enough = towing >= sum(toe[towed]) && sum(left * c(0.5, 1, 2)) >= sum(toe[!towed]), points = all_points)
}

row_cpa <- function(state, unit) {

  id <- sandfront:::find_unit(state, unit)
  parts <- row_attached(state, id)
  own <- purrr::map_dbl(parts, \(part) {
    row <- sandfront:::unit_of(state, part)
    # 31.0, item 1: the Rommel counter has an allowance of 60
    if (row$name == "Rommel" && row$side == "axis") return(60)
    points <- c(light = row$light, medium = row$medium, heavy = row$heavy)
    if (row$category == "raider") return(raider_limits(stringr::str_extract(row$name, "LRDG|Almasy|Layforce|SAS"))$cpa)
    if (row$category == "truck") return(if (points[["medium"]] + points[["heavy"]] > 0) 30 else 40)
    table <- dplyr::filter(state$strength, .data$unit_id == part, .data$toe > 0)
    type <- unit_types[unit_types$nation == row$nation & unit_types$id_code %in% row$id_code, ]
    if (any(type$keeps_cpa %in% TRUE)) return(as.numeric(type$cpa[type$keeps_cpa %in% TRUE]))
    if (nrow(table) == 0) {
      type <- unit_types[unit_types$nation == row$nation & unit_types$id_code %in% row$id_code, ]
      return(if (nrow(type) == 1) as.numeric(type$cpa) else if (row$category == "sgsu") sgsu_cpa(row$nation, row$id_code) else Inf)
    }
    on_foot <- table$class %in% c("infantry", "engineer", "construction") & table$cpa <= 10 | table$cpa == 0
    if (any(on_foot)) {
      guns <- all(table$cpa[on_foot] == 0)
      room <- sum(points * if (guns) c(0, 1, 1) else c(0.5, 1, 2))
      pool <- row_formation_trucks(state, part)
      alone <- room >= sum(table$toe[on_foot])
      if (alone || pool$enough) {
        if (!alone) points <- pool$points
        used <- names(points)[points > 0]
        carried <- min(purrr::map_dbl(used, \(type) truck_cpa(type, 1, if (guns) "guns" else "infantry")), na.rm = TRUE)
        return(min(c(carried, table$cpa[!on_foot])))
      }
    }
    min(table$cpa)
  })
  slowest <- min(own)
  cpa <- if (is.finite(slowest)) slowest else 30
  if (sandfront:::with_rommel(state, id)) cpa + 5 else cpa
}
row_mover <- function(state, unit) {

  id <- sandfront:::find_unit(state, unit)
  parts <- row_attached(state, id)
  rows <- state$units[match(parts, state$units$unit_id), ]
  if (row_cpa(state, id) <= 10) return("foot")
  if (any(rows$category == "truck")) return(if (sum(rows$medium + rows$heavy) > 0) "truck" else "light truck")
  if (sum(rows$light) > 0 && any(rows$category %in% c("infantry", "engineer"))) return("light truck")
  if (all(rows$category == "recce")) "recce" else "motorized"
}
row_leads <- function(state, id) {
  rows <- match(row_attached(state, id), state$units$unit_id)
  any(!state$units$category[rows] %in% sandfront:::non_combat & state$units$hex[rows] == state$units$hex[match(id, state$units$unit_id)])
}
row_points <- function(state, hex = "C2002", side = NULL, road = FALSE, units = NULL) {

  hex <- sandfront:::hex_id(hex)
  here <- dplyr::filter(state$units, .data$active, .data$hex == .env$hex, !row_beside(state) | !.data$attached_to %in% state$units$unit_id[state$units$active])
  if (!is.null(side)) here <- dplyr::filter(here, .data$side == .env$side)
  if (!is.null(units)) here <- dplyr::filter(here, .data$unit_id %in% .env$units)
  if (nrow(here) == 0) return(0)
  place <- state$map$hexes$place[match(hex, state$map$hexes$hex)]
  fields <- state$works$kind[state$works$hex == hex]
  free <- max(free_anti_air(c(place %|na|% "other", fields, "other")))
  with <- purrr::map_dbl(here$unit_id, \(id) row_leads(state, id))
  towed <- purrr::map_lgl(here$unit_id, \(id) {
    table <- sandfront:::strength_in(state, id)
    nrow(table) > 0 && all(table$cpa == 0) && row_cpa(state, id) == 0
  })
  value <- stacking_value(here$stacking, here$headquarters, with, here$garrison %in% hex, towed)
  value[here$category %in% c("truck", "sgsu", "replacement")] <- 0
  flak <- which(here$category == "anti-air")
  spared <- flak[order(-value[flak])][seq_len(min(length(flak), free))]
  value[spared] <- 0
  points <- sum(sandfront:::strength_in(state, here$unit_id[here$category == "replacement"])$toe)
  trucks <- dplyr::filter(here, .data$category == "truck")
  sum(value) + ceiling(points / 5) + if (road) 0.5 * ceiling(sum(trucks$light + trucks$medium + trucks$heavy) / 5) else 0
}
row_ok <- function(state, hex = "C2002", extra = 0) {

  hex <- sandfront:::hex_id(hex)
  spot <- state$map$hexes[match(hex, state$map$hexes$hex), ]
  if (is.na(spot$hex)) return(TRUE)
  here <- dplyr::filter(state$units, .data$active, .data$hex == .env$hex, !row_beside(state) | !.data$attached_to %in% state$units$unit_id[state$units$active])
  small <- sum(here$stacking == 0 & !here$headquarters & !here$category %in% c("truck", "sgsu", "replacement") & is.na(here$assigned_to))
  row_points(state, hex) + extra <= stacking_limit(spot$terrain) && small <= zero_point_limit(spot$place %in% "major city")
}

row_zone <- function(state, side) {
  units <- state$units[state$units$active & state$units$side == side & sandfront:::on_map(state$units$hex), ]
  combat <- !units$category %in% sandfront:::non_combat | purrr::map_lgl(units$unit_id, \(id) row_leads(state, id))
  units <- units[combat & !units$category %in% c("truck", "sgsu", "replacement", "raider") & units$cohesion > -26, ]
  blocked <- c("sea", "major river", "lake", "up escarpment", "down escarpment")
  purrr::map(split(units, units$hex), \(able) {
    here <- able$hex[1]
    armed <- !state$options$logistics || sandfront:::stock(state, here, side)$ammunition > 0
    points <- raw_points(sandfront:::strength_in(state, able$unit_id), "close_assault_defense")
    inside <- purrr::map_dbl(able$unit_id, \(id) sum(able$stacking[able$attached_to %in% id]))
    stacking <- sum(pmax(able$stacking, inside)[!able$attached_to %in% able$unit_id])
    if (!exerts_zoc(stacking, points, max(able$cohesion), armed)) return(NULL)
    movers <- unique(purrr::map_chr(able$unit_id, \(id) row_mover(state, id)))
    purrr::keep(intersect(hex_neighbours(here), state$map$hexes$hex), \(there) {
      !any(hexside(state$map, here, there)$feature %in% blocked) &&
        any(purrr::map_lgl(movers, \(m) path_cost(state$map, c(here, there), m, state$weather)$allowed))
    })
  }) |>
    unlist() |>
    unique() |>
    as.character()
}

row_duty <- function(state) {
  side <- sandfront:::phasing_side(state)
  other <- setdiff(c("axis", "commonwealth"), side)
  units <- state$units[state$units$active, ]
  mine <- units[units$side == side & !units$pinned & !units$category %in% c(sandfront:::non_combat, "artillery", "anti-tank", "anti-air"), ]
  foes <- units[units$side == other, ]
  foes <- foes[!foes$category %in% sandfront:::non_combat | purrr::map_lgl(foes$unit_id, \(id) row_leads(state, id)), ]
  purrr::keep(unique(foes$hex), \(foe) {
    alone <- state
    alone$units <- state$units[state$units$side == side | state$units$hex == foe, ]
    any(mine$hex %in% row_zone(alone, other))
  })
}

`%|na|%` <- function(x, y) ifelse(is.na(x), y, x)

mixed_state <- function(seed, logistics = FALSE) {
  set.seed(seed)
  map <- example_map()
  game <- game_new(map, strict = FALSE, logistics = logistics)
  land <- setdiff(map$hexes$hex, "C1905")
  for (i in 1:24) {
    axis <- i %% 2 == 0
    model <- if (axis) sample(c("Pz III H", "m"), 1) else sample(c("Matilda Mk.II", "m"), 1)
    nation <- if (axis) "German" else "Commonwealth"
    spots <- land[seq_along(land) %% 2 == axis][1:12]
    game <- add_custom_unit(game, paste("Unit", i), nation, sample(spots, 1), strength_of(model, sample(0:9, 1), nation),
                            category = sample(c("tank", "infantry", "headquarters", "anti-air", "recce", "engineer", "artillery", "anti-tank"), 1),
                            stacking = sample(c(0, 1, 2, 3, 5), 1), trucks = sample(0:6, 3, TRUE))
  }
  for (i in 1:3) game <- add_custom_unit(game, paste("Convoy", i), "German", sample(land, 1), trucks = sample(0:9, 3, TRUE))
  game <- add_custom_unit(game, "Rommel", "German", game$units$hex[2], category = "headquarters", stacking = 0)
  n <- nrow(game$units)
  child <- sample(n, 9)
  parent <- sample(n, 9)
  own <- child != parent & game$units$side[child] == game$units$side[parent]
  game$units$attached_to[child[own]] <- game$units$unit_id[parent[own]]
  together <- child[own][stats::runif(sum(own)) < 0.6]
  game$units$hex[together] <- game$units$hex[match(game$units$attached_to[together], game$units$unit_id)]
  game$units$active[sample(n, 3)] <- FALSE
  game$units$cohesion[sample(n, 6)] <- c(-30, -26, -25, -10, 0, 3)
  game$units$pinned[sample(n, 3)] <- TRUE
  game$units$garrison[sample(n, 2)] <- game$units$hex[sample(n, 2)]
  game$weather <- list(kind = sample(c("normal", "rainstorm", "sandstorm"), 1), sections = "C")
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = sample(land, 3), kind = c("airfield", "landing strip", "minefield"), side = "axis"))
  if (logistics) {
    stocked <- unique(game$units$hex)[1:6]
    for (hex in stocked) game <- add_dump(game, hex, side = game$units$side[match(hex, game$units$hex)], ammunition = sample(c(0, 50), 1))
  }
  game$clock$player_a <- "axis"
  game$clock$step <- which(sequence_of_play(logistics)$key == "assault")[1]
  sandfront:::mark_rommel_stack(game)
}

expect_same_facts <- function(game) {
  ids <- game$units$unit_id
  expect_identical(purrr::map_dbl(ids, \(id) unit_cpa(game, id)), purrr::map_dbl(ids, \(id) row_cpa(game, id)))
  expect_identical(purrr::map_chr(ids, \(id) unit_mover(game, id)), purrr::map_chr(ids, \(id) row_mover(game, id)))
  hexes <- unique(game$units$hex)
  expect_equal(purrr::map_dbl(hexes, \(hex) stack_points(game, hex)), purrr::map_dbl(hexes, \(hex) row_points(game, hex)))
  some <- ids[seq(1, length(ids), 2)]
  expect_equal(purrr::map_dbl(hexes, \(hex) stack_points(game, hex, side = "axis", road = TRUE, units = some)),
               purrr::map_dbl(hexes, \(hex) row_points(game, hex, side = "axis", road = TRUE, units = some)))
  fine <- purrr::map_lgl(hexes, \(hex) row_ok(game, hex))
  expect_identical(purrr::map_lgl(hexes, \(hex) stack_ok(game, hex)), fine)
  placed <- unique(game$units$hex[game$units$active])
  expect_identical(overstacked(game)$hex, placed[!fine[match(placed, hexes)]])
  for (side in c("axis", "commonwealth")) expect_identical(controlled_hexes(game, side), row_zone(game, side))
  expect_identical(duty_to_attack(game), row_duty(game))
}

test_that("whole-table facts equal the unit by unit reading of the rules", {
  for (seed in 1:25) expect_same_facts(mixed_state(seed))
})

test_that("whole-table facts equal the unit by unit reading with logistics", {
  for (seed in 26:40) expect_same_facts(mixed_state(seed, logistics = TRUE))
})

test_that("facts follow every change of the game", {
  game <- mixed_state(3)
  expect_same_facts(game)
  changed <- game
  changed$strength$toe[5] <- 0
  expect_same_facts(changed)
  changed$units$active[4] <- !changed$units$active[4]
  expect_same_facts(changed)
  changed$marks <- changed$marks[0, ]
  expect_same_facts(changed)
  changed$works <- changed$works[0, ]
  expect_same_facts(changed)
  changed$weather <- list(kind = "rainstorm", sections = "C")
  expect_same_facts(changed)
  changed$map$sides$feature[1] <- "sea"
  expect_same_facts(changed)
  expect_same_facts(game)
})

test_that("units attached to each other are read once", {
  game <- mixed_state(4)
  game$units$attached_to[1] <- game$units$unit_id[3]
  game$units$attached_to[3] <- game$units$unit_id[1]
  expect_same_facts(game)
})

test_that("a unit attached to a formation in another hex is no part of the enemy there", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("HQ", "German", "C2104", strength_of("m", 9, "German"), category = "headquarters", stacking = 3) |>
    add_custom_unit("Rec", "German", "C2208", strength_of("Pz III H", 2)) |>
    add_custom_unit("Foot", "Commonwealth", "C2103", strength_of("m", 6, "Commonwealth"))
  game$units$attached_to[2] <- game$units$unit_id[1]
  game$clock$player_a <- "commonwealth"
  game$clock$step <- which(sequence_of_play()$key == "assault")[1]
  # 3.33, 19.12: a headquarters whose units stand elsewhere has none attached and exerts no zone.
  expect_false("C2103" %in% controlled_hexes(game, "axis"))
  expect_identical(duty_to_attack(game), character())
  expect_same_facts(game)
  game$units$hex[2] <- "C2104"
  expect_identical(duty_to_attack(game), "C2104")
  expect_same_facts(game)
})
