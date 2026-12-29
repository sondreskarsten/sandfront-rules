#' Cost of a step
#'
#' `step_cost()` gives the capability points and breakdown points for entering a
#' hex across one hexside (8.3, 8.4, 8.37, 21.21, 26.2, 29.4, 29.5, 29.58). The cost depends on the kind of unit and on the hex
#' and the hexside (8.31), and some steps are closed to some units (8.32). A road
#' replaces the hex cost and cancels hexsides (8.33). A track halves hex and
#' hexside costs and breakdown points (8.46 with the errata to 8.37), except for
#' a vehicle going down an escarpment, which pays 8 points and collects 6
#' breakdown points and never goes up (8.42). Slopes and escarpments have an
#' upper and a lower side and ridges none (8.35); all units cross slopes and
#' ridges (8.43). A wadi costs every unit points and a vehicle 8 breakdown
#' points, 4 by track and the road rate by road; in a rainstorm it is crossed
#' only by road, for 2 points more (8.41). Vehicles other than light trucks, recce
#' units and motorcycles enter and leave a salt marsh only by road or track
#' (8.44), and light trucks and motorcycles never enter desert (8.45). Villages,
#' birs and oases cost what the terrain of their hex costs (8.48). In a rainstorm
#' a road gives the breakdown points of a track (21.37). Prohibited steps return
#' `allowed = FALSE` and the case. In a rainstorm the delta can be neither entered
#' nor left (29.58).
#'
#' No hex costs less than half a point (8.31). A road or a railroad carries every
#' unit over the major river without the points for the river, because it is a
#' bridge. By rail through a swamp the other hexsides still count.
#'
#' Whether a road lifts the ban on vehicles crossing an escarpment is open point
#' F102, and the cost of an enemy minefield with engineers is F36.
#'
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F152 (verified): Is a light truck point that moves along a track 'off-road' for the extra breakdown
#'   point of chart 54.2? Played, reading B: yes: only a road is a road. Reading A: no:
#'   off-road is movement along neither road nor track.
#' * F163 (inferred): What does a road through swamp cost in a rainstorm? Played, reading A: as a track
#'   through clear terrain. Reading B: it is closed.
#' @param terrain Terrain of the hex entered.
#' @param sides Features of the hexside crossed, as [hexside()] names them.
#' @param route `"road"`, `"track"`, `"railroad"` or `"none"`.
#' @param mover `"foot"`, `"motorized"`, `"recce"`, `"motorcycle"`,
#'   `"motorcycle recce"`, `"light truck"` or `"truck"`.
#' @param weather Weather in the hex.
#' @param minefield `"none"`, `"friendly"` or `"enemy"`.
#' @param engineers Whether engineers go along (26.24).
#' @param cpa Basic capability point allowance, for enemy minefields.
#' @param leaving Terrain of the hex that is left.
#'
#' @returns A tibble with `cp`, `breakdown`, `allowed` and `case`.
#' @family movement
#' @export
#' @examples
#' step_cost("rough", "ridge", mover = "motorized")
#' step_cost("rough", "ridge", route = "track", mover = "motorized")
#' step_cost("clear", "wadi", weather = "rainstorm")
step_cost <- function(terrain = "clear", sides = character(), route = "none", mover = "motorized",
                      weather = "normal", minefield = "none", engineers = FALSE, cpa = 20, leaving = "clear") {
  foot <- mover == "foot"
  vehicle <- !foot
  rain <- weather == "rainstorm"
  row <- function(name) sandfront::terrain[match(name, sandfront::terrain$terrain), ]
  no <- function(case) tibble(cp = NA_real_, breakdown = NA_real_, allowed = FALSE, case = case)
  sides <- setdiff(sides, "none")

  if (any(sides %in% c("sea", "lake"))) return(no("8.32"))
  if (terrain == "swamp" && !route %in% c("road", "railroad")) return(no("8.37"))
  if (terrain == "desert" && mover %in% c("light truck", "motorcycle", "motorcycle recce")) return(no("8.45"))
  if ("salt marsh" %in% c(terrain, leaving) && !route %in% c("road", "track") && mover %in% c("motorized", "truck")) return(no("8.44"))
  if (rain && "delta" %in% c(terrain, leaving) && vehicle && !route %in% c("road", "railroad")) return(no("29.58"))
  if (rain && "wadi" %in% sides && route != "road") return(no("29.55"))
  if (rain && any(sides %in% c("major river", "minor river")) && !route %in% c("road", "railroad")) return(no("29.57"))
  if ("major river" %in% sides && vehicle && !route %in% c("road", "railroad")) return(no("8.37"))

  scarp <- intersect(sides, c("up escarpment", "down escarpment"))
  scarp_by_road <- length(scarp) > 0 && vehicle && route == "road" && ruling("F102") == "A"
  if (length(scarp) > 0 && vehicle && !scarp_by_road) {
    if (scarp == "up escarpment") return(no("8.42"))
    if (!route %in% c("track", "road")) return(no("8.42"))
  }

  cp_column <- if (foot) "cp_non_motorized_value" else "cp_motorized_value"
  paved <- route == "road" && !rain
  halved <- route == "track" || (route == "road" && rain)
  sodden <- rain && terrain == "swamp" && route == "road"
  if (sodden && ruling("F163") == "B") return(no("29.56"))
  bed <- if (sodden) "clear" else terrain
  hex_cp <- row(bed)[[cp_column]]
  hex_bp <- row(bed)$breakdown_value
  side_cp <- if (length(sides)) row(sides)[[cp_column]] else numeric()
  side_bp <- if (length(sides)) coalesce(row(sides)$breakdown_value, 0) else numeric()
  scarp_down <- sides == "down escarpment" & vehicle & !scarp_by_road

  if (paved || route == "railroad" && terrain == "swamp") {
    charged <- if (paved) scarp_down else sides != "major river"
    cp <- if (foot) 1 else 0.5
    bp <- 0.5
    cp <- cp + sum(side_cp[charged])
    bp <- bp + sum(side_bp[charged])
  } else {
    factor <- if (halved) 0.5 else 1
    keep <- !(sides == "major river" & route %in% c("road", "railroad")) & !(route == "road" & sides == "wadi")
    side_factor <- if_else(scarp_down, 1, factor)
    cp <- max(hex_cp * factor, 0.5) + sum((side_cp * side_factor)[keep])
    bp <- hex_bp * factor + sum((side_bp * side_factor)[keep])
    if (route == "road" && "wadi" %in% sides) bp <- 0.5
  }
  if (rain && route == "road" && "wadi" %in% sides) cp <- cp + 2
  if (mover == "light truck" && !route %in% light_truck_roads()) bp <- bp + 1 + length(sides)

  if (minefield == "friendly") cp <- cp + (if (engineers) 0 else if (foot) 1 else 4)
  if (minefield == "enemy") {
    bp <- bp + 2
    if (engineers) {
      choice <- ruling("F36")
      cp <- switch(choice, A = cp + 4, B = if (foot) 3 else 6, C = cp + (if (foot) 2 else 4))
    } else {
      cp <- cp + (if (foot) 4 else cpa)
    }
  }
  if (weather == "sandstorm" && terrain != "delta") cp <- cp * 2
  tibble(cp = cp, breakdown = if (vehicle) bp else 0, allowed = TRUE, case = NA_character_)
}

#' Paths
#'
#' `path_cost()` adds up the steps of a path through hexes that touch each other
#' (8.0, 8.13). `cheapest_path()` finds the easiest path between two hexes and
#' `reachable_hexes()` every hex within a number of capability points. A road or
#' track counts only between two hexes that it joins (8.33); a road that is not
#' built is a track and a railroad that is not built is nothing (8.47). A unit
#' may leave the road and go through the terrain of a hex, to pass friendly units
#' on it (8.34, 9.33): such hexes are given in `off_road`.
#'
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F205 (inferred): What does a step cost a formation of men on foot and vehicles? Played, reading A: the
#'   dearer of the two costs. Reading B: the cost for men on foot.
#' @param map A map, see [campaign_map()].
#' @param path Hex names in order, the starting hex first.
#' @param from,to Hex names.
#' @param budget Capability points.
#' @param avoid Hexes that may not be entered.
#' @param stop_at Hexes where movement ends, such as enemy zones of control.
#' @param minefields Tibble with `hex` and `kind` (`"friendly"` or `"enemy"`).
#' @param weather A result of [weather_roll()].
#' @param off_road Hexes entered without the use of a road or track.
#' @inheritParams step_cost
#'
#' @returns `path_cost()` a tibble with a row for each step, `cheapest_path()` hex
#'   names or `NULL`, `reachable_hexes()` a tibble with `hex` and `cp`.
#' @family movement
#' @export
#' @examples
#' map <- example_map()
#' path_cost(map, c("C2001", "C2002", "C2003"))
#' cheapest_path(map, "C2001", "C2106")
#' reachable_hexes(map, "C2001", budget = 2)
path_cost <- function(map = example_map(), path = c("C2001", "C2002"), mover = "motorized",
                      weather = list(kind = "normal", sections = LETTERS[1:5]), minefields = NULL,
                      engineers = FALSE, cpa = 20, off_road = character()) {
  path <- hex_id(path)
  off_road <- hex_id(off_road)
  if (length(path) < 2) return(tibble(from = character(), to = character(), cp = numeric(), breakdown = numeric(), allowed = logical(), case = character()))
  from <- head(path, -1)
  to <- tail(path, -1)
  apart <- hex_distance(from, to) != 1
  index <- map_index(map)
  mines <- mined_hexes(minefields)
  steps <- map(seq_along(to), \(i) {
    if (apart[i]) return(far_step)
    path_step(map, from[i], to[i], mover, weather, mines, engineers, cpa, off_road, index)
  })
  tibble::new_tibble(list(from = from, to = to, cp = map_dbl(steps, "cp"), breakdown = map_dbl(steps, "breakdown"),
                          allowed = map_lgl(steps, "allowed"), case = map_chr(steps, "case")), nrow = length(to))
}

far_step <- list(cp = NA_real_, breakdown = NA_real_, allowed = FALSE, case = "8.13")

mined_hexes <- function(minefields = NULL) if (is.null(minefields)) NULL else list(hex = hex_id(minefields$hex), kind = minefields$kind)

path_step <- function(map, from, to, mover = "motorized", weather = list(kind = "normal", sections = LETTERS[1:5]), mines = NULL,
                      engineers = FALSE, cpa = 20, off_road = character(), index = map_index(map)) {
  if (length(mover) > 1) return(joint_step(map(mover, \(m) path_step(map, from, to, m, weather, mines, engineers, cpa, off_road, index))))
  mine <- if (is.null(mines)) character() else mines$kind[mines$hex == to]
  mine <- if (length(mine)) mine[[1]] else "none"
  free <- to %in% off_road
  if (!(index$plain && simple_hex(from) && simple_hex(to))) return(as.list(map_step(map, from, to, mover, weather, mine, engineers, cpa, free, index)))
  flat <- function(x) paste(x, collapse = "+")
  key <- paste(from, to, flat(mover), local_sky(weather, to), flat(mine), flat(engineers), if (identical(mine, "none")) "" else flat(cpa), free, cost_rulings(), sep = "|")
  if (is.null(index$steps[[key]])) index$steps[[key]] <- as.list(map_step(map, from, to, mover, weather, mine, engineers, cpa, free, index))
  index$steps[[key]]
}

joint_step <- function(steps) {
  allowed <- map_lgl(steps, "allowed")
  cp <- map_dbl(steps, "cp")
  list(cp = if (ruling("F205") == "A") max(cp) else cp[1], breakdown = max(map_dbl(steps, "breakdown")), allowed = all(allowed),
       case = steps[[c(which(!allowed), 1)[1]]]$case)
}

map_step <- function(map, from, to, mover, weather, mine, engineers, cpa, free, index) {
  ground <- hex_terrain(map, to)
  route <- if (free) "none" else best_route(map, from, to, index)
  cached_step_cost(ground, side_features(map, from, to, index), route, mover, cached_weather_at(weather, to, ground), mine, engineers, cpa,
                   map$hexes$terrain[map_row(map, from, index)] %|NA|% "clear")
}

weather_cache <- new.env(parent = emptyenv())

cached_weather_at <- function(weather, hex, terrain) {
  plain <- is.character(weather$kind) && length(weather$kind) == 1 && is.character(weather$sections) && simple_hex(hex) && simple_hex(terrain)
  if (!plain) return(weather_at(weather, hex, terrain))
  key <- paste(weather$kind, paste(weather$sections, collapse = "+"), hex, terrain, sep = "|")
  if (is.null(weather_cache[[key]])) weather_cache[[key]] <- weather_at(weather, hex, terrain)
  weather_cache[[key]]
}

cost_rulings <- function() paste(active_rulings()[c("F36", "F102", "F152", "F163")], collapse = "+")

# Chart 54.2, note, F152: the extra point goes to light trucks not moved along a road, and the note's example
# moves along a track (B, the print). Under A a track counts as a road for this.
light_truck_roads <- function() if (played_reading("F152") == "B") "road" else c("road", "track")

local_sky <- function(weather, hexes) {
  sections <- c(substr(hexes, 1, 1), if ("Deversoir" %in% hexes) "E")
  if (identical(weather$kind, "normal") || !any(sections %in% weather$sections)) return("normal")
  paste(paste(weather$kind, collapse = "+"), paste(weather$sections, collapse = "+"), sep = "|")
}

step_cache <- new.env(parent = emptyenv())

cached_step_cost <- function(...) {
  key <- paste(c(vapply(list(...), paste, character(1), collapse = "+"), cost_rulings()), collapse = "|")
  if (is.null(step_cache[[key]])) step_cache[[key]] <- step_cost(...)
  step_cache[[key]]
}

steps_from <- function(map, from, mover, weather, mines, engineers, cpa, index) {
  find <- function() {
    to <- map_near(map, from, index)
    to <- to[hex_distance(rep(from, length(to)), to) == 1]
    steps <- map(to, \(there) path_step(map, from, there, mover, weather, mines, engineers, cpa, index = index))
    cp <- map_dbl(steps, "cp")
    cp[!map_lgl(steps, "allowed")] <- Inf
    list(to = to, cp = cp)
  }
  if (!is.null(mines) && !any(map_near(map, from, index) %in% mines$hex)) mines <- NULL
  if (!is.null(mines) || !index$plain || !simple_hex(from)) return(find())
  key <- paste(from, paste(mover, collapse = "+"), local_sky(weather, map_near(map, from, index)), paste(engineers, collapse = "+"), cost_rulings(), sep = "|")
  if (is.null(index$ways[[key]])) index$ways[[key]] <- find()
  index$ways[[key]]
}

spread <- function(map, from, budget = Inf, target = NULL, avoid = character(), stop_at = character(), mover = "motorized",
                   weather = list(kind = "normal", sections = LETTERS[1:5]), minefields = NULL, engineers = FALSE, cpa = 20) {
  from <- hex_id(from)
  avoid <- hex_id(avoid)
  stop_at <- hex_id(stop_at)
  index <- map_index(map)
  mines <- mined_hexes(minefields)
  cost <- set_names(0, from)
  open <- cost
  previous <- character()
  repeat {
    at <- which.min(open)
    if (length(at) == 0 || open[[at]] == Inf) break
    here <- names(open)[at]
    open[at] <- Inf
    if (identical(here, target)) break
    if (here %in% stop_at && here != from) next
    ways <- steps_from(map, here, mover, weather, mines, engineers, cpa, index)
    total <- cost[[here]] + ways$cp
    old <- cost[ways$to]
    better <- which(is.finite(total) & total <= budget + 1e-9 & (is.na(old) | total < old) & !ways$to %in% avoid)
    there <- ways$to[better]
    cost[there] <- total[better]
    open[there] <- total[better]
    previous[there] <- here
  }
  list(cost = cost, previous = previous)
}

#' @rdname path_cost
#' @export
cheapest_path <- function(map = example_map(), from = "C2001", to = "C2010", budget = Inf, avoid = character(),
                          stop_at = character(), mover = "motorized",
                          weather = list(kind = "normal", sections = LETTERS[1:5]), minefields = NULL,
                          engineers = FALSE, cpa = 20) {
  to <- hex_id(to)
  found <- spread(map, from, budget, to, avoid, stop_at, mover = mover, weather = weather,
                  minefields = minefields, engineers = engineers, cpa = cpa)
  if (!to %in% names(found$cost)) return(NULL)
  path <- to
  while (path[1] != hex_id(from)) path <- c(found$previous[[path[1]]], path)
  path
}

#' @rdname path_cost
#' @export
reachable_hexes <- function(map = example_map(), from = "C2001", budget = 5, avoid = character(),
                            stop_at = character(), mover = "motorized",
                            weather = list(kind = "normal", sections = LETTERS[1:5]), minefields = NULL,
                            engineers = FALSE, cpa = 20) {
  found <- spread(map, from, budget, NULL, avoid, stop_at, mover = mover, weather = weather,
                  minefields = minefields, engineers = engineers, cpa = cpa)
  tibble(hex = names(found$cost), cp = unname(found$cost)) |> arrange(.data$cp)
}

#' Combat shifts of terrain
#'
#' Column shifts for barrage, anti-armor fire and close assault, negative in the
#' defender's favour (8.36, 8.49, 8.37, 12.34, 14.33, 15.3). `barrage_shift()`
#' uses the best single effect of terrain and fortification (12.34).
#' `anti_armor_shift()` uses the best effect in the hex plus the hexside (14.33)
#' and one column more for a minefield. `close_assault_shift()` adds all effects,
#' with one hexside type for each assault path (15.3). Hexside shifts for
#' anti-armor follow the notes to chart 14.6 and are zero at best.
#'
#' `assault_barred()` and `anti_armor_barred()` tell whether the hexside or hex
#' rules the attack out (8.44, 14.34, 15.34).
#'
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F103 (inferred): How far does a level 2 fortification shift close assault? Played, reading A: three
#'   columns (chart 8.37). Reading B: two columns (example in 15.35).
#' @param terrain Terrain of the defender's hex.
#' @param fortification Fortification level, or city level.
#' @param sides Hexside features seen from the attacker, one entry for each path.
#' @param minefield `"none"`, `"friendly"` (the defender's) or `"enemy"` (the
#'   attackers stand in or attack into one that is hostile to them).
#' @param target Target class for barrage: armor has the barrage shift of a
#'   fortification only in a major city (note 12, printed on the barrage shifts
#'   alone; the anti-armor and close assault shifts of a fortification count for
#'   every target).
#' @param motorized Whether the assaulting unit is motorized or armored.
#' @param leaving Terrain of the hex the assault comes from: the terrain effects
#'   chart keeps motorized units from fighting out of a salt marsh as well.
#' @param route Route across the hexside.
#'
#' @returns Shifts are numbers, the other two functions return logicals.
#' @family combat
#' @export
#' @examples
#' barrage_shift("rough", fortification = 2)
#' anti_armor_shift("rough", sides = "ridge")
#' close_assault_shift("rough", fortification = 2, sides = "ridge")
#' assault_barred("salt marsh", motorized = TRUE)
#' anti_armor_barred(sides = "ridge")
#' anti_armor_barred(sides = "ridge", route = "track")
#' anti_armor_barred(sides = "down escarpment", route = "road")
barrage_shift <- function(terrain = "clear", fortification = 0, target = "infantry") {
  min(terrain_shift(terrain, "barrage"), fort_shift(fortification, "barrage", terrain, target))
}

terrain_shift <- function(name, column) {
  value <- sandfront::terrain[[paste0(column, "_shift")]][match(name, sandfront::terrain$terrain)]
  coalesce(value, 0)
}

fort_shift <- function(level, column, terrain = "clear", target = "infantry") {
  if (level < 1) return(0)
  if (target == "armor" && terrain != "major city") return(0)
  if (column == "close_assault" && level == 2 && ruling("F103") == "B") return(-2)
  terrain_shift(paste("fortification level", min(level, 3)), column)
}

#' @rdname barrage_shift
#' @export
anti_armor_shift <- function(terrain = "clear", fortification = 0, sides = character(), minefield = "none") {
  in_hex <- min(terrain_shift(terrain, "anti_armor"), fort_shift(fortification, "anti_armor", terrain))
  notes <- c("down slope" = -1, "up slope" = -1, "ridge" = -2, "down escarpment" = -2)
  side <- if (length(sides) == 0) 0 else if (all(sides %in% names(notes))) max(notes[sides]) else 0
  in_hex + side + (if (minefield == "none") 0 else -1)
}

#' @rdname barrage_shift
#' @export
close_assault_shift <- function(terrain = "clear", fortification = 0, sides = character(), minefield = "none") {
  side <- if (length(sides) == 0) 0 else {
    values <- map_dbl(unique(sides), \(s) terrain_shift(s, "close_assault"))
    min(c(values, 0)) + max(c(values, 0))
  }
  terrain_shift(terrain, "close_assault") + fort_shift(fortification, "close_assault") + side +
    (if (minefield == "none") 0 else -1)
}

#' @rdname barrage_shift
#' @export
assault_barred <- function(terrain = "clear", sides = character(), motorized = TRUE, leaving = "clear") {
  motorized && (terrain == "salt marsh" || leaving == "salt marsh" || "up escarpment" %in% sides) || any(sides %in% c("sea", "lake"))
}

#' @rdname barrage_shift
#' @export
anti_armor_barred <- function(sides = character(), route = "none") {
  if ("up escarpment" %in% sides) return(TRUE)
  if ("down escarpment" %in% sides) return(route != "track")
  any(sides %in% c("ridge", "down slope")) && !route %in% c("road", "track")
}
