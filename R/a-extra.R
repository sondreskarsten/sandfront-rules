#' Stacking values and shells
#'
#' Stacking is more than one unit in a hex; each unit is worth the stacking points
#' on its counter and each terrain holds a maximum (9.0, 9.11, 9.14).
#' `stacking_value()` gives what a counter counts: a headquarters without attached
#' combat units counts 0 and its printed number when it stands for its formation,
#' which for a full division is 5 whatever its units add up to (9.12, 9.13, 9.21,
#' 9.25); a garrison in its own place and a gun unit listed with 0+ that is not
#' carried by trucks count 0 (9.16). Markers and planes have no value (9.15).
#' Sizes are read from the stacking points and not from the name of a unit (9.22,
#' 9.23); artillery counts 1 (9.24). `free_anti_air()` is the number of pure
#' anti-aircraft units that stack free of charge (9.16) and `zero_point_limit()`
#' the number of units worth 0 that a hex takes besides the rest (9.25).
#' `road_room()` tells whether a motorized unit may pass or join friendly units
#' on a road or track, where five points fit (9.33). `formation_is_shell()`
#' applies the thresholds for formations: a division with half or less of its
#' brigades, a brigade with fewer than two thirds of its battalions, a brigade of
#' two battalions unless both are there and one is no shell (9.26); attached
#' shells do not count (9.27). A shell counts one size lower (9.28).
#'
#' @param stacking Printed stacking points.
#' @param headquarters Whether the counter is a headquarters.
#' @param attached Combat units attached to it.
#' @param garrison_here Whether it is a garrison in the place it garrisons.
#' @param unmotorized_guns Whether it is a gun unit listed with 0+ without trucks.
#' @param place `"major city"`, `"airfield"`, `"landing strip"` or `"other"`.
#' @param major_city Whether the hex is a major city.
#' @param on_road Stacking points of friendly units on the road or track in the hex.
#' @param entering Stacking points of the unit that comes by road or track.
#' @param limit Points that fit on a road or track.
#' @param size `"division"`, `"large brigade"` or `"brigade"`.
#' @param allowed Units of the next lower size that the formation may have assigned.
#' @param present Those attached to it now.
#' @param shells Those of the attached that are shells themselves.
#'
#' @returns Numbers or logicals.
#' @family units
#' @export
#' @examples
#' stacking_value(c(5, 2, 1), headquarters = c(TRUE, TRUE, FALSE), attached = c(6, 0, 0))
#' free_anti_air("airfield")
#' zero_point_limit()
#' road_room(on_road = 4, entering = 2)
#' formation_is_shell("division", allowed = 3, present = 3, shells = 2)
stacking_value <- function(stacking = 1, headquarters = FALSE, attached = 0, garrison_here = FALSE, unmotorized_guns = FALSE) {
  if_else((headquarters & attached == 0) | garrison_here | unmotorized_guns, 0, stacking)
}

#' @rdname stacking_value
#' @export
free_anti_air <- function(place = "major city") {
  unname(coalesce(c(`major city` = Inf, airfield = 3, `landing strip` = 1)[place], 0))
}

#' @rdname stacking_value
#' @export
zero_point_limit <- function(major_city = FALSE) if_else(major_city, Inf, 5)

#' @rdname stacking_value
#' @export
road_room <- function(on_road = 0, entering = 1, limit = 5) on_road == 0 | on_road + entering <= limit

#' @rdname stacking_value
#' @export
formation_is_shell <- function(size = "division", allowed = 3, present = 3, shells = 0) {
  full <- present - shells
  if (allowed == 0) return(FALSE)
  if (size == "division") return(full / allowed <= 0.5 + 1e-9)
  if (allowed <= 2) return(!(present >= allowed && full >= 1))
  full / allowed < 2 / 3 - 1e-9
}

#' Stacking in a hex of a game
#'
#' `stack_points()` adds up the stacking points in a hex as the rules count them:
#' only units that are not attached, because a parent stands for all that is with
#' it (9.21), while a unit whose parent stands in another hex counts its own points
#' (9.21, 19.13); a shell at the value of the next lower size (9.28, 19.41, chart 9.4);
#' headquarters, garrisons and guns without their trucks as
#' [stacking_value()] says (9.12, 9.16); the free anti-aircraft units of a major
#' city, airfield or landing strip (9.16); replacement points at one point for
#' five (20.43, 20.45); and no trucks, except that convoys count half a point
#' for five truck points on a road or track (9.29). `stack_ok()` compares the
#' total with the limit of the terrain and the units worth 0 with their limit of
#' five outside major cities (9.14, 9.25, 9.31). Units that leave a hex are weighed
#' as they count in the hex they go to: a garrison and the anti-aircraft units of a
#' city stack free only in their own place (9.16, 9.35), in retreats, moves, reactions
#' and rail and sea moves alike. Units pass through each other
#' freely; the limit holds when movement has stopped (9.32) and at the end of a
#' stage (9.3). `unit_is_shell()` tells whether a unit of a game is a shell
#' (9.26, 9.27): anti-tank points in an infantry battalion are left out of the
#' count (19.98). `unit_level()` is the size of a unit in stacking points, one
#' size lower for a shell (9.28).
#'
#' @param state A game.
#' @param hex Hex name.
#' @param side `"axis"`, `"commonwealth"` or `NULL` for both.
#' @param road Whether the count is made for a road or track.
#' @param units Unit numbers to count, or `NULL` for all in the hex.
#' @param extra Stacking points that would come on top.
#' @param unit Unit number or name.
#'
#' @returns A number, or a logical for `stack_ok()` and `unit_is_shell()`.
#' @family game state
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("1 Test", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4)) |>
#'   add_custom_unit("Convoy", "Commonwealth", "C2002", trucks = c(0, 12, 0))
#' stack_points(game, "C2002")
#' stack_points(game, "C2002", road = TRUE)
#' stack_ok(game, "C2002")
#' unit_is_shell(game, "1 Test")
#' unit_level(game, "1 Test")
stack_points <- function(state, hex = "C2002", side = NULL, road = FALSE, units = NULL) {
  local_rulings(state)
  hex <- hex_id(hex)
  all <- state$units
  here <- which(all$active & all$hex == hex)
  here <- here[is.na(parent_beside(all)[here])]
  if (!is.null(side)) here <- here[all$side[here] == side]
  if (!is.null(units)) here <- here[all$unit_id[here] %in% units]
  if (length(here) == 0) return(0)
  here <- pick_rows(all, here)
  place <- state$map$hexes$place[match(hex, state$map$hexes$hex)]
  fields <- state$works$kind[state$works$hex == hex]
  free <- max(free_anti_air(c(place %|NA|% "other", fields, "other")))
  with <- as.numeric(leads_combat_units(state, here$unit_id))
  armed <- state$strength$unit_id
  towed <- here$unit_id %in% armed & !here$unit_id %in% armed[state$strength$cpa != 0] & fact_of(state, here$unit_id, "cpa") == 0 & !is_emplaced(here)
  printed <- here$stacking
  counts <- which(printed >= 1 & !here$category %in% c("truck", "sgsu", "replacement"))
  shells <- counts[shells_among(state, pick_rows(here, counts))]
  printed[shells] <- shell_points(printed[shells])
  value <- stacking_value(printed, here$headquarters, with, here$garrison %in% hex, towed)
  value[here$category %in% c("truck", "sgsu", "replacement")] <- 0
  flak <- which(here$category == "anti-air")
  spared <- flak[order(-value[flak])][seq_len(min(length(flak), free))]
  value[spared] <- 0
  points <- sum(strength_in(state, here$unit_id[here$category == "replacement"])$toe)
  trucks <- here[here$category == "truck", ]
  sum(value) + ceiling(points / 5) + if (road) 0.5 * ceiling(sum(trucks$light + trucks$medium + trucks$heavy) / 5) else 0
}

# 54.5: by rail and between ports a truck point counts a tenth of a stacking point, a replacement point a fifth and a unit without stacking points a half.
transport_points <- function(state, ids) {
  here <- state$units[match(ids, state$units$unit_id), ]
  here <- here[is.na(here$attached_to) | !here$attached_to %in% ids, ]
  value <- stacking_value(here$stacking, here$headquarters, leads_combat_units(state, here$unit_id))
  value[here$category == "sgsu"] <- 0
  value <- if_else(value == 0, 0.5, value)
  men <- map_dbl(here$unit_id, \(id) sum(strength_in(state, id)$toe))
  value <- case_when(here$category == "truck" ~ 0.1 * (here$light + here$medium + here$heavy), here$category == "replacement" ~ 0.2 * men, .default = value)
  # key of chart 54.5: attached trucks count beyond the strength points of the parent and what is attached to it
  over <- map_dbl(here$unit_id[here$category != "truck"], \(id) {
    inside <- state$units[state$units$unit_id %in% c(id, with_attached(state, id)), ]
    max(0, sum(inside$light + inside$medium + inside$heavy) - sum(strength_in(state, inside$unit_id)$toe))
  })
  round(sum(value) + 0.1 * sum(over), 6)
}

#' @rdname stack_points
#' @export
stack_ok <- function(state, hex = "C2002", extra = 0) {
  local_rulings(state)
  hex <- hex_id(hex)
  spot <- pick_rows(state$map$hexes, match(hex, state$map$hexes$hex))
  if (is.na(spot$hex)) return(TRUE)
  here <- pick_rows(state$units, which(state$units$active & state$units$hex == hex & is.na(parent_beside(state$units))))
  spent <- here$stacking == 1 & map_lgl(match(here$unit_id, state$units$unit_id), \(row) shell_at(state, row))
  small <- sum((here$stacking == 0 | spent) & !here$headquarters & !here$category %in% c("truck", "sgsu", "replacement") & is.na(here$assigned_to))
  stack_points(state, hex) + extra <= stacking_limit(spot$terrain) && small <= zero_point_limit(spot$place %in% "major city")
}

# 9.16, 9.32: what these units count in a hex they go to. A garrison and the anti-aircraft units of a city
# are free only in their own place.
points_away <- function(state, ids, road = FALSE) {
  stack_points(set_units(state, ids, hex = "away"), "away", road = road, units = ids)
}

#' @rdname stack_points
#' @export
unit_is_shell <- function(state, unit) {
  local_rulings(state)
  shell_at(state, match(unit_of(state, unit)$unit_id, state$units$unit_id))
}

# Whether each of these units is a shell (9.26), and the stacking points of shells
# of units with these printed points: chart 9.4 puts them one level lower (9.28).
shells_among <- function(state, units) {
  units$stacking >= 1 & map_lgl(match(units$unit_id, state$units$unit_id), \(row) shell_at(state, row))
}

shell_points <- function(stacking) size_points(effective_size(unit_size(stacking), rep(TRUE, length(stacking))))

shell_at <- function(state, row) {
  units <- unclass(state$units)
  size <- unit_size(units$stacking[row])
  if (size == "company") return(FALSE)
  if (!(units$headquarters[row] && units$stacking[row] >= 2)) {
    own <- which(state$strength$unit_id == units$unit_id[row])
    if (units$category[row] == "infantry") own <- own[state$strength$class[own] != "anti-tank"]
    share <- if (units$max_toe[row] == 0) 1 else sum(state$strength$toe[own]) / units$max_toe[row]
    return(is_shell(size, share, units$category[row]))
  }
  lower <- which(units$assigned_to == units$unit_id[row])
  lower <- lower[!units$category[lower] %in% non_combat | units$headquarters[lower]]
  lower <- lower[units$stacking[lower] >= if (size == "division" && any(units$stacking[lower] >= 2)) 2 else 1]
  if (length(lower) == 0) return(FALSE)
  with <- lower[units$active[lower] & parent_beside(units)[lower] %in% row]
  formation_is_shell(size, length(lower), length(with), sum(map_lgl(with, \(at) shell_at(state, at))))
}

#' @rdname stack_points
#' @export
unit_level <- function(state, unit) {
  local_rulings(state)
  me <- unit_of(state, unit)
  size_points(effective_size(unit_size(me$stacking), unit_is_shell(state, me$unit_id)))
}
