#' Force assignment in a game
#'
#' Before anti-armor fire both players say which units fight (11.0). Units are taken
#' to be committed unless they are withheld. `withhold_units()` keeps unpinned armor
#' or gun units out of the anti-armor and close assault steps: they do not fire or
#' assault and anti-armor fire does not touch them (14.21), though the defender's
#' withheld units still suffer a close assault. Units that retreated before assault
#' into the hex may not be withheld (14.12), nor a unit that has fired.
#'
#' `barrage_targets()` is what the owner of a hex tells a player who is about to
#' barrage it: the number of targets and the class of each, without strength or
#' name (12.21 to 12.24). Units that the firing player knows from a patrol or from
#' earlier combat are named.
#' A dummy tank formation is listed as an armored unit; fire at it takes nothing
#' off (12.22, 16.41).
#'
#' @inheritSection game_actions Units out of play
#' @param state A game.
#' @param units Unit numbers or names.
#' @param hex Hex name.
#' @param known Unit numbers that the firing player has identified.
#'
#' @returns A game; `barrage_targets()` a tibble with `target`, `class`, `unit_id`
#'   and `name`.
#' @family combat
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Tanks", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 8)) |>
#'   add_custom_unit("Foot", "Commonwealth", "C2003", strength_of("m", 6, "Commonwealth"))
#' barrage_targets(game, "C2003")
#' withheld <- withhold_units(game, "Tanks")
#' game_log(withheld)
withhold_units <- function(state, units) {
  local_rulings(state)
  require_step(state, "assignment")
  rows <- units_in_play(state, units)
  classes <- map(seq_len(nrow(rows)), \(i) class_as_target(state, pick_rows(rows, i)))
  require_rule(all(map_lgl(classes, \(class) any(class %in% c("armor", "gun")))), "11.0", "Only armor and gun units are withheld from combat.")
  require_rule(!any(rows$pinned), "11.0", "Pinned units are out of combat already.")
  require_rule(!any(rows$retreated), "14.12", "Units that retreated before assault may not be withheld.")
  require_rule(all(map_dbl(rows$unit_id, \(id) fired_toe(state, id)) == 0), "14.21", "A unit that has fired is not withheld.")
  for (id in rows$unit_id) state <- set_mark(state, id, "combat withheld", 1, "stage")
  note(state, "14.21", paste(rows$name, collapse = ", "), " withheld from anti-armor fire and close assault")
}

#' @rdname withhold_units
#' @export
barrage_targets <- function(state, hex = "C2003", known = integer()) {
  local_rulings(state)
  units <- pick_rows(state$units, which(state$units$active & state$units$hex == hex_id(hex)))
  units <- pick_rows(units, which(map_lgl(seq_len(nrow(units)), \(i) barrage_target(state, pick_rows(units, i)))))
  class <- map_chr(seq_len(nrow(units)), \(i) class_as_target(state, pick_rows(units, i))[1])
  dummies <- sum(state$works$hex == hex_id(hex) & state$works$kind == "dummy tanks")
  class <- c(class, rep("armor", dummies))
  number <- map_int(seq_along(class), \(i) sum(class[seq_len(i)] == class[i]))
  seen <- c(units$unit_id %in% known, rep(FALSE, dummies))
  tibble(target = paste(class, number), class = class, unit_id = if_else(seen, c(units$unit_id, rep(NA, dummies)), NA_integer_),
         name = if_else(seen, c(units$name, rep(NA, dummies)), NA_character_))
}

#' Barrage of facilities
#'
#' Artillery may fire at a facility in an adjacent hex instead of at a unit: a
#' fortification, a major city, a road, a railroad, a supply dump or an air facility
#' (12.51). The rules of barrage hold, with the facility as the target (12.52).
#' Fortifications, cities, roads and railroads use the barrage line of chart 41.5
#' with actual points (12.53); dumps and air facilities use its bomb line with raw
#' points (12.54).
#'
#' @inheritSection game_actions Units out of play
#' @param state A game.
#' @param firing Unit numbers or names.
#' @param hex Hex of the facility.
#' @param facility `"fortification"`, `"major city"`, `"road"`, `"railroad"`,
#'   `"dump"` or `"air facility"`.
#' @param toe Strength points used by each unit; all available ones if left out.
#' @param roll Two dice, 11 to 66.
#'
#' @returns A game.
#' @family combat
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Guns", "Commonwealth", "C2002", strength_of("25-pounder Gun", 12))
#' shelled <- barrage_facility(game, "Guns", "C2001", "major city", roll = 66)
#' game_log(shelled)
barrage_facility <- function(state, firing, hex, facility = c("fortification", "major city", "road", "railroad", "dump", "air facility"),
                             toe = NULL, roll = roll_d66()) {
  local_rulings(state)
  require_step(state, "barrage")
  facility <- match.arg(facility)
  hex <- hex_id(hex)
  guns <- units_in_play(state, firing)
  side <- guns$side[1]
  require_rule(all(map_lgl(guns$hex, \(h) hexes_adjacent(h, hex))), "12.31", "Artillery fires at adjacent hexes.")
  require_facility(state, hex, facility, side)
  shots <- paste("barrage", guns$hex, facility, hex)
  require_rule(!any(shots %in% state$done), "12.32", paste("The", facility, "has been barraged from that hex."))
  load <- barrage_load(state, guns, toe)
  state <- spend_barrage(state, guns, load)
  state$done <- c(state$done, shots)
  shell_facility(state, hex, facility, load$raw, side, roll)
}

require_facility <- function(state, hex, facility, side) {
  there <- switch(
    facility,
    fortification = any(state$works$hex == hex & state$works$kind == "fortification" & state$works$level > 0),
    `major city` = state$map$hexes$place[match(hex, state$map$hexes$hex)] %in% "major city",
    dump = any(state$supplies$hex == hex & state$supplies$kind == "dump" & state$supplies$side != side),
    `air facility` = any(state$works$hex == hex & state$works$kind %in% c("airfield", "landing strip", "flying boat basin", "alighting area")),
    any(state$map$routes$type == facility & (state$map$routes$from == hex | state$map$routes$to == hex))
  )
  require_rule(there, "12.51", paste0("There is no ", facility, " in ", hex, "."))
  if (facility == "air facility") require_rule(facility_barrage_ok(facility_at(state, hex)$kind), "36.4", paste("Artillery does not harm the alighting area in", hex))
  invisible(state)
}

shell_facility <- function(state, hex, facility, raw, side, roll) {
  target <- if (facility == "major city") "fortification" else facility
  soft <- facility %in% c("dump", "air facility")
  points <- if (soft) raw else actual_points(raw)
  result <- bombard(target, points, if (soft) "bombs" else "barrage", roll = roll)
  state <- note(state, if (soft) "12.54" else "12.53", points, if (soft) " raw" else " actual", " barrage points on the ", facility, " in ", hex,
                ", roll ", roll, ": ", result)
  hit_target(state, hex, target, result, other_side(side))
}

#' Destroyed tanks
#'
#' Only destroyed tanks can be captured (14.51). A unit that stands in a hex with
#' destroyed tanks of the enemy and no enemy combat unit must eliminate them or
#' capture them at once (14.52). Captured ones may be moved up to three hexes at
#' that moment, through hexes without enemy units, enemy zones of control or
#' impassable terrain (14.53). After that they are markers like any other and may
#' be towed and repaired by the side that holds them (14.54, 14.55).
#'
#' @inheritSection game_actions Units out of play
#' @param state A game.
#' @param unit Unit number or name of the unit in the hex.
#' @param action `"capture"` or `"eliminate"`.
#' @param move_to Path of up to three hexes for captured tanks, or `NULL`.
#'
#' @returns A game.
#' @family combat
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian"))
#' game$vehicles <- tibble::tibble(hex = "C2004", nation = "Commonwealth", model = "Matilda Mk.II",
#'   status = "destroyed", toe = 2, towed_stage = FALSE, towed_phase = FALSE)
#' claim_destroyed_tanks(game, "Foot", "capture", move_to = c("C2005", "C2006"))$vehicles
claim_destroyed_tanks <- function(state, unit, action = c("capture", "eliminate"), move_to = NULL) {
  local_rulings(state)
  action <- match.arg(action)
  me <- unit_in_play(state, unit)
  foe <- other_side(me$side)
  owner <- held_by(state$vehicles)
  tank <- is_tank(coalesce(weapons$class[match(state$vehicles$model, weapons$weapon)], ""))
  rows <- which(state$vehicles$hex == me$hex & state$vehicles$status == "destroyed" & owner == foe & tank)
  require_rule(length(rows) > 0, "14.51", paste("There are no destroyed enemy tanks in", me$hex))
  require_rule(nrow(combat_units(state, foe, me$hex)) == 0, "14.52", paste("Enemy combat units still hold", me$hex))
  points <- sum(state$vehicles$toe[rows])
  if (action == "eliminate") {
    state$vehicles <- state$vehicles[-rows, ]
    return(note(state, "14.52", me$name, " eliminates ", points, " destroyed tank points in ", me$hex))
  }
  goal <- me$hex
  state$vehicles$holder <- replace(owner, rows, me$side)
  if (!is.null(move_to)) {
    path <- full_path(me, move_to)
    require_rule(length(path) <= 4, "14.53", "Captured tanks are moved three hexes at most.")
    steps <- path_cost(state$map, path, "motorized", state$weather)
    closed <- unique(c(filter(state$units, .data$active, .data$side == .env$foe)$hex, enemy_controlled(state, me$side)))
    require_rule(all(steps$allowed) && !any(path[-1] %in% closed), "14.53",
                 "The path goes through enemy units, an enemy zone of control or impassable terrain.")
    goal <- tail(path, 1)
    state$vehicles$hex[rows] <- goal
  }
  note(state, "14.52", me$name, " captures ", points, " destroyed tank points", if (goal != me$hex) paste(" and moves them to", goal) else "")
}

#' Retreat before assault
#'
#' The limits of section 13 as numbers, and the hexes a unit may retreat to.
#' `may_retreat_before_assault()` tells whether a unit may retreat at all: it must
#' be non-phasing, not pinned and above cohesion -26 (13.0, 13.1). The retreat is
#' movement like any other (13.21) and nothing else may be done with the points
#' (13.25). `retreat_break_off()` is what leaving an enemy zone of control costs
#' first (13.22, 8.6). `retreat_allowance()` is the limit on the points for moving:
#' none for a unit that starts next to an enemy combat unit (13.23), otherwise four,
#' or one hex if that costs more (13.24). `retreat_before_assault_moves()` lists the
#' hexes within these limits; a unit stops when it enters an enemy zone of control
#' and never goes from one straight into another (13.26). A unit that ends in a hex
#' that is then fired on or assaulted takes part in the losses only (13.28), and a
#' retreat of this kind is not one that the results table orders (13.27).
#' [retreat_before_assault()] makes the move.
#'
#' @param phasing Whether the unit's side is phasing.
#' @param pinned Whether the unit is pinned.
#' @param cohesion Cohesion level.
#' @param engaged,in_zoc Whether the unit is engaged or in an enemy zone of control.
#' @param adjacent Whether the unit starts next to an enemy combat unit.
#' @param state A game.
#' @param unit Unit number or name.
#' @param budget Capability points to look ahead for a unit without a limit; its
#'   allowance if left out.
#'
#' @returns A logical, numbers, and for `retreat_before_assault_moves()` a tibble
#'   with `hex` and `cp`.
#' @family movement
#' @export
#' @examples
#' may_retreat_before_assault(phasing = FALSE, pinned = TRUE)
#' retreat_break_off(engaged = TRUE)
#' retreat_allowance(adjacent = FALSE)
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Foot", "Italian", "C2006", strength_of("s", 6, "Italian"))
#' retreat_before_assault_moves(game, "Foot")
may_retreat_before_assault <- function(phasing = FALSE, pinned = FALSE, cohesion = 0) !phasing & !pinned & cohesion > -26

#' @rdname may_retreat_before_assault
#' @export
retreat_break_off <- function(engaged = FALSE, in_zoc = engaged) if_else(engaged, 4, if_else(in_zoc, 2, 0))

#' @rdname may_retreat_before_assault
#' @export
retreat_allowance <- function(adjacent = TRUE) if_else(adjacent, Inf, 4)

#' @rdname may_retreat_before_assault
#' @export
retreat_before_assault_moves <- function(state, unit, budget = NULL) {
  local_rulings(state)
  me <- unit_of(state, unit)
  require_rule(!me$side %in% phasing_side(state), "13.1", "Only non-phasing units retreat before assault.")
  require_rule(!me$pinned, "13.1", paste(me$name, "is pinned."))
  require_rule(me$cohesion > -26, "13.1", paste(me$name, "is at cohesion -26 or worse."))
  cpa <- unit_cpa(state, me$unit_id)
  mover <- step_movers(state, me$unit_id)
  in_zoc <- me$hex %in% enemy_controlled_from(state, me)
  breaking <- retreat_break_off(me$engaged, in_zoc)
  adjacent <- any(combat_units(state, other_side(me$side))$hex %in% hex_neighbours(me$hex))
  limit <- min(retreat_allowance(adjacent), budget %||% cpa)
  foes <- unique(filter(state$units, .data$active, .data$side != me$side)$hex)
  hostile <- enemy_controlled(state, me$side)
  mines <- minefields_for(state, me$side)
  found <- reachable_hexes(state$map, me$hex, limit, foes, hostile, mover, state$weather, mines, cpa = cpa)
  near <- setdiff(intersect(hex_neighbours(me$hex), state$map$hexes$hex), c(foes, found$hex))
  step <- map(near, \(h) path_cost(state$map, c(me$hex, h), mover, state$weather, mines, cpa = cpa)) |> list_rbind()
  one <- if (length(near) == 0) NULL else tibble(hex = near, cp = step$cp)[step$allowed, ]
  bind_rows(found, one) |>
    filter(.data$hex != me$hex, !(.env$in_zoc & .data$hex %in% .env$hostile & .data$hex %in% hex_neighbours(me$hex))) |>
    mutate(cp = .data$cp + .env$breaking) |>
    arrange(.data$cp)
}
