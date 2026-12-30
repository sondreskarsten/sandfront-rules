#' Zones of control
#'
#' The six hexes around a hex are the zone of control of the units in it (10.0).
#' `exerts_zoc()` applies the conditions of section 10.1: more than one stacking
#' point in the hex, in one unit or several (10.11), at least ten raw defensive
#' close assault points whatever the size (10.15), cohesion above -26 (10.14) and
#' ammunition. `controlled_hexes()` lists the hexes a side controls in a game.
#' Truck convoys, headquarters without attached combat units, ground support
#' units, planes, ships and markers exert nothing (10.11, 10.12, 10.13). Zones do
#' not cross all-sea, major river, lake or escarpment hexsides and do not reach
#' into a hex that the units could not enter from where they are (10.21), so a
#' unit may pass next to an enemy whose zone does not reach it (10.25). A hex may
#' be controlled by both sides, and more units in a zone change nothing (10.27,
#' 10.28). `enemy_controlled()` leaves out hexes with a friendly combat unit,
#' which cancels the enemy zone for movement; a side's own zones never bind it
#' (10.26). `exerts_zoc_into()` answers the question the other player may ask
#' when a unit starts in or enters a hex (10.16). `must_attack()` tells whether
#' a unit in an enemy zone has the duty to attack: only units of the phasing
#' player (errata to 10.3), and not artillery, anti-tank, anti-aircraft and
#' non-combat units or pinned units (10.32). `duty_met()` tells whether a hex
#' has been dealt with: by a barrage, by a holding off barrage (10.33), by a
#' close assault, which needs no minimum of points (10.35), or by a probe with a
#' basic differential of -4 or better (10.31).
#'
#' @param stacking Total stacking points of the combat units in the hex.
#' @param raw_defence Raw defensive close assault points in the hex.
#' @param cohesion Best cohesion of the units.
#' @param ammunition Whether they have ammunition.
#' @param state A game.
#' @param side Side that exerts, or for `enemy_controlled()` the side that moves.
#' @param hex Hex name.
#' @param category Category of the unit.
#' @param pinned Whether it is pinned.
#' @param phasing Whether it belongs to the phasing player.
#' @param barraged,held_off,assaulted Whether the hex was barraged, held off by a
#'   barrage or close assaulted.
#' @param probe_differential Basic differential of a probe against the hex, or `NA`.
#'
#' @returns A logical or hex names.
#' @family movement
#' @export
#' @examples
#' exerts_zoc(stacking = 2, raw_defence = 24)
#' must_attack("artillery")
#' duty_met(probe_differential = -5)
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Brigade", "German", "C2008", strength_of("Pz III H", 9), stacking = 2)
#' controlled_hexes(game, "axis")
#' exerts_zoc_into(game, "C2007", "axis")
#' # A friendly combat unit in C2007 cancels the enemy zone there for movement
#' guarded <- add_custom_unit(game, "Guard", "Commonwealth", "C2007", strength_of("Matilda Mk.II", 4))
#' enemy_controlled(guarded, "commonwealth")
#' setdiff(controlled_hexes(guarded, "axis"), enemy_controlled(guarded, "commonwealth"))
exerts_zoc <- function(stacking = 2, raw_defence = 10, cohesion = 0, ammunition = TRUE) {
  stacking > 1 && raw_defence >= 10 && cohesion > -26 && ammunition
}

non_combat <- c("truck", "sgsu", "engineer", "construction", "headquarters", "replacement", "tank recovery", "raider")

combat_units <- function(state, side = NULL, hex = NULL) {
  units <- state$units
  found <- units$active & (!units$category %in% non_combat | (unit_facts(state)$fighters & units$category != "truck"))
  if (!is.null(side)) found <- found & units$side == side
  if (!is.null(hex)) found <- found & units$hex %in% hex
  pick_rows(units, which(found))
}

#' @rdname exerts_zoc
#' @export
controlled_hexes <- function(state, side = "axis") {
  local_rulings(state)
  as.character(unique(zone_edges(state, side)$to))
}

zone_edges <- function(state, side) {
  seen <- list(units = unclass(state$units)[c("unit_id", "name", "nation", "side", "category", "id_code", "hex", "stacking", "attached_to", "assigned_to", "headquarters", "max_toe", "cohesion", "light", "medium", "heavy", "active")],
               strength = state$strength, led = unit_facts(state)$led, map = state$map, weather = state$weather, logistics = state$options$logistics,
               supplies = if (isTRUE(state$options$logistics)) state$supplies, side = side, rulings = active_rulings())
  for (zone in zone_cache$kept) if (identical(zone$seen, seen)) return(zone$edges)
  units <- combat_units(state, side)
  units <- pick_rows(units, which(on_map(units$hex) & !units$category %in% c("truck", "sgsu", "replacement", "raider")))
  index <- map_index(state$map)
  hexes <- names(split(units$hex, units$hex))
  able <- pick_rows(units, which(units$cohesion > -26))
  at <- match(able$hex, hexes)
  over <- match(paste(able$attached_to, at), paste(able$unit_id, at))
  top <- is.na(over)
  cohesion <- -least_by(-able$cohesion, at, length(hexes))
  row <- match(state$strength$unit_id, able$unit_id)
  held <- which(!is.na(row))
  value <- coalesce(state$strength$close_assault_defense[held], 0) * state$strength$toe[held] * !state$strength$close_assault_defense_paren[held] %in% TRUE
  points <- sum_by(value, at[row[held]], length(hexes))
  armed <- if (state$options$logistics) armed_hexes(state, unique(hex_id(hexes)), side)[match(hex_id(hexes), unique(hex_id(hexes)))] else rep(TRUE, length(hexes))
  strong <- which(at %in% which(points >= 10))
  spent <- seq_along(at) %in% strong[shells_among(state, pick_rows(able, strong))]
  size <- replace(able$stacking, spent, shell_points(able$stacking[spent]))
  inside <- sum_by(size[!is.na(over)], over[!is.na(over)], length(at))
  stacking <- sum_by(if_else(spent, size, pmax(size, inside))[top], at[top], length(hexes))
  exerts <- map_lgl(seq_along(hexes), \(i) exerts_zoc(stacking[i], points[i], cohesion[i], armed[i]))
  movers <- split(fact_of(state, able$unit_id, "mover"), factor(at, seq_along(hexes)))
  reached <- map(set_names(seq_along(hexes), hexes), \(i) if (exerts[i]) zone_reach(state, hexes[i], sort(unique(movers[[i]])), index))
  edges <- list(from = rep(names(reached), lengths(reached)), to = unlist(reached, use.names = FALSE))
  zone_cache$kept <- head(c(list(list(seen = seen, edges = edges)), zone_cache$kept), 6)
  edges
}

zone_alone <- function(state, foe, side) {
  edges <- zone_edges(state, other_side(side))
  as.character(unique(edges$to[edges$from == foe]))
}

zone_cache <- new.env(parent = emptyenv())

#' @rdname exerts_zoc
#' @export
enemy_controlled <- function(state, side = "axis") {
  local_rulings(state)
  setdiff(controlled_hexes(state, other_side(side)), unique(combat_units(state, side)$hex))
}

#' @rdname exerts_zoc
#' @export
exerts_zoc_into <- function(state, hex = "C2002", side = "axis") {
  local_rulings(state)
  hex_id(hex) %in% controlled_hexes(state, side)
}

#' @rdname exerts_zoc
#' @export
must_attack <- function(category = "infantry", pinned = FALSE, phasing = TRUE) {
  phasing & !pinned & !category %in% c(non_combat, "artillery", "anti-tank", "anti-air")
}

#' @rdname exerts_zoc
#' @export
duty_met <- function(barraged = FALSE, held_off = FALSE, assaulted = FALSE, probe_differential = NA) {
  barraged | held_off | assaulted | (!is.na(probe_differential) & probe_differential >= -4)
}

#' Movement in a game
#'
#' `move_unit()` moves a unit and all that is attached to it along a path of hexes
#' that touch each other (8.0, 8.13). It charges capability points, breakdown
#' points, disorganization and fuel, and stops the game with a `rule_violation` if
#' a rule forbids the move. In a strict game an attached unit moves with
#' its parent, by road, rail, sea or air; [detach_unit()] lets it go alone
#' (19.12, 19.43). That holds for trucks too: attached to a unit they are no
#' convoy and move with the unit (8.18, 8.98, 53.21).
#'
#' Units move by choice only in a movement segment, or as a retreat before
#' assault (8.11); truck convoys and replacement points move in the truck convoy
#' movement phase instead and never past their allowance (8.18, 8.98, 20.42,
#' 20.46). A unit may move and fight as often as its player wants and may spend
#' more than its allowance at the price of cohesion (8.16, 8.2, 8.21, 8.22), but
#' a unit on foot spends at most 150% of it in its own part of the stage (8.17)
#' and a unit that ended a segment more than two hexes from the enemy does not
#' move again in that phase unless it comes from reserve (8.23, 18.25). No unit
#' enters an enemy-occupied hex (8.13) and no Commonwealth unit goes west of
#' Marble Arch (8.19).
#'
#' Entering an enemy zone of control costs nothing (10.22) but ends the move
#' (8.14, 10.0, 10.23): the unit stays until the next movement segment. A stack
#' that is over the stacking limit of the hex by itself is refused such a stop
#' (9.31); beside a friendly combat unit it does not stop (10.26). A unit
#' that starts in contact pays 2 points and an engaged unit 4 to break off (8.15,
#' 8.24, 8.61, 8.62, 8.63, 8.64, 8.65, 8.66), and when the last unit has broken
#' off, the enemy is no longer engaged (8.67); the status belongs to the units
#' that were in the hex and not to units that enter later (8.68). No unit goes
#' from one enemy-controlled hex straight into another (8.15, 10.24), except into
#' a hex that the enemy has just left by reaction or retreat before assault
#' (10.24). Truck convoys, replacement points and other non-combat units never
#' enter an enemy zone unless a friendly combat unit is there (10.29, 20.42), and
#' a non-combat unit without strength that an enemy zone reaches during the
#' enemy's movement is captured (10.29). A unit at cohesion -26 or worse
#' surrenders when an enemy combat unit moves next to it (6.26).
#'
#' A motorized unit on a road or track may not pass or join friendly units on it
#' if more than five stacking points would be there; it may go round through the
#' terrain of the hex, which is given in `off_road` (8.34, 9.33). A unit that
#' entered a hex off the road does not count against units on the road, nor do the
#' builders of a project (24.12).
#'
#' A unit in Reserve I moves one hex and not into an enemy zone, a unit in
#' Reserve II not at all (18.22). After release from Reserve I a unit does not
#' choose to spend more than its allowance in the stage, after Reserve II not
#' more than half of it (18.23, 18.24).
#'
#' A combat unit of battalion size or more that moves next to broken down enemy
#' vehicles captures them, unless they are stacked with combat units,
#' headquarters or engineers of their side, lie in a hex their side controls, or
#' cannot be reached over the hexside (21.51, 21.52, 21.53, 21.54).
#' `tow_captured()` places vehicles captured in this segment up to three hexes
#' away at no cost, as a medium truck would move and not through enemy units or
#' zones of control (21.55, 21.64).
#'
#' `react()` is movement of a non-phasing unit next to which an enemy combat unit
#' has moved (8.5, 8.51). It costs points but nothing for breaking off, and may
#' be done any number of times (8.52). Units on foot never react, and neither do
#' ground support units and truck convoys that are not stacked with a friendly
#' combat unit; a unit is held when the enemy is six or more points faster and
#' announces a close assault, when it is already in another enemy zone or when
#' it is engaged (8.53). A battalion does not hold a division and a company not
#' a brigade; sizes are those of stacking points, shells one lower (8.54, 9.28).
#' A reacting unit never enters an enemy zone (8.55). An attached unit pays the
#' point for detachment and reacts with what is attached to it, but not if that
#' turns its parent into a shell that is then held (8.56, 19.43).
#' `retreat_before_assault()` is the movement of section 13. A unit of a
#' formation in which a battalion is pinned by a barrage retreats as ruling F113
#' says (12.44, 13.1, 19.43). A raider that an enemy in its hex failed to spot
#' may react too; it goes as in any move of its own, by [move_raider()], at the
#' risk of being spotted on the way (27.36, 27.41). The Rommel counter reacts to any unit but the Long
#' Range Desert Group and retreats before assault through enemy zones of control
#' (31.0).
#'
#' A unit pinned from the air moves as [air_pin()] allows; whether it was in an
#' enemy zone when pinned is the mark `"air pinned in zone"` (41.91, 41.92). A
#' unit that trained in the stage makes no voluntary move (48.0). In the
#' logistics game a unit on half rations does not choose to enter an enemy zone
#' or to pass its allowance (51.23, 52.52), and an Italian battalion without its
#' pasta point that falls to cohesion -10 acts as at -26 (52.6). A ground
#' support unit without a combat unit in its hex is eliminated when an enemy
#' combat unit moves next to it and it does not get away by `react()` before the
#' next move (35.12, 35.27, open point F210), and escapees alone in a hex are
#' retaken by a unit of their captor that enters it (28.25). A raider goes by its
#' own rules, as in [move_raider()] (27.32, 27.37, 27.41). A Commonwealth tank
#' battalion with six Scorpion points is its own engineer escort (26.24,
#' addendum 23.15).
#'
#' `fall_back()` is the
#' retreat of a unit that can neither assault nor hold off the enemy in whose
#' zone it stands: three hexes away without doubling back and not through enemy
#' zones, for all the points and three disorganization points, or one hex where
#' the terrain bars the assault, as ruling F13 says; with no path given the unit
#' surrenders (10.36). `legal_moves()` lists the hexes within reach in one
#' segment.
#'
#' @inheritSection game_actions Units out of play
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F127 (inferred): Do anti-tank and anti-aircraft guns move by transport of their own? Played, reading
#'   A: yes: they move with the CPA of their chart; anti-aircraft units printed 0+ need trucks
#'   (46.13#2, 6.17#5). Reading B: no: they need truck points to move, like infantry.
#' * F153 (inferred): Which pinned unit may not leave an enemy zone of control (41.91, point 3)? Played,
#'   reading A: a unit that was in the zone when it was pinned (41.91#5). Reading B: every
#'   pinned unit that is in an enemy zone when it wants to move.
#' @param state A game.
#' @param unit Unit number or name.
#' @param path Hex names; the first may be left out if it is the unit's hex.
#' @param engineers Whether engineers go along through minefields.
#' @param off_road Hexes of the path entered without the use of a road or track.
#' @param rolls One die for each unit at risk in an enemy minefield the path enters (26.25), or for each hex in which a
#'   raider that moves or reacts may be spotted (27.41, 27.43); rolled if left out.
#' @param approached_by Unit that moved adjacent.
#' @param close_assault_declared Whether its owner announces a close assault (8.53).
#' @param budget Capability points; the rest of the allowance if left out.
#' @param barred Whether the terrain bars the unit from assaulting (15.34).
#' @param hex,model Hex and model of captured vehicles.
#'
#' @returns A game, or a tibble for `legal_moves()`.
#' @family movement
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("1 Test", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4))
#' legal_moves(game, "1 Test", budget = 1)
#' moved <- move_unit(game, "1 Test", c("C2003", "C2004"))
#' game_log(moved)
#' # A German brigade has moved next to a Commonwealth tank battalion
#' contact <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Tanks", "Commonwealth", "C2305", strength_of("Matilda Mk.II", 4)) |>
#'   add_custom_unit("Brigade", "German", "C2306", strength_of("Pz III H", 9), stacking = 2)
#' react(contact, "Tanks", "C2304", approached_by = "Brigade") |>
#'   game_log()
#' gone <- retreat_before_assault(contact, "Tanks", "C2304")
#' game_log(gone)
#' gone$units[, c("name", "hex", "cp_spent", "retreated")]
#' # 10.36: three hexes away, or surrender when no path is given
#' fall_back(contact, "Tanks", c("C2304", "C2303", "C2302")) |>
#'   game_log()
#' fall_back(contact, "Tanks") |>
#'   game_log()
#' # Broken down vehicles are captured and placed at the instant of capture
#' wrecks <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Panzer", "German", "C2308", strength_of("Pz III H", 9))
#' wrecks$vehicles <- tibble::tibble(
#'   hex = "C2305", nation = "Commonwealth", model = "Matilda Mk.II", status = "broken down",
#'   toe = 3, towed_stage = FALSE, towed_phase = FALSE
#' )
#' taken <- move_unit(wrecks, "Panzer", c("C2307", "C2306"))
#' towed <- tow_captured(taken, "Panzer", "C2305", "Matilda Mk.II", c("C2306", "C2307", "C2308"))
#' towed$vehicles
#' game_log(towed)
move_unit <- function(state, unit, path, engineers = FALSE, off_road = character(), rolls = NULL) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  if (me$category == "raider") return(move_raider(state, unit, path, rolls))
  if (is_phasing(state, me$side)) state <- lose_exposed(state)
  convoy <- me$category %in% c("truck", "replacement", "sgsu")
  if (me$air_pinned) {
    held <- bombed_unit(state, me)
    require_rule(held$may_move, "41.92", paste(me$name, "is pinned from the air and may not move in the other player's part of the stage."))
    require_rule(held$cpa > 0, "41.91", paste(me$name, "is pinned from the air."))
    require_rule(held$may_leave_zoc || !air_pinned_in_zone(state, me), "41.91", paste(me$name, "is pinned from the air and may not leave the enemy zone of control it is in."))
  }
  require_step(state, if (convoy) "truck convoy" else "movement", me$side)
  require_released(state, me$unit_id)
  require_not_training(state, me)
  require_garrison_freed(state, me)
  require_ashore(state, me)
  cpa <- unit_cpa(state, me$unit_id)
  mover <- unit_mover(state, me$unit_id)
  require_own_counter(state, me$unit_id)
  if (!convoy && state$options$strict) {
    require_rule(!me$halted, "19.44", paste(me$name, "stopped when the detachment was made."))
    segment <- movement_segment(state, me)
    free <- if (segment$later) FALSE else !me$moved_now || segment$moved_here
    require_rule(me$near_enemy || me$released || me$reserve == 1 || free, "8.23", paste(me$name, "is not within two hexes of an enemy."))
    require_rule(get_mark(state, me$unit_id, "stopped") == 0, "10.23", paste(me$name, "entered an enemy zone of control in this segment."))
  }
  fixed <- pick_rows(state$units, which(state$units$unit_id %in% carried_with(state, me$unit_id) & is_emplaced(state$units) & keeps_emplaced(state$units, state$strength)))
  require_rule(nrow(fixed) == 0, "3.4", paste(paste(fixed$name, collapse = ", "), "has emplaced guns, which never move."))
  require_rule(me$reserve < 2, "18.22", paste(me$name, "is in Reserve II."))
  require_rule(!me$pinned, "12.44", paste(me$name, "is pinned."))
  require_unpinned_attached(state, me)
  path <- full_path(me, path)
  require_rule(all(on_map(path[-1])), "8.13", paste(paste(path[-1][!on_map(path[-1])], collapse = ", "), "is no hex of the map; the boxes off the map are entered with off_map_move()."))
  if (me$reserve == 1) {
    require_rule(length(path) == 2 && !path[2] %in% enemy_controlled(state, me$side), "18.22", "A unit in Reserve I moves one hex, not into an enemy zone of control.")
    require_rule(get_mark(state, me$unit_id, "moved in segment") == 0, "18.22", paste(me$name, "is in Reserve I and has moved its one hex."))
  }
  breaking <- if (me$engaged) 4 else if (me$hex %in% enemy_controlled_from(state, me)) 2 else 0
  if (breaking == 2 && get_mark(state, me$unit_id, "no contact") > 0) breaking <- 0
  carried <- carried_with(state, me$unit_id)
  left <- if (convoy) Inf else map_dbl(carried, \(id) voluntary_left(state, id))
  from_reserve <- get_mark(state, carried[which.min(left)], "released from")
  limit <- if (convoy) cpa else me$cp_spent + min(left)
  pasta <- pasta_limit(state, me, limit)
  short <- supply_bars(state, me, min(limit, pasta))
  require_rule(is.na(short$zoc) || !any(path[-1] %in% enemy_controlled(state, me$side)), "51.23",
               paste(short$zoc, "is on half rations and may not choose to enter an enemy zone of control."))
  engineers <- engineer_escort(state, me, path, engineers)
  if (me$air_pinned) {
    limit <- min(limit, held$cpa)
    require_rule(held$may_enter_zoc || !any(path[-1] %in% enemy_controlled(state, me$side)), "41.91", paste(me$name, "is pinned from the air."))
  }
  state <- walk_path(state, me, path, mover, cpa, breaking, short$limit, engineers, convoy, off_road = off_road,
                     limit_case = if (!is.na(short$case)) short$case else if (pasta < limit) "52.6" else if (from_reserve == 1) "18.23" else if (from_reserve == 2) "18.24" else landed_case(state, carried[which.min(left)]), rolls = rolls)
  if (!convoy && state$options$strict) state <- count_movement_segment(require_room_in_zone(state, me, carried), me)
  clear_no_contact(state, me)
}

# 8.18, 8.98, 19.12: the counter of the parent stands for what is attached to it, and what is attached moves with it, trucks
# too. A unit named together with a parent of its formation goes with that parent.
require_own_counter <- function(state, ids) {
  if (!state$options$strict) return(invisible(state))
  own <- has_counter(state, ids)
  held <- pick_rows(state$units, match(setdiff(ids[!own], with_attached(state, ids[own])), state$units$unit_id))
  truck <- any(held$category == "truck")
  require_rule(nrow(held) == 0, if (truck) "8.98" else "19.12",
               paste(paste(held$name, collapse = ", "), "is attached and moves with its parent, or is detached first", if (truck) "(8.97)." else "(19.43)."))
  invisible(state)
}

# 9.31, 10.23: a stack that enters an enemy zone of control ends its movement there, so it may not be over the
# limit of the hex by itself. Beside a friendly combat unit there is no such stop (10.26) and 9.32 decides later.
require_room_in_zone <- function(state, me, ids) {
  hex <- unit_of(state, me$unit_id)$hex
  if (!on_map(hex) || get_mark(state, me$unit_id, "stopped") == 0) return(state)
  spot <- pick_rows(state$map$hexes, match(hex, state$map$hexes$hex))
  require_rule(stack_points(state, hex, units = ids) <= stacking_limit(spot$terrain), "9.31",
               paste(me$name, "would stop in the enemy zone of control in", hex, "over the stacking limit."))
  state
}

# 8.17, 18.23, 18.24: the points a unit may still choose to spend. A unit
# released from reserve is held to its allowance, which covers both parts of the
# stage (6.14); a unit on foot only to what it spends in its own part. A unit
# flown in or dropped this stage keeps to its allowance (42.34, 42.47).
voluntary_left <- function(state, id) {
  row <- match(id, state$units$unit_id)
  cpa <- unit_cpa(state, id)
  if (cpa == 0 || state$units$category[row] %in% non_combat) return(Inf)
  from_reserve <- get_mark(state, id, "released from")
  landed <- landed_limit(state, id, cpa)
  limit <- min(movement_limit(cpa, unit_mover(state, id) != "foot", from_reserve), landed)
  other <- if (from_reserve == 0 && landed == Inf) get_mark(state, id, "spent in other part") else 0
  max(0, limit + other - state$units$cp_spent[row])
}

bombed_unit <- function(state, me) {
  part <- current_step(state)$player %|NA|% "A"
  player <- if (me$side %in% state$clock$player_a) "A" else "B"
  air_pin(unit_cpa(state, me$unit_id), player, part)
}

armed_hexes <- function(state, hexes, side) {
  units <- state$units
  supplies <- state$supplies
  convoys <- units$unit_id[units$category == "truck"]
  shared <- which(supplies$side == side & !supplies$holder %in% as.character(convoys) & !supplies$kind %in% c(supply_kinds, "ship", "dummy", "load", "wreck"))
  loads <- which(supplies$kind == "load")
  carrier <- match(supplies$holder[loads], as.character(units$unit_id))
  carrier[!(units$active & units$side == side)[carrier]] <- NA
  at <- match(c(supplies$hex[shared], units$hex[carrier]), hexes)
  sum_by(supplies$ammunition[c(shared, loads)][!is.na(at)], at[!is.na(at)], length(hexes)) > 0
}

zone_reach <- function(state, here, movers, index) {
  find <- function() {
    blocked <- c("sea", "major river", "lake", "up escarpment", "down escarpment")
    from <- hex_id(here)
    ways <- map(movers, \(m) steps_from(state$map, from, m, state$weather, NULL, FALSE, 20, index))
    open <- unique(unlist(map(ways, \(way) way$to[is.finite(way$cp)])))
    near <- map_near(state$map, here, index)
    near[near %in% open & !map_lgl(near, \(there) any(side_features(state$map, from, there, index) %in% blocked))]
  }
  if (!index$plain) return(find())
  key <- paste(here, paste(movers, collapse = "+"), local_sky(state$weather, map_near(state$map, here, index)), cost_rulings(), sep = "|")
  if (is.null(index$zones[[key]])) index$zones[[key]] <- find()
  index$zones[[key]]
}

enemy_controlled_from <- function(state, me) controlled_hexes(state, other_side(me$side))

# 50.12: a unit without ammunition enters an enemy zone of control only in a hex with friendly ammunition.
require_ammunition_in_zone <- function(state, me, ids, hexes) {
  if (!state$options$logistics || sum(ammunition_loads(state, ids)) == 0) return(invisible(state))
  if (sum(state$supplies$ammunition[state$supplies$holder %in% as.character(ids)]) > 0) return(invisible(state))
  zone <- hexes[hexes %in% controlled_hexes(state, other_side(me$side))]
  bare <- zone[map_lgl(zone, \(h) stock(state, h, me$side)$ammunition <= 0)]
  require_rule(length(bare) == 0, "50.12", paste0(me$name, " has no ammunition and may not enter the enemy zone of control in ", bare[1], "."))
  invisible(state)
}

# 8.42, 21.11, 21.23: a formation that goes on foot has its vehicles with it. They never climb an
# escarpment and collect breakdown points, so its steps are looked up for both (open point F205).
# 3.4, 8.45: the motorcycles of a formation keep it out of the desert.
step_movers <- function(state, id, mover = unit_mover(state, id)) {
  ids <- carried_with(state, id)
  if (any(unit_symbol(ids) %in% c("mcinf", "mcrec"))) mover <- unique(c(mover, "motorcycle"))
  units <- pick_rows(state$units, match(ids, state$units$unit_id))
  # 8.37: light trucks never enter the desert, whatever goes with them.
  if (!mover[1] %in% "foot") return(unique(c(mover, if (sum(units$light) > 0) "light truck")))
  driven <- state$strength$unit_id %in% ids & state$strength$toe > 0 & !is.na(state$strength$bar)
  unique(c(mover, if (sum(units$medium + units$heavy) > 0) "truck" else if (any(driven)) "motorized", if (sum(units$light) > 0) "light truck"))
}

full_path <- function(me, path) {
  path <- hex_id(path)
  if (path[1] == me$hex) path else c(me$hex, path)
}

walk_path <- function(state, me, path, mover, cpa, breaking = 0, limit = Inf, engineers = FALSE, convoy = FALSE, case = "8.0",
                      off_road = character(), limit_case = "8.17", rolls = NULL, through_zoc = FALSE, chosen = TRUE) {
  require_rule(collapsed_may("move", me$cohesion), "8.17", paste(me$name, "is at cohesion -26 or worse."))
  foes <- unique(state$units$hex[which(state$units$active & state$units$side != me$side)])
  require_rule(!any(path[-1] %in% foes), "8.13", "The path enters an enemy-occupied hex.")
  if (me$side == "commonwealth") {
    west <- hex_xy("A2109")$x
    require_rule(all(hex_xy(path)$x >= west), "8.19", "Commonwealth land units may not go west of Marble Arch.")
  }
  off_road <- hex_id(off_road)
  hostile <- enemy_controlled(state, me$side)
  steps <- length(path)
  raider <- me$category == "raider" || through_zoc
  vacated <- steps == 2 && get_mark(state, path[2], "vacated") > 0
  if (steps > 2 && !raider) require_rule(!any(path[2:(steps - 1)] %in% hostile), "8.14", "The path goes on after entering an enemy zone of control.")
  if (!raider && !vacated && path[1] %in% enemy_controlled_from(state, me)) require_rule(!path[2] %in% hostile, "8.15", "A unit may not go from one enemy zone of control straight into another.")
  formed <- me$category == "headquarters" && !all(state$units$category[state$units$unit_id %in% with_attached(state, me$unit_id)] %in% non_combat)
  if (me$category %in% non_combat && !raider && !formed) {
    held <- state$units$hex[state$units$active & state$units$side == me$side]
    if (me$category == "engineer") hostile <- setdiff(hostile, held)
    require_rule(!any(path[-1] %in% hostile), if (me$category == "replacement") "20.42" else "10.29", paste(me$name, "may not enter an enemy zone of control."))
  }
  ids <- carried_with(state, me$unit_id)
  if (!raider) require_ammunition_in_zone(state, me, ids, path[-1])
  state <- note_left_apart(state, me, ids)
  routes <- map2_chr(head(path, -1), tail(path, -1), \(a, b) if (b %in% off_road) "none" else route_between(state$map, a, b))
  if (mover != "foot") {
    full <- crowded_roads(state, me$unit_id, tail(path, -1)[routes %in% c("road", "track")])
    require_rule(length(full) == 0, "9.33", paste0("The road or track in ", full[1], " is full; ", me$name, " must go round off the road."))
  }
  # 9.34: the parts of a formation that split up in this stage count together on a road.
  whole <- split_from(state, me$unit_id)
  if (mover != "foot" && any(state$marks$mark == "split from" & state$marks$value == whole)) {
    own <- points_away(state, with_attached(state, me$unit_id), road = TRUE)
    for (there in tail(path, -1)[routes %in% c("road", "track")]) state <- add_mark(state, whole, paste("parts through", there), own)
  }
  mines <- minefields_for(state, me$side)
  moves_as <- step_movers(state, me$unit_id, mover)
  cost <- path_cost(state$map, path, moves_as, state$weather, mines, engineers, cpa, off_road)
  if (!all(cost$allowed)) {
    bad <- cost[which(!cost$allowed)[1], ]
    rule_violation(bad$case, paste0(me$name, " cannot go from ", bad$from, " to ", bad$to, "."))
  }
  moving <- sum(cost$cp)
  spend <- moving + breaking
  require_rule(me$cp_spent + spend <= limit + 1e-9, if (me$category == "replacement") "20.42" else if (convoy) "53.22" else limit_case,
               paste0(me$name, " would spend ", me$cp_spent + spend, " points; the limit is ", limit, "."))
  state <- burn_fuel(state, me, ids, moving, chosen = chosen)
  state <- spend_cp(state, ids, spend, cpa)
  if (sum(cost$breakdown) > 0) state <- mark_start_near_enemy(state, me, ids, mover)
  rows <- match(ids, state$units$unit_id)
  state$units$hex[rows] <- tail(path, 1)
  state$units$cp_moved[rows] <- state$units$cp_moved[rows] + moving
  state$units$bp[rows] <- state$units$bp[rows] + sum(cost$breakdown)
  state$units$engaged[rows] <- FALSE
  state$units$moved_now[rows] <- TRUE
  state <- note_storm(state, ids, path, cost)
  state <- add_light_bp(state, ids, path, routes, if (moves_as[1] == "foot") tail(moves_as, 1) else moves_as[1])
  if (steps > 1) state <- set_mark(state, ids, "off road", as.numeric(!tail(routes, 1) %in% c("road", "track")), "game")
  if (tail(path, 1) %in% hostile) state <- set_mark(state, ids, "stopped", 1, "segment")
  state <- carry_cargo(state, ids, tail(path, 1))
  state <- note(state, case, me$name, " goes from ", path[1], " to ", tail(path, 1), " for ", spend, " points")
  for (field in path[-1][path[-1] %in% mines$hex[mines$kind == "enemy"]]) {
    state$units$hex[rows] <- field
    state <- enter_minefield(state, me$unit_id, engineers, rolls)
    state$units$hex[rows] <- tail(path, 1)
  }
  after_move(state, me, path[1], tail(path, 1), mover, path[-1])
}

# 21.37, 29.45: the points of the movement and combat phase count, and those a unit spent in a sandstorm.
note_storm <- function(state, ids, path, cost) {
  if (state$weather$kind != "sandstorm") return(state)
  storm <- weather_over(state, path[-1]) == "sandstorm"
  steps <- sequence_of_play(state$options$logistics, state$options$air)
  now <- current_step(state)
  phase <- min(which(steps$stage %in% now$stage & steps$phase == now$phase & steps$player %in% now$player))
  for (id in ids) {
    same <- get_mark(state, id, "storm phase") == phase
    state <- state |>
      set_mark(id, "phase cp", (if (same) get_mark(state, id, "phase cp") else 0) + sum(cost$cp), "stage") |>
      set_mark(id, "storm cp", (if (same) get_mark(state, id, "storm cp") else 0) + sum(cost$cp[storm]), "stage") |>
      set_mark(id, "storm bp", get_mark(state, id, "storm bp") + sum(cost$breakdown[storm]), "stage") |>
      set_mark(id, "storm phase", phase, "stage")
  }
  state
}

# 21.41: half of what breaks down stays where the unit began to move, if an enemy combat unit larger than a
# battalion was within two hexes there, with no friendly unit, friendly zone or impassable ground between.
mark_start_near_enemy <- function(state, me, ids, mover) {
  fresh <- ids[get_mark(state, ids, "began to move", NA) %in% NA]
  if (length(fresh) == 0) return(state)
  near <- on_map(me$hex) && large_enemy_near(state, me, ids, mover)
  set_mark(state, fresh, "began to move", if (near) match(me$hex, state$map$hexes$hex) else 0, "stage")
}

large_enemy_near <- function(state, me, ids, mover) {
  foes <- combat_units(state, other_side(me$side))
  spent <- shells_among(state, foes)
  size <- replace(foes$stacking, spent, shell_points(foes$stacking[spent]))
  carried <- map_dbl(seq_along(foes$unit_id), \(i) sum(size[foes$attached_to %in% foes$unit_id[i] & foes$hex == foes$hex[i]]))
  foes <- unique(foes$hex[on_map(foes$hex) & if_else(spent, size, pmax(size, carried)) > 1])
  away <- hex_distance(rep(me$hex, length(foes)), foes)
  open <- function(path) all(path_cost(state$map, path, mover)$allowed)
  if (any(map_lgl(foes[away <= 1], \(foe) foe == me$hex || open(c(me$hex, foe))))) return(TRUE)
  if (!any(away == 2)) return(FALSE)
  others <- set_units(state, ids, active = FALSE)
  shut <- c(others$units$hex[others$units$active & others$units$side == me$side], controlled_hexes(others, me$side))
  any(map_lgl(foes[away == 2], \(foe) {
    between <- setdiff(intersect(intersect(hex_neighbours(me$hex), hex_neighbours(foe)), state$map$hexes$hex), shut)
    any(map_lgl(between, \(hex) open(c(me$hex, hex, foe))))
  }))
}

# 19.41#1, 19.41#2: a unit is attached while it shares the hex of its parent,
# and its counter is then off the map, so a parent carries the units attached
# to it that stand in its hex. An attached unit in another hex (left there by
# reading A of F113, on which the print says nothing about the attachment)
# has its own counter and moves by itself.
carried_with <- function(state, id) with_attached(state, id)

note_left_apart <- function(state, me, ids) {
  apart <- setdiff(recorded_under(state, me$unit_id), ids)
  for (id in apart) {
    row <- match(id, state$units$unit_id)
    state <- note(state, "19.41", state$units$name[row], " is attached to the formation of ", me$name, " but stands in ", state$units$hex[row],
                  " and does not move with it")
  }
  state
}

after_move <- function(state, me, from, to, mover, passed = to) {
  ids <- carried_with(state, me$unit_id)
  if (me$engaged) state <- release_engaged(state, from, me$side)
  state <- retake_escapees(state, me, to)
  if (me$category %in% non_combat && length(ids) == 1) return(state)
  state <- hold_rails(state, me$side, c(from, passed), ids)
  near <- pick_rows(state$units, which(state$units$active & state$units$side != me$side & state$units$hex %in% hex_neighbours(to)))
  gone <- near$unit_id[is_collapsed(near$cohesion)]
  if (length(gone) > 0) {
    state <- surrender_units(state, gone, me$side) |>
      note("6.26", paste(near$name[near$unit_id %in% gone], collapse = ", "), " at cohesion -26 or worse surrender to ", me$name)
  }
  state <- overrun_exposed(state, me, passed)
  state <- capture_helpless(state, me, to)
  capture_broken_down(state, me, to, mover)
}

# 28.25: escapees are retaken when a unit of the side they escaped from moves
# into a hex where they are alone.
retake_escapees <- function(state, me, to) {
  theirs <- state$prisoners$hex == to & state$prisoners$side == paste("escaped from", me$side)
  if (!any(theirs) || any(state$units$active & state$units$hex == to & state$units$side != me$side)) return(state)
  recapture_escapees(state, to)
}

# 35.12: a ground support unit with no friendly combat unit in its hex may react
# when an enemy combat unit moves next to it, and is eliminated if it cannot or
# does not (F210): lose_exposed() takes it off before the next move of the other
# side and at the end of the segment. Its planes are taken (35.27).
# "Moves adjacent" (35.12#5) holds for every hex the unit enters, not only the
# hex where it ends.
overrun_exposed <- function(state, me, to) {
  to <- to[on_map(to)]
  ids <- carried_with(state, me$unit_id)
  if (length(to) == 0 || !any(ids %in% combat_units(state, me$side)$unit_id)) return(state)
  beside <- unique(unlist(map(to, hex_neighbours)))
  crews <- pick_rows(state$units, which(state$units$active & state$units$category == "sgsu" & state$units$side != me$side & state$units$hex %in% beside))
  rows <- match(ids, state$units$unit_id)
  ended <- state$units$hex[rows]
  for (i in seq_len(nrow(crews))) {
    if (nrow(combat_units(state, crews$side[i], crews$hex[i])) > 0) next
    if (ruling("F210") == "A" && may_flee(state, me, crews[i, ])) {
      state <- set_mark(state, crews$unit_id[i], "exposed", 1, "segment") |>
        note("35.12", crews$name[i], " has an enemy combat unit next to it and may react")
      next
    }
    # overrun_sgsu() looks for the enemy next to the unit: the mover stands in the hex of its path where it was.
    state$units$hex[rows] <- to[map_lgl(to, \(hex) crews$hex[i] %in% hex_neighbours(hex))][1]
    state <- overrun_sgsu(state, crews$unit_id[i])
    state$units$hex[rows] <- ended
  }
  state
}

may_flee <- function(state, foe, crew) {
  before <- set_units(state, carried_with(state, foe$unit_id), active = FALSE)
  !crew$pinned && !crew$air_pinned && crew$cp_spent < unit_cpa(state, crew$unit_id) && !crew$hex %in% enemy_controlled_from(before, crew)
}

lose_exposed <- function(state) {
  ids <- as.numeric(state$marks$subject[state$marks$mark == "exposed" & state$marks$value == 1])
  for (id in ids[ids %in% state$units$unit_id[state$units$active]]) {
    crew <- unit_of(state, id)
    if (nrow(combat_units(state, crew$side, crew$hex)) == 0) state <- lose_sgsu(state, crew)
    state <- set_mark(state, id, "exposed", 0, "segment")
  }
  state
}

release_engaged <- function(state, hex, side) {
  around <- hex_neighbours(hex)
  foes <- filter(state$units, .data$active, .data$side != .env$side, .data$engaged, .data$hex %in% .env$around)
  for (i in seq_len(nrow(foes))) {
    beside <- hex_neighbours(foes$hex[i])
    still <- filter(state$units, .data$active, .data$side == .env$side, .data$engaged, .data$hex %in% .env$beside)
    if (nrow(still) == 0) {
      state <- set_units(state, foes$unit_id[i], engaged = FALSE) |>
        note("8.67", foes$name[i], " is no longer engaged")
    }
  }
  state
}

capture_helpless <- function(state, me, to) {
  if (!is_phasing(state, me$side)) return(state)
  near <- pick_rows(state$units, which(state$units$active & state$units$side != me$side & state$units$hex %in% hex_neighbours(to) &
                                         is.na(parent_beside(state$units)) & state$units$category %in% setdiff(non_combat, "raider")))
  near <- near[map_lgl(near$unit_id, \(id) {
    ids <- with_attached(state, id)
    all(state$units$category[match(ids, state$units$unit_id)] %in% setdiff(non_combat, "raider")) && raw_points(strength_in(state, ids), "close_assault_defense", TRUE) == 0
  }), ]
  if (nrow(near) == 0) return(state)
  guarded <- unique(combat_units(state, other_side(me$side))$hex)
  taken <- filter(near, !.data$hex %in% guarded, .data$hex %in% controlled_hexes(state, me$side))
  if (nrow(taken) == 0) return(state)
  surrender_units(state, unlist(map(taken$unit_id, \(id) with_attached(state, id))), me$side) |>
    note("10.29", paste(taken$name, collapse = ", "), " alone in an enemy zone of control: captured")
}

nation_side <- function(nation) if_else(nation == "Commonwealth", "commonwealth", "axis")

held_by <- function(vehicles) coalesce(vehicles[["holder"]] %||% rep(NA_character_, nrow(vehicles)), nation_side(vehicles$nation))

capture_broken_down <- function(state, me, to, mover) {
  rows <- which(state$vehicles$status %in% c("broken down", "captured") & held_by(state$vehicles) != me$side &
                  state$vehicles$hex %in% hex_neighbours(to))
  if (length(rows) == 0) return(state)
  owner <- other_side(me$side)
  size <- effective_size(unit_size(me$stacking), unit_is_shell(state, me$unit_id))
  theirs <- controlled_hexes(state, owner)
  for (hex in unique(state$vehicles$hex[rows])) {
    guards <- filter(state$units, .data$active, .data$side == .env$owner, .data$hex == .env$hex,
                     !.data$category %in% c("truck", "sgsu", "replacement", "raider", "tank recovery"))
    reachable <- path_cost(state$map, c(to, hex), mover, state$weather)$allowed
    if (!reachable || !may_capture_vehicles(size, nrow(guards) > 0, hex %in% theirs)) next
    here <- rows[state$vehicles$hex[rows] == hex]
    state$vehicles$holder <- replace(held_by(state$vehicles), here, me$side)
    state$vehicles$status[here] <- if_else(nation_side(state$vehicles$nation[here]) == me$side, "broken down", "captured")
    if (any(str_detect(state$vehicles$model[here], " truck$"))) state <- move_wreck(state, hex, hex, owner, new_side = me$side)
    state <- set_mark(state, paste("vehicles", hex), "captured", me$unit_id, "segment") |>
      note("21.52", me$name, " captures ", sum(state$vehicles$toe[here]), " broken down points in ", hex)
  }
  state
}

#' @rdname move_unit
#' @export
tow_captured <- function(state, unit, hex, model, path) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  hex <- hex_id(hex)
  path <- hex_id(path)
  if (path[1] != hex) path <- c(hex, path)
  require_rule(get_mark(state, paste("vehicles", hex), "captured") == me$unit_id, "21.55", "Vehicles are placed only at the instant of their capture.")
  rows <- which(state$vehicles$hex == hex & state$vehicles$model == model & state$vehicles$status %in% c("broken down", "captured") &
                  held_by(state$vehicles) == me$side)
  require_rule(length(rows) > 0, "21.55", paste("There is no captured", model, "in", hex))
  require_rule(length(path) <= 4, "21.55", "Captured vehicles are placed at most three hexes away.")
  foes <- unique(filter(state$units, .data$active, .data$side != me$side)$hex)
  cost <- path_cost(state$map, path, "truck", state$weather, minefields_for(state, me$side))
  free <- all(cost$allowed) && !any(path[-1] %in% c(foes, enemy_controlled(state, me$side)))
  require_rule(free, "21.55", "The path may not cross enemy units, enemy zones of control or terrain closed to vehicles.")
  state <- tow_wreck(state, rows, tail(path, 1))
  state$vehicles$hex[rows] <- tail(path, 1)
  note(state, "21.55", me$name, " places captured ", model, " in ", tail(path, 1))
}

spend_cp <- function(state, ids, cost, cpa = NULL) {
  rows <- match(ids, state$units$unit_id)
  allowance <- effective_cpa(cpa %||% map_dbl(ids, \(id) unit_cpa(state, id)))
  dp <- disorganization(allowance, state$units$cp_spent[rows], cost)
  state$units$cp_spent[rows] <- state$units$cp_spent[rows] + cost
  state$units$cohesion[rows] <- change_cohesion(state$units$cohesion[rows], dp)
  waiting <- ids[!map_lgl(state$units$side[rows], \(side) is_phasing(state, side))]
  if (any(cost > 0) && length(waiting) > 0) state <- set_mark(state, waiting, "spent in other part", get_mark(state, waiting, "spent in other part") + cost, "stage")
  # 52.6: a battalion without its pasta point that falls to -10 or worse
  if (isTRUE(state$options$logistics) && any(dp != 0)) state <- check_pasta(state, ids)
  state
}

minefields_for <- function(state, side) {
  fields <- which(state$works$kind == "minefield")
  if (length(fields) == 0) NULL else tibble(hex = state$works$hex[fields], kind = if_else(state$works$side[fields] == side, "friendly", "enemy"))
}

pins <- function(state, foe, me, declared) {
  if (!declared || unit_cpa(state, foe$unit_id) - unit_cpa(state, me$unit_id) < 6) return(FALSE)
  small <- unit_level(state, foe$unit_id)
  large <- unit_level(state, me$unit_id)
  !(small <= 1 && large >= 5 || small < 1 && large >= 2)
}

#' @rdname move_unit
#' @export
react <- function(state, unit, path, approached_by, close_assault_declared = FALSE, rolls = NULL) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  foe <- unit_in_play(state, approached_by)
  require_rule(!me$side %in% phasing_side(state) && foe$side != me$side, "8.51", "Only non-phasing units react.")
  # 27.36: a raider that an enemy in its hex tried to spot goes as in any move of its own, at the risk of 27.41.
  if (me$category == "raider" && foe$hex == me$hex && get_mark(state, me$unit_id, "may react") == 1) {
    return(walk_raider(set_mark(state, me$unit_id, "may react", 0, until = "segment"), me, path, rolls))
  }
  exposed <- get_mark(state, me$unit_id, "exposed") == 1
  near <- exposed || on_map(me$hex) && on_map(foe$hex) && hex_distance(me$hex, foe$hex) == 1
  rommel <- is_rommel(state, me)
  require_rule(!rommel || !(foe$category == "raider" && str_detect(foe$name, "LRDG")), "31.0", "Rommel does not react to the Long Range Desert Group.")
  require_rule(near && (rommel || nrow(combat_units(state, foe$side, foe$hex)) > 0), "8.51", "A reaction answers an enemy combat unit that moves adjacent.")
  mover <- unit_mover(state, me$unit_id)
  cpa <- unit_cpa(state, me$unit_id)
  require_rule(mover != "foot", "8.53", paste(me$name, "is not motorized and may not react."))
  escorted <- nrow(combat_units(state, me$side, me$hex)) > 0
  require_rule(!me$category %in% c("truck", "sgsu") || escorted || exposed, "8.53", paste(me$name, "is not stacked with a friendly combat unit and may not react."))
  require_rule(rommel || !pins(state, foe, me, close_assault_declared), "8.53", paste(me$name, "is pinned by a faster enemy that announces a close assault."))
  require_rule(!me$engaged, "8.53", paste(me$name, "is engaged."))
  require_rule(!me$pinned, "12.44", paste(me$name, "is pinned."))
  require_rule(me$reserve < 2, "18.22", paste(me$name, "is in Reserve II and never moves."))
  require_unpinned_attached(state, me)
  if (me$air_pinned) require_air_pin_allows(state, me)
  require_not_training(state, me)
  before <- set_units(state, carried_with(state, foe$unit_id), active = FALSE)
  require_rule(!me$hex %in% enemy_controlled_from(before, me), "8.53", paste(me$name, "is already in an enemy zone of control."))
  path <- full_path(me, path)
  require_rule(!any(path[-1] %in% enemy_controlled(state, me$side)), "8.55", "Reacting units may not enter an enemy zone of control.")
  if (!has_counter(state, me$unit_id)) {
    over <- unit_of(state, me$attached_to)
    apart <- set_units(state, me$unit_id, attached_to = NA_integer_)
    lost <- pins(apart, foe, over, close_assault_declared) && !pins(state, foe, over, close_assault_declared)
    require_rule(!lost, "8.56", paste(over$name, "would become a shell and be pinned."))
    state <- apart |>
      spend_cp(c(me$unit_id, over$unit_id), 1) |>
      set_mark(me$unit_id, "detached from", over$unit_id, "segment") |>
      note("8.56", me$name, " is detached from ", over$name, " to react")
    me <- unit_of(state, me$unit_id)
  }
  landed <- landed_limit(state, me$unit_id, cpa)
  pasta <- pasta_limit(state, me, landed)
  short <- supply_bars(state, me, pasta)
  if (exposed) state <- set_mark(state, me$unit_id, "exposed", 0, "segment")
  walk_path(state, me, path, mover, cpa, limit = short$limit, case = "8.51",
            limit_case = short$case %|NA|% if (pasta < landed) "52.6" else landed_case(state, me$unit_id)) |>
    require_stacking(tail(path, 1)) |>
    mark_vacated(me$hex, me$side)
}

mark_vacated <- function(state, hex, side) {
  left <- filter(state$units, .data$active, .data$side == .env$side, .data$hex == .env$hex)
  if (nrow(left) > 0) state else set_mark(state, hex, "vacated", 1, "stage")
}

#' @rdname move_unit
#' @export
retreat_before_assault <- function(state, unit, path) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  require_step(state, "retreat")
  require_rule(!me$side %in% phasing_side(state), "13.1", "Only non-phasing units retreat before assault.")
  require_rule(!me$pinned, "13.1", paste(me$name, "is pinned."))
  require_rule(me$reserve < 2, "18.22", paste(me$name, "is in Reserve II and never moves."))
  state <- part_from_pinned(state, me)
  require_own_counter(state, me$unit_id)
  me <- unit_of(state, me$unit_id)
  if (me$air_pinned) require_air_pin_allows(state, me)
  require_not_training(state, me)
  mover <- unit_mover(state, me$unit_id)
  cpa <- unit_cpa(state, me$unit_id)
  path <- full_path(me, path)
  breaking <- if (me$engaged) 4 else if (me$hex %in% enemy_controlled_from(state, me)) 2 else 0
  if (breaking == 2 && get_mark(state, me$unit_id, "no contact") > 0) breaking <- 0
  adjacent <- any(combat_units(state, other_side(me$side))$hex %in% hex_neighbours(me$hex))
  rommel <- is_rommel(state, me)
  if (rommel) breaking <- 0
  limit <- min(if (adjacent || length(path) == 2) Inf else me$cp_spent + 4, landed_limit(state, me$unit_id, cpa))
  pasta <- pasta_limit(state, me, limit)
  short <- supply_bars(state, me, min(limit, pasta))
  require_rule(is.na(short$zoc) || !any(path[-1] %in% enemy_controlled(state, me$side)), "51.23",
               paste(short$zoc, "is on half rations and may not choose to enter an enemy zone of control."))
  walk_path(state, me, path, mover, cpa, breaking, short$limit, case = "13.0",
            limit_case = if (!is.na(short$case)) short$case else if (pasta < limit) "52.6" else landed_case(state, me$unit_id), through_zoc = rommel) |>
    require_stacking(tail(path, 1)) |>
    clear_no_contact(me) |>
    set_units(carried_with(state, me$unit_id), retreated = TRUE) |>
    mark_vacated(me$hex, me$side)
}

#' @rdname move_unit
#' @export
fall_back <- function(state, unit, path = NULL, barred = FALSE) {
  local_rulings(state)
  me <- unit_of(state, unit)
  ids <- carried_with(state, me$unit_id)
  if (is.null(path)) {
    return(surrender_units(state, ids, other_side(me$side)) |>
             note("10.36", me$name, " cannot retreat without entering an enemy zone of control and surrenders"))
  }
  hexes <- switch(ruling("F13"), A = 1, B = 3, C = if (barred) 1 else 3)
  path <- full_path(me, path)
  away <- map_dbl(path, \(h) hex_distance(path[1], h))
  require_rule(length(path) == hexes + 1 && all(diff(away) == 1), "10.36", paste("The retreat is", hexes, "hexes without doubling back."))
  foes <- combat_units(state, other_side(me$side))
  foes <- unique(foes$hex[on_map(foes$hex)])
  pressing <- foes[map_lgl(foes, \(h) hex_distance(me$hex, h) == 1)]
  clear <- all(map_lgl(pressing, \(h) hex_distance(tail(path, 1), h) >= hexes))
  require_rule(clear, "10.36", paste("The retreat must end", hexes, "hexes from the enemy."))
  require_rule(!any(path[-1] %in% enemy_controlled(state, me$side)), "10.36", "The retreat may not pass through an enemy zone of control.")
  require_rule(stack_ok(state, tail(path, 1), points_away(state, ids)), "9.35", paste(tail(path, 1), "has no room for", me$name))
  breaking <- if (me$engaged) 4 else if (me$hex %in% enemy_controlled_from(state, me)) 2 else 0
  state <- walk_path(state, me, path, unit_mover(state, me$unit_id), unit_cpa(state, me$unit_id), breaking, case = "10.36", chosen = FALSE)
  if (hexes < 3) return(state)
  rows <- match(ids, state$units$unit_id)
  state$units$cohesion[rows] <- change_cohesion(state$units$cohesion[rows], dp = 3)
  state <- note(state, "10.36", me$name, " earns 3 disorganization points")
  if (isTRUE(state$options$logistics)) check_pasta(state, ids) else state
}

#' @rdname move_unit
#' @export
legal_moves <- function(state, unit, budget = NULL) {
  local_rulings(state)
  me <- unit_of(state, unit)
  cpa <- unit_cpa(state, me$unit_id)
  hostile <- enemy_controlled(state, me$side)
  breaking <- if (me$engaged) 4 else if (me$hex %in% enemy_controlled_from(state, me)) 2 else 0
  foes <- unique(state$units$hex[which(state$units$active & state$units$side != me$side)])
  # 10.29: a headquarters that brings combat units with it is not a non-combat unit alone, as in move_unit().
  formed <- me$category == "headquarters" && !all(state$units$category[state$units$unit_id %in% with_attached(state, me$unit_id)] %in% non_combat)
  if (me$category %in% non_combat && !formed || me$reserve == 1) foes <- c(foes, hostile)
  if (me$side == "commonwealth") foes <- c(foes, west_hexes(state$map))
  stays <- me$reserve == 2 || me$reserve == 1 && get_mark(state, me$unit_id, "moved in segment") > 0 || me$pinned || !collapsed_may("move", me$cohesion)
  from_reserve <- get_mark(state, me$unit_id, "released from")
  mover <- unit_mover(state, me$unit_id)
  most <- if (from_reserve == 2) min(cpa, movement_limit(cpa, mover != "foot", from_reserve)) else cpa
  most <- min(most, me$cp_spent + map_dbl(carried_with(state, me$unit_id), \(id) voluntary_left(state, id)))
  mover <- step_movers(state, me$unit_id, mover)
  points <- if (stays) 0 else (budget %||% (most - me$cp_spent)) - breaking
  mines <- minefields_for(state, me$side)
  near <- setdiff(hex_neighbours(me$hex), foes)
  if (me$reserve == 1 && !stays) {
    steps <- map(intersect(near, state$map$hexes$hex), \(h) path_cost(state$map, c(me$hex, h), mover, state$weather, mines, cpa = cpa)) |> list_rbind()
    steps <- filter(steps, .data$allowed)
    return(tibble(hex = c(me$hex, steps$to), cp = c(0, steps$cp)))
  }
  barred <- if (breaking > 0 && me$category != "raider") {
    held <- intersect(near, hostile)
    held[map_lgl(held, \(h) get_mark(state, h, "vacated") == 0)]
  } else character()
  found <- reachable_hexes(state$map, me$hex, points, c(foes, barred), hostile, mover, state$weather, mines, cpa = cpa)
  if (length(barred) > 0) found <- bind_rows(found, by_detour(state, found, barred, me$hex, points, hostile, mover, mines, cpa))
  found |>
    mutate(cp = .data$cp + if_else(.data$hex == me$hex, 0, breaking)) |>
    arrange(.data$cp)
}

by_detour <- function(state, found, barred, start, points, hostile, mover, mines, cpa) {
  map(intersect(barred, state$map$hexes$hex), \(there) {
    from <- filter(found, .data$hex %in% hex_neighbours(there), .data$hex != start, !.data$hex %in% hostile)
    steps <- map(from$hex, \(h) path_cost(state$map, c(h, there), mover, state$weather, mines, cpa = cpa)) |> list_rbind()
    if (nrow(steps) == 0) return(NULL)
    cp <- (from$cp + steps$cp)[steps$allowed]
    if (length(cp) == 0 || min(cp) > points + 1e-9) NULL else tibble(hex = there, cp = min(cp))
  }) |>
    list_rbind()
}

west_hexes <- function(map, index = map_index(map)) {
  if (is.null(index$west)) index$west <- map$hexes$hex[hex_column(map$hexes$hex) < hex_column("A2109")]
  index$west
}

split_from <- function(state, id) {
  over <- get_mark(state, id, "split from")
  if (over > 0) over else id
}

crowded_roads <- function(state, unit, hexes) {
  me <- unit_of(state, unit)
  ids <- with_attached(state, me$unit_id)
  own <- points_away(state, ids, road = TRUE)
  whole <- split_from(state, me$unit_id)
  builders <- unlist(state$projects$units)
  keep(hexes, \(there) {
    others <- state$units$unit_id[which(state$units$active & state$units$hex == there & state$units$side == me$side & !state$units$unit_id %in% c(ids, builders))]
    on_road <- others[get_mark(state, others, "off road") == 0]
    length(on_road) > 0 && !road_room(stack_points(state, there, road = TRUE, units = on_road), own + get_mark(state, whole, paste("parts through", there)))
  })
}

#' Breakdown, reserve and organization in a game
#'
#' `check_breakdowns()` rolls for the vehicles of a unit or a stack and of all that is
#' attached to it when it has stopped (21.2, 21.23, 21.24): tanks and self-propelled
#' guns, armored cars, and truck points. The vehicles of a stack with one type and
#' rating take one roll together, apart by column, and the loss, rounded up once, is
#' spread evenly over them (21.0, 21.11, 21.12, 21.13, 21.14, 21.28, 21.29, 21.34,
#' 21.36). The points of headquarters never break
#' down (addenda to 21.11). Breakdown points come from all movement, also
#' reaction and retreat, and build up over the stage (21.22, 21.25); a unit that
#' was checked rolls again only in a higher column (21.26). Nothing is rolled in
#' the boxes off the map (8.83, 21.15). Hot weather and a sandstorm that covered
#' half of the movement shift a column (21.37). Vehicles that break down stay in
#' the hex as broken down vehicles without an allowance (21.42, 21.44), and half of
#' them where the unit began to move, if that was within two hexes of an enemy
#' combat unit larger than a battalion (21.41).
#' Cargo that the trucks still running have no room for stays with the broken
#' ones (21.43, 21.45): rows of kind `"wreck"` in `supplies`, which nobody can use
#' before they are loaded or the trucks run again.
#'
#' `set_reserve()` puts a unit of the phasing player into Reserve I in the
#' reserve designation phase, and at no other time (18.1, 18.11, 18.12, 18.15,
#' 18.21); it costs nothing (18.26). `release_reserve()` releases it in a reserve
#' release segment: a unit that is not released in the first one goes to Reserve
#' II and stays there until a later release or the end of the stage (18.13,
#' 18.14, 18.23, 18.24). A released unit may move in the next movement segment
#' wherever the enemy is (18.25). `reserve_limits()` lists what a unit may do in
#' reserve and after release (18.22, 18.23, 18.24), and `reserve_assault_ok()`
#' tells whether a unit of a game may still make an offensive close assault: one
#' in the stage of its release (18.23, 18.24).
#'
#' `attach_unit()` and `detach_unit()` charge the points of 19.4. An assigned
#' unit joins its parent at any time in the same hex for 1 point each (19.41), a
#' unit that is not assigned only in the reorganization segment for 2 points
#' each and within the limits of chart 19.5, where units that stand in for
#' missing assigned units do not count (19.42, 19.45). A unit has one parent it is
#' attached to (19.12, 19.13), a division headquarters has none (19.0), and what
#' is attached to a unit comes with it (19.14, 19.46). Detaching costs 1 point
#' each (19.43), for a unit that is not assigned only in the reorganization or
#' movement segment, where one of the two then stops (19.44). Truck units join
#' and leave a unit in the reorganization segment only, and do not leave one at
#' cohesion -5 or worse (8.97).
#' `detach_together()` takes several units off a parent so that they end up
#' attached to the first of them, for the points of the detachments alone
#' (19.47). `absorb_replacements()` adds trained replacement points in the hex to
#' a unit in the reorganization segment, also in an enemy zone of control (19.61,
#' 19.68, 20.41, 20.43, 20.49): points of a class the unit can use (19.64, 19.65),
#' never above the maximum of the unit (19.6) and never to a unit that was
#' eliminated (19.62), save engineers (23.12), units of at most two strength
#' points (addendum to 19.62) and, in the games of section 61, the infantry
#' battalions of the Sabratha Division (61.41), which come back in the hex of the
#' points. A strength point costs what chart 20.3 says for the counter,
#' so heavy weapons take gun points from `guns` beside infantry points. `split_trucks()` attaches trucks of a convoy to a unit, or
#' takes them off, in the organization phase; between a parent and a unit it has
#' just detached it also works during movement and combat (8.96, 8.97, 8.56).
#' Trucks that change hands take their share of the load along, or what `cargo`
#' names. Trained infantry points attached to a truck unit ride on its trucks
#' (20.44) and take room from the supplies.
#'
#' @inheritSection game_actions Units out of play
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F45 (inferred): What may be done with an eliminated unit of at most one or two strength points
#'   (addendum to 19.62)? Played, reading A: it may be rebuilt with replacements. Reading B:
#'   nothing, as for other units.
#' @param state A game.
#' @param unit,parent,convoy Unit numbers or names; for `check_breakdowns()` also several
#'   units that stopped in one hex.
#' @param units Unit numbers or names; the others end up attached to the first.
#' @param halts Which of the two stops when a unit that is not assigned is detached during movement (19.44).
#' @param rolls Two dice (11 to 66) for each vehicle type, rating and column of the stack.
#' @param replacement Unit number or name of the replacement points.
#' @param guns Unit number or name of the gun points that heavy weapons units need
#'   beside the infantry points (20.3).
#' @param points Strength points to absorb; or light, medium and heavy truck points, negative
#'   to take them off the unit.
#' @param cargo Named amounts of ammunition, fuel, stores and water that go with the
#'   trucks; the same share of everything if `NULL`.
#' @param reserve Reserve status: 1 or 2.
#' @param released Whether the unit has been released.
#'
#' @returns A game, a tibble for `reserve_limits()` or a logical for
#'   `reserve_assault_ok()`.
#' @family movement
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("1 Test", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4)) |>
#'   move_unit("1 Test", c("C2102", "C2103"))
#' check_breakdowns(game, "1 Test", rolls = 66)$vehicles
#' reserve_limits(2, released = TRUE)
#' reserve_assault_ok(game, "1 Test")
#' held <- set_reserve(game, "1 Test")
#' held$units[, c("name", "reserve", "released")]
#' free <- release_reserve(held, "1 Test")
#' game_log(free, 2)
#' reserve_assault_ok(free, "1 Test")
#' # A brigade headquarters with two battalions assigned to it
#' foot <- strength_of("m", 6, "Commonwealth")
#' brigade <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Bde HQ", "Commonwealth", "C2102", category = "headquarters", stacking = 2) |>
#'   add_custom_unit("1 Bn", "Commonwealth", "C2102", foot) |>
#'   add_custom_unit("2 Bn", "Commonwealth", "C2102", foot)
#' brigade <- edit_unit(brigade, c("1 Bn", "2 Bn"), assigned_to = brigade$units$unit_id[1])
#' joined <- brigade |>
#'   attach_unit("1 Bn", "Bde HQ") |>
#'   attach_unit("2 Bn", "Bde HQ")
#' joined$units[, c("unit_id", "name", "attached_to", "cp_spent")]
#' detach_unit(joined, "2 Bn") |>
#'   game_log(1)
#' apart <- detach_together(joined, c("1 Bn", "2 Bn"))
#' apart$units[, c("unit_id", "name", "attached_to", "cp_spent")]
#' # Trained replacement points and a truck convoy in the hex of a battalion
#' depot <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Foot", "Commonwealth", "C2102", strength_of("m", 4, "Commonwealth")) |>
#'   add_custom_unit("Drafts", "Commonwealth", "C2102", strength_of("m", 4, "Commonwealth"),
#'                   category = "replacement", stacking = 0) |>
#'   add_custom_unit("Convoy", "Commonwealth", "C2102", trucks = c(0, 10, 0)) |>
#'   edit_unit("Foot", max_toe = 8) |>
#'   edit_unit("Drafts", training = 3)
#' rebuilt <- absorb_replacements(depot, "Foot", "Drafts", points = 3)
#' rebuilt$strength[, c("unit_id", "model", "toe")]
#' game_log(rebuilt, 1)
#' lorried <- split_trucks(depot, "Foot", "Convoy", points = c(0, 6, 0))
#' lorried$units[, c("name", "light", "medium", "heavy")]
#' unit_cpa(lorried, "Foot")
#' # The load goes with its trucks, here in the amounts the owner names
#' laden <- depot |>
#'   add_dump("C2102", "commonwealth", fuel = 600) |>
#'   load_supplies("Convoy", fuel = 600) |>
#'   split_trucks("Foot", "Convoy", points = c(0, 6, 0), cargo = c(fuel = 500))
#' laden$supplies[, c("kind", "holder", "fuel")]
check_breakdowns <- function(state, unit, rolls = NULL) {
  local_rulings(state)
  require_step(state, "breakdown")
  roll_breakdowns(state, map(units_of(state, unit)$unit_id, \(id) with_attached(state, id)) |> unlist() |> unique(), rolls)
}

roll_breakdowns <- function(state, ids, rolls = NULL) {
  stack <- map(ids, \(id) stopped_vehicles(state, unit_of(state, id))) |> list_rbind()
  rows <- match(ids, state$units$unit_id)
  rows <- rows[on_map(state$units$hex[rows]) & needs_breakdown_check(state$units$bp[rows], state$units$bp_checked[rows])]
  state$units$bp_checked[rows] <- state$units$bp[rows]
  if (nrow(stack) == 0) return(state)
  # 21.28, 21.29, 21.36: one roll for the vehicles of a stack with one type, rating and column; the loss
  # is rounded up once and spread over them.
  groups <- paste(stack$hex, stack$side, stack$type, stack$column, stack$shift)
  groups <- match(groups, unique(groups))
  stack$down <- 0
  for (k in unique(groups)) {
    rows <- which(groups == k)
    die <- if (is.null(rolls)) roll_d66() else rolls[(k - 1) %% length(rolls) + 1]
    down <- breakdown_check(stack$points[rows[1]], stack$shift[rows[1]], sum(stack$toe[rows]), die)$lost
    stack$down[rows] <- split_losses(down, stack$toe[rows])
  }
  for (id in unique(stack$unit_id)) {
    me <- unit_of(state, id)
    began <- get_mark(state, id, "began to move")
    lorries <- c(0, 0)
    for (i in which(stack$unit_id == id & stack$down > 0)) {
      down <- stack$down[i]
      if (stack$type[i] == "truck") {
        state$units[[stack$model[i]]][match(id, state$units$unit_id)] <- stack$toe[i] - down
        lorries <- lorries + c(if (began > 0) vehicle_side(down, enemy_near = TRUE) else 0, down)
        state <- drop_broken(state, me, paste(stack$model[i], "truck"), down, began) |>
          note("21.3", me$name, " loses ", down, " ", stack$model[i], " truck points to breakdown")
      } else {
        state$strength$toe[stack$row[i]] <- stack$toe[i] - down
        state <- drop_broken(state, me, stack$model[i], down, began) |>
          note("21.3", me$name, " loses ", down, " ", stack$model[i], " to breakdown")
      }
    }
    state <- strand_cargo(state, id, if (began > 0) state$map$hexes$hex[began], if (lorries[2] > 0) lorries[1] / lorries[2] else 0)
  }
  state
}

# The vehicles of a unit that has stopped and must check: their type, points, column and shift.
stopped_vehicles <- function(state, me) {
  if (!on_map(me$hex) || !needs_breakdown_check(me$bp, me$bp_checked)) return(NULL)
  kind <- weather_over(state, me$hex)
  storm_cp <- if (get_mark(state, me$unit_id, "phase cp") > 0) get_mark(state, me$unit_id, "storm cp") / get_mark(state, me$unit_id, "phase cp") else as.numeric(kind == "sandstorm")
  storm_bp <- if (me$bp > 0) get_mark(state, me$unit_id, "storm bp") / me$bp else as.numeric(kind == "sandstorm")
  stormy <- if (storm_cp >= 0.5 || storm_bp >= 0.5) "sandstorm" else kind
  rows <- if (me$headquarters) integer() else which(state$strength$unit_id == me$unit_id & !is.na(state$strength$bar) & state$strength$toe > 0)
  own <- state$strength[rows, ]
  held <- unlist(me[truck_types])
  held <- held[held > 0]
  tibble(
    unit_id = me$unit_id, hex = me$hex, side = me$side,
    type = c(if_else(str_detect(own$class, "recce|armou?red car"), "recce", "tank"), rep("truck", length(held))),
    model = c(own$model, names(held)), row = c(rows, rep(NA_integer_, length(held))), toe = c(own$toe, unname(held)),
    points = c(rep(me$bp, length(rows)), me$bp + if_else(names(held) == "light", get_mark(state, me$unit_id, "light bp"), 0)),
    shift = map_dbl(c(own$bar, rep(-2, length(held))), \(bar) breakdown_shift(bar, stormy, storm_cp, storm_bp)),
    column = chart_column("21.38", ceiling_safe(.data$points))
  )
}

drop_broken <- function(state, me, model, down, began) {
  behind <- if (began > 0) vehicle_side(down, enemy_near = TRUE) else 0
  state <- drop_vehicles(state, me$hex, me$nation, model, "broken down", down - behind)
  if (behind == 0) return(state)
  drop_vehicles(state, state$map$hexes$hex[began], me$nation, model, "broken down", behind) |>
    note("21.41", behind, " ", model, " of ", me$name, " broke down in ", state$map$hexes$hex[began], ", where it began to move near the enemy")
}

drop_vehicles <- function(state, hex, nation, model, status, toe, holder = nation_side(nation)) {
  if (toe > 0) {
    state$vehicles$holder <- held_by(state$vehicles)
    state$vehicles <- bind_rows(state$vehicles, tibble(hex = hex, nation = nation, holder = holder, model = model, status = status, toe = toe,
                                                       towed_stage = FALSE, towed_phase = FALSE)) |>
      summarise(toe = sum(.data$toe), .by = c("hex", "nation", "holder", "model", "status", "towed_stage", "towed_phase")) |>
      select(all_of(union(names(state$vehicles), "holder")))
  }
  state
}

#' @rdname check_breakdowns
#' @export
set_reserve <- function(state, unit) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  require_step(state, "reserve", me$side)
  require_rule(is_phasing(state, me$side), "18.11", "Only the phasing player places units in reserve.")
  set_units(state, with_attached(state, me$unit_id), reserve = 1) |>
    note("18.12", me$name, " goes into Reserve I")
}

#' @rdname check_breakdowns
#' @export
release_reserve <- function(state, unit) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  require_step(state, "release", me$side)
  require_rule(me$reserve > 0, "18.13", paste(me$name, "is not in reserve."))
  ids <- with_attached(state, me$unit_id)
  set_units(state, ids, reserve = 0, released = TRUE) |>
    set_mark(ids, "released from", me$reserve, "stage") |>
    note(if (me$reserve == 1) "18.23" else "18.24", me$name, " is released from Reserve ", if (me$reserve == 1) "I" else "II")
}

#' @rdname check_breakdowns
#' @export
reserve_limits <- function(reserve = 1, released = FALSE) {
  if (!released) return(tibble(hexes = if (reserve == 1) 1 else 0, enemy_zoc = FALSE, cpa_share = NA_real_, assaults = 0, extra_dp = 0))
  tibble(hexes = Inf, enemy_zoc = TRUE, cpa_share = if (reserve == 1) 1 else 0.5, assaults = 1, extra_dp = if (reserve == 1) 0 else 1)
}

#' @rdname check_breakdowns
#' @export
reserve_assault_ok <- function(state, unit) {
  local_rulings(state)
  me <- unit_of(state, unit)
  me$reserve == 0 && (get_mark(state, me$unit_id, "released from") == 0 || me$assaults < 1)
}

formation_key <- function(unit) {
  armor <- str_detect(unit$name, "(?i)armou?r|panzer|corazz|tank")
  group <- str_detect(unit$name, "(?i)^KG |kampfgruppe|battle group|raggruppamento")
  nation <- if (unit$nation == "Italian") "italian" else if (unit$side == "axis") "german" else "allied"
  formation <- if (!unit$headquarters) "any battalion"
  else if (group && nation != "allied") "battle group"
  else if (unit$stacking >= 5) c(allied = if (armor) "armor division" else "infantry division",
                                 german = if (armor) "armor division" else "infantry division",
                                 italian = if (armor) "armor division or tank group" else "infantry division")[[nation]]
  else if (is_selby(unit)) "Selby Force"
  else if (is_matruh(unit)) "Matruh garrison"
  else if (nation == "german" && str_detect(unit$name, "Art\\w* (Regt|Command)")) "artillery brigade HQ"
  else c(allied = if (armor) "tank brigade" else "other brigade", german = "infantry or armor regiment", italian = "brigade or regiment")[[nation]]
  list(side = nation, formation = formation)
}

#' @rdname check_breakdowns
#' @export
attach_unit <- function(state, unit, parent) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  over <- unit_in_play(state, parent)
  require_rule(me$hex == over$hex && me$side == over$side, "19.41", "Both units must be in the same hex.")
  require_rule(is.na(me$attached_to), "19.13", paste(me$name, "is attached already."))
  require_rule(!(me$headquarters && me$stacking >= 5), "19.0", "A division headquarters is always independent.")
  require_rule(!over$unit_id %in% recorded_under(state, me$unit_id), "19.14", paste(over$name, "is attached to", me$name))
  if (me$category == "replacement" && over$category == "truck") return(board_trucks(state, me, over))
  if (me$category == "truck" && over$category != "truck") require_step(state, "reorganization")
  assigned <- me$assigned_to %in% over$unit_id
  require_rule(!is_training_brigade(state, over), "19.0", paste(over$name, "is a training unit until game-turn 72 and no headquarters."))
  require_rule(brigade_battalions_ok(state, me, over), "19.42", "The 15th Schutzen Brigade has at most six infantry battalions, three of them directly under it.")
  if (!assigned) {
    require_step(state, "reorganization")
    require_rule(!over_organization(state, over), "19.42", paste(over$name, "is over its organization and attaches nothing."))
    key <- formation_key(over)
    turn <- if (key$formation == "Selby Force") max(13, state$clock$turn) else if (key$formation == "Matruh garrison") min(12, state$clock$turn) else state$clock$turn
    room <- attachment_room(key$side, key$formation, turn)
    others <- filter(state$units, .data$active, .data$attached_to %in% over$unit_id, !.data$assigned_to %in% over$unit_id)
    if (is_battle_group(state, over$unit_id)) {
      require_rule(battle_group_fits(state, bind_rows(others, me), over$nation, over$unit_id), if (over$nation == "German") "19.72" else "19.73",
                   "The units exceed the limits of a battle group.")
      room <- Inf
    }
    guns <- key$formation == "artillery brigade HQ"
    if (guns) require_rule(me$category == "artillery", "19.42", paste(over$name, "attaches only artillery units (chart 19.5)."))
    if (artillery_command(over) %in% 5) {
      require_rule(sum(state$units$attached_to %in% over$unit_id & state$units$active) < 5, "19.42", paste(over$name, "holds at most five artillery units."))
      room <- Inf
    }
    missing <- sum(state$units$assigned_to %in% over$unit_id & !state$units$active)
    extra <- legion_battalions(state, over, me)
    fits <- attached_weight(c(others$stacking, me$stacking), key$side, over) <= room + missing + extra && (over$headquarters || me$stacking < 1)
    require_rule(fits, "19.42", paste(over$name, "may have", room, "units attached that are not assigned to it (chart 19.5)."))
    kind_ok <- missing > 0 || is.infinite(room) || attachment_kind_ok(attachment_kind(me), attachment_kind(others), key$side, key$formation, turn)
    require_rule(kind_ok, "19.42", paste(over$name, "may not have another", me$category, "unit attached (chart 19.5)."))
  }
  cost <- if (assigned) 1 else 2
  state |>
    spend_cp(c(me$unit_id, over$unit_id), cost) |>
    set_units(me$unit_id, attached_to = over$unit_id) |>
    note(if (assigned) "19.41" else "19.42", me$name, " is attached to ", over$name)
}

# Chart 19.5, modifications: a division or brigade attaches two companies free, and three companies count as a battalion.
attached_weight <- function(stacking, side, over) {
  company <- stacking < 1
  if (!over$headquarters) return(length(stacking))
  units <- if_else(side == "german" & over$stacking >= 5 & stacking[!company] >= 2, 3, 1)
  sum(units) + max(0, sum(company) - 2) / 3
}

# Chart 19.5, key: machinegun and heavy weapons units are not infantry for the limits.
attachment_kind <- function(units) {
  symbol <- unit_symbol(units$unit_id)
  if_else(units$category == "infantry" & symbol %in% c("mg", "motmg", "hw", "mothw"), "support infantry", units$category)
}

board_trucks <- function(state, me, over) {
  table <- strength_in(state, me$unit_id)
  require_rule(all(table$class == "infantry"), "20.44", "Only infantry points ride on trucks; tank, gun and recce points move by themselves.")
  room <- truck_room(trucks_of(state, over$unit_id), "infantry") * (1 - truck_use(state, over$unit_id))
  require_rule(sum(table$toe) <= room + 1e-9, "8.95", paste("The trucks of", over$name, "have room for", floor_safe(room), "infantry points."))
  cost <- if (current_step(state)$key == "supply distribution") 0 else action_cost("load or unload trucks")
  require_rule(over$cp_spent + cost <= unit_cpa(state, over$unit_id), "53.24", paste(over$name, "has no points left to load or unload."))
  state |>
    set_units(me$unit_id, attached_to = over$unit_id) |>
    spend_cp(over$unit_id, cost) |>
    note("20.44", me$name, " rides on the trucks of ", over$name)
}

#' @rdname check_breakdowns
#' @export
detach_unit <- function(state, unit, halts = c("unit", "parent")) {
  local_rulings(state)
  halts <- arg_match(halts)
  me <- unit_in_play(state, unit)
  require_rule(!is.na(me$attached_to), "19.43", paste(me$name, "is not attached."))
  over <- unit_of(state, me$attached_to)
  if (me$category == "replacement" && over$category == "truck") {
    cost <- if (current_step(state)$key == "supply distribution") 0 else action_cost("load or unload trucks")
    require_rule(over$cp_spent + cost <= unit_cpa(state, over$unit_id), "53.24", paste(over$name, "has no points left to load or unload."))
    return(set_units(state, me$unit_id, attached_to = NA_integer_) |> spend_cp(over$unit_id, cost) |> note("20.44", me$name, " gets off the trucks of ", over$name))
  }
  # 8.97: trucks leave a unit in the organization phase only, and never one at cohesion -5 or worse.
  if (me$category == "truck" && over$category != "truck") {
    require_step(state, "reorganization")
    require_rule(over$cohesion > -5, "8.97", paste(over$name, "may not detach trucks at cohesion -5 or worse."))
  }
  leave_parent(state, me, over, halts)
}

leave_parent <- function(state, me, over, halts) {
  if (!me$assigned_to %in% over$unit_id) require_step(state, c("reorganization", "movement"))
  state <- state |>
    spend_cp(c(me$unit_id, over$unit_id), 1) |>
    set_units(me$unit_id, attached_to = NA_integer_) |>
    set_mark(me$unit_id, "detached from", over$unit_id, "segment") |>
    set_mark(me$unit_id, "split from", over$unit_id, "stage") |>
    note("19.43", me$name, " is detached from ", over$name) |>
    disband_battle_group(over$unit_id)
  # 19.43, 19.44: only the detachment of a unit that is not assigned stops one of the two
  if (current_step(state)$key != "movement" || me$assigned_to %in% over$unit_id) return(state)
  stops <- if (halts == "unit") me else over
  state |>
    set_units(stops$unit_id, halted = TRUE) |>
    note("19.44", stops$name, " moves no further this segment")
}

#' @rdname check_breakdowns
#' @export
detach_together <- function(state, units, halts = c("unit", "parent")) {
  local_rulings(state)
  halts <- arg_match(halts)
  ids <- ids_in_play(state, units)
  rows <- state$units[match(ids, state$units$unit_id), ]
  same <- length(ids) > 1 && !anyNA(rows$attached_to) && length(unique(rows$attached_to)) == 1
  require_rule(same, "19.47", "The units must be attached to the same parent.")
  # 8.97: a unit that its parent detaches takes trucks of the parent with it, also during movement and combat.
  trucks <- rows$unit_id[rows$category == "truck" & !all(rows$category == "truck")]
  for (id in ids) state <- if (id %in% trucks) leave_parent(state, unit_of(state, id), unit_of(state, rows$attached_to[1]), halts) else detach_unit(state, id, halts)
  state |>
    set_units(ids[-1], attached_to = ids[1]) |>
    note("19.47", paste(rows$name[-1], collapse = ", "), " stay attached to ", rows$name[1])
}

#' @rdname check_breakdowns
#' @export
absorb_replacements <- function(state, unit, replacement, points = 1, guns = NULL) {
  local_rulings(state)
  state <- enroll_sabratha(state, unit)
  me <- unit_of(state, unit)
  from <- unit_in_play(state, replacement)
  require_step(state, "reorganization")
  source <- strength_in(state, from$unit_id)
  small <- is_small_unit(me) && ruling("F45") == "A"
  wrecked <- !me$active && (me$category == "engineer" || small) && get_mark(state, me$unit_id, "eliminated") > 0
  lost <- wrecked || !me$active && get_mark(state, me$unit_id, "to be rebuilt") > 0
  require_rule(me$active || lost && (!wrecked || small || engineer_rebuild_ok(wrecked)), "19.62", paste(me$name, "was eliminated and may not be rebuilt."))
  if (lost) me$hex <- from$hex
  require_rule(me$hex == from$hex, "20.41", "The points must be in the hex of the unit.")
  coastal <- is_coastal_group(me)
  require_rule(points <= coastal_points_left(state, me, source$class[1]), "19.61", paste(me$name, "takes one anti-air point in an operations stage and no artillery points."))
  room <- if (coastal) NA else chart_room(me, strength_in(state, me$unit_id), source$class[1], source$model[1])
  require_rule(is.na(room) || room >= points, "4.46", paste(me$name, "has room for", room, "points of", source$model[1]))
  require_rule(coastal || !is.na(room) || replacement_fits(source$class[1], me$category) || rebuild_price(state, me, source$class[1])$fits, "19.64", paste(me$name, "cannot use", source$class[1], "points."))
  commando <- commando_kind(me$name)
  special <- !is.na(commando) && source$class[1] == "infantry"
  special_case <- if (special) c(Layforce = "27.76", SAS = "27.89")[[commando]]
  if (commando %in% "Layforce") require_rule(me$hex %in% c("Alexandria", hexes_of("Alexandria")), "27.76", paste(me$name, "takes replacements in Alexandria."))
  require_rule(!source$class[1] == "tank" || !source$model[1] %in% "Scorpion" || "Scorpion" %in% strength_in(state, me$unit_id)$model, "23.15", "Scorpion points stay with the units that have them.")
  require_rule(source$class[1] != "tank" || me$category != "recce" || source$model[1] %in% light_tanks || source$model[1] %in% strength_in(state, me$unit_id)$model,
               "19.65", paste(me$name, "takes recce points or light tanks."))
  need <- if (special) training_stages("commando") else training_stages(if (source$class[1] %in% c("tank", "recce", "infantry")) source$class[1] else "gun")
  drilled <- if (special) get_mark(state, from$unit_id, paste("trained with", me$unit_id)) else from$training
  require_rule(drilled >= need, special_case %||% "20.43", paste("The points need", need, "stages of training."))
  own <- strength_in(state, me$unit_id)
  have <- sum(own$toe[!(me$category == "infantry" & me$nation == "Commonwealth" & own$class == "anti-tank")])
  most <- toe_limit(me, own, source$model[1])
  require_rule(have + points <= most, if (most < me$max_toe) "4.46" else "19.61", paste(me$name, "has room for", max(0, most - have), "points."))
  price <- if (special) list(points = commando_replacement_need(1, commando)$infantry_points, guns = 0) else rebuild_price(state, me, source$class[1])
  require_rule(points * price$points <= source$toe[1], special_case %||% if (price$points > 1) "20.3" else "20.41",
               paste0("There are not that many points; ", me$name, " needs ", price$points, " for each strength point."))
  if (price$guns > 0) {
    require_rule(!is.null(guns), "20.3", paste(me$name, "needs a gun point beside each infantry point."))
    crew <- unit_in_play(state, guns)
    pieces <- strength_in(state, crew$unit_id)
    require_rule(crew$hex == me$hex && crew$category == "replacement" && pieces$class[1] %in% gun_classes && pieces$toe[1] >= points, "20.3",
                 paste(crew$name, "has no gun points for", me$name))
    require_rule(crew$training >= training_stages("gun"), "20.43", paste("The points need", training_stages("gun"), "stages of training."))
    state <- lose_toe(state, crew$unit_id, points)
  }
  row <- which(state$strength$unit_id == me$unit_id & (state$strength$model == source$model[1] | source$class[1] %in% c("infantry", "recce") & state$strength$class == me$category))
  state <- if (length(row) > 0) {
    state$strength$toe[row[1]] <- state$strength$toe[row[1]] + points
    state
  } else {
    state$strength <- bind_rows(state$strength, mutate(source[1, ], unit_id = me$unit_id, toe = points))
    state
  }
  if (coastal) state <- set_mark(state, me$unit_id, "anti-air points added", points, "stage")
  over <- me$assigned_to[me$assigned_to %in% state$units$unit_id]
  if (lost) {
    if (small && place_taken(state, me)) state <- set_units(state, me$unit_id, assigned_to = NA_integer_)
    state <- set_units(state, me$unit_id, active = TRUE, hex = me$hex, attached_to = NA_integer_, cohesion = 0, cp_spent = 0, engaged = FALSE, pinned = FALSE) |>
      set_mark(me$unit_id, "eliminated", 0, "game") |>
      set_mark(me$unit_id, "to be rebuilt", 0, "game")
  }
  state |>
    spend_cp(c(me$unit_id, over), rebuild_cp(points)) |>
    lose_toe(from$unit_id, points * price$points) |>
    note("19.68", me$name, " absorbs ", points, " points")
}

historically_motorized <- function(units) {
  unit_types$historically_motorized[match(paste(units$nation, units$id_code), paste(unit_types$nation, unit_types$id_code))] %in% TRUE |
    str_starts(order_of_battle$note[match(units$unit_id, order_of_battle$unit_id)], "historically motorized") %in% TRUE
}

#' @rdname check_breakdowns
#' @export
split_trucks <- function(state, unit, convoy, points = c(0, 1, 0), cargo = NULL) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  from <- unit_in_play(state, convoy)
  parted <- get_mark(state, me$unit_id, "detached from") == from$unit_id || get_mark(state, from$unit_id, "detached from") == me$unit_id
  if (!parted) require_step(state, c("reorganization", "supply distribution", "construction", "training"))
  require_rule(me$hex == from$hex && me$side == from$side, "8.97", "Trucks and unit must be of one side and in the same hex.")
  require_rule(!me$category %in% c("truck", "replacement"), "8.96", "Trucks are attached to units with a historical designation.")
  require_rule(all(points >= 0) || me$cohesion > -5, "8.97", paste(me$name, "may not detach trucks at cohesion -5 or worse."))
  types <- c("light", "medium", "heavy")
  held <- unlist(from[types]) - points
  own <- unlist(me[types]) + points
  if (any(points < 0)) {
    loaded <- get_mark(state, me$unit_id, "starting ammunition") + get_mark(state, me$unit_id, "starting fuel") > 0
    require_rule(loaded_points_may_detach(loaded, FALSE), "59.66", paste("The motorization points of", me$name, "still carry their starting supplies."))
  }
  require_rule(all(held >= 0) && all(own >= 0), "8.95", "There are not that many truck points.")
  if (!state$options$logistics && any(points > 0) && !historically_motorized(me)) {
    foot <- filter(state$units, .data$active, .data$side == me$side, .data$category == "infantry", on_map(.data$hex))
    foot <- foot[historically_motorized(foot), ]
    require_rule(motorization_order_ok(c(rep(TRUE, nrow(foot)), FALSE), c(foot$light + foot$medium + foot$heavy > 0, TRUE)), "32.54",
                 "The infantry that was motorized historically is carried first.")
  }
  loaned <- if (any(points < 0)) me$unit_id else from$unit_id
  before <- trucks_of(state, loaned)
  for (i in 1:3) {
    state$units[[types[i]]][match(c(me$unit_id, from$unit_id), state$units$unit_id)] <- c(own[i], held[i])
  }
  state <- hand_over_cargo(state, loaned, setdiff(c(me$unit_id, from$unit_id), loaned), before, cargo)
  note(state, "8.97", me$name, " has ", paste(own, types, collapse = ", "), " truck points")
}

#' Rail movement and the boxes off the map
#'
#' `rail_move()` carries one stack of units along the railroad in the
#' Commonwealth rail movement phase (8.7, 8.71, 8.72). Once in a stage a stack may
#' go east and once a stack may go west (8.74), with at most two stacking points
#' (8.75), where a truck point counts a tenth, a replacement point a fifth and a unit without
#' stacking points a half (54.5). The units board and leave anywhere on the line where the stacking
#' limit holds (8.77, 9.31), but they start
#' on it, have spent no capability points in the stage and are not in an enemy
#' zone of control, and the journey passes no enemy unit or zone (8.73). Hexes
#' that are destroyed or not built carry no trains (8.47, 8.76), and no hex west
#' of a rail hex that an Axis combat unit holds is used (8.78). A unit that went
#' by rail earns no reorganization points in that stage (errata to 8.73): it gets
#' the mark `by rail`. Units do not go the way that supplies went in the stage
#' (54.31), and supplies go by rail under 54.3. The Axis moves units along the
#' connected rail hexes it controls once it has rolling stock there (errata to
#' 8.71, 54.41, 54.46), in the naval convoy stage (54.43, F206) and with
#' 900 tons of rolling stock for each stacking point (54.44).
#'
#' `off_map_move()` moves an Axis unit one operations stage between the boxes of
#' Tunis, Gabes, Tripoli and Tripolitania and the map, which it enters and
#' leaves at hex A2802 (8.8, 8.81, 8.85). No Commonwealth land unit goes there
#' (8.82). The distance is counted in stages by the allowance of the unit (8.84,
#' chart 8.89), and in each of them the unit spends exactly its allowance, uses
#' fuel and collects no breakdown points (8.83, 21.15). A unit that needs more
#' than one stage waits in transit, where it may stay or turn back (8.84). A
#' unit that enters the map goes to A2802, or along the road east to the first
#' hex where it leaves no more than five stacking points (8.85); it stops with a
#' rule violation when no hex before the enemy has room. Units may leave a box
#' in the stage in which they arrive (errata to 8.86). The boxes have no
#' stacking limit and water without end (8.87); they are dumps with room without
#' limit (8.88), so the fuel comes from what lies there. The unit pays for the
#' whole way when it starts, and one that turns back uses the rest of it.
#' `in_transit()` tells where a unit off the map is.
#'
#' @inheritSection game_actions Units out of play
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F135 (verified): May a rail move pass friendly units that stand on the line? Played, reading A: yes:
#'   8.74 and 8.75 set no such limit. Reading B: no.
#' @param state A game.
#' @param units,unit Unit numbers or names.
#' @param path Rail hexes in order; the first is the hex of the units.
#' @param to `"Tunis"`, `"Gabes"`, `"Tripoli"`, `"Tripolitania"` or `"Nofilia"`
#'   for the map.
#'
#' @returns A game; `in_transit()` a tibble with `from`, `to`, `done` and `needed`.
#' @family movement
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("1 Test", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4)) |>
#'   add_custom_unit("Pz", "German", "Tripoli", strength_of("Pz III H", 5))
#' rail_move(game, "1 Test", c("C2002", "C2003", "C2004"))$units$hex
#' moved <- off_map_move(game, "Pz", "Tripolitania")
#' moved$units$hex
#' in_transit(off_map_move(game, "Pz", "Nofilia"), "Pz")
rail_move <- function(state, units, path) {
  local_rulings(state)
  ids <- ids_in_play(state, units)
  crew <- state$units[match(ids, state$units$unit_id), ]
  side <- crew$side[1]
  axis <- side == "axis"
  require_rule(all(crew$side == side) && (!axis || get_mark(state, "axis", "rolling stock") > 0), "8.71", "The Axis moves units on this railroad only with rolling stock of its own (54.4).")
  if (axis) require_step(state, axis_rail_steps(), "axis") else require_step(state, "rail", "commonwealth")
  require_rule(!axis || !railway_closed(state), "54.34", "The railway is closed this stage: in one operations stage of each month it carries nothing.")
  require_own_counter(state, ids)
  path <- hex_id(path)
  require_rule(length(path) >= 2 && all(crew$hex == path[1]), "8.73", "The units must start on the first rail hex of the path.")
  require_rule(all(crew$cp_spent == 0), "8.73", "Units that go by rail have spent no capability points in the stage.")
  rails <- working_rails(state)
  linked <- map2_lgl(head(path, -1), tail(path, -1), \(a, b) any((rails$from == a & rails$to == b) | (rails$from == b & rails$to == a)))
  require_rule(all(linked), "8.76", "The path is not a railroad that is built and intact.")
  foes <- filter(state$units, .data$active, .data$side != .env$side, on_map(.data$hex))
  require_rule(!path[1] %in% controlled_hexes(state, other_side(side)), "8.73", "Units in an enemy zone of control do not go by rail.")
  require_rule(!any(path[-1] %in% c(foes$hex, enemy_controlled(state, side))), "8.73", "Trains enter no enemy-occupied hex and no enemy zone of control.")
  # F135: 8.74 and 8.75 set no limit on passing friendly units on the line (A); under B a train passes none.
  between <- head(path[-1], -1)
  require_rule(ruling("F135") == "A" || !any(between %in% state$units$hex[state$units$active & state$units$side == side]), "8.74",
               "The train does not pass friendly units that stand on the line.")
  require_rule(axis || !rail_barred(state, path), "8.78", "Rail hexes west of a rail hex held by an Axis combat unit are not used.")
  require_rule(!axis || all(path %in% axis_rails(state, path[1])), "54.41", "The Axis runs trains only over the connected rail hexes that it controls.")
  east <- hex_xy(tail(path, 1))$x > hex_xy(path[1])$x
  way <- paste("rail", if (east) "east" else "west")
  run <- paste(side, "railway", rail_direction(path[1], tail(path, 1)))
  require_rule(get_mark(state, side, way) == 0, "8.74", paste("A stack has gone", if (east) "east" else "west", "by rail in this stage."))
  require_rule(get_mark(state, run, "tons") == 0, "54.31", "The railway has carried supplies that way in this stage; it carries units or supplies, not both.")
  all_ids <- unique(unlist(map(ids, \(id) carried_with(state, id))))
  points <- transport_points(state, ids)
  require_rule(points <= 2, "8.75", "Rail movement carries at most two stacking points.")
  require_rule(!axis || points <= rail_units(get_mark(state, "axis", "rolling stock"), length(axis_rails(state, path[1]))), "54.44",
               "Each stacking point needs rolling stock for 900 tons.")
  state |>
    set_units(all_ids, hex = tail(path, 1)) |>
    carry_cargo(all_ids, tail(path, 1)) |>
    set_mark(side, way, 1, "stage") |>
    set_mark(run, "troops", 1, "stage") |>
    set_mark(all_ids, "by rail", 1, if (axis && ruling("F206") != "A") "segment" else "stage") |>
    require_stacking(tail(path, 1)) |>
    note(if (axis) "54.44" else "8.72", paste(crew$name, collapse = ", "), " go by rail from ", path[1], " to ", tail(path, 1))
}

road_from <- function(map, hex, n) {
  roads <- filter(map$routes, .data$type == "road")
  along <- hex
  for (i in seq_len(n)) {
    ahead <- c(roads$to[roads$from %in% along], roads$from[roads$to %in% along])
    along <- head(unique(c(along, ahead)), n)
  }
  along
}

off_map_places <- c("Tunis", "Gabes", "Tripoli", "Tripolitania", "Nofilia")

transit_of <- function(hex) {
  parts <- str_match(hex, "^in transit from (.+) to (.+)$")
  list(from = parts[, 2], to = parts[, 3])
}

#' @rdname rail_move
#' @export
off_map_move <- function(state, unit, to = "Tripolitania") {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  convoy <- me$category %in% c("truck", "replacement", "sgsu")
  require_rule(me$side == "axis", "8.82", "Only Axis land units enter the boxes off the map.")
  require_step(state, if (convoy) "truck convoy" else "movement", me$side)
  require_own_counter(state, me$unit_id)
  require_rule(to %in% off_map_places, "8.81", paste(to, "is not a box off the map."))
  ids <- carried_with(state, me$unit_id)
  require_tripoli_release(state, ids)
  cpa <- unit_cpa(state, me$unit_id)
  trip <- transit_of(me$hex)
  moving <- !is.na(trip$from)
  from <- if (moving) trip$from else if (on_map(me$hex)) "Nofilia" else me$hex
  goal <- if (moving) trip$to else to
  if (on_map(me$hex)) require_rule(me$hex == hex_id("A2802"), "8.85", "A unit leaves the map from hex A2802.")
  require_rule(from %in% off_map_places && from != goal && to %in% c(from, goal), "8.84", paste(me$name, "is on its way from", from, "to", goal))
  require_rule(me$cp_spent == 0 && collapsed_may("move", me$cohesion), if (on_map(me$hex)) "8.85" else "8.83",
               "A stage of movement off the map takes exactly the allowance of the unit, from the start of the stage.")
  needed <- off_map_stages(from, goal, cpa)
  done <- get_mark(state, me$unit_id, "transit") + if (to == goal) 1 else -1
  # 8.83, 8.84: no box on the way holds a dump, so the fuel of the whole way is spent at the start; a unit that turns back uses what is left of it.
  unpaid <- if (!moving) needed else if (to == goal) 0 else max(0, 2 * get_mark(state, me$unit_id, "transit") - needed)
  if (unpaid > 0) state <- burn_fuel(state, me, ids, cpa, unpaid)
  state <- spend_cp(state, ids, cpa, cpa)
  rows <- match(ids, state$units$unit_id)
  state$units$moved_now[rows] <- TRUE
  place <- if (done >= needed) goal else if (done <= 0) from else paste("in transit from", from, "to", goal)
  if (place == "Nofilia") {
    own <- points_away(state, ids)
    road <- road_from(state$map, "A2802", 100)
    held <- road %in% state$units$hex[state$units$active & state$units$side != me$side]
    # 8.85, 9.25: five stacking points and five units without points to a hex of the road.
    place <- detect(road[cumsum(held) == 0], \(h) stack_points(state, h, side = "axis") + own <= 5 && stack_ok(set_units(state, ids, hex = h), h))
    require_rule(!is.null(place), "8.85", paste("The road from A2802 has no room for", me$name))
  }
  state$units$hex[rows] <- place
  state |>
    carry_cargo(ids, place) |>
    set_mark(ids, "transit", if (place %in% c(from, goal) || on_map(place)) 0 else done, "game") |>
    note("8.84", me$name, " moves off the map from ", from, " toward ", to, ": now in ", place)
}

#' @rdname rail_move
#' @export
in_transit <- function(state, unit) {
  local_rulings(state)
  me <- unit_of(state, unit)
  trip <- transit_of(me$hex)
  if (is.na(trip$from)) return(tibble(from = character(), to = character(), done = numeric(), needed = numeric()))
  tibble(from = trip$from, to = trip$to, done = get_mark(state, me$unit_id, "transit"),
         needed = off_map_stages(trip$from, trip$to, unit_cpa(state, me$unit_id)))
}

# Helpers of the state actions above (round 1 fixes). They read the game and
# refuse or mark; the rule functions stay as they are.

# 8.23: which movement segment of its phase a side is in. The stage-long mark
# counts the segments in which the side has moved, the segment-long marks say
# whether this segment is counted and whether the unit has moved in it.
movement_segment <- function(state, me) {
  begun <- get_mark(state, me$side, "movement segments")
  now <- get_mark(state, me$side, "movement now") > 0
  list(later = begun + (if (now) 0 else 1) > 1 || get_mark(state, me$side, "movement repeated") > 0,
       moved_here = get_mark(state, me$unit_id, "moved in segment") > 0)
}

count_movement_segment <- function(state, me) {
  if (get_mark(state, me$side, "movement now") == 0) {
    state <- state |>
      set_mark(me$side, "movement segments", get_mark(state, me$side, "movement segments") + 1, "stage") |>
      set_mark(me$side, "movement now", 1, "segment")
  }
  set_mark(state, carried_with(state, me$unit_id), "moved in segment", 1, "segment")
}

# 12.44 with its erratum: the pin holds the battalion fired at, so a parent may
# not carry it along.
require_unpinned_attached <- function(state, me) {
  ids <- setdiff(carried_with(state, me$unit_id), me$unit_id)
  held <- state$units$name[state$units$unit_id %in% ids & state$units$pinned]
  require_rule(length(held) == 0, "12.44", paste0(paste(held, collapse = ", "), " is pinned and may not move with ", me$name, "."))
  invisible(state)
}

# F113: the erratum to 12.44 pins only the battalion fired at, and section 13
# does not say what the rest of its formation may do in a retreat before
# assault. Reading A (literal text, the recorded default): what is not pinned
# retreats, the pinned unit does not, and no parent carries it. Reading B: a
# unit of its formation retreats only once it has been detached by
# detach_unit(). Reading C: as A, and the units that part are detached for the
# points of 19.43, the pinned unit from a parent that leaves and a unit that
# leaves from the formation that stays.
part_from_pinned <- function(state, me) {
  under <- with_attached(state, me$unit_id)
  top <- me$unit_id
  while (!is.na(over <- state$units$attached_to[match(top, state$units$unit_id)])) top <- over
  pinned <- state$units$unit_id[state$units$pinned & state$units$active]
  below <- intersect(setdiff(under, me$unit_id), pinned)
  beside <- intersect(setdiff(with_attached(state, top), under), pinned)
  if (length(below) + length(beside) == 0) return(state)
  if (ruling("F113") == "A") {
    require_unpinned_attached(state, me)
    return(state)
  }
  if (ruling("F113") != "C") {
    require_unpinned_attached(state, me)
    held <- paste(state$units$name[match(beside, state$units$unit_id)], collapse = ", ")
    require_rule(FALSE, "13.1", paste0(me$name, " is attached to the formation of ", held, ", which is pinned, and retreats only once it is detached (19.43)."))
  }
  part <- function(state, id) {
    over <- state$units$attached_to[match(id, state$units$unit_id)]
    names <- state$units$name[match(c(id, over), state$units$unit_id)]
    state |>
      spend_cp(c(id, over), 1) |>
      set_units(id, attached_to = NA_integer_) |>
      set_mark(id, "detached from", over, "segment") |>
      note("19.43", names[1], " is detached from ", names[2], " for the retreat before assault (F113)")
  }
  if (length(beside) > 0) state <- part(state, me$unit_id)
  for (id in below) {
    if (id %in% with_attached(state, me$unit_id)) state <- part(state, id)
  }
  state
}

# 41.91, point 3: in an enemy zone of control when pinned. The air game records
# it with the mark "air pinned in zone" when the pin is made. Without the mark:
# air missions come before all movement of the stage, so the zone is that of the
# enemy units that have not moved since.
air_pinned_in_zone <- function(state, me) {
  # F153: the zone the unit was in when pinned (A); under B any enemy zone it is in when it wants to move.
  if (ruling("F153") == "B") return(me$hex %in% enemy_controlled_from(state, me))
  marked <- get_mark(state, me$unit_id, "air pinned in zone", missing = NA)
  if (!is.na(marked)) return(marked > 0)
  moved <- state$units$unit_id[state$units$side != me$side & state$units$moved_now]
  me$hex %in% enemy_controlled_from(set_units(state, moved, active = FALSE), me)
}

# 31.0, item 2: the Rommel counter on its own reacts to any unit but the Long
# Range Desert Group, also to a faster one that announces a close assault, and
# retreats before assault through enemy zones of control at no penalty.
is_rommel <- function(state, me) me$name == "Rommel" && me$side == "axis" && length(with_attached(state, me$unit_id)) == 1

# 41.92, 41.91: a reaction and a retreat before assault are voluntary moves. In
# the other player's part the pinned unit makes neither; where 41.91 applies it
# does not leave the enemy zone of control it was pinned in.
require_air_pin_allows <- function(state, me) {
  held <- bombed_unit(state, me)
  require_rule(held$may_move && held$cpa > 0, "41.92", paste(me$name, "is pinned from the air."))
  require_rule(held$may_leave_zoc || !air_pinned_in_zone(state, me), "41.91", paste(me$name, "is pinned from the air and may not leave the enemy zone of control it is in."))
  invisible(state)
}

# 42.34, 42.47: a unit flown in or dropped this stage does not choose to pass its
# allowance, and one flown in has spent all of it.
landed_limit <- function(state, id, cpa) if (get_mark(state, id, "air landed") > 0) cpa else Inf

landed_case <- function(state, id) c("8.17", "42.34", "42.47")[get_mark(state, id, "air landed") + 1]

# 52.6: the points an Italian battalion without its pasta point may still spend
# by choice, as a limit on what the moving unit has spent.
pasta_limit <- function(state, me, limit = Inf) {
  ids <- with_attached(state, me$unit_id)
  rows <- state$units[match(ids, state$units$unit_id), ]
  short <- rows$nation == "Italian" & get_mark(state, ids, "no pasta") > 0
  if (!any(short)) return(limit)
  left <- map_dbl(rows$unit_id[short], \(id) unit_cpa(state, id)) - rows$cp_spent[short]
  min(limit, me$cp_spent + max(0, min(left)))
}

# 52.52, 51.23: what supply_limits() gives for a voluntary move in the logistics
# game. A unit that may not choose to pass its allowance has what is left of it
# as a limit, the points for breaking contact included, in the points of the
# moving unit; `case` is set where that is the lowest limit. `zoc` names a unit
# that may not choose to enter an enemy zone of control.
supply_bars <- function(state, me, limit = Inf) {
  found <- list(limit = limit, case = NA_character_, zoc = NA_character_)
  if (!isTRUE(state$options$logistics)) return(found)
  for (id in with_attached(state, me$unit_id)) {
    short <- supply_limits(state, id)
    if (is.na(short$lacks)) next
    row <- match(id, state$units$unit_id)
    if (!short$may_enter_zoc && is.na(found$zoc)) found$zoc <- state$units$name[row]
    if (short$may_exceed_cpa) next
    left <- me$cp_spent + max(0, unit_cpa(state, id) - state$units$cp_spent[row])
    if (left < found$limit) found <- utils::modifyList(found, list(limit = left, case = short$case))
  }
  found
}

# 48.0, segment 5: a unit that trains does not move by choice for the rest of
# the operations stage. train_units() leaves the mark "trained".
require_not_training <- function(state, me) {
  ids <- with_attached(state, me$unit_id)
  busy <- state$units$name[match(ids[get_mark(state, ids, "trained") > 0], state$units$unit_id)]
  require_rule(length(busy) == 0, "48.0", paste(paste(busy, collapse = ", "), "trains in this operations stage and may not move voluntarily."))
  invisible(state)
}

# 26.24, 26.25: engineers go along only if they are there. An engineer unit or a
# Commonwealth headquarters with engineering capacity in the moving formation
# always counts; one that is only stacked with it counts when the caller says
# that it goes along. A Commonwealth tank battalion is an engineer unit against
# minefields while it has six Scorpion points (addendum 23.15). An engineer
# company clears its own way but takes no other unit along.
engineer_escort <- function(state, me, path, engineers = FALSE) {
  fields <- state$works$hex[state$works$kind == "minefield"]
  if (!any(path[-1] %in% fields)) return(engineers)
  flails <- state$strength[state$strength$model %in% "Scorpion", ]
  flails <- unique(flails$unit_id[map_dbl(flails$unit_id, \(id) sum(flails$toe[flails$unit_id == id])) >= 6])
  sapper <- state$units$active & state$units$side == me$side &
    ((state$units$engineering & !state$units$headquarters & (state$units$stacking >= 1 | state$units$unit_id == me$unit_id)) | (state$units$headquarters & state$units$engineering & state$units$side == "commonwealth") |
       (state$units$unit_id %in% flails & state$units$side == "commonwealth"))
  inside <- any(sapper & state$units$unit_id %in% with_attached(state, me$unit_id))
  beside <- any(sapper & state$units$hex %in% c(me$hex, intersect(path[-1], fields)))
  require_rule(!engineers || inside || beside, "26.24", paste("No engineers are stacked with", me$name))
  inside || (engineers && beside)
}

# 9.31: no unit ends a reaction or a retreat before assault in a hex over its limit.
require_stacking <- function(state, hex) {
  require_rule(stack_ok(state, hex), "9.31", paste("Too many units in", hex))
  state
}

# 15.93: the mark "no contact" of a probe waives the points for breaking
# contact once; it goes when the unit moves.
clear_no_contact <- function(state, me) {
  ids <- carried_with(state, me$unit_id)
  state$marks <- pick_rows(state$marks, which(!(state$marks$mark == "no contact" & state$marks$subject %in% as.character(ids))))
  state
}

# Chart 54.2, note: light trucks gain one more breakdown point for each hex and
# hexside off the road. A unit that moves as light trucks has them in its
# points already; for any other unit they are kept apart for its light trucks.
add_light_bp <- function(state, ids, path, routes, mover) {
  rows <- state$units[match(ids, state$units$unit_id), ]
  off <- which(!routes %in% light_truck_roads())
  if (mover %in% c("light truck", "foot") || !any(rows$light > 0) || length(off) == 0) return(state)
  extra <- sum(map_dbl(off, \(i) 1 + length(setdiff(hexside(state$map, path[i], path[i + 1])$feature, "none"))))
  for (id in rows$unit_id[rows$light > 0]) state <- set_mark(state, id, "light bp", get_mark(state, id, "light bp") + extra, "stage")
  state
}
