#' Ports
#'
#' `port_spec()` reads chart 55.3 (55.0, 55.1, 55.12, 55.13); unlisted ports count
#' as the smallest. `port_type()` tells major ports, which take troops and supplies,
#' from minor ones, which take supplies only; both ship out both (55.11).
#' `port_capacity()` gives what a port can take in an operations stage, as the key
#' of chart 55.3 has it against the game-turn of 55.16: tonnage falls with the
#' level, rounded up (55.14), and by 10% for each stacking point brought in by the
#' player's own planning (55.15, errata to 30.57), and
#' a port with room for more than one stacking point loses a third of it when half of
#' the maximum tonnage comes in. `port_handles_troops()` applies the two-thirds limit
#' of 30.58. `starting_port_level()` for Tobruk in the first two scenario groups is
#' ruling F69.
#'
#' @param port Name of the port.
#' @param level Current efficiency level, the maximum if left out.
#' @param stacking_in Stacking points landed in the stage.
#' @param tons Tonnage landed in the stage.
#' @param bombed_out Whether bombing knocked the port out.
#' @param group Scenario group.
#'
#' @returns Tibbles, a logical or a number.
#' @family ports and convoys
#' @export
#' @examples
#' port_spec("Tobruk")
#' port_capacity("Benghazi", level = 1)
#' port_capacity("Tobruk", stacking_in = 1)
#' port_type(c("Tobruk", "Derna"))
#' # Tobruk at three and at four of its five levels
#' port_handles_troops("Tobruk", level = 3)
#' port_handles_troops("Tobruk", level = 4)
#' starting_port_level("Tobruk", group = 1)
#' starting_port_level("Benghazi", group = 2)
port_spec <- function(port = "Tobruk") {
  rows <- charts[["55.3"]]$rows
  row <- rows[[if (port %in% names(rows)) port else "all others"]]
  points <- function(value) if (is.null(value)) 0 else if (is.character(value)) 0.5 else as.numeric(value)
  tibble(port = port, level = row[[1]], stacking_in = points(row[[2]]), stacking_out = points(row[[3]]), tons = as.numeric(row[[4]]))
}

#' @rdname port_spec
#' @export
port_type <- function(port = "Tobruk") if_else(map_dbl(port, \(p) port_spec(p)$stacking_in) >= 1, "major", "minor")

#' @rdname port_spec
#' @export
port_capacity <- function(port = "Tobruk", level = port_spec(port)$level, stacking_in = 0, tons = 0) {
  spec <- port_spec(port)
  share <- min(level, spec$level) / spec$level
  capacity <- ceiling_safe(spec$tons * share)
  # 55.3: "one zero-point unit" is written 0.5 and stays below a point.
  room <- if (spec$stacking_in < 1) spec$stacking_in * ceiling_safe(share) else ceiling_safe(spec$stacking_in * share)
  if (spec$stacking_in > 1 && tons >= 0.5 * spec$tons) room <- floor_safe(room * 2 / 3)
  tibble(port = port, tons = max(0, capacity - ceiling_safe(0.1 * spec$tons * stacking_in)), stacking_in = room,
         stacking_out = ceiling_safe(spec$stacking_out * share))
}

#' @rdname port_spec
#' @export
port_handles_troops <- function(port = "Tobruk", level = port_spec(port)$level, bombed_out = FALSE) {
  !bombed_out && level > 0 && ceiling(100 * level / port_spec(port)$level) >= 67
}

#' @rdname port_spec
#' @export
starting_port_level <- function(port = "Tobruk", group = 1) {
  if (port == "Tobruk" && group <= 2) return(tobruk_start(group))
  if (port == "Benghazi" && group == 2) return(0)
  if (port == "Benghazi" && group == 4) return(1)
  if (port == "Bizerta") return(0)
  port_spec(port)$level
}

# 60.7, 61.6, F69: a ruling on F69 decides; without one the level is that of the version of the game in force.
tobruk_start <- function(group) {
  set <- active_rulings()[["F69"]]
  if (!is.null(set)) return(tobruk_levels[[set]])
  levels <- tab("port_start")
  levels$level[match(paste("Tobruk", group), levels$key)]
}

tobruk_levels <- c(A = 7, B = 5, C = 2)

#' Blocked and mined harbours
#'
#' `harbor_work()` gives the supplies to block or clear one level (55.2, 55.22,
#' 55.23, 55.24, 55.26) and the engineer units needed; Bizerta, Tripoli,
#' Alexandria, Aboukir and Rosetta are never blocked (55.21). Tobruk starts three
#' levels down because of the San Giorgio (55.25). `clear_mines()` rolls for each
#' mine (55.27).
#' `port_recovery()` restores a level in a stage without losses to bombs (55.18).
#' `bizerta_opens()` rolls for the port from game-turn 35 on (55.17).
#'
#' @param port Name of the port.
#' @param work `"block"` or `"clear"`.
#' @param rolls One die for each mine.
#' @param level Level.
#' @param blocked Levels lost to blocking and mines, which do not recover.
#' @param bombed Whether the port lost a level to bombs this stage.
#' @param turn Game-turn.
#' @param roll Sum of two dice.
#'
#' @returns A tibble, numbers and a logical.
#' @family ports and convoys
#' @export
#' @examples
#' harbor_work("Tobruk", "block")
#' clear_mines(c(2, 5))
#' bizerta_opens(40, roll = 12)
#' port_recovery("Tobruk", level = 3)
#' # Levels lost to blocking do not come back by themselves
#' port_recovery("Tobruk", level = 2, blocked = 3)
harbor_work <- function(port = "Tobruk", work = c("block", "clear")) {
  work <- match.arg(work)
  barred <- c("Bizerta", "Tripoli", "Alexandria", "Aboukir", "Rosetta")
  require_rule(work == "clear" || !port %in% barred, "55.21", paste(port, "may not be blocked."))
  cost <- if (work == "block") {
    if (port == "Tobruk") c(50, 25) else c(25, 10)
  } else {
    switch(port, Tobruk = c(25, 10), Benghazi = c(100, 50), c(50, 25))
  }
  tibble(port = port, work = work, ammunition = cost[1], stores = cost[2], engineer_units = if (work == "clear" && port == "Benghazi") 2 else 1)
}

#' @rdname harbor_work
#' @export
clear_mines <- function(rolls = roll_d6()) sum(rolls <= 3)

#' @rdname harbor_work
#' @export
port_recovery <- function(port = "Tobruk", level = 0, blocked = 0, bombed = FALSE) {
  if (bombed) level else max(level, min(level + 1, port_spec(port)$level - blocked))
}

#' @rdname harbor_work
#' @export
bizerta_opens <- function(turn = 35, roll = roll_2d6()) turn >= 35 && roll == 12

#' Axis convoys
#'
#' `convoy_level()` is the letter for a game-turn (56.4) and `convoy_tonnage()` the
#' tonnage for the next one (56.5, 56.21). `convoy_lanes()` lists the lanes in use
#' (56.1, 56.11, 56.12): lanes 4 and 5 open with the second game-turn of May 1941
#' (56.14) and the lane to Bizerta with game-turn 35 (55.17).
#' `convoy_flak()` gives one flak point for each 1,000 tons (56.16) and
#' `convoy_losses()` spreads a bombing result over the cargo, rounded up (41.67).
#' `convoy_reach()` tests whether planes can reach a lane (56.18, 41.62).
#'
#' @param turn Game-turn in which the convoy sails.
#' @param level Letter.
#' @param roll One die.
#' @param tons Tonnage in a lane.
#' @param cargo Named amounts for each type of cargo.
#' @param percent Percentage lost.
#' @param lane Lane number.
#' @param base `"Malta"`, `"Sicily"`, `"Italy"`, `"Crete"` or `"Africa"`.
#' @param range Range of the plane.
#' @param to_rally Named distances from an African base to Benghazi, Derna and
#'   Tobruk.
#'
#' @returns A letter, numbers, a tibble or a logical.
#' @family ports and convoys
#' @export
#' @examples
#' convoy_tonnage(convoy_level(55), roll = 4)
#' convoy_lanes(10)
#' convoy_losses(c(fuel = 805, stores = 90), percent = 20)
#' convoy_reach(2, "Malta", range = 90)
#' convoy_flak(tons = 3500)
convoy_level <- function(turn = 1) {
  date <- turn_date(turn)
  value <- charts[["56.4"]]$months[[as.character(date$year)]][[month.abb[date$month]]]
  if (is.null(value)) NA_character_ else value
}

#' @rdname convoy_level
#' @export
convoy_tonnage <- function(level = "B", roll = roll_d6()) {
  terms <- unlist(charts[["56.5"]]$levels[[level]])
  1000 * ceiling_safe((terms[[1]] + terms[[2]] * roll) / 1000)
}

#' @rdname convoy_level
#' @export
convoy_lanes <- function(turn = 1) {
  lanes <- map(charts[["56.18"]]$rows, \(r) tibble(lane = r[[1]], route = r[[2]])) |> list_rbind()
  if (turn < date_turn(1941, 5, 2)) lanes <- filter(lanes, !.data$lane %in% 4:5)
  if (turn < 35) lanes <- filter(lanes, .data$lane != 1)
  mutate(lanes, port = str_extract(.data$route, "\\w+$"))
}

#' @rdname convoy_level
#' @export
convoy_flak <- function(tons = 1000) floor(tons / 1000)

#' @rdname convoy_level
#' @export
convoy_losses <- function(cargo = c(fuel = 100), percent = 10) pmin(cargo, ceiling_safe(cargo * percent / 100))

#' @rdname convoy_level
#' @export
convoy_reach <- function(lane = 2, base = "Malta", range = 90, to_rally = c(Benghazi = 0)) {
  lane_distance(lane, base, to_rally) <= range
}

lane_distance <- function(lane = 2, base = "Malta", to_rally = c(Benghazi = 0)) {
  spec <- charts[["56.18"]]
  row <- detect(spec$rows, \(r) r[[1]] == lane)
  distance <- function(name) {
    at <- match(name, unlist(spec$columns))
    value <- if (is.null(row) || is.na(at)) NULL else row[[at]]
    if (is.null(value)) Inf else value
  }
  if (base != "Africa") return(distance(base))
  min(map2_dbl(names(to_rally), to_rally, \(name, leg) leg + distance(name)))
}

rally_legs <- function(base) {
  places <- c("Benghazi", "Derna", "Tobruk")
  set_names(map_dbl(places, \(p) min(map_dbl(hex_id(locations$hex[[match(p, locations$place)]]), \(h) hex_distance(base, h)))), places)
}

#' Coastal shipping
#'
#' `coastal_voyage()` adds up the points an Axis coastal ship spends and tests them
#' against its allowance: one for each sea hex and five each to load and
#' unload, within an allowance of 50 (56.3, 56.31, 56.34). The ships move only in the
#' truck convoy phase (56.32), cannot be attacked and stay out of neutralized and
#' enemy ports (56.33), and may call at several ports (56.35); see [sail_coastal()].
#'
#' @param sea_hexes Sea hexes moved.
#' @param loads,unloads Number of times the ship loads and unloads.
#'
#' @returns A tibble with `cp` and `allowed`.
#' @family ports and convoys
#' @export
#' @examples
#' coastal_voyage(38, loads = 1, unloads = 1)
coastal_voyage <- function(sea_hexes = 0, loads = 0, unloads = 0) {
  cp <- sea_hexes + 5 * (loads + unloads)
  tibble(cp = cp, allowed = cp <= 50)
}

#' Commonwealth fleet
#'
#' `damage_ship()` lowers the gun rating, and flak in proportion (30.13, 30.34).
#' `ship_bombardment()` gives actual barrage points: battleships and heavy cruisers
#' reach the next hex at half strength (30.21, 30.22). `coastal_battery()` turns
#' raw barrage points into bomb points against a ship (30.35). `ship_may_sail()`
#' applies the time in port (30.16, 30.25) and the 50% rule (30.36); time at Valletta
#' is ruling F43. `chariot_raid()` gives the damage of the raid on Alexandria
#' (30.46). Gun and flak ratings are printed on the counters; only two were
#' extracted, so they are arguments here.
#'
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F131 (inferred): May a ship that fell below half of its gun rating sail when repaired to exactly half?
#'   Played, reading A: no: only when repaired to above 50% (30.36#1). Reading B: yes: at 50%
#'   it is no longer below.
#' @param gun,aa Printed gun and flak ratings.
#' @param damage Damage points.
#' @param type `"BB"`, `"CA"`, `"CL"`, `"CLAA"` or `"DD"`.
#' @param distance Hexes between ship and target, 0 or 1.
#' @param raw Raw barrage points of guns.
#' @param vulnerability Vulnerability rating of the guns.
#' @param emplaced Whether the guns are emplaced.
#' @param current Current gun rating.
#' @param stages_in_port,stages_at_sea Stages since the last action.
#' @param port `"Alexandria"` or `"Valletta"`.
#' @param mending Whether the ship fell below half its gun rating and is under
#'   repair: it then needs more than half to sail, not just half.
#' @param roll One die.
#' @param dice Dice for damage.
#'
#' @returns Numbers, a tibble or a logical.
#' @family ports and convoys
#' @export
#' @examples
#' damage_ship(gun = 4, aa = 8, damage = 2)
#' ship_bombardment(6, "BB", distance = 1)
#' chariot_raid(roll = 1, dice = c(3, 4, 5))
#' coastal_battery(raw = 12, vulnerability = 6)
#' coastal_battery(raw = 12, vulnerability = 4, emplaced = TRUE)
#' # A ship below half of its gun rating stays in port until it has more than half
#' ship_may_sail(gun = 6, current = 2)
#' ship_may_sail(gun = 6, current = 3, mending = TRUE)
#' ship_may_sail(gun = 6, current = 4, stages_in_port = 4, stages_at_sea = 2)
damage_ship <- function(gun = 6, aa = 12, damage = 0) {
  left <- pmax(0, gun - damage)
  tibble(aa = round_half_up(.env$aa * left / .env$gun), gun = left, sunk = left == 0) |>
    select("gun", "aa", "sunk")
}

#' @rdname damage_ship
#' @export
ship_bombardment <- function(gun = 6, type = "BB", distance = 0) {
  if (type == "SG") return(if (distance == 1) gun else 0)
  if (distance == 0) return(gun)
  if (distance == 1 && type %in% c("BB", "CA")) gun / 2 else 0
}

#' @rdname damage_ship
#' @export
coastal_battery <- function(raw = 0, vulnerability = 6, emplaced = FALSE) {
  if (emplaced) raw else if (vulnerability >= 6) raw / 2 else 0
}

#' @rdname damage_ship
#' @export
ship_may_sail <- function(gun = 6, current = 6, stages_in_port = 2, stages_at_sea = 0, port = "Alexandria", mending = FALSE) {
  needed <- 2 * min(stages_at_sea, 3)
  if (port == "Valletta" && needed > 0 && ruling("F43") == "B") return(FALSE)
  (current > 0.5 * gun || (!mending || ruling("F131") == "B") && current == 0.5 * gun) && current > 0 && (stages_at_sea %in% 1:2 && stages_in_port == 0 || stages_in_port >= needed)
}

#' @rdname damage_ship
#' @export
chariot_raid <- function(roll = roll_d6(), dice = roll_d6(3)) {
  sum(head(dice, c(3, 2, 2, 1, 1, 0)[roll]))
}

#' Sea transport of troops
#'
#' `sea_transfer_allowed()` tests a transfer of troops between two ports (30.5):
#' both friendly, neither bombed out, within the smaller of the two capacities.
#' Landing costs the whole allowance
#' (30.55).
#'
#' @param from,to Ports.
#' @param stacking Stacking points; units without stacking points count half.
#' @param from_level,to_level Efficiency levels.
#' @param tons Supplies that the port of destination has taken in this stage (30.57).
#'
#' @returns A logical.
#' @family ports and convoys
#' @export
#' @examples
#' sea_transfer_allowed("Alexandria", "Tobruk", stacking = 1)
sea_transfer_allowed <- function(from = "Alexandria", to = "Tobruk", stacking = 1,
                                 from_level = port_spec(from)$level, to_level = port_spec(to)$level, tons = 0) {
  port_handles_troops(from, from_level) && port_handles_troops(to, to_level) &&
    stacking <= min(port_capacity(from, from_level)$stacking_out, port_capacity(to, to_level, tons = tons)$stacking_in)
}
