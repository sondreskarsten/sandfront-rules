#' Fuel
#'
#' `fuel_use()` is the fuel for movement: the rate for each strength point and each
#' five capability points or part of five (49.0, 49.1, 49.11, 49.12, 49.13);
#' motorcycles and towing have no rate and use none. The rates are those of chart
#' 49.19 and the same for both sides. `fuel_capacity()` is the amount
#' carried (49.14). `evaporate()` is the loss of fuel and water each game-turn, 6%
#' or 9% for the Commonwealth to the end of August 1941, and 5% in hot weather
#' (49.3, 52.44).
#'
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F133 (inferred): Does fuel in the boxes off the map and aboard coastal ships evaporate? Played,
#'   reading B: no: only fuel on the map (49.3#3). Reading A: yes: fuel is lost wherever it is
#'   kept (49.3#2); only convoys at sea are exempt (49.3#3).
#' @param strength A strength table, see [strength_of()].
#' @param cp Capability points spent on movement.
#' @param trucks Truck points that move along, at rate 1.
#' @param amount Points of fuel or water.
#' @param nation `"Commonwealth"`, `"German"` or `"Italian"`.
#' @param turn Game-turn.
#' @param hot Whether this is the loss when hot weather is rolled.
#'
#' @returns Numbers; `evaporate()` gives what is left.
#' @family supply
#' @export
#' @examples
#' fuel_use(strength_of("Matilda Mk.II", 4), cp = 12)
#' fuel_capacity(strength_of("Matilda Mk.II", 4))
#' evaporate(1000, "Commonwealth", turn = 5)
fuel_use <- function(strength = strength_of(), cp = 5, trucks = 0) {
  steps <- ceiling_safe(cp / 5)
  sum(strength$toe * coalesce(strength$fuel_rate, 0)) * steps + trucks * steps
}

#' @rdname fuel_use
#' @export
fuel_capacity <- function(strength = strength_of()) {
  sum(strength$toe * coalesce(strength$fuel_rate, 0) * ceiling_safe(coalesce(strength$cpa, 0) / 5))
}

#' @rdname fuel_use
#' @export
evaporate <- function(amount = 100, nation = "German", turn = 1, hot = FALSE) {
  percent <- if (hot) 5 else if (nation == "Commonwealth" && turn < date_turn(1941, 9, 1)) 9 else 6
  if (is.finite(amount)) amount - floor_safe(amount * percent / 100) else amount
}

#' Ammunition
#'
#' `ammunition_use()` gives the points spent by the strength points that fire,
#' attack or defend (50.0, 50.1,
#' 50.11, 50.13, 50.14 and chart 50.2 with its errata): each function of a weapon has
#' its own rate, and a player saves ammunition by using fewer points. Ammunition
#' is used from the hex, from first line trucks or from a dump, not from convoys
#' (50.15, 50.17).
#'
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F154 (ruling needed): How much ammunition does a TOE point carry without trucks when it has several kinds
#'   of fire? Played, reading A: enough for one fire of its costliest kind. Reading B: enough
#'   for one fire of each kind.
#' @param toe Strength points used.
#' @param action `"barrage"`, `"anti-armor"`, `"assault"` or `"anti-air"`, the last
#'   for each target group.
#' @param class Class of the weapon or troops.
#' @param heavy Whether infantry has machineguns or heavy weapons.
#'
#' @returns A number.
#' @family supply
#' @export
#' @examples
#' ammunition_use(4, "barrage")
#' ammunition_use(5, "assault", "infantry")
ammunition_use <- function(toe = 1, action = c("barrage", "anti-armor", "assault", "anti-air"), class = "infantry", heavy = FALSE) {
  rate <- switch(
    match.arg(action),
    barrage = 4,
    `anti-armor` = 3,
    assault = if_else(class %in% c("infantry", "engineer", "construction", "headquarters") & !heavy, 1, 2),
    `anti-air` = 2
  )
  toe * rate
}

#' Stores
#'
#' `stores_use()` gives the stores for a game-turn (51.0): four for each strength
#' point (51.11), two on half rations (51.2, 51.23), one for a headquarters or
#' engineer unit (51.13) and two for each guard point (51.17). A stores point
#' weighs a ton and is used in the hex, unloaded (51.15). Prisoners eat each operations stage, see
#' [prisoner_care()]. `starvation()` gives the points infantry loses after every two
#' game-turns in a row without stores (51.22). In a game the loss is rounded for the units of a
#' hex together (open point F122, reading B, which lets every printed step take points);
#' under reading A it is rounded for each unit.
#'
#' @param toe Strength points.
#' @param kind `"unit"`, `"headquarters"`, `"engineer"` or `"guard"`.
#' @param half_rations Whether the unit is on half rations.
#' @param turns Game-turns in a row without stores.
#'
#' @returns Numbers.
#' @family supply
#' @export
#' @examples
#' stores_use(6)
#' starvation(30, turns = 4)
stores_use <- function(toe = 1, kind = c("unit", "headquarters", "engineer", "guard"), half_rations = FALSE) {
  switch(match.arg(kind), unit = toe * if (half_rations) 2 else 4, headquarters = , engineer = 1, guard = 2 * toe)
}

#' @rdname stores_use
#' @export
starvation <- function(toe = 10, turns = 0) {
  if (turns < 2 || turns %% 2 != 0) 0 else pmin(toe, round_half_up(toe * turns / 100))
}

#' Water
#'
#' `water_use()` gives the points a unit needs in a stage (52.0): one for an infantry
#' battalion or company (52.41), one for each vehicle strength point and truck point
#' that moved (52.42), doubled in hot weather (52.43), and one more for the pasta of
#' an Italian battalion (52.4, 52.6, 29.3). Trucks carry it at the rates of chart
#' 54.2 (52.45). `draw_water()` rolls for a well with the amounts of chart 52.7
#' (52.12, 52.13) and `treat_well()` follows chart 52.8; a depleted well stays dry until a rainstorm (52.15). Pipelines
#' from the wells of major cities, and for the Commonwealth the railway, give
#' unlimited water (52.2, 52.21, 52.22, 52.23) and are built a hex a stage for 10
#' stores (52.24); the enemy destroys them by entering the hex (52.25). In a game the
#' Axis has the water of the railway from Tobruk in the El Alamein scenarios
#' (63.73), and the water of a railway ends where the line is cut, by destruction,
#' by a raid or by an enemy on it. An oasis
#' gives water and upkeep stores without end (52.3). `treat_well()`
#' is an attempt to poison or sweeten one (52.16, 52.17). `thirst_losses()` are the
#' points infantry loses after the first stage without water (52.53).
#'
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F134 (inferred): May the Commonwealth use the Barce-Benghazi railway as a pipeline? Played, reading A:
#'   no: it is not a working railway (52.22#2, #3). Reading B: yes: 52.22#3 bars the Axis
#'   only.
#' @param infantry_units Infantry battalions and companies.
#' @param vehicles Strength points and truck points that spent capability points.
#' @param weather Weather in the hex.
#' @param pasta Italian battalions, when stores are distributed.
#' @param place `"major city"`, `"oasis"`, `"village"` or `"bir"`.
#' @param roll One die.
#' @param check A die for depletion.
#' @param attempt `"poison"` or `"sweeten"`.
#' @param stages Operations stages in a row without water.
#'
#' @returns `draw_water()` a tibble with `water` and `depleted`, `treat_well()` a
#'   logical, the others numbers.
#' @family supply
#' @export
#' @examples
#' water_use(infantry_units = 3, vehicles = 12, weather = "hot")
#' draw_water("bir", roll = 5, check = 1)
#' treat_well("sweeten", roll = 3)
#' # Infantry points lost after one, two and three stages without water
#' thirst_losses(stages = 1:3)
water_use <- function(infantry_units = 0, vehicles = 0, weather = "normal", pasta = 0) {
  (infantry_units + vehicles) * weather_effects(weather)$water_multiplier + pasta
}

#' @rdname water_use
#' @export
draw_water <- function(place = "bir", roll = roll_d6(), check = roll_d6()) {
  if (place %in% c("major city", "oasis")) return(tibble(water = Inf, depleted = FALSE))
  column <- if (place == "village") "town" else "bir"
  tibble(water = as.numeric(charts[["52.7"]][[column]][[roll]]),
         depleted = roll %in% unlist(charts[["52.7"]]$depletion_check[[column]]) && check == 1)
}

#' @rdname water_use
#' @export
treat_well <- function(attempt = c("poison", "sweeten"), roll = roll_d6()) {
  roll <= c(poison = 1, sweeten = 3)[[match.arg(attempt)]]
}

#' @rdname water_use
#' @export
thirst_losses <- function(stages = 0) as.numeric(stages >= 2)

#' Units without supplies
#'
#' `shortage()` gives what a shortage forbids or changes: fuel (49.4 of the
#' errata), ammunition (50.12 with errata), stores (51.21, 51.23), water (52.51,
#' 52.52) and pasta (52.6).
#'
#' @param lacks `"fuel"`, `"ammunition"`, `"stores"`, `"half rations"`, `"water"`
#'   or `"pasta"`.
#' @param class Class of the unit.
#'
#' @returns A tibble with one row: whether the unit may move, close assault, exceed
#'   its allowance and enter an enemy zone of control, the multiplier for its raw
#'   defence, the column shift for an attacker, disorganization points and whether
#'   it surrenders to anti-armor fire or close assault.
#' @family supply
#' @export
#' @examples
#' shortage("water", "tank")
#' shortage("ammunition")
shortage <- function(lacks = "water", class = "infantry") {
  armored <- class %in% c("tank", "recce", "mechanized infantry")
  foot <- class %in% c("infantry", "engineer", "construction", "headquarters")
  tibble(
    lacks = lacks,
    may_move = !(lacks == "fuel" && !foot || lacks == "water" && !foot),
    may_assault = !(lacks %in% c("water", "ammunition") || lacks == "fuel" && armored),
    may_exceed_cpa = !(lacks %in% c("water", "half rations", "pasta")),
    may_enter_zoc = !(lacks %in% c("ammunition", "half rations")),
    exerts_zoc = lacks != "ammunition",
    defence_multiplier = if (lacks == "water") 0.5 else 1,
    attacker_shift = if (lacks == "fuel" && class == "tank") 2 else 0,
    disorganization = if (lacks == "stores") 1 else 0,
    surrenders = lacks == "ammunition"
  )
}

#' Supply dumps
#'
#' `dump_capacity()` reads chart 54.12, which the rules call 54.13 (54.0, 54.1,
#' 54.11): any hex can hold a dump, major cities are natural ones, and either side
#' uses the dumps it holds (54.15). Dumps belong within one stage of truck travel
#' (54.16). `blow_dump()` resolves a demolition (54.14, 54.17). `captured_supplies()` is what
#' a captor can use: a third of the ammunition, rounded up, and half of the stores,
#' whose rounding is ruling F60 (50.16, 51.16).
#'
#' @param place `"major city"`, `"village"`, `"off-map"`, `"other"` or
#'   `"no dump"`.
#' @param roll One die.
#' @param extra_thirds Extra thirds of the basic allowance spent, 0 to 2.
#' @param division Whether a full division takes part.
#' @param stacking Stacking points of the units.
#' @param major_city Whether the dump is in a major city.
#' @param points Points of all supplies in the dump.
#' @param just_captured Whether the units have just captured it.
#' @param enemy_cp Distance to the nearest enemy in medium truck points.
#' @param ammunition,stores,fuel Captured points.
#'
#' @returns `dump_capacity()` and `captured_supplies()` tibbles, `blow_dump()` the
#'   percentage destroyed.
#' @family supply
#' @export
#' @examples
#' dump_capacity("village")
#' blow_dump(roll = 4, extra_thirds = 1, stacking = 2, points = 3000)
#' captured_supplies(ammunition = 100, fuel = 50)
dump_capacity <- function(place = "other") {
  row <- charts[["54.12"]]$rows[[c(`major city` = "four Tripoli to Tunis boxes, major city", `off-map` = "four Tripoli to Tunis boxes, major city",
                                   village = "village", other = "other terrain", `no dump` = "not a dump")[[place]]]]
  amounts <- if (is.null(row)) rep(Inf, 4) else as.numeric(unlist(row))
  tibble(ammunition = amounts[1], fuel = amounts[2], stores = amounts[3], water = amounts[4])
}

#' @rdname dump_capacity
#' @export
blow_dump <- function(roll = roll_d6(), extra_thirds = 0, division = FALSE, stacking = 2, major_city = FALSE,
                      points = 1000, just_captured = FALSE, enemy_cp = 0) {
  total <- roll + extra_thirds + division - (stacking <= 1) - 2 * major_city +
    (!major_city && points <= 500) - (!major_city && points >= 4000) + just_captured - (!just_captured && enemy_cp >= 20)
  if (total < -1) return(0)
  if (total > 7) return(100)
  as.numeric(charts[["54.17"]]$percent_destroyed[[as.character(total)]])
}

#' @rdname dump_capacity
#' @export
captured_supplies <- function(ammunition = 0, stores = 0, fuel = 0) {
  half <- stores / 2
  if (is.finite(half) && half %% 1 != 0) half <- if (ruling("F60") == "A") ceiling(half) else floor(half)
  tibble(ammunition = ceiling_safe(ammunition / 3), stores = half, fuel = fuel)
}

#' Trucks
#'
#' `truck_load()` reads what one truck point carries (54.2). `trucks_needed()` gives
#' the points for a load. `truck_cpa()` is the allowance: 40 for light and 30 for
#' other trucks in a convoy, 25, 20 or 15 with a unit (53.0, 53.2, 53.22). First
#' line trucks belong to a unit, second line trucks run between units and forward
#' dumps and third line trucks between ports and dumps (53.1, 53.11, 53.12, 53.13,
#' 53.14); the last two are convoys with counters and move in their own segment
#' (53.21). `supply_tons()` turns
#' points into tons (54.5).
#'
#' @param type `"light"`, `"medium"` or `"heavy"`.
#' @param cargo `"ammunition"`, `"fuel"`, `"stores"`, `"water"`, `"infantry"`,
#'   `"artillery"` or `"aa"`.
#' @param amount Points of cargo.
#' @param line 1, 2 or 3.
#' @param carries `"infantry"` or `"guns"`, for first line trucks.
#' @param ammunition,fuel,stores,water Points of supplies.
#'
#' @returns Numbers.
#' @family supply
#' @export
#' @examples
#' truck_load("medium", "fuel")
#' trucks_needed(500, "fuel", "heavy")
#' supply_tons(ammunition = 100, fuel = 800)
#' # Allowance of light trucks in a convoy and of medium trucks that carry guns
#' truck_cpa("light")
#' truck_cpa("medium", line = 1, carries = "guns")
truck_load <- function(type = "medium", cargo = "fuel") {
  column <- if (cargo %in% c("infantry", "artillery", "aa")) paste0("toe_", cargo) else cargo
  value <- charts[["54.2"]]$rows[[type]][[match(column, unlist(charts[["54.2"]]$columns))]]
  if (is.null(value)) 0 else as.numeric(value)
}

#' @rdname truck_load
#' @export
trucks_needed <- function(amount = 0, cargo = "fuel", type = "medium") ceiling_safe(amount / truck_load(type, cargo))

#' @rdname truck_load
#' @export
truck_cpa <- function(type = "medium", line = 2, carries = "infantry") {
  row <- charts[["54.2"]]$rows[[type]]
  value <- row[[if (line > 1) 3 else if (carries == "guns") 2 else 1]]
  if (is.null(value)) NA_real_ else as.numeric(value)
}

#' @rdname truck_load
#' @export
supply_tons <- function(ammunition = 0, fuel = 0, stores = 0, water = 0) ammunition * 4 + fuel * 0.125 + stores + water / 6

#' Railway
#'
#' `rail_capacity()` is the load for an operations stage in one direction: 1,500 tons
#' of supplies for the Commonwealth (54.31, 54.32), of one kind at a time (54.33), or
#' 300 tons for each set of rolling stock the Axis shipped, on at least five
#' connected hexes (54.4, 54.41, 54.43, 54.46); stock is lost with the fifth hex
#' (54.45) and the Axis lays no new track (54.42).
#' `rail_units()` is the number of stacking points the Axis can move; each needs stock
#' for 900 tons (54.44). `rolling_stock_cost()` is the price of a set.
#'
#' @param side `"commonwealth"` or `"axis"`.
#' @param stock Sets of rolling stock.
#' @param hexes Connected working hexes under control.
#' @param closed Whether this is the closed stage of the month (54.34).
#'
#' @returns A number of tons or stacking points, or a tibble.
#' @family supply
#' @export
#' @examples
#' rail_capacity("commonwealth")
#' rail_units(stock = 7, hexes = 12)
#' rolling_stock_cost(stock = 2)
rail_capacity <- function(side = "commonwealth", stock = 0, hexes = 5, closed = FALSE) {
  if (closed) return(0)
  if (side == "commonwealth") return(1500)
  if (hexes < 5) 0 else 300 * stock
}

#' @rdname rail_capacity
#' @export
rail_units <- function(stock = 0, hexes = 5) floor(rail_capacity("axis", stock, hexes) / 900)

#' @rdname rail_capacity
#' @export
rolling_stock_cost <- function(stock = 1) tibble(stores = 250 * stock, fuel = 100 * stock)

#' Trucks in a salt marsh
#'
#' `abandoned()` gives what happens to the men and guns of vehicles abandoned in a
#' salt marsh off a road or track (53.3, 53.31): with an enemy combat unit within
#' three hexes and no friendly one, infantry surrenders and guns are captured.
#' `leave_vehicles()` takes a unit into such a hex next to it, in its movement or
#' when it retreats before assault. Tanks, medium and heavy trucks stay there as
#' abandoned vehicles, which engineers can recover ([recover_vehicles()]); light
#' trucks and reconnaissance units may go there anyway (8.44). The men pay what the
#' hex costs on foot and go no further in the segment. What becomes of them and
#' their guns is settled when the movement segment ends, or at once in a retreat.
#'
#' @inheritSection game_actions Units out of play
#' @param enemy_within_3,friendly_within_3 Whether combat units are that near.
#' @param state A game.
#' @param unit Unit number or name.
#' @param to Salt marsh hex next to the unit.
#'
#' @returns A tibble with the fate of `infantry` and `guns`; `leave_vehicles()` a
#'   game.
#' @family supply
#' @export
#' @examples
#' abandoned(enemy_within_3 = TRUE)
#' map <- example_map()
#' marsh <- map$hexes$hex[map$hexes$terrain == "salt marsh"][1]
#' game <- game_new(map, strict = FALSE) |>
#'   add_custom_unit("Tanks", "Commonwealth", "C2004", strength_of("Matilda Mk.II", 5)) |>
#'   leave_vehicles("Tanks", marsh)
#' game$vehicles[, c("hex", "model", "status", "toe")]
abandoned <- function(enemy_within_3 = FALSE, friendly_within_3 = FALSE) {
  taken <- enemy_within_3 && !friendly_within_3
  tibble(infantry = if (taken) "surrenders" else "walks", guns = if (taken) "captured" else "abandoned")
}

#' @rdname abandoned
#' @export
leave_vehicles <- function(state, unit, to) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  to <- hex_id(to)
  retreating <- current_step(state)$key == "retreat"
  require_step(state, if (retreating) "retreat" else c("movement", "truck convoy"), if (!retreating) me$side)
  require_rule(!retreating || !me$side %in% phasing_side(state), "13.1", "Only non-phasing units retreat before assault.")
  require_own_counter(state, me$unit_id)
  require_rule(on_map(me$hex) && hex_distance(me$hex, to) == 1, "8.11", paste(to, "is not next to", me$name))
  ids <- carried_with(state, me$unit_id)
  driven <- unique(c(unit_mover(state, me$unit_id), step_movers(state, me$unit_id)))
  ways <- map(driven, \(mover) path_cost(state$map, c(me$hex, to), mover, state$weather)) |> list_rbind()
  require_rule(any(ways$case %in% "8.44"), "8.44", paste(me$name, "loses no vehicles on the way to", to))
  walk <- path_cost(state$map, c(me$hex, to), "foot", state$weather)
  require_rule(all(walk$allowed), walk$case[1] %|NA|% "8.44", paste("Men on foot cannot enter", to))
  require_rule(!me$pinned && get_mark(state, me$unit_id, "stopped") == 0, "10.23", paste(me$name, "may not move on in this segment."))
  foes <- unique(state$units$hex[state$units$active & state$units$side != me$side])
  require_rule(!to %in% foes, "8.13", paste("The enemy is in", to))
  breaking <- if (me$engaged) 4 else if (me$hex %in% enemy_controlled_from(state, me)) 2 else 0
  state <- spend_cp(state, ids, walk$cp + breaking)
  state$units$hex[match(ids, state$units$unit_id)] <- to
  state <- carry_cargo(state, ids, to)
  for (id in ids) state <- abandon_vehicles_of(state, unit_of(state, id))
  left <- pick_rows(state$units, which(state$units$unit_id %in% ids & state$units$active))
  if (retreating) state <- set_units(state, left$unit_id, retreated = TRUE)
  state <- set_units(state, left$unit_id, engaged = FALSE, moved_now = TRUE)
  state <- set_mark(state, left$unit_id, "stopped", 1, "segment") |>
    set_mark(left$unit_id, "left vehicles", 1, "stage") |>
    mark_vacated(me$hex, me$side)
  if (current_step(state)$key == "movement") state else settle_marsh(state)
}

abandon_vehicles_of <- function(state, me) {
  rows <- which(state$strength$unit_id == me$unit_id & !is.na(state$strength$bar) & state$strength$class != "recce" & state$strength$toe > 0)
  for (row in rows) state <- drop_vehicles(state, me$hex, me$nation, state$strength$model[row], "abandoned", state$strength$toe[row])
  state$strength$toe[rows] <- 0
  for (type in c("medium", "heavy")) state <- drop_vehicles(state, me$hex, me$nation, paste(type, "truck"), "abandoned", me[[type]])
  state <- set_units(state, me$unit_id, medium = 0, heavy = 0) |>
    strand_cargo(me$unit_id) |>
    note("53.31", me$name, " leaves its vehicles in the salt marsh of ", me$hex)
  bare <- sum(strength_in(state, me$unit_id)$toe) == 0 && me$light == 0 && !me$headquarters
  if (bare) leave_play(state, me$unit_id) else state
}

settle_marsh <- function(state) {
  ids <- state$units$unit_id[state$units$active]
  ids <- ids[get_mark(state, ids, "left vehicles") > 0]
  for (id in ids) {
    me <- unit_of(state, id)
    near <- marsh_neighbours(state, me$hex)
    others <- combat_units(state)
    others <- others[others$hex %in% near & !others$unit_id %in% ids, ]
    fate <- abandoned(any(others$side != me$side), any(others$side == me$side))
    guns <- which(state$strength$unit_id == id & state$strength$class %in% c("artillery", "anti-tank", "anti-air") & state$strength$toe > 0)
    for (row in guns) {
      state <- drop_vehicles(state, me$hex, me$nation, state$strength$model[row], fate$guns, state$strength$toe[row], if (fate$guns == "captured") other_side(me$side) else me$side)
    }
    state$strength$toe[guns] <- 0
    if (length(guns) > 0) state <- note(state, "53.31", "the guns of ", me$name, " are ", fate$guns)
    if (fate$infantry == "surrenders") state <- surrender_units(state, id, other_side(me$side))
    else if (sum(strength_in(state, id)$toe) == 0 && me$light == 0 && !me$headquarters) state <- leave_play(state, id)
  }
  set_mark(state, ids, "left vehicles", 0, "stage")
}

marsh_neighbours <- function(state, hex) {
  near <- hex
  for (i in 1:3) {
    edge <- setdiff(unique(unlist(map(near, hex_neighbours))), near)
    edge <- intersect(edge, state$map$hexes$hex)
    near <- c(near, edge[map_lgl(edge, \(there) any(map_lgl(intersect(hex_neighbours(there), near), \(from) path_cost(state$map, c(there, from), "foot")$allowed)))])
  }
  near
}
