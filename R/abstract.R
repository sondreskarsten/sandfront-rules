#' Abstract supply
#'
#' For games without the logistics game (32.0, and 47.0 with the air game). The
#' errata note that the abstract rules were never tested. `supply_units_arriving()`
#' rolls for new supply units (32.4, 32.44, 32.45, 32.46, 32.47). `abstract_ammunition()` gives points for
#' each battalion-equivalent (32.2, 32.21, 32.22, chart 50.2); text and chart
#' disagree on a phasing assault, which is ruling F106. `abstract_fuel()` gives the
#' fuel for a stage (32.23, 32.24).
#' `supply_range()` is half the allowance (32.16). `destroy_supply_unit()` resolves an
#' attempt on a supply unit (32.17). `motorization_needed()` gives the points that
#' carry a supply unit, a dummy or a depot (32.32, 47.31).
#'
#' @param side `"axis"` or `"commonwealth"`.
#' @param turn Game-turn: that of planning for the Axis, of arrival for the
#'   Commonwealth.
#' @param roll One die.
#' @param action `"assault"`, `"barrage"` or `"anti-air"`.
#' @param phasing Whether the unit is phasing.
#' @param units Battalion-equivalents.
#' @param tank_battalions,tank_companies,gun_recce_battalions,transports Units that
#'   move; `transports` are motorization points that carry a battalion-equivalent
#'   or a real supply unit.
#' @param cpa Basic allowance.
#' @param stacking Stacking points in the hex.
#' @param kind `"supply unit"`, `"dummy"` or `"depot"`.
#'
#' @returns Numbers, `destroy_supply_unit()` a logical.
#' @family abstract rules
#' @export
#' @examples
#' supply_units_arriving("axis", turn = 40, roll = 4)
#' abstract_ammunition("barrage", phasing = TRUE, units = 2)
#' abstract_fuel(tank_battalions = 3, gun_recce_battalions = 2)
#' supply_range(45)
#' destroy_supply_unit(roll = 3, stacking = 1)
#' motorization_needed("depot")
supply_units_arriving <- function(side = "axis", turn = 1, roll = roll_d6()) {
  if (side == "axis") return(as.numeric(charts[["32.46"]]$rows[[convoy_level(turn)]][[roll]]))
  period <- if (turn < date_turn(1941, 5, 1)) 1 else if (turn < date_turn(1942, 6, 1)) 2 else 3
  as.numeric(charts[["32.47"]]$periods[[period]][[roll]])
}

#' @rdname supply_units_arriving
#' @export
abstract_ammunition <- function(action = c("assault", "barrage", "anti-air"), phasing = FALSE, units = 1) {
  units * switch(
    match.arg(action),
    assault = if (phasing) c(A = 2, B = 1)[[ruling("F106")]] else 1,
    barrage = if (phasing) 4 else 2,
    `anti-air` = 1
  )
}

#' @rdname supply_units_arriving
#' @export
abstract_fuel <- function(tank_battalions = 0, tank_companies = 0, gun_recce_battalions = 0, transports = 0) {
  2 * tank_battalions + tank_companies + gun_recce_battalions + transports
}

#' @rdname supply_units_arriving
#' @export
supply_range <- function(cpa = 10) ceiling(cpa / 2)

#' @rdname supply_units_arriving
#' @export
destroy_supply_unit <- function(roll = roll_d6(), stacking = 2) roll + (stacking <= 1) <= 3

#' @rdname supply_units_arriving
#' @export
motorization_needed <- function(kind = c("supply unit", "dummy", "depot")) {
  c(`supply unit` = 30, dummy = 6, depot = 50)[[match.arg(kind)]]
}

#' Abstract losses and convoys
#'
#' `truck_losses()` is the monthly loss of trucks or motorization points (32.57,
#' 32.59, 58.42, 58.44; the one printed chart is 58.5). `spread_truck_losses()`
#' spreads a percentage over the truck types in convoys and with units (58.42).
#' `trucks_after_air_share()` takes the tenth of arriving truck points that would
#' supply air facilities, rounded up (58.43); set-ups are cut the same way (58.41).
#' `fuel_after_air_share()` leaves a quarter of the fuel landed (58.3).
#' `abstract_convoy_bombs()` reads chart 32.66 for a lane and the westernmost
#' Commonwealth division (32.64): the row of the westernmost hexrow that the
#' division is beyond, which a division standing in the hexrow is not (key of the
#' chart); the result goes to [bombard()] with target
#' `"axis convoy"`. `abstract_convoy_losses()` applies the percentage (32.65, 47.65):
#' depots are spared, and from 30% one supply unit of either kind is lost, counted
#' together, which the column `either` gives. `replacement_convoy_losses()` applies
#' it to replacement points by nationality, not by type (32.65).
#' `fleet_attacks()` and `attack_fleet()` cover the raids on Alexandria (32.72,
#' 32.74).
#'
#' @param turn Game-turn; the losses are those of the month before.
#' @param side `"axis"` or `"commonwealth"`.
#' @param points Truck or motorization points; for `replacement_convoy_losses()`
#'   replacement points named by nationality.
#' @param depots Depot supply units in the lane (47.65).
#' @param convoy,attached Light, medium and heavy truck points in convoys and with
#'   units.
#' @param fuel Fuel landed at a port.
#' @param lane Lane 1 to 6.
#' @param hex Hex of the westernmost qualifying division.
#' @param percent Result of the bombing.
#' @param supply_units,motorization,replacements Cargo.
#' @param roll One die.
#' @param dice Two dice, 11 to 66.
#' @param campaign Whether it is a campaign game.
#'
#' @returns Numbers, `abstract_convoy_losses()` and `spread_truck_losses()` tibbles.
#' @family abstract rules
#' @export
#' @examples
#' truck_losses(29, "commonwealth", points = 200)
#' abstract_convoy_bombs(3, "C2105")
#' abstract_convoy_losses(20, supply_units = 3, motorization = 20, replacements = 4)
#' replacement_convoy_losses(c(German = 6, Italian = 1), percent = 10)
#' spread_truck_losses(percent = 10)
#' trucks_after_air_share(25)
#' fuel_after_air_share(100)
#' fleet_attacks(roll = 3, campaign = TRUE)
#' attack_fleet(roll = 3, dice = 34)
truck_losses <- function(turn = 6, side = "axis", points = 100) {
  date <- turn_date(turn)
  month <- if (date$month == 1) 12 else date$month - 1
  row <- charts[["58.5"]]$rows[[sprintf("%d-%02d", date$year - (date$month == 1), month)]]
  if (is.null(row)) 0 else round_half_up(points * row[[if (side == "commonwealth") 1 else 2]] / 100)
}

#' @rdname truck_losses
#' @export
fuel_after_air_share <- function(fuel = 0) floor(fuel / 4)

#' @rdname truck_losses
#' @export
abstract_convoy_bombs <- function(lane = 2, hex = "D3714") {
  position <- hex_xy(hex)$x
  lines <- map(charts[["32.66"]]$rows, \(r) {
    cell <- r$hexrow[[lane]]
    tibble(bombs = as.numeric(str_extract(r$bomb_points_column, "\\d+")),
           limit = if (is.null(cell)) NA_real_ else hex_xy(sprintf("%s01%02d", cell$map, cell$column))$x)
  }) |>
    list_rbind() |>
    filter(.data$limit > .env$position)
  if (nrow(lines) == 0) 0 else max(lines$bombs)
}

#' @rdname truck_losses
#' @export
abstract_convoy_losses <- function(percent = 10, supply_units = 0, motorization = 0, replacements = 0, depots = 0) {
  share <- percent / 100
  at_least_one <- function(x) if (x == 0) 0 else max(1, floor_safe(x * share))
  if (percent == 0) return(tibble(supply_units = 0, motorization = 0, replacements = 0, depots = 0, either = 0))
  if (percent < 20) {
    return(tibble(supply_units = 0, motorization = floor_safe(motorization * share), replacements = ceiling_safe(replacements * share),
                  depots = 0, either = 0))
  }
  together <- percent >= 30 && depots > 0
  regular <- if (together) 0 else at_least_one(supply_units)
  either <- if (together) at_least_one(supply_units + depots) else 0
  tibble(supply_units = regular, motorization = at_least_one(motorization), replacements = at_least_one(replacements), depots = 0, either = either)
}

#' @rdname truck_losses
#' @export
replacement_convoy_losses <- function(points = c(German = 6, Italian = 1), percent = 10) {
  share <- percent / 100
  if (percent == 0) return(0 * points)
  if (percent < 20) return(pmin(points, ceiling_safe(points * share)))
  if_else(points == 0, 0, pmin(points, pmax(1, floor_safe(points * share)))) |> set_names(names(points))
}

#' @rdname truck_losses
#' @export
spread_truck_losses <- function(convoy = c(light = 40, medium = 10, heavy = 0), attached = c(light = 10, medium = 90, heavy = 50), percent = 10) {
  tibble(type = c("light", "medium", "heavy"), convoy = round_half_up(unname(convoy) * percent / 100),
         attached = round_half_up(unname(attached) * percent / 100))
}

#' @rdname truck_losses
#' @export
trucks_after_air_share <- function(points = 10) points - ceiling_safe(points / 10)

#' @rdname truck_losses
#' @export
fleet_attacks <- function(roll = roll_d6(), campaign = FALSE) roll + 2 * campaign

#' @rdname truck_losses
#' @export
attack_fleet <- function(roll = roll_d6(), dice = roll_d66(), campaign = FALSE) {
  start <- filter(chart_columns, .data$chart == "41.5", .data$column == roll + 2 * campaign)$from[1]
  bombard("fleet", start, roll = dice)
}

#' Abstract air supply
#'
#' For the air game without the logistics game (47.0). `depot_becomes_regular()`
#' applies 47.14, `squadron_supplies()` gives fuel and ammunition for a squadron
#' (47.2, 47.22, 47.23), `depots_arriving()` the depots that come on top of the
#' regular supply units: one for each Axis supply unit (47.4, 47.41) and one, two or
#' three a game-turn for the Commonwealth by period (47.42).
#' `supply_unit_airlift()` gives the planes to fly a supply unit (47.3, 47.35).
#' `abstract_rules()` lists what the abstract rules switch off or change in the
#' rest of the game, for the actions that must ask: supplies of the land game
#' (32.11, 32.2, 32.25), truck breakdown and barrage results on motorization
#' points (32.55, 32.56), the stacking limits of roads and tracks (32.9, 47.8,
#' 47.81), the monthly losses (32.57, 47.5, 47.51, 58.4, 58.42), the anti-air units
#' (32.8), the raids on Alexandria (32.7, 47.7, 58.2), convoy bombing (32.6, 47.6,
#' 47.63, 47.64, 58.1), the fuel of the air force (58.3) and the truck points kept
#' back for air facilities (58.41, 58.43).
#'
#' @param fuel Fuel in the depot.
#' @param side `"axis"` or `"commonwealth"`.
#' @param fighters Whether the squadron flies fighters.
#' @param supply_units Regular supply units that arrive.
#' @param turn Game-turn.
#' @param load `"full"`, `"part"` or `"dummy"`.
#' @param logistics,air Whether these games are played.
#'
#' @returns Numbers, a logical or a tibble.
#' @family abstract rules
#' @export
#' @examples
#' depot_becomes_regular(fuel = 60)
#' squadron_supplies("commonwealth", fighters = FALSE)
#' depots_arriving("axis", supply_units = 2)
#' supply_unit_airlift("axis", "part")
#' abstract_rules(logistics = FALSE, air = FALSE)
depot_becomes_regular <- function(fuel = 180) fuel <= 60

#' @rdname depot_becomes_regular
#' @export
squadron_supplies <- function(side = "axis", fighters = TRUE) {
  if (fighters) return(tibble(fuel = 1, ammunition = 0))
  tibble(fuel = if (side == "axis") 2 else 3, ammunition = 1)
}

#' @rdname depot_becomes_regular
#' @export
depots_arriving <- function(side = "axis", supply_units = 0, turn = 1) {
  if (side == "axis") return(supply_units)
  if (turn < date_turn(1941, 5, 1)) 1 else if (turn < date_turn(1942, 6, 1)) 2 else 3
}

#' @rdname depot_becomes_regular
#' @export
supply_unit_airlift <- function(side = "axis", load = c("full", "part", "dummy")) {
  load <- match.arg(load)
  if (load == "dummy") return(tibble(planes = 10, max_ammunition = 0, max_fuel = 0))
  if (load == "full") return(tibble(planes = if (side == "axis") 60 else 50, max_ammunition = 40, max_fuel = 60))
  if (side == "axis") tibble(planes = 30, max_ammunition = 8, max_fuel = 20) else tibble(planes = 20, max_ammunition = 10, max_fuel = 25)
}

#' Supply units
#'
#' The figures of the supply units of the abstract rules (32.1, 47.1).
#' `supply_unit_limits()` gives what a regular supply unit, a dummy or a depot
#' holds at most (32.15, 47.14), the motorization points that carry it (32.32,
#' 47.31), its allowance of 15 (32.58), what it counts as on the railway (32.34,
#' 47.33) and the tons of Axis coastal shipping it takes (32.35, 47.34).
#' `supply_stack_limit()` is the number of supply units in a hex: five in a major
#' city, three elsewhere and any number in the off-map boxes (32.14); one depot may
#' stack beyond it (47.82). `dummies_allowed()` gives one dummy for every three
#' supply units received (32.18). `alexandria_share()` is the number of arriving
#' Commonwealth supply units that may be placed in Alexandria instead of Cairo
#' (32.42). `supply_unit_reacts()` applies 32.58: a supply unit reacts unless the
#' unit that moves next to it has an allowance of 35 or more. `abstract_unit_fuel()`
#' gives the fuel a counter needs to move in a stage (32.23, 32.24).
#' `motorization_order_ok()` tests that the historically motorized infantry, with
#' allowances of 8+ and 10+, is carried before any other infantry (32.54).
#'
#' @param kind `"supply unit"`, `"dummy supply unit"` or `"depot"`.
#' @param place Place in the hex, such as `"major city"`, or `NA`.
#' @param off_map Whether the hex is an off-map box.
#' @param received Supply units received or started with.
#' @param arriving Supply units that arrive in the game-turn.
#' @param mover_cpa Allowance of the enemy unit that moves adjacent.
#' @param category Category of the counter, as in `state$units$category`.
#' @param stacking Stacking points of the counter.
#' @param trucks Motorization points with the counter.
#' @param name Name of the counter; camel reconnaissance needs no fuel.
#' @param historic Whether each infantry unit was historically motorized.
#' @param motorized Whether each infantry unit is carried now.
#'
#' @returns `supply_unit_limits()` a tibble, the others numbers or logicals.
#' @family abstract rules
#' @export
#' @examples
#' supply_unit_limits("depot")
#' supply_stack_limit("major city")
#' dummies_allowed(7)
#' alexandria_share(6)
#' supply_unit_reacts(mover_cpa = 35)
#' abstract_unit_fuel(c("tank", "infantry"), stacking = c(1, 1), trucks = c(0, 6))
#' motorization_order_ok(historic = c(TRUE, FALSE), motorized = c(FALSE, TRUE))
supply_unit_limits <- function(kind = c("supply unit", "dummy supply unit", "depot")) {
  kind <- match.arg(kind)
  tibble(
    kind = kind,
    ammunition = switch(kind, `dummy supply unit` = 0, 40),
    fuel = switch(kind, `supply unit` = 60, `dummy supply unit` = 0, depot = 180),
    motorization = motorization_needed(switch(kind, `supply unit` = "supply unit", `dummy supply unit` = "dummy", depot = "depot")),
    cpa = 15,
    rail_equivalent = if (kind == "depot") 2 else 1,
    coastal_tons = if (kind == "depot") 3000 else 2000
  )
}

#' @rdname supply_unit_limits
#' @export
supply_stack_limit <- function(place = NA_character_, off_map = FALSE) {
  if (off_map) Inf else if (place %in% "major city") 5 else 3
}

#' @rdname supply_unit_limits
#' @export
dummies_allowed <- function(received = 3) floor(received / 3)

#' @rdname supply_unit_limits
#' @export
alexandria_share <- function(arriving = 4) if (arriving > 3) floor(arriving / 3) else 0

#' @rdname supply_unit_limits
#' @export
supply_unit_reacts <- function(mover_cpa = 20) mover_cpa < 35

#' @rdname supply_unit_limits
#' @export
abstract_unit_fuel <- function(category = "tank", stacking = 1, trucks = 0, name = "") {
  battalion <- stacking >= 1
  guns <- category %in% c("artillery", "anti-tank", "anti-air")
  recce <- category == "recce" & !str_detect(coalesce(name, ""), "(?i)camel")
  carried <- trucks > 0 & (category %in% c("infantry", "engineer", "construction", "headquarters") | guns & battalion)
  abstract_fuel(
    tank_battalions = as.numeric(category == "tank" & battalion),
    tank_companies = as.numeric(category == "tank" & !battalion),
    gun_recce_battalions = as.numeric((guns | recce) & battalion),
    transports = as.numeric(carried)
  )
}

#' @rdname supply_unit_limits
#' @export
motorization_order_ok <- function(historic = TRUE, motorized = TRUE) {
  all(motorized[historic]) || !any(motorized[!historic])
}

#' Anti-aircraft units without the air game
#'
#' `abstract_anti_air()` tells for a unit type, or for one of its weapons, whether
#' section 32.8 takes it out of a game without the air game. The Commonwealth
#' loses all anti-air units and points (32.81). The Germans lose the units with
#' codes z and bb and all light anti-air points, and keep the heavy ones (32.82).
#' The Italians lose the units with codes ss, tt and uu, the anti-air points of
#' the emplaced gun units pp and the heavy anti-air points of the artillery kk;
#' heavy anti-air replacements are lost and light ones come in at one a month
#' (32.83). Only weapons of the anti-air class count, not others with an anti-air
#' rating (32.84).
#'
#' @param nation `"Commonwealth"`, `"German"` or `"Italian"`.
#' @param id_code Code of the unit type.
#' @param weapon Name of a weapon of the anti-air class, or `NA` for the unit as a
#'   whole.
#'
#' @returns A tibble with `unit_removed`, `points_removed` and
#'   `replacements_per_month` (`NA` where the rule sets no limit).
#' @family abstract rules
#' @export
#' @examples
#' abstract_anti_air("German", "z")
#' abstract_anti_air("Italian", "kk", "Heavy (90/53)")
#' abstract_anti_air("Italian", "a", "Light (20mm M/35 Breda)")
abstract_anti_air <- function(nation = "Commonwealth", id_code = NA_character_, weapon = NA_character_) {
  heavy <- str_detect(coalesce(weapon, ""), "(?i)heavy")
  light <- !is.na(weapon) & !heavy
  unit_removed <- switch(nation, Commonwealth = FALSE, German = id_code %in% c("z", "bb"), Italian = id_code %in% c("ss", "tt", "uu"), FALSE)
  points_removed <- !is.na(weapon) & switch(
    nation,
    Commonwealth = TRUE,
    German = light,
    Italian = id_code %in% "pp" | id_code %in% "kk" & heavy,
    FALSE
  )
  replacements <- switch(nation, Commonwealth = 0, German = if (light) 0 else NA_real_, Italian = if (heavy) 0 else if (light) 1 else NA_real_, NA_real_)
  tibble(unit_removed = unit_removed, points_removed = unit_removed | points_removed, replacements_per_month = replacements)
}

#' @rdname depot_becomes_regular
#' @export
abstract_rules <- function(logistics = FALSE, air = FALSE) {
  tribble(
    ~rule, ~applies, ~case,
    "fuel and ammunition come from supply units", !logistics, "32.11",
    "stores, water and attrition are ignored", !logistics, "32.11",
    "patrols and the fleet need no supplies", !logistics, "32.25",
    "motorization points do not break down", !logistics, "32.55",
    "barrages have no result against motorization points", !logistics, "32.56",
    "road and track stacking limits are ignored", !logistics, if (air) "47.81" else "32.9",
    "motorization points are strafed and bombed as trucks", !logistics && air, "47.51",
    "monthly loss of motorization points", !logistics && !air, "32.57",
    "monthly loss of trucks", logistics && !air, "58.42",
    "a tenth of arriving truck points is kept back", logistics && !air, "58.43",
    "three quarters of the fuel landed go to the air force", logistics && !air, "58.3",
    "anti-air units and points are removed", !air, "32.8",
    "Alexandria is raided by die roll", !air, "32.7",
    "convoys are bombed by chart 32.66", !air, if (logistics) "58.1" else "32.6",
    "one depot stacks beyond the supply unit limit", !logistics && air, "47.82"
  )
}
