#' Planes and squadrons
#'
#' `plane_spec()` returns the ratings of a plane from the aircraft chart (34.0,
#' 34.1, 34.19, 34.6), one row for each configuration a player may choose (34.12):
#' range (34.11), TacAir, in parentheses when the plane may not start a combat
#' (34.13), bombload and torpedo (34.14), transport capacity (34.15), maneuver,
#' which counts only against another plane (34.16), the fuel a flight uses
#' whatever its length (34.17) and the missions it may fly (34.18).
#' `plane_maneuver()` gives
#' its maneuver rating by day or night (40.92, 45.7); the Bf. 110 by day is ruling
#' F53. `squadron_capacity()` gives ready and reserve planes (35.23; the date of the
#' larger Commonwealth squadron is ruling F105). `flight_allowed()` tests range,
#' fuel, refit and weather (37.1, 37.2). `sgsu_limit()` is the most ground support
#' units a side may have for its planes on the map (34.82).
#'
#' @param plane Plane name in [aircraft].
#' @param configuration Configuration number.
#' @param night Whether the mission is flown at night.
#' @param nation `"Commonwealth"`, `"German"` or `"Italian"`.
#' @param turn Game-turn.
#' @param distance Distance in hexes, one way.
#' @param transfer Whether the flight is a one-way transfer, which doubles range.
#' @param fuelled,refitted State of the plane.
#' @param weather Weather at both ends.
#' @param planes Planes of the nation on the map.
#'
#' @returns `plane_spec()` a tibble, `squadron_capacity()` a named vector,
#'   `flight_allowed()` a logical, the others numbers.
#' @family aircraft
#' @export
#' @examples
#' plane_spec("Ju. 87B")
#' plane_maneuver("Ju. 88C", night = TRUE)
#' squadron_capacity("German")
#' flight_allowed("Ju. 87B", distance = 30)
#' sgsu_limit("Commonwealth", 438)
plane_spec <- function(plane = "Hurricane Mk. I", configuration = NULL) {
  spec <- pick_rows(aircraft, which(aircraft$plane == plane))
  if (nrow(spec) == 0) abort(paste0("Unknown plane: ", plane, "."))
  if (is.null(configuration)) spec else pick_rows(spec, which(spec$configuration == configuration))
}

#' @rdname plane_spec
#' @export
plane_maneuver <- function(plane = "Hurricane Mk. I", configuration = 1, night = FALSE) {
  printed <- plane_spec(plane, configuration)$maneuver
  if (night) return(printed)
  if (plane == "Bf. 110" && configuration == 1) return(if (ruling("F53") == "A") 28 else 30)
  if (plane %in% c("Blenheim Mk. IVF", "Ju. 88C")) printed - 4 else printed
}

#' @rdname plane_spec
#' @export
squadron_capacity <- function(nation = "Commonwealth", turn = 1) {
  if (nation == "Italian") return(c(ready = 9, reserve = 3))
  if (nation == "German") return(c(ready = 12, reserve = 4))
  large <- if (turn >= date_turn(1942, 1, 1)) TRUE
  else if (turn < date_turn(1941, 7, 1)) FALSE
  else ruling("F105") == "A"
  if (large) c(ready = 18, reserve = 6) else c(ready = 12, reserve = 4)
}

#' @rdname plane_spec
#' @export
flight_allowed <- function(plane = "Hurricane Mk. I", configuration = 1, distance = 10, transfer = FALSE,
                           fuelled = TRUE, refitted = TRUE, weather = "normal") {
  range <- plane_spec(plane, configuration)$range * if (transfer) 2 else 1
  fuelled && (refitted || transfer) && distance <= range && !any(weather %in% c("sandstorm", "rainstorm"))
}

#' @rdname plane_spec
#' @export
sgsu_limit <- function(nation = "Commonwealth", planes = 0) {
  if (nation == "Commonwealth") ceiling(planes / 12 + 2) else ceiling(planes / 10)
}

#' Arrival of planes and pilots
#'
#' Air reinforcements are planes, pilots and ground support units (34.8).
#' `planes_arriving()` lists a month's planes and the share of a game-turn, spread
#' as evenly as possible (34.84). `pilots_arriving()` reads the monthly pilot
#' tables (34.83). The number of B.R. 20 in game-turns 63 to 66 is ruling F85.
#'
#' @param turn Game-turn.
#' @param nation Nation.
#' @param roll Sum of two dice.
#'
#' @returns `planes_arriving()` a tibble with `plane`, `month` and `this_turn`,
#'   `pilots_arriving()` a named vector with the number for each rating.
#' @family aircraft
#' @export
#' @examples
#' planes_arriving(20, "German")
#' pilots_arriving("Italian", turn = 30, roll = 7)
planes_arriving <- function(turn = 2, nation = "Commonwealth") {
  schedule <- charts[[if (nation == "Commonwealth") "34.86" else "34.87"]]$arrivals
  row <- detect(schedule, \(r) r$turns[[1]] <= turn && r$turns[[2]] >= turn)
  planes <- if (is.null(row)) NULL else row[[c(Commonwealth = "planes", German = "german", Italian = "italian")[[nation]]]]
  if (length(planes) == 0) return(tibble(plane = character(), month = numeric(), this_turn = numeric()))
  counts <- map_dbl(planes, \(n) if (is.null(n)) as.numeric(ruling("F85")) else as.numeric(n))
  weeks <- row$turns[[2]] - row$turns[[1]] + 1
  week <- turn - row$turns[[1]] + 1
  tibble(plane = names(planes), month = unname(counts),
         this_turn = unname(floor(counts * week / weeks) - floor(counts * (week - 1) / weeks)))
}

#' @rdname planes_arriving
#' @export
pilots_arriving <- function(nation = "Commonwealth", turn = 9, roll = roll_2d6()) {
  span <- switch(nation, Commonwealth = , Italian = c(date_turn(1940, 11, 1), date_turn(1942, 10, 4)),
                 German = c(date_turn(1941, 3, 1), date_turn(1942, 10, 4)))
  out <- c(`1` = 0, `2` = 0, `3` = 0, `4` = 0, `6` = 0)
  if (turn < span[1] || turn > span[2]) return(out)
  if (turn_date(turn)$week == 1) {
    table <- if (nation == "Commonwealth") charts[["34.88"]]$rows else charts[["34.89"]][[str_to_lower(nation)]]$rows
    out[1:4] <- as.numeric(unlist(table[[as.character(roll)]]))
  }
  if (nation == "German" && turn == 29) out["6"] <- 1
  out
}

#' Aircraft maintenance
#'
#' `refit_squadron()` rolls for the share of a squadron that is refitted (38.3,
#' 38.34, 38.35, on the table printed as 38.38), `refit_plane()` is the optional roll for each plane (38.39).
#' `maintenance_limit()` is the number of planes a ground support unit can handle
#' (38.23, 38.33) and `maintenance_supplies()` the supplies: fuel for each plane,
#' one stores point for each refit attempt, one ammunition point for a squadron's
#' TacAir and one for each bomb load (38.21, 38.36, 38.43, 38.44).
#' `sandstorm_refits()` is the 20% that must be refitted again (38.37).
#'
#' @param planes Number of planes.
#' @param nation Nation of the planes, whichever player owns them (38.35, 38.39).
#' @param other_squadron Whether the planes belong to another squadron.
#' @param roll One die, or the sum of two for each plane.
#' @param turn Game-turn.
#' @param facility_level,units Capacity level of the facility and ground support
#'   units working there.
#' @param fuel_each Fuel consumption of the plane.
#' @param bombs Planes loaded with bombs, mines or torpedoes.
#' @param tacair Whether the squadron's TacAir is armed.
#'
#' @returns Numbers, `refit_plane()` logicals and `maintenance_supplies()` a tibble.
#' @family aircraft
#' @export
#' @examples
#' refit_squadron(12, "German", roll = 3)
#' maintenance_supplies(9, fuel_each = 1, bombs = 9)
#' # One plane at a time: a German plane is refitted on a sum of 7 or less
#' refit_plane("German", roll = 7)
#' # Three ground support units at a facility of level 2 work as two
#' maintenance_limit("Commonwealth", turn = 30, facility_level = 2, units = 3)
#' sandstorm_refits(12)
refit_squadron <- function(planes = 12, nation = "Commonwealth", other_squadron = FALSE, roll = roll_d6()) {
  total <- roll + c(Commonwealth = 0, German = 1, Italian = 2)[[nation]] + (if (other_squadron) 1 else 0)
  percent <- c(100, 80, 70, 60, 50, 40, 40, 33, 33)[total]
  ceiling_safe(planes * percent / 100)
}

#' @rdname refit_squadron
#' @export
refit_plane <- function(nation = "Commonwealth", other_squadron = FALSE, roll = roll_2d6()) {
  roll + (if (other_squadron) 2 else 0) <= c(Commonwealth = 8, German = 7, Italian = 6)[[nation]]
}

#' @rdname refit_squadron
#' @export
maintenance_limit <- function(nation = "Commonwealth", turn = 1, facility_level = 6, units = 1) {
  sum(squadron_capacity(nation, turn)) * min(units, facility_level)
}

#' @rdname refit_squadron
#' @export
maintenance_supplies <- function(planes = 12, fuel_each = 1, bombs = 0, tacair = TRUE) {
  tibble(fuel = planes * fuel_each, stores = 1, ammunition = bombs + (if (tacair) 1 else 0))
}

#' @rdname refit_squadron
#' @export
sandstorm_refits <- function(planes = 12) ceiling_safe(0.2 * planes)

#' Scramble, interception and aborts
#'
#' `scramble()` rolls for a squadron on the ground (40.33); night fighters add two
#' (40.9, 40.91). `air_zone()` tells whether fighters on offensive patrol control
#' the hexes around them (40.2, 40.23), which they never do at night (40.93). `night_search()` finds night bombers on a 1, with two off the
#' die for night fighters (41.47). `may_abort()` applies 39.35 to 39.37 to
#' a voluntary abort (39.3).
#'
#' @param distance Distance in hexes.
#' @param roll One die.
#' @param night Whether the target is a night mission.
#' @param fighters Fighters on offensive patrol.
#' @param night_fighter Whether the searching planes are night fighters.
#' @param fighter Whether the aborting planes are on a fighter mission.
#' @param maneuver,best_enemy Maneuver of the plane and of the best enemy fighter on
#'   patrol there.
#' @param screen,enemy_fighters Friendly screening and enemy patrolling fighters.
#'
#' @returns Logicals.
#' @family aircraft
#' @export
#' @examples
#' scramble(4, roll = 5)
#' may_abort(fighter = FALSE, maneuver = 20, best_enemy = 34, screen = 12, enemy_fighters = 40)
#' air_zone(fighters = 3)
#' air_zone(fighters = 3, night = TRUE)
#' night_search(roll = 3, night_fighter = TRUE)
scramble <- function(distance = 4, roll = roll_d6(), night = FALSE) {
  column <- chart_column("40.4", distance)
  if (column == 0) return(FALSE)
  roll + (if (night) 2 else 0) <= charts[["40.4"]]$scramble[[column]]
}

#' @rdname scramble
#' @export
air_zone <- function(fighters = 3, night = FALSE) fighters >= 3 && !night

#' @rdname scramble
#' @export
night_search <- function(roll = roll_d6(), night_fighter = FALSE) roll - (if (night_fighter) 2 else 0) <= 1

#' @rdname scramble
#' @export
may_abort <- function(fighter = TRUE, maneuver = 30, best_enemy = 30, screen = 0, enemy_fighters = 0) {
  if (enemy_fighters == 0) return(TRUE)
  if (fighter) return(if (ruling("F108") == "A") best_enemy - maneuver >= -10 else maneuver - best_enemy >= -10)
  screen >= 0.25 * enemy_fighters || maneuver > best_enemy
}

#' Air-to-air combat
#'
#' `formation_bonus()` is the bonus of large bomber formations (45.36).
#' `air_differential()` subtracts the adjusted TacAir ratings and adds the maneuver
#' adjustment (45.0, 45.4). `air_kill()` reads the kill table (45.5).
#' `dogfight()` plays one match-up in the order of fire of 45.0: a non-fighter
#' first, then the lower differential, the better pilot and the attacker; if the
#' first shot misses the other plane fires. `screened_attackers()` counts fighters
#' free to attack screened planes (45.32).
#'
#' @param bombers Bombers on the mission.
#' @param dive_bombers Whether they are dive-bombers.
#' @param night Whether the mission is flown at night.
#' @param tacair,enemy_tacair TacAir with pilot or formation bonus.
#' @param maneuver,enemy_maneuver Maneuver ratings.
#' @param differential Final differential.
#' @param roll,rolls Two dice, 11 to 66; `rolls` has the first and second shot.
#' @param attacker,defender Lists with `tacair`, `pilot`, `maneuver`, `fighter` and
#'   `armed`.
#' @param own,enemy Fighters left on each side.
#'
#' @returns `air_kill()` a logical, `dogfight()` a tibble, the others numbers.
#' @family aircraft
#' @export
#' @examples
#' formation_bonus(bombers = 18)
#' formation_bonus(bombers = 18, night = TRUE)
#' air_differential(6, 6, maneuver = 28, enemy_maneuver = 32)
#' air_kill(2, roll = 22)
#' screened_attackers(19, 5)
#' dogfight(rolls = c(66, 11))
formation_bonus <- function(bombers = 6, dive_bombers = FALSE, night = FALSE) {
  if (dive_bombers || night || bombers < 6) 0 else if (bombers >= 18) 2 else 1
}

#' @rdname formation_bonus
#' @export
air_differential <- function(tacair = 6, enemy_tacair = 6, maneuver = 30, enemy_maneuver = 30) {
  gap <- maneuver - enemy_maneuver
  adjustment <- charts[["45.4"]]$adjustment[[chart_column("45.4", abs(gap))]]
  tacair - enemy_tacair + sign(gap) * adjustment
}

#' @rdname formation_bonus
#' @export
air_kill <- function(differential = 0, roll = roll_d66()) {
  needed <- charts[["45.5"]]$kill[[chart_column("45.5", differential)]]
  !is.null(needed) && roll <= needed
}

#' @rdname formation_bonus
#' @export
dogfight <- function(attacker = list(tacair = 4, pilot = 2, maneuver = 32, fighter = TRUE, armed = TRUE),
                     defender = list(tacair = 3, pilot = 3, maneuver = 28, fighter = TRUE, armed = TRUE),
                     rolls = roll_d66(2)) {
  sides <- list(attacker = attacker, defender = defender)
  total <- map_dbl(sides, \(s) s$tacair + s$pilot)
  odds <- c(attacker = air_differential(total[[1]], total[[2]], attacker$maneuver, defender$maneuver),
            defender = air_differential(total[[2]], total[[1]], defender$maneuver, attacker$maneuver))
  first <- if (!defender$fighter) "defender"
  else if (odds[["attacker"]] != odds[["defender"]]) names(which.min(odds))
  else if (attacker$pilot != defender$pilot) names(which.max(map_dbl(sides, "pilot")))
  else "attacker"
  second <- setdiff(names(sides), first)
  first_hits <- sides[[first]]$armed && air_kill(odds[[first]], rolls[1])
  second_hits <- !first_hits && sides[[second]]$armed && air_kill(odds[[second]], rolls[2])
  tibble(side = c(first, second), differential = unname(odds[c(first, second)]), shot_down = c(second_hits, first_hits))
}

#' @rdname formation_bonus
#' @export
screened_attackers <- function(own = 1, enemy = 0) pmax(0, own - enemy)

#' Anti-aircraft fire
#'
#' `flak()` resolves fire at one target group (46.3). Fighter missions roll for
#' planes destroyed, other missions once for destroyed and once for aborted. Each
#' dozen non-fighter planes beyond the first twelve shifts one column right (errata
#' to 46.3) and night missions one left (41.48). `flak_points()` adds up points with
#' those of an air facility (36.18), which count only against strafing and
#' dive-bombing. `suppress_flak()` removes one light point for every three fighters
#' (40.74). Aborting planes are counted after the destroyed ones are taken off
#' (46.0), and a column below the first means no effect (41.48).
#'
#' @param points Flak points.
#' @param group `"fighter"` or `"other"`.
#' @param planes Planes in the group.
#' @param rolls Two dice each for destroyed and aborted.
#' @param night Whether the group flies at night.
#' @param overhead All enemy planes over the hex that are not on fighter missions,
#'   which set the density shift (46.0); the group itself if left out.
#' @param strength Strength table of the firing units.
#' @param facility Kind of air facility in the hex.
#' @param low_level Whether the group strafes or dive-bombs.
#' @param light Light and ship points that can be suppressed.
#' @param fighters Fighters on suppression.
#'
#' @returns `flak()` a tibble with `destroyed` and `aborted`, the others numbers.
#' @family aircraft
#' @export
#' @examples
#' flak(14, "other", planes = 24, rolls = c(60, 20))
#' suppress_flak(light = 6, fighters = 10)
#' # The point of an airfield counts against planes that fly low
#' guns <- strength_of("Heavy (88mm Flak)", 4, "German")
#' flak_points(guns, facility = "airfield", low_level = TRUE)
#' flak_points(guns, facility = "airfield", low_level = FALSE)
flak <- function(points = 10, group = c("fighter", "other"), planes = 12, rolls = roll_d66(2), night = FALSE, overhead = planes) {
  group <- match.arg(group)
  density <- if (group == "other") max(0, overhead %/% 12 - 1) else 0
  column <- chart_column("46.3", points, density - (if (night) 1 else 0))
  if (column == 0) return(tibble(destroyed = 0, aborted = 0))
  read <- function(part, roll) as.numeric(chart_result("46.3", part, column, roll))
  destroyed <- min(planes, read(paste(group, "destroyed"), rolls[1]))
  aborted <- if (group == "fighter") 0 else min(planes - destroyed, read("other aborted", rolls[2]))
  tibble(destroyed = destroyed, aborted = aborted)
}

#' @rdname flak
#' @export
flak_points <- function(strength = strength_of(), facility = NA, low_level = FALSE) {
  raw_points(strength, "anti_air") + as.numeric(low_level && facility %in% c("airfield", "landing strip", "flying boat basin", "alighting area"))
}

#' @rdname flak
#' @export
suppress_flak <- function(light = 0, fighters = 0) pmax(0, light - fighters %/% 3)

#' Bombing
#'
#' `bomb_points()` totals the bombs on one target: half at night, rounded down
#' (41.45), half the strafing TacAir on ports (40.66), and 25% more against convoys
#' if at least half the planes carry torpedoes (41.73). `bombard()` reads chart 41.5
#' for bombs, torpedoes against ships or barrage points against facilities (12.53,
#' 12.54). `bombing_allowed()` holds the limits for units, trucks and dumps in a
#' fortified city (25.23, 41.31, 41.32, ruling F54). `mine_harbor()` rolls for each
#' six bombers (41.39).
#'
#' @param bombloads Bomb points of each plane.
#' @param night Whether the mission is flown at night.
#' @param strafing_tacair TacAir of planes that strafe the port in the same raid.
#' @param torpedo_share Share of the planes that carry torpedoes.
#' @param target `"air facility"`, `"port"`, `"dump"`, `"fortification"`,
#'   `"railroad"`, `"road"`, `"trucks"`, `"flak"`, `"units"`, `"fleet"` or
#'   `"axis convoy"`.
#' @param points Points on the target.
#' @param by `"bombs"`, `"torpedoes"` or `"barrage"`.
#' @param shift Column shift, see [barrage_shift()].
#' @param armor Whether the units are armor, which take one off the result.
#' @param roll Two dice, 11 to 66.
#' @param city_level Fortification level of the major city.
#' @param average_load Average bomb load of six planes.
#' @param rolls One die for each six planes.
#'
#' @returns `bomb_points()` a number; `bombard()` a number: levels, damage or truck
#'   points, units pinned, or a percentage for dumps and convoys. Roads, railroads
#'   and fortifications give 1 for a hit. The others return logicals.
#' @family aircraft
#' @export
#' @examples
#' bombard("port", 150, roll = 64)
#' bomb_points(rep(8, 20), torpedo_share = 0.5)
#' bombard("axis convoy", 90, roll = 60)
#' mine_harbor(12, rolls = c(2, 5))
#' bombing_allowed("units", city_level = 3)
#' bombing_allowed("trucks", city_level = 1)
#' bombing_allowed("port", city_level = 3)
bomb_points <- function(bombloads = 5, night = FALSE, strafing_tacair = 0, torpedo_share = 0) {
  total <- sum(bombloads)
  if (night) total <- floor(total / 2)
  if (torpedo_share >= 0.5) total <- ceiling_safe(total * 1.25)
  total + floor(strafing_tacair / 2)
}

#' @rdname bomb_points
#' @export
bombard <- function(target = "port", points = 100, by = c("bombs", "torpedoes", "barrage"), shift = 0,
                    armor = FALSE, roll = roll_d66()) {
  by <- match.arg(by)
  part <- switch(
    target,
    `air facility` = , port = "airfield, air landing strip, port",
    dump = "supply dump",
    fortification = "fortification", railroad = "railroad", road = "road",
    trucks = , flak = , units = , fleet = "trucks, flak suppression, combat units, Commonwealth Fleet",
    `axis convoy` = "Axis naval convoy",
    abort(paste0("Unknown target: ", target, "."))
  )
  require_rule(by != "torpedoes" || target == "fleet", "41.74", "The torpedo line is used only against the Commonwealth fleet.")
  scale <- c(bombs = "41.5", torpedoes = "41.5 torpedo", barrage = "41.5 barrage")[[by]]
  base <- chart_column(scale, points)
  column <- if (base == 0) 0 else min(11, base + shift)
  if (column < 1) return(0)
  result <- chart_result("41.5", part, column, roll)
  value <- if (result == "no effect") 0
  else if (str_detect(result, "^\\d+$")) as.numeric(result)
  else 1
  if (armor) max(0, value - 1) else value
}

# 25.23: the columns of the barrage chart; the 1979 erratum to 41.31 gives one column for units in a level 2 fortification outside a city
bombing_shift <- function(target = "units", level = 0, city = FALSE, armor = FALSE) {
  if (level < 1 || !target %in% c("units", "trucks", "flak", "dump")) return(0)
  if (target == "units" && !city && level == 2) return(-1)
  barrage_shift(if (city) "major city" else "clear", level, if (armor) "armor" else "infantry")
}

#' @rdname bomb_points
#' @export
bombing_allowed <- function(target = "units", city_level = 0) {
  if (target == "trucks") return(city_level == 0)
  if (!target %in% c("units", "flak", "dump")) return(TRUE)
  if (city_level >= 3) return(FALSE)
  if (target == "units" && city_level == 2) return(ruling("F54") == "A")
  TRUE
}

#' @rdname bomb_points
#' @export
mine_harbor <- function(average_load = 10, rolls = roll_d6()) {
  any(rolls <= charts[["41.52"]]$mined[[chart_column("41.52", average_load)]])
}

#' Pinned from the air
#'
#' `air_pin()` gives what a unit pinned by bombing may still do (41.9, 41.91,
#' 41.92). The unit of player B
#' may neither move nor fight during player A's part of the stage. `may_leave_zoc`
#' is point 3 of 41.91: a unit pinned in an enemy zone of control may not leave it.
#' `may_move` is `FALSE` where 41.92 bars every voluntary move, also a reaction
#' or a retreat before assault.
#'
#' @param cpa Basic allowance.
#' @param player `"A"` or `"B"`, the player who owns the unit.
#' @param part Whose part of the stage it is.
#'
#' @returns A tibble with `cpa`, `may_enter_zoc`, `may_attack`, `may_leave_zoc` and
#'   `may_move`.
#' @family aircraft
#' @export
#' @examples
#' air_pin(25, player = "A", part = "A")
air_pin <- function(cpa = 20, player = "A", part = "A") {
  if (player == "A" && part == "B") return(tibble(cpa = cpa, may_enter_zoc = TRUE, may_attack = TRUE, may_leave_zoc = TRUE, may_move = TRUE))
  if (player == "B" && part == "A") return(tibble(cpa = 0, may_enter_zoc = FALSE, may_attack = FALSE, may_leave_zoc = FALSE, may_move = FALSE))
  tibble(cpa = floor(cpa / 2), may_enter_zoc = FALSE, may_attack = FALSE, may_leave_zoc = FALSE, may_move = TRUE)
}

#' Strafing
#'
#' `strafe()` resolves a strafing attack on chart 40.8 (40.5, 40.6). The shifts for
#' trucks in convoy, dumps and
#' fortified units are applied here. Against grounded aircraft and armor the result
#' is a number of dice whose sum counts (40.63, 40.65). A pipeline is destroyed by a
#' result of 2 or more (40.67). A port is strafed only as part of a bombing raid, see
#' [bomb_points()].
#'
#' @param tacair Total TacAir without pilots.
#' @param target `"infantry"`, `"convoy"`, `"first line trucks"`, `"dump"`,
#'   `"planes"`, `"armor"` or `"pipeline"`.
#' @param fortification Fortification level, 0 for one that was lowered to nothing
#'   and still shelters infantry (25.16), `NULL` where there is none.
#' @param major_city Whether the hex is a major city, where strafing is barred.
#' @param plane Names of the planes; only the Hurricane Mk. IID strafes armor.
#' @param configuration Configurations of the planes, see [plane_spec()]; armor is
#'   strafed in configuration 2 (4.44, 40.54).
#' @param roll Two dice, 11 to 66.
#' @param dice Dice for planes and armor.
#'
#' @returns A number: strength points, truck points, percent of the dump, planes,
#'   armor protection points, or 1 for a destroyed pipeline.
#' @family aircraft
#' @export
#' @examples
#' strafe(28, "convoy", roll = 63)
#' strafe(20, "planes", roll = 65, dice = c(4, 6, 1))
strafe <- function(tacair = 12, target = c("infantry", "convoy", "first line trucks", "dump", "planes", "armor", "pipeline"),
                   fortification = NULL, major_city = FALSE, plane = NULL, roll = roll_d66(), dice = roll_d6(3), configuration = 2) {
  target <- match.arg(target)
  require_rule(!major_city, "40.55", "Planes may not strafe in a major city.")
  require_rule(target != "armor" || (length(plane) > 0 && all(plane == "Hurricane Mk. IID") && all(configuration == 2)), "40.54", "Only the Hurricane Mk. IID in configuration 2 strafes tanks.")
  fort <- if (is.null(fortification)) 0
  else if (target == "infantry" && fortification >= 2) -2
  else if (target == "infantry") -1
  else if (target == "armor" && fortification >= 2) -1
  else 0
  shift <- fort + if (target %in% c("convoy", "dump")) 1 else 0
  column <- chart_column("40.8", tacair, shift)
  if (column == 0) return(0)
  result <- as.numeric(chart_result("40.8", "strafing", column, roll))
  switch(target, dump = 10 * result, planes = , armor = sum(head(dice, result)), pipeline = as.numeric(result >= 2), result)
}

#' Air reconnaissance
#'
#' `reconnoitre_land()` gives the battalions the enemy must describe (42.27), `Inf`
#' for all of them. `reconnoitre_convoy()` tells whether planes find a convoy in a
#' lane (42.53) and `convoy_size_answers()` the answers the Axis may give for its
#' tonnage.
#'
#' @param planes Planes that complete the mission.
#' @param roll One die over land, two dice (11 to 66) over sea.
#' @param tons Shipping in the lane.
#'
#' @returns A number, a logical or a character vector.
#' @family aircraft
#' @export
#' @examples
#' reconnoitre_land(9, roll = 5)
#' reconnoitre_convoy(4, roll = 31)
#' convoy_size_answers(4000)
reconnoitre_land <- function(planes = 4, roll = roll_d6()) {
  total <- roll + planes %/% 4
  if (total <= 6) return(c(0, 0, 1, 1, 2, 2)[total])
  if (total >= 13) Inf else total - 4
}

#' @rdname reconnoitre_land
#' @export
reconnoitre_convoy <- function(planes = 4, roll = roll_d66()) {
  planes >= 1 && roll <= charts[["42.53"]]$success[[min(planes, 8)]]
}

#' @rdname reconnoitre_land
#' @export
convoy_size_answers <- function(tons = 4000) {
  c("small", "medium", "large")[c(tons <= 5000, tons >= 3000 & tons <= 10000, tons >= 7000)]
}

#' Lost planes and pilots
#'
#' `recover_plane()` rolls for a plane that was strafed on the ground or a fighter
#' shot down (45.6). `crash_landing()` applies 37.23 and `emergency_flight()` 37.33.
#'
#' @param cause `"strafed"`, or `"combat"` for flak and air combat.
#' @param roll,rolls Dice; a crash landing takes two.
#' @param fighter Whether the plane is a fighter or fighter-bomber.
#'
#' @returns `emergency_flight()` a logical vector, the others a tibble with `plane`
#'   and `pilot`.
#' @family aircraft
#' @export
#' @examples
#' recover_plane("combat", roll = 2)
#' crash_landing(rolls = c(5, 1))
#' emergency_flight(fighter = TRUE, roll = c(1, 4))
recover_plane <- function(cause = c("strafed", "combat"), roll = roll_d6()) {
  if (match.arg(cause) == "strafed") tibble(plane = roll <= 2, pilot = TRUE)
  else tibble(plane = roll == 1, pilot = roll <= 2)
}

#' @rdname recover_plane
#' @export
crash_landing <- function(rolls = roll_d6(2)) {
  tibble(plane = rolls[1] <= 3, pilot = rolls[1] <= 3 || rolls[2] <= 2)
}

#' @rdname recover_plane
#' @export
emergency_flight <- function(fighter = TRUE, roll = roll_d6()) roll <= if_else(fighter, 3, 2)

#' Airdrops and air transport
#'
#' `airdrop_allowed()` checks the target hex (42.43 to 42.46; no drop in a storm,
#' 42.45) and
#' `transport_planes()` gives the planes a load needs (34.52, 42.31, 54.5).
#'
#' @param terrain Terrain of the hex.
#' @param feature_distance Distance to the nearest recognizable feature (42.44).
#' @param enemy_occupied,enemy_zoc,friendly_occupied State of the hex.
#' @param supplies Whether supplies are dropped instead of troops; fuel may not be.
#' @param weather Weather in the hex.
#' @param toe Infantry strength points.
#' @param tons Tons of supplies.
#' @param plane Name of the transport.
#'
#' @returns A logical or a number of planes.
#' @family aircraft
#' @export
#' @examples
#' airdrop_allowed("desert", feature_distance = 2)
#' transport_planes(toe = 5)
airdrop_allowed <- function(terrain = "clear", feature_distance = 1, enemy_occupied = FALSE, enemy_zoc = FALSE,
                            friendly_occupied = FALSE, supplies = FALSE, weather = "normal") {
  if (enemy_occupied || weather %in% c("sandstorm", "rainstorm") || !terrain %in% c("clear", "gravel", "desert")) return(FALSE)
  if (supplies && friendly_occupied) return(TRUE)
  feature_distance <= 2 && !enemy_zoc
}

#' @rdname airdrop_allowed
#' @export
transport_planes <- function(toe = 0, tons = 0, plane = "Ju. 52/3m") {
  spec <- plane_spec(plane)
  spec <- spec[order(is.na(spec$transport_toe)), ][1, ]
  (if (toe > 0) ceiling(toe / spec$transport_toe) else 0) + (if (tons > 0) ceiling(tons / spec$transport_tons) else 0)
}

#' Malta
#'
#' `malta_planes()` reads the availability table for a raid (44.25, 44.42): planes in
#' play in Italy and Sicily that may fly, and planes from outside the game.
#' `malta_losses()` charges losses to the planes that are really in play (44.28).
#' `malta_commitment()` gives the game-turns each level may be used (44.41).
#' `rebuild_malta()` rolls on the construction table (44.5), also used for the
#' Commonwealth's off-map facilities (36.5).
#'
#' @param level Availability level 1 to 4.
#' @param based Named numbers of planes in Italy and Sicily by type.
#' @param roll Sum of two dice, or one die for construction.
#' @param lost Planes shot down.
#' @param in_play,outside Raiding planes in play and from outside the game.
#' @param scenario Name of the scenario on chart 44.41.
#' @param capacity,standard Current and standard level of the facility.
#'
#' @returns `malta_planes()` a tibble, the others numbers. `Inf` stands for
#'   unlimited use.
#' @family aircraft
#' @export
#' @examples
#' malta_planes(3, c("Ju. 88D" = 36), roll = 6)
#' malta_losses(8, in_play = 12, outside = 24)
#' malta_commitment("Campaign Game (64.0, either)", level = 2)
#' rebuild_malta(3, standard = 6, roll = 6)
malta_planes <- function(level = 1, based = c("Ju. 88D" = 12), roll = roll_2d6()) {
  cell <- charts[["44.42"]]$rows[[as.character(roll)]][[level]]
  share <- if (is.null(cell)) c(0, 0) else unlist(cell) / 100
  tibble(plane = names(based), in_play = floor_safe(unname(based) * share[1]), outside = floor_safe(unname(based) * share[2]))
}

#' @rdname malta_planes
#' @export
malta_losses <- function(lost = 0, in_play = 0, outside = 0) {
  if (lost == 0) 0 else ceiling_safe(lost * round(in_play / (in_play + outside), 2))
}

#' @rdname malta_planes
#' @export
malta_commitment <- function(scenario = "Campaign Game (64.0, either)", level = 1) {
  cell <- charts[["44.41"]]$rows[[scenario]][[level]]
  if (is.null(cell)) 0 else if (identical(cell, "U")) Inf else as.numeric(cell)
}

#' @rdname malta_planes
#' @export
rebuild_malta <- function(capacity = 0, standard = 6, roll = roll_d6()) {
  min(standard, capacity + charts[["44.5"]]$levels_built_or_repaired[[roll]])
}

#' Axis Mediterranean bases
#'
#' `bomber_basing_ok()` tests where German He. 111, Ju. 88D and Fw. 200 C are based
#' (43.0, 43.1): three
#' quarters at Mediterranean bases (43.11), in Italy and Sicily until game-turn 35
#' (43.12), and from then on half of them in Crete (43.13).
#'
#' @param turn Game-turn.
#' @param africa,italy_sicily,crete Number of these planes.
#'
#' @returns A logical.
#' @family aircraft
#' @export
#' @examples
#' bomber_basing_ok(40, africa = 10, italy_sicily = 10, crete = 20)
bomber_basing_ok <- function(turn = 1, africa = 0, italy_sicily = 0, crete = 0) {
  all <- africa + italy_sicily + crete
  all == 0 || (italy_sicily + crete >= 0.75 * all && (turn < 35 || crete >= 0.5 * all))
}

#' What a plane may do
#'
#' `mission_capable()` tells whether a plane in a configuration may fly a mission
#' (34.18, 39.15): any plane may transfer (39.18), combat air patrol needs fighter
#' capability (40.21), scramble its own capability (40.31, 41.11), by night only for
#' night fighters (40.91, 41.46), strafing the strafing capability (40.51), bombing
#' a bombload or torpedo (41.0, 41.75), the combined mission the dual capability
#' (39.2, 41.16, 34.34), reconnaissance its capability (42.21, 42.52) and transport a
#' cargo capacity (34.36, 42.31). By night only planes rated for night fly
#' (39.42, 41.41, 41.42), and mines, torpedoes and reconnaissance stay by day
#' (41.45). `plane_kind()` names the type of a plane (34.0): fighters and
#' fighter-bombers (34.2, 34.21, 34.22), bombers and dive-bombers (34.3, 34.31,
#' 34.32, 34.33), flying boats (34.4) and transports (34.5, 34.51). `may_start_air_combat()` applies 34.13, 34.21, 34.24, 34.35, 34.53,
#' 41.15 and 45.12: only a fighter with a plain TacAir rating on a fighter mission
#' starts a combat. `facility_takes()` keeps flying boats on basins and alighting
#' areas and other planes off them (34.4, 36.3). `drop_tanks_off()` gives the
#' configuration a plane has after it lets its extra tanks go (38.26, 45.7).
#'
#' @param plane Plane name in [aircraft].
#' @param mission `"CAP-O"`, `"CAP-D"`, `"scramble"`, `"strafe"`, `"bomb"`,
#'   `"strafe and bomb"`, `"mine"`, `"flak suppression"`, `"reconnaissance"`,
#'   `"convoy reconnaissance"`, `"transport"`, `"airdrop"` or `"transfer"`.
#' @param configuration Configuration number.
#' @param night Whether the mission is flown at night.
#' @param kind Kind of air facility.
#'
#' @returns Logicals, `plane_kind()` a text and `drop_tanks_off()` a configuration
#'   number.
#' @family aircraft
#' @export
#' @examples
#' mission_capable("Ju. 87B", "strafe and bomb")
#' mission_capable("Hurricane Mk. I", "CAP-O", night = TRUE)
#' plane_kind("Sunderland")
#' may_start_air_combat("Ju. 88D", mission = "bomb")
#' facility_takes("Sunderland", "airfield")
#' drop_tanks_off("Hurricane Mk. IIB", 1)
mission_capable <- function(plane = "Hurricane Mk. I", mission = "CAP-O", configuration = 1, night = FALSE) {
  spec <- plane_spec(plane, configuration)
  if (nrow(spec) != 1) return(FALSE)
  rated <- function(value) !is.na(value) && (!night || value %in% c("day_night", "night_only"))
  loaded <- coalesce(as.numeric(spec$bombload), 0) > 0
  torpedo <- coalesce(as.numeric(spec$torpedo), 0) > 0
  switch(
    mission,
    transfer = !night,
    `CAP-O` = , `CAP-D` = rated(spec$cap),
    scramble = !is.na(spec$scramble) && (if (night) spec$scramble == "night_only" else spec$scramble == "day"),
    `flak suppression` = spec$class == "fighter" && rated(spec$cap) && !night,
    strafe = rated(spec$strafe) && !night,
    bomb = if (night) loaded && spec$bomb %in% c("day_night", "night_only") else (loaded || torpedo) && !spec$bomb %in% "night_only",
    `strafe and bomb` = spec$strafe_and_bomb %in% TRUE && loaded && !night,
    mine = loaded && !night,
    reconnaissance = , `convoy reconnaissance` = !is.na(spec$reconnaissance) && !night,
    transport = , airdrop = !night && (coalesce(spec$transport_toe, 0) > 0 || coalesce(spec$transport_tons, 0) > 0),
    FALSE
  )
}

flying_boats <- c("Sunderland", "Cant Z. 501 Gabbiano", "Cant Z. 506B Airone/35", "Ar. 196")

is_dive_bomber <- function(plane) str_detect(plane, "^Ju\\. 87")

#' @rdname mission_capable
#' @export
plane_kind <- function(plane = "Hurricane Mk. I") {
  spec <- plane_spec(plane)
  if (plane %in% flying_boats) return("flying boat")
  loads <- any(coalesce(as.numeric(spec$bombload), 0) > 0)
  if (spec$class[1] == "fighter") return(if (loads) "fighter-bomber" else "fighter")
  if (is_dive_bomber(plane)) return("dive-bomber")
  if (loads || any(coalesce(as.numeric(spec$torpedo), 0) > 0)) return("bomber")
  if (any(coalesce(spec$transport_toe, 0) > 0 | coalesce(spec$transport_tons, 0) > 0)) return("transport")
  if (any(!is.na(spec$reconnaissance))) "reconnaissance" else "bomber"
}

#' @rdname mission_capable
#' @export
may_start_air_combat <- function(plane = "Hurricane Mk. I", configuration = 1, mission = "CAP-O") {
  spec <- plane_spec(plane, configuration)
  nrow(spec) == 1 && spec$class == "fighter" && spec$may_initiate %in% TRUE && mission %in% c("CAP-O", "CAP-D", "scramble")
}

#' @rdname mission_capable
#' @export
facility_takes <- function(plane = "Hurricane Mk. I", kind = "airfield") {
  water <- kind %in% c("flying boat basin", "alighting area")
  if (plane %in% flying_boats) water else !water
}

#' @rdname mission_capable
#' @export
drop_tanks_off <- function(plane = "Hurricane Mk. IIB", configuration = 1) {
  spec <- plane_spec(plane)
  now <- filter(spec, .data$configuration == .env$configuration)
  if (nrow(now) != 1 || !now$drop_tanks %in% TRUE) return(configuration)
  clean <- filter(spec, !.data$drop_tanks %in% TRUE, coalesce(as.numeric(.data$bombload), 0) == 0)
  if (nrow(clean) == 0) configuration else clean$configuration[which.max(clean$maneuver)]
}

#' Air facilities
#'
#' The four kinds of air facility (36.0, 36.1, 36.11) belong to no side: whoever
#' holds the hex uses them (36.15). `facility_capacity()` is the highest capacity
#' level of a facility: six for an airfield, three for a flying boat basin, one for
#' a landing strip or alighting area (36.12, 36.2, 36.3, 36.4). `facility_handles()` tells whether one more
#' squadron may land, fly or be readied there in a stage: one squadron for each
#' level left, and none at level zero, where the facility is destroyed (36.13,
#' 36.14, 37.24, 38.0). `sgsu_room()` is the number of ground support units a
#' facility holds, which bombing does not lower (36.12, 36.14); off-map facilities
#' take the number printed for them (36.5). `facility_barrage_ok()` keeps artillery
#' off alighting areas (36.4). `malta_plane_capacity()` gives 18 planes for each
#' level on Malta, where no ground support units are used (44.14).
#' `offmap_facility()` reads chart 36.53 and tells whether the facility is open:
#' Ethiopia opens in game-turn 35. In Operation Crusader the Commonwealth has
#' Port Said and Kabrit as printed, Abu Seier and Fayid for one squadron each,
#' and the facilities that 62.33 leaves out not at all (ruling F218).
#'
#' @param kind `"airfield"`, `"landing strip"`, `"flying boat basin"` or
#'   `"alighting area"`.
#' @param level Current capacity level.
#' @param squadrons Squadrons already handled there this stage.
#' @param printed Number printed for an off-map facility, or `NA`.
#' @param name Name of an off-map facility of the Commonwealth.
#' @param turn Game-turn.
#'
#' @returns Numbers, logicals and for `offmap_facility()` a tibble.
#' @family aircraft
#' @export
#' @examples
#' facility_capacity("flying boat basin")
#' facility_handles("airfield", level = 2, squadrons = 2)
#' sgsu_room("airfield")
#' facility_barrage_ok(c("airfield", "alighting area"))
#' malta_plane_capacity(6)
#' offmap_facility("Ethiopia", turn = 20)
facility_capacity <- function(kind = "airfield") {
  unname(c(airfield = 6, `landing strip` = 1, `flying boat basin` = 3, `alighting area` = 1)[kind])
}

#' @rdname facility_capacity
#' @export
facility_handles <- function(kind = "airfield", level = facility_capacity(kind), squadrons = 0) {
  level > 0 & squadrons < pmin(level, facility_capacity(kind))
}

#' @rdname facility_capacity
#' @export
sgsu_room <- function(kind = "airfield", printed = NA) coalesce(as.numeric(printed), facility_capacity(kind))

#' @rdname facility_capacity
#' @export
facility_barrage_ok <- function(kind = "airfield") kind != "alighting area"

#' @rdname facility_capacity
#' @export
malta_plane_capacity <- function(level = 6) 18 * pmax(0, level)

#' @rdname facility_capacity
#' @export
offmap_facility <- function(name = "Ismailia", turn = 1) {
  row <- detect(charts[["36.53"]]$rows, \(r) str_starts(r[[2]], fixed(name)))
  if (is.null(row)) abort(paste0("Unknown off-map facility: ", name, "."))
  limit <- if (identical(row[[4]], "unlimited")) Inf else as.numeric(row[[4]])
  basin <- str_detect(row[[2]], "flying boat")
  tibble(facility = name, entry_hex = row[[1]], distance = as.numeric(row[[3]]), max_squadrons = limit,
         kind = if (basin) "flying boat basin" else "airfield", open = name != "Ethiopia" || turn >= 35)
}

#' Ground support units and squadrons
#'
#' `sgsu_upkeep()` is what a ground support unit uses: one fuel and one water point
#' each operations stage and one stores point each game-turn (35.14).
#' `sgsu_may_arrive()` applies the waits of 34.82, 35.13 and 35.18: a unit lost to
#' the enemy stays out one whole game-turn, and those of the United States Army Air
#' Force enter from August 1942. `extra_sgsu_ok()` tells whether a player may make
#' more counters (34.82): the Commonwealth when its North African off-map
#' facilities are full by their printed capacity, never American ones, and an Axis
#' nation when 30% of all its planes are off the map. `squadron_takes()` holds the
#' limits of 35.21 and 35.28: one class of plane in a squadron, with
#' fighter-bombers and reconnaissance planes welcome anywhere, and no German
#' squadron with Italian planes. `may_change_squadron()` is 35.22: planes move only
#' out of a squadron without its ground unit, or into one below half its ready
#' capacity. `malta_arrival_limit()` is the tenth of a month's planes that may go
#' to Malta (34.81).
#'
#' @param first_stage Whether it is the first operations stage of the game-turn.
#' @param nation Nation.
#' @param turn Game-turn.
#' @param usaaf Whether the unit is American.
#' @param lost_turn Game-turn in which the unit was lost, or `NA`.
#' @param off_map_full Whether the Commonwealth's off-map facilities in North
#'   Africa hold all they can.
#' @param off_map_share Share of the nation's planes at off-map facilities.
#' @param squadron_nation,plane_nation Nation of the squadron and of the planes.
#' @param squadron_class Class of the planes already there: `"fighter"`,
#'   `"bomber"`, `"transport"` or `NA` for none.
#' @param plane Plane name.
#' @param sgsu_lost Whether the old squadron lost its ground support unit.
#' @param ready,capacity Planes of the receiving squadron and its ready capacity.
#' @param month_total Planes arriving in the month.
#'
#' @returns A tibble for `sgsu_upkeep()`, a number for `malta_arrival_limit()`,
#'   logicals for the others.
#' @family aircraft
#' @export
#' @examples
#' sgsu_upkeep(first_stage = TRUE)
#' sgsu_may_arrive("Commonwealth", turn = 80, usaaf = TRUE)
#' extra_sgsu_ok("German", off_map_share = 0.4)
#' squadron_takes("German", "Italian", "fighter", "C.R. 42 Falco")
#' may_change_squadron(ready = 5, capacity = 12)
#' malta_arrival_limit(59)
sgsu_upkeep <- function(first_stage = FALSE) tibble(fuel = 1, water = 1, stores = as.numeric(first_stage))

#' @rdname sgsu_upkeep
#' @export
sgsu_may_arrive <- function(nation = "Commonwealth", turn = 1, usaaf = FALSE, lost_turn = NA) {
  rested <- is.na(lost_turn) || turn >= lost_turn + 2
  rested && (!usaaf || (nation == "Commonwealth" && turn >= date_turn(1942, 8, 1)))
}

#' @rdname sgsu_upkeep
#' @export
extra_sgsu_ok <- function(nation = "Commonwealth", off_map_full = FALSE, off_map_share = 0, usaaf = FALSE) {
  if (usaaf) return(FALSE)
  if (nation == "Commonwealth") off_map_full else off_map_share >= 0.3
}

# 35.12: the allowance printed on the counters.
sgsu_cpa <- function(nation, id_code = NA) {
  printed <- tab("sgsu_cpa")
  of <- \(key) printed$cpa[match(key, printed$key)]
  if_else(id_code %in% "USAAF", of("USAAF"), if_else(nation == "Italian", of("Italian"), of("other")))
}

sgsu_allowances <- c(USAAF = 30, Italian = 20, other = 25)

sgsu_counters <- c(Commonwealth = 53, German = 38, Italian = 41)

off_map_full <- function(state) {
  based <- distinct(filter(state$planes, .data$nation == "Commonwealth", .data$count > 0), .data$base, .data$squadron)
  all(map_lgl(off_map_fields, \(name) sum(based$base == name) >= offmap_squadrons(state, name)))
}

off_map_share <- function(state, nation) {
  own <- filter(state$planes, .data$nation == .env$nation)
  sum(own$count[!on_map(own$base)]) / max(1, sum(own$count))
}

#' @rdname sgsu_upkeep
#' @export
squadron_takes <- function(squadron_nation = "German", plane_nation = "German", squadron_class = NA, plane = "Bf. 109E") {
  kind <- plane_kind(plane)
  class <- if (kind %in% c("fighter-bomber", "reconnaissance")) NA_character_
  else if (kind == "fighter") "fighter"
  else if (kind == "transport") "transport"
  else "bomber"
  nations <- squadron_nation == plane_nation || (squadron_nation == "Italian" && plane_nation == "German") ||
    !all(c(squadron_nation, plane_nation) %in% c("German", "Italian"))
  nations && (is.na(squadron_class) || is.na(class) || class == squadron_class)
}

#' @rdname sgsu_upkeep
#' @export
may_change_squadron <- function(sgsu_lost = FALSE, ready = 12, capacity = 12) sgsu_lost || ready < 0.5 * capacity

#' @rdname sgsu_upkeep
#' @export
malta_arrival_limit <- function(month_total = 0) floor_safe(0.1 * month_total)

#' Pilots
#'
#' Pilots are numbers on the squadron's sheet, not counters (40.1, 40.11).
#' `pilot_wait()` gives the operations stages a pilot may not fly: the stage of a
#' move to another squadron (40.13), three stages to learn another type of plane
#' (40.14) and three after he is recovered (40.17, 45.66). `pilot_tacair()` adds
#' the rating to the plane's (40.15, 34.23); a plane without a named pilot flies
#' with a rating of zero (40.16). `ace_rating()` is the optional growth by one for
#' every five kills, without a ceiling (40.18); a fighter that limped home is no
#' kill (45.65).
#'
#' @param reason `"reassigned"`, `"new type"` or `"recovered"`.
#' @param tacair TacAir rating of the plane.
#' @param pilot Pilot rating, or `NA` for none.
#' @param kills Enemy planes destroyed in air combat.
#'
#' @returns Numbers.
#' @family aircraft
#' @export
#' @examples
#' pilot_wait("new type")
#' pilot_tacair(6, 6)
#' ace_rating(11)
pilot_wait <- function(reason = c("reassigned", "new type", "recovered")) {
  unname(c(reassigned = 1, `new type` = 3, recovered = 3)[match.arg(reason)])
}

#' @rdname pilot_wait
#' @export
pilot_tacair <- function(tacair = 4, pilot = 0) tacair + coalesce(pilot, 0)

#' @rdname pilot_wait
#' @export
ace_rating <- function(kills = 0) kills %/% 5

#' Limits on missions
#'
#' `convoy_cap_ok()` applies 40.24 and 41.63 to patrols over Axis naval convoys
#' (41.65):
#' Axis fighters fly them only from Italy, Sicily and Crete, Commonwealth planes
#' from Malta, and from Africa under ruling F50. `night_bombing_ok()` names the
#' targets that may be bombed at night (39.42, 41.37, 41.38, 41.86, chart 39.5):
#' ports, fortifications and major cities, railroads, and roads in coastal hexes;
#' never the fleet (41.34). `screen_sufficient()` is the quarter of the enemy's
#' patrolling fighters that lets other planes abort (39.37).
#' `escort_ok()` keeps African fighters from covering bombers out of Crete (43.24,
#' 43.25). `crete_bombing_ok()` leaves four operations stages of each month without
#' bombing from Crete (43.23). `refit_groups()` splits the bombers of a
#' Mediterranean box into groups of six to twelve for the refit roll (43.22).
#' `tripoli_target_ok()` allows only the port and the grounded planes as targets in
#' the Tripoli and Tunisia boxes (41.8, 41.81).
#'
#' @param side `"axis"` or `"commonwealth"`.
#' @param based `"Africa"`, `"Malta"`, `"Italy"`, `"Sicily"` or `"Crete"`.
#' @param target Kind of target, see [bombard()].
#' @param coastal Whether the hex is coastal.
#' @param screen Friendly fighters on defensive patrol in the hex.
#' @param enemy_fighters Enemy fighters on patrol there.
#' @param bomber_base,fighter_base Where the bombers and the fighters are based.
#' @param stages_bombed Operations stages of the month in which bombers from
#'   Crete have flown bombing missions.
#' @param stages_in_month Operations stages in a month.
#' @param planes Number of bombers in the box.
#'
#' @returns Logicals, and a vector of group sizes for `refit_groups()`.
#' @family aircraft
#' @export
#' @examples
#' convoy_cap_ok("axis", "Africa")
#' night_bombing_ok("road", coastal = TRUE)
#' screen_sufficient(12, 50)
#' escort_ok("Crete", "Africa")
#' crete_bombing_ok(8)
#' refit_groups(31)
#' tripoli_target_ok(c("port", "air facility", "dump"))
convoy_cap_ok <- function(side = "axis", based = "Africa") {
  if (side == "axis") return(based %in% c("Italy", "Sicily", "Crete"))
  if (based == "Malta") return(TRUE)
  based == "Africa" && ruling("F50") == "B"
}

#' @rdname convoy_cap_ok
#' @export
night_bombing_ok <- function(target = "port", coastal = FALSE) {
  target %in% c("port", "fortification", "railroad") || (target == "road" && coastal)
}

#' @rdname convoy_cap_ok
#' @export
screen_sufficient <- function(screen = 0, enemy_fighters = 0) screen >= 0.25 * enemy_fighters

#' @rdname convoy_cap_ok
#' @export
escort_ok <- function(bomber_base = "Crete", fighter_base = "Africa") !(bomber_base == "Crete" && fighter_base == "Africa")

#' @rdname convoy_cap_ok
#' @export
crete_bombing_ok <- function(stages_bombed = 0, stages_in_month = 12) stages_bombed < stages_in_month - 4

#' @rdname convoy_cap_ok
#' @export
refit_groups <- function(planes = 12) {
  if (planes <= 0) return(numeric())
  groups <- ceiling(planes / 12)
  base <- planes %/% groups
  base + as.numeric(seq_len(groups) <= planes - base * groups)
}

#' @rdname convoy_cap_ok
#' @export
tripoli_target_ok <- function(target = "port") target %in% c("port", "air facility")

#' Matching planes in air combat
#'
#' Air combat is fought in one hex (45.1) in two rounds: fighters against fighters
#' (45.2, 45.21), then the fighters left over against screened planes (45.25, 45.3),
#' whose survivors go on to face the flak (45.35). The defender lays out his planes
#' and names their types but not their pilots (45.22).
#' `air_attacker()` names the attacker: the side with more fighters in the hex, and
#' the side with the initiative when they are equal (45.16). `match_up()` assigns
#' the attacking planes to the defending ones: every defending fighter gets one
#' before any gets a second (45.23), while against screened planes the attacker is
#' free to leave some alone (45.33). `air_battle()` resolves all match-ups, one
#' plane against one and never adding strengths (45.11, 45.24). A defending fighter
#' with several attackers fires first, at one of them, and then each attacker
#' fires at it (45.0, 45.24); a screened plane fires at every attacker before that
#' attacker fires, a dive-bomber at one only (45.34). A plane stays in its
#' match-up even when its opponent is gone (45.19), a plane without ammunition does
#' not fire (45.17, 38.43), and after one exchange nothing more is rolled (45.36).
#' Bombers add the formation bonus and fighters their pilot (45.0, 45.36).
#'
#' @param fighters_a,fighters_b Fighters of player A and B in the hex.
#' @param initiative `"A"` or `"B"`, the player with the initiative.
#' @param attackers,defenders Numbers of planes for `match_up()`; for
#'   `air_battle()` tibbles with one row for each plane and the columns `tacair`,
#'   `pilot`, `maneuver`, `fighter`, `armed`, and for defenders `bonus` and `dive`.
#' @param free Whether the defenders are screened planes, so that the attacker
#'   need not cover them all.
#' @param pairing For each attacking plane the number of the defending plane it
#'   attacks.
#' @param screened Whether the defenders are screened planes.
#' @param replies For each defending plane the number of the attacking plane it fires
#'   at (45.24); the first that attacks it if `NULL` or `NA`.
#' @param rolls Two dice, 11 to 66, used in order: two for a single pair, one for
#'   the lone fighter and one for each of several attackers, two for each
#'   attacker of a screened plane.
#'
#' @returns `air_attacker()` a text, `match_up()` a vector, `air_battle()` a tibble
#'   with `side`, `plane` and `shot_down`.
#' @family aircraft
#' @export
#' @examples
#' air_attacker(13, 9)
#' match_up(5, 3)
#' hurricanes <- tibble::tibble(tacair = 6, pilot = 2, maneuver = 36, fighter = TRUE,
#'   armed = TRUE)[c(1, 1, 1), ]
#' junkers <- tibble::tibble(tacair = 5, pilot = 0, maneuver = 25, fighter = FALSE,
#'   armed = TRUE, bonus = 1, dive = FALSE)
#' air_battle(hurricanes, junkers, c(1, 1, 1), screened = TRUE,
#'   rolls = c(12, 31, 12, 26, 12, 66))
air_attacker <- function(fighters_a = 1, fighters_b = 1, initiative = "A") {
  if (fighters_a > fighters_b) "A" else if (fighters_b > fighters_a) "B" else initiative
}

#' @rdname air_attacker
#' @export
match_up <- function(attackers = 1, defenders = 1, free = FALSE) {
  if (attackers == 0 || defenders == 0) return(integer())
  require_rule(free || attackers >= defenders, "45.23", "Every defending fighter must be attacked by at least one fighter.")
  (seq_len(attackers) - 1L) %% defenders + 1L
}

#' @rdname air_attacker
#' @export
air_battle <- function(attackers = tibble(tacair = 4, pilot = 0, maneuver = 30, fighter = TRUE, armed = TRUE),
                       defenders = tibble(tacair = 4, pilot = 0, maneuver = 30, fighter = TRUE, armed = TRUE, bonus = 0, dive = FALSE),
                       pairing = match_up(nrow(attackers), nrow(defenders), screened), screened = FALSE,
                       rolls = roll_d66(2 * nrow(attackers) + nrow(defenders)), replies = NULL) {
  require_rule(length(pairing) == nrow(attackers) && all(pairing %in% seq_len(nrow(defenders))), "45.19", "Each attacking plane is matched with one defending plane.")
  require_rule(screened || all(seq_len(nrow(defenders)) %in% pairing), "45.23", "Every defending fighter must be attacked by at least one fighter.")
  bonus <- coalesce(defenders[["bonus"]] %||% rep(0, nrow(defenders)), 0)
  dive <- (defenders[["dive"]] %||% rep(FALSE, nrow(defenders))) %in% TRUE
  down_a <- rep(FALSE, nrow(attackers))
  down_d <- rep(FALSE, nrow(defenders))
  used <- 0
  next_roll <- function() {
    used <<- used + 1
    if (used > length(rolls)) abort("More rolls are needed for this air combat.")
    rolls[[used]]
  }
  shot <- function(i, j, by) {
    a <- attackers[i, ]
    d <- defenders[j, ]
    mine <- pilot_tacair(a$tacair, a$pilot)
    theirs <- pilot_tacair(d$tacair, d$pilot) + bonus[j]
    if (by == "attacker") a$armed && air_kill(air_differential(mine, theirs, a$maneuver, d$maneuver), next_roll())
    else d$armed && air_kill(air_differential(theirs, mine, d$maneuver, a$maneuver), next_roll())
  }
  for (j in seq_len(nrow(defenders))) {
    foes <- which(pairing == j)
    if (length(foes) == 0) next
    # 45.24: the owner of the defending plane chooses which of the planes that attack it is fired at
    if (!is.null(replies) && !is.na(replies[j])) {
      require_rule(replies[j] %in% foes, "45.24", "A defending plane fires at one of the planes that attack it.")
      foes <- c(replies[j], setdiff(foes, replies[j]))
    }
    if (!screened && length(foes) == 1) {
      i <- foes
      a <- attackers[i, ]
      d <- defenders[j, ]
      fought <- dogfight(list(tacair = a$tacair, pilot = coalesce(a$pilot, 0), maneuver = a$maneuver, fighter = a$fighter, armed = a$armed),
                         list(tacair = d$tacair + bonus[j], pilot = coalesce(d$pilot, 0), maneuver = d$maneuver, fighter = d$fighter, armed = d$armed),
                         c(next_roll(), next_roll()))
      down_a[i] <- fought$shot_down[fought$side == "attacker"]
      down_d[j] <- fought$shot_down[fought$side == "defender"]
    } else if (!screened) {
      down_a[foes[1]] <- shot(foes[1], j, "defender")
      for (i in foes) {
        if (down_a[i] || down_d[j]) {
          used <- used + 1
          next
        }
        down_d[j] <- shot(i, j, "attacker")
      }
    } else {
      for (i in foes) {
        if (down_d[j]) {
          used <- used + 2
          next
        }
        fires <- !dive[j] || i == foes[1]
        if (fires) down_a[i] <- shot(i, j, "defender") else used <- used + 1
        if (!down_a[i]) down_d[j] <- shot(i, j, "attacker") else used <- used + 1
      }
    }
  }
  tibble(side = rep(c("attacker", "defender"), c(length(down_a), length(down_d))),
         plane = c(seq_along(down_a), seq_along(down_d)), shot_down = c(down_a, down_d))
}

#' Flak target groups and flak units
#'
#' Flak fires at planes on missions in its own hex (46.1, 46.2, 46.21), with points
#' of rating times strength and no division by ten (46.11, 46.15).
#' `flak_group()` sorts planes over a hex into the target groups of 46.26: `"low"`
#' for strafers and dive-bombers, `"fighter"` for patrols, scrambles and
#' interceptions and `"other"` for the rest, which are grouped by mission; night
#' missions form their own groups (39.41). `flak_table()` names the part of chart
#' 46.3 for a group (46.0). `flak_unit_fires()` applies 46.16, 46.22 and 46.28:
#' infantry, reconnaissance and tank units fire only at the low group and
#' replacement points not at all. Fighters that suppress flak and planes that
#' search for convoys are no targets (46.24, 42.54, ruling F52).
#' `flak_stacks_free()` gives the pure flak units that stack free (46.17) and
#' `flak_trucks()` the medium or heavy truck points that tow flak points (46.13).
#' `malta_flak()` adds replacement points to the flak of Malta: one for a light
#' point, four for a heavy one, to at most 48 (44.18).
#'
#' @param mission Mission of the planes.
#' @param plane Plane name.
#' @param group `"low"`, `"fighter"` or `"other"`.
#' @param category Category of the firing unit.
#' @param place `"major city"`, `"airfield"`, `"landing strip"` or another place.
#' @param points Flak points.
#' @param current Flak points on Malta.
#' @param light,heavy Replacement points sent.
#'
#' @returns Texts, logicals and numbers; `flak_group()` returns `NA` for planes that
#'   are no target.
#' @family aircraft
#' @export
#' @examples
#' flak_group(c("bomb", "CAP-D", "strafe", "convoy reconnaissance"), "Ju. 88D")
#' flak_unit_fires("tank", "other")
#' flak_table(c("low", "fighter", "other"))
#' flak_stacks_free("airfield")
#' flak_trucks(points = 2.5)
#' malta_flak(45, heavy = 1)
flak_group <- function(mission = "bomb", plane = "Ju. 88D") {
  spared <- mission %in% c("convoy reconnaissance", "aborted", "transfer") | is.na(mission) |
    (mission == "flak suppression" & ruling("F52") == "B")
  low <- mission %in% c("strafe", "strafe and bomb") | (mission == "bomb" & is_dive_bomber(plane))
  case_when(spared ~ NA_character_, low ~ "low", mission %in% c("CAP-O", "CAP-D", "scramble", "flak suppression") ~ "fighter", .default = "other")
}

#' @rdname flak_group
#' @export
flak_table <- function(group = "other") if_else(group == "other", "other", "fighter")

#' @rdname flak_group
#' @export
flak_unit_fires <- function(category = "anti-air", group = "other") {
  category != "replacement" & (group == "low" | !category %in% c("infantry", "recce", "tank"))
}

#' @rdname flak_group
#' @export
flak_stacks_free <- function(place = "airfield") {
  if (place %in% "major city") Inf else if (place %in% "airfield") 3 else if (place %in% "landing strip") 1 else 0
}

#' @rdname flak_group
#' @export
flak_trucks <- function(points = 1) ceiling_safe(points)

#' @rdname flak_group
#' @export
malta_flak <- function(current = 0, light = 0, heavy = 0) {
  require_rule(light + heavy <= 1, "44.18", "One flak replacement point a month goes to Malta.")
  min(48, current + light + 4 * heavy)
}

#' Cargo by air
#'
#' `air_cargo_ok()` tells whether a unit may be flown: infantry without trucks,
#' motorcycle troops and airborne units, never vehicles (34.52, 42.37).
#' `droppable()` allows only ammunition and stores to be dropped (42.46).
#' `airdrop_due()` keeps twelve operations stages between two drops of a unit
#' (42.48). `reveal_order()` puts the units of a reconnoitred hex in the order in
#' which they are described: tanks, infantry, artillery (42.24).
#' `report_ok()` lets a strength be misstated by two (42.24).
#' `dump_truck_loss()` is the unattached truck point lost with each tenth of a
#' bombed dump (41.35). `malta_from_africa()` caps the planes sent from the map on
#' a Malta raid at the number of the type that the table gave (44.26, 44.27).
#'
#' @param category Category of the unit.
#' @param trucks Truck points with the unit.
#' @param motorcycle,airborne Whether the unit rides motorcycles or is airborne.
#' @param cargo Kinds of supply.
#' @param stages_since Operations stages since the unit was last dropped.
#' @param toe,reported True and stated strength.
#' @param percent Percentage of the dump destroyed.
#' @param table Named numbers of planes the table gave, by type.
#' @param africa Named numbers of planes the player wants to add from the map.
#'
#' @returns Logicals, an ordering, or numbers.
#' @family aircraft
#' @export
#' @examples
#' air_cargo_ok("infantry", trucks = 2)
#' droppable(c("ammunition", "fuel"))
#' reveal_order(c("artillery", "infantry", "tank"))
#' report_ok(3, 5)
#' airdrop_due(stages_since = 8)
#' dump_truck_loss(percent = 35)
#' malta_from_africa(c("S.M. 81 Pipistrello" = 6), c("S.M. 81 Pipistrello" = 9, "Ju. 87B" = 4))
air_cargo_ok <- function(category = "infantry", trucks = 0, motorcycle = FALSE, airborne = FALSE) {
  airborne || motorcycle || (category == "infantry" && trucks == 0)
}

#' @rdname air_cargo_ok
#' @export
droppable <- function(cargo = "ammunition") cargo %in% c("ammunition", "stores")

#' @rdname air_cargo_ok
#' @export
airdrop_due <- function(stages_since = 12) stages_since >= 12

#' @rdname air_cargo_ok
#' @export
reveal_order <- function(category = c("infantry", "tank")) {
  order(match(category, c("tank", "infantry", "artillery"), nomatch = 4L))
}

#' @rdname air_cargo_ok
#' @export
report_ok <- function(toe = 3, reported = 3) abs(toe - reported) <= 2

#' @rdname air_cargo_ok
#' @export
dump_truck_loss <- function(percent = 10) ceiling_safe(percent / 10)

#' @rdname air_cargo_ok
#' @export
malta_from_africa <- function(table = c("Ju. 88D" = 12), africa = c("Ju. 88D" = 12)) {
  pmin(africa, coalesce(table[names(africa)], 0)) |> set_names(names(africa))
}

#' Ship repair and the raid on Alexandria
#'
#' `ship_repair()` gives the gun rating levels mended after stages spent without a
#' break in Alexandria: one for every six, without engineers or supplies (30.37).
#' `chariot_raid_ok()` holds the conditions of the Italian raid: attempted from
#' July 1941 (30.41), in the seventh operations stage after the one in which it was planned
#' (30.42), once in a game and only in the campaign game (30.45).
#' `coastal_fire_ok()` tells whether a gun may fire at ships in its own hex: one
#' with a vulnerability of six or more, or an emplaced gun (30.35).
#'
#' @param stages Stages in port without a break.
#' @param turn,stage Game-turn and operations stage now.
#' @param planned_turn,planned_stage When the raid was planned.
#' @param used Whether a raid was made before.
#' @param campaign Whether the campaign game is played.
#' @param vulnerability Vulnerability rating of the gun.
#' @param cpa Its capability point allowance; zero for an emplaced gun.
#'
#' @returns A number or a logical.
#' @family ports and convoys
#' @export
#' @examples
#' ship_repair(13)
#' chariot_raid_ok(turn = 50, stage = 2, planned_turn = 48, planned_stage = 1)
#' coastal_fire_ok(vulnerability = 4, cpa = 0)
ship_repair <- function(stages = 6) stages %/% 6

#' @rdname ship_repair
#' @export
chariot_raid_ok <- function(turn = 45, stage = 1, planned_turn = 43, planned_stage = 3, used = FALSE, campaign = TRUE) {
  waited <- (turn - planned_turn) * 3 + stage - planned_stage
  campaign && !used && turn >= date_turn(1941, 7, 1) && waited == 7
}

#' @rdname ship_repair
#' @export
coastal_fire_ok <- function(vulnerability = 6, cpa = 10) coalesce(vulnerability, 0) >= 6 | cpa %in% 0
