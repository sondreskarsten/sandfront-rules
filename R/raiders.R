#' Desert raiders
#'
#' Raiders harass: they blow up dumps and pipelines and hit convoys behind the
#' enemy lines (27.0, 27.51). `raid()` resolves the raids of the Long Range Desert
#' Group and Sonderkommando Almasy (27.5, 27.9, 27.91): a pipeline goes on 1 to 4
#' (27.52), an airfield loses a level on 1 or 2 (27.53), planes on the ground lose
#' 10% on 1 or 2 and the raider is lost on 6 (27.54), a dump loses 10% on 1 or 2
#' (27.55). Guards at a dump are met with two dice first; whether an equal total is
#' enough is ruling F38. A dummy dump is shown to a raider that survives and loses
#' nothing (27.56). A convoy loses a truck point with its cargo on 1 or 2 (27.57,
#' 27.58); replacement points in it follow ruling F39. `raid_rommel()` reads chart
#' 27.92 for a raid on Rommel (27.6, 27.61, 27.62, 27.63): the raid costs 10
#' capability points and a raider left with none is lost too; a player with the
#' family ties of 27.65 adds one. `raid_sas()` reads chart 27.93 (27.86) and
#' `raider_spotted()` the spotting roll (27.4, 27.41, 27.43).
#'
#' @param target `"pipeline"`, `"airfield"`, `"planes"`, `"dump"` or `"convoy"`.
#' @param roll One die, or the sum of two for Rommel.
#' @param guard Raw defensive close assault points of units guarding a dump, `NULL`
#'   without guards.
#' @param guard_roll Sum of two dice.
#' @param replacements `"none"`, `"some"` or `"all"`: trucks that carry replacement
#'   points.
#' @param second_roll One die for a second roll (ruling F39).
#' @param dummy Whether the dump is a dummy.
#' @param defenders Whether combat or headquarters units are in Rommel's hex.
#' @param kin Whether the Commonwealth player claims the family ties of 27.65.
#' @param cp_left Capability points the raider has left after the raid.
#'
#' @returns `raid()` a tibble with `success`, `effect`, `raider_lost` and
#'   `dummy_revealed`, `raid_rommel()` a tibble, `raid_sas()` the share of planes
#'   destroyed and `raider_spotted()` a logical.
#' @family raiders and prisoners
#' @export
#' @examples
#' raid("pipeline", roll = 3)
#' raid("dump", roll = 2, guard = 6, guard_roll = 9)
#' raid_rommel(12)
#' raid_sas(5)
#' raider_spotted(roll = 6)
raid <- function(target = c("pipeline", "airfield", "planes", "dump", "convoy"), roll = roll_d6(), guard = NULL,
                 guard_roll = roll_2d6(), replacements = "none", second_roll = roll_d6(), dummy = FALSE) {
  target <- match.arg(target)
  outcome <- function(success, effect = "none", lost = FALSE, shown = FALSE) {
    tibble(target = target, success = success, effect = if (success) effect else "none", raider_lost = lost, dummy_revealed = shown)
  }
  if (target == "pipeline") return(outcome(roll <= 4, "pipeline destroyed"))
  if (target == "airfield") return(outcome(roll <= 2, "one level lower"))
  if (target == "planes") return(outcome(roll <= 2, "10% of planes destroyed", roll == 6))
  if (target == "dump") {
    if (!is.null(guard)) {
      through <- if (guard_roll == guard) ruling("F38") == "B" else guard_roll > guard
      if (!through) return(outcome(FALSE, lost = TRUE))
    }
    lost <- !is.null(guard) && roll == 6
    if (dummy) return(outcome(FALSE, lost = lost, shown = !lost))
    return(outcome(roll <= 2, "10% of supplies destroyed", lost))
  }
  if (replacements == "all") return(outcome(FALSE, lost = TRUE))
  if (replacements == "some") {
    if (ruling("F39") == "A") return(outcome(roll + 1 <= 2, "one truck point lost", roll + 1 >= 6))
    return(outcome(roll <= 2, "one truck point lost", roll == 6 && second_roll >= 5))
  }
  outcome(roll <= 2, "one truck point lost")
}

#' @rdname raid
#' @export
raid_rommel <- function(roll = roll_2d6(), defenders = TRUE, kin = FALSE, cp_left = 40) {
  roll <- min(12, roll + as.numeric(kin))
  tibble(
    roll = roll,
    axis_initiative_3_turns = if (roll == 2) 2 else 0,
    rommel_removed = roll == 12,
    raider_lost = (roll %in% c(3, 9, 11) && defenders) || cp_left <= 0
  )
}

#' @rdname raid
#' @export
raid_sas <- function(roll = roll_d6()) charts[["27.93"]]$rows[[roll]][[2]] / 100

#' @rdname raid
#' @export
raider_spotted <- function(roll = roll_d6()) roll == 6

#' When and where raiders raid
#'
#' `raider_values()` lists what a raider unit is: 50 capability points, no combat
#' ratings and no stacking points (27.14), no zone of control and no stop in an
#' enemy one (27.34), hidden moves as a recce vehicle unit that the owner records
#' (27.3, 27.31, 27.32, 27.33), no fuel but the weekly draw and no breakdown
#' (27.38), a reaction after a spotting attempt (27.36 with errata) and no
#' capability points to form (27.15). `raider_return_turn()` is the game-turn in
#' which an eliminated raider may be formed again from its counter (27.16).
#' `raid_allowed()` applies the limits of each raid: a pipeline hex without enemy
#' combat units, once in a stage (27.52); an airfield, not a landing strip, without
#' combat units, outside major cities, once for each airfield in a game-turn
#' (27.53); planes at an airfield or strip, not flying boats, without combat units
#' and outside major cities (27.54); any dump outside a major city, guarded or not
#' (27.55); a truck convoy without escort (27.57). Ground support units are no
#' combat units here. `raid_cp()` is the cost: five points, ten for an airfield
#' with its planes (27.54) and for Rommel (27.63), three for the SAS (27.87).
#' `convoy_interceptable()` tests the four capability points of 27.59 and
#' `intercept_costs()` lists what the interception costs both sides.
#' `rommel_raids_allowed()` counts the tries: four in a campaign game, one in a
#' scenario (27.64). `spotting_allowed()` applies 27.44: an enemy unit that enters
#' the hex of a raider pays one capability point to try, once in a stage.
#'
#' @param eliminated_turn Game-turn of the elimination.
#' @param target `"pipeline"`, `"airfield"`, `"planes"`, `"dump"`, `"convoy"`,
#'   `"Rommel"`, `"SAS"` or `"airfield and planes"`.
#' @param enemy_combat_units Whether enemy combat units are in the hex.
#' @param major_city Whether the hex is a major city.
#' @param facility Air facility in the hex.
#' @param repeated Whether the same raid was made before in the period that counts.
#' @param escorted Whether combat units escort the convoy.
#' @param cp_distance Capability points between the raider and the convoy.
#' @param made Raids on Rommel made so far.
#' @param campaign Whether the campaign game is played.
#' @param tried Whether the unit tried to spot this stage.
#' @param cp_available Capability points the spotting unit has left.
#'
#' @returns A tibble, a number or a logical.
#' @family raiders and prisoners
#' @export
#' @examples
#' raider_values()
#' raider_return_turn(55)
#' raid_allowed("airfield", facility = "landing strip")
#' raid_cp("airfield and planes")
#' convoy_interceptable(3)
#' intercept_costs()
#' rommel_raids_allowed(made = 1, campaign = FALSE)
#' spotting_allowed(tried = TRUE)
raider_values <- function() {
  tibble(cpa = 50, stacking = 0, combat = FALSE, zone_of_control = FALSE, stops_in_enemy_zoc = FALSE, hidden = TRUE, moves_as = "recce",
         breaks_down = FALSE, fuel_for_movement = 0, reacts = TRUE, forming_cp = 0, return_turns = 4)
}

#' @rdname raider_values
#' @export
raider_return_turn <- function(eliminated_turn = 55) eliminated_turn + raider_values()$return_turns

#' @rdname raider_values
#' @export
raid_allowed <- function(target = "dump", enemy_combat_units = FALSE, major_city = FALSE, facility = "airfield", repeated = FALSE,
                         escorted = FALSE) {
  if (major_city || repeated) return(FALSE)
  switch(
    target,
    pipeline = !enemy_combat_units,
    airfield = !enemy_combat_units && facility %in% "airfield",
    planes = !enemy_combat_units && facility %in% c("airfield", "landing strip"),
    dump = TRUE,
    convoy = !escorted,
    FALSE
  )
}

#' @rdname raider_values
#' @export
raid_cp <- function(target = "dump") if (target %in% c("Rommel", "airfield and planes")) 10 else if (target == "SAS") 3 else 5

#' @rdname raider_values
#' @export
convoy_interceptable <- function(cp_distance = 4) cp_distance <= 4

#' @rdname raider_values
#' @export
intercept_costs <- function() tibble(convoy_cp = 5, raider_cp = 5, raider_exit_cp = 5, range_cp = 4)

#' @rdname raider_values
#' @export
rommel_raids_allowed <- function(made = 0, campaign = TRUE) made < if (campaign) 4 else 1

#' @rdname raider_values
#' @export
spotting_allowed <- function(tried = FALSE, cp_available = 1) !tried && cp_available >= 1

#' Limits on raiders and commandos
#'
#' `raider_limits()` lists counters, allowances and costs (27.1, 27.2, 27.7, 27.8).
#' `commando_landing_cp()` gives the points a landing costs: five for every 50 hexes
#' the ships moved, before the terrain cost of the hex (27.73, 27.83).
#' `raider_supply_ok()` tests the weekly draw of 27.35: one ammunition and two fuel
#' points from a friendly dump, oasis or bir and water from an oasis or bir, once
#' in a game-turn, so that five stages may pass between two draws.
#' `layforce_may_land()` applies 27.71 to 27.75: the battalion called Layforce is
#' ordinary infantry that, after a full game-turn in Alexandria and when it starts
#' the stage there, may be put ashore in any coastal hex, without trucks.
#' `commando_supplied()` gives the three stages, the stage of the landing included,
#' in which Layforce and the SAS need no supplies after a move by sea or air
#' (27.74, 27.84). `commando_replacement_need()` is the price of a lost point:
#' three infantry replacement points trained for twelve stages, and nothing brings
#' back an SAS brigade that was eliminated (27.76, 27.89). `commando_may_reembark()`
#' lets Layforce go back aboard ships that stayed in its hex, which counts as any
#' retreat it owes and sends the ships to Alexandria (27.77). `sas_cpa()` is 15, or
#' 30 while an LRDG unit escorts the brigade out of sight (27.81, 27.88).
#' `sas_raid_allowed()` applies 27.82, 27.85 and 27.87: an Axis air facility with
#' no Axis combat units in the hex, one raid in a month and six stages between two
#' raids; the strength of the brigade does not matter (27.86).
#'
#' @param unit `"LRDG"`, `"Almasy"`, `"Layforce"` or `"SAS"`.
#' @param sea_hexes Sea hexes moved.
#' @param ammunition,fuel Supplies drawn this game-turn.
#' @param water Whether water was drawn this game-turn.
#' @param in_alexandria Whether the unit started the stage in Alexandria.
#' @param turns_there Full game-turns spent in Alexandria.
#' @param coastal Whether the landing hex is coastal.
#' @param trucks Truck points loaded.
#' @param stages_since_landing Stages since the landing, 0 in the stage itself.
#' @param points Strength points to replace.
#' @param eliminated Whether the whole unit was eliminated.
#' @param ships_in_hex Whether the ships stayed in the hex of the landing.
#' @param with_lrdg Whether an LRDG unit is stacked with the brigade.
#' @param axis_combat_units Whether Axis combat units are in the hex.
#' @param air_facility Whether the hex holds an Axis air facility.
#' @param stages_since_raid Whole stages that have passed between the last raid and this one.
#' @param raids_this_month Raids made this month.
#'
#' @returns A tibble, a number or a logical.
#' @family raiders and prisoners
#' @export
#' @examples
#' raider_limits("SAS")
#' commando_landing_cp(75)
#' raider_supply_ok(ammunition = 1, fuel = 1)
#' layforce_may_land(turns_there = 0)
#' commando_supplied(stages_since_landing = 3)
#' commando_replacement_need(2)
#' commando_may_reembark(ships_in_hex = FALSE)
#' sas_cpa(with_lrdg = TRUE)
#' sas_raid_allowed(stages_since_raid = 4)
raider_limits <- function(unit = NULL) {
  if (is.null(unit)) raider_table else pick_rows(raider_table, which(raider_table$unit == unit))
}

raider_table <- tribble(
  ~unit, ~side, ~max_units, ~cpa, ~raid_cp, ~return_after_turns, ~free_supply_stages, ~from,
  "LRDG", "commonwealth", 2, 50, 5, 4, 0, "recce or armored car unit at full morale",
  "Almasy", "axis", 1, 50, 5, 4, 0, "German recce or armored car unit",
  "Layforce", "commonwealth", 1, 10, NA, NA, 3, "one game-turn in Alexandria",
  "SAS", "commonwealth", 1, 15, 3, NA, 3, "six stages between raids, one raid a month"
)

#' @rdname raider_limits
#' @export
commando_landing_cp <- function(sea_hexes = 50) 5 * ceiling(sea_hexes / 50)

#' @rdname raider_limits
#' @export
raider_supply_ok <- function(ammunition = 1, fuel = 2, water = TRUE) ammunition >= 1 && fuel >= 2 && water

#' @rdname raider_limits
#' @export
layforce_may_land <- function(in_alexandria = TRUE, turns_there = 1, coastal = TRUE, trucks = 0) {
  in_alexandria && turns_there >= 1 && coastal && trucks == 0
}

#' @rdname raider_limits
#' @export
commando_supplied <- function(stages_since_landing = 0) stages_since_landing >= 0 & stages_since_landing < 3

#' @rdname raider_limits
#' @export
commando_replacement_need <- function(points = 1, unit = "Layforce", eliminated = FALSE) {
  tibble(allowed = !(unit == "SAS" && eliminated), infantry_points = 3 * points, training_stages = 12)
}

#' @rdname raider_limits
#' @export
commando_may_reembark <- function(ships_in_hex = TRUE) ships_in_hex

#' @rdname raider_limits
#' @export
sas_cpa <- function(with_lrdg = FALSE) if (with_lrdg) 30 else 15

#' @rdname raider_limits
#' @export
sas_raid_allowed <- function(axis_combat_units = FALSE, air_facility = TRUE, stages_since_raid = Inf, raids_this_month = 0) {
  air_facility && !axis_combat_units && stages_since_raid >= 6 && raids_this_month < 1
}

#' Prisoners
#'
#' A unit that surrenders becomes prisoners who are fed, guarded and marched off
#' the map, never massacred (28.0, 28.1, 28.16). `prisoner_points()` turns
#' strength points into prisoner points: one for each infantry point, none for
#' tanks or guns (28.11). `prisoner_limits()` lists the numbers: three hexes of free
#' movement right after the surrender (28.12), eight capability points for movement
#' alone and never more (28.13), 40 points in a hex and a camp for more than five
#' that stand still (28.14), one guard point for a camp and one for each five
#' points on the march (28.17 with errata), guards of one strength point with
#' assault ratings 0 and 1 and ten capability points, taken from any infantry unit
#' (28.2, 28.21, 28.22). `prisoner_care()` gives stores and guards for a hex (28.15,
#' 28.17) and the points that escape without enough guards (28.23); prisoners stay
#' behind when their guards react or retreat. `escapee_fate()` applies 28.24:
#' escapees within eight capability points of a friendly unit join it, leave play
#' and come back a month later as replacement points for training; the others walk
#' in the truck convoy phase and need only water. `escapee_losses()` is the 10%
#' that they lose in a stage without water. `escapees_recaptured()` applies 28.25:
#' escapees have no combat value, are never attacked and are taken again by an
#' enemy unit that enters a hex where they are alone. Prisoners may ride in trucks
#' (28.18). The escape rules are meant in fun (28.26).
#'
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F132 (ruling needed): How many stores do fewer than five prisoner points cost? Played, reading A: none: one
#'   point for every full five (28.15#1). Reading B: one point for every five or part of five.
#' @param points Prisoner points.
#' @param guards Guard points.
#' @param moving Whether the prisoners move.
#' @param class Class of the strength points.
#' @param toe Strength points.
#' @param cp_to_friends Capability points to the nearest friendly unit, not
#'   counting enemy units and zones of control.
#' @param enemy_enters Whether an enemy unit enters the hex.
#' @param alone Whether only escapees are in the hex.
#'
#' @returns A tibble, a number, a text or a logical.
#' @family raiders and prisoners
#' @export
#' @examples
#' prisoner_care(12, guards = 2, moving = TRUE)
#' prisoner_points(c("infantry", "tank"), c(6, 4))
#' prisoner_limits()
#' escapee_fate(6)
#' escapee_losses(11)
#' escapees_recaptured(enemy_enters = TRUE, alone = FALSE)
prisoner_care <- function(points = 5, guards = 1, moving = FALSE) {
  held <- if (moving) 5 * guards else if (guards >= 1) 40 else 0
  tibble(stores = if (ruling("F132") == "A") floor(points / 5) else ceiling(points / 5), guards_needed = if (moving) ceiling(points / 5) else as.numeric(points > 0),
         escaped = pmax(0, points - held), over_limit = pmax(0, points - 40))
}

#' @rdname prisoner_care
#' @export
prisoner_points <- function(class = "infantry", toe = 1) sum(toe[class %in% c("infantry", "engineer", "construction", "headquarters")])

#' @rdname prisoner_care
#' @export
prisoner_limits <- function() {
  tibble(free_hexes = 3, cpa = 8, max_per_hex = 40, camp_over = 5, camp_guards = 1, moving_per_guard = 5, guard_toe = 1, guard_attack = 0,
         guard_defence = 1, guard_cpa = 10, return_turns = 4)
}

#' @rdname prisoner_care
#' @export
escapee_fate <- function(cp_to_friends = 8) if (cp_to_friends <= 8) "returns as replacement points in a month" else "walks towards friendly units"

#' @rdname prisoner_care
#' @export
escapee_losses <- function(points = 10) ceiling_safe(points / 10)

#' @rdname prisoner_care
#' @export
escapees_recaptured <- function(enemy_enters = TRUE, alone = TRUE) enemy_enters && alone
