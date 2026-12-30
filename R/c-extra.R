#' Repair rules
#'
#' The parts of section 22 that decide where and what a player may repair.
#' Broken down vehicles and destroyed tanks of any nation that a player controls may
#' be repaired (22.1, 22.11, 22.4), by the phasing player in the repair phase only
#' (22.12), and captured equipment may then be used against its former owner
#' (28.3). `repair_place()` names the kind of repair a hex offers: the major
#' facilities are the Tripoli box, Tobruk for its holder and every hex of Alexandria
#' and Cairo, temporary ones are built (22.3, 22.31, 22.38), and everywhere else
#' repair is in the field (22.2). `field_repair_ok()` applies 22.21 and 22.22: a
#' broken down vehicle needs any friendly unit in its hex, a ground support unit
#' will do, no enemy zone of control, no storm (22.27) and no towing in that phase;
#' a destroyed tank needs a facility. `facility_state()` reads 22.34: a major city
#' that lost one level adds one to the roll, two or three levels add two, and a
#' facility outside a major city is neutralized for the stage by such a hit
#' (25.15). `facility_repair_ok()` applies 22.32, 22.36 and 22.37.
#' `repair_groups()` splits the vehicles of a hex into the rolls of 22.14, 22.23,
#' 22.24, 22.25 and 22.33: one die for all trucks in the field, one for all recce
#' and armored car points, one for each type of tank or gun, one for each destroyed
#' tank point (22.43), with German, Italian and captured vehicles apart on the Axis
#' side. `field_truck_repair()` turns the truck result into points: a 2 repairs one
#' light or medium point, a 1 two of them or one heavy point (22.23).
#' `repair_attempts()` is the number of points whose supplies are in the hex,
#' because only points paid for before the roll are tried (22.26, 22.35, 22.42);
#' trucks and recce in the field cost nothing (22.23, 22.24) and without the
#' logistics game nothing is charged. `repaired_as()` says what comes back: truck
#' points, or replacement points that need no training (22.0, 22.5).
#'
#' @param hex Hex or box.
#' @param temporary Whether a working temporary facility is in the hex.
#' @param holds_tobruk Whether the repairing side controls Tobruk.
#' @param status `"broken down"`, `"captured"` or `"destroyed"`.
#' @param friendly_unit Whether any friendly unit is in the hex.
#' @param enemy_zoc Whether the hex is enemy-controlled.
#' @param weather Weather in the hex.
#' @param towed_this_phase,towed_this_stage Whether the vehicles were towed.
#' @param squad Whether a tank delivery squadron or the mobile squad is in the hex.
#' @param in_city Whether the facility lies in a major city.
#' @param levels_lost Fortification levels the hex lost to bombing or barrage.
#' @param place `"field"`, `"temporary"` or `"major"`.
#' @param dismantling Whether the facility is being dismantled (24.88).
#' @param vehicles A tibble with `nation`, `model`, `status` and `toe`.
#' @param side Side that repairs.
#' @param roll One die.
#' @param light,medium,heavy Broken down truck points in the hex.
#' @param kind `"truck"`, `"recce"` or `"tank"`.
#' @param toe Points to repair.
#' @param stores,fuel Supplies in the hex.
#' @param logistics Whether the logistics game is played.
#' @param model Vehicle model.
#'
#' @returns `repair_place()` and `repaired_as()` a text, `field_repair_ok()` and
#'   `facility_repair_ok()` logicals, `facility_state()` a tibble with `modifier`
#'   and `neutralized`, `repair_groups()` a tibble with one row for each vehicle
#'   type and the number of its roll, `field_truck_repair()` a tibble of points and
#'   `repair_attempts()` a number.
#' @family repair and construction
#' @export
#' @examples
#' repair_place("C4807")
#' field_repair_ok("broken down", friendly_unit = TRUE)
#' facility_state(in_city = TRUE, levels_lost = 2)
#' repair_groups(tibble::tibble(
#'   nation = "German", model = c("Pz II", "Pz IV F2 (Special)", "light truck"),
#'   status = "broken down", toe = c(2, 3, 4)
#' ), side = "axis")
#' field_truck_repair(roll = 1, light = 1, medium = 0, heavy = 2)
#' repair_attempts("tank", "destroyed", "major", toe = 5, stores = 6, fuel = 20)
#' # 22.37: a temporary facility in an enemy zone works only in a major city
#' facility_repair_ok("temporary", in_city = FALSE, enemy_zoc = TRUE)
#' facility_repair_ok("major", enemy_zoc = TRUE, weather = "sandstorm")
#' repaired_as(c("light truck", "Pz II"))
repair_place <- function(hex = "C4807", temporary = FALSE, holds_tobruk = TRUE) {
  spots <- function(place) hex_id(unlist(locations$hex[locations$place %in% place]))
  major <- c("Tripoli", "Alexandria", "Cairo", spots(c("Alexandria", "Cairo")), if (holds_tobruk) c("Tobruk", spots("Tobruk")))
  if (hex_id(hex) %in% major) "major" else if (temporary) "temporary" else "field"
}

#' @rdname repair_place
#' @export
field_repair_ok <- function(status = "broken down", friendly_unit = TRUE, enemy_zoc = FALSE, weather = "normal",
                            towed_this_phase = FALSE, squad = FALSE) {
  if (status == "destroyed" && !squad) return(FALSE)
  friendly_unit && !enemy_zoc && !towed_this_phase && weather_effects(weather)$field_repair
}

#' @rdname repair_place
#' @export
facility_state <- function(in_city = TRUE, levels_lost = 0) {
  tibble(modifier = if (in_city) c(0, 1, 2, 2)[min(levels_lost, 3) + 1] else 0, neutralized = !in_city && levels_lost >= 1)
}

#' @rdname repair_place
#' @export
facility_repair_ok <- function(place = "temporary", in_city = FALSE, enemy_zoc = FALSE, weather = "normal",
                               towed_this_stage = FALSE, levels_lost = 0, dismantling = FALSE) {
  if (place == "temporary" && (dismantling || facility_state(in_city, levels_lost)$neutralized)) return(FALSE)
  repair_allowed(place, enemy_zoc, weather, FALSE, towed_this_stage, in_city)
}

#' @rdname repair_place
#' @export
repair_groups <- function(vehicles = tibble(nation = "Commonwealth", model = "Matilda Mk.II", status = "broken down", toe = 2),
                          side = "commonwealth", place = "field") {
  if (nrow(vehicles) == 0) return(mutate(vehicles, kind = character(), owner = character(), roll = integer(), dice = numeric()))
  out <- vehicles |>
    mutate(
      kind = repair_kind(.data$model),
      owner = repair_owner(.data$status, .data$nation, .env$side),
      key = repair_key(.data$status, .data$nation, .data$model, .env$side, .env$place),
      dice = if_else(.data$status == "destroyed", .data$toe, 1)
    )
  out |>
    mutate(roll = match(.data$key, unique(.data$key))) |>
    select(-"key")
}

repair_site <- function(state, hex, side) {
  kinds <- state$works$kind[state$works$hex == hex & state$works$side == side]
  tobruk <- hex_id(unlist(locations$hex[locations$place == "Tobruk"]))
  held <- !any(state$units$active & state$units$side != side & state$units$hex %in% tobruk)
  if ("major repair facility" %in% kinds) "major" else repair_place(hex, "temporary repair facility" %in% kinds, held)
}

repair_owner <- function(status, nation, side) {
  case_when(status == "captured" ~ "captured", side == "commonwealth" ~ "all", .default = nation)
}

# 22.14, 22.23 to 22.25, 22.34: the vehicles that share one die.
repair_key <- function(status, nation, model, side, place) {
  owner <- repair_owner(status, nation, side)
  kind <- repair_kind(model)
  case_when(
    status == "destroyed" ~ paste(owner, model, "destroyed"),
    place == "field" & kind != "tank" ~ paste(owner, kind),
    .default = paste(owner, model)
  )
}

repair_rolled <- function(state, hex, vehicles, side, place) {
  keys <- repair_key(vehicles$status, vehicles$nation, vehicles$model, side, place)
  get_mark(state, paste(hex, side, keys), "repair rolled") > 0
}

mark_repair <- function(state, hex, vehicles, side, place) {
  keys <- unique(repair_key(vehicles$status, vehicles$nation, vehicles$model, side, place))
  set_mark(state, paste(hex, side, keys), "repair rolled", 1, "stage")
}

repair_kind <- function(model) {
  case_when(str_detect(model, " truck$") ~ "truck", model %in% weapons$weapon ~ "tank", .default = "recce")
}

#' @rdname repair_place
#' @export
field_truck_repair <- function(roll = roll_d6(), light = 1, medium = 0, heavy = 0) {
  out <- tibble(light = 0, medium = 0, heavy = 0)
  if (roll > 2) return(out)
  if (roll == 1 && heavy >= 1 && light + medium < 2) return(mutate(out, heavy = 1))
  left <- if (roll == 1) 2 else 1
  out$medium <- min(medium, left)
  out$light <- min(light, left - out$medium)
  out
}

#' @rdname repair_place
#' @export
repair_attempts <- function(kind = "tank", status = "broken down", place = "field", toe = 1, stores = Inf, fuel = Inf, logistics = TRUE) {
  each <- repair_cost(kind, if (status == "destroyed") "destroyed" else "broken down", place, 1)
  if (!logistics) return(toe)
  limit <- c(if (each$stores > 0) floor_safe(stores / each$stores), if (each$fuel > 0) floor_safe(fuel / each$fuel), toe)
  max(0, min(limit))
}

#' @rdname repair_place
#' @export
repaired_as <- function(model = "Matilda Mk.II") if_else(repair_kind(model) == "truck", "truck points", "replacement points without training")

#' Tank delivery squadrons
#'
#' The three squadrons of the Desert Tank Delivery Organization, which is a name
#' and no headquarters (22.6, 22.61), and the one German mobile squad that works
#' the same way for German tanks only (22.7). `tank_delivery_squadron()` lists
#' their values: no combat ratings and no stacking points, 25 capability points as
#' vehicles (22.63), three tank points in reserve (22.64), three more in tow at 20
#' capability points (22.65) and a return eight game-turns after elimination
#' (22.63). `squadron_may_repair()` applies the limits: a squadron repairs only
#' the tanks of its own side and never junks one (22.62), not in a game-turn in
#' which it tows (22.65) and not in the stage after it exceeded its allowance
#' (22.66), when it may still tow. `squadron_eliminated()` is the test of 22.63: a
#' squadron alone in a hex in the zone of control of an enemy combat unit is
#' removed, and it never goes there by choice.
#'
#' @param nation Nation of the squadron.
#' @param tank_nation Nation of the tank.
#' @param captured Whether the tank was captured from the enemy.
#' @param towed Whether the squadron towed this game-turn.
#' @param overextended Whether it exceeded its allowance in the stage before.
#' @param alone Whether it is alone in its hex.
#' @param enemy_zoc Whether the hex is in the zone of control of an enemy combat unit.
#'
#' @returns A tibble or a logical.
#' @family repair and construction
#' @export
#' @examples
#' tank_delivery_squadron()
#' squadron_may_repair("German", "Italian")
#' squadron_eliminated(alone = TRUE, enemy_zoc = TRUE)
tank_delivery_squadron <- function() {
  tibble(nation = c("Commonwealth", "German"), units = c(3, 1), cpa = 25, stacking = 0, reserve_toe = 3, tow_toe = 3, tow_cp = 20,
         field_roll = -1, destroyed_repaired_on = 1, junks = FALSE, return_turns = 8)
}

#' @rdname tank_delivery_squadron
#' @export
squadron_may_repair <- function(nation = "Commonwealth", tank_nation = "Commonwealth", captured = FALSE, towed = FALSE, overextended = FALSE) {
  nation == tank_nation & !captured & !towed & !overextended
}

#' @rdname tank_delivery_squadron
#' @export
squadron_eliminated <- function(alone = TRUE, enemy_zoc = TRUE) alone && enemy_zoc

#' Engineers
#'
#' Engineers build, repair and work with minefields (23.0, 23.2). `engineer_kind()`
#' sorts a unit into the kinds that the construction rules use: engineer battalion,
#' which an infantry battalion with engineer capability on its unit sheet also is,
#' engineer company, headquarters with engineer capability, marked E on the counter
#' and otherwise ordinary headquarters (23.1, 23.14), the two New Zealand railroad
#' construction companies, which count as engineer companies for railroad work only
#' (23.13, 24.61), and the South African road construction unit, which works on
#' roads only (23.13). `engineer_abilities()` lists what each kind may do (23.23,
#' 23.25, 24.31, 24.72 with errata, 24.82); nobody builds or destroys bridges or
#' alters an escarpment (23.26). `engineer_strength()` applies 23.11 as corrected:
#' engineers are no combat units and have no zone of control, their strength in
#' parentheses counts only when no friendly combat unit is in the hex.
#' `engineer_may_enter()` applies the other half of 23.11: engineers enter an
#' enemy-controlled hex only where friendly units are. Eliminated engineer
#' units may be rebuilt on the conversion chart 20.3 (23.12): `engineer_rebuild_ok()`
#' is `TRUE` for units in play and for eliminated ones alike.
#'
#' @param category Unit category.
#' @param stacking Stacking points.
#' @param headquarters Whether the unit is a headquarters.
#' @param engineering Whether the unit has engineer capability.
#' @param name Unit name.
#' @param kind A kind from `engineer_kind()`.
#' @param nation Nation.
#' @param defence Defensive close assault points in parentheses.
#' @param with_combat_unit Whether a friendly combat unit is in the hex.
#' @param enemy_zoc Whether the hex is enemy-controlled.
#' @param friendly_units Whether friendly units are in the hex.
#' @param eliminated Whether the unit was eliminated.
#'
#' @returns `engineer_kind()` a character vector, `engineer_abilities()` a tibble,
#'   `engineer_strength()` a number, the others logicals.
#' @family repair and construction
#' @export
#' @examples
#' engineer_kind(c("engineer", "construction", "headquarters"), c(1, 0, 3),
#'   c(FALSE, FALSE, TRUE), c(TRUE, FALSE, TRUE), c("RE", "10th NZ RR Construction Coy", "HQ"))
#' engineer_abilities("engineer company")
#' engineer_strength(defence = 1, with_combat_unit = TRUE)
#' engineer_may_enter(enemy_zoc = TRUE, friendly_units = FALSE)
#' engineer_rebuild_ok(eliminated = TRUE)
engineer_kind <- function(category = "engineer", stacking = 1, headquarters = FALSE, engineering = category == "engineer", name = "") {
  case_when(
    headquarters & engineering ~ "engineer hq",
    category == "construction" & str_detect(name, "(?i)road") & !str_detect(name, "(?i)RR|rail") ~ "road construction",
    category == "construction" ~ "railroad",
    category == "engineer" & stacking < 1 ~ "engineer company",
    category == "engineer" | category == "infantry" & engineering ~ "engineer battalion",
    category %in% c("infantry", "sgsu") ~ category,
    .default = "other"
  )
}

#' @rdname engineer_kind
#' @export
engineer_abilities <- function(kind = NULL, nation = "Commonwealth") {
  allied <- nation == "Commonwealth"
  out <- tribble(
    ~kind, ~minefields, ~fortifications, ~build_railroad, ~repair_railroad, ~roads, ~airfields, ~landing_strips, ~repair_facilities, ~pipelines_and_ports, ~bridges,
    "engineer battalion", TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE,
    "engineer company", TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, FALSE,
    "engineer hq", allied, TRUE, FALSE, allied, TRUE, allied, allied, TRUE, allied, FALSE,
    "railroad", FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE,
    "road construction", FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE,
    "sgsu", FALSE, FALSE, FALSE, FALSE, FALSE, allied, TRUE, FALSE, FALSE, FALSE
  )
  if (is.null(kind)) out else filter(out, .data$kind %in% .env$kind)
}

#' @rdname engineer_kind
#' @export
engineer_strength <- function(defence = 1, with_combat_unit = FALSE) if (with_combat_unit) 0 else defence

#' @rdname engineer_kind
#' @export
engineer_may_enter <- function(enemy_zoc = FALSE, friendly_units = FALSE) !enemy_zoc || friendly_units

#' @rdname engineer_kind
#' @export
engineer_rebuild_ok <- function(eliminated = TRUE) TRUE

#' Fortification levels
#'
#' Every major city is a fortification (25.0): level 2, Cairo and Alexandria level
#' 3, a village none (25.1, 25.12). Counters build levels 1 and 2 (24.41, 25.13).
#' `fortification_level()` gives the level in force after damage, never below zero
#' (25.16); level zero only makes the rebuilding easier. `fortification_reduced_by()`
#' tells what lowers a level: air bombardment and barrage and nothing else, and no
#' player removes his own (24.47, 25.14). `fortification_effects()` lists what a
#' level does: the column shifts of the terrain chart for the defender (25.11,
#' 25.2, 25.22), nothing for movement or breakdown (25.21), immunity from pins and
#' from bombing at level 3 (25.23, 25.24).
#'
#' @param place Place in the hex.
#' @param name Name of the place.
#' @param built Levels built with counters.
#' @param lost Levels lost to bombing or barrage.
#' @param cause `"air bombardment"`, `"barrage"`, `"close assault"`,
#'   `"anti-armor"` or `"owner"`.
#' @param level Fortification level.
#'
#' @returns A number, a logical or a tibble.
#' @family repair and construction
#' @export
#' @examples
#' fortification_level("major city", "Cairo", lost = 1)
#' fortification_reduced_by("close assault")
#' fortification_effects(3)
fortification_level <- function(place = NA, name = NA, built = 0, lost = 0) {
  top <- if (place %in% "major city") max_fortification(place, name) else min(built, 2)
  max(0, top - lost)
}

#' @rdname fortification_level
#' @export
fortification_reduced_by <- function(cause = "barrage") cause %in% c("air bombardment", "barrage")

#' @rdname fortification_level
#' @export
fortification_effects <- function(level = 1) {
  row <- sandfront::terrain[match(paste("fortification level", min(max(level, 1), 3)), sandfront::terrain$terrain), ]
  tibble(level = level, barrage_shift = if (level < 1) 0 else row$barrage_shift, anti_armor_shift = if (level < 1) 0 else row$anti_armor_shift,
         close_assault_shift = if (level < 1) 0 else row$close_assault_shift, movement_cp = 0, breakdown = 0,
         ignores_pins = level >= 3, bombable = level < 3)
}

#' Minefields
#'
#' Minefields are obstacles that cost capability points and seldom men (26.0).
#' They are real or dummy, with the same face until an enemy enters (26.1, 26.11,
#' 24.31), and friendly, with known paths, or enemy (26.12).
#' `minefield_entry_cp()` gives the points added to the terrain of the hex (26.22):
#' one on foot and four for vehicles in a friendly field, four on foot and the whole
#' allowance for vehicles in an enemy field (26.21), so that an artillery unit pays
#' 15, and with engineers the cost of ruling F36 (23.21, 26.24). A dummy costs the
#' same as a real field (26.23). `minefield_revealed()` tells when the owner turns
#' the counter (26.15) and `dummy_minefield_removed()` when a dummy leaves the map:
#' at the end of the movement segment in which an enemy paid to enter it, so that
#' later units of that segment still pay (26.14, 26.23, 24.38); under ruling F125 B
#' the segment meant is the last one of the movement and combat phase (26.23).
#' `minefield_cleared()` applies 23.22, 24.38 and 26.13: an engineer unit or
#' headquarters that starts the stage in a real field, friendly or enemy, spends no
#' capability points and is still there at the end removes it; chart 24.18 gives
#' the same to a tank battalion with six points of Scorpions.
#' `minefield_combat_shift()` is the column the defender gains in anti-armor fire
#' and close assault when either side stands in a field that is the enemy's, and
#' never in a barrage (26.26). The effects in play are in sections 6, 14 and 15
#' (24.37).
#'
#' @param motorized Whether the unit moves as vehicles.
#' @param field `"friendly"` or `"enemy"`.
#' @param engineers Whether engineers go along.
#' @param cpa Capability point allowance.
#' @param entered_by_enemy Whether an enemy unit entered the hex.
#' @param dummy Whether the field is a dummy.
#' @param segment_over Whether the movement segment has ended.
#' @param engineer Whether an engineer unit or engineer headquarters is in the hex.
#' @param scorpions Strength points of Scorpion tanks in a tank battalion there.
#' @param cp_spent Capability points the clearing unit spent in the stage.
#' @param stayed Whether it started and ended the stage in the hex.
#' @param combat `"anti-armor"`, `"close assault"` or `"barrage"`.
#' @param attacker_in_field,defender_in_field Whether a side stands in a minefield
#'   of its enemy.
#'
#' @returns Numbers or logicals.
#' @family repair and construction
#' @export
#' @examples
#' minefield_entry_cp(motorized = TRUE, field = "enemy", cpa = 15)
#' minefield_entry_cp(motorized = FALSE, field = "friendly")
#' minefield_revealed(entered_by_enemy = TRUE)
#' dummy_minefield_removed(entered_by_enemy = TRUE, segment_over = FALSE)
#' minefield_cleared(engineer = TRUE, cp_spent = 0)
#' minefield_combat_shift("close assault", attacker_in_field = TRUE)
minefield_entry_cp <- function(motorized = TRUE, field = c("enemy", "friendly"), engineers = FALSE, cpa = 20) {
  field <- arg_match(field)
  if (field == "friendly") return(if (engineers) 0 else if (motorized) 4 else 1)
  if (!engineers) return(if (motorized) cpa else 4)
  switch(ruling("F36"), A = 4, B = if (motorized) 6 else 3, C = if (motorized) 4 else 2)
}

#' @rdname minefield_entry_cp
#' @export
minefield_revealed <- function(entered_by_enemy = TRUE) entered_by_enemy

#' @rdname minefield_entry_cp
#' @export
dummy_minefield_removed <- function(entered_by_enemy = TRUE, segment_over = TRUE, dummy = TRUE) dummy && entered_by_enemy && segment_over

#' @rdname minefield_entry_cp
#' @export
minefield_cleared <- function(engineer = TRUE, cp_spent = 0, stayed = TRUE, scorpions = 0, dummy = FALSE) {
  !dummy && (engineer || scorpions >= 6) && cp_spent == 0 && stayed
}

#' @rdname minefield_entry_cp
#' @export
minefield_combat_shift <- function(combat = c("close assault", "anti-armor", "barrage"), attacker_in_field = FALSE, defender_in_field = FALSE) {
  combat <- arg_match(combat)
  if (combat == "barrage" || !(attacker_in_field || defender_in_field)) 0 else 1
}

#' Repair, squadrons and minefields in a game
#'
#' `repair_hex()` carries out the repair phase for one hex (22.0): it finds the
#' kind of repair with [repair_place()], refuses what 22.13, 22.21, 22.22, 22.32,
#' 22.34 and 22.37 forbid, makes one roll for each group of [repair_groups()] (22.14,
#' 22.23, 22.24, 22.25, 22.33, 22.43), charges the supplies of the points tried
#' before the dice in the logistics game (22.26, 22.35, 22.42) and returns what was
#' repaired as truck points or as replacement points that need no training (22.5).
#' A tank delivery squadron or the mobile squad in the hex helps when
#' [squadron_may_repair()] allows it (22.62, 22.66, 22.7). `squadron_tow()` tows up
#' to three tank points with a squadron for 20 capability points and bars its
#' repairs for the game-turn (22.65). `check_squadrons()` removes squadrons that
#' stand alone in an enemy zone of control, notes the game-turn of their return and
#' marks those that exceeded their allowance (22.63, 22.66); `return_squadron()`
#' brings one back. `clear_minefields()` removes real minefields in which engineers
#' stood the whole stage without spending capability points (23.22, 24.38, 26.13).
#' `enter_minefield()` is called when a unit has moved into an enemy minefield: the
#' field shows its type (26.15), a dummy is marked for removal (26.23) and vehicles
#' without engineers roll for losses (26.25). `remove_dummy_minefields()` takes the
#' revealed dummies off under ruling F125: with A at the end of the movement segment
#' (26.14), with B not before the movement and combat phase in which the dummy was
#' entered is over (26.23), so that units entering it in a later movement segment of
#' that phase still pay. [advance()] calls it when a movement segment ends; with B a
#' dummy revealed in the phase the game stands in is kept by that call, and goes at
#' the first call after the phase, or at once with `phase_over = TRUE`.
#'
#' `clear_minefields()` and the construction clock read the capability points that
#' units spent in the stage, so they are called in the last step before the stage
#' ends.
#'
#' @inheritSection game_actions Units out of play
#' @param state A game.
#' @param hex Hex.
#' @param side Side that repairs.
#' @param attempts Named numbers: points to try for a model, all that the supplies
#'   allow if left out.
#' @param rolls Dice, one for each roll of [repair_groups()] in order and one for
#'   each destroyed tank point; for `enter_minefield()` one for each unit at risk.
#' @param unit Unit number or name.
#' @param model Vehicle model.
#' @param path Hexes.
#' @param toe Points.
#' @param engineers Whether an engineer battalion or a Commonwealth engineer
#'   headquarters goes along.
#' @param phase_over Whether the movement and combat phase has ended, so that under
#'   ruling F125 B the dummies revealed in it go as well.
#'
#' @returns A game.
#' @family repair and construction
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("1 Test", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 4))
#' game$vehicles <- tibble::tibble(hex = "C2003", nation = "Commonwealth", model = "Matilda Mk.II",
#'   status = "broken down", toe = 4, towed_stage = FALSE, towed_phase = FALSE)
#' repair_hex(game, "C2003", rolls = 1)$vehicles
#' # A tank delivery squadron tows two of the four points (22.65)
#' recovery <- game_new(example_map(), turn = 10, strict = FALSE) |>
#'   add_custom_unit("1 TDS", "Commonwealth", "C2003", strength_of()[0, ], "tank recovery", 0)
#' recovery$vehicles <- game$vehicles
#' towed <- squadron_tow(recovery, "1 TDS", "Matilda Mk.II", c("C2004", "C2005"), toe = 2)
#' towed$vehicles
#' game_log(towed)
#' # Alone in an enemy zone of control the squadron is removed for eight game-turns (22.63)
#' caught <- recovery |>
#'   add_custom_unit("Panzer", "German", "C2004", strength_of("Pz III H", 12), stacking = 2) |>
#'   check_squadrons()
#' game_log(caught)
#' caught$clock$turn <- 18
#' return_squadron(caught, "1 TDS", "C2002") |>
#'   game_log(1)
#' # A German tank company in a Commonwealth minefield (26.15, 26.25)
#' mined <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Panzer", "German", "C2004", strength_of("Pz III H", 5))
#' mined$works <- tibble::tibble(hex = "C2004", kind = "minefield", level = 1, max_level = 1,
#'   side = "commonwealth")
#' enter_minefield(mined, "Panzer", rolls = 5) |>
#'   game_log()
#' # Engineers that spend the stage in the field remove it (26.13)
#' mined |>
#'   add_custom_unit("Pioniere", "German", "C2004", strength_of("Pz I", 1), category = "engineer") |>
#'   clear_minefields() |>
#'   game_log()
#' # A dummy is built, shows itself to the enemy and goes when the movement segment ends
#' dummy <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("RE", "Commonwealth", "C2004", strength_of("Matilda Mk.II", 1),
#'                   category = "engineer") |>
#'   begin_construction("dummy minefield", "RE") |>
#'   progress_construction() |>
#'   edit_unit("RE", hex = "C2003") |>
#'   add_custom_unit("Panzer", "German", "C2004", strength_of("Pz III H", 5))
#' shown <- enter_minefield(dummy, "Panzer")
#' gone <- remove_dummy_minefields(shown)
#' game_log(gone, 2)
#' nrow(gone$works)
repair_hex <- function(state, hex, side = "commonwealth", attempts = NULL, rolls = NULL) {
  local_rulings(state)
  require_step(state, "maintenance", side)
  hex <- hex_id(hex)
  rows <- which(state$vehicles$hex == hex & state$vehicles$status %in% c("broken down", "captured", "destroyed") &
                  held_by(state$vehicles) == side)
  require_rule(length(rows) > 0, "22.11", paste("There is nothing to repair in", hex))
  spot <- state$map$hexes[match(hex, state$map$hexes$hex), ]
  city <- spot$place %in% "major city"
  place <- repair_site(state, hex, side)
  rows <- rows[!repair_rolled(state, hex, state$vehicles[rows, ], side, place)]
  require_rule(length(rows) > 0, "22.25", paste("Every type of vehicle in", hex, "has had its die in this repair phase."))
  hostile <- hex %in% controlled_hexes(state, other_side(side))
  weather <- weather_at(state$weather, hex, spot$terrain %|NA|% "clear")
  lost <- if (city) max(0, max_fortification(spot$place, spot$name) - fort_level(state, hex)) else get_mark(state, hex, "facility hit")
  here <- filter(state$units, .data$active, .data$hex == .env$hex, .data$side == .env$side)
  squads <- filter(here, .data$category == "tank recovery")
  helping <- squads[get_mark(state, squads$unit_id, "towed") == 0 & get_mark(state, squads$unit_id, "no repairs") != repair_stage_index(state), ]
  groups <- repair_groups(state$vehicles[rows, c("nation", "model", "status", "toe")], side, place) |> mutate(row = rows)
  if (place == "field") {
    require_rule(nrow(here) > 0, "22.22", paste("Field repair in", hex, "needs a friendly unit in the hex."))
    require_rule(!hostile, "22.13", paste(hex, "is enemy-controlled."))
    require_rule(weather_effects(weather)$field_repair, "22.13", paste("No field repair in a", weather))
  } else {
    dismantling <- any(state$projects$project == "dismantle repair facility" & state$projects$hex == hex)
    require_rule(place == "major" || !dismantling, "24.88", "A facility that is being dismantled repairs nothing.")
    require_rule(place == "major" || !facility_state(city, lost)$neutralized, "22.34", "The facility is neutralized this stage.")
    require_rule(facility_repair_ok(place, city, hostile, weather, FALSE, lost), if (hostile) "22.37" else "22.36", paste("The facility in", hex, "cannot work now."))
  }
  dice <- rolls
  next_die <- function(n = 1) {
    if (length(dice) < n) dice <<- c(dice, roll_d6(n - length(dice)))
    out <- dice[seq_len(n)]
    dice <<- dice[-seq_len(n)]
    out
  }
  repaired <- rep(0, nrow(groups))
  attempted <- rep(FALSE, nrow(groups))
  junked <- rep(0, nrow(groups))
  for (g in unique(groups$roll)) {
    members <- which(groups$roll == g)
    first <- groups[members[1], ]
    owner <- state$vehicles$nation[first$row]
    squad <- nrow(helping) > 0 && first$kind == "tank" &&
      any(squadron_may_repair(helping$nation, owner, first$status == "captured"))
    usable <- !state$vehicles$towed_phase[groups$row[members]] &
      !(state$vehicles$towed_stage[groups$row[members]] & !repair_allowed(place, FALSE, "normal", FALSE, TRUE, city))
    if (first$status == "destroyed" && place == "field" && !squad) next
    members <- members[usable]
    if (length(members) == 0) next
    wanted <- map_dbl(members, \(i) min(groups$toe[i], if (groups$model[i] %in% names(attempts)) attempts[[groups$model[i]]] else Inf))
    have <- if (state$options$logistics) usable_stock(state, hex, side) else tibble(stores = Inf, fuel = Inf)
    tried <- wanted
    status <- if (first$status == "destroyed") "destroyed" else "broken down"
    for (k in seq_along(members)) {
      tried[k] <- repair_attempts(first$kind, status, place, wanted[k], have$stores, have$fuel, state$options$logistics)
      bill <- repair_cost(first$kind, status, place, tried[k])
      have$stores <- have$stores - bill$stores
      have$fuel <- have$fuel - bill$fuel
      if (state$options$logistics && bill$stores + bill$fuel > 0) {
        state <- take_supplies(state, hex, side, stores = bill$stores, fuel = bill$fuel,
                               case = if (status == "destroyed") "22.42" else if (place == "field") "22.26" else "22.35")
      }
    }
    if (sum(tried) == 0) next
    state <- mark_repair(state, hex, first, side, place)
    attempted[members[tried > 0]] <- TRUE
    if (status == "destroyed") {
      for (k in which(tried > 0)) {
        result <- repair("tank", "destroyed", place, tried[k], next_die(tried[k]), squad, controller = side, owner = owner)
        repaired[members[k]] <- result$repaired
        junked[members[k]] <- if (squad && place == "field") 0 else result$junked
      }
    } else if (place == "field" && first$kind == "truck") {
      held <- map_dbl(c("light", "medium", "heavy"), \(type) sum(tried[groups$model[members] == paste(type, "truck")]))
      fixed <- field_truck_repair(next_die(), held[1], held[2], held[3])
      for (k in seq_along(members)) {
        type <- str_remove(groups$model[members[k]], " truck$")
        repaired[members[k]] <- min(tried[k], fixed[[type]])
        fixed[[type]] <- fixed[[type]] - repaired[members[k]]
      }
    } else if (place == "field" && first$kind == "recce") {
      k <- which(tried > 0)[1]
      repaired[members[k]] <- repair("recce", "broken down", "field", tried[k], next_die())$repaired
    } else {
      die <- next_die()
      for (k in which(tried > 0)) {
        repaired[members[k]] <- repair(first$kind, "broken down", place, tried[k], die, squad, city_levels_lost = if (city) min(lost, 3) else 0)$repaired
      }
    }
  }
  wrecked <- wrecked_trucks(state, hex, side)
  for (i in seq_len(nrow(groups))) {
    row <- groups$row[i]
    state$vehicles$toe[row] <- state$vehicles$toe[row] - repaired[i] - junked[i]
    state <- note(state, if (groups$status[i] == "destroyed") "22.43" else "22.8", repaired[i], " ", groups$model[i], " repaired in ", hex,
                  if (junked[i] > 0) paste0(", ", junked[i], " junked") else "")
    share <- if (groups$kind[i] == "truck" && wrecked > 0) (repaired[i] + junked[i]) / wrecked else 0
    if (attempted[i] && repaired[i] == 0 && groups$status[i] != "destroyed" && place == "field") state <- set_mark(state, paste(hex, groups$model[i]), "field repair failed", 1, "stage")
    if (repaired[i] == 0) next
    nation <- if (groups$status[i] == "captured") c(commonwealth = "Commonwealth", axis = "German")[[side]] else state$vehicles$nation[row]
    label <- paste("repaired", groups$model[i], nrow(state$log))
    if (groups$kind[i] == "truck") {
      points <- as.numeric(c("light", "medium", "heavy") == str_remove(groups$model[i], " truck$")) * repaired[i]
      state <- add_custom_unit(state, label, nation, hex, category = "truck", trucks = points)
      state <- unload_wreck(state, hex, side, share, tail(state$units$unit_id, 1))
      wrecked <- wrecked - repaired[i] - junked[i]
    } else {
      made <- state$vehicles$nation[row]
      known <- groups$model[i] %in% c(weapons$weapon, unit_types$id_code[unit_types$nation == made])
      table <- if (known) strength_of(groups$model[i], repaired[i], made) else {
        bind_rows(strength_of()[0, ], tibble(model = groups$model[i], class = "recce", toe = repaired[i], cpa = 20))
      }
      state <- add_custom_unit(state, label, nation, hex, table, "replacement", 0)
      state <- set_units(state, tail(state$units$unit_id, 1), training = 99)
      state <- set_mark(state, tail(state$units$unit_id, 1), "repaired", repair_stage_index(state), until = "game")
    }
    state <- note(state, "22.5", repaired[i], " ", groups$model[i], " return as ", repaired_as(groups$model[i]))
  }
  state$vehicles <- filter(state$vehicles, .data$toe > 0)
  state
}

repair_stage_index <- function(state) 3 * state$clock$turn + as.numeric(current_step(state)$stage)

#' @rdname repair_hex
#' @export
squadron_tow <- function(state, unit, model, path, toe = NULL) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  require_step(state, "towing", me$side)
  require_rule(me$category == "tank recovery", "22.65", paste(me$name, "is no tank delivery squadron."))
  require_own_counter(state, me$unit_id)
  path <- full_path(me, path)
  row <- which(state$vehicles$hex == me$hex & state$vehicles$model == model & state$vehicles$status %in% c("broken down", "captured", "destroyed") &
                 held_by(state$vehicles) == me$side)
  require_rule(length(row) > 0, "22.65", paste("There is no", model, "to tow in", me$hex))
  row <- row[1]
  limits <- tank_delivery_squadron()[1, ]
  toe <- toe %||% min(limits$tow_toe, state$vehicles$toe[row])
  require_rule(toe <= limits$tow_toe - get_mark(state, me$unit_id, "towed") && toe <= state$vehicles$toe[row], "22.65",
               paste("A squadron tows at most", limits$tow_toe, "tank points."))
  hostile <- enemy_controlled(state, me$side)
  require_rule(!any(path[-1] %in% hostile), "22.63", paste(me$name, "may not enter an enemy zone of control."))
  cost <- path_cost(state$map, path, "truck", state$weather, minefields_for(state, me$side))
  require_rule(all(cost$allowed) && sum(cost$cp) <= limits$tow_cp, "22.65", paste("A squadron tows for at most", limits$tow_cp, "points."))
  require_tow(state, path, me$side)
  towed <- state$vehicles[row, ]
  state$vehicles$toe[row] <- towed$toe - toe
  state$vehicles <- filter(state$vehicles, .data$toe > 0)
  state <- drop_vehicles(state, tail(path, 1), towed$nation, towed$model, towed$status, toe, me$side)
  moved <- which(state$vehicles$hex == tail(path, 1) & state$vehicles$model == model & state$vehicles$status == towed$status)
  state$vehicles$towed_stage[moved] <- TRUE
  state$vehicles$towed_phase[moved] <- TRUE
  state |>
    set_units(me$unit_id, hex = tail(path, 1)) |>
    set_mark(me$unit_id, "towed", get_mark(state, me$unit_id, "towed") + toe, until = "turn") |>
    note("22.65", me$name, " tows ", toe, " ", model, " from ", path[1], " to ", tail(path, 1))
}

#' @rdname repair_hex
#' @export
check_squadrons <- function(state) {
  local_rulings(state)
  squads <- filter(state$units, .data$active, .data$category == "tank recovery", on_map(.data$hex))
  for (i in seq_len(nrow(squads))) {
    me <- squads[i, ]
    alone <- sum(state$units$active & state$units$hex == me$hex & state$units$side == me$side) == 1
    if (squadron_eliminated(alone, me$hex %in% controlled_hexes(state, other_side(me$side)))) {
      limits <- tank_delivery_squadron()
      state <- leave_play(state, me$unit_id) |>
        set_mark(me$unit_id, "returns", state$clock$turn + limits$return_turns[1], until = "game") |>
        note("22.63", me$name, " is eliminated alone in an enemy zone of control")
    } else if (me$cp_spent > tank_delivery_squadron()$cpa[1]) {
      state <- set_mark(state, me$unit_id, "no repairs", repair_stage_index(state) + 1, until = "game") |>
        note("22.66", me$name, " exceeded its allowance and repairs nothing next stage")
    }
  }
  state
}

#' @rdname repair_hex
#' @export
return_squadron <- function(state, unit, hex) {
  local_rulings(state)
  me <- unit_of(state, unit)
  due <- get_mark(state, me$unit_id, "returns", missing = NA)
  require_rule(!me$active && me$category == "tank recovery" && !is.na(due), "22.63", paste(me$name, "is not an eliminated squadron."))
  require_rule(state$clock$turn >= due, "22.63", paste(me$name, "returns in game-turn", due))
  set_units(state, me$unit_id, active = TRUE, hex = hex_id(hex), cp_spent = 0) |>
    note("22.63", me$name, " returns in ", hex_id(hex))
}

#' @rdname repair_hex
#' @export
clear_minefields <- function(state) {
  local_rulings(state)
  require_step(state, c("patrol", "stage end"))
  fields <- which(state$works$kind == "minefield")
  gone <- integer()
  for (row in fields) {
    hex <- state$works$hex[row]
    here <- filter(state$units, .data$active, .data$hex == .env$hex)
    scorpions <- map_dbl(here$unit_id, \(id) sum(strength_in(state, id)$toe[strength_in(state, id)$model == "Scorpion"]))
    sappers <- here$category == "engineer" | here$engineering
    dummy <- get_mark(state, hex, "dummy minefield") == 1
    able <- pmap_lgl_safe(list(sappers, scorpions, here$cp_spent), \(e, s, cp) minefield_cleared(e, cp, TRUE, s, dummy))
    if (any(able %in% TRUE)) {
      gone <- c(gone, row)
      state <- note(state, "26.13", here$name[which(able)[1]], " removes the minefield in ", hex)
    }
  }
  if (length(gone) > 0) state$works <- state$works[-gone, ]
  state
}

#' @rdname repair_hex
#' @export
enter_minefield <- function(state, unit, engineers = FALSE, rolls = NULL) {
  local_rulings(state)
  me <- unit_of(state, unit)
  if (ruling("F125") == "B") state <- remove_dummy_minefields(state)
  require_rule(mine_at(state, me$hex, me$side) == "enemy", "26.25", paste(me$name, "is in no enemy minefield."))
  if (get_mark(state, me$hex, "dummy minefield") == 1) {
    # F125 B: the mark carries the phase of the reveal and outlives the stage, so that the removal can wait for the end of that phase.
    late <- ruling("F125") == "B"
    return(set_mark(state, me$hex, "dummy revealed", if (late) movement_phase_number(state) else 1, until = if (late) "game" else "stage") |>
             note("26.23", "the minefield in ", me$hex, " is a dummy; it goes at the end of the ", if (late) "movement and combat phase" else "movement segment"))
  }
  state <- note(state, "26.15", "the minefield in ", me$hex, " is real")
  if (engineers) return(state)
  parts <- state$units[match(with_attached(state, me$unit_id), state$units$unit_id), ]
  vehicles <- map_lgl(parts$unit_id, \(id) any(strength_in(state, id)$class %in% c("tank", "recce") & strength_in(state, id)$toe > 0) || unit_mover(state, id) != "foot")
  risk <- parts[(parts$category == "truck" | (parts$stacking <= 1 & vehicles)) & parts$active, ]
  dice <- rolls %||% roll_d6(nrow(risk))
  require_rule(length(dice) >= nrow(risk), "26.25", paste("One die is needed for each of", nrow(risk), "units."))
  for (i in seq_len(nrow(risk))) {
    if (minefield_losses(dice[i]) == 0) next
    state <- if (risk$category[i] == "truck") lose_trucks(state, risk$unit_id[i], 1) else lose_points(state, risk$unit_id[i], 1)
    state <- note(state, "26.25", risk$name[i], " loses a point in the minefield, roll ", dice[i])
  }
  state
}

#' @rdname repair_hex
#' @export
remove_dummy_minefields <- function(state, phase_over = FALSE) {
  local_rulings(state)
  rows <- state$marks[state$marks$mark == "dummy revealed", ]
  # F125 B (26.23#3, 26.23#4): a dummy entered in the movement and combat phase the game stands in is not removed yet.
  phase <- movement_phase_number(state)
  if (ruling("F125") == "B" && !phase_over && phase > 0) rows <- rows[rows$value != phase, ]
  shown <- rows$subject
  if (length(shown) == 0) return(state)
  state$works <- filter(state$works, !(.data$kind == "minefield" & .data$hex %in% .env$shown))
  state$marks <- filter(state$marks, !(.data$subject %in% .env$shown & .data$mark %in% c("dummy revealed", "dummy minefield")))
  note(state, "26.14", "dummy minefields removed: ", paste(shown, collapse = ", "))
}

# The movement and combat phase the game stands in, as one number, and 0 outside such a phase.
movement_phase_number <- function(state) {
  now <- current_step(state)
  if (is.na(now$player) || !now$phase %in% "movement and combat") return(0)
  state$clock$turn * 100 + now$stage * 10 + match(now$player, c("A", "B"))
}
