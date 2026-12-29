#' Ship repair, coastal guns and the raid on Alexandria in a game
#'
#' `repair_ship()` counts a stage of repair for a damaged ship in Alexandria; the
#' sixth stage in a row gives back one gun rating point and the flak that goes with
#' it (30.13, 30.36, 30.37). `fire_at_ships()` lets artillery with a vulnerability
#' of six or more, or emplaced guns, fire at ships in its own hex: the raw barrage
#' points, halved unless emplaced, are read as bomb points on chart 41.5, and the
#' guns fire at nothing else that stage (30.31, 30.35). The San Giorgio, a ship of
#' type `"SG"` that never moves, fires its gun rating at Commonwealth ships in its
#' hex or the next (30.17, 30.39). `plan_chariot_raid()` writes down the raid on
#' Alexandria (30.4, 30.41, 30.42) and `chariot_attack()` makes it seven stages
#' later, in the mission completion segment (30.43), or without the air game at the
#' end of the fleet phase, after the ships have gone out, with one die on chart 30.46
#' (30.44), once in a campaign game (30.45). The date of 30.41 binds the attempt,
#' so the raid may be written down before July 1941 for a stage in July; the Crusader
#' scenario has it too, from December (62.37). The two scenarios of El Alamein do not
#' have it (63.5), and no raid is written down whose seventh stage comes after the end
#' of the scenario (30.42). A ship on its way between the ports is
#' not worked on (30.18), and one worked on stays in port for the stage (30.37). Work
#' goes on in Valletta as in Alexandria, both being ports for recovery (30.18), and
#' stages in port after the first order count without another order. The
#' damage goes to the ships in Alexandria in the order given, or as `damage`
#' spreads it (chart 30.46).
#'
#' @inheritSection game_actions Units out of play
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F117 (inferred): Does 'from July 1941' in 30.41 bind the attempt of a chariot raid or its planning?
#'   Played, reading A: the attempt: the raid may take place from July 1941 and is planned six
#'   stages before (30.42). Reading B: the planning: no raid is planned before July 1941.
#' * F147 (ruling needed): May a chariot raid that was planned and not made in its seventh stage be planned
#'   again? Played, reading A: no: the raid is lost. Reading B: yes: only a raid that was
#'   attempted uses up the one attempt of the game (30.45#2).
#' @param state A game.
#' @param ship Name of a ship, or of the ships hit by the raid.
#' @param units Firing units, by number or name, or `"San Giorgio"`.
#' @param roll Two dice, 11 to 66; one die for the raid.
#' @param dice Damage dice of the raid.
#' @param damage Named damage points for each ship, as the Axis spreads them;
#'   in the order of `ship` if left out.
#' @param campaign Whether the campaign game is played.
#'
#' @returns A game.
#' @family ports and convoys
#' @export
#' @examples
#' game <- game_new(example_map(), turn = 45, strict = FALSE) |>
#'   add_ship("Queen Elizabeth", "BB", 6, 12) |>
#'   plan_chariot_raid()
#' game$marks
#' # The attack comes seven operations stages later: stage 2 of game-turn 47
#' game <- add_ship(game, "Valiant", "BB", 6, 12)
#' game$clock$turn <- 47
#' game$clock$step <- which(sequence_of_play()$stage == 2)[1]
#' raided <- chariot_attack(game, roll = 2, dice = c(3, 3, 1),
#'                          damage = c("Queen Elizabeth" = 3, Valiant = 3))
#' game_log(raided, 3)
#' raided$ships[, c("ship", "gun", "current", "hex")]
#' # A damaged ship is worked on in Alexandria, one stage at a time (30.37)
#' docked <- game_new(example_map(), strict = FALSE) |>
#'   add_ship("Ajax", "CA", 4, 8) |>
#'   hit_ship("Ajax", 2) |>
#'   repair_ship("Ajax")
#' game_log(docked)
#' # Coastal guns fire at a ship in their hex (30.35)
#' coast <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Battery", "Italian", "C2305", strength_of("105/28 Gun", 6, "Italian")) |>
#'   add_ship("Ajax", "CA", 4, 8, hex = "C2305")
#' fired <- fire_at_ships(coast, "Battery", "Ajax", roll = 66)
#' game_log(fired)
#' fired$ships[, c("ship", "gun", "current", "hex")]
plan_chariot_raid <- function(state, campaign = TRUE) {
  local_rulings(state)
  require_rule(campaign, "30.45", "The raid is made only in the campaign game.")
  due <- chariot_due(state)
  require_rule(chariot_plan_date(state, due$turn) >= date_turn(1941, 7, 1), "30.41", "The raid may be attempted from July 1941.")
  require_rule(!state$options$group %in% 4, "63.5", "The scenario does not use the Italian 10th Light Flotilla.")
  require_rule(scenario_allows(state, "flotilla", "axis", due$turn, due$stage), "62.37", "The scenario has no raid on Alexandria at that time.")
  require_rule(chariot_in_time(state), "30.42", "The scenario ends before the seventh operations stage from now.")
  require_rule(chariot_plan_open(state), "30.45", "The raid is made once in a game.")
  set_mark(state, "chariot raid", "planned", stage_index(state), "game") |>
    note("30.42", "the raid on Alexandria is planned for the seventh operations stage from now")
}

# 30.42: the raid takes place in the seventh operations stage after the one in which it is planned.
chariot_due <- function(state) list(turn = (stage_index(state) + 7 - 1) %/% 3 + 1, stage = (stage_index(state) + 7 - 1) %% 3 + 1)

chariot_in_time <- function(state) {
  due <- chariot_due(state)
  end <- state$options$end
  is.null(end) || stage_number(due$turn, due$stage) <= stage_number(end[1], end[2])
}

# 30.42, 30.45, F147: a raid that was planned and not made in its seventh stage is lost (played as A); under B
# it may be planned again, since only an attempt uses up the one raid of the game.
# 30.41, F117: "from July 1941" binds the attempt (A), so the raid is planned up to seven stages before; under B
# it binds the planning.
chariot_plan_date <- function(state, due) if (ruling("F117") == "B") state$clock$turn else due

chariot_plan_open <- function(state) {
  planned <- get_mark(state, "chariot raid", "planned")
  planned == 0 || (played_reading("F147") == "B" && get_mark(state, "chariot raid", "made") == 0 && stage_index(state) - planned > 7)
}

#' @rdname plan_chariot_raid
#' @export
chariot_attack <- function(state, ship = NULL, roll = roll_d6(), dice = roll_d6(3), damage = NULL) {
  local_rulings(state)
  require_step(state, if (state$options$air) "air missions" else "fleet")
  require_scenario(state, "flotilla", "axis")
  require_rule(state$clock$turn >= date_turn(1941, 7, 1), "30.41", "The raid may be attempted from July 1941.")
  spread <- damage
  planned <- get_mark(state, "chariot raid", "planned")
  require_rule(planned > 0 && get_mark(state, "chariot raid", "made") == 0, "30.45", "No raid is planned, or it was made.")
  require_rule(stage_index(state) - planned == 7, "30.42", "The raid takes place in the seventh operations stage after it was planned.")
  damage <- chariot_raid(roll, dice)
  state <- set_mark(state, "chariot raid", "made", 1, "game") |>
    set_mark("axis", "harbour struck", 1, "stage") |>
    note("30.44", "the raid on Alexandria, roll ", roll, ": ", damage, " damage points")
  if (!is.null(spread)) {
    at <- match(names(spread), state$ships$ship)
    require_rule(!anyNA(at) && all(state$ships$hex[at] == "Alexandria") && !anyDuplicated(names(spread)), "30.41", "The raid damages ships in Alexandria.")
    require_rule(all(spread >= 0) && sum(spread) <= damage && all(spread <= state$ships$current[at]), "30.44",
                 paste("The raid has", damage, "damage points to spread, and no ship takes more than its gun rating."))
    for (name in names(spread)) if (spread[[name]] > 0) state <- hit_ship(state, name, spread[[name]])
    return(state)
  }
  usual_spread(state, damage, ship)
}

# Damage points on the ships in Alexandria in turn, no ship taking more than its guns (30.46, 32.74).
usual_spread <- function(state, damage, ship = NULL) {
  names <- ship %||% state$ships$ship[state$ships$hex == "Alexandria"]
  for (name in names) {
    row <- match(name, state$ships$ship)
    if (damage <= 0 || is.na(row) || state$ships$hex[row] != "Alexandria") next
    part <- min(damage, state$ships$current[row])
    damage <- damage - part
    state <- hit_ship(state, name, part)
  }
  state
}

#' @rdname plan_chariot_raid
#' @export
repair_ship <- function(state, ship) {
  local_rulings(state)
  require_step(state, "fleet")
  row <- ship_row(state, ship)
  mine <- state$ships[row, ]
  require_rule(mine$hex %in% c("Alexandria", "Valletta"), "30.37", paste(ship, "is repaired in port."))
  require_rule(mine$current < mine$gun && mine$current > 0, "30.36", paste(ship, "needs no repair."))
  require_rule(get_mark(state, ship, "repaired now") == 0, "30.37", paste(ship, "was worked on this stage."))
  require_rule(get_mark(state, ship, "port change") < 2, "30.18", paste(ship, "is on its way between the ports this stage."))
  # 30.37: the stages count one after another while the ship lies in port; sail() takes them back.
  worked <- get_mark(state, ship, "worked on")
  done <- get_mark(state, ship, "repair stages") + if (worked > 0) max(1, stage_index(state) - worked) else 1
  state <- set_mark(state, ship, "repaired now", 1, "stage") |> set_mark(ship, "worked on", stage_index(state), "game")
  if (ship_repair(done) < 1) return(set_mark(state, ship, "repair stages", done, "game") |> note("30.37", ship, ": repair stage ", done, " of 6"))
  full <- get_mark(state, ship, "full flak", mine$aa)
  back <- min(ship_repair(done), mine$gun - mine$current)
  state$ships$current[row] <- mine$current + back
  if (mine$current + back > 0.5 * mine$gun) state <- set_mark(state, ship, "below half", 0, "game")
  state$ships$aa[row] <- round_half_up(full * (mine$current + back) / mine$gun)
  whole <- mine$current + back >= mine$gun
  if (whole) state <- set_mark(state, ship, "worked on", 0, "game")
  set_mark(state, ship, "repair stages", if (whole) 0 else done %% 6, "game") |>
    note("30.37", ship, " regains ", back, " gun rating points")
}

#' @rdname plan_chariot_raid
#' @export
fire_at_ships <- function(state, units, ship, roll = roll_d66()) {
  local_rulings(state)
  require_step(state, "barrage")
  row <- ship_row(state, ship)
  mark <- state$ships[row, ]
  if (identical(units, "San Giorgio")) {
    gun <- state$ships[ship_row(state, "San Giorgio"), ]
    require_rule(mark$type != "SG" && !gun$fired, "30.39", "The San Giorgio fires once a stage at Commonwealth ships.")
    near <- gun$hex == mark$hex || (on_map(gun$hex) && on_map(mark$hex) && hex_distance(gun$hex, mark$hex) == 1)
    require_rule(near, "30.17", "The San Giorgio fires into its own and adjacent hexes.")
    points <- gun$current
    state$ships$fired[ship_row(state, "San Giorgio")] <- TRUE
  } else {
    ids <- ids_in_play(state, units)
    crews <- state$units[match(ids, state$units$unit_id), ]
    require_rule(all(crews$hex == mark$hex) && all(crews$side == "axis") && all(crews$active), "30.35", "Guns fire at ships in their own hex.")
    require_rule(all(get_mark(state, ids, "fired at ships") == 0) && all(map_dbl(ids, \(id) fired_toe(state, id)) == 0), "30.35",
                 "Guns that fire at ships fire at nothing else that stage.")
    table <- filter(strength_in(state, ids), .data$toe > 0, coalesce(.data$barrage, 0) > 0)
    fixed <- is_emplaced(crews)[match(table$unit_id, crews$unit_id)]
    able <- coastal_fire_ok(table$vulnerability, if_else(fixed, 0, 15))
    require_rule(nrow(table) > 0 && all(able), "30.35", "Only guns with a vulnerability of six or more, or emplaced guns, fire at ships.")
    points <- sum(map_dbl(seq_len(nrow(table)), \(i) coastal_battery(table$toe[i] * table$barrage[i], coalesce(table$vulnerability[i], 0), fixed[i])))
    state <- set_mark(state, ids, "fired at ships", 1, "stage")
  }
  damage <- bombard("fleet", points, "bombs", 0, FALSE, roll)
  state <- note(state, "30.35", points, " points fire at ", ship, ", roll ", roll, ": ", damage, " damage")
  if (damage > 0) hit_ship(state, ship, min(damage, mark$current)) else state
}

#' Malta and the convoy lanes in a game
#'
#' `malta_raid()` commits the Axis to an availability level for the game-turn and
#' rolls on chart 44.42 (44.1, 44.2, 44.21 to 44.25, 44.4), which adds planes kept
#' in Italy and Sicily outside the game (44.22): one raid a game-turn (44.24), each
#' level no more often than chart 44.41 allows (44.23), level 1 standing for no
#' raid (44.25). The planes the table gives are recorded for each type: the share
#' of the planes in play that may fly, and the planes from outside the game, which
#' stand ready in Sicily as squadron `"Malta table <plane>"` for this raid only
#' and never take losses (44.22, 44.28). Planes from Africa join only up to those
#' numbers (44.26, 44.27) and planes based in Crete not at all (44.21), see [malta_from_africa()]; [fly_mission()] holds every
#' Axis flight of the raid to the table. `cancel_malta_raid()` calls the raid off after the roll;
#' the level stays used and no map planes may fly (44.29). Malta is never invaded
#' (44.0, 44.3). `designate_strategic()` sets squadrons aside for strategic missions
#' before the roll, for the whole game-turn (33.0, 41.0, 39.16): Malta, its defence
#' and the convoy lanes. A strict game asks for it, and a squadron set aside flies
#' no land support even if it never took off. `rebuild_air_facility()` rolls on chart 44.5 once a game-turn for
#' a field on Malta, up to its standard level and without supplies (44.12, 44.13),
#' from the date the scenario allows it ([scenario_rules()], 60.46, 61.34);
#' with `facility = "off-map"` the one roll for all Commonwealth off-map fields
#' is recorded (36.5). `move_on_malta()` shifts planes between the fields of Malta
#' without a flight, before missions are given (44.11, 44.15, 44.17).
#' `send_malta_flak()` turns a flak replacement point into flak points of a field,
#' one point a month and 48 at most on the island (44.18).
#' `reconnoitre_lane()` resolves the search of a convoy lane in the naval convoy
#' stage (42.5, 42.51 to 42.56, 42.55); with abstract supply a search that succeeds learns the
#' supply units, depots, motorization points and replacement points of the cargo, not its
#' tonnage (47.63),
#' and `bomb_convoy()` the attack on a convoy that was found (41.6, 41.64 to 41.68,
#' 41.7, 41.71, 41.73); the planes must reach the lane (41.61 to 41.63). Bombers,
#' fighters and flak suppression are sent to a lane after a convoy was located there
#' (41.65), and all bombers of a lane attack together, once a game-turn (41.66).
#'
#' @param state A game.
#' @param level Availability level 1 to 4.
#' @param based Named numbers of Axis planes in Italy and Sicily by type; those of
#'   the game when left out.
#' @param roll Dice: the sum of two for the Malta table, one die for building, two
#'   dice (11 to 66) for the lanes.
#' @param scenario Name of the scenario on chart 44.41; that of the game when left
#'   out.
#' @param facility Name of the field.
#' @param standard Standard level of the field.
#' @param squadron,with Squadrons.
#' @param to Field on Malta.
#' @param light,heavy Replacement points sent.
#' @param answer Size of convoy the Axis player names (42.53): `"small"`, `"medium"` or `"large"`; the smallest size allowed for the convoy if `NULL`.
#' @param lane Convoy lane, 1 to 6.
#'
#' @returns A game.
#' @family aircraft
#' @export
#' @examples
#' game <- game_new(example_map(), air = TRUE, strict = FALSE) |>
#'   malta_raid(3, c("S.M. 79 Sparviero" = 12), roll = 6)
#' game_log(game)
#' cancel_malta_raid(game) |>
#'   game_log(1)
#' # Two squadrons are kept for Malta and the lanes
#' game_new(example_map(), air = TRUE, strict = FALSE) |>
#'   add_planes("Ju. 88D", 12, "Sicily", "German", "KG 30") |>
#'   designate_strategic("KG 30") |>
#'   malta_raid(2, roll = 7) |>
#'   game_log(2)
#' # Fields and flak on Malta
#' malta <- game_new(example_map(), air = TRUE, strict = FALSE) |>
#'   add_planes("Hurricane Mk. I", 12, "Luqa", squadron = "261 Sqn")
#' malta$works <- tibble::tibble(hex = c("Luqa", "Hal Far"), kind = "airfield", level = c(3, 1),
#'   max_level = 6, side = "commonwealth")
#' malta <- malta |>
#'   rebuild_air_facility("Luqa", standard = 6, roll = 6) |>
#'   move_on_malta("261 Sqn", "Hal Far") |>
#'   send_malta_flak("Luqa", heavy = 1)
#' game_log(malta)
#' malta$works
#' malta$planes[, c("squadron", "base", "count")]
#' # A convoy in lane 2 is searched for, found and bombed
#' sea <- game_new(example_map(), turn = 20, air = TRUE, strict = FALSE) |>
#'   add_planes("167 Maryland", 4, "Luqa", squadron = "69 Sqn") |>
#'   add_planes("Wellington Mk. I", 12, "Luqa", squadron = "37 Sqn")
#' sea$convoys <- tibble::tibble(turn = 20, lane = 2, tons = 4000, ammunition = 100, fuel = 100,
#'   stores = 100, spotted = FALSE, lost_percent = 0, arrived = FALSE)
#' sea <- sea |>
#'   fly_mission("69 Sqn", "lane 2", "convoy reconnaissance", distance = 50) |>
#'   reconnoitre_lane("69 Sqn", lane = 2, roll = 11) |>
#'   fly_mission("37 Sqn", "lane 2", "bomb", configuration = 2, distance = 50) |>
#'   bomb_convoy("37 Sqn", lane = 2, roll = 66)
#' game_log(sea, 2)
#' sea$convoys[, c("turn", "lane", "tons", "spotted", "lost_percent")]
malta_raid <- function(state, level = 1, based = NULL, roll = roll_2d6(), scenario = NULL) {
  local_rulings(state)
  require_step(state, c("air planning", "malta raid"))
  scenario <- scenario %||% commitment_row(state)
  boxed <- filter(state$planes, .data$side == "axis", base_region(.data$base) %in% c("Sicily", "Italy"), .data$count > 0, !table_squadron(.data$squadron)) |>
    summarise(count = sum(.data$count), .by = "plane")
  boxed <- set_names(boxed$count, boxed$plane)
  if (state$options$strict) require_rule(all(based <= coalesce(boxed[names(based)], 0)), "44.25", "The table counts only planes that are based in Italy and Sicily.")
  based <- based %||% boxed
  require_scenario(state, "malta attack", "axis")
  require_rule(get_mark(state, "Malta", "raid level") == 0, "44.24", "The Axis raids Malta once a game-turn.")
  used <- get_mark(state, "Malta", paste("level", level, "used"))
  require_rule(used < malta_commitment(scenario, level), "44.23", paste("Level", level, "has been used", used, "game-turns."))
  planes <- malta_planes(level, based, roll)
  state <- set_mark(state, "Malta", "raid level", level, "turn") |>
    add_count("Malta", paste("level", level, "used"), 1, "game")
  for (i in seq_len(nrow(planes))) state <- set_mark(state, "Malta", paste("raid", planes$plane[i]), planes$in_play[i] + planes$outside[i], "turn")
  for (i in seq_len(nrow(planes))) state <- set_mark(state, "Malta", paste("raid in play", planes$plane[i]), planes$in_play[i], "turn")
  if (any(table_squadron(state$planes$squadron))) state$planes <- filter(state$planes, !table_squadron(.data$squadron))
  extra <- filter(planes, .data$outside > 0, .data$plane %in% aircraft$plane)
  if (nrow(extra) > 0) {
    state$planes <- bind_rows(state$planes, tibble(
      plane = extra$plane, side = "axis", nation = map_chr(extra$plane, \(p) plane_spec(p, 1)$nation), squadron = paste("Malta table", extra$plane),
      base = "Sicily", count = extra$outside, refitted = extra$outside, fuelled = extra$outside, armed = extra$outside, mission = NA_character_,
      target = NA_character_, configuration = 1, pilot = 0
    ))
  }
  note(state, "44.25", "Malta level ", level, ", roll ", roll, ": ", sum(planes$in_play), " planes in play and ", sum(planes$outside), " from outside the game")
}

# 44.41, 60.36: the row of the commitment chart for the scenario that is played.
commitment_row <- function(state) {
  rows <- c(
    "Graziani's Offensive" = "Graziani's Offensive (60.0)", "The Italian Campaign" = "Graziani's Offensive (60.0)",
    "The Race for Tobruk" = "Race for Tobruk (61.0)", "Operation Crusader" = "Crusader (62.0)",
    "The Last Chance" = "Last Chance (63.0; no Malta)", "The Long Retreat" = "Long Retreat (63.0)"
  )
  unname(rows[state$options$scenario]) %|NA|% "Campaign Game (64.0, either)"
}

#' @rdname malta_raid
#' @export
designate_strategic <- function(state, squadron) {
  local_rulings(state)
  require_step(state, "air planning")
  require_rule(get_mark(state, "Malta", "raid level") == 0, "33.0", "Both sides set their squadrons aside before the Axis rolls for Malta.")
  require_rule(!any(table_squadron(squadron)), "44.22", "The planes of the availability table fly only in the raid on Malta.")
  set_mark(state, squadron, "role", 2, "turn") |>
    note("41.0", paste(squadron, collapse = ", "), " set aside for strategic missions this game-turn")
}

#' @rdname malta_raid
#' @export
cancel_malta_raid <- function(state) {
  local_rulings(state)
  require_rule(get_mark(state, "Malta", "raid level") > 0, "44.29", "No raid was rolled for.")
  state$marks <- filter(state$marks, !(.data$subject == "Malta" & str_starts(.data$mark, "raid ") & .data$mark != "raid level"))
  if (any(table_squadron(state$planes$squadron))) state$planes <- filter(state$planes, !table_squadron(.data$squadron))
  set_mark(state, "Malta", "raid cancelled", 1, "turn") |> note("44.29", "the raid on Malta is called off; the level counts as used")
}

#' @rdname malta_raid
#' @export
rebuild_air_facility <- function(state, facility = "Luqa", standard = 6, roll = roll_d6()) {
  local_rulings(state)
  require_rule(get_mark(state, facility, "rebuilt") == 0, if (facility == "off-map") "36.5" else "44.13", paste(facility, "was rolled for this game-turn."))
  state <- set_mark(state, facility, "rebuilt", 1, "turn")
  if (facility == "off-map") {
    levels <- charts[["44.5"]]$levels_built_or_repaired[[roll]]
    return(set_mark(state, facility, "levels to build", levels, "turn") |> note("36.5", levels, " levels may be rebuilt at the Commonwealth off-map fields"))
  }
  require_scenario(state, "malta construction", "commonwealth")
  row <- which(state$works$hex == facility & state$works$kind %in% air_facilities)
  require_rule(length(row) == 1, "44.12", paste(facility, "is no air facility on Malta; none may be built."))
  after <- rebuild_malta(state$works$level[row], min(standard, state$works$max_level[row]), roll)
  state$works$level[row] <- after
  note(state, "44.13", facility, " is at level ", after, " (roll ", roll, ")")
}

#' @rdname malta_raid
#' @export
move_on_malta <- function(state, squadron, to) {
  local_rulings(state)
  rows <- planes_of(state, squadron)
  require_rule(all(base_region(state$planes$base[rows]) == "Malta") && base_region(to) == "Malta", "44.15", "Only between fields on Malta do planes move without a flight.")
  require_rule(get_mark(state, squadron, "role") == 0, "44.15", "Planes change fields before missions are given.")
  field <- facility_at(state, to)
  if (!is.null(field)) {
    there <- sum(state$planes$count[state$planes$base == to])
    require_rule(there + sum(state$planes$count[rows]) <= malta_plane_capacity(field$level), "44.14", paste(to, "handles", malta_plane_capacity(field$level), "planes."))
  }
  state$planes$base[rows] <- to
  note(state, "44.15", squadron, " moves to ", to)
}

#' @rdname malta_raid
#' @export
send_malta_flak <- function(state, facility = "Luqa", light = 0, heavy = 0) {
  local_rulings(state)
  date <- turn_date(state$clock$turn)
  month <- paste("flak sent", date$year, date$month)
  require_rule(get_mark(state, "Malta", month) == 0, "44.18", "One flak replacement point a month goes to Malta.")
  have <- get_mark(state, "Malta", "flak points")
  total <- malta_flak(have, light, heavy)
  state |>
    set_mark("Malta", month, 1, "game") |>
    set_mark("Malta", "flak points", total, "game") |>
    add_count(facility, "flak points", total - have, "game") |>
    note("44.18", total - have, " flak points go to ", facility, "; Malta has ", total)
}

lane_rows <- function(state, squadron, lane, missions) {
  rows <- flying_rows(state, squadron)
  rows[state$planes$target[rows] == paste("lane", lane) & state$planes$mission[rows] %in% missions]
}

#' @rdname malta_raid
#' @export
reconnoitre_lane <- function(state, squadron, lane = 2, roll = roll_d66(), answer = NULL) {
  local_rulings(state)
  require_step(state, "convoy resolution")
  rows <- lane_rows(state, squadron, lane, "convoy reconnaissance")
  require_rule(length(rows) > 0, "42.52", paste(paste(squadron, collapse = ", "), "has no planes searching lane", lane))
  planes <- sum(state$planes$count[rows])
  found <- reconnoitre_convoy(planes, roll)
  convoy <- which(state$convoys$turn == state$clock$turn & state$convoys$lane == lane)
  if (found) state$convoys$spotted[convoy] <- TRUE
  state <- set_mark(state, paste("lane", lane), "searched", as.numeric(found), "turn")
  size <- if (found && length(convoy) > 0 && !state$options$logistics) ": a convoy" else if (found && length(convoy) > 0) paste0(": a convoy, ", match.arg(answer, convoy_size_answers(sum(state$convoys$tons[convoy])))) else if (found) ": no convoy" else ""
  state <- note(state, "42.53", planes, " planes search lane ", lane, ", roll ", roll, if (found) " succeeds" else " fails", size)
  if (found && length(convoy) > 0 && !state$options$logistics) tell_abstract_cargo(state, lane) else state
}

# 47.63: with abstract supply a search that succeeds learns the totals of the cargo, not its tonnage
tell_abstract_cargo <- function(state, lane) {
  turn <- state$clock$turn
  held <- map_dbl(c("supply units", "depots", "motorization"), \(item) get_mark(state, convoy_key(turn, lane), item))
  pool <- shipping_columns(state$pool)
  pool <- pool[at_sea(pool, turn), ]
  pool <- pool[pool$lane %in% lane, ]
  kinds <- c("tanks", "infantry", "guns", "recce")
  points <- map_dbl(kinds, \(kind) sum(pool$points[str_detect(cargo_type_of(pool$nation, pool$item), paste0(kind, "$"))]))
  note(state, "47.63", "the convoy in lane ", lane, " carries ", held[1], " regular supply units, ", held[2], " depots, ", held[3], " motorization points and replacement points: ",
       paste(points, kinds, collapse = ", "))
}

#' @rdname malta_raid
#' @export
bomb_convoy <- function(state, squadron, lane = 2, roll = roll_d66(), with = NULL) {
  local_rulings(state)
  require_step(state, "convoy resolution")
  rows <- lane_rows(state, c(squadron, with), lane, "bomb")
  require_rule(length(rows) > 0, "41.62", paste("No bombers are over lane", lane))
  require_rule(all(state$planes$side[rows] == "commonwealth"), "41.62", "Only the Commonwealth bombs convoys.")
  require_passage(state, rows)
  convoy <- which(state$convoys$turn == state$clock$turn & state$convoys$lane == lane)
  require_rule(length(convoy) > 0 && all(state$convoys$spotted[convoy]), "41.64", paste("No convoy was located in lane", lane))
  require_rule(get_mark(state, paste("lane", lane), "bombed") == 0, "41.66", paste("The convoy in lane", lane, "was bombed; all bombers of a lane attack together."))
  state <- set_mark(state, paste("lane", lane), "bombed", 1, "turn")
  spec <- map2(state$planes$plane[rows], state$planes$configuration[rows], plane_spec) |> list_rbind()
  counts <- state$planes$count[rows]
  fish <- coalesce(as.numeric(spec$torpedo), 0) > 0
  loads <- counts * pmax(coalesce(as.numeric(spec$bombload), 0), coalesce(as.numeric(spec$torpedo), 0))
  points <- bomb_points(loads, FALSE, 0, sum(counts[fish]) / sum(counts))
  percent <- if (points > 0) bombard("axis convoy", points, "bombs", 0, FALSE, roll) else 0
  state$planes$armed[rows] <- 0
  state$convoys$lost_percent[convoy] <- pmin(100, state$convoys$lost_percent[convoy] + percent)
  note(state, "41.66", points, " bomb points on the convoy in lane ", lane, ", roll ", roll, ": ", percent, "% of each cargo is lost (41.67)")
}
