#' Patrols, dummy tanks and trains in a game
#'
#' `send_patrol()` sends points of units to look at a hex (16.0, 16.1, 16.2,
#' 16.3). Only the phasing side sends one. The points come from the units of 16.11,
#' in whole points and each unit named once (16.12), two from a hex (16.13)
#' and three to a hex (16.14) in a stage, from units with cohesion better than -8
#' (16.15) and outside storms (16.17), in a stage without anti-armor fire or close
#' assault by the player (16.21; ruling F59 B takes the outline of 48.0 in the
#' logistics game, where a barrage by the player bars them too) and not into a hex
#' that was barraged or bombed (16.21),
#' within five hexes along a path free of enemy units and of enemy zones of control
#' other than those of the target (16.22). A player may send as many patrols as
#' these limits leave (16.21). Each point costs ammunition and fuel in the
#' logistics game (16.16). Losses of the patrol are taken at once and captured
#' points become prisoners (16.31, 16.33), an infantry point with the truck that
#' carried it; the owner of the hex then loses a point
#' on the objective loss table, from a combat unit or else from trucks, anti-air,
#' engineers or headquarters (16.34); the owner names the combat unit with
#' `victim`. Light tanks in a mixed unit or with a headquarters patrol, its other
#' points stay behind (16.11, 16.12). `patrol_report()` gives what the owner of the
#' hex must tell (16.5, 16.51 to 16.55), by the strength the units had when the
#' patrol came, a dummy tank battalion included (16.45).
#' `place_dummy_tanks()` puts a dummy tank battalion in a hex in the construction
#' segment for 10 stores, not with an Italian combat unit or headquarters (16.4,
#' 16.41, 16.42, 16.43), and `remove_dummy_tanks()`
#' takes it off when its formation is assaulted or loses its armor to anti-armor
#' fire (16.46). `move_by_rail()` carries Commonwealth units along the railroad
#' under the rail movement rules (8.71 to 8.78; 54.3 is the same railway carrying
#' supplies, see [rail_supplies()]).
#'
#' @inheritSection game_actions Units out of play
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F126 (inferred): Which patrol points count as recce for the -1 on the patrol survival table? Played,
#'   reading A: points of recce units only (16.33#2, note to chart 16.6). Reading B: also the
#'   light tanks of 16.11 (CV 33, Mark VI Light, Panzer I).
#' @param state A game.
#' @param units Unit numbers or names.
#' @param hex Hex.
#' @param points Points taken from each unit.
#' @param rolls Three dice, see [patrol()].
#' @param victim The unit in the hex that takes the objective loss (16.34); the
#'   first combat unit if `NULL`.
#' @param count Units to describe, the result of the patrol.
#' @param unwanted Names the patrolling player excludes (16.55).
#' @param chosen Names the owner picks (16.52).
#' @param reported_toe Named strengths the owner reports; the true ones if `NULL`.
#' @param dummy_name,dummy_toe Name and strength the owner gives a dummy.
#' @param nation Nation that places the dummy.
#' @param event `"close assault"` or `"anti-armor"`.
#' @param armor_left Real armor points left in the hex.
#' @param path Rail hexes from the unit to the destination.
#'
#' @returns A game; `patrol_report()` a tibble.
#' @family raiders and prisoners
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Cars", "Commonwealth", "C2003", strength_of("Stuart M3", 6),
#'     category = "recce") |>
#'   add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian")) |>
#'   send_patrol("Cars", "C2004", points = 2, rolls = c(3, 4, 5))
#' game_log(game)
#' patrol_report(game, "C2004", count = 1)
#' # A dummy tank battalion is reported like a real one and goes when it is assaulted
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Tanks", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 4)) |>
#'   place_dummy_tanks("C2003")
#' game$works
#' patrol_report(game, "C2003", count = 2)
#' kept <- remove_dummy_tanks(game, "C2003", "anti-armor", armor_left = 3)
#' nrow(kept$works)
#' gone <- remove_dummy_tanks(game, "C2003", "close assault")
#' game_log(gone)[, c("case", "text")]
#' # A Commonwealth unit goes along the railroad
#' train <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Rifles", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth")) |>
#'   move_by_rail("Rifles", c("C2002", "C2003", "C2004"))
#' game_log(train)[, c("case", "text")]
send_patrol <- function(state, units, hex, points = 1, rolls = roll_d6(3), victim = NULL) {
  local_rulings(state)
  hex <- hex_id(hex)
  crew <- units_in_play(state, units)
  points <- rep_len(points, nrow(crew))
  side <- crew$side[1]
  require_step(state, "patrol", side)
  fit <- map(crew$unit_id, \(id) patrol_points(state, id))
  held <- map_dbl(fit, sum)
  require_rule(all(held > 0), "16.11", "Only recce, light tanks and motorized infantry patrol.")
  require_rule(all(points >= 1 & points <= held & points %% 1 == 0) && !anyDuplicated(crew$unit_id), "16.12", "Patrol points are whole strength points of the units.")
  per_hex <- map_dbl(split(points, crew$hex), sum)
  sent <- per_hex + get_mark(state, names(per_hex), "patrol points sent")
  total <- sum(points)
  range <- max(map_dbl(crew$hex, \(h) hex_distance(h, hex)))
  weather <- map_chr(c(crew$hex, hex), \(h) weather_over(state, h))
  fought <- filter(state$log, .data$turn == state$clock$turn, .data$stage == current_step(state)$stage)
  outline <- state$options$logistics && identical(active_rulings()[["F59"]], "B")
  barred <- get_mark(state, side, "anti-armor made") > 0 || get_mark(state, side, "assault made") > 0 || outline && get_mark(state, side, "barrage made") > 0
  require_rule(!barred, if (outline) "48.0" else "16.21", "Patrols go out only in a stage in which the player made no anti-armor fire or close assault.")
  foes <- filter(state$units, .data$active, .data$side != .env$side, .data$hex == .env$hex)
  dummies <- any(state$works$hex == hex & state$works$kind == "dummy tanks" & state$works$side != side)
  require_rule(nrow(foes) > 0 || dummies, "16.22", paste("Hex", hex, "is not enemy-occupied."))
  require_rule(all(sent <= 2), "16.13", "At most two points from a hex go on patrol in a stage.")
  require_rule(total + get_mark(state, hex, "patrol points received") <= 3, "16.14", paste("At most three patrol points go to", hex))
  require_rule(all(crew$cohesion > -8), "16.15", "A unit at cohesion -8 or worse sends no patrol.")
  require_rule(all(map_lgl(weather, \(w) weather_effects(w)$patrols)), "16.17", "No patrol starts from or enters a storm.")
  shelled <- any(fought$case == "41.5" & str_detect(fought$text, fixed(paste0(" in ", hex, ",")))) || get_mark(state, hex, "bombarded") > 0
  require_rule(!shelled, "16.21", paste("Hex", hex, "was barraged or bombed this stage."))
  reach <- map2_lgl(crew$hex, crew$unit_id, \(from, id) hexes_within(state, from, hex, 5, patrol_closed(state, side, hex), unit_mover(state, id)))
  require_rule(range <= 5 && all(reach), "16.22", paste("No open path of five hexes leads to", hex))
  if (state$options$logistics) {
    for (i in seq_len(nrow(crew))) {
      bill <- patrol_supplies(points[i])
      state <- take_supplies(state, crew$hex[i], crew$side[i], ammunition = bill$ammunition, fuel = bill$fuel, holder = crew$unit_id[i], case = "16.3")
    }
  }
  danger <- any(patrol_counts_as_combat(foes$category))
  seen <- patrol(total, patrol_of_recce(state, crew), danger, rolls)
  lost <- seen$killed + seen$captured
  carrier <- map_int(crew$unit_id, \(id) as.integer(carrier_of(state, id)))
  state <- set_mark(state, foes$unit_id, "patrol loss", 0, "stage")
  for (i in seq_len(nrow(crew))) {
    part <- min(lost, points[i])
    if (part > 0) state <- lose_toe(state, crew$unit_id[i], pmin(fit[[i]], pmax(0, part - cumsum(fit[[i]]) + fit[[i]])))
    # 16.33: the trucks that carried the infantry are lost with it
    if (part > 0 && crew$category[i] == "infantry" && !is.na(carrier[i])) state <- lose_trucks(state, carrier[i], part, carried_men = TRUE)
    lost <- lost - part
  }
  if (seen$captured > 0) {
    state$prisoners <- bind_rows(state$prisoners, tibble(hex = hex, side = other_side(side), nation = crew$nation[1], points = seen$captured, guards = 0))
  }
  if (seen$killed + seen$captured > 0) state <- note(state, "16.33", "the patrol loses ", seen$killed, " killed and ", seen$captured, " captured")
  if (seen$enemy_killed + seen$enemy_captured > 0) state <- patrol_hits(state, foes, victim, seen, crew$hex[1], side)
  state <- set_mark(state, names(per_hex), "patrol points sent", unname(sent), until = "stage")
  state <- set_mark(state, hex, "patrol points received", total + get_mark(state, hex, "patrol points received"), until = "stage")
  set_units(state, crew$unit_id, patrolled = TRUE) |>
    note("16.7", "patrol to ", hex, ": ", seen$killed, " lost, ", seen$captured, " captured; ", if (is.infinite(seen$described)) "all" else seen$described,
         " units must be described")
}

patrol_closed <- function(state, side, target) {
  foes <- unique(state$units$hex[state$units$active & state$units$side != side])
  setdiff(c(foes, setdiff(enemy_controlled(state, side), hex_neighbours(target))), target)
}

hexes_within <- function(state, from, to, steps = 5, closed = character(), mover = "motorized") {
  known <- state$map$hexes$hex
  if (from == to) return(TRUE)
  if (!all(c(from, to) %in% known)) return(isTRUE(hex_distance(from, to) <= steps))
  seen <- from
  edge <- from
  for (step in seq_len(steps)) {
    found <- character()
    for (here in edge) {
      for (there in setdiff(intersect(hex_neighbours(here), known), c(seen, found, closed))) {
        if (path_cost(state$map, c(here, there), mover, state$weather)$allowed) found <- c(found, there)
      }
    }
    if (to %in% found) return(TRUE)
    if (length(found) == 0) return(FALSE)
    seen <- c(seen, found)
    edge <- found
  }
  FALSE
}

# 16.33, 16.11, F126: the -1 for a patrol of recce points; under reading B the light tanks of 16.11 count as recce.
patrol_of_recce <- function(state, crew) {
  recce <- crew$category == "recce"
  if (ruling("F126") != "B") return(all(recce))
  light <- map_lgl(crew$unit_id, \(id) {
    fit <- patrol_points(state, id) > 0
    any(fit) && all(strength_in(state, id)$model[fit] %in% c("CV 33 (L3/35)", "Mark VI Light", "Pz I"))
  })
  all(recce | light)
}

patrol_points <- function(state, id) {
  own <- strength_in(state, id)
  own$toe * patrol_eligible(unit_of(state, id)$category, own$model, unit_mover(state, id) != "foot")
}

patrol_hits <- function(state, foes, victim, seen, home, side) {
  trucks <- map_dbl(foes$unit_id, \(id) sum(trucks_of(state, id)))
  men <- map_dbl(foes$unit_id, \(id) sum(strength_in(state, id)$toe))
  fighting <- patrol_counts_as_combat(foes$category)
  kind <- if_else(!any(fighting) & trucks > 0, "truck", foes$category)
  open <- which(men > 0 | kind == "truck")
  if (length(open) == 0) return(state)
  one <- open[patrol_loss_unit(kind[open])]
  if (!is.null(victim)) {
    named <- match(unit_of(state, victim)$unit_id, foes$unit_id)
    same <- if (fighting[one]) fighting else kind == kind[one]
    require_rule(named %in% open && same[named], "16.34", "The owner takes the loss from a combat unit, or else from trucks, anti-air, engineers or headquarters.")
    one <- named
  }
  state <- if (kind[one] == "truck") lose_trucks(state, foes$unit_id[one], 1) else lose_points(state, foes$unit_id[one], 1) |> set_mark(foes$unit_id[one], "patrol loss", 1, "stage")
  if (seen$enemy_captured > 0 && kind[one] != "truck") state$prisoners <- bind_rows(state$prisoners, tibble(hex = home, side = side, nation = foes$nation[one], points = 1, guards = 0))
  note(state, "16.34", foes$name[one], " loses a ", if (kind[one] == "truck") "truck point, " else "point, ", if (seen$enemy_captured > 0) "captured" else "killed")
}

#' @rdname send_patrol
#' @export
patrol_report <- function(state, hex, count = 1, unwanted = character(), chosen = NULL, reported_toe = NULL,
                          dummy_name = "Dummy Tank Battalion 1", dummy_toe = 6) {
  local_rulings(state)
  hex <- hex_id(hex)
  here <- filter(state$units, .data$active, .data$hex == .env$hex)
  units <- tibble(name = here$name, category = here$category, size = unit_size(here$stacking),
                  toe = map_dbl(here$unit_id, \(id) sum(strength_in(state, id)$toe)) + get_mark(state, here$unit_id, "patrol loss"),
                  motorized = map_lgl(here$unit_id, \(id) unit_mover(state, id) != "foot"))
  units$dummy <- rep(FALSE, nrow(units))
  if (any(state$works$hex == hex & state$works$kind == "dummy tanks")) units <- bind_rows(units, mutate(dummy_tank_report(dummy_name, dummy_toe), dummy = TRUE))
  told <- patrol_report_units(units, count, unwanted, chosen)
  given <- map2_dbl(told$name, told$toe, \(name, toe) if (name %in% names(reported_toe)) reported_toe[[name]] else toe)
  honest <- patrol_report_ok(given, told$toe) | told$dummy
  require_rule(all(honest), "16.51", "A reported strength is within two points of the true one.")
  transmute(told, name = .data$name, type = .data$category, motorized = .data$motorized, toe = .env$given)
}

#' @rdname send_patrol
#' @export
place_dummy_tanks <- function(state, hex, nation = "Commonwealth") {
  local_rulings(state)
  require_step(state, "construction")
  hex <- hex_id(hex)
  side <- if (nation == "Commonwealth") "commonwealth" else "axis"
  dummies <- filter(state$works, .data$kind == "dummy tanks", .data$side == .env$side)
  users <- filter(state$units, .data$active, .data$hex == .env$hex, .data$side == .env$side, patrol_counts_as_combat(.data$category) | .data$headquarters)
  require_rule(nation != "Italian" && nrow(users) > 0 && !any(users$nation == "Italian"), "16.43", "Dummy tanks go with a formation without Italian units.")
  require_rule(nrow(dummies) < 3, "16.43", "A player has at most three dummy tank battalions.")
  require_rule(!hex %in% dummies$hex, "16.43", paste("There is a dummy tank battalion in", hex))
  if (state$options$logistics) {
    require_rule(dummy_tanks_allowed(nation, nrow(dummies), 0, stock(state, hex, side)$stores), "16.42", paste("A dummy tank battalion costs 10 stores in", hex))
    state <- take_supplies(state, hex, side, stores = 10, case = "16.42")
  }
  state$works <- bind_rows(state$works, tibble(hex = hex, kind = "dummy tanks", level = 1, max_level = 1, side = side))
  note(state, "16.42", "a dummy tank battalion is placed in ", hex)
}

#' @rdname send_patrol
#' @export
remove_dummy_tanks <- function(state, hex, event = c("close assault", "anti-armor"), armor_left = 0) {
  local_rulings(state)
  event <- match.arg(event)
  hex <- hex_id(hex)
  here <- state$works$hex == hex & state$works$kind == "dummy tanks"
  require_rule(any(here), "16.46", paste("There is no dummy tank battalion in", hex))
  if (!dummy_tanks_lost(event, armor_left)) return(state)
  state$works <- state$works[!here, ]
  note(state, "16.46", "the dummy tank battalion in ", hex, " is eliminated by ", event)
}

#' @rdname send_patrol
#' @export
move_by_rail <- function(state, units, path) rail_move(state, units, path)

#' Desert raiders and commandos in a game
#'
#' `form_raiders()` replaces a recce or armored car point by a raider unit in the
#' organization phase (27.1, 27.13): two LRDG units for the Commonwealth (27.11),
#' one Almasy unit from German points for the Axis (27.2), from a unit at the
#' highest morale that training gives (27.12), at no cost in capability points
#' (27.15) and, for a counter that was eliminated, not before four game-turns and
#' a stage have passed (27.16). The SAS Brigade may travel with an LRDG unit it is stacked with:
#' it then has 30 capability points and comes back on the map where the move ends
#' (27.88). If the raider is spotted on the way, the brigade stands in that hex.
#' `move_raider()` moves a raider as a recce vehicle unit out of
#' sight (27.3, 27.32, 27.33), never above 50 capability points (27.37), never
#' into an enemy-occupied hex except to raid (27.42) and, in the logistics game,
#' unless it ended the last game-turn without its weekly draw (27.35); each enemy-controlled hex entered asks for
#' a spotting roll and a 6 eliminates the raider (27.34, 27.41, 27.43).
#' `supply_raider()` makes the weekly draw in a friendly dump, oasis or bir and
#' `check_raider_supply()` removes raiders without water at the end of the
#' game-turn (27.35). `spot_raider()` lets an enemy unit in the hex of a raider
#' pay one capability point to try, once in a stage (27.44); if it fails the raider
#' may leave at once by [react()] (27.36). `raid_hex()` carries
#' out a raid with the limits of [raid_allowed()] and applies its result (27.5,
#' 27.52 to 27.58); from a hex beside the target the raider first enters it, for the
#' points of the terrain and at the risk of being spotted (27.41, 27.42).
#' `intercept_convoy()` stops an enemy truck convoy that passes
#' within four capability points and raids it (27.59). `raid_on_rommel()` is the
#' raid of 27.6, once in a stage in the same hex (27.91). A raid lowers an airfield
#' and never destroys it (24.18), and cuts a pipeline, also one in a railroad hex
#' (27.52, addendum). `land_commandos()` puts Layforce or the SAS ashore or drops the
#' SAS from the air (27.72, 27.73, 27.75, 27.81, 27.83), `commando_in_supply()`
#' tells whether the free supply of the landing still holds (27.74, 27.84),
#' `reembark_commandos()` takes Layforce back to Alexandria (27.77) and
#' `sas_raid()` destroys planes on the ground (27.82, 27.85, 27.86, 27.87).
#'
#' @inheritSection game_actions Units out of play
#' @param state A game.
#' @param unit Unit number or name.
#' @param kind `"LRDG"` or `"Almasy"`.
#' @param path Hexes.
#' @param rolls One die for each enemy-controlled hex entered.
#' @param with The SAS Brigade, if it travels with the LRDG unit.
#' @param raider The raider unit.
#' @param hex Hex.
#' @param target Target, see [raid()].
#' @param roll Die, or two dice added for Rommel.
#' @param guard Defensive points of the guards; worked out from the hex if `NULL`.
#' @param guard_roll,second_roll See [raid()].
#' @param replacements See [raid()]; `NULL` looks for replacement points on the trucks.
#' @param cargo Supply the truck point destroyed in a raid carries: `"ammunition"`,
#'   `"fuel"`, `"stores"` or `"water"`; the largest load if `NULL`.
#' @param convoy The truck convoy; for `raid_hex()` the first one in the hex if `NULL`.
#' @param plane Type of plane that a raid on planes hits first (27.54).
#' @param spot_roll Die for spotting the raider as it enters an enemy-controlled hex to raid (27.41, 27.43).
#' @param exit_path Hexes by which the raider leaves after an interception.
#' @param kin See [raid_rommel()].
#' @param sea_hexes Sea hexes the ships moved; those named in [sail()] if `NULL`.
#' @param by `"sea"` or `"air"`.
#' @param feature_distance Hexes from the target to the nearest recognizable land feature (42.44), measured on the map if left out.
#'
#' @returns A game; `commando_in_supply()` a logical.
#' @family raiders and prisoners
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Cars", "Commonwealth", "C2003", strength_of("Stuart M3", 6),
#'     category = "recce") |>
#'   form_raiders("Cars", "LRDG") |>
#'   add_dump("C2004", "axis", fuel = 100) |>
#'   raid_hex("LRDG 1", "C2004", "dump", roll = 1)
#' game_log(game)
#'
#' # Movement, spotting and supply of a raider
#' raiders <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Cars", "Commonwealth", "C2003", strength_of("Stuart M3", 6),
#'     category = "recce") |>
#'   form_raiders("Cars", "LRDG") |>
#'   add_custom_unit("Panzer", "German", "C2006", strength_of("Pz III H", 12), stacking = 2)
#' moved <- move_raider(raiders, "LRDG 1", c("C2104", "C2105", "C2106"), rolls = c(3, 5, 5))
#' game_log(moved)[, c("case", "text")]
#' seen <- raiders |>
#'   edit_unit("Panzer", hex = "C2003") |>
#'   spot_raider("Panzer", "LRDG 1", roll = 6)
#' game_log(seen, 1)[, c("case", "text")]
#' fed <- raiders |>
#'   add_dump("C2003", "commonwealth", ammunition = 3, fuel = 5, water = 2) |>
#'   supply_raider("LRDG 1")
#' game_log(fed, 1)[, c("case", "text")]
#' # At the end of the game-turn a raider that drew no water is removed
#' game_log(check_raider_supply(raiders), 1)[, c("case", "text")]
#' game_log(check_raider_supply(fed), 1)[, c("case", "text")]
#'
#' # A truck convoy that passes close by, and the raid on Rommel
#' convoy <- raiders |>
#'   add_custom_unit("Column", "German", "C2005", category = "truck", trucks = c(0, 4, 0)) |>
#'   intercept_convoy("LRDG 1", "Column", roll = 1, exit_path = "C2006")
#' game_log(convoy)[, c("case", "text")]
#' rommel <- raiders |>
#'   add_custom_unit("Rommel", "German", "C2004", strength_of()[0, ], "headquarters", 0) |>
#'   raid_on_rommel("LRDG 1", roll = 12)
#' game_log(rommel, 2)[, c("case", "text")]
#'
#' # Layforce lands from Alexandria and goes back aboard a ship that stayed
#' layforce <- '"A" Bn, Special Service Bde'
#' commandos <- game_new(example_map(), turn = 20, strict = FALSE) |>
#'   add_custom_unit(layforce, "Commonwealth", "Alexandria", strength_of("m", 6, "Commonwealth")) |>
#'   add_custom_unit("Special Air Service Bde", "Commonwealth", "C2004",
#'     strength_of("m", 4, "Commonwealth"))
#' commando_in_supply(commandos, layforce)
#' ashore <- add_ship(commandos, "Ajax", "CA", 4, 8) |>
#'   sail("Ajax", "C2305", sea_hexes = 60, commandos = layforce) |>
#'   land_commandos(layforce, "C2305", sea_hexes = 60)
#' commando_in_supply(ashore, layforce)
#' home <- reembark_commandos(ashore, layforce)
#' game_log(home)[, c("case", "text")]
#' # The SAS raids the planes on an Axis airfield
#' commandos$works <- data.frame(hex = "C2004", kind = "airfield", level = 3, max_level = 6,
#'   side = "axis")
#' commandos$planes <- dplyr::bind_rows(commandos$planes, data.frame(plane = "Bf 109",
#'   side = "axis", nation = "German", base = "C2004", count = 12, refitted = 12, fuelled = 12))
#' hit <- sas_raid(commandos, "Special Air Service Bde", roll = 6)
#' game_log(hit)[, c("case", "text")]
#' hit$planes$count
form_raiders <- function(state, unit, kind = c("LRDG", "Almasy")) {
  local_rulings(state)
  kind <- match.arg(kind)
  require_step(state, c("reorganization", "construction", "training", "supply distribution"))
  me <- unit_in_play(state, unit)
  limits <- raider_limits(kind)
  require_rule(me$side == limits$side && me$category == "recce" && (kind != "Almasy" || me$nation == "German"),
               if (kind == "Almasy") "27.2" else "27.13", paste(me$name, "may not form", kind))
  require_rule(me$morale >= me$basic_morale, "27.12", paste(me$name, "has not reached the highest morale."))
  require_rule(sum(strength_in(state, me$unit_id)$toe) >= 1, "27.13", paste(me$name, "has no point to give."))
  counters <- paste(kind, seq_len(limits$max_units))
  rows <- match(counters, state$units$name)
  active <- state$units$active[rows] %in% TRUE
  require_rule(sum(active) < limits$max_units, if (kind == "Almasy") "27.2" else "27.11", paste("At most", limits$max_units, "units of", kind, "are in play."))
  due <- map_dbl(rows, \(row) if (is.na(row)) 0 else get_mark(state, state$units$unit_id[row], "returns"))
  free <- which(!active & due <= raid_stage(state))
  require_rule(length(free) > 0, "27.16", paste("An eliminated", kind, "unit returns in game-turn", (min(due[!active]) - 1) %/% 3, "stage", (min(due[!active]) - 1) %% 3 + 1))
  name <- counters[free[1]]
  state <- lose_points(state, me$unit_id, 1)
  state <- if (is.na(rows[free[1]])) {
    add_custom_unit(state, name, me$nation, me$hex, strength_of()[0, ], "raider", 0)
  } else {
    set_units(state, state$units$unit_id[rows[free[1]]], active = TRUE, hex = me$hex, cp_spent = 0, cohesion = 0)
  }
  state |>
    set_mark(find_unit(state, name), "on map", 1, until = "game") |>
    note("27.13", me$name, " gives a point to ", name)
}

# The stage counted from the start of the campaign; what comes after the third
# stage of a game-turn belongs to that stage.
raid_stage <- function(state) 3 * state$clock$turn + min(3, max(1, as.numeric(current_step(state)$stage)))

raider_kind <- function(name) str_extract(name, "LRDG|Almasy|Layforce|SAS")

eliminate_raider <- function(state, id, case, why) {
  me <- unit_of(state, id)
  # 27.16: the example loses a raider in the second stage and has it back in the third, four game-turns later.
  returns <- raid_stage(state) + 3 * raider_return_turn(0) + 1
  state |>
    leave_play(me$unit_id) |>
    set_mark(me$unit_id, "returns", returns, until = "game") |>
    note(case, me$name, " is eliminated: ", why)
}

#' @rdname form_raiders
#' @export
move_raider <- function(state, unit, path, rolls = NULL, with = NULL) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  sas <- if (!is.null(with)) unit_in_play(state, with)
  require_rule(me$category == "raider", "27.32", paste(me$name, "is no raider."))
  require_step(state, "movement", me$side)
  require_own_counter(state, c(me$unit_id, sas$unit_id))
  walk_raider(state, me, path, rolls, sas)
}

walk_raider <- function(state, me, path, rolls = NULL, sas = NULL) {
  path <- full_path(me, path)
  values <- raider_values()
  foes <- unique(state$units$hex[state$units$active & state$units$side != me$side])
  require_rule(!any(path[-1] %in% foes), "27.42", "A raider enters an enemy-occupied hex only to raid.")
  cost <- path_cost(state$map, path, values$moves_as, state$weather, minefields_for(state, me$side), FALSE, values$cpa)
  require_rule(all(cost$allowed), "27.32", paste(me$name, "cannot take this path."))
  require_rule(me$cp_spent + sum(cost$cp) <= values$cpa, "27.37", paste(me$name, "may never exceed", values$cpa, "capability points."))
  if (!is.null(sas)) {
    require_rule(commando_kind(sas$name) %in% "SAS" && raider_kind(me$name) %in% "LRDG" && sas$hex == me$hex, "27.88", "Only the SAS Brigade travels with an LRDG unit, from the hex they share.")
    require_rule(sas$cp_spent + sum(cost$cp) <= sas_cpa(with_lrdg = TRUE), "27.88", paste("With an LRDG unit", sas$name, "has", sas_cpa(with_lrdg = TRUE), "capability points."))
  }
  require_raider_fuel(state, me)
  watched <- intersect(path[-1], enemy_controlled(state, me$side))
  dice <- rolls %||% roll_d6(length(watched))
  require_rule(length(dice) >= length(watched), "27.43", paste("A spotting die is needed for each of", length(watched), "hexes."))
  state <- spend_cp(state, me$unit_id, sum(cost$cp), values$cpa)
  state <- set_units(state, me$unit_id, hex = tail(path, 1), cp_moved = me$cp_moved + sum(cost$cp), moved_now = TRUE)
  state <- set_mark(state, me$unit_id, "on map", 0, until = "game")
  state <- note(state, "27.32", me$name, " moves out of sight for ", sum(cost$cp), " points")
  if (!is.null(sas)) {
    state <- spend_cp(state, sas$unit_id, sum(cost$cp), sas_cpa(with_lrdg = TRUE)) |>
      set_units(sas$unit_id, hex = tail(path, 1), cp_moved = sas$cp_moved + sum(cost$cp), moved_now = TRUE) |>
      note("27.88", sas$name, " travels with ", me$name, " and comes back on the map in ", tail(path, 1))
  }
  for (i in seq_along(watched)) {
    if (raider_spotted(dice[i])) {
      state <- set_units(state, c(me$unit_id, sas$unit_id), hex = watched[i])
      return(eliminate_raider(state, me$unit_id, "27.43", paste("spotted in", watched[i])))
    }
    state <- note(state, "27.43", me$name, " is not spotted, roll ", dice[i])
  }
  state
}

#' @rdname form_raiders
#' @export
supply_raider <- function(state, unit) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  require_rule(me$category == "raider", "27.35", paste(me$name, "is no raider."))
  spot <- state$map$hexes[match(me$hex, state$map$hexes$hex), ]
  well <- spot$place %in% c("oasis", "bir")
  dump <- any(state$supplies$hex == me$hex & state$supplies$side == me$side & state$supplies$kind == "dump")
  enemy <- any(state$units$active & state$units$side != me$side & state$units$hex == me$hex)
  require_rule((dump || well) && !enemy, "27.35", paste(me$name, "draws supplies in a friendly dump, oasis or bir."))
  stocked <- !state$options$logistics || (dump && raider_supply_ok(usable_stock(state, me$hex, me$side)$ammunition, usable_stock(state, me$hex, me$side)$fuel))
  if (get_mark(state, me$unit_id, "raider fuel") == 0 && (stocked || !well)) {
    if (state$options$logistics) {
      require_rule(stocked, "27.35", paste(me$name, "must wait until one ammunition and two fuel points are there."))
      state <- take_supplies(state, me$hex, me$side, ammunition = 1, fuel = 2, case = "27.35")
    }
    state <- set_mark(state, me$unit_id, "raider fuel", 1, until = "turn") |> set_mark(me$unit_id, "raider waits", 0, until = "game")
  }
  wet <- well || (dump && (!state$options$logistics || stock(state, me$hex, me$side)$water >= 1))
  if (wet) state <- set_mark(state, me$unit_id, "raider water", 1, until = "turn")
  note(state, "27.35", me$name, " draws its supplies", if (wet) " and water" else "")
}

#' @rdname form_raiders
#' @export
check_raider_supply <- function(state) {
  local_rulings(state)
  require_step(state, "turn end")
  if (!state$options$logistics) return(state)
  teams <- filter(state$units, .data$active, .data$category == "raider", raider_kind(.data$name) %in% c("LRDG", "Almasy"))
  for (id in teams$unit_id[get_mark(state, teams$unit_id, "raider water") == 0]) {
    state <- eliminate_raider(state, id, "27.35", "no water this game-turn")
  }
  unfed <- teams$unit_id[get_mark(state, teams$unit_id, "raider fuel") == 0]
  set_mark(state, unfed, "raider waits", 1, until = "game")
}

# 27.35: one draw in each game-turn, at any stage of it, so that five stages may
# pass between two. A raider that ended a game-turn without its draw waits for it.
require_raider_fuel <- function(state, me) {
  require_rule(!state$options$logistics || get_mark(state, me$unit_id, "raider waits") == 0, "27.35", paste(me$name, "waits for its fuel."))
}

#' @rdname form_raiders
#' @export
spot_raider <- function(state, unit, raider, roll = roll_d6()) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  prey <- unit_in_play(state, raider)
  require_rule(prey$category == "raider" && prey$active && prey$side != me$side && prey$hex == me$hex, "27.44", paste(me$name, "is not in the hex of an enemy raider."))
  tried <- get_mark(state, me$unit_id, "spotting") == 1
  require_rule(spotting_allowed(tried, Inf), "27.44", paste(me$name, "has tried to spot a raider this stage."))
  state <- spend_cp(state, me$unit_id, 1)
  state <- set_mark(state, me$unit_id, "spotting", 1, until = "stage")
  if (raider_spotted(roll)) return(eliminate_raider(state, prey$unit_id, "27.43", paste("spotted by", me$name)))
  set_mark(state, prey$unit_id, "may react", 1, until = "segment") |>
    note("27.44", me$name, " fails to spot ", prey$name, ", roll ", roll, "; the raider may react (27.36)")
}

#' @rdname form_raiders
#' @export
raid_hex <- function(state, unit, hex, target = "dump", roll = roll_d6(), guard = NULL, guard_roll = roll_2d6(), replacements = NULL,
                     second_roll = roll_d6(), cargo = NULL, convoy = NULL, plane = NULL, spot_roll = roll_d6()) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  hex <- hex_id(hex)
  foe <- other_side(me$side)
  require_rule(me$category == "raider" && me$active, "27.5", paste(me$name, "is no raider."))
  require_step(state, "movement", me$side)
  raid_target(state, me, hex, target, roll, guard, guard_roll, replacements, second_roll, cargo, convoy, plane, spot_roll)
}

# 27.42, 27.62: a raider beside its target enters the hex as in any move, for the
# points of the terrain and at the risk of 27.41 where the enemy controls it.
enter_to_raid <- function(state, me, hex, cost, spot_roll) {
  allowance <- raider_values()$cpa
  entry <- if (me$hex == hex) 0 else {
    step <- path_cost(state$map, c(me$hex, hex), raider_values()$moves_as, state$weather, minefields_for(state, me$side), FALSE, allowance)
    require_rule(all(step$allowed), "27.32", paste(me$name, "cannot enter", hex))
    require_raider_fuel(state, me)
    sum(step$cp)
  }
  require_rule(me$cp_spent + entry + cost <= allowance, "27.37", paste(me$name, "has too few points left."))
  if (me$hex == hex) return(state)
  watched <- hex %in% c(enemy_controlled(state, me$side), combat_units(state, other_side(me$side), hex)$hex)
  state <- spend_cp(state, me$unit_id, entry, allowance) |>
    set_units(me$unit_id, hex = hex, cp_moved = me$cp_moved + entry, moved_now = TRUE)
  if (!watched) return(state)
  if (raider_spotted(spot_roll)) return(eliminate_raider(state, me$unit_id, "27.43", paste("spotted in", hex)))
  note(state, "27.43", me$name, " is not spotted, roll ", spot_roll)
}

raid_target <- function(state, me, hex, target, roll, guard, guard_roll, replacements, second_roll, cargo, convoy, plane = NULL, spot_roll = NULL) {
  foe <- other_side(me$side)
  require_rule(me$hex == hex || hexes_adjacent(me$hex, hex), "27.42", paste(me$name, "is not next to", hex))
  cases <- c(pipeline = "27.52", airfield = "27.53", planes = "27.54", dump = "27.55", convoy = "27.57")
  require_rule(target %in% names(cases), "27.51", paste(target, "is no target of a raid."))
  spot <- state$map$hexes[match(hex, state$map$hexes$hex), ]
  guards <- combat_units(state, foe, hex)
  mine <- state$works[state$works$hex == hex & state$works$side %in% foe, ]
  fields <- mine$kind[mine$kind %in% c("airfield", "landing strip")]
  repeated <- get_mark(state, paste(me$unit_id, target, hex), "raided") == 1 ||
    (target == "pipeline" && get_mark(state, me$unit_id, "pipeline raid") == 1) ||
    (target == "airfield" && get_mark(state, hex, "airfield raid") == 1)
  allowed <- raid_allowed(target, nrow(guards) > 0, spot$place %in% "major city", if (length(fields) > 0) fields else "none", repeated, nrow(guards) > 0)
  require_rule(allowed, cases[[target]], paste(me$name, "may not raid the", target, "in", hex))
  dumps <- state$supplies$kind[state$supplies$hex == hex & state$supplies$side == foe & state$supplies$kind %in% c("dump", "dummy", supply_kinds)]
  trucks <- state$units$unit_id[state$units$active & state$units$hex == hex & state$units$side == foe & state$units$category == "truck" &
                                  is.na(parent_beside(state$units))]
  if (!is.null(convoy)) trucks <- intersect(trucks, unit_of(state, convoy)$unit_id)
  prey <- if (target == "convoy") paste(me$unit_id, "convoy", trucks[1])
  require_rule(is.null(prey) || get_mark(state, prey, "raided") == 0, "27.57", paste(me$name, "has raided this convoy this stage."))
  parked <- which(state$planes$base == hex & state$planes$side == foe & is.na(state$planes$mission))
  parked <- parked[!state$planes$plane[parked] %in% flying_boats]
  there <- switch(target, dump = length(dumps) > 0, convoy = length(trucks) > 0, planes = length(parked) > 0,
                  airfield = any(mine$level[mine$kind == "airfield"] > 1), pipeline = "pipeline" %in% mine$kind || hex %in% rail_water(state, foe))
  require_rule(there, cases[[target]], paste("There is no", target, "to raid in", hex))
  cost <- raid_cp(target)
  state <- enter_to_raid(state, me, hex, cost, spot_roll)
  if (!unit_of(state, me$unit_id)$active) return(state)
  if (target == "dump" && is.null(guard) && nrow(guards) > 0) guard <- raw_points(strength_in(state, guards$unit_id), "close_assault_defense", alone = TRUE)
  dummy <- target == "dump" && !any(dumps %in% c("dump", "supply unit", "depot"))
  replacements <- replacements %||% if (target == "convoy") men_aboard(state, trucks[1]) else "none"
  done <- raid(target, roll, guard, guard_roll, replacements, second_roll, dummy)
  state <- spend_cp(state, me$unit_id, cost, raider_values()$cpa)
  state <- set_mark(state, me$unit_id, "on map", 1, until = "game")
  state <- set_mark(state, c(paste(me$unit_id, target, hex), prey), "raided", 1, until = "stage")
  if (target == "pipeline") state <- set_mark(state, me$unit_id, "pipeline raid", 1, until = "stage")
  if (target == "airfield") state <- set_mark(state, hex, "airfield raid", 1, until = "turn")
  state <- note(state, cases[[target]], me$name, " raids ", target, " in ", hex, ", roll ", roll, ": ", done$effect)
  if (done$dummy_revealed) {
    state$supplies <- filter(state$supplies, !(.data$hex == .env$hex & .data$side == .env$foe & .data$kind %in% c("dummy", "dummy supply unit")))
    state <- note(state, "27.56", "the dump in ", hex, " is a dummy")
  }
  if (done$success) {
    state <- switch(
      target,
      dump = hit_target(state, hex, "dump", 10, foe, raid = TRUE),
      planes = {
        first <- parked[order(!state$planes$plane[parked] %in% plane)]
        lose_parked(state, first, ceiling_safe(sum(state$planes$count[parked]) / 10))
      },
      airfield = {
        # 24.18: raiders lower an airfield and never destroy it
        rows <- which(state$works$hex == hex & state$works$kind == "airfield" & state$works$side %in% foe)
        state$works$level[rows] <- pmax(1, state$works$level[rows] - 1)
        state
      },
      convoy = lose_trucks(state, trucks[1], 1, cargo = raider_pick(state, trucks[1], cargo)),
      pipeline = cut_pipeline(state, hex, foe)
    )
  }
  if (done$raider_lost) state <- eliminate_raider(state, me$unit_id, cases[[target]], "lost in the raid")
  state
}

lose_parked <- function(state, rows, points) {
  here <- state$planes$count[rows]
  state$planes$count[rows] <- here - pmin(here, pmax(0, points - (cumsum(here) - here)))
  ready_at_most(state, rows)
}

men_aboard <- function(state, id) {
  men <- sum(strength_in(state, passengers(state, id))$toe)
  if (men == 0) return("none")
  if (truck_room(trucks_of(state, id), "infantry") <= men) "all" else "some"
}

raider_pick <- function(state, id, cargo = NULL) {
  aboard <- cargo_of(state, id)
  if (sum(aboard) == 0) return(NULL)
  cargo %||% names(which.max(aboard))
}

#' @rdname form_raiders
#' @export
intercept_convoy <- function(state, unit, convoy, roll = roll_d6(), replacements = NULL, second_roll = roll_d6(), exit_path = NULL, cargo = NULL,
                             spot_roll = roll_d6()) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  trucks <- unit_in_play(state, convoy)
  require_step(state, "truck convoy", trucks$side)
  require_rule(me$category == "raider" && trucks$category == "truck" && trucks$side != me$side, "27.59", "A raider intercepts an enemy truck convoy.")
  require_rule(has_counter(state, trucks$unit_id), "27.59", paste(trucks$name, "is attached to a unit and is no truck convoy."))
  costs <- intercept_costs()
  way <- if (me$hex == trucks$hex) me$hex else cheapest_path(state$map, me$hex, trucks$hex, budget = costs$range_cp, mover = "recce", weather = state$weather)
  require_rule(!is.null(way) && convoy_interceptable(sum(path_cost(state$map, way, "recce", state$weather)$cp)), "27.59",
               paste(trucks$name, "does not pass within four capability points of", me$name))
  require_raider_fuel(state, me)
  if (me$hex != trucks$hex && trucks$hex %in% enemy_controlled(state, me$side)) {
    if (raider_spotted(spot_roll)) return(eliminate_raider(state, me$unit_id, "27.43", paste("spotted in", trucks$hex)))
    state <- note(state, "27.43", me$name, " is not spotted, roll ", spot_roll)
  }
  allowance <- unit_cpa(state, trucks$unit_id)
  state <- set_units(state, trucks$unit_id, cp_spent = min(trucks$cp_spent + costs$convoy_cp, max(allowance, trucks$cp_spent)), halted = TRUE)
  state <- set_units(state, me$unit_id, hex = trucks$hex)
  state <- note(state, "27.59", me$name, " intercepts ", trucks$name, " in ", trucks$hex)
  state <- raid_target(state, unit_of(state, me$unit_id), trucks$hex, "convoy", roll, NULL, NULL, replacements, second_roll, cargo, trucks$unit_id)
  if (is.null(exit_path) || !unit_of(state, me$unit_id)$active) return(state)
  exit <- full_path(unit_of(state, me$unit_id), exit_path)
  cost <- path_cost(state$map, exit, "recce", state$weather)
  require_rule(all(cost$allowed) && sum(cost$cp) <= costs$raider_exit_cp, "27.59", "The raider leaves the hex for at most five capability points.")
  require_rule(unit_of(state, me$unit_id)$cp_spent + sum(cost$cp) <= raider_values()$cpa, "27.37", paste(me$name, "has too few points left."))
  spend_cp(state, me$unit_id, sum(cost$cp), raider_values()$cpa) |>
    set_units(me$unit_id, hex = tail(exit, 1)) |>
    set_mark(me$unit_id, "on map", 0, until = "game")
}

#' @rdname form_raiders
#' @export
raid_on_rommel <- function(state, unit, roll = roll_2d6(), kin = FALSE, spot_roll = roll_d6()) {
  local_rulings(state)
  require_scenario(state, "raid on rommel", "commonwealth")
  me <- unit_in_play(state, unit)
  require_rule(me$category == "raider" && raider_kind(me$name) %in% "LRDG" && me$active, "27.61", "Only the Long Range Desert Group raids Rommel.")
  require_step(state, "movement", me$side)
  rommel <- filter(state$units, .data$name == "Rommel", .data$active)
  require_rule(nrow(rommel) == 1 && (me$hex == rommel$hex || isTRUE(hexes_adjacent(me$hex, rommel$hex))), "27.62", paste(me$name, "cannot enter the hex of Rommel."))
  made <- get_mark(state, "commonwealth", "rommel raids")
  campaign <- is.na(state$options$scenario) || scenario_list()$victory[match(state$options$scenario, scenario_list()$name)] %in% "64.7"
  require_rule(rommel_raids_allowed(made, campaign), "27.64", "No more raids on Rommel are allowed.")
  key <- paste(me$unit_id, "Rommel", rommel$hex)
  require_rule(get_mark(state, key, "raided") == 0, "27.91", paste(me$name, "has raided Rommel in", rommel$hex, "this stage."))
  cost <- raid_cp("Rommel")
  allowance <- raider_values()$cpa
  state <- enter_to_raid(state, me, rommel$hex, cost, spot_roll)
  me <- unit_of(state, me$unit_id)
  if (!me$active) return(state)
  company <- filter(state$units, .data$active, .data$hex == rommel$hex, .data$side == "axis", .data$name != "Rommel",
                    !.data$category %in% setdiff(non_combat, "headquarters"))
  result <- raid_rommel(roll, nrow(company) > 0, kin, allowance - me$cp_spent - cost)
  state <- spend_cp(state, me$unit_id, cost, allowance) |>
    set_mark("commonwealth", "rommel raids", made + 1, until = "game") |>
    set_mark(key, "raided", 1, until = "stage") |>
    set_mark(me$unit_id, "on map", 1, until = "game") |>
    note("27.63", me$name, " raids Rommel in ", rommel$hex, ", roll ", result$roll)
  if (result$axis_initiative_3_turns > 0) {
    state <- set_mark(state, "axis", "initiative 3 until", state$clock$turn + result$axis_initiative_3_turns, until = "game") |>
      note("27.92", "the Axis initiative rating is 3 for two game-turns")
  }
  if (result$rommel_removed) state <- set_units(state, rommel$unit_id, active = FALSE) |> note("27.92", "Rommel is removed for good")
  if (result$raider_lost) state <- eliminate_raider(state, me$unit_id, "27.63", "lost in the raid on Rommel")
  state
}

#' @rdname form_raiders
#' @export
land_commandos <- function(state, unit, hex, sea_hexes = NULL, by = c("sea", "air"), feature_distance = NULL) {
  local_rulings(state)
  by <- match.arg(by)
  me <- unit_in_play(state, unit)
  who <- commando_kind(me$name)
  require_rule(!is.na(who), "27.7", paste(me$name, "is no commando unit."))
  require_step(state, "movement", me$side)
  hex <- hex_id(hex)
  spot <- state$map$hexes[match(hex, state$map$hexes$hex), ]
  require_rule(!is.na(spot$hex), "27.72", paste("The map has no hex", hex))
  weather <- weather_at(state$weather, hex, spot$terrain)
  foes <- unique(state$units$hex[state$units$active & state$units$side != me$side])
  trucks <- me$light + me$medium + me$heavy
  base <- c("Alexandria", hex_id(unlist(locations$hex[locations$place == "Alexandria"])))
  if (who == "Layforce") {
    require_rule(by == "sea" && isTRUE(spot$coastal) && !hex %in% foes, "27.72", "Layforce lands in a coastal hex without enemy units.")
    require_rule(trucks == 0, "27.75", "Layforce takes no trucks on a raid.")
    require_rule(layforce_may_land(me$hex %in% base && me$cp_spent == 0, turns_in_port(state, me$unit_id), TRUE, 0), "27.73",
                 "Layforce spends a full game-turn in Alexandria and starts the stage there.")
  } else {
    require_rule(trucks == 0, "27.81", "The SAS is not motorized when it goes by sea or air.")
    require_rule((by == "air" || isTRUE(spot$coastal)) && !hex %in% foes, "27.83", "The SAS lands in a coastal hex or is dropped, away from enemy units.")
    require_rule(by == "air" || me$hex %in% base, "27.83", "Ships take the SAS aboard in Alexandria (30.15).")
  }
  if (by == "air") {
    feature_distance <- feature_distance %||% land_feature_distance(state, hex)
    ok <- airdrop_allowed(spot$terrain, feature_distance, FALSE, hex %in% controlled_hexes(state, other_side(me$side)), FALSE, FALSE, weather)
    require_rule(ok && !spot$place %in% "major city", "42.43", paste("No unit may be dropped into", hex))
    last <- get_mark(state, me$unit_id, "dropped", NA)
    require_rule(is.na(last) || airdrop_due(stage_index(state) - last), "42.48", paste(me$name, "was dropped less than twelve stages ago."))
    state <- set_mark(state, me$unit_id, "dropped", stage_index(state), "game") |> set_mark(me$unit_id, "air landed", 2, "stage")
    cost <- 5
  } else {
    ground <- step_cost(spot$terrain, mover = "foot", weather = weather)
    require_rule(any(state$ships$hex == hex & state$ships$type != "SG" & state$ships$current > 0), if (who == "Layforce") "27.77" else "27.83",
                 paste("No Commonwealth ship stands off", hex))
    require_rule(ruling("F213") != "A" || me$unit_id %in% commandos_aboard(state, state$ships$ship[state$ships$hex == hex]), "30.36",
                 paste(me$name, "did not go aboard a ship that stands off", hex))
    require_rule(ground$allowed, "8.37", paste("No unit may enter the", spot$terrain, "of", hex, "without a road or railroad."))
    sailed <- get_mark(state, state$ships$ship[state$ships$hex == hex], "sea hexes")
    cost <- commando_landing_cp(sea_hexes %||% if (any(sailed > 0)) max(sailed) else 50) + if (who == "Layforce") ground$cp else 0
  }
  state |>
    spend_cp(me$unit_id, cost) |>
    set_units(me$unit_id, hex = hex) |>
    go_ashore(me$unit_id) |>
    set_mark(me$unit_id, "landed", repair_stage_index(state), until = "game") |>
    note(if (who == "Layforce") "27.73" else "27.83", me$name, " lands in ", hex, " by ", by, " for ", cost, " points")
}

# 27.73: whole game-turns, three stages each, since the stage in which the unit came to Alexandria.
turns_in_port <- function(state, id) floor((raid_stage(state) - get_mark(state, id, "in Alexandria since", missing = -Inf) - 1) / 3)

berth_commandos <- function(state, since = raid_stage(state)) {
  units <- filter(state$units, .data$active, commando_kind(.data$name) %in% "Layforce")
  if (nrow(units) == 0) return(state)
  there <- units$hex %in% c("Alexandria", hexes_of("Alexandria"))
  fresh <- there & !is.finite(get_mark(state, units$unit_id, "in Alexandria since", missing = Inf))
  state <- set_mark(state, units$unit_id[!there], "in Alexandria since", Inf, until = "game")
  set_mark(state, units$unit_id[fresh], "in Alexandria since", since, until = "game")
}

commando_kind <- function(name) {
  case_when(str_detect(name, "Special Service|Layforce") ~ "Layforce", str_detect(name, "Special Air Service|SAS") ~ "SAS", .default = NA_character_)
}

#' @rdname form_raiders
#' @export
commando_in_supply <- function(state, unit) {
  local_rulings(state)
  on_own_supplies(state, unit_of(state, unit)$unit_id)
}

on_own_supplies <- function(state, ids) commando_supplied(repair_stage_index(state) - get_mark(state, ids, "landed", missing = -Inf))

#' @rdname form_raiders
#' @export
reembark_commandos <- function(state, unit) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  require_rule(commando_kind(me$name) %in% "Layforce", "27.77", "Only Layforce goes back aboard.")
  ships <- which(state$ships$hex == me$hex)
  require_rule(commando_may_reembark(length(ships) > 0), "27.77", paste("No ship stayed in", me$hex))
  state$ships$hex[ships] <- "Alexandria"
  state |>
    set_units(me$unit_id, hex = "Alexandria", engaged = FALSE) |>
    set_mark(me$unit_id, "in Alexandria since", raid_stage(state), until = "game") |>
    note("27.77", me$name, " goes aboard and returns to Alexandria")
}

#' @rdname form_raiders
#' @export
sas_raid <- function(state, unit, roll = roll_d6()) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  require_rule(commando_kind(me$name) %in% "SAS", "27.82", paste(me$name, "is not the SAS Brigade."))
  require_step(state, c("movement", "breakdown", "position", "barrage", "retreat", "assignment", "anti-armor", "assault"), me$side)
  facility <- any(state$works$hex == me$hex & state$works$side == "axis" &
                    state$works$kind %in% c("airfield", "landing strip", "flying boat basin", "alighting area"))
  guards <- nrow(combat_units(state, "axis", me$hex)) > 0
  date <- turn_date(state$clock$turn)
  month <- 12 * date$year + date$month
  between <- repair_stage_index(state) - get_mark(state, me$unit_id, "sas raid stage", missing = -Inf) - 1
  this_month <- as.numeric(get_mark(state, me$unit_id, "sas raid month", missing = -1) == month)
  require_rule(!guards, "27.82", "Axis combat units in the hex must be beaten first.")
  require_rule(facility, "27.85", paste("There is no Axis air facility in", me$hex))
  require_rule(sas_raid_allowed(FALSE, TRUE, between, this_month), "27.87", "The SAS raids once a month, with six stages between raids.")
  share <- raid_sas(roll)
  parked <- which(state$planes$base == me$hex & state$planes$side == "axis" & is.na(state$planes$mission))
  before <- sum(state$planes$count)
  for (rows in split(parked, state$planes$plane[parked])) state <- lose_parked(state, rows, ceiling_safe(sum(state$planes$count[rows]) * share))
  state |>
    spend_cp(me$unit_id, raid_cp("SAS")) |>
    set_mark(me$unit_id, "sas raid stage", repair_stage_index(state), until = "game") |>
    set_mark(me$unit_id, "sas raid month", month, until = "game") |>
    note("27.86", me$name, " raids ", me$hex, ", roll ", roll, ": ", before - sum(state$planes$count), " planes destroyed")
}

#' Prisoners in a game
#'
#' `move_prisoners_free()` moves fresh prisoners up to three hexes right after the
#' surrender, clear of enemy units, enemy zones of control and impassable ground
#' (28.12). `form_guards()` takes strength points from an infantry unit and makes a
#' guard unit of them (28.2, 28.21, 28.22); `return_guards()` gives unused guards
#' back to their unit. `march_prisoners()` moves prisoners in the truck convoy
#' segment of the captor for at most eight capability points, once in a stage
#' (28.13), with one guard point for each five (28.17 with errata) and at most 40
#' points in a hex (28.14); a truck convoy that can carry them and their guards takes
#' them along (28.18). Those without a guard escape (28.23) and those that reach the Sirte
#' box, Alexandria or Cairo leave the game (28.16). Axis prisoners enter the
#' `"Sirte"` box from hex A2802, where units leave the map, with a whole stage of
#' movement (8.85); their guards and trucks stay in A2802. `release_unguarded()` lets the
#' prisoners of hexes without guards go, for instance after the guards retreated
#' (28.13, 28.17, 28.23). Escapees within eight capability points of a friendly
#' unit leave play and come back a month later as infantry replacement points; the
#' others stay on the map (28.24). `move_escapees()` walks those in the truck convoy
#' phase, takes 10% of them in a stage without water and ends their walk at a
#' friendly unit or major city (28.24). `recapture_escapees()` gives them back to
#' an enemy unit that stands alone with them (28.25).
#'
#' @inheritSection game_actions Units out of play
#' @param state A game.
#' @param from,to Hex names.
#' @param guards Guard points; the guard units in the hex if `NULL`.
#' @param convoy A truck convoy that carries the prisoners, or `NULL`.
#' @param unit Unit number or name.
#' @param points Strength points.
#' @param guard A guard unit.
#' @param nation Nation of the escapees when they come back.
#' @param water Whether the escapees have water this stage.
#' @param hex Hex.
#'
#' @returns A game.
#' @family raiders and prisoners
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian")) |>
#'   add_custom_unit("Rifles", "Commonwealth", "C2004", strength_of("m", 6, "Commonwealth")) |>
#'   surrender_units("Foot", "commonwealth") |>
#'   form_guards("Rifles", 2) |>
#'   march_prisoners("C2004", "C2005")
#' game$prisoners
#'
#' # The free move right after the surrender, and guards that are not needed
#' camp <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 12, "Italian")) |>
#'   add_custom_unit("Rifles", "Commonwealth", "C2004", strength_of("m", 6, "Commonwealth")) |>
#'   surrender_units("Foot", "commonwealth")
#' move_prisoners_free(camp, "C2004", "C2001")$prisoners
#' guarded <- form_guards(camp, "Rifles", 2)
#' idle <- guarded
#' idle$prisoners <- idle$prisoners[0, ]
#' game_log(return_guards(idle, "Guards 1"), 1)[, c("case", "text")]
#' # The guards leave: the prisoners escape, walk a stage without water and are retaken
#' loose <- guarded |>
#'   edit_unit(c("Rifles", "Guards 1"), hex = "C2009") |>
#'   release_unguarded()
#' loose$prisoners
#' walked <- move_escapees(loose, "C2004", "C2104", water = FALSE)
#' walked$prisoners
#' caught <- walked |>
#'   edit_unit("Rifles", hex = "C2104") |>
#'   recapture_escapees("C2104")
#' game_log(caught, 4)[, c("case", "text")]
march_prisoners <- function(state, from, to, guards = NULL, convoy = NULL) {
  local_rulings(state)
  require_step(state, "truck convoy")
  from <- hex_id(from)
  to <- hex_id(to)
  limits <- prisoner_limits()
  row <- which(state$prisoners$hex == from & state$prisoners$side %in% c("axis", "commonwealth"))
  require_rule(length(row) > 0, "28.13", paste("There are no prisoners in", from))
  row <- row[state$prisoners$side[row] == state$prisoners$side[row[1]]]
  held_here <- state$prisoners[row, ]
  group <- camps(held_here)
  require_rule(get_mark(state, from, "prisoners marched") == 0, "28.13", "Prisoners never exceed their eight capability points.")
  escort <- guard_units(state, from, group$side)
  watch <- guards %||% sum(escort$toe)
  foes <- unique(state$units$hex[state$units$active & state$units$side != group$side])
  mover <- "foot"
  budget <- limits$cpa
  if (!is.null(convoy)) {
    trucks <- unit_in_play(state, convoy)
    room <- 0.5 * trucks$light + trucks$medium + 2 * trucks$heavy
    require_rule(trucks$category == "truck" && trucks$side == group$side && trucks$hex == from && room >= group$points + watch, "28.18",
                 "The trucks cannot carry these prisoners and their guards.")
    require_own_counter(state, trucks$unit_id)
    mover <- unit_mover(state, trucks$unit_id)
    budget <- unit_cpa(state, trucks$unit_id) - trucks$cp_spent
  }
  box <- group$side == "axis" && to == "Sirte" && from == hex_id("A2802")
  path <- if (box) character() else cheapest_path(state$map, from, to, avoid = foes, mover = mover, weather = state$weather)
  cost <- if (box) budget else if (length(path) == 0) Inf else sum(path_cost(state$map, path, mover, state$weather)$cp)
  require_rule(cost <= budget, "28.13", paste("Prisoners move at most", budget, "points;", to, "costs", cost))
  care <- prisoner_care(group$points, watch, TRUE)
  moved <- group$points - care$escaped
  held <- sum(state$prisoners$points[state$prisoners$hex == to & state$prisoners$side == group$side])
  exits <- if (group$side == "axis") "Sirte" else c("Cairo", "Alexandria", hex_id(unlist(locations$hex[locations$place %in% c("Cairo", "Alexandria")])))
  require_rule(to %in% exits || held + moved <= limits$max_per_hex, "28.14", paste("No more than", limits$max_per_hex, "prisoner points fit in", to))
  state$prisoners <- state$prisoners[-row, ]
  if (!is.null(convoy)) state <- spend_cp(state, trucks$unit_id, cost) |> set_units(trucks$unit_id, hex = if (box) from else to)
  if (is.null(guards) && nrow(escort) > 0) state <- spend_cp(state, escort$unit_id, min(cost, limits$guard_cpa)) |> set_units(escort$unit_id, hex = if (box) from else to)
  state <- note(state, "28.13", moved, " prisoner points march to ", to, "; ", care$escaped, " escape")
  away <- first_points(held_here$points, care$escaped)
  for (i in which(away > 0)) state <- free_prisoners(state, from, group$side, away[i], held_here[["nation"]][i])
  if (to %in% exits) return(note(state, "28.16", "they leave the game"))
  state$prisoners <- bind_rows(state$prisoners, mutate(held_here, hex = .env$to, points = .data$points - .env$away, guards = c(.env$watch, rep(0, nrow(held_here) - 1)))) |>
    join_prisoners()
  set_mark(state, to, "prisoners marched", 1, until = "stage") |>
    set_mark(to, "prisoners cp", if (is.null(convoy)) cost else 0, until = "stage")
}

camps <- function(prisoners) summarise(prisoners, points = sum(.data$points), guards = sum(.data$guards), .by = c("hex", "side"))

join_prisoners <- function(prisoners) {
  prisoners |>
    summarise(points = sum(.data$points), guards = sum(.data$guards), .by = any_of(c("hex", "side", "nation"))) |>
    filter(.data$points > 0) |>
    select(all_of(names(prisoners)))
}

first_points <- function(points, n) pmin(points, pmax(0, n - (cumsum(points) - points)))

prisoner_nation <- function(nation, owner) (nation %||% NA) %|NA|% if (owner == "commonwealth") "Commonwealth" else "Italian"

guard_units <- function(state, hex, side) {
  units <- filter(state$units, .data$active, .data$hex == .env$hex, .data$side == .env$side, str_starts(.data$name, "Guards "))
  mutate(units, toe = map_dbl(.data$unit_id, \(id) sum(strength_in(state, id)$toe)))
}

free_prisoners <- function(state, hex, captor, points, nation = NULL) {
  owner <- other_side(captor)
  friends <- unique(state$units$hex[state$units$active & state$units$side == owner])
  near <- if (hex %in% state$map$hexes$hex) reachable_hexes(state$map, hex, prisoner_limits()$cpa, mover = "foot", weather = state$weather)$hex else hex
  state <- note(state, "28.23", points, " prisoner points escape in ", hex)
  if (any(friends %in% near)) return(return_escapees(state, prisoner_nation(nation, owner), points))
  state$prisoners <- bind_rows(state$prisoners, tibble(hex = hex, side = paste("escaped from", captor), nation = nation %||% NA_character_, points = points, guards = 0)) |>
    join_prisoners()
  state
}

return_escapees <- function(state, nation, points) {
  due <- state$clock$turn + prisoner_limits()$return_turns
  state$pool <- bind_rows(state$pool, tibble(nation = nation, item = "Infantry", points = points, arrives_turn = due, arrived = FALSE, lane = 0, lost = 0))
  note(state, "28.24", points, " escapees reach friendly units and return as replacement points in game-turn ", due)
}

#' @rdname march_prisoners
#' @export
move_prisoners_free <- function(state, from, to) {
  local_rulings(state)
  from <- hex_id(from)
  to <- hex_id(to)
  limits <- prisoner_limits()
  row <- which(state$prisoners$hex == from & state$prisoners$side %in% c("axis", "commonwealth"))
  require_rule(length(row) > 0, "28.12", paste("There are no prisoners in", from))
  row <- row[state$prisoners$side[row] == state$prisoners$side[row[1]]]
  group <- camps(state$prisoners[row, ])
  require_rule(get_mark(state, from, "prisoners placed") == 0 && get_mark(state, from, "prisoners marched") == 0, "28.12",
               "The free move is made once, right after the surrender.")
  closed <- unique(c(state$units$hex[state$units$active & state$units$side != group$side], enemy_controlled(state, group$side)))
  require_rule(!to %in% closed && hexes_within(state, from, to, limits$free_hexes, closed, "foot"), "28.12",
               paste("Prisoners move three hexes, clear of the enemy and of impassable ground, not to", to))
  require_rule(get_mark(state, from, "prisoners taken") > 0, "28.12", "The free move is made right after the surrender.")
  held <- sum(state$prisoners$points[state$prisoners$hex == to & state$prisoners$side == group$side])
  require_rule(from == to || held + group$points <= limits$max_per_hex, "28.14", paste("No more than", limits$max_per_hex, "prisoner points fit in", to))
  state$prisoners$hex[row] <- to
  state$prisoners <- join_prisoners(state$prisoners)
  set_mark(state, to, "prisoners placed", 1, until = "stage") |>
    note("28.12", group$points, " prisoner points are moved from ", from, " to ", to)
}

#' @rdname march_prisoners
#' @export
form_guards <- function(state, unit, points = 1) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  limits <- prisoner_limits()
  table <- strength_in(state, me$unit_id)
  require_rule(me$category == "infantry" && sum(table$toe[table$class == "infantry"]) >= points, "28.22", paste(me$name, "cannot give", points, "guard points."))
  serial <- sum(str_starts(state$units$name, "Guards ")) + 1
  guard <- bind_rows(strength_of()[0, ], tibble(model = "guard", class = "infantry", toe = points, close_assault_attack = limits$guard_attack,
                                                 close_assault_defense = limits$guard_defence, cpa = limits$guard_cpa))
  state <- lose_points(state, me$unit_id, points) |>
    add_custom_unit(paste("Guards", serial), me$nation, me$hex, guard, "infantry", 0, me$basic_morale)
  id <- tail(state$units$unit_id, 1)
  state |>
    set_units(id, morale = me$morale) |>
    set_mark(id, "guards of", me$unit_id, until = "game") |>
    note("28.22", me$name, " forms ", points, " guard points")
}

#' @rdname march_prisoners
#' @export
return_guards <- function(state, guard) {
  local_rulings(state)
  me <- unit_in_play(state, guard)
  origin <- get_mark(state, me$unit_id, "guards of", missing = NA)
  require_rule(str_starts(me$name, "Guards ") && me$active && !is.na(origin), "28.22", paste(me$name, "is no guard unit."))
  home <- unit_of(state, origin)
  used <- any(state$prisoners$hex == me$hex & state$prisoners$side == me$side & state$prisoners$points > 0)
  require_rule(home$active && home$hex == me$hex && !used, "28.22", "Unused guards go back to their unit in its hex.")
  points <- sum(strength_in(state, me$unit_id)$toe)
  row <- which(state$strength$unit_id == home$unit_id & state$strength$class == "infantry")[1]
  state$strength$toe[row] <- state$strength$toe[row] + points
  state$strength$toe[state$strength$unit_id == me$unit_id] <- 0
  give_trucks(state, me$unit_id, home$unit_id) |>
    leave_play(me$unit_id) |>
    note("28.22", points, " guard points go back to ", home$name)
}

#' @rdname march_prisoners
#' @export
release_unguarded <- function(state, nation = NULL) {
  local_rulings(state)
  rows <- which(state$prisoners$side %in% c("axis", "commonwealth") & state$prisoners$points > 0)
  if (length(rows) == 0) return(state)
  held <- state$prisoners[rows, ]
  state$prisoners <- state$prisoners[-rows, ]
  sites <- camps(held)
  for (i in seq_len(nrow(sites))) {
    group <- sites[i, ]
    here <- held[held$hex == group$hex & held$side == group$side, ]
    units_used <- any(str_starts(state$units$name, "Guards ") & state$units$side == group$side)
    watch <- if (units_used) sum(guard_units(state, group$hex, group$side)$toe) else group$guards
    gone <- prisoner_care(group$points, watch, FALSE)$escaped
    away <- first_points(here$points, gone)
    left <- mutate(here, points = .data$points - .env$away) |> filter(.data$points > 0)
    if (nrow(left) > 0) state$prisoners <- bind_rows(state$prisoners, mutate(left, guards = c(.env$watch, rep(0, nrow(left) - 1))))
    for (k in which(away > 0)) state <- free_prisoners(state, group$hex, group$side, away[k], nation %||% here[["nation"]][k])
  }
  state
}

#' @rdname march_prisoners
#' @export
move_escapees <- function(state, from, to, water = TRUE, nation = NULL) {
  local_rulings(state)
  require_step(state, "truck convoy")
  from <- hex_id(from)
  to <- hex_id(to)
  row <- which(state$prisoners$hex == from & str_starts(state$prisoners$side, "escaped from "))
  require_rule(length(row) > 0, "28.24", paste("There are no escapees in", from))
  row <- row[1]
  group <- state$prisoners[row, ]
  captor <- str_remove(group$side, "^escaped from ")
  owner <- other_side(captor)
  require_rule(get_mark(state, from, "escapees moved") == 0, "28.24", "Escapees move once in a stage.")
  foes <- unique(state$units$hex[state$units$active & state$units$side == captor])
  path <- if (from == to) from else cheapest_path(state$map, from, to, avoid = foes, mover = "foot", weather = state$weather)
  cost <- if (length(path) == 0) Inf else sum(path_cost(state$map, path, "foot", state$weather)$cp)
  require_rule(cost <= prisoner_limits()$cpa, "28.24", paste("Escapees move at most eight points;", to, "costs", cost))
  left <- group$points - if (water) 0 else escapee_losses(group$points)
  if (!water) state <- note(state, "28.24", "escapees without water lose ", group$points - left, " points")
  state$prisoners <- state$prisoners[-row, ]
  if (left <= 0) return(state)
  spot <- state$map$hexes[match(to, state$map$hexes$hex), ]
  friends <- any(state$units$active & state$units$side == owner & state$units$hex == to)
  if (friends || (spot$place %in% "major city" && !to %in% foes)) {
    return(return_escapees(state, prisoner_nation(nation %||% group[["nation"]], owner), left))
  }
  state$prisoners <- bind_rows(state$prisoners, mutate(group, hex = .env$to, points = .env$left, guards = 0))
  set_mark(state, to, "escapees moved", 1, until = "stage") |>
    note("28.24", left, " escapees walk from ", from, " to ", to)
}

#' @rdname march_prisoners
#' @export
recapture_escapees <- function(state, hex) {
  local_rulings(state)
  hex <- hex_id(hex)
  row <- which(state$prisoners$hex == hex & str_starts(state$prisoners$side, "escaped from "))
  require_rule(length(row) > 0, "28.25", paste("There are no escapees in", hex))
  captor <- str_remove(state$prisoners$side[row[1]], "^escaped from ")
  here <- filter(state$units, .data$active, .data$hex == .env$hex)
  require_rule(escapees_recaptured(any(here$side == captor), !any(here$side != captor)), "28.25",
               "Escapees are retaken by an enemy unit that enters a hex where they are alone.")
  state$prisoners$side[row] <- captor
  note(state, "28.25", sum(state$prisoners$points[row]), " escapees are recaptured in ", hex)
}
