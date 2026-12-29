#' Sequence of play
#'
#' `sequence_of_play()` lists the steps of a game-turn (5.2, 33.0, 48.0).
#' `current_step()` tells where a game is. `advance()` moves to the next step and does
#' what the rules do there without a choice: initiative, weather, spillage, use of
#' stores and the changes at the end of a stage. `advance_to()` goes on to a named
#' step. `choose_player_a()` is the initiative declaration (7.15).
#' `repeat_movement()` starts another round of movement and combat (8.22).
#'
#' A game starts on its first step, so what that step does without a choice is
#' done when the step is left: the initiative of the first game-turn is rolled
#' if no scenario has set it (7.14, 7.15), also when the game starts in a later
#' stage, and the holder is player A unless [choose_player_a()] said otherwise
#' (7.11). In every game-turn that starts with the Rommel counter on the maps
#' the Axis player rolls two dice: on a 12 Rommel is in Germany, the counter is
#' off the maps for the game-turn and the Axis rating is 3; he is back in the
#' hex he left at the start of the next game-turn, before the dice are rolled
#' again (31.0, ruling F136). Under reading B of F136 the Axis player may name
#' another Axis unit with `rommel_returns_to()` while Rommel is away, and he
#' comes back in the hex of that unit. On leaving the breakdown segment every unit of
#' both sides that owes a breakdown check gets it (21.24, 21.26; segment 2 of
#' the movement and combat phase in 5.2, 33.0 and 48.0). A sandstorm undoes a
#' fifth of the refits on the airfields it covers as soon as the weather is
#' known, when the air game is played (29.47, 38.37).
#'
#' What the rules do without a choice is done by `advance()` itself. When the
#' first step of a scenario is left, everything the set-up requires must have
#' been placed (59.2), and the units that begin the game stacked with Rommel are
#' marked as at the start of every operations stage (31.0). The stacking limits
#' are tested at the end of a movement segment for the hexes of the phasing
#' side (9.3, 9.14, 9.31); a hex that the printed set-up of a scenario fills
#' beyond its limit is left alone until a unit joins or leaves it, unless
#' ruling F160 is set to `"B"` (9.31, 9.32). Leaving the close assault segment
#' with an enemy hex that had to be attacked and was not, the units that the
#' terrain barred from the assault fall back (10.36, 15.34, ruling F13). For a
#' unit that could have attacked the documentation names no consequence and
#' open point F144 has no default: the unmet duty is logged with case 10.31
#' and nothing else happens, unless ruling F144 is set (`"A"` the unit falls
#' back like the others, `"B"` the segment cannot be left). Entering the
#' naval convoy arrival phase the log names the units, replacement points and
#' pilots that are due: they land with [arrive()], the player's action, because
#' the place of arrival is his to name (20.12, 20.14, 20.15, 34.83). Entering the
#' tactical maintenance of planes the ground support units draw their upkeep,
#' in the first operations stage with the stores point of the game-turn
#' (35.14, ruling F162). In the first convoy stage of a month both sides lose trucks when
#' the air game is not played (32.57, 58.42; with the air game 47.51 leaves
#' them to the planes). At the end of an operations stage, before the
#' capability points are cleared, the projects are worked on (24.12, 52.2) and a
#' unit that trained and then spent capability points loses the stage of
#' training (17.33); ships that bombarded go to Alexandria (30.25). Once the last
#' stage of a scenario is over `advance()` returns the game as it is, with a
#' note, and `advance_to()` stops there (59.0).
#'
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F72 (inferred): How long does initiative last in the Crusader and Alamein scenarios? Played, reading
#'   B: one operations stage (62.7, 63.6). Reading A: a whole game-turn (7.12).
#' @param logistics,air Whether these games are played.
#' @param state A game.
#' @param key Name of a step in the column `key`.
#' @param side Side, or for `advance_to()` the phasing side to stop at.
#' @param rolls Dice for the step reached: pairs for the initiative; for the weather
#'   two dice (11 to 66) and a die.
#' @param leaving Dice for what the step that is left does without a choice: for
#'   the breakdown segment two dice (11 to 66) for each vehicle type of each unit
#'   checked, trucks last, used again from the first for every unit.
#'   Leaving the first step of a game they are the dice of the initiative
#'   (7.14); there `rolls` serve if `leaving` is not given.
#' @param recall Two dice for the recall of Rommel at the start of a game-turn
#'   (31.0).
#' @param paths Retreat paths by unit name for units that leave the close
#'   assault segment without having attacked as they had to (10.36), as in
#'   [settle_duty()].
#' @param player_a Side that plays first.
#'
#' @returns A tibble or a game.
#' @family sequence of play
#' @export
#' @examples
#' sequence_of_play(logistics = TRUE)
#' game <- game_new(turn = 30) |>
#'   advance_to("weather")
#' game
#' game_log(game)
#' current_step(game)[, c("step", "key", "phase", "stage")]
#' # The first step is left with the dice of the initiative given
#' first <- advance(game_new(turn = 30), leaving = c(6, 1))
#' game_log(first)
#' # Player A is named in the declaration step. In the release step the phasing
#' # player starts another round of movement and combat.
#' game <- game_new(turn = 30) |>
#'   advance_to("declaration") |>
#'   choose_player_a("commonwealth") |>
#'   advance_to("release")
#' current_step(game)[, c("key", "player", "side")]
#' current_step(repeat_movement(game))[, c("key", "player", "side")]
#' # Rommel is recalled to Germany (31.0). Under reading B of F136 the Axis
#' # player names the unit he comes back to
#' away <- game_new(example_map(), turn = 50) |>
#'   add_custom_unit("Rommel", "German", "C2004", category = "leader") |>
#'   add_custom_unit("Recce", "German", "C2006", strength_of("Pz III H", 2)) |>
#'   advance(rolls = c(1, 1), recall = c(6, 6))
#' named <- set_rulings(away, F136 = "B") |>
#'   rommel_returns_to("Recce")
#' tail(game_log(named), 1)
sequence_of_play <- function(logistics = FALSE, air = FALSE) {
  key <- paste(logistics, air)
  if (is.null(sequence_cache[[key]])) sequence_cache[[key]] <- build_sequence(logistics, air)
  sequence_cache[[key]]
}

sequence_cache <- new.env(parent = emptyenv())

build_sequence <- function(logistics = FALSE, air = FALSE) {
  games <- c("all", if (air) "air", if (logistics) "logistics")
  steps <- filter(sequence_steps, .data$game %in% games)
  part <- function(name, player = NA_character_) {
    steps |>
      filter(.data$part == name) |>
      transmute(key = .data$key, phase = .data$phase, segment = .data$segment, player = player, printed = .data$printed)
  }
  stage <- bind_rows(part("stage"), part("half", "A"), part("half", "B"), part("stage end"))
  bind_rows(mutate(part("before"), stage = 0), map(1:3, \(s) mutate(stage, stage = s)) |> list_rbind(), mutate(part("after"), stage = 4)) |>
    mutate(step = row_number(), .before = 1)
}

#' @rdname sequence_of_play
#' @export
current_step <- function(state) {
  local_rulings(state)
  row <- pick_rows(sequence_of_play(state$options$logistics, state$options$air), state$clock$step)
  a <- state$clock$player_a
  row$side <- if (is.na(row$player) || is.na(a)) NA_character_ else if (row$player == "A") a else other_side(a)
  row
}

phasing_side <- function(state) current_step(state)$side

#' @rdname sequence_of_play
#' @export
advance <- function(state, rolls = NULL, leaving = NULL, recall = NULL, paths = list()) {
  local_rulings(state)
  if (scenario_over(state)) return(scenario_ended(state))
  if (current_step(state)$key == "initiative" && is.null(leaving)) leaving <- rolls
  state <- leave_step(state, leaving, recall, paths)
  last_step <- nrow(sequence_of_play(state$options$logistics, state$options$air))
  if (state$clock$step == last_step) {
    state$clock$turn <- state$clock$turn + 1
    state$clock$step <- 1
  } else {
    state$clock$step <- state$clock$step + 1
  }
  state$clock$stage <- current_step(state)$stage
  if (current_step(state)$key == "rail" && !phasing_side(state) %in% "commonwealth") return(advance(state, rolls, recall = recall))
  enter_step(state, rolls, recall)
}

#' @rdname sequence_of_play
#' @export
advance_to <- function(state, key = "movement", side = NULL) {
  local_rulings(state)
  repeat {
    state <- advance(state)
    now <- current_step(state)
    if (now$key == key && (is.null(side) || now$side %in% side)) return(state)
    if (scenario_over(state)) return(scenario_ended(state))
  }
}

#' @rdname sequence_of_play
#' @export
choose_player_a <- function(state, player_a = "commonwealth") {
  local_rulings(state)
  require_step(state, "declaration")
  require_rule(player_a %in% c("axis", "commonwealth"), "7.16", paste(player_a, "is no side."))
  require_rule(is.na(state$clock$player_a), "7.11", "The order of the stage is chosen already.")
  state$clock$player_a <- player_a
  note(state, "7.15", player_a, " is player A")
}

#' @rdname sequence_of_play
#' @export
repeat_movement <- function(state) {
  local_rulings(state)
  require_step(state, "release")
  sequence <- sequence_of_play(state$options$logistics, state$options$air)
  state <- leave_step(state, again = TRUE) |> set_mark(phasing_side(state), "movement repeated", 1, "stage")
  state$clock$step <- max(which(sequence$key == "movement" & sequence$step < state$clock$step))
  enter_step(state, NULL)
}

leave_step <- function(state, rolls = NULL, recall = NULL, paths = list(), again = FALSE) {
  now <- current_step(state)
  state <- start_game(state) |>
    lose_exposed()
  if (now$key == "initiative") state <- rommel_recall(state, recall)
  if (now$key == "air planning") require_withdrawals(state)
  if (now$key %in% c("initiative", "declaration") && is.na(state$clock$initiative)) state <- start_initiative(state, rolls, recall)
  if (now$key == "declaration" && is.na(state$clock$player_a)) state <- choose_player_a(state, state$clock$initiative %|NA|% "commonwealth")
  if (now$key == "water") state <- spend_water(state)
  if (now$key == "breakdown") state <- run_breakdowns(state, rolls)
  if (now$key %in% c("air maintenance", "strategic maintenance") && planes_out(state, now$key)) state <- return_planes(state)
  if (now$key == "movement") {
    state <- lapsed_setup_stacks(state)
    over <- movement_overstacks(state)
    require_rule(nrow(over) == 0, "9.31", paste("Too many units in", paste(over$hex, collapse = ", ")))
    side <- phasing_side(state)
    if (!is.na(side)) {
      mine <- filter(state$units, .data$active, .data$side == .env$side)
      foes <- unique(filter(state$units, .data$active, .data$side != .env$side)$hex)
      seen <- foes[on_map(foes)]
      close <- unique(mine$hex[on_map(mine$hex)])
      close <- close[map_lgl(close, \(h) any(hex_distance(rep(h, length(seen)), seen) <= 2))]
      near <- mine$hex %in% close
      state <- set_units(state, mine$unit_id, near_enemy = near, released = FALSE)
    }
  }
  if (now$key == "release") {
    ids <- state$units$unit_id[state$units$reserve == 1 & state$units$side %in% phasing_side(state)]
    state <- set_units(state, ids, reserve = 2)
    if (!again) state <- remove_dummy_minefields(state, phase_over = TRUE)
  }
  if (now$key == "movement") state <- remove_dummy_minefields(state) |> settle_marsh()
  if (now$key == "barrage") state <- resolve_barrages(state)
  if (now$key == "anti-armor") state <- resolve_anti_armor(state)
  if (now$key == "air combat") state <- meet_patrols(state)
  if (now$key == "assault") {
    # 10.31, 10.36: before end_combat(), which empties the record of what was attacked.
    if (!is.na(now$side) && length(unmet_duty(state)) > 0) state <- leave_duty(state, paths)
    state <- end_combat(state)
  }
  if (now$key == "arrival" && !state$options$air && !is.null(state$setup)) state <- remove_anti_air(state)
  state <- clear_marks(state, "segment")
  if (now$key == "stage end") state <- withdraw_formations(state) |> berth_commandos() |> clear_marks("stage")
  if (now$key == "turn end") state <- clear_marks(state, "turn")
  state
}

# What is done once, when the first step of a game is left: the set-up of a
# scenario must be complete (59.2), Rommel's stack is marked as at the start of
# a stage (31.0) and the stacks the printed set-up puts over the limit are noted.
start_game <- function(state) {
  if (get_mark(state, "game", "started") > 0) return(state)
  scenario <- get_mark(state, "game", "setup open") > 0 && !is.null(state$setup)
  if (scenario) require_setup_complete(state)
  if (scenario && state$options$air) require_rule(axis_basing_ok(state), if (state$options$setup_group == 4) "63.46" else "43.1", "The Axis planes are not divided between Africa and the Mediterranean as required.")
  state <- set_mark(state, "game", "started", 1, "game") |>
    mark_rommel_stack() |>
    berth_commandos(raid_stage(state) - 1)
  if (scenario && !state$options$air) state <- remove_anti_air(state)
  if (scenario) mark_setup_stacks(start_tanks(start_rails(state))) else state
}

setup_stack <- "set-up stack"

mark_setup_stacks <- function(state, hexes = NULL) {
  over <- overstacked(state)
  if (!is.null(hexes)) over <- over[over$hex %in% hexes, ]
  for (i in seq_len(nrow(over))) {
    here <- state$units$unit_id[state$units$active & state$units$hex == over$hex[i]]
    state <- set_mark(state, here, setup_stack, match(over$hex[i], state$map$hexes$hex), "game") |>
      set_mark(over$hex[i], setup_stack, over$total[i], "game")
  }
  state
}

setup_stack_stands <- function(state, hex) {
  points <- get_mark(state, hex, setup_stack, NA)
  if (is.na(points)) return(FALSE)
  rows <- filter(state$marks, .data$mark == .env$setup_stack, !on_map(.data$subject), .data$value == match(.env$hex, state$map$hexes$hex))
  first <- filter(state$units, .data$active, as.character(.data$unit_id) %in% rows$subject)
  here <- filter(state$units, .data$active, .data$hex == .env$hex)
  all(here$unit_id[here$stacking > 0] %in% first$unit_id) && stack_points(state, hex) <= points
}

# A set-up stack that a unit has joined is a stack like any other from then on; a unit that has left it joins it when it comes back.
# A stack that grows because the headquarters it was attached to is lost has not stopped either, see leave_play().
lapsed_setup_stacks <- function(state) {
  hexes <- filter(state$marks, .data$mark == .env$setup_stack, on_map(.data$subject))$subject
  gone <- hexes[!map_lgl(hexes, \(hex) setup_stack_stands(state, hex))]
  first <- filter(state$marks, .data$mark == .env$setup_stack, !on_map(.data$subject))
  left <- first$subject[!state$units$hex[match(first$subject, state$units$unit_id)] %in% state$map$hexes$hex[first$value]]
  for (hex in setdiff(hexes, gone)) state <- set_mark(state, hex, setup_stack, stack_points(state, hex), "game")
  state$marks <- filter(state$marks, !(.data$mark == .env$setup_stack & .data$subject %in% left))
  if (length(gone) == 0) return(state)
  state$marks <- filter(state$marks, !(.data$mark == .env$setup_stack &
                                         (.data$subject %in% gone | (!on_map(.data$subject) & .data$value %in% match(gone, state$map$hexes$hex)))))
  state
}

# 9.3, 9.14, 9.31: the hexes that hold the phasing side over the limit at the end
# of its movement segment. 9.31 and 9.32 forbid ending a move over the limit, so
# under F160 A a stack printed in the set-up stands until it changes.
movement_overstacks <- function(state) {
  over <- overstacked(state)
  side <- phasing_side(state)
  if (nrow(over) == 0) return(over)
  if (!is.na(side)) over <- over[over$hex %in% state$units$hex[state$units$active & state$units$side == side], ]
  if (ruling_or("F160", "A") == "B") return(over)
  over[is.na(get_mark(state, over$hex, setup_stack, NA)), ]
}

# 10.31, 10.36, F144: the units that owed an attack when the close assault segment is left. A unit that the
# terrain barred from the assault could not meet the duty and falls back under F13 (10.36#1, 15.34). For a
# unit that could have attacked and did not no case gives a consequence: open point F144 has no default, so
# without a ruling the unmet duty is logged and nothing else happens. Reading A sends it back like the other
# units; reading B does not let the combat end.
leave_duty <- function(state, paths = list()) {
  choice <- active_rulings()[["F144"]] %||% NA_character_
  if (choice %in% "A") return(settle_duty(state, paths))
  side <- phasing_side(state)
  able <- integer()
  for (hex in unmet_duty(state)) {
    zone <- zone_alone(state, hex, side)
    owing <- filter(state$units, .data$active, .data$side == .env$side, .data$hex %in% .env$zone, must_attack(.data$category, .data$pinned))
    ground <- hex_terrain(state$map, hex)
    barred <- map_lgl(seq_len(nrow(owing)), \(i) {
      motorized <- unit_mover(state, owing$unit_id[i]) != "foot" && !owing$category[i] %in% "infantry"
      hexes_adjacent(owing$hex[i], hex) && assault_barred(ground, hexside(state$map, owing$hex[i], hex)$feature, motorized, hex_terrain(state$map, owing$hex[i]))
    })
    free <- owing[!barred & !owing$unit_id %in% able, ]
    if (nrow(free) == 0) next
    require_rule(!choice %in% "B", "10.31", paste0("The enemy in ", hex, " must be attacked by ", paste(free$name, collapse = ", "),
                                                  " before the combat ends (ruling F144 B)."))
    able <- c(able, free$unit_id)
    state <- note(state, "10.31", "the enemy in ", hex, " was not attacked by ", paste(free$name, collapse = ", "),
                  ", which could have attacked; no case gives a consequence (open point F144 has no ruling)")
  }
  if (length(able) == 0) return(settle_duty(state, paths))
  # settle_duty() takes no list of units: the units that could have attacked are set aside as pinned for the call (10.32)
  rows <- match(able, state$units$unit_id)
  was <- state$units$pinned[rows]
  state$units$pinned[rows] <- TRUE
  state <- settle_duty(state, paths)
  state$units$pinned[match(able, state$units$unit_id)] <- was
  state
}

# A ruling whose open point is not in the data yet.
ruling_or <- function(flag, default) {
  tryCatch(ruling(flag), unknown_ruling = \(e) as.character(active_rulings()[[flag]] %||% default))
}

scenario_ended <- function(state) {
  if (get_mark(state, "game", "over") > 0) return(state)
  case <- scenario_list()$case[match(state$options$scenario, scenario_list()$name)]
  set_mark(state, "game", "over", 1, "game") |>
    note(case %|NA|% "59.0", "the last operations stage of the scenario is over; the game goes no further")
}

# 32.57, 58.42: the losses of the month, in its first convoy stage, when the air
# game is not played (47.51).
monthly_losses <- function(state) {
  if (isTRUE(state$options$air) || turn_date(state$clock$turn)$week != 1) return(state)
  for (side in c("commonwealth", "axis")) {
    trucks <- filter(state$units, .data$active, .data$side == .env$side)
    if (sum(trucks$light + trucks$medium + trucks$heavy) > 0 && get_mark(state, side, "truck losses taken") == 0) state <- monthly_truck_losses(state, side)
  }
  state
}

# 17.33: a stage in which the unit spent capability points is no stage of training.
interrupt_training <- function(state) {
  units <- state$units
  ids <- units$unit_id[units$active & units$cp_spent > 0 & get_mark(state, units$unit_id, "trained") > 0]
  for (id in ids) {
    me <- unit_of(state, id)
    gained <- me$training > 0 && me$training %% training_stages("morale") == 0
    state <- set_units(state, id, training = interrupted_training(me$training), morale = me$morale - as.numeric(gained)) |>
      note("17.33", me$name, " spent capability points: the stage is no stage of training")
  }
  state
}

# 17.33, F161: the interrupted stage does not count; under reading B the count of training stages starts again.
interrupted_training <- function(training) if (ruling("F161") == "B") 0 else max(training - 1, 0)

`%|NA|%` <- function(a, b) if (length(a) == 0 || is.na(a)) b else a

on_map <- function(hex) str_detect(hex, "^[A-E]\\d{4}$")

enter_step <- function(state, rolls, recall = NULL) {
  now <- current_step(state)
  switch(
    now$key,
    initiative = start_initiative(state, rolls, recall),
    `convoy schedule` = monthly_losses(state),
    `air maintenance` = supply_sgsus(state),
    # 35.14, F162: under reading B the ground support units owe their fuel and water at the strategic maintenance too.
    `strategic maintenance` = if (ruling("F162") == "B") supply_sgsus(state) else state,
    declaration = {
      state <- mark_rommel_stack(stage_events(state))
      state$clock$player_a <- NA_character_
      if (state$options$group %in% 3:4 && now$stage > 1 && ruling("F72") == "B") start_initiative(state, rolls) else state
    },
    weather = start_weather(state, rolls),
    stores = spend_stores(state),
    arrival = announce_arrivals(release_from_tripoli(land_convoys(state))),
    reorganization = selby_force(drop_refits(state), disband = TRUE),
    reserve = set_units(state, state$units$unit_id[state$units$side %in% now$side], near_enemy = TRUE),
    construction = finish_construction(state),
    `truck convoy` = keep_rolling_stock(state),
    maintenance = {
      state$vehicles$towed_phase <- FALSE
      state
    },
    `stage end` = end_stage(state),
    `turn end` = {
      if (isTRUE(state$options$setup_group == 5)) state <- track_capitals(state)
      check_raider_supply(state)
    },
    state
  )
}

start_initiative <- function(state, rolls, recall = NULL) {
  if (current_step(state)$key == "initiative") state <- rommel_recall(state, recall)
  if (!is.na(scenario_initiative(state))) return(apply_scenario_initiative(state))
  fighters <- combat_units(state, "axis")
  germans <- any(fighters$nation == "German" & on_map(fighters$hex))
  rommel <- any(state$units$name == "Rommel" & state$units$active & on_map(state$units$hex))
  side <- initiative(state$clock$turn, rommel, germans, raid_effect = get_mark(state, "axis", "initiative 3 until") >= state$clock$turn, rolls = rolls %||% roll_d6(40),
                     recalled = rommel_away(state))
  state$clock$initiative <- side
  note(state, "7.14", side, " has the initiative")
}

rommel_away <- function(state) get_mark(state, "Rommel", "in Germany") > 0

#' @rdname sequence_of_play
#' @param unit A unit of the Axis on the maps, by name or number.
#' @export
rommel_returns_to <- function(state, unit) {
  local_rulings(state)
  require_rule(ruling("F136") == "B", "31.0", "Rommel returns to the hex he left unless ruling F136 is B.")
  require_rule(rommel_away(state), "31.0", "Rommel is not in Germany.")
  me <- pick_rows(state$units, match(find_unit(state, unit), state$units$unit_id))
  require_rule(me$side == "axis" && me$active && on_map(me$hex), "31.0", paste(me$name, "is no Axis unit on the maps."))
  state$marks <- filter(state$marks, .data$mark != "Rommel returns")
  set_mark(state, me$hex, "Rommel returns", state$clock$turn, "game") |>
    note("31.0", "Rommel will return to ", me$name, " in ", me$hex)
}

rommel_recall <- function(state, recall = NULL) {
  if (get_mark(state, "Rommel", "recall rolled") > 0) return(state)
  left <- filter(state$marks, .data$mark == "Rommel left")
  gone <- which(state$units$name == "Rommel" & state$units$active & state$units$hex == "Germany")
  if (nrow(left) > 0 && length(gone) > 0) {
    chosen <- filter(state$marks, .data$mark == "Rommel returns")$subject
    back <- if (ruling("F136") == "B" && length(chosen) > 0) chosen[1] else left$subject[1]
    state$units$hex[gone] <- back
    state <- note(state, "31.0", "Rommel is back from Germany in ", back)
  }
  state$marks <- filter(state$marks, !.data$mark %in% c("Rommel left", "Rommel returns"))
  here <- which(state$units$name == "Rommel" & state$units$active & on_map(state$units$hex))
  if (length(here) == 0) return(state)
  dice <- recall %||% roll_d6(2)
  state <- set_mark(state, "Rommel", "recall rolled", 1, "turn")
  if (sum(dice[1:2]) < 12) return(state)
  state <- set_mark(state, state$units$hex[here[1]], "Rommel left", state$clock$turn, "game") |>
    set_mark("Rommel", "in Germany", 1, "turn")
  state$units$hex[here] <- "Germany"
  note(state, "31.0", "Rommel is in Germany for this game-turn; the Axis initiative rating is 3")
}

run_breakdowns <- function(state, rolls = NULL) {
  units <- state$units
  due <- units$unit_id[units$active & on_map(units$hex) & needs_breakdown_check(units$bp, units$bp_checked)]
  if (length(due) == 0) return(clear_starts(state))
  state <- note(state, "21.24", length(due), " units that stopped are checked for breakdown")
  places <- units$hex[match(due, units$unit_id)]
  for (hex in unique(places)) state <- check_breakdowns(state, due[places == hex], rolls)
  clear_starts(state)
}

clear_starts <- function(state) {
  state$marks <- pick_rows(state$marks, which(state$marks$mark != "began to move"))
  state
}

start_weather <- function(state, rolls) {
  state$weather <- weather_roll(state$clock$turn, if (is.null(rolls)) roll_d66() else rolls[1], if (length(rolls) < 2) roll_d6() else rolls[2])
  state <- note(state, "29.6", "weather: ", state$weather$kind)
  if (state$options$logistics && state$weather$kind == "hot") {
    loses <- evaporates(state, hot = TRUE)
    state$supplies <- mutate(state$supplies, fuel = if_else(loses, map_dbl(.data$fuel, \(x) evaporate(x, hot = TRUE)), .data$fuel),
                             water = if_else(loses, map_dbl(.data$water, \(x) evaporate(x, hot = TRUE)), .data$water))
    state <- note(state, "49.3", "hot weather takes 5% of the fuel and water in dumps and trucks")
  }
  if (state$weather$kind == "rainstorm") {
    dry <- state$works$kind == "depleted well" & str_sub(state$works$hex, 1, 1) %in% state$weather$sections
    state$works <- state$works[!dry, ]
  }
  if (isTRUE(state$options$air) && state$weather$kind == "sandstorm") state <- storm_refits(state)
  state
}

end_stage <- function(state) {
  # 17.33 and the projects (24.12, 52.2) read the capability points of the stage, so they come before
  # these are cleared. count_construction() counts the stage for every row of state$projects, the
  # pipelines of start_project() among them; work_projects() would count the same rows a second time.
  state <- interrupt_training(drop_refits(state))
  # 28.17, 28.23: prisoners whom nobody guards when the stage ends escape, not only those left in a retreat
  state <- count_construction(state) |>
    release_unguarded() |>
    clear_minefields() |>
    check_squadrons()
  # 62.32: whether 42 RTR moved in the stage before its tanks come
  if (3 %in% state$options$setup_group && state$clock$turn == 57 && state$clock$stage == 3) {
    state <- set_mark(state, state$units$unit_id[state$units$cp_moved > 0], "moved in last stage", 1, "game")
  }
  units <- state$units
  rested <- units$active & earns_idle_recovery(units$cp_spent, get_mark(state, units$unit_id, "trained") > 0,
                                               get_mark(state, units$unit_id, "by rail") > 0)
  state$units <- mutate(units, cohesion = if_else(.env$rested, idle_recovery(.data$cohesion), .data$cohesion), cp_spent = 0, cp_moved = 0,
                        engaged = FALSE, pinned = FALSE, air_pinned = FALSE, reserve = 0, released = FALSE, assaults = 0, bp = 0, bp_checked = 0,
                        patrolled = FALSE, moved_now = FALSE, halted = FALSE)
  state$vehicles$towed_stage <- FALSE
  state$ships <- mutate(state$ships, at_sea = if_else(.data$hex %in% c("Alexandria", "Valletta"), .data$at_sea, .data$at_sea + 1),
                        in_port = if_else(.data$hex %in% c("Alexandria", "Valletta"), .data$in_port + 1, 0), fired = FALSE)
  # 30.25: after the count, so the stage of the bombardment is a stage at sea and none in port (30.16).
  state <- recall_ships(state)
  state$ports <- mutate(state$ports, level = pmap_dbl(list(.data$port, .data$level, .data$blocked, .data$bombed), \(p, l, b, hit) port_recovery(p, l, b, hit)), bombed = FALSE)
  note(state, "6.24", "stage ends; ", sum(rested), " idle units recover")
}

#' Stacking in a game
#'
#' `overstacked()` lists the hexes of a game that hold more stacking points than
#' the terrain allows (9.14, 9.31) or more than five unattached units of no
#' stacking points (9.25), counted by [stack_points()] and [stack_ok()].
#'
#' @param state A game.
#'
#' @returns A tibble with `hex`, `total` and `limit`, empty if all is well.
#' @family game state
#' @export
#' @examples
#' overstacked(game_new())
overstacked <- function(state) {
  local_rulings(state)
  hexes <- unique(state$units$hex[which(state$units$active & on_map(state$units$hex) & state$units$hex %in% state$map$hexes$hex)])
  if (length(hexes) == 0) return(tibble(hex = character(), total = numeric(), limit = numeric()))
  on <- pick_rows(state$units, which(state$units$active & state$units$hex %in% hexes))
  place <- match(on$hex, hexes)
  row <- match(state$strength$unit_id, on$unit_id[on$category == "replacement"])
  spare <- sum_by(state$strength$toe[!is.na(row)], place[on$category == "replacement"][row[!is.na(row)]], length(hexes))
  most <- sum_by(on$stacking, place, length(hexes)) + ceiling(spare / 5)
  limit <- stacking_limit(state$map$hexes$terrain[match(hexes, state$map$hexes$hex)])
  doubt <- !(most <= limit) %in% TRUE | tabulate(place[on$stacking <= 1], length(hexes)) > 5
  over <- hexes[doubt]
  over <- over[!map_lgl(over, \(hex) stack_ok(state, hex))]
  tibble(hex = over, total = map_dbl(over, \(hex) stack_points(state, hex)),
         limit = stacking_limit(state$map$hexes$terrain[match(over, state$map$hexes$hex)]))
}
