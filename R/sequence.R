#' Sequence of play
#'
#' `sequence_of_play()` lists the steps of a game-turn (5.2, 33.0, 48.0).
#' `current_step()` tells where a game is. `advance()` moves to the next step and does
#' what the rules do there without a choice: initiative, weather, spillage, use of
#' stores and the changes at the end of a stage. `advance_to()` goes on to a named
#' step. `choose_player_a()` is the initiative declaration (7.15).
#' `repeat_movement()` starts another round of movement and combat (8.22).
#'
#' @param logistics,air Whether these games are played.
#' @param state A game.
#' @param key Name of a step in the column `key`.
#' @param side Side, or for `advance_to()` the phasing side to stop at.
#' @param rolls Dice for the step reached: pairs for the initiative; for the weather
#'   two dice (11 to 66) and a die.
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
  row <- sequence_of_play(state$options$logistics, state$options$air)[state$clock$step, ]
  a <- state$clock$player_a
  mutate(row, side = if (is.na(row$player) || is.na(a)) NA_character_ else if (row$player == "A") a else other_side(a))
}

phasing_side <- function(state) current_step(state)$side

#' @rdname sequence_of_play
#' @export
advance <- function(state, rolls = NULL) {
  local_rulings(state)
  state <- leave_step(state)
  last_step <- nrow(sequence_of_play(state$options$logistics, state$options$air))
  if (state$clock$step == last_step) {
    state$clock$turn <- state$clock$turn + 1
    state$clock$step <- 1
  } else {
    state$clock$step <- state$clock$step + 1
  }
  state$clock$stage <- current_step(state)$stage
  if (current_step(state)$key == "rail" && !phasing_side(state) %in% "commonwealth") return(advance(state, rolls))
  enter_step(state, rolls)
}

#' @rdname sequence_of_play
#' @export
advance_to <- function(state, key = "movement", side = NULL) {
  local_rulings(state)
  repeat {
    state <- advance(state)
    now <- current_step(state)
    if (now$key == key && (is.null(side) || now$side %in% side)) return(state)
  }
}

#' @rdname sequence_of_play
#' @export
choose_player_a <- function(state, player_a = "commonwealth") {
  local_rulings(state)
  require_step(state, "declaration")
  state$clock$player_a <- player_a
  note(state, "7.15", player_a, " is player A")
}

#' @rdname sequence_of_play
#' @export
repeat_movement <- function(state) {
  local_rulings(state)
  require_step(state, "release")
  sequence <- sequence_of_play(state$options$logistics, state$options$air)
  state <- leave_step(state)
  state$clock$step <- max(which(sequence$key == "movement" & sequence$step < state$clock$step))
  enter_step(state, NULL)
}

leave_step <- function(state) {
  now <- current_step(state)
  if (now$key == "declaration" && is.na(state$clock$player_a)) state <- choose_player_a(state, state$clock$initiative %|NA|% "commonwealth")
  if (now$key == "movement") {
    over <- overstacked(state)
    require_rule(nrow(over) == 0, "9.31", paste("Too many units in", paste(over$hex, collapse = ", ")))
    side <- phasing_side(state)
    if (!is.na(side)) {
      mine <- filter(state$units, .data$active, .data$side == .env$side)
      foes <- unique(filter(state$units, .data$active, .data$side != .env$side)$hex)
      near <- map_lgl(mine$hex, \(h) any(map_lgl(foes, \(f) isTRUE(on_map(h) && on_map(f) && hex_distance(h, f) <= 2))))
      state <- set_units(state, mine$unit_id, near_enemy = near, released = FALSE)
    }
  }
  if (now$key == "release") {
    ids <- state$units$unit_id[state$units$reserve == 1 & state$units$side %in% phasing_side(state)]
    state <- set_units(state, ids, reserve = 2)
  }
  if (now$key == "movement") state <- remove_dummy_minefields(state)
  if (now$key == "barrage") state <- resolve_barrages(state)
  if (now$key == "assault") state <- end_combat(state)
  state <- clear_marks(state, "segment")
  if (now$key == "stage end") state <- clear_marks(state, "stage")
  if (now$key == "turn end") state <- clear_marks(state, "turn")
  state
}

`%|NA|%` <- function(a, b) if (length(a) == 0 || is.na(a)) b else a

on_map <- function(hex) str_detect(hex, "^[A-E]\\d{4}$")

enter_step <- function(state, rolls) {
  now <- current_step(state)
  switch(
    now$key,
    initiative = start_initiative(state, rolls),
    declaration = {
      state <- stage_events(state)
      state$clock$player_a <- NA_character_
      if (state$options$group %in% 3:4 && now$stage > 1 && ruling("F72") == "B") start_initiative(state, rolls) else state
    },
    weather = start_weather(state, rolls),
    stores = spend_stores(state),
    water = spend_water(state),
    arrival = land_convoys(state),
    reserve = set_units(state, state$units$unit_id[state$units$side %in% now$side], near_enemy = TRUE),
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

start_initiative <- function(state, rolls) {
  if (!is.na(scenario_initiative(state))) return(apply_scenario_initiative(state))
  germans <- any(state$units$nation == "German" & state$units$active & on_map(state$units$hex))
  rommel <- any(state$units$name == "Rommel" & state$units$active & on_map(state$units$hex))
  side <- initiative(state$clock$turn, rommel, germans, raid_effect = get_mark(state, "axis", "initiative 3 until") >= state$clock$turn, rolls = rolls %||% roll_d6(40))
  state$clock$initiative <- side
  note(state, "7.14", side, " has the initiative")
}

start_weather <- function(state, rolls) {
  state$weather <- weather_roll(state$clock$turn, if (is.null(rolls)) roll_d66() else rolls[1], if (length(rolls) < 2) roll_d6() else rolls[2])
  state <- note(state, "29.6", "weather: ", state$weather$kind)
  if (state$options$logistics && state$weather$kind == "hot") {
    state$supplies <- mutate(state$supplies, fuel = map_dbl(.data$fuel, \(x) evaporate(x, hot = TRUE)),
                             water = map_dbl(.data$water, \(x) evaporate(x, hot = TRUE)))
    state <- note(state, "49.3", "hot weather takes 5% of all fuel and water")
  }
  if (state$weather$kind == "rainstorm") {
    dry <- state$works$kind == "depleted well" & str_sub(state$works$hex, 1, 1) %in% state$weather$sections
    state$works <- state$works[!dry, ]
  }
  state
}

end_stage <- function(state) {
  state <- progress_construction(state) |>
    clear_minefields() |>
    check_squadrons()
  units <- state$units
  rested <- units$active & earns_idle_recovery(units$cp_spent, get_mark(state, units$unit_id, "trained") > 0,
                                               get_mark(state, units$unit_id, "by rail") > 0)
  state$units <- mutate(units, cohesion = if_else(.env$rested, idle_recovery(.data$cohesion), .data$cohesion), cp_spent = 0, cp_moved = 0,
                        engaged = FALSE, pinned = FALSE, air_pinned = FALSE, reserve = 0, released = FALSE, assaults = 0, bp = 0, bp_checked = 0,
                        patrolled = FALSE, moved_now = FALSE, halted = FALSE)
  state$vehicles$towed_stage <- FALSE
  state$ships <- mutate(state$ships, at_sea = if_else(.data$hex %in% c("Alexandria", "Valletta"), .data$at_sea, .data$at_sea + 1),
                        in_port = if_else(.data$hex %in% c("Alexandria", "Valletta"), .data$in_port + 1, 0), fired = FALSE)
  state$ports <- mutate(state$ports, level = pmap_dbl(list(.data$port, .data$level, .data$blocked, .data$bombed), \(p, l, b, hit) port_recovery(p, l, b, hit)), bombed = FALSE)
  note(state, "6.24", "stage ends; ", sum(rested), " idle units recover")
}

#' Stacking in a game
#'
#' Hexes over the terrain limit (9.14, 9.31) or over the limit of zero-point
#' units (9.25), counted by [stack_points()] and [stack_ok()].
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
  hexes <- unique(filter(state$units, .data$active, on_map(.data$hex), .data$hex %in% state$map$hexes$hex)$hex)
  if (length(hexes) == 0) return(tibble(hex = character(), total = numeric(), limit = numeric()))
  over <- hexes[!map_lgl(hexes, \(hex) stack_ok(state, hex))]
  tibble(hex = over, total = map_dbl(over, \(hex) stack_points(state, hex)),
         limit = stacking_limit(state$map$hexes$terrain[match(over, state$map$hexes$hex)]))
}
