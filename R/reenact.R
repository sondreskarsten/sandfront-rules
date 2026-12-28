#' Historical reenactment
#'
#' `reenact_game()` plays a scenario along a script of what happened in the
#' campaign. The script is data: `history_script()` reads a folder with
#' `orders.csv` (one row for each historical order, with its date, game-turn,
#' operations stage, side, units, target, outcome, source and confidence),
#' `places.csv` (the hex of each place the orders name and how it was found),
#' `setup.csv` (where the truck points go that the set-up leaves to the player),
#' `checkpoints.csv` (who held a place at the end of a stage) and `front.csv`
#' (the place the Axis front had reached). Every order goes through the same
#' functions as an order of a player ([move_unit()], [fire_barrage()],
#' [close_assault()]), so the rules refuse what they refuse in any game, and
#' the result notes each refusal with its case. Nothing is written into the
#' game by hand.
#'
#' A script has four kinds of order. `move` sends the named units towards a
#' place, each as far as its capability points take it in a stage (8.0), on the
#' way [legal_moves()] finds, and goes on in later stages until they stand
#' within `within` hexes of it. `assault` brings the units next to the hex in
#' the movement segment and assaults it in the close assault segment (15.2);
#' its `outcome` is `destroyed` (no defender is left in play), `taken` (no
#' defender is left in the hex) or `held`. `barrage` fires the named guns at
#' the hex (12.3). `weather` names the weather of a stage (29.6).
#'
#' With `dice = "scripted"` the dice of a scripted order are chosen: for an
#' assault the two rolls of chart 15.79 and the two morale rolls of chart 17.4
#' are searched, one after the other over all 36 faces, for the outcome of the
#' script with the fewest losses of the side that won; for a barrage the roll
#' of chart 12.6; for the weather the roll of chart 29.61 and the die of chart
#' 29.7. Only faces the dice can show are tried, each by carrying the order
#' out on the game as it stands, and `overrides` lists every roll chosen with
#' its result. Where no face tried gives the outcome, the best result found is
#' played and the row says `reachable` `FALSE`; the search does not try every
#' combination of the rolls, so `FALSE` says not found, with the count in
#' `tried`. All other dice fall as the seed has them. With `dice = "live"` no
#' roll is chosen.
#'
#' What history does not order is left to the rules and to [random_player()]:
#' supply, convoys, planes, ships, construction, training and repair are its
#' orders, counted in `defaults` and not historical. Land units that the script
#' does not name stand still: the random player's moves, reactions, reserves,
#' barrages, assaults, patrols and reorganizations are not asked for.
#'
#' By default the game is the land game with the supply units of section 32
#' (`logistics` and `air` `FALSE`). Its set-up is completed with
#' [setup_player()] (59.66, 60.34, 60.44), after the truck points of
#' `setup.csv` are placed where the script wants them and loaded as supply
#' units; these are choices the set-up leaves to the players and no source
#' gives them. In play a supply unit with motorization points follows the
#' units of the rows that are open (32.33), which no source orders either;
#' without it the units of the script stop for want of fuel (32.23). With
#' `logistics = TRUE` supply is left to the random player.
#'
#' Each row has a small decision tree for the case that play leaves history,
#' the same in both ways of playing. A row waits for the rows in `requires`;
#' when one of them failed, `on_blocked` says whether it is skipped (`skip`)
#' or tried all the same (`proceed`). An assault that misses its outcome is
#' tried again in the next stage (`on_fail` `retry`), given up (`skip`), or
#' given up with the units sent to a place (`withdraw:<place>`). A row still
#' open `patience` stages after its last scheduled stage is given up. A move
#' is superseded when a later row for the same unit begins, which is how a
#' unit that fell behind joins the historical line again. A row whose units
#' are all out of play is void. `branches` counts the branches taken.
#'
#' `measures` has one row for each stage played: the rows due and how they
#' stand, the share of the checkpoints of the stage that hold in the game, the
#' column of the easternmost Axis combat unit against that of the historical
#' front, and the strength points and units out of play of each side.
#'
#' The set-up is that of [simulate_game()] with `setup_seed`; `seed` seeds the
#' dice of play, so runs that differ in `seed` alone start from the same game.
#' A stage that ends in an error stops the run and is noted in `stall`.
#'
#' @param path Folder of a script.
#' @param continued `TRUE` adds the rows for game-turns 13 to 20 (Bardia, Tobruk,
#'   Mechili, Derna, Benghazi, Beda Fomm) to the orders, the checkpoints and the
#'   front. They are sourced like the others, but the game does not yet carry
#'   most of them out: the formations stand without fuel in reach (32.3), as the
#'   scripted player moves few supply units forward.
#' @param script A script as `history_script()` reads it.
#' @param dice `"scripted"` to choose the dice of scripted orders, `"live"` to
#'   roll them.
#' @param seed Seed of the dice of play.
#' @param setup_seed Seed of the set-up and of the random player's choices.
#' @param stages Stages to play at most; by default to the last stage a row of
#'   the script is scheduled for or may run to.
#' @param moves How often the random player may give the orders that repeat
#'   within a step, see [simulate_game()].
#' @param logistics,air Whether the rules of the logistics and air games are in
#'   force, see [simulate_game()].
#' @param file Path the result is saved to after every stage, or `NULL`.
#' @param journal The notes of a reenactment, an environment.
#' @param state A game.
#' @param row Number of a row of the script.
#' @param unit Name of one unit of the row.
#' @param part `"move"`, `"assault"` or `"barrage"`.
#'
#' @returns `history_script()` a list of five tibbles and the name of the
#'   scenario; `reenact_game()` a list with `run` (as [simulate_game()] gives
#'   it), `script` (the rows with how they ended), `setup` (the set-up choices
#'   of the script and whether the rules took them), `orders` (one row for each
#'   scripted order tried, with the case that refused it), `rolls` (every roll
#'   of the dice), `overrides`, `branches`, `defaults`, `measures`, `stall` and
#'   `settings`; `history_player()` a player for [play_step()];
#'   `reenactment_journal()` an environment; `reenact_order()` a game.
#' @family scenarios
#' @export
#' @examples
#' script <- history_script()
#' dplyr::count(script$orders, turn, side, action)
#' # with the rows from the frontier to Beda Fomm
#' range(history_script(continued = TRUE)$orders$turn)
#' \donttest{
#' played <- reenact_game(stages = 1)
#' played$orders
#' played$measures
#'
#' # One order of the script, given by hand in the first movement segment of the
#' # Axis; the journal says what became of it
#' journal <- reenactment_journal(script, dice = "live")
#' player <- history_player(script, journal)
#' start <- advance_to(reenact_game(stages = 0)$run$game, "movement", "axis")
#' tried <- reenact_order(start, row = 1, unit = "1st Libyan Infantry HQ", part = "move",
#'   journal = journal)
#' journal$orders[[1]][, c("step", "unit", "target", "result", "detail")]
#' }
history_script <- function(path = system.file("history", "italian-campaign", package = "sandfront"), continued = FALSE) {
  further <- system.file("history", "italian-campaign-1941", package = "sandfront")
  table <- \(folder, file) as_tibble(utils::read.csv(file.path(folder, file), colClasses = "character", na.strings = "", strip.white = TRUE))
  read <- \(file) if (continued && file.exists(file.path(further, file))) bind_rows(table(path, file), table(further, file)) else table(path, file)
  orders <- read("orders.csv") |>
    mutate(across(c("id", "turn", "stage", "stages", "within", "patience"), as.numeric)) |>
    mutate(stages = coalesce(.data$stages, 1), within = coalesce(.data$within, 0), patience = coalesce(.data$patience, 3),
           on_fail = coalesce(.data$on_fail, "retry"), on_blocked = coalesce(.data$on_blocked, "skip"))
  list(scenario = readLines(file.path(path, "scenario.txt"))[1], orders = orders, places = read("places.csv"),
       setup = mutate(read("setup.csv"), across(c("light", "medium", "heavy"), as.numeric)),
       checkpoints = mutate(read("checkpoints.csv"), across(c("turn", "stage"), as.numeric)),
       front = mutate(read("front.csv"), across(c("turn", "stage"), as.numeric)))
}

#' @rdname history_script
#' @export
reenact_game <- function(script = history_script(), dice = c("scripted", "live"), seed = 1, setup_seed = 1, stages = Inf, moves = 20, logistics = FALSE, air = FALSE,
                         file = NULL) {
  dice <- match.arg(dice)
  before <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (is.null(before)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", before, envir = globalenv()))
  set.seed(setup_seed, "Mersenne-Twister", "Inversion", "Rejection")
  choices <- choice_stream()
  journal <- reenactment_journal(script, dice)
  run <- simulation_start(script$scenario, setup_seed, printed_map(), moves, Inf, Inf, TRUE, TRUE, logistics, air, choices,
                          first = if (!logistics && !air) \(state) script_setup(state, script, journal) else identity)
  set.seed(seed, "Mersenne-Twister", "Inversion", "Rejection")
  run$rng <- get(".Random.seed", envir = globalenv())
  journal$settings <- list(dice = dice, seed = seed, setup_seed = setup_seed, moves = moves, logistics = logistics, air = air)
  player <- history_player(script, journal)
  reader <- dice_box$read
  dice_box$read <- dice_reader(journal)
  on.exit(dice_box$read <- reader, add = TRUE)
  last <- max(script_stage(script$orders$turn, script$orders$stage) + script$orders$stages - 1, script_stage(script$checkpoints$turn, script$checkpoints$stage))
  for (i in seq_len(min(stages, last))) {
    played <- tryCatch(simulate_game(resume = run, stages = 1, player = player), error = \(e) e)
    if (inherits(played, "error")) {
      journal$stall <- tibble(turn = journal$now$turn, stage = journal$now$stage, step = journal$step, case = played$case %||% NA_character_,
                              message = conditionMessage(played))
      break
    }
    run <- played
    settle_script(journal, run$game)
    journal$measures[[i]] <- reenactment_measures(journal, run$game)
    if (!is.null(file)) saveRDS(reenactment(run, journal), file)
    if (run$finished) break
  }
  reenactment(run, journal)
}

#' @rdname history_script
#' @export
history_player <- function(script = history_script(), journal = reenactment_journal(script)) {
  function(state, action, side) {
    journal$now <- list(turn = state$clock$turn, stage = state$clock$stage)
    journal$step <- current_step(state)$key
    if (action %in% names(scripted_parts)) return(script_orders(state, journal, scripted_parts[[action]], side))
    if (action == "move_supply_unit" && !state$options$logistics && journal$step == "truck convoy") {
      orders <- supply_follows(state, journal, side)
      if (length(orders) > 0) journal$defaults[["move_supply_unit, towards units of the script"]] <- (journal$defaults[["move_supply_unit, towards units of the script"]] %||% 0) + 1
      return(orders)
    }
    if (action == "motorize_supply_unit" && !state$options$logistics) {
      orders <- supply_trucks(state, side)
      if (length(orders) > 0) journal$defaults[["motorize_supply_unit, from the truck points in the hex"]] <- (journal$defaults[["motorize_supply_unit, from the truck points in the hex"]] %||% 0) + length(orders)
      return(orders)
    }
    if (action == "train_units") return(script_training(state, journal))
    if (action == "plan_abstract_convoy" && !state$options$logistics) {
      orders <- supply_lanes(state)
      if (length(orders) > 0) journal$defaults[["plan_abstract_convoy, Benghazi before Tripoli"]] <- (journal$defaults[["plan_abstract_convoy, Benghazi before Tripoli"]] %||% 0) + length(orders)
      return(orders)
    }
    if (action %in% silent_actions) return(list())
    orders <- random_player(state, action, side)
    if (length(orders) > 0) journal$defaults[[action]] <- (journal$defaults[[action]] %||% 0) + length(orders)
    orders
  }
}

#' @rdname history_script
#' @export
reenactment_journal <- function(script = history_script(), dice = "scripted") {
  journal <- new.env(parent = emptyenv())
  journal$script <- mutate(script$orders, index = script_stage(.data$turn, .data$stage), status = "waiting", attempts = 0, result = NA_character_,
                           opened = NA_real_, closed = NA_real_)
  journal$places <- script$places
  journal$checkpoints <- script$checkpoints
  journal$front <- script$front
  journal$dice <- dice
  journal$asked <- character()
  journal$now <- list(turn = min(script$orders$turn), stage = 1)
  journal$step <- NA_character_
  journal$trial <- FALSE
  journal$fixed <- tibble(turn = numeric(), stage = numeric(), site = character(), kind = character(), value = numeric(), used = logical())
  for (part in c("setup", "orders", "rolls", "overrides", "branches", "defaults", "measures")) journal[[part]] <- list()
  if (dice == "scripted") fix_weather(journal)
  journal
}

#' @rdname history_script
#' @export
reenact_order <- function(state, row = 1, unit = NULL, part = "move", journal = reenactment_journal()) {
  line <- journal$script[journal$script$id == row, ]
  journal$asked <- c(journal$asked, ask_key(state, row, unit, part))
  journal$event <- row
  on.exit(journal$event <- NULL)
  switch(part, move = reenact_move(state, line, unit, journal), assault = reenact_assault(state, line, journal), barrage = reenact_barrage(state, line, unit, journal))
}

# 59.43, 59.66: the truck points that the set-up leaves to the player go where the script puts them, and each 30 of them start
# with a supply unit. The rules decide whether the hex will do; what the script leaves is placed by setup_player().
script_setup <- function(state, script, journal) {
  for (i in seq_len(nrow(script$setup))) {
    line <- script$setup[i, ]
    hex <- place_hex(journal, line$place)
    before <- state$units$unit_id
    done <- carry_out(state, order_of("place_setup_trucks", line$side, line$pool, hex, c(line$light, line$medium, line$heavy)))
    state <- done$state
    loaded <- 0
    for (id in setdiff(state$units$unit_id, before)) {
      repeat {
        more <- carry_out(state, order_of("load_starting_points", id))
        if (!is.na(more$case)) break
        state <- more$state
        loaded <- loaded + 1
        if (!id %in% state$units$unit_id[state$units$active]) break
      }
    }
    journal$setup[[i]] <- tibble(side = line$side, pool = line$pool, place = line$place, hex = hex, action = "place_setup_trucks", result = if (is.na(done$case)) "played" else "refused",
                                 case = done$case, why = done$why %||% NA_character_, supply_units = loaded)
  }
  state
}

scripted_parts <- c(move_unit = "move", fire_barrage = "barrage", close_assault = "assault")

silent_actions <- c("set_reserve", "react", "react_supply_unit", "supply_raider", "move_raider", "raid_hex", "sas_raid", "spot_raider", "land_commandos",
                    "reembark_commandos", "raid_on_rommel", "set_position", "barrage_facility", "fire_at_ships", "bombard_from_sea", "retreat_before_assault",
                    "leave_vehicles", "withhold_units", "fire_anti_armor", "release_reserve", "repeat_movement", "detach_unit", "attach_unit", "assign_unit",
                    "detach_together", "form_battle_group", "form_raiders", "form_guards", "withdraw_unit", "return_unit", "send_patrol")

script_stage <- function(turn, stage) (turn - 1) * 3 + stage

ask_key <- function(state, row, unit, part) paste(row, unit, part, state$clock$turn, state$clock$stage)

row_units <- function(line) str_squish(str_split_1(line$unit %|NA|% "", ";"))

place_hex <- function(journal, place, state = NULL) {
  if (str_starts(place, "unit:")) return(state$units$hex[match(str_remove(place, "^unit:"), state$units$name)])
  listed <- journal$places$hex[match(place, journal$places$place)]
  if (is.na(listed)) hexes_of(place)[1] else listed
}

# The way of a formation towards a hex: the hex in reach with the cheapest way left to it (way_left) and room (9.2), by the cheapest path;
# a headquarters leads its units into an enemy zone of control as any unit may (10.2). It stops in an enemy zone of
# control only where it is going, as it could not go on from there to another hex of a zone (10.2).
way_towards <- function(state, id, goal, beside = FALSE) {
  me <- unit_of(state, id)
  cpa <- unit_cpa(state, id)
  points <- cpa - me$cp_spent
  if (!on_map(me$hex)) return(list(why = paste("is in", me$hex, "and not on the map")))
  if (points <= 0) return(list(why = "has no capability points left (8.1)"))
  if (any(held_in_base(state, with_attached(state, id)))) return(list(why = "is held in its base by the scenario"))
  foes <- unique(active_units(state, other_side(me$side))$hex)
  zones <- controlled_hexes(state, other_side(me$side))
  hostile <- setdiff(zones, unique(combat_units(state, me$side)$hex))
  reach <- filter(legal_moves(state, id, points), .data$hex != me$hex, !.data$hex %in% foes)
  far <- hex_distance(reach$hex, rep(goal, nrow(reach)))
  open <- !reach$hex %in% hostile | far <= (goal %in% foes)
  reach <- reach[open, ]
  far <- far[open]
  mover <- step_movers(state, id)
  mines <- minefields_for(state, me$side)
  # 10.2: the way left does not lead through enemy zones of control away from the goal, where the formation could not go on.
  shut <- hostile[hex_distance(hostile, rep(goal, length(hostile))) > (goal %in% foes)]
  left <- way_left(state, goal, c(me$hex, reach$hex), c(setdiff(foes, goal), shut), mover, mines, cpa)
  nearer <- reach$hex[order(left[-1], reach$cp)][sort(left[-1]) < left[1]]
  # 9.2: a unit that follows its formation leaves the hex the formation is sent to free for it.
  if (beside) nearer <- setdiff(nearer, goal)
  if (length(nearer) == 0) return(list(why = "has no hex in reach that is nearer (8.3, 10.2)"))
  weight <- stack_points(state, me$hex, units = with_attached(state, id))
  why <- "finds no room in the hexes nearer (9.2)"
  full <- character()
  for (target in head(nearer, 40)) {
    if (!stack_ok(state, target, weight)) next
    path <- cheapest_path(state$map, me$hex, target, points, foes, hostile, mover, state$weather, mines, cpa = cpa)
    if (is.null(path) || length(path) < 2 || (me$hex %in% zones && path[2] %in% hostile)) next
    aside <- if (mover[1] == "foot") character() else crowded_roads(state, id, path[-1])
    cost <- path_cost(state$map, path, mover, state$weather, mines, cpa = cpa, off_road = aside)
    if (!all(cost$allowed) || sum(cost$cp) > points) {
      full <- union(full, aside)
      next
    }
    if (can_run(state, id, sum(cost$cp))) return(list(path = path, off_road = aside))
    why <- if (state$options$logistics) "has no fuel for the way (49.1)" else "has no fuel for the way (32.3)"
  }
  # 9.33: where the road is full and the ground beside it closed or too dear, the formation goes round the full hexes,
  # to the hex with the cheapest way left that it reaches so.
  if (length(full) > 0) {
    round <- reachable_hexes(state$map, me$hex, points, c(foes, full), hostile, mover, state$weather, mines, cpa = cpa)
    for (target in head(intersect(nearer, round$hex), 40)) {
      if (!stack_ok(state, target, weight)) next
      path <- cheapest_path(state$map, me$hex, target, points, c(foes, full), hostile, mover, state$weather, mines, cpa = cpa)
      if (is.null(path) || length(path) < 2 || (me$hex %in% zones && path[2] %in% hostile)) next
      aside <- crowded_roads(state, id, path[-1])
      cost <- path_cost(state$map, path, mover, state$weather, mines, cpa = cpa, off_road = aside)
      if (!all(cost$allowed) || sum(cost$cp) > points) next
      if (can_run(state, id, sum(cost$cp))) return(list(path = path, off_road = aside))
      why <- if (state$options$logistics) "has no fuel for the way (49.1)" else "has no fuel for the way (32.3)"
    }
  }
  list(why = why)
}

# 8.3: how far each hex is from the goal, in capability points along the cheapest way where one is found within two
# moves of the goal, so that a formation goes round an escarpment or a held hex. Farther off it is the distance in hexes.
way_left <- function(state, goal, hexes, foes, mover, mines, cpa) {
  key <- paste(state$clock$turn, state$clock$stage, goal, paste(mover, collapse = "+"), cpa, paste(sort(foes), collapse = " "))
  if (!identical(route_box$key, key)) {
    route_box$key <- key
    route_box$cost <- spread(state$map, goal, 2 * cpa, NULL, foes, character(), mover = mover, weather = state$weather, minefields = mines, cpa = cpa)$cost
  }
  found <- unname(route_box$cost[hexes])
  if_else(is.na(found), 1000 + hex_distance(hexes, rep(goal, length(hexes))), found)
}

route_box <- new.env(parent = emptyenv())

# 32.16, 32.33: a supply unit that may move goes towards the nearest unit of an open row that has no fuel or no
# ammunition in reach (32.21), and when all have both towards the nearest that is more than two hexes away. History
# gives no order for it; without it the script stops for want of fuel.
supply_follows <- function(state, journal, side) {
  rows <- journal$script[journal$script$status == "open" & journal$script$side == side & journal$script$action != "weather", ]
  names <- in_play(state, unlist(map(seq_len(nrow(rows)), \(i) row_units(rows[i, ]))))
  ids <- find_unit(state, names)
  ids <- ids[on_map(state$units$hex[match(ids, state$units$unit_id)])]
  needy <- unique(state$units$hex[match(ids[!map_lgl(ids, \(id) in_supply(state, id, ammunition = 1, fuel = 1))], state$units$unit_id)])
  units <- filter(supply_units(state, side), !is.na(.data$name), .data$kind == "supply unit", on_map(.data$hex))
  units <- units[units$motorization >= supply_unit_limits("supply unit")$motorization & get_mark(state, units$name, "moved in") == 0, ]
  if (length(needy) == 0) {
    needy <- unique(state$units$hex[match(ids, state$units$unit_id)])
    units <- units[map_lgl(units$hex, \(hex) length(needy) > 0 && min(hex_distance(rep(hex, length(needy)), needy)) > 2), ]
  } else {
    # 32.16: a supply unit that stands with units of the script that draw on it is not taken from them for others.
    served <- setdiff(unique(state$units$hex[match(ids, state$units$unit_id)]), needy)
    units <- units[map_lgl(units$hex, \(hex) length(served) == 0 || min(hex_distance(rep(hex, length(served)), served)) > 2), ]
  }
  # 32.24: a supply unit that moves draws a fuel point from the supply units in its hex; one without it is not ordered.
  units <- units[map_lgl(units$hex, \(hex) sum(state$supplies$fuel[state$supplies$hex == hex & state$supplies$side == side & state$supplies$kind == "supply unit"]) >= 1), ]
  if (length(needy) == 0 || nrow(units) == 0) return(list())
  cpa <- supply_unit_limits("supply unit")$cpa
  mines <- minefields_for(state, side)
  foes <- c(active_units(state, other_side(side))$hex, setdiff(controlled_hexes(state, other_side(side)), active_units(state, side)$hex))
  gaps <- outer(units$hex, needy, hex_distance)
  for (pair in order(gaps)) {
    me <- units[row(gaps)[pair], ]
    goal <- needy[col(gaps)[pair]]
    found <- reachable_hexes(state$map, me$hex, cpa, foes, character(), "truck", state$weather, mines, cpa = cpa)
    found <- found[hex_distance(found$hex, rep(goal, nrow(found))) < hex_distance(me$hex, goal), ]
    found <- found[map_lgl(found$hex, \(hex) supply_stack_ok(state, hex, "supply unit", me$name)), ]
    if (nrow(found) == 0) next
    to <- found$hex[order(hex_distance(found$hex, rep(goal, nrow(found))), found$cp)][1]
    path <- cheapest_path(state$map, me$hex, to, cpa, foes, character(), "truck", state$weather, mines, cpa = cpa)
    if (length(path) >= 2) return(list(order_of("move_supply_unit", me$name, path)))
  }
  list()
}

# 19.12: a unit attached to a parent in its hex moves with the parent.
rides_along <- function(state, name) {
  me <- state$units[match(name, state$units$name), ]
  !is.na(me$attached_to) && state$units$hex[match(me$attached_to, state$units$unit_id)] %in% me$hex
}

leader_of <- function(state, name) {
  while (rides_along(state, name)) name <- state$units$name[match(state$units$attached_to[match(name, state$units$name)], state$units$unit_id)]
  name
}

# 19.1: the units assigned to a formation that stand apart from it, not attached, go where the script sends the
# formation; history moved the division, and the game holds some of its battalions and regiments as counters of their own.
# One with a row of its own that is open follows that row, and a follower stops beside the hex the formation is sent to.
followers <- function(state, names) {
  units <- state$units
  apart <- which(units$active & is.na(units$attached_to) & !is.na(units$assigned_to) & !units$category %in% c("truck", "replacement", "sgsu") & !units$name %in% names)
  led <- map_lgl(apart, \(row) {
    over <- units$assigned_to[row]
    for (level in 1:4) {
      up <- match(over, units$unit_id)
      if (is.na(up)) return(FALSE)
      if (units$name[up] %in% names) return(units$active[up])
      over <- coalesce(units$attached_to[up], units$assigned_to[up])
    }
    FALSE
  })
  units$name[apart[led]]
}

in_play <- function(state, names) {
  rows <- match(names, state$units$name)
  names[!is.na(rows) & state$units$active[rows] %in% TRUE]
}

script_orders <- function(state, journal, part, side) {
  open_rows(journal, state)
  verbs <- switch(part, move = c("move", "assault", "barrage"), part)
  rows <- journal$script[journal$script$status == "open" & journal$script$side == side & journal$script$action %in% verbs, ]
  orders <- list()
  for (i in seq_len(nrow(rows))) {
    line <- rows[i, ]
    goal <- place_hex(journal, line$target, state)
    names <- in_play(state, row_units(line))
    if (part == "assault") names <- names[1]
    if (part == "move" && line$action != "move") names <- unique(map_chr(names, \(name) leader_of(state, name)))
    behind <- if (part == "move") setdiff(followers(state, names), unlist(map(seq_len(nrow(rows)), \(j) row_units(rows[j, ])))) else character()
    for (name in c(names, behind)) {
      if (ask_key(state, line$id, name, part) %in% journal$asked) next
      at <- state$units$hex[match(name, state$units$name)]
      if (part == "move" && on_map(at) && hex_distance(at, goal) <= max(line$within, line$action != "move") + name %in% behind) next
      orders[[length(orders) + 1]] <- order_of("reenact_order", line$id, name, part, journal)
    }
  }
  orders
}

open_rows <- function(journal, state) {
  now <- script_stage(state$clock$turn, state$clock$stage)
  script <- journal$script
  for (i in which(script$status == "waiting" & script$index <= now & script$action != "weather")) {
    needs <- as.numeric(str_split_1(script$requires[i] %|NA|% "", ";"))
    needs <- script$status[match(needs[!is.na(needs)], script$id)]
    if (any(needs %in% c("waiting", "open"))) next
    blocked <- any(needs != "done")
    if (blocked) branch(journal, script$id[i], "a required row failed", script$on_blocked[i])
    script$status[i] <- if (blocked && script$on_blocked[i] == "skip") "skipped" else "open"
    script$opened[i] <- now
    if (script$status[i] == "skipped") script$closed[i] <- now
  }
  journal$script <- script
  supersede_moves(journal, now)
}

supersede_moves <- function(journal, now) {
  script <- journal$script
  for (i in which(script$status == "open" & script$action == "move")) {
    later <- script$status == "open" & script$index > script$index[i] & map_lgl(seq_len(nrow(script)), \(j) any(row_units(script[i, ]) %in% row_units(script[j, ])))
    if (!any(later)) next
    script$status[i] <- "superseded"
    script$closed[i] <- now
    branch(journal, script$id[i], "a later row for the unit began", "superseded")
  }
  journal$script <- script
}

branch <- function(journal, row, condition, taken) {
  journal$branches[[length(journal$branches) + 1]] <- tibble(turn = journal$now$turn, stage = journal$now$stage, row = row, condition = condition, branch = taken)
}

note_order <- function(journal, state, line, unit, action, result, case = NA_character_, why = NA_character_, detail = NA_character_) {
  journal$orders[[length(journal$orders) + 1]] <- tibble(
    turn = state$clock$turn, stage = state$clock$stage, step = current_step(state)$key, row = line$id, date = line$date, side = line$side, verb = line$action,
    unit = unit, target = line$target, action = action, result = result, case = case, why = why, detail = detail
  )
}

reenact_move <- function(state, line, unit, journal) {
  id <- find_unit(state, unit)
  goal <- place_hex(journal, line$target, state)
  from <- unit_of(state, id)$hex
  if (!on_map(from)) {
    done <- carry_out(state, order_of("off_map_move", id, "Nofilia"))
    note_order(journal, state, line, unit, "off_map_move", if (is.na(done$case)) "played" else "refused", done$case, done$why %||% NA_character_,
               paste(from, "toward the map for", goal))
    require_rule(is.na(done$case), done$case, done$why)
    return(done$state)
  }
  way <- way_towards(state, id, goal, beside = !unit %in% row_units(line) && !leader_of(state, unit) %in% row_units(line) && line$action == "move")
  if (is.null(way$path)) {
    note_order(journal, state, line, unit, "move_unit", "no order", detail = paste0("in ", unit_of(state, id)$hex, " for ", goal, ": ", way$why))
    return(state)
  }
  done <- carry_out(state, order_of("move_unit", id, way$path, off_road = way$off_road))
  note_order(journal, state, line, unit, "move_unit", if (is.na(done$case)) "played" else "refused", done$case, done$why %||% NA_character_,
             paste(way$path[1], "to", tail(way$path, 1), "for", goal))
  require_rule(is.na(done$case), done$case, done$why)
  supply_comes(done$state, line, unit, id, way$path, journal)
}

# 17.36, 48.0: training is optional, and a unit that trains does not move in that stage. The units of the open rows,
# and those that follow them, do not train; the others train as the default player has them.
script_training <- function(state, journal) {
  open_rows(journal, state)
  rows <- journal$script[journal$script$status == "open" & journal$script$side == "commonwealth" & journal$script$action != "weather", ]
  names <- in_play(state, unlist(map(seq_len(nrow(rows)), \(i) row_units(rows[i, ]))))
  names <- union(names, followers(state, names))
  busy <- unlist(map(find_unit(state, names), \(id) with_attached(state, id)))
  units <- filter(state$units, .data$active, .data$nation == "Commonwealth", .data$morale < .data$basic_morale, !.data$category %in% c("truck", "sgsu", "replacement"))
  if (!any(units$unit_id %in% busy)) return(list(order_of("train_units")))
  free <- units[!units$unit_id %in% busy, ]
  free <- free$unit_id[map_lgl(seq_len(nrow(free)), \(i) is.null(training_bar(state, free[i, ])))]
  if (length(free) == 0) list() else list(order_of("train_units", free))
}

# 32.61, 32.62: the Axis supply units of a game-turn sail three to a lane, with 20 motorization points. While no enemy
# unit stands in Benghazi they go there first, where the truck points of Cyrenaica can take them on (32.32); from the
# Tripoli box a supply unit comes to the map only by air, one a game-turn (32.37). History gives no order for it.
supply_lanes <- function(state) {
  sails <- state$clock$turn + 1
  due <- get_mark(state, "axis", paste("supply units due", sails))
  lanes <- filter(convoy_lanes(sails), .data$port != "Bizerta")
  first <- lanes$port == "Benghazi" & !any(port_hexes("Benghazi") %in% active_units(state, "commonwealth")$hex)
  orders <- list()
  for (lane in lanes$lane[order(!first)]) {
    part <- min(3, due)
    due <- due - part
    orders[[length(orders) + 1]] <- order_of("plan_abstract_convoy", lane, supply_units = part, motorization = 20)
  }
  orders
}

# 32.32, 59.63, 59.64: a supply unit moves with 30 motorization points, attached in the organization phase from truck points in
# its hex. The points may come from several truck units; they are given only where the hex holds enough to make a supply
# unit move. History gives no order for it; without it the supply units stay where the game sets them up.
supply_trucks <- function(state, side) {
  need <- supply_unit_limits("supply unit")$motorization
  units <- filter(supply_units(state, side), !is.na(.data$name), .data$kind == "supply unit", .data$motorization < need)
  trucks <- filter(convoy_units(state, side), .data$medium + .data$heavy > 0, .data$hex %in% units$hex)
  trucks$points <- trucks$medium + trucks$heavy
  orders <- list()
  for (i in seq_len(nrow(units))) {
    here <- which(trucks$hex == units$hex[i] & trucks$points > 0)
    lacking <- need - units$motorization[i]
    if (sum(trucks$points[here]) < lacking) next
    for (row in here) {
      given <- min(trucks$points[row], lacking)
      if (given <= 0) break
      orders[[length(orders) + 1]] <- order_of("motorize_supply_unit", units$name[i], trucks$unit_id[row], given)
      trucks$points[row] <- trucks$points[row] - given
      lacking <- lacking - given
    }
  }
  orders
}

# 32.33: in the movement phase a supply unit may go with a combat unit that it starts and ends with. A formation of the
# script that would stand without ammunition or fuel in reach at the end of its way (32.21) takes one along, when the hex
# it leaves keeps another or keeps no combat unit. History gives no order for it.
supply_comes <- function(state, line, unit, id, path, journal) {
  if (state$options$logistics || !abstract_supply_on(state) || in_supply(state, id, ammunition = 1, fuel = 1)) return(state)
  side <- unit_of(state, id)$side
  here <- filter(supply_units(state, side, path[1]), .data$kind == "supply unit")
  free <- here[here$motorization >= supply_unit_limits("supply unit")$motorization & get_mark(state, here$name, "moved in") %in% c(0, 1), ]
  if (nrow(free) == 0 || nrow(here) < 2 && path[1] %in% combat_units(state, side)$hex) return(state)
  done <- carry_out(state, order_of("move_supply_unit", free$name[1], path, with = id))
  note_order(journal, state, line, unit, "move_supply_unit", if (is.na(done$case)) "played" else "refused", done$case, done$why %||% NA_character_,
             paste(free$name[1], "with", unit, "to", tail(path, 1)))
  if (is.na(done$case)) done$state else state
}

assault_outcome <- function(before, after, hex, attackers, defenders) {
  left <- after$units[match(defenders, after$units$unit_id), ]
  class <- if (!any(left$active)) "destroyed" else if (!any(left$active & left$hex == hex)) "taken" else "held"
  mine <- unlist(map(attackers, \(id) with_attached(before, id)))
  list(class = class, attacker_lost = toe_in(before, mine) - toe_in(after, mine), defender_lost = toe_in(before, defenders) - toe_in(after, defenders),
       attacker_toe = toe_in(before, mine), defender_toe = toe_in(before, defenders), out = sum(!left$active), defenders = length(defenders))
}

outcome_met <- function(class, wanted) class == wanted || (wanted == "taken" && class == "destroyed")

outcome_score <- function(found, wanted) {
  share <- c(found$attacker_lost / max(found$attacker_toe, 1), found$defender_lost / max(found$defender_toe, 1))
  1000 * outcome_met(found$class, wanted) + 100 * (if (wanted == "held") share[1] - share[2] else share[2] - share[1]) + 10 * (found$class == "destroyed" && wanted != "held")
}

try_order <- function(state, order) {
  dice <- get(".Random.seed", envir = globalenv())
  done <- carry_out(state, order)
  done$rng <- get(".Random.seed", envir = globalenv())
  assign(".Random.seed", dice, envir = globalenv())
  done
}

d66_faces <- as.vector(outer(1:6, 10 * 1:6, "+"))

search_assault <- function(state, ids, hex, wanted, defenders, journal) {
  journal$trial <- TRUE
  on.exit(journal$trial <- FALSE)
  rolls <- c(attacker = 34, defender = 34, attacker_morale = 34, defender_morale = 34)
  judge <- function(rolls) {
    done <- try_order(state, order_of("close_assault", ids, hex, attacker_roll = rolls[["attacker"]], defender_roll = rolls[["defender"]],
                                      morale_rolls = unname(rolls[c("attacker_morale", "defender_morale")])))
    if (!is.na(done$case)) return(list(score = -Inf, refused = TRUE))
    found <- assault_outcome(state, done$state, hex, ids, defenders)
    c(found, score = outcome_score(found, wanted), refused = FALSE)
  }
  best <- judge(rolls)
  tried <- 1
  if (best$refused || outcome_met(best$class, wanted)) return(list(rolls = rolls, best = best, tried = tried))
  for (pass in 1:2) {
    improved <- FALSE
    for (die in c("defender_morale", "attacker_morale", "defender", "attacker")) {
      for (face in d66_faces) {
        if (face == rolls[[die]]) next
        now <- replace(rolls, die, face)
        found <- judge(now)
        tried <- tried + 1
        if (found$score > best$score + 1e-9) {
          best <- found
          rolls <- now
          improved <- TRUE
        }
        # The search ends with the first dice that give the outcome of history; a trial assault on a full camp takes seconds.
        if (outcome_met(best$class, wanted)) return(list(rolls = rolls, best = best, tried = tried))
      }
    }
    if (!improved) break
  }
  list(rolls = rolls, best = best, tried = tried)
}

note_override <- function(journal, played, line, event, chart, value, result, reachable, tried = NA_real_) {
  journal$overrides[[length(journal$overrides) + 1]] <- tibble(
    turn = line$turn, stage = line$stage, played_turn = played$turn, played_stage = played$stage,
    step = played$step, row = line$id, event = event, chart = chart, value = value, result = result,
    stands_for = paste0(line$outcome, " (", line$date, "; ", line$source, ")"), reachable = reachable, tried = tried
  )
}

reenact_assault <- function(state, line, journal) {
  hex <- place_hex(journal, line$target, state)
  names <- in_play(state, row_units(line))
  ids <- find_unit(state, names)
  near <- ids[map_lgl(state$units$hex[match(ids, state$units$unit_id)], \(at) on_map(at) && hexes_adjacent(at, hex))]
  side <- line$side
  defenders <- combat_units(state, other_side(side), hex)$unit_id
  if (length(defenders) == 0) {
    note_order(journal, state, line, line$unit, "close_assault", "no order", detail = paste("no enemy combat unit in", hex))
    close_row(journal, line$id, "done", "taken", state)
    return(state)
  }
  if (length(near) == 0) {
    note_order(journal, state, line, line$unit, "close_assault", "no order", detail = paste("no attacker next to", hex))
    return(state)
  }
  order <- order_of("close_assault", near, hex)
  found <- NULL
  if (journal$dice == "scripted") {
    found <- search_assault(state, near, hex, line$outcome, defenders, journal)
    order$arguments <- c(order$arguments, list(attacker_roll = found$rolls[["attacker"]], defender_roll = found$rolls[["defender"]],
                                               morale_rolls = unname(found$rolls[c("attacker_morale", "defender_morale")])))
  }
  done <- carry_out(state, order)
  if (!is.na(done$case)) {
    note_order(journal, state, line, line$unit, "close_assault", "refused", done$case, done$why)
    require_rule(FALSE, done$case, done$why)
  }
  result <- assault_outcome(state, done$state, hex, near, defenders)
  met <- outcome_met(result$class, line$outcome)
  text <- paste0(result$class, ": ", result$out, " of ", result$defenders, " defending units out of play; points lost ", result$attacker_lost, " of ",
                 result$attacker_toe, " attacking and ", result$defender_lost, " of ", result$defender_toe, " defending")
  note_order(journal, state, line, paste(state$units$name[match(near, state$units$unit_id)], collapse = "; "), "close_assault", "played", detail = text)
  if (!is.null(found)) {
    charts <- c(attacker = "15.79 attacker", defender = "15.79 defender", attacker_morale = "17.4 attacker", defender_morale = "17.4 defender")
    for (die in names(charts)) note_override(journal, played_at(state), line, paste("assault on", line$target), charts[[die]], found$rolls[[die]], text, met, found$tried)
  }
  journal$script$attempts[journal$script$id == line$id] <- line$attempts + 1
  journal$script$result[journal$script$id == line$id] <- result$class
  if (met) close_row(journal, line$id, "done", result$class, done$state)
  done$state
}

reenact_barrage <- function(state, line, unit, journal) {
  hex <- place_hex(journal, line$target, state)
  gun <- find_unit(state, unit)
  targets <- combat_units(state, other_side(line$side), hex)
  targets <- targets$unit_id[map_lgl(seq_len(nrow(targets)), \(i) barrage_target(state, targets[i, ]))]
  if (length(targets) == 0 || !hexes_adjacent(unit_of(state, gun)$hex, hex)) {
    note_order(journal, state, line, unit, "fire_barrage", "no order", detail = paste("no target next to the guns in", hex))
    return(state)
  }
  order <- order_of("fire_barrage", gun, targets[1])
  if (journal$dice == "scripted") {
    journal$trial <- TRUE
    lost <- map_dbl(d66_faces, \(face) {
      done <- try_order(state, c(order[1], list(arguments = c(order$arguments, list(roll = face)))))
      if (is.na(done$case)) get_mark(done$state, targets[1], "combat barrage loss") + 0.5 * unit_of(done$state, targets[1])$pinned else -1
    })
    journal$trial <- FALSE
    order$arguments$roll <- d66_faces[which.max(lost)]
  }
  done <- carry_out(state, order)
  note_order(journal, state, line, unit, "fire_barrage", if (is.na(done$case)) "played" else "refused", done$case, done$why %||% NA_character_,
             paste("at", state$units$name[match(targets[1], state$units$unit_id)]))
  require_rule(is.na(done$case), done$case, done$why)
  if (journal$dice == "scripted") {
    note_override(journal, played_at(state), line, paste("barrage of", line$target), "12.6", order$arguments$roll, tail(done$state$log$text, 1), TRUE, length(d66_faces))
  }
  done$state
}

played_at <- function(state) list(turn = state$clock$turn, stage = state$clock$stage, step = current_step(state)$key)

close_row <- function(journal, row, status, result, state) {
  at <- journal$script$id == row
  journal$script$status[at] <- status
  journal$script$result[at] <- result
  journal$script$closed[at] <- script_stage(state$clock$turn, state$clock$stage)
}

settle_script <- function(journal, state) {
  now <- script_stage(state$clock$turn, state$clock$stage)
  open_rows(journal, state)
  for (row in journal$script$id[journal$script$status == "open"]) {
    line <- journal$script[journal$script$id == row, ]
    names <- in_play(state, row_units(line))
    over <- now >= line$index + line$stages - 1 + line$patience
    if (length(names) == 0) {
      branch(journal, row, "the units of the row are out of play", "void")
      close_row(journal, row, "void", "units out of play", state)
    } else if (line$action == "move") {
      goal <- place_hex(journal, line$target, state)
      at <- state$units$hex[match(names, state$units$name)]
      if (all(on_map(at)) && all(hex_distance(at, rep(goal, length(at))) <= line$within)) {
        close_row(journal, row, "done", "arrived", state)
      } else if (over) {
        branch(journal, row, "not arrived when patience ran out", "given up")
        close_row(journal, row, "failed", paste("stopped in", paste(unique(at), collapse = ", ")), state)
      }
    } else if (line$action == "assault") {
      missed <- line$attempts > 0
      choice <- if (missed) line$on_fail else "wait"
      if (missed && choice == "retry" && !over) {
        branch(journal, row, paste("assault gave", line$result), "retry")
      } else if (missed && str_starts(choice, "withdraw:")) {
        branch(journal, row, paste("assault gave", line$result), choice)
        close_row(journal, row, "failed", line$result, state)
        add_withdrawal(journal, line, str_remove(choice, "^withdraw:"), now)
      } else if (missed && choice == "skip" || over) {
        branch(journal, row, if (missed) paste("assault gave", line$result) else "no assault made when patience ran out", "given up")
        close_row(journal, row, "failed", line$result %|NA|% "never in contact", state)
      }
    } else if (line$action == "barrage" && now >= line$index + line$stages - 1) {
      fired <- any(map_lgl(journal$orders, \(order) order$row == row && order$result == "played"))
      close_row(journal, row, if (fired) "done" else "failed", if (fired) "fired" else "not fired", state)
    }
  }
  weather <- journal$script$action == "weather" & journal$script$index == now
  journal$script$status[weather] <- if_else(journal$script$outcome[weather] == state$weather$kind, "done", "failed")
  journal$script$result[weather] <- state$weather$kind
  journal$script$closed[weather] <- now
}

add_withdrawal <- function(journal, line, place, now) {
  new <- line
  new$id <- max(journal$script$id) + 1
  new$action <- "move"
  new$target <- place
  new$index <- now + 1
  new$turn <- (now %/% 3) + 1
  new$stage <- now %% 3 + 1
  new$stages <- 1
  new$within <- 1
  new$status <- "waiting"
  new$attempts <- 0
  new$result <- NA_character_
  new$requires <- NA_character_
  new$source <- "decision tree, not historical"
  new$note <- paste("withdrawal after row", line$id)
  journal$script <- bind_rows(journal$script, new)
}

fix_weather <- function(journal) {
  rows <- journal$script[journal$script$action == "weather", ]
  for (i in seq_len(nrow(rows))) {
    line <- rows[i, ]
    section <- str_sub(place_hex(journal, line$target), 1, 1)
    kinds <- map_chr(d66_faces, \(face) weather_roll(line$turn, face, 1)$kind)
    faces <- d66_faces[kinds == line$outcome]
    spots <- keep(1:6, \(die) section %in% weather_roll(line$turn, faces[1] %|NA|% 11, die)$sections)
    reachable <- length(faces) > 0 && length(spots) > 0
    played <- list(turn = line$turn, stage = line$stage, step = "weather")
    if (reachable) {
      journal$fixed <- bind_rows(journal$fixed, tibble(turn = line$turn, stage = line$stage, site = "start_weather", kind = c("d66", "d6"), value = c(faces[1], spots[1]), used = FALSE))
    }
    note_override(journal, played, line, "weather", "29.61", if (reachable) faces[1] else NA_real_,
                  if (reachable) line$outcome else paste("the chart of the season gives", paste(unique(kinds), collapse = ", ")), reachable, length(d66_faces))
    if (reachable) note_override(journal, played, line, "weather", "29.7", spots[1], paste("in section", section), TRUE, 6)
  }
}

dice_site <- function() {
  parents <- sys.parents()
  frame <- parents[parents[sys.parent(1)]]
  inside <- function(frame) {
    head <- sys.call(frame)[[1]]
    is.name(head) && exists(as.character(head), envir = asNamespace("sandfront"), mode = "function", inherits = FALSE)
  }
  while (frame > 0 && !inside(frame)) frame <- parents[frame]
  if (frame == 0) return(list(name = "top level", state = NULL))
  name <- as.character(sys.call(frame)[[1]])
  if (name == "carry_out") name <- sys.frame(frame)$order$action
  list(name = name, state = get0("state", envir = sys.frame(frame), inherits = FALSE))
}

draw_dice <- function(kind, n) {
  die <- \() sample.int(6L, n, replace = TRUE)
  switch(kind, d6 = die(), `2d6` = die() + die(), d66 = 10L * die() + die())
}

dice_faces <- list(d6 = 1:6, `2d6` = 2:12, d66 = d66_faces)

dice_reader <- function(journal) {
  function(kind, n) {
    site <- dice_site()
    clock <- if (is.null(site$state$clock)) journal$now else list(turn = site$state$clock$turn, stage = site$state$clock$stage)
    fixed <- which(!journal$trial & journal$fixed$turn == clock$turn & journal$fixed$stage == clock$stage & journal$fixed$site == site$name &
                     journal$fixed$kind == kind & !journal$fixed$used & journal$fixed$value %in% dice_faces[[kind]])
    scripted <- length(fixed) > 0 && n == 1
    value <- if (scripted) journal$fixed$value[fixed[1]] else draw_dice(kind, n)
    if (scripted) journal$fixed$used[fixed[1]] <- TRUE
    if (!journal$trial) {
      journal$rolls[[length(journal$rolls) + 1]] <- list(turn = clock$turn, stage = clock$stage, row = journal$event %||% NA_real_, site = site$name, kind = kind,
                                                         dice = n, value = paste(value, collapse = " "), scripted = scripted)
    }
    value
  }
}

reenactment_measures <- function(journal, state) {
  now <- script_stage(state$clock$turn, state$clock$stage)
  rows <- journal$script[journal$script$index + journal$script$stages - 1 <= now, ]
  late <- rows$status == "done" & coalesce(rows$closed, 0) > rows$index + rows$stages - 1
  fighters <- filter(combat_units(state), on_map(.data$hex))
  marks <- journal$checkpoints[journal$checkpoints$turn == state$clock$turn & journal$checkpoints$stage == state$clock$stage, ]
  holders <- map_chr(marks$place, \(place) paste(sort(unique(fighters$side[fighters$hex == place_hex(journal, place)])), collapse = " and ") %|NA|% "none")
  holders[holders == ""] <- "none"
  met <- if_else(str_starts(marks$holder, "not "), !str_detect(holders, str_remove(marks$holder, "^not ")), holders == marks$holder)
  front <- journal$front[script_stage(journal$front$turn, journal$front$stage) <= now, ]
  east <- max(hex_xy(fighters$hex[fighters$side == "axis"])$x)
  history <- if (nrow(front) > 0) hex_xy(place_hex(journal, tail(front$place, 1)))$x else NA_real_
  toe <- \(side) sum(strength_in(state, state$units$unit_id[state$units$side == side & state$units$active])$toe)
  out <- \(side) sum(state$units$side == side & !state$units$active & !state$units$category %in% c("truck", "sgsu", "replacement"))
  tibble(turn = state$clock$turn, stage = state$clock$stage, due = nrow(rows), done = sum(rows$status == "done"), late = sum(late), open = sum(rows$status == "open"),
         failed = sum(rows$status == "failed"), skipped = sum(rows$status == "skipped"), superseded = sum(rows$status == "superseded"), void = sum(rows$status == "void"),
         checkpoints = nrow(marks), checkpoints_met = sum(met), checkpoints_missed = paste(marks$place[!met], holders[!met], collapse = "; "),
         axis_front = east, history_front = history, front_gap = east - history, axis_toe = toe("axis"), commonwealth_toe = toe("commonwealth"),
         axis_out = out("axis"), commonwealth_out = out("commonwealth"))
}

reenactment <- function(run, journal) {
  list(run = run, script = journal$script, setup = bind_rows(journal$setup), orders = bind_rows(journal$orders), rolls = bind_rows(journal$rolls), overrides = bind_rows(journal$overrides),
       branches = bind_rows(journal$branches), defaults = tibble(action = names(journal$defaults), orders = as.numeric(unlist(journal$defaults))),
       measures = bind_rows(journal$measures), stall = journal$stall, settings = journal$settings)
}
