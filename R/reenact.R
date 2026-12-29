#' Historical reenactment
#'
#' `reenact_game()` plays a scenario along a script of what happened in the
#' campaign. The script is data: `history_script()` reads a folder with
#' `orders.csv` (one row for each historical order, with its date, game-turn,
#' operations stage, side, units, target, outcome, source and confidence),
#' `places.csv` (the hex of each place the orders name and how it was found),
#' `setup.csv` (where the truck points go that the set-up leaves to the player),
#' `checkpoints.csv` (who held a place at the end of a stage), `front.csv`
#' (the place the Axis front had reached) and `first.csv` (the side that moves
#' first in a stage, which the holder of the initiative names, 7.15). Every order goes through the same
#' functions as an order of a player ([move_unit()], [fire_barrage()],
#' [close_assault()]), so the rules refuse what they refuse in any game, and
#' the result notes each refusal with its case. Nothing is written into the
#' game by hand.
#'
#' A script has five kinds of order. `move` sends the named units towards a
#' place, each as far as its capability points take it in a stage (8.0), on the
#' way [legal_moves()] finds, and goes on in later stages until they stand
#' within `within` hexes of it. `assault` brings the units next to the hex in
#' the movement segment and assaults it in the close assault segment (15.2);
#' its `outcome` is `destroyed` (no defender is left in play), `taken` (no
#' defender is left in the hex) or `held`. `barrage` fires the named guns at
#' the hex (12.3). `bombard` sends the named ships to sea and has them shell the
#' hex (30.15, 30.21). `surrender` gives the named units up to an enemy combat
#' unit beside them (17.5, 17.52) once the assault in `requires` has been made.
#' `weather` names the weather of a stage (29.6).
#'
#' With `dice = "scripted"` the dice of a scripted order are chosen: for an
#' assault the two rolls of chart 15.79 and the two morale rolls of chart 17.4
#' are searched, one after the other over all 36 faces, for the outcome of the
#' script with the fewest losses of the side that won; for a barrage the roll
#' of chart 12.6; for the weather the roll of chart 29.61 and the die of chart
#' 29.7; for a breakdown of a unit whose tanks a source counts, that of chart
#' 21.38. Only faces the dice can show are tried, each by carrying the order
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
#' without it the units of the script stop for want of fuel (32.23). The
#' units of the open rows also use the transport of the game, for which no
#' source gives orders either: a formation on foot takes the truck
#' points it lacks from truck units in its hex and from units there that hold
#' more than their own men need (8.92, 8.97, 32.53), after the infantry that
#' was motorized historically (32.54), and truck units drive to
#' a formation that lacks them, up to twelve stages before its row (8.98). For the
#' Commonwealth supply units go by rail to units near
#' the line that are out of supply (32.34), and units
#' left on foot on the railway ride it west, two stacking points a stage, a
#' larger formation broken down for it and joined again (8.72 to 8.75,
#' 19.41, 19.43). The supply unit that either side may fly in a game-turn goes
#' to units of the open rows that are out of supply on their way, or none
#' flies (32.37). With `logistics = TRUE` supply and transport are left to
#' the random player.
#'
#' Each row has a small decision tree for the case that play leaves history,
#' the same in both ways of playing. A row waits for the rows in `requires`;
#' when one of them failed, `on_blocked` says whether it is skipped (`skip`)
#' or tried all the same (`proceed`). An assault that misses its outcome is
#' tried again in the next stage (`on_fail` `retry`), given up (`skip`), or
#' given up with the units sent to a place (`withdraw:<place>`). A row still
#' open `patience` stages after its last scheduled stage is given up. A move
#' is superseded when a later row for the same unit begins, which is how a
#' unit that fell behind joins the historical line again; it still counts as
#' done when all its units have gone through its hex. A row whose units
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
#'   front. They are sourced like the others. It also adds the tanks that some
#'   units had fit on some days: with scripted dice a breakdown roll (21.3) does
#'   not take a unit below the next of these figures, at five tanks a point (3.5).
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
#' @param part `"move"`, `"assault"`, `"barrage"`, `"bombard"` or `"surrender"`.
#'
#' @returns `history_script()` a list of five tibbles, with `continued` also
#'   the tank strengths the sources give, and the name of the scenario; `reenact_game()` a list with `run` (as [simulate_game()] gives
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
       front = mutate(read("front.csv"), across(c("turn", "stage"), as.numeric)),
       first = mutate(read("first.csv"), across(c("turn", "stage"), as.numeric)),
       strength = if (continued) mutate(table(further, "strength.csv"), across(c("turn", "stage", "tanks"), as.numeric)))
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
  last <- max(script_stage(script$orders$turn, script$orders$stage) + script$orders$stages - 1 + script$orders$patience, script_stage(script$checkpoints$turn, script$checkpoints$stage))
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
    if (action == "move_unit") {
      settle_early(journal, state)
      given_up <- script_surrenders(state, journal, side)
      if (length(given_up) > 0) return(given_up)
    }
    if (action == "choose_player_a") return(script_first(state, journal, side))
    if (action %in% names(scripted_parts)) return(script_orders(state, journal, scripted_parts[[action]], side))
    if (action == "move_supply_unit" && !state$options$logistics && journal$step == "truck convoy") {
      # 19.1, 32.16: a part that leaves its formation has no supply unit of its own, and gets the fullest before the others are ordered.
      orders <- if (side == "commonwealth") supply_ahead(state, journal, side, parts = TRUE) else list()
      if (length(orders) == 0) orders <- supply_follows(state, journal, side)
      # In a pause between two operations the supply units close up on the formations that march next.
      if (length(orders) == 0 && side == "commonwealth") orders <- supply_ahead(state, journal, side)
      if (length(orders) == 0 && side == "commonwealth") orders <- supply_follows(state, journal, side, ahead = 8)
      orders <- c(orders, script_convoys(state, journal, side))
      if (length(orders) > 0) journal$defaults[["move_supply_unit, towards units of the script"]] <- (journal$defaults[["move_supply_unit, towards units of the script"]] %||% 0) + 1
      return(orders)
    }
    if (action == "motorize_supply_unit" && !state$options$logistics) {
      orders <- c(if (side == "commonwealth") supply_lends(state, side), supply_trucks(state, side))
      if (length(orders) > 0) journal$defaults[["motorize_supply_unit, from the truck points in the hex"]] <- (journal$defaults[["motorize_supply_unit, from the truck points in the hex"]] %||% 0) + length(orders)
      return(orders)
    }
    if (action == "rearrange_supply" && !state$options$logistics) {
      orders <- fill_supply_units(state, side)
      if (length(orders) > 0) journal$defaults[["rearrange_supply, into the supply units that move"]] <- (journal$defaults[["rearrange_supply, into the supply units that move"]] %||% 0) + length(orders)
      return(orders)
    }
    if (action == "fly_supply_unit" && !state$options$logistics) {
      orders <- script_flight(state, journal, side)
      if (length(orders) > 0) journal$defaults[["fly_supply_unit, to units of the script"]] <- (journal$defaults[["fly_supply_unit, to units of the script"]] %||% 0) + 1
      return(orders)
    }
    if (action == "train_units") return(script_training(state, journal))
    if (action == "sail") {
      orders <- script_fleet(state, journal, side)
      if (length(orders) > 0) journal$defaults[["sail"]] <- (journal$defaults[["sail"]] %||% 0) + length(orders)
      return(orders)
    }
    if (action %in% names(transport_parts) && side == "commonwealth" && !state$options$logistics) {
      orders <- transport_parts[[action]](state, journal)
      label <- paste0(action, ", for the units of the script")
      if (length(orders) > 0) journal$defaults[[label]] <- (journal$defaults[[label]] %||% 0) + length(orders)
      return(orders)
    }
    if (action == "split_trucks" && side == "axis" && !state$options$logistics) {
      orders <- script_trucks(state, journal, side)
      if (length(orders) > 0) journal$defaults[["split_trucks, for the units of the script"]] <- (journal$defaults[["split_trucks, for the units of the script"]] %||% 0) + length(orders)
      return(orders)
    }
    if (action == "attach_unit" && side == "axis" && !state$options$logistics) {
      orders <- script_attach(state, journal, side)
      if (length(orders) > 0) journal$defaults[["attach_unit, for the units of the script"]] <- (journal$defaults[["attach_unit, for the units of the script"]] %||% 0) + length(orders)
      return(orders)
    }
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
  journal$first <- script$first
  journal$strength <- if (dice == "scripted") script$strength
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
  local_rulings(state)
  line <- journal$script[journal$script$id == row, ]
  journal$asked <- c(journal$asked, ask_key(state, row, unit, part))
  journal$event <- row
  on.exit(journal$event <- NULL)
  switch(part, move = reenact_move(state, line, unit, journal), assault = reenact_assault(state, line, journal), barrage = reenact_barrage(state, line, unit, journal),
         bombard = reenact_bombard(state, line, unit, journal), store = reenact_store(state, line, unit, journal),
         surrender = reenact_surrender(state, line, unit, journal))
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

scripted_parts <- c(move_unit = "move", fire_barrage = "barrage", close_assault = "assault", bombard_from_sea = "bombard")

silent_actions <- c("destroy_supply_units", "close_railway", "block_port", "set_reserve", "react", "react_supply_unit", "supply_raider", "move_raider",
                    "raid_hex", "sas_raid", "spot_raider", "land_commandos",
                    "reembark_commandos", "raid_on_rommel", "set_position", "barrage_facility", "fire_at_ships", "retreat_before_assault",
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

# 15.34: the hexes beside an enemy hex from which vehicles of the formation may not assault it, up an escarpment or through a salt marsh.
no_attack_from <- function(state, id, hexes, goal) {
  side <- unit_of(state, id)$side
  if (!goal %in% active_units(state, other_side(side))$hex) return(rep(FALSE, length(hexes)))
  inside <- with_attached(state, id)
  vehicles <- any(map_lgl(inside, \(one) unit_mover(state, one) != "foot" && !unit_of(state, one)$category %in% "infantry"))
  beside <- hexes %in% hex_neighbours(goal)
  beside[beside] <- map_lgl(hexes[beside], \(hex) assault_barred(hex_terrain(state$map, goal), hexside(state$map, hex, goal)$feature, vehicles, hex_terrain(state$map, hex)))
  beside
}

# The way of a formation towards a hex: the hex in reach with the cheapest way left to it (way_left) and room (9.2), by the cheapest path;
# a headquarters leads its units into an enemy zone of control as any unit may (10.2). It stops in an enemy zone of
# control only where it is going, as it could not go on from there to another hex of a zone (10.2).
way_towards <- function(state, id, goal, beside = FALSE, within = 0, extra = 0, leave = character()) {
  me <- unit_of(state, id)
  cpa <- unit_cpa(state, id)
  points <- min(cpa - me$cp_spent + extra, map_dbl(carried_with(state, id), \(one) voluntary_left(state, one)))
  if (!on_map(me$hex)) return(list(why = paste("is in", me$hex, "and not on the map")))
  if (points <= 0) return(list(why = "has no capability points left (8.1)"))
  if (any(held_in_base(state, with_attached(state, id)))) return(list(why = "is held in its base by the scenario"))
  foes <- unique(active_units(state, other_side(me$side))$hex)
  zones <- controlled_hexes(state, other_side(me$side))
  hostile <- setdiff(zones, unique(combat_units(state, me$side)$hex))
  reach <- filter(legal_moves(state, id, points), .data$hex != me$hex, !.data$hex %in% foes)
  far <- hex_distance(reach$hex, rep(goal, nrow(reach)))
  open <- (!reach$hex %in% hostile | far <= (goal %in% foes)) & !no_attack_from(state, id, reach$hex, goal)
  reach <- reach[open, ]
  far <- far[open]
  mover <- step_movers(state, id)
  mines <- minefields_for(state, me$side)
  # 10.2: the way left does not lead through enemy zones of control away from the goal, where the formation could not go on.
  shut <- hostile[hex_distance(hostile, rep(goal, length(hostile))) > (goal %in% foes)]
  left <- way_left(state, goal, c(me$hex, reach$hex), c(setdiff(foes, goal), shut), mover, mines, cpa)
  # 10.2: a formation shut in by enemy zones of control may have to step back first; the hexes to the goal do not show that, the whole way does.
  if (left[1] >= 1000 && all(left[-1] >= left[1])) left <- way_left(state, goal, c(me$hex, reach$hex), c(setdiff(foes, goal), shut), mover, mines, cpa, moves = 4)
  nearer <- reach$hex[order(left[-1], reach$cp)][sort(left[-1]) < left[1]]
  # 9.2: a unit that follows its formation leaves the hex the formation is sent to free for it.
  # Where the enemy holds that hex, the hexes beside it are left free too, for from there it is attacked, and a formation that is
  # to stand farther off does not go nearer.
  held <- goal %in% foes
  least <- if (beside) held + 1 else if (held) max(within, 1) else 0
  nearer <- nearer[hex_distance(nearer, rep(goal, length(nearer))) >= least]
  # Any hex as near to the goal as the row allows will do, also one from which the way on would be longer.
  near <- reach$hex[far <= within & far >= least]
  near <- near[order(left[-1][match(near, reach$hex)])]
  nearer <- c(near, setdiff(nearer, near))
  # 9.2: a hex that another formation is to reach in this stage is the last choice for a stop.
  nearer <- c(setdiff(nearer, setdiff(leave, goal)), intersect(nearer, setdiff(leave, goal)))
  if (length(nearer) == 0) return(list(why = "has no hex in reach that is nearer (8.3, 10.2)"))
  weight <- points_away(state, with_attached(state, id))
  why <- "finds no room in the hexes nearer (9.2)"
  full <- character()
  ways <- list()
  for (target in head(nearer, 40)) {
    if (!stack_ok(state, target, weight)) next
    path <- cheapest_path(state$map, me$hex, target, points, foes, hostile, mover, state$weather, mines, cpa = cpa)
    if (is.null(path) || length(path) < 2 || (me$hex %in% zones && path[2] %in% hostile)) next
    aside <- if (mover[1] == "foot") character() else crowded_roads(state, id, path[-1])
    cost <- path_cost(state$map, path, mover, state$weather, mines, cpa = cpa, off_road = aside)
    if (!all(cost$allowed) || sum(cost$cp) > points) {
      full <- union(full, aside)
      ways[[length(ways) + 1]] <- path[seq_len(1 + sum(cumprod(cost$allowed & cumsum(coalesce(cost$cp, Inf)) <= points)))]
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
  # 9.33: without a way round it goes beside the full road as far along the way as its points take it.
  for (path in ways) {
    while (length(path) >= 2 && !(path[length(path)] %in% nearer && stack_ok(state, path[length(path)], weight))) path <- path[-length(path)]
    if (length(path) < 2 || (me$hex %in% zones && path[2] %in% hostile)) next
    aside <- intersect(full, path[-1])
    if (can_run(state, id, sum(path_cost(state$map, path, mover, state$weather, mines, cpa = cpa, off_road = aside)$cp))) return(list(path = path, off_road = aside))
  }
  list(why = why)
}

# 8.3: how far each hex is from the goal, in capability points along the cheapest way where one is found within two
# moves of the goal (or as many as asked for), so that a formation goes round an escarpment or a held hex. Farther off it is the distance in hexes.
way_left <- function(state, goal, hexes, foes, mover, mines, cpa, moves = 2) {
  key <- paste(state$clock$turn, state$clock$stage, goal, paste(mover, collapse = "+"), cpa, moves, paste(sort(foes), collapse = " "))
  if (!identical(route_box$key, key)) {
    route_box$key <- key
    route_box$cost <- spread(state$map, goal, moves * cpa, NULL, foes, character(), mover = mover, weather = state$weather, minefields = mines, cpa = cpa)$cost
  }
  found <- unname(route_box$cost[hexes])
  if_else(is.na(found), 1000 + hex_distance(hexes, rep(goal, length(hexes))), found)
}

route_box <- new.env(parent = emptyenv())

# The supply units that stand for want of motorization points and hold fuel, from which others are filled (32.15).
supply_stores <- function(state, side) {
  filter(supply_units(state, side), !is.na(.data$name), .data$kind == "supply unit", on_map(.data$hex), .data$fuel >= 40,
         .data$motorization < supply_unit_limits("supply unit")$motorization)
}

# 32.15, 32.33: a supply unit that has used up its fuel drives back to the nearest store, is filled there and comes forward again.
# While it is the last with fuel in its hex it stays until it holds less than five points, unless no unit stands within two hexes.
supply_returns <- function(state, side, bound = character()) {
  limits <- supply_unit_limits("supply unit")
  all <- filter(supply_units(state, side), !is.na(.data$name), .data$kind == "supply unit", on_map(.data$hex))
  stores <- supply_stores(state, side)
  units <- all[all$motorization >= limits$motorization & get_mark(state, all$name, "moved in") == 0 & all$fuel < 12 & !all$hex %in% stores$hex, ]
  other <- map_dbl(seq_len(nrow(units)), \(i) sum(all$fuel[all$hex == units$hex[i] & all$name != units$name[i]]))
  near <- unique(combat_units(state, side)$hex)
  near <- near[on_map(near)]
  alone <- !map_lgl(units$hex, \(hex) any(hex_distance(rep(hex, length(near)), near) <= 2))
  units <- units[(units$fuel < 5 | other >= 12 | alone) & units$fuel + other >= 1 & !units$name %in% bound, ]
  if (nrow(units) == 0 || nrow(stores) == 0) return(list())
  mines <- minefields_for(state, side)
  foes <- c(active_units(state, other_side(side))$hex, setdiff(controlled_hexes(state, other_side(side)), active_units(state, side)$hex))
  for (i in seq_len(nrow(units))) {
    order <- drive_supply(state, units[i, ], stores$hex[order(hex_distance(stores$hex, rep(units$hex[i], nrow(stores))))][1], foes, mines)
    if (!is.null(order)) return(list(order))
  }
  list()
}

# 32.14, 32.32: a supply unit without fuel cannot be filled where the nearest store already holds as many supply units as may stand in a hex.
# Its motorization points are worth more to one of those: a truck unit takes them there.
supply_stranded <- function(state, side) {
  all <- filter(supply_units(state, side), !is.na(.data$name), .data$kind == "supply unit", on_map(.data$hex))
  stores <- supply_stores(state, side)
  units <- all[all$motorization >= supply_unit_limits("supply unit")$motorization & all$fuel < 5 & !all$hex %in% all$hex[all$fuel >= 5], ]
  if (nrow(units) == 0 || nrow(stores) == 0) return(units[0, ])
  nearest <- map_chr(units$hex, \(hex) stores$hex[which.min(hex_distance(stores$hex, rep(hex, nrow(stores))))])
  units[!map2_lgl(nearest, units$name, \(hex, name) supply_stack_ok(state, hex, "supply unit", name)), ]
}

supply_lends <- function(state, side) {
  units <- supply_stranded(state, side)
  trucks <- filter(convoy_units(state, side), on_map(.data$hex))
  units$truck <- trucks$unit_id[match(units$hex, trucks$hex)]
  units <- units[!is.na(units$truck), ]
  map2(units$name, units$truck, \(name, truck) order_of("motorize_supply_unit", name, truck, -supply_unit_limits("supply unit")$motorization))
}

# The order that brings a supply unit as near to a hex as it gets in the truck convoy phase (32.58), or NULL.
drive_supply <- function(state, me, goal, foes, mines) {
  cpa <- supply_unit_limits("supply unit")$cpa
  found <- reachable_hexes(state$map, me$hex, cpa, foes, character(), "truck", state$weather, mines, cpa = cpa)
  found <- found[hex_distance(found$hex, rep(goal, nrow(found))) < hex_distance(me$hex, goal), ]
  found <- found[map_lgl(found$hex, \(hex) supply_stack_ok(state, hex, "supply unit", me$name)), ]
  if (nrow(found) == 0) return(drive_round(state, me, goal, foes, mines))
  # 32.13: a supply unit is taken by a combat unit that enters its hex, so it stops within five hexes of one only where a combat unit of
  # its own side is within two, unless no other hex is nearer; then the hex farthest from the enemy comes first among equals.
  near <- unique(combat_units(state, other_side(me$side))$hex)
  near <- near[on_map(near)]
  own <- unique(combat_units(state, me$side)$hex)
  own <- own[on_map(own)]
  gap <- map_dbl(found$hex, \(hex) min(hex_distance(near, rep(hex, length(near))), 6))
  alone <- gap <= 5 & !map_lgl(found$hex, \(hex) any(hex_distance(own, rep(hex, length(own))) <= 2))
  to <- found$hex[order(alone, hex_distance(found$hex, rep(goal, nrow(found))), if_else(alone, -gap, 0), found$cp)][1]
  path <- cheapest_path(state$map, me$hex, to, cpa, foes, character(), "truck", state$weather, mines, cpa = cpa)
  if (length(path) >= 2) order_of("move_supply_unit", me$name, path) else NULL
}

# Where no hex in reach is nearer, as below an escarpment, the supply unit sets out on the cheapest way there and stops where its allowance ends.
drive_round <- function(state, me, goal, foes, mines) {
  cpa <- supply_unit_limits("supply unit")$cpa
  path <- cheapest_path(state$map, me$hex, goal, 20 * cpa, foes, character(), "truck", state$weather, mines, cpa = cpa)
  if (length(path) < 2) return(NULL)
  spent <- cumsum(path_cost(state$map, path, "truck", state$weather, mines, cpa = cpa)$cp)
  ends <- which(spent <= cpa)
  ends <- ends[map_lgl(path[ends + 1], \(hex) supply_stack_ok(state, hex, "supply unit", me$name))]
  if (length(ends) == 0) NULL else order_of("move_supply_unit", me$name, path[seq_len(max(ends) + 1)])
}

# 32.16, 32.33: a supply unit that may move goes towards the nearest unit of an open row that has no fuel or, with an assault before it, no
# ammunition in reach (32.21), and when all have both towards the nearest that is more than two hexes away. History
# gives no order for it; without it the script stops for want of fuel.
supply_follows <- function(state, journal, side, ahead = 2) {
  # 32.16: one that went ahead of a formation belongs to it until its marches are done, and waits for it or goes after it.
  bound <- sent_supply(state, journal, filter(supply_units(state, side), !is.na(.data$name), on_map(.data$hex)))
  back <- supply_returns(state, side, bound$name)
  if (length(back) > 0) return(back)
  soon <- journal$script$status == "waiting" & journal$script$index <= script_stage(state$clock$turn, state$clock$stage) + ahead
  # 32.16: a supply unit needs more stages than a large formation for a long way, so it is sent to one that marches within four stages.
  if (side == "commonwealth") soon <- soon | journal$script$id %in% long_marches(state, journal, side, 4)$row
  rows <- journal$script[(journal$script$status == "open" | soon) & journal$script$side == side & !journal$script$action %in% c("weather", "surrender"), ]
  named <- unlist(map(seq_len(nrow(rows)), \(i) row_units(rows[i, ])))
  fights <- unlist(map(which(rows$action != "move"), \(i) row_units(rows[i, ])))
  at <- match(unique(map_chr(in_play(state, unique(named)), \(name) leader_of(state, name))), state$units$name)
  at <- at[on_map(state$units$hex[at])]
  wants <- tibble(id = state$units$unit_id[at], hex = state$units$hex[at], fuel = map_dbl(state$units$unit_id[at], \(id) fuel_to_move(state, id)))
  together <- map_lgl(wants$id, \(id) any(state$units$name[match(with_attached(state, id), state$units$unit_id)] %in% fights))
  wants$ammunition <- if_else(together, map_dbl(wants$id, \(id) abstract_need(state, id, "assault")), 0)
  # 32.21: the units of a hex draw on the same supply units, and what follows them comes up only after the combat of the stage; they
  # need ammunition for the assault that misses its outcome and for the next one.
  wants$ammunition[together] <- 2 * map_dbl(wants$hex[together], \(hex) sum(wants$ammunition[together & wants$hex == hex]))
  later <- rows
  if (side == "commonwealth") later <- journal$script[journal$script$status %in% c("open", "waiting") & journal$script$index <= script_stage(state$clock$turn, state$clock$stage) + 8 & journal$script$side == side & journal$script$action == "move", ]
  left <- map_dbl(state$units$name[match(wants$id, state$units$unit_id)], \(name) {
    mine <- map_lgl(seq_len(nrow(later)), \(i) name %in% map_chr(in_play(state, row_units(later[i, ])), \(unit) leader_of(state, unit)))
    max(0, map_dbl(later$target[mine], \(place) hex_distance(state$units$hex[match(name, state$units$name)], place_hex(journal, place, state))))
  })
  # 32.24: a formation with more than one march ahead of it needs the fuel for two.
  wants$large <- wants$fuel >= 4
  # 32.23: going over the allowance on the way costs the payment again, so one that waits for its next march gathers fuel for four.
  names <- state$units$name[match(wants$id, state$units$unit_id)]
  waits <- !names %in% script_movers(state, journal, side)$name
  if (side == "commonwealth") wants$fuel <- wants$fuel * case_when(left > 15 & waits ~ 4, left > 15 ~ 2, .default = 1)
  # 29.6, 32.16: what comes up in this stage feeds the formations in the next, in the weather that the script has for it.
  next_day <- weather_ahead(state, journal)
  lacks <- !map_lgl(seq_len(nrow(wants)), \(i) in_supply(next_day, wants$id[i], ammunition = wants$ammunition[i], fuel = max(1, wants$fuel[i])))
  needy <- unique(wants$hex[lacks])
  units <- filter(supply_units(state, side), !is.na(.data$name), .data$kind == "supply unit", on_map(.data$hex))
  units <- units[units$motorization >= supply_unit_limits("supply unit")$motorization & get_mark(state, units$name, "moved in") == 0, ]
  stores <- supply_stores(state, side)
  units <- units[nrow(stores) == 0 | units$fuel >= 12, ]
  # 32.24: a supply unit that moves draws a fuel point from the supply units in its hex; one without it is not ordered.
  units <- units[map_lgl(units$hex, \(hex) sum(state$supplies$fuel[state$supplies$hex == hex & state$supplies$side == side & state$supplies$kind == "supply unit"]) >= 1), ]
  if (nrow(wants) == 0 || nrow(units) == 0) return(list())
  mines <- minefields_for(state, side)
  foes <- c(active_units(state, other_side(side))$hex, setdiff(controlled_hexes(state, other_side(side)), active_units(state, side)$hex))
  bound <- bound[bound$name %in% units$name, ]
  for (i in which(!is.na(bound$goal))) {
    order <- drive_supply(state, units[match(bound$name[i], units$name), ], bound$goal[i], foes, mines)
    if (!is.null(order)) return(list(order))
  }
  units <- units[!units$name %in% bound$name, ]
  # 32.16: units of the script that draw on a supply unit within two hexes keep one, the fullest; the others go to those in need. Where
  # supply units that stay there hold enough, none is kept.
  still <- filter(supply_units(state, side), .data$kind == "supply unit", on_map(.data$hex), !.data$name %in% units$name)
  kept <- unlist(map(setdiff(unique(wants$hex), needy), \(hex) {
    beside <- still[hex_distance(still$hex, rep(hex, nrow(still))) <= 2, ]
    if (sum(beside$ammunition) >= max(wants$ammunition[wants$hex == hex]) && sum(beside$fuel) >= max(wants$fuel[wants$hex == hex])) return(character())
    gap <- hex_distance(units$hex, rep(hex, nrow(units)))
    first <- order(gap > 2, gap > 0, -units$fuel, -units$ammunition)[sort(gap > 2) == 0]
    if (length(first) == 0) return(character())
    units$name[first[seq_len(min(which(cumsum(units$ammunition[first]) >= max(wants$ammunition[wants$hex == hex]) & cumsum(units$fuel[first]) >= max(wants$fuel[wants$hex == hex])), length(first)))]]
  }))
  stays <- march_keeps(state, journal, side, units)
  kept <- union(kept, stays)
  # A large formation with a long way ahead comes first, once in a stage: the supply unit that feeds it from afar would else follow another.
  key <- paste(state$clock$turn, state$clock$stage)
  if (!identical(journal$supplied$key, key)) journal$supplied <- list(key = key, hexes = character())
  if (side == "commonwealth") {
    near <- supply_units(state, side) |> filter(.data$kind == "supply unit", .data$fuel >= 12, on_map(.data$hex))
    long <- which(wants$large & left > 10 & !map_lgl(wants$hex, \(hex) any(hex_distance(near$hex, rep(hex, nrow(near))) <= 2)))
    for (hex in setdiff(wants$hex[long[order(-wants$fuel[long])]], journal$supplied$hexes)) {
      order <- nearest_supply(state, units[!units$name %in% kept, ], hex, foes, mines)
      journal$supplied$hexes <- c(journal$supplied$hexes, hex)
      if (!is.null(order)) return(list(order))
    }
  }
  order <- nearest_supply(state, units[!units$name %in% kept, ], needy, foes, mines)
  if (!is.null(order)) return(list(order))
  units <- units[!units$name %in% stays, ]
  # An Axis formation with a few hexes to go and no assault before it does with the supply it has: a supply unit that drives up to it
  # would feed the camps beside it.
  if (side == "axis") wants <- wants[which(together | left > 10), ]
  if (nrow(wants) == 0) return(list())
  # 32.33: a supply unit goes with a formation in the movement phase only from the hex they share; each large one gets its own.
  # One that came up earlier in the phase counts as well.
  fed <- filter(supply_units(state, side), .data$kind == "supply unit", .data$motorization >= supply_unit_limits("supply unit")$motorization, .data$fuel >= 12)
  bare <- setdiff(unique(wants$hex[wants$large]), c(units$hex, fed$hex))
  own <- units$name[units$hex %in% wants$hex & !duplicated(units$hex)]
  # 32.16: one that is kept beside other units goes only where it is within reach already.
  own <- c(own, kept[map_lgl(units$hex[match(kept, units$name)], \(hex) !any(hex_distance(rep(hex, length(bare)), bare) <= 2))])
  order <- nearest_supply(state, units[!units$name %in% own, ], bare, foes, mines)
  if (!is.null(order)) return(list(order))
  all <- unique(wants$hex)
  far <- units[map_lgl(units$hex, \(hex) min(hex_distance(rep(hex, length(all)), all)) > 2), ]
  order <- nearest_supply(state, far, all, foes, mines)
  if (is.null(order)) list() else list(order)
}

weather_ahead <- function(state, journal) {
  row <- which(journal$script$action == "weather" & journal$script$index == script_stage(state$clock$turn, state$clock$stage) + 1)
  if (length(row) == 0) return(state)
  state$weather$kind <- journal$script$outcome[row[1]]
  state$weather$sections <- LETTERS[1:5]
  state
}

# The large formations of a side that are to march more than fifteen hexes on a row that begins within some stages, with the fuel for two
# marches (32.23, 32.24).
long_marches <- function(state, journal, side, stages) {
  now <- script_stage(state$clock$turn, state$clock$stage)
  rows <- journal$script[journal$script$status == "waiting" & journal$script$index %in% (now + seq_len(stages)) & journal$script$side == side & journal$script$action == "move", ]
  found <- bind_rows(map(seq_len(nrow(rows)), \(i) {
    names <- in_play(state, row_units(rows[i, ]))
    # 19.1, 32.24: a part that is still attached to a formation that stays needs fuel for itself only, and for the truck points that it is to get.
    over <- state$units$name[match(state$units$attached_to[match(names, state$units$name)], state$units$unit_id)]
    part <- !is.na(over[!over %in% names])
    names <- names[!over %in% names]
    ids <- find_unit(state, names)
    tibble(row = rows$id[i], id = ids, goal = rep(place_hex(journal, rows$target[i], state), length(names)), from = state$units$hex[match(ids, state$units$unit_id)],
           need = 2 * map2_dbl(ids, part, \(id, own) fuel_to_move(state, id, ride = own)), part = part)
  }))
  if (nrow(found) == 0) return(tibble(row = numeric(), id = numeric(), goal = character(), from = character(), need = numeric(), part = logical()))
  found <- found[on_map(found$from), ]
  found <- found[hex_distance(found$from, found$goal) > 3, ]
  # 32.16, 32.24: units that set out within two hexes of each other draw on the same supply units.
  alone <- distinct(found, .data$id, .keep_all = TRUE)
  shared <- map_dbl(found$from, \(hex) sum(alone$need[hex_distance(alone$from, rep(hex, nrow(alone))) <= 2]))
  found <- mutate(found, need = shared)[found$need >= 8, ]
  found[hex_distance(found$from, found$goal) > 15, ]
}

# The supply units that supply_ahead() sent and that still hold the fuel for a march, while the formation they went for has a march open or within four
# stages; `goal` is the hex of the formation where it has passed them, else NA.
sent_supply <- function(state, journal, units) {
  names <- intersect(names(journal$sent), units$name)
  now <- script_stage(state$clock$turn, state$clock$stage)
  coming <- journal$script[journal$script$status %in% c("open", "waiting") & journal$script$action == "move" & journal$script$index <= now + 4, ]
  coming <- coming[order(coming$index), ]
  bind_rows(tibble(name = character(), goal = character()), map(names, \(name) {
    march <- journal$script[match(journal$sent[[name]], journal$script$id), ]
    mine <- in_play(state, row_units(march))
    rows <- which(map_lgl(seq_len(nrow(coming)), \(i) any(mine %in% row_units(coming[i, ]))))
    if (length(rows) == 0 || units$fuel[match(name, units$name)] < fuel_to_move(state, find_unit(state, mine[1]), ride = TRUE)) return(NULL)
    to <- place_hex(journal, coming$target[rows[1]], state)
    at <- state$units$hex[match(leader_of(state, mine[1]), state$units$name)]
    here <- units$hex[match(name, units$name)]
    if (!on_map(at)) return(NULL)
    tibble(name = name, goal = if (here != at && hex_distance(at, to) < hex_distance(here, to)) at else NA_character_)
  }))
}

# 32.16, 32.33: a large formation marches farther in a stage than the supply units that follow it. When it sets out within two stages on a way of
# more than fifteen hexes, one of the supply units beside it goes ahead on that way, as long as the others there hold the fuel it needs.
# So it was before the march on Msus, for which a field supply depot was formed 25 miles south-west of Mechili (Playfair XIX p. 355).
supply_ahead <- function(state, journal, side, parts = FALSE) {
  marches <- long_marches(state, journal, side, 2)
  if (parts) marches <- marches[marches$part & !marches$row %in% unlist(journal$sent), ]
  all <- filter(supply_units(state, side), !is.na(.data$name), .data$kind == "supply unit", on_map(.data$hex))
  ready <- all$motorization >= supply_unit_limits("supply unit")$motorization & get_mark(state, all$name, "moved in") == 0
  mines <- minefields_for(state, side)
  foes <- c(active_units(state, other_side(side))$hex, setdiff(controlled_hexes(state, other_side(side)), active_units(state, side)$hex))
  # 32.21: none leaves units that stand before the goal of an assault that comes within two stages; what stays behind holds the ammunition
  # for one that is due already.
  now <- script_stage(state$clock$turn, state$clock$stage)
  fights <- journal$script[journal$script$status %in% c("open", "waiting") & journal$script$index <= now + 2 & journal$script$side == side & journal$script$action == "assault", ]
  storm <- bind_rows(tibble(hex = character(), rounds = numeric()), map(seq_len(nrow(fights)), \(i) {
    ids <- find_unit(state, unique(map_chr(in_play(state, row_units(fights[i, ])), \(name) leader_of(state, name))))
    hexes <- state$units$hex[match(ids, state$units$unit_id)]
    before <- on_map(hexes)
    before[before] <- hex_distance(hexes[before], rep(place_hex(journal, fights$target[i], state), sum(before))) %in% 0:5
    tibble(hex = hexes[before], rounds = if (fights$index[i] > now) rep(Inf, sum(before)) else map_dbl(ids[before], \(id) abstract_need(state, id, "assault")))
  }))
  # 10.29: a goal that the enemy holds or controls is closed to it, so it makes for the nearest open hex.
  marches$goal <- map2_chr(marches$goal, marches$from, \(goal, from) {
    if (!goal %in% foes) return(goal)
    open <- setdiff(state$map$hexes$hex, foes)
    open[order(hex_distance(open, rep(goal, length(open))), hex_distance(open, rep(from, length(open))))][1]
  })
  about <- \(hexes, hex) hex_distance(hexes, rep(hex, length(hexes))) <= 2
  spared <- \(row) {
    rest <- all[-row, ]
    fuel <- map_lgl(which(about(marches$from, all$hex[row])), \(i) sum(rest$fuel[about(rest$hex, marches$from[i])]) >= marches$need[i])
    rounds <- map_lgl(unique(storm$hex[about(storm$hex, all$hex[row])]), \(hex) sum(rest$ammunition[about(rest$hex, hex)]) >= sum(storm$rounds[about(storm$hex, hex)]))
    all(fuel, rounds)
  }
  for (i in seq_len(nrow(marches))) {
    near <- hex_distance(all$hex, rep(marches$from[i], nrow(all))) <= 2
    go <- which(near & ready & all$fuel >= 24)
    go <- go[map_lgl(go, spared)]
    if (length(go) == 0) next
    order <- drive_round(state, all[go[which.max(all$fuel[go])], ], marches$goal[i], foes, mines)
    if (!is.null(order)) {
      journal$sent <- c(journal$sent[names(journal$sent) != order$arguments[[1]]], set_names(marches$row[i], order$arguments[[1]]))
      return(list(order))
    }
  }
  list()
}

# 32.16, 32.24: a large formation that is to march more than fifteen hexes within the next eight stages keeps the supply units within two
# hexes that hold the fuel for two marches, also while it waits; a supply unit that leaves in the pause does not come back in time.
march_keeps <- function(state, journal, side, units) {
  if (side != "commonwealth") return(character())
  marches <- long_marches(state, journal, side, 8)
  kept <- character()
  for (i in seq_len(nrow(marches))) {
    near <- units[hex_distance(units$hex, rep(marches$from[i], nrow(units))) <= 2, ]
    near <- near[order(-near$fuel), ]
    kept <- union(kept, near$name[lag(cumsum(near$fuel), default = 0) < marches$need[i]])
  }
  kept
}

# 32.24: the fuel points that a formation draws for one move.
fuel_to_move <- function(state, id, ride = FALSE) {
  rows <- state$units[match(with_attached(state, id), state$units$unit_id), ]
  sum(abstract_unit_fuel(rows$category, rows$stacking, pmax(rows$light + rows$medium + rows$heavy, as.numeric(ride)), rows$name))
}

nearest_supply <- function(state, units, goals, foes, mines) {
  if (length(goals) == 0 || nrow(units) == 0) return(NULL)
  gaps <- outer(units$hex, goals, hex_distance)
  for (pair in order(gaps)) {
    if (gaps[pair] == 0) next
    order <- drive_supply(state, units[row(gaps)[pair], ], goals[col(gaps)[pair]], foes, mines)
    if (!is.null(order)) return(order)
  }
  NULL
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

afloat <- function(state, names) names[names %in% state$ships$ship[state$ships$current > 0]]

# 30.15, 30.16, 30.21, 30.25: the ships of the script put to sea in the stage of their row, to the coastal hex from which they
# bombard its target. Until then they stay in port, since a ship that has been out or has fired is held there for some stages;
# the random player sends out the other ships.
script_fleet <- function(state, journal, side) {
  open_rows(journal, state)
  rows <- journal$script[journal$script$action == "bombard" & journal$script$status %in% c("waiting", "open"), ]
  kept <- unique(unlist(map(seq_len(nrow(rows)), \(i) row_units(rows[i, ]))))
  orders <- list()
  for (i in which(rows$status == "open")) {
    goal <- place_hex(journal, rows$target[i], state)
    near <- c(goal, hex_neighbours(goal))
    near <- near[near %in% state$map$hexes$hex[state$map$hexes$coastal %in% TRUE]]
    ships <- afloat(state, row_units(rows[i, ]))
    ships <- ships[!ship_recalled(state, ships) & !state$ships$hex[match(ships, state$ships$ship)] %in% near[1]]
    if (length(near) > 0) orders <- c(orders, map(ships, \(ship) order_of("sail", ship, near[1], sea_hexes = 100)))
  }
  if (length(orders) > 0) return(orders)
  keep(random_player(state, "sail", side), \(order) !order$arguments[[1]] %in% kept)
}

# 9.31, 9.33: a stack that has moved can fill the road for the next. The marches come first, by the stage they are due and then by the
# distance left, so that a formation that goes on passes before one that halts on its way; the approach to an assault comes after.
marching_order <- function(state, journal, rows) {
  left <- map_dbl(seq_len(nrow(rows)), \(i) {
    at <- state$units$hex[match(in_play(state, row_units(rows[i, ])), state$units$name)]
    max(0, hex_distance(at[on_map(at)], rep(place_hex(journal, rows$target[i], state), sum(on_map(at)))))
  })
  goals <- map_chr(rows$target, \(target) place_hex(journal, target, state))
  # 9.2: a formation that stands where another is sent leaves first.
  stands <- map_lgl(seq_len(nrow(rows)), \(i) any(state$units$hex[match(row_units(rows[i, ]), state$units$name)] %in% setdiff(goals[rows$action == "move" & rows$within == 0], goals[i])))
  rows[order(rows$action != "move", rows$index + rows$stages, !stands, -left), ]
}

# Where several open rows send the same units against different formations, as after the fall of a town whose garrison stands in
# more than one hex, the units take the formation nearest to them first; the sources give no order for it.
nearest_target <- function(state, rows) {
  hunts <- which(rows$action == "assault" & str_starts(rows$target, "unit:"))
  at <- state$units$hex[match(map_chr(hunts, \(i) row_units(rows[i, ])[1]), state$units$name)]
  to <- state$units$hex[match(str_remove(rows$target[hunts], "^unit:"), state$units$name)]
  gap <- if_else(on_map(at) & on_map(to), hex_distance(at, to), Inf)
  first <- hunts[order(gap)]
  first <- first[!duplicated(rows$unit[first])]
  rows[!seq_len(nrow(rows)) %in% setdiff(hunts, first), ]
}

script_orders <- function(state, journal, part, side) {
  open_rows(journal, state)
  verbs <- switch(part, move = c("move", "assault", "barrage"), part)
  rows <- journal$script[journal$script$status == "open" & journal$script$side == side & journal$script$action %in% verbs, ]
  rows <- nearest_target(state, rows)
  if (part == "move") rows <- marching_order(state, journal, rows)
  orders <- list()
  for (i in seq_len(nrow(rows))) {
    line <- rows[i, ]
    goal <- place_hex(journal, line$target, state)
    names <- if (part == "bombard") afloat(state, row_units(line)) else in_play(state, row_units(line))
    if (part == "assault") names <- names[1]
    if (part == "move" && line$action != "move") names <- unique(map_chr(names, \(name) leader_of(state, name)))
    # 9.2, 10.2: a formation with parts in two assaults takes its place before the nearer enemy, from where it could not go on.
    if (part == "move" && line$action == "assault") {
      names <- names[!map_lgl(names, \(name) any(map_lgl(which(rows$action == "assault" & rows$id != line$id), \(j) {
        at <- state$units$hex[match(name, state$units$name)]
        name %in% map_chr(in_play(state, row_units(rows[j, ])), \(unit) leader_of(state, unit)) && !name %in% row_units(line) &&
          on_map(at) && hex_distance(at, place_hex(journal, rows$target[j], state)) < hex_distance(at, goal)
      })))]
    }
    if (part == "move" && line$action == "move") names <- names[map_lgl(names, \(name) leader_of(state, name) == name || !leader_of(state, name) %in% names)]
    # A unit that has done a row of its own no earlier than this one stays where that row sent it.
    sent <- journal$script[journal$script$status == "done" & journal$script$action == "move" & journal$script$index >= line$index, ]
    behind <- if (part == "move") setdiff(followers(state, names), unlist(map(list(rows, sent), \(own) unlist(map(seq_len(nrow(own)), \(j) row_units(own[j, ])))))) else character()
    spare <- if (side == "commonwealth" && line$action %in% c("move", "assault") && part %in% c("move", "assault")) beside_store(state, line, goal, held = part == "assault")
    if (part == "assault") spare <- head(spare, 1)
    for (name in spare[!map_chr(spare, \(name) ask_key(state, line$id, name, "store")) %in% journal$asked]) {
      orders[[length(orders) + 1]] <- order_of("reenact_order", line$id, name, "store", journal)
    }
    for (name in setdiff(c(names, behind), if (part == "move") spare)) {
      if (ask_key(state, line$id, name, part) %in% journal$asked) next
      at <- state$units$hex[match(name, state$units$name)]
      # The barrage step of the enemy's phase may come before the guns have marched; they are asked again in their own.
      if (part == "barrage" && !(on_map(at) && hexes_adjacent(at, goal))) next
      if (part == "move" && side == "commonwealth" && !state$options$logistics) {
        if (name %in% rail_queue(state, journal)$name) next
        join <- join_hex(state, journal, name, goal)
        if (!is.na(join)) {
          if (at != join) orders[[length(orders) + 1]] <- order_of("reenact_order", line$id, name, part, journal)
          next
        }
      }
      if (part == "move" && on_map(at) && hex_distance(at, goal) <= max(line$within, line$action != "move") + name %in% behind &&
          !(line$action == "assault" && no_attack_from(state, find_unit(state, name), at, goal))) next
      orders[[length(orders) + 1]] <- order_of("reenact_order", line$id, name, part, journal)
    }
  }
  orders
}

# 7.15: the holder of the initiative names the side that moves first in the stage. The script names it where the order of the moves
# matters; in the other stages the holder moves first.
script_first <- function(state, journal, side) {
  if (!side %in% state$clock$initiative || !is.na(state$clock$player_a)) return(list())
  named <- journal$first$first[journal$first$turn == state$clock$turn & journal$first$stage == state$clock$stage]
  list(order_of("choose_player_a", c(named, side)[1]))
}

# 17.5, 17.52: units that gave themselves up in history are surrendered in the movement step of their own side to an enemy combat unit
# beside them; everything in the hex goes with them.
script_surrenders <- function(state, journal, side) {
  open_rows(journal, state)
  rows <- journal$script[journal$script$status == "open" & journal$script$side == side & journal$script$action == "surrender", ]
  near <- combat_units(state, other_side(side))$hex
  orders <- list()
  for (i in seq_len(nrow(rows))) for (name in in_play(state, row_units(rows[i, ]))) {
    at <- state$units$hex[match(name, state$units$name)]
    if (ask_key(state, rows$id[i], name, "surrender") %in% journal$asked || !on_map(at) || !any(near %in% hex_neighbours(at))) next
    orders[[length(orders) + 1]] <- order_of("reenact_order", rows$id[i], name, "surrender", journal)
  }
  orders
}

reenact_surrender <- function(state, line, unit, journal) {
  if (!unit %in% in_play(state, unit)) return(state)
  hex <- unit_of(state, unit)$hex
  takers <- combat_units(state, other_side(line$side))
  for (id in takers$unit_id[takers$hex %in% hex_neighbours(hex)]) {
    done <- carry_out(state, order_of("voluntary_surrender", hex, id))
    if (is.na(done$case)) break
  }
  note_order(journal, state, line, unit, "voluntary_surrender", if (is.na(done$case)) "played" else "refused", done$case, done$why %||% NA_character_,
             paste("in", hex, "to", unit_of(state, id)$name))
  done$state %||% state
}

# 32.13, 32.16: supply units of the enemy near the place feed its garrison, and a combat unit that enters their hex captures them. The units
# of a formation that find no room beside the place see to those that no combat unit guards. Lorries and replacement points that stand
# with them are attacked first (8.13, 20.42).
beside_store <- function(state, line, goal, held) {
  free <- setdiff(followers(state, in_play(state, row_units(line))), NA_character_)
  at <- state$units$hex[match(free, state$units$name)]
  free <- free[on_map(at)]
  free[!is.na(map_chr(free, \(name) store_hex(state, name, goal, held)))]
}

store_hex <- function(state, name, goal, held) {
  me <- state$units[match(name, state$units$name), ]
  if (hex_distance(me$hex, goal) > 3 || me$category != "infantry") return(NA_character_)
  stores <- unique(state$supplies$hex[which(state$supplies$side != me$side & state$supplies$kind == "supply unit" & state$supplies$ammunition > 0)])
  stores <- setdiff(intersect(stores, hex_neighbours(me$hex)), c(goal, combat_units(state, other_side(me$side))$hex))
  stores <- stores[(stores %in% active_units(state, other_side(me$side))$hex) == held]
  stores[1]
}

reenact_store <- function(state, line, unit, journal) {
  goal <- place_hex(journal, line$target, state)
  attack <- current_step(state)$key == "assault"
  hex <- store_hex(state, unit, goal, attack)
  if (is.na(hex)) return(state)
  order <- order_of("move_unit", find_unit(state, unit), c(unit_of(state, unit)$hex, hex))
  if (attack) {
    near <- beside_store(state, line, goal, TRUE)
    near <- find_unit(state, near[map_chr(near, \(name) store_hex(state, name, goal, TRUE)) == hex])
    near <- near[map_lgl(near, \(id) may_fight(state, id, assault = TRUE))]
    order <- order_of("close_assault", near, hex)
    if (journal$dice == "scripted") {
      foes <- active_units(state, other_side(line$side))
      found <- search_assault(state, near, hex, "taken", foes$unit_id[foes$hex == hex], journal)
      order$arguments <- c(order$arguments, list(attacker_roll = found$rolls[["attacker"]], defender_roll = found$rolls[["defender"]],
                                                 morale_rolls = unname(found$rolls[c("attacker_morale", "defender_morale")])))
      charts <- c(attacker = "15.79 attacker", defender = "15.79 defender", attacker_morale = "17.4 attacker", defender_morale = "17.4 defender")
      for (die in names(charts)) note_override(journal, played_at(state), line, paste("supply units in", hex), charts[[die]], found$rolls[[die]], found$best$class, found$best$class != "held", found$tried)
    }
  }
  done <- carry_out(state, order)
  note_order(journal, state, line, unit, order$action, if (is.na(done$case)) "played" else "refused", done$case, done$why %||% NA_character_,
             paste("the supply units in", hex, "that feed", goal))
  require_rule(is.na(done$case), done$case, done$why)
  done$state
}

unit_gone <- function(state, target) {
  str_starts(target, "unit:") && !state$units$active[match(str_remove(target, "^unit:"), state$units$name)] %in% TRUE
}

open_rows <- function(journal, state) {
  now <- script_stage(state$clock$turn, state$clock$stage)
  script <- journal$script
  for (i in which(script$status == "waiting" & script$index <= now & script$action != "weather")) {
    needs <- as.numeric(str_split_1(script$requires[i] %|NA|% "", ";"))
    at <- match(needs[!is.na(needs)], script$id)
    # A surrender follows the first assault, whether that has given its outcome or not.
    needs <- if_else(script$action[i] == "surrender" & script$attempts[at] > 0, "done", script$status[at])
    if (any(needs %in% c("waiting", "open"))) next
    blocked <- any(needs != "done")
    if (blocked) branch(journal, script$id[i], "a required row failed", script$on_blocked[i])
    script$status[i] <- if (blocked && script$on_blocked[i] == "skip") "skipped" else "open"
    script$opened[i] <- now
    if (script$status[i] == "skipped") script$closed[i] <- now
    # A row that finishes off a formation has nothing left to do when the assault before it destroyed it.
    if (script$status[i] == "open" && script$action[i] == "assault" && unit_gone(state, script$target[i])) {
      script$status[i] <- "done"
      script$result[i] <- "destroyed"
      script$closed[i] <- now
    }
  }
  journal$script <- script
  supersede_moves(journal, now)
}

# A row that a later one supersedes is a station on the march of its units. It is done when each of them has gone through the hex
# of the row, or as near to it as the row allows, before or on the way to the later goal.
pass_stations <- function(journal, state, unit, path) {
  past <- journal$script[journal$script$status %in% c("open", "superseded") & journal$script$action == "move", ]
  for (i in seq_len(nrow(past))) {
    names <- row_units(past[i, ])
    if (!unit %in% names) next
    goal <- place_hex(journal, past$target[i], state)
    if (min(hex_distance(path, rep(goal, length(path)))) > past$within[i]) next
    key <- as.character(past$id[i])
    journal$passed[[key]] <- union(journal$passed[[key]], unit)
    if (past$status[i] == "superseded" && all(in_play(state, names) %in% journal$passed[[key]])) close_row(journal, past$id[i], "done", "gone through on the way", state)
  }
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

reenact_move <- function(state, line, unit, journal, gone = character()) {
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
  join <- if (line$side == "commonwealth" && !state$options$logistics) join_hex(state, journal, unit, goal) else NA_character_
  joins <- !is.na(join)
  if (joins) goal <- join
  aside <- if (joins) character() else past_helpless(state, id, goal)
  if (length(aside) > 0) {
    done <- carry_out(state, order_of("move_unit", id, aside))
    note_order(journal, state, line, unit, "move_unit", if (is.na(done$case)) "played" else "refused", done$case, done$why %||% NA_character_,
               paste(aside[1], "to", aside[2], "for", goal))
    if (is.na(done$case)) return(reenact_move(done$state, line, unit, journal))
  }
  way <- way_towards(state, id, goal, beside = !joins && !unit %in% row_units(line) && !leader_of(state, unit) %in% row_units(line) && line$action == "move",
                     within = if (joins || line$action != "move" || !unit %in% row_units(line) && !leader_of(state, unit) %in% row_units(line)) 0 else line$within,
                     leave = due_goals(state, journal, line))
  way <- forced_march(state, line, id, goal, way, unit %in% row_units(line) || leader_of(state, unit) %in% row_units(line))
  if (is.null(way$path)) {
    note_order(journal, state, line, unit, "move_unit", "no order", detail = paste0("in ", unit_of(state, id)$hex, " for ", goal, ": ", way$why))
    return(state)
  }
  done <- carry_out(state, order_of("move_unit", id, way$path, off_road = way$off_road))
  note_order(journal, state, line, unit, "move_unit", if (is.na(done$case)) "played" else "refused", done$case, done$why %||% NA_character_,
             paste(way$path[1], "to", tail(way$path, 1), "for", goal))
  require_rule(is.na(done$case), done$case, done$why)
  pass_stations(journal, state, unit, way$path)
  # 10.29: lorries of the enemy that stood in the way are taken when the formation comes beside them, and it goes on with what it has left.
  end <- tail(way$path, 1)
  if (hex_distance(end, goal) > line$within && road_opened(state, done$state, end, line$side) && !is.null(way_towards(done$state, id, goal, within = line$within)$path)) {
    return(reenact_move(done$state, line, unit, journal, gone = c(gone, head(way$path, -1))))
  }
  key <- paste(state$clock$turn, state$clock$stage)
  journal$departed <- bind_rows(journal$departed[journal$departed$key == key, ], tibble(key = key, unit = unit, hex = c(gone, way$path)[1]))
  supply_comes(done$state, line, unit, id, c(gone, way$path), journal)
}

road_opened <- function(before, after, hex, side) {
  stood <- active_units(before, other_side(side))
  any(!stood$unit_id[stood$hex %in% hex_neighbours(hex)] %in% active_units(after, other_side(side))$unit_id)
}

# The hexes that other open rows of the side are to reach in this stage and have not reached yet.
due_goals <- function(state, journal, line) {
  now <- script_stage(state$clock$turn, state$clock$stage)
  rows <- journal$script[journal$script$status == "open" & journal$script$side == line$side & journal$script$action == "move" & journal$script$id != line$id, ]
  rows <- rows[rows$within == 0 & rows$index + rows$stages - 1 <= now, ]
  goals <- map_chr(rows$target, \(target) place_hex(journal, target, state))
  goals[map2_lgl(rows$unit, goals, \(unit, goal) !all(state$units$hex[match(str_split_1(unit, "; *"), state$units$name)] %in% goal))]
}

# 10.29: a unit without strength that is alone in an enemy zone of control is captured when a combat unit moves beside it. A formation that
# stands beside its place already, where such a unit has come in after it, goes to another hex beside the place and enters it from there.
past_helpless <- function(state, id, goal) {
  here <- unit_of(state, id)
  if (!on_map(here$hex) || hex_distance(here$hex, goal) != 1) return(character())
  there <- filter(state$units, .data$active, .data$side != here$side, .data$hex == goal)
  if (nrow(there) == 0 || !all(there$category %in% setdiff(non_combat, "raider"))) return(character())
  steps <- filter(legal_moves(state, id), .data$hex != here$hex, .data$hex %in% intersect(hex_neighbours(here$hex), hex_neighbours(goal)))
  for (to in steps$hex[order(steps$cp)]) {
    done <- carry_out(state, order_of("move_unit", id, c(here$hex, to)))
    if (is.na(done$case) && !any(done$state$units$active & done$state$units$side != here$side & done$state$units$hex == goal)) return(c(here$hex, to))
  }
  character()
}

# 6.21, 8.17: a unit may spend more than its allowance and loses a point of cohesion for each point over it. A formation of a row that is due
# does so when that brings it to its place in the stage, for fifteen points at most and only as long as its cohesion does not fall below -15;
# on the way to an assault or a barrage for five.
forced_march <- function(state, line, id, goal, way, named) {
  due <- script_stage(state$clock$turn, state$clock$stage) >= line$index + line$stages - 1
  near <- if (line$action == "move") line$within else 1
  here <- tail(way$path %||% unit_of(state, id)$hex, 1)
  if (!due || !named || hex_distance(here, goal) <= near) return(way)
  extra <- min(if (line$action == "move") 15 else 5, unit_of(state, id)$cohesion + 15)
  # 8.17: what the assault itself costs is kept.
  if (line$action == "assault") {
    carried <- carried_with(state, id)
    extra <- min(extra, map_dbl(carried, \(one) voluntary_left(state, one) - fight_cp(state, one, assault = TRUE)) - unit_cpa(state, id) + unit_of(state, id)$cp_spent)
  }
  if (extra <= 0) return(way)
  more <- way_towards(state, id, goal, within = near, extra = extra)
  if (!is.null(more$path) && hex_distance(tail(more$path, 1), goal) <= near) more else way
}

# The units that the open rows of the Commonwealth have on the way, each with the hex it is sent to: the units of the rows, the
# headquarters that carry them, and the units that follow (19.1). `far` is the distance left, to the
# farthest place where a unit has more than one row. `soon` adds the rows that are due to open within so many stages.
script_movers <- function(state, journal, side = "commonwealth", soon = 0) {
  open_rows(journal, state)
  now <- script_stage(state$clock$turn, state$clock$stage)
  rows <- journal$script[(journal$script$status == "open" | journal$script$status == "waiting" & journal$script$index <= now + soon) & journal$script$side == side & journal$script$action %in% c("move", "assault", "barrage"), ]
  listed <- unlist(map(seq_len(nrow(rows)), \(j) row_units(rows[j, ])))
  movers <- bind_rows(map(seq_len(nrow(rows)), \(i) {
    names <- unique(map_chr(in_play(state, row_units(rows[i, ])), \(name) leader_of(state, name)))
    names <- c(names, setdiff(followers(state, names), listed))
    tibble(name = names, goal = rep(place_hex(journal, rows$target[i], state), length(names)))
  }))
  if (nrow(movers) == 0) return(tibble(name = character(), goal = character(), unit_id = integer(), hex = character(), far = numeric()))
  at <- match(movers$name, state$units$name)
  movers$unit_id <- state$units$unit_id[at]
  movers$hex <- state$units$hex[at]
  movers <- movers[on_map(movers$hex) & is.na(state$units$attached_to[at]), ]
  movers$far <- hex_distance(movers$hex, movers$goal)
  movers$far <- map_dbl(movers$name, \(name) max(movers$far[movers$name == name]))
  movers[!duplicated(movers$name), ]
}

# What a formation lacks in truck points to carry its men on foot: a light point carries half a strength point, a medium
# one and a heavy two (8.92, 8.95); the trucks of the headquarters carry what is attached to it (8.96).
trucks_lacking <- function(state, id) {
  inside <- with_attached(state, id)
  held <- state$units[match(inside, state$units$unit_id), ]
  slow <- coalesce(state$strength$cpa, 0) <= 10 & state$strength$unit_id %in% inside
  sum(state$strength$toe[slow]) - sum(0.5 * held$light + held$medium + 2 * held$heavy)
}

# What script_trucks() finds out for script_convoys() is kept for each side by itself.
transport_notes <- function(journal, side) {
  if (side == "commonwealth") return(journal)
  if (is.null(journal$axis)) journal$axis <- new.env(parent = emptyenv())
  journal$axis
}

# 8.92, 8.96, 8.97, 32.53: truck points carry infantry that has none of its own, and they are attached and detached in the
# organization phase. A formation of the script with more than ten hexes to go takes the medium points it lacks from the truck
# units in its hex and from units there that hold more than their own men need. Infantry that was motorized historically
# and has lost its last truck point is served before all others, since no other is carried until it is (32.54). What units
# still hold too much goes to the truck unit in their hex, for formations elsewhere and for supply units with fuel that
# stand without the points to move (32.32, see supply_trucks). A formation whose hex has too few is noted in `fetch` when
# the truck units elsewhere have enough (script_convoys); it is noted in `on_foot` when they have not or when 32.54 bars it.
# History gives no order for it: the divisions came up by lorry and by rail, and the game lands the lorries with whoever
# arrives with them (4.43).
script_trucks <- function(state, journal, side = "commonwealth") {
  movers <- script_movers(state, journal, side, soon = 12)
  notes <- transport_notes(journal, side)
  movers$parting <- if (side == "commonwealth") parting_lack(state, journal, movers$name) else rep(0, nrow(movers))
  busy <- movers$name[movers$far > 3]
  # 8.97: the battalions of a formation that stays where it is lend their points as well, but only to a formation in their hex.
  lenders <- filter(active_units(state, side), on_map(.data$hex), .data$category == "infantry", .data$medium > 0, .data$hex %in% movers$hex)
  lenders <- lenders[!historically_motorized(lenders) & !map_lgl(lenders$name, \(name) leader_of(state, name) %in% busy), ]
  # 21.0: truck points break down on the way, and one point too few puts the whole formation on foot; two go along for that on a long march
  # and stay with the formation until it has arrived, and one for each two hexes where others can lend them:
  # one roll took six of the 22 points of a brigade, and five marches took eighteen.
  movers$reserve <- case_when(movers$far > 20 & movers$hex %in% lenders$hex ~ ceiling(movers$far / 2), movers$far > 20 ~ 2, .default = 0)
  kept <- set_names(pmax(2 * (movers$far > 3), movers$reserve) + movers$parting, movers$unit_id)
  movers <- movers[movers$far > 10, ]
  movers$short <- ceiling(map_dbl(movers$unit_id, \(id) trucks_lacking(state, id)))
  movers$lack <- movers$short + movers$reserve + movers$parting
  foot <- filter(state$units, .data$active, .data$side == .env$side, .data$category == "infantry", on_map(.data$hex), .data$light + .data$medium + .data$heavy == 0)
  foot <- foot[historically_motorized(foot), ]
  first <- tibble(name = foot$name, goal = foot$hex, unit_id = foot$unit_id, hex = foot$hex, far = rep(0, nrow(foot)),
                  lack = pmax(1, ceiling(map_dbl(foot$unit_id, \(id) trucks_lacking(state, id)))))
  # 8.96: two light points of the headquarters it is attached to carry as much as a medium one, where no truck unit gets to them.
  over <- state$units[match(foot$attached_to, state$units$unit_id), ]
  light <- which(over$hex == foot$hex & over$light >= 2 * first$lack)
  light <- light[!duplicated(over$unit_id[light])]
  orders <- map(light, \(i) order_of("split_trucks", first$unit_id[i], over$unit_id[i], c(2 * first$lack[i], 0, 0)))
  if (length(light) > 0) first <- first[-light, ]
  first$short <- first$lack
  movers <- movers[movers$lack > 0 & !movers$unit_id %in% first$unit_id, ]
  parting <- if (side == "commonwealth") parting_trucks(state, movers)
  orders <- c(orders, parting)
  movers <- movers[!movers$unit_id %in% map_dbl(parting, \(order) order$arguments[[1]]), ]
  notes$on_foot <- character()
  notes$fetch <- movers[0, ]
  notes$stores <- NULL
  stores <- filter(supply_units(state, side), .data$kind == "supply unit", .data$fuel > 0, .data$motorization < supply_unit_limits("supply unit")$motorization)
  stores <- stores[side == "commonwealth" & on_map(stores$hex) & stores$fuel > supply_unit_limits("supply unit")$fuel / 2, ]
  under_way <- script_movers(state, journal, side, soon = 8)
  if (nrow(under_way) > 0 && nrow(stores) > 0) {
    gap <- map_dbl(stores$hex, \(hex) min(hex_distance(rep(hex, nrow(under_way)), under_way$hex)))
    notes$stores <- head(stores[order(gap), ], 2)
  }
  if (nrow(movers) > 0) movers <- bind_rows(first, movers)
  convoys <- filter(convoy_units(state, side), on_map(.data$hex))
  givers <- filter(active_units(state, side), on_map(.data$hex), is.na(.data$attached_to), .data$category != "truck", .data$medium > 0, .data$cohesion > -5)
  # 59.66: motorization points that still carry the starting supplies of their unit are not detached.
  givers <- givers[get_mark(state, givers$unit_id, "starting ammunition") + get_mark(state, givers$unit_id, "starting fuel") == 0, ]
  givers$medium <- pmin(givers$medium, floor(-map_dbl(givers$unit_id, \(id) trucks_lacking(state, id))) - coalesce(unname(kept[as.character(givers$unit_id)]), 0))
  lenders <- lenders[!lenders$unit_id %in% givers$unit_id & lenders$hex %in% movers$hex, ]
  sources <- bind_rows(mutate(convoys, own = FALSE), mutate(givers[givers$medium > 0, ], own = TRUE))
  sources <- mutate(sources[sources$medium > 0, ], lent = FALSE) |> bind_rows(mutate(lenders, own = TRUE, lent = TRUE))
  barred <- FALSE
  without <- integer()
  for (i in seq_len(nrow(movers))) {
    here <- which(sources$hex == movers$hex[i] & sources$medium > 0 & sources$unit_id != movers$unit_id[i])
    lacking <- movers$lack[i]
    if (movers$far[i] == 0 && sum(sources$medium[here]) > 0) lacking <- min(lacking, sum(sources$medium[here]))
    if (sum(sources$medium[here]) < max(1, min(lacking, movers$short[i])) || barred && movers$far[i] > 0) {
      without <- c(without, i)
      if (movers$far[i] == 0) barred <- TRUE
      next
    }
    for (row in here[order(!sources$lent[here])]) {
      given <- min(sources$medium[row], lacking)
      if (given <= 0) break
      orders[[length(orders) + 1]] <- order_of("split_trucks", movers$unit_id[i], sources$unit_id[row], c(0, given, 0))
      sources$medium[row] <- sources$medium[row] - given
      lacking <- lacking - given
    }
  }
  # 8.96: points leave a unit only for a truck unit in its hex. The hexes with ten or more to give and no truck unit are kept for
  # script_convoys(), which sends one there.
  sources <- sources[!sources$lent, ]
  idle <- sources[sources$own & sources$medium > 0 & !sources$hex %in% convoys$hex, ]
  idle <- tapply(idle$medium, idle$hex, sum)
  notes$collect <- if (length(without) > 0 || nrow(stores) > 0) names(idle)[order(-idle)][sort(-idle) <= -10] else character()
  for (row in which(sources$own & sources$medium > 0 & (length(without) > 0 | nrow(stores) > 0))) {
    to <- convoys$unit_id[match(sources$hex[row], convoys$hex)]
    if (is.na(to)) next
    orders[[length(orders) + 1]] <- order_of("split_trucks", sources$unit_id[row], to, c(0, -sources$medium[row], 0))
    at <- match(to, sources$unit_id)
    if (!is.na(at)) sources$medium[at] <- sources$medium[at] + sources$medium[row]
  }
  pool <- sum(sources$medium[!sources$own])
  for (i in without) {
    enough <- pool >= movers$lack[i]
    if (enough) {
      notes$fetch <- bind_rows(notes$fetch, movers[i, ])
      pool <- pool - movers$lack[i]
    }
    if (movers$far[i] > 0 && movers$short[i] > 0 && (!enough || barred)) notes$on_foot <- c(notes$on_foot, movers$name[i])
  }
  orders
}

# 8.96: a formation takes along what those of its units lack that are to go on alone within twelve stages, with two points more for the way
# (21.0), so that its headquarters can give it to them.
parting_lack <- function(state, journal, names) {
  now <- script_stage(state$clock$turn, state$clock$stage)
  rows <- journal$script[journal$script$status == "waiting" & journal$script$index %in% (now + 1:12) & journal$script$side == "commonwealth" & journal$script$action == "move", ]
  parts <- unlist(map(seq_len(nrow(rows)), \(i) {
    units <- in_play(state, row_units(rows[i, ]))
    units[!map_chr(units, \(name) leader_of(state, name)) %in% units]
  }))
  parts <- unique(parts)
  lack <- map_dbl(parts, \(name) max(0, ceiling(trucks_lacking(state, find_unit(state, name)))))
  lead <- map_chr(parts, \(name) leader_of(state, name))
  map_dbl(names, \(name) sum(lack[lead == name]) + 2 * any(lack[lead == name] > 0))
}

# 8.96, 8.97: a unit that leaves its formation for a row of its own takes the points it lacks from the headquarters that led it, where
# the formation holds that many more than its own men need. The formation makes up for the points a unit loses on the way (21.0) only as
# long as the unit is with it.
parting_trucks <- function(state, movers) {
  orders <- list()
  for (i in which(movers$short > 0)) {
    over <- state$units$assigned_to[match(movers$unit_id[i], state$units$unit_id)]
    if (!over %in% state$units$unit_id) next
    lead <- unit_of(state, find_unit(state, leader_of(state, unit_of(state, over)$name)))
    spare <- floor(-trucks_lacking(state, lead$unit_id))
    if (!lead$active || lead$hex != movers$hex[i] || spare < movers$short[i]) next
    # 21.0: two more for the way, where there are as many.
    wish <- min(spare, movers$short[i] + 2)
    medium <- min(lead$medium, wish)
    heavy <- min(lead$heavy, floor((spare - medium) / 2), ceiling((wish - medium) / 2))
    if (medium + 2 * heavy < movers$short[i]) next
    orders[[length(orders) + 1]] <- order_of("split_trucks", movers$unit_id[i], lead$unit_id, c(0, medium, heavy))
  }
  orders
}

# The way of a truck unit to a hex it reaches within the phase, outside enemy zones of control (10.29) and off the road where
# that is full (9.33), round the full hexes when the ground beside them costs too much; NULL when there is none. With `toward`
# the hex may be farther off, and the way leads as near to it as the truck unit gets in the phase.
convoy_way <- function(state, id, goal, toward = FALSE, full = character()) {
  me <- unit_of(state, id)
  cpa <- unit_cpa(state, id)
  mover <- step_movers(state, id)
  mines <- minefields_for(state, me$side)
  shut <- unique(c(active_units(state, other_side(me$side))$hex, controlled_hexes(state, other_side(me$side))))
  if (toward) {
    full <- character()
    for (try in 1:4) {
      found <- reachable_hexes(state$map, me$hex, cpa, c(shut, full), character(), mover, state$weather, mines, cpa = cpa)
      gap <- hex_distance(found$hex, rep(goal, nrow(found)))
      found <- found[order(gap, found$cp), ][sort(gap) < hex_distance(me$hex, goal), ]
      # The nearest hex may cost more than the allowance where the road is full; then the next nearest will do.
      for (hex in head(found$hex, if (try == 1) 12 else 4)) {
        way <- convoy_way(state, id, hex, full = full)
        if (!is.null(way)) return(way)
      }
      if (nrow(found) == 0) return(NULL)
      # Where the road out is full over many hexes, the way round it is taken (9.33), as from Cairo by Alexandria.
      path <- cheapest_path(state$map, me$hex, found$hex[1], cpa, c(shut, full), character(), mover, state$weather, mines, cpa = cpa)
      aside <- setdiff(crowded_roads(state, id, path[-1]), full)
      if (length(aside) == 0) return(NULL)
      full <- union(full, aside)
    }
    return(NULL)
  }
  if (!stack_ok(state, goal, points_away(state, with_attached(state, id)))) return(NULL)
  for (try in 1:3) {
    path <- cheapest_path(state$map, me$hex, goal, cpa, c(shut, full), character(), mover, state$weather, mines, cpa = cpa)
    if (is.null(path) || length(path) < 2) return(NULL)
    aside <- crowded_roads(state, id, path[-1])
    cost <- path_cost(state$map, path, mover, state$weather, mines, cpa = cpa, off_road = aside)
    if (all(cost$allowed) && sum(cost$cp) <= cpa) return(list(path = path, off_road = aside))
    full <- union(full, setdiff(aside, goal))
  }
  NULL
}

# 8.98, 9.29: truck points that are attached to no unit move in the truck convoy phase, and count on a road as units do.
# For each formation that lacks truck points (script_trucks) truck units drive to the hex where it stands after its move, and
# then to the two supply units more than half full of fuel that lack the points to move and are nearest to the units under way (32.32): the
# smallest that holds what is lacking, or else the largest, four at most. Where none gets there in the phase, the nearest one that
# holds enough sets out.
script_convoys <- function(state, journal, side = "commonwealth") {
  notes <- transport_notes(journal, side)
  key <- paste(state$clock$turn, state$clock$stage)
  if (identical(notes$convoyed, key)) return(list())
  notes$convoyed <- key
  fetch <- notes$fetch %||% tibble(lack = numeric())
  fetch$at <- state$units$hex[match(fetch$unit_id, state$units$unit_id)]
  if (!is.null(notes$stores)) {
    fetch <- bind_rows(fetch, tibble(at = notes$stores$hex, lack = supply_unit_limits("supply unit")$motorization - notes$stores$motorization))
  }
  convoys <- filter(convoy_units(state, side), on_map(.data$hex), .data$medium > 0, .data$cp_spent == 0, !.data$moved_now)
  convoys$gone <- rep(FALSE, nrow(convoys))
  orders <- list()
  # A supply unit without fuel beside a full store gives up its motorization points to the truck unit that comes (supply_lends).
  for (at in setdiff(if (side == "commonwealth") supply_stranded(state, side)$hex, convoys$hex)) {
    away <- which(!convoys$gone & convoys$medium < supply_unit_limits("supply unit")$motorization)
    for (row in head(away[order(hex_distance(convoys$hex[away], rep(at, length(away))))], 1)) {
      way <- convoy_way(state, convoys$unit_id[row], at)
      if (is.null(way)) next
      orders[[length(orders) + 1]] <- order_of("move_unit", convoys$unit_id[row], way$path, off_road = way$off_road)
      convoys$gone[row] <- TRUE
    }
  }
  for (i in seq_len(nrow(fetch))) {
    at <- fetch$at[i]
    lacking <- fetch$lack[i] - sum(convoys$medium[convoys$hex == at])
    convoys$gone[convoys$hex == at] <- TRUE
    away <- which(convoys$hex != at & !convoys$gone)
    for (row in head(away[order(convoys$medium[away] < lacking, if_else(convoys$medium[away] < lacking, -convoys$medium[away], convoys$medium[away]))], 4)) {
      if (lacking <= 0) break
      way <- convoy_way(state, convoys$unit_id[row], at)
      if (is.null(way)) next
      orders[[length(orders) + 1]] <- order_of("move_unit", convoys$unit_id[row], way$path, off_road = way$off_road)
      lacking <- lacking - convoys$medium[row]
      convoys$hex[row] <- at
      convoys$gone[row] <- TRUE
    }
    away <- which(convoys$hex != at & !convoys$gone & convoys$medium >= lacking)
    for (row in if (lacking > 0) head(away[order(hex_distance(convoys$hex[away], rep(at, length(away))), convoys$medium[away])], 1)) {
      way <- convoy_way(state, convoys$unit_id[row], at, toward = TRUE)
      if (is.null(way)) next
      orders[[length(orders) + 1]] <- order_of("move_unit", convoys$unit_id[row], way$path, off_road = way$off_road)
      convoys$gone[row] <- TRUE
    }
  }
  for (at in notes$collect) {
    away <- which(!convoys$gone & convoys$hex != at)
    for (row in head(away[order(hex_distance(convoys$hex[away], rep(at, length(away))), convoys$medium[away])], 1)) {
      way <- convoy_way(state, convoys$unit_id[row], at)
      if (is.null(way)) next
      orders[[length(orders) + 1]] <- order_of("move_unit", convoys$unit_id[row], way$path, off_road = way$off_road)
      convoys$gone[row] <- TRUE
    }
  }
  orders
}

# 8.72 to 8.78: in the rail movement phase one stack of at most two stacking points goes west along the working line, if it
# stands on the line, has spent no capability points in the stage and is in no enemy zone of control. `rail_rides()` finds
# for units of the script the hex where a train would set each down, at least ten hexes nearer to where it is sent.
# Those on foot wait their turn and do not march, as far as three trains carry; the others walk.
rail_rides <- function(state, movers) {
  rails <- working_rails(state)
  movers <- movers[movers$far > 10 & movers$hex %in% c(rails$from, rails$to) & fact_of(state, movers$unit_id, "mover") %in% "foot", ]
  movers <- movers[!movers$hex %in% controlled_hexes(state, "axis"), ]
  movers$points <- map_dbl(movers$unit_id, \(id) transport_points(state, id))
  shut <- c(active_units(state, "axis")$hex, enemy_controlled(state, "commonwealth"))
  movers$ride <- map_chr(seq_len(nrow(movers)), \(i) {
    line <- rail_reach(rails, movers$hex[i], shut)
    line <- line[!map_lgl(line, \(hex) rail_barred(state, hex)) & map_lgl(line, \(hex) stack_ok(state, hex, movers$points[i]))]
    best <- line[which.min(hex_distance(line, rep(movers$goal[i], length(line))))]
    if (length(best) == 0 || movers$far[i] - hex_distance(best, movers$goal[i]) < 10) NA_character_ else best
  })
  movers[!is.na(movers$ride), ]
}

rail_queue <- function(state, journal) {
  key <- paste(state$clock$turn, state$clock$stage, current_step(state)$key)
  if (identical(journal$rail$key, key)) return(journal$rail$queue)
  queue <- rail_rides(state, script_movers(state, journal))
  queue <- queue[queue$points <= 2 & !queue$name %in% setdiff(journal$fetch$name, journal$on_foot), ]
  queue <- queue[cumsum(queue$points) <= 6, ]
  journal$rail <- list(key = key, queue = queue)
  queue
}

rail_reach <- function(rails, from, shut) {
  found <- from
  repeat {
    more <- setdiff(c(rails$to[rails$from %in% found], rails$from[rails$to %in% found]), c(found, shut))
    if (length(more) == 0) return(setdiff(found, from))
    found <- c(found, more)
  }
}

rail_way <- function(rails, from, to, shut) {
  ways <- list(from)
  seen <- from
  repeat {
    done <- detect(ways, \(way) tail(way, 1) == to)
    if (!is.null(done) || length(ways) == 0) return(done)
    ways <- unlist(map(ways, \(way) {
      here <- tail(way, 1)
      map(setdiff(c(rails$to[rails$from == here], rails$from[rails$to == here]), c(seen, shut)), \(hex) c(way, hex))
    }), recursive = FALSE)
    ways <- ways[!duplicated(map_chr(ways, \(way) tail(way, 1)))]
    seen <- c(seen, map_chr(ways, \(way) tail(way, 1)))
  }
}

script_rail <- function(state, journal) {
  if (current_step(state)$key != "rail") return(list())
  queue <- rail_queue(state, journal)
  queue <- queue[state$units$cp_spent[match(queue$unit_id, state$units$unit_id)] == 0, ]
  queue <- queue[queue$hex %in% queue$hex[1] & queue$ride %in% queue$ride[1], ]
  queue <- queue[cumsum(queue$points) <= 2, ]
  if (nrow(queue) == 0) return(list())
  shut <- c(active_units(state, "axis")$hex, enemy_controlled(state, "commonwealth"))
  list(order_of("rail_move", queue$unit_id, rail_way(working_rails(state), queue$hex[1], queue$ride[1], shut)))
}

# 8.75, 19.43: a formation of more than two stacking points is broken down to go by rail. One that stood without trucks in
# the stage before (script_trucks) and is on the line detaches what is attached to it. The parts ride or walk to where the
# headquarters is set down, it waits for them there, and they are attached again where they stand with it (19.41).
script_detach <- function(state, journal) {
  movers <- script_movers(state, journal)
  movers <- rail_rides(state, movers[movers$name %in% journal$on_foot, ])
  parts <- filter(state$units, .data$active, .data$attached_to %in% movers$unit_id[movers$points > 2])
  journal$detached <- union(journal$detached, parts$name)
  map(c(parts$unit_id, own_ways(state, journal)), \(id) order_of("detach_unit", id))
}

# 19.12, 19.43: an attached unit moves only with its parent. A unit that has an open row of its own to another place than the
# formation it is attached to is detached for it.
own_ways <- function(state, journal) {
  open <- journal$script[journal$script$status == "open" & journal$script$side == "commonwealth" & journal$script$action == "move", ]
  ids <- unlist(map(seq_len(nrow(open)), \(i) {
    names <- in_play(state, row_units(open[i, ]))
    names <- names[map_lgl(names, \(name) rides_along(state, name))]
    over <- state$units$name[match(state$units$attached_to[match(names, state$units$name)], state$units$unit_id)]
    going <- row_units(open[i, ])
    same <- unlist(map(which(open$target == open$target[i]), \(j) row_units(open[j, ])))
    state$units$unit_id[match(names[!over %in% c(going, same)], state$units$name)]
  }))
  unique(ids)
}

script_attach <- function(state, journal, side = "commonwealth") {
  movers <- script_movers(state, journal, side)
  parts <- filter(state$units, .data$active, .data$name %in% c(movers$name, journal$detached), is.na(.data$attached_to), on_map(.data$hex), !is.na(.data$assigned_to))
  over <- match(parts$assigned_to, state$units$unit_id)
  waiting <- if (side == "commonwealth") c(rail_queue(state, journal)$name, journal$on_foot)
  lead <- map_chr(state$units$name[over], \(name) if (is.na(name)) NA_character_ else leader_of(state, name))
  same <- movers$goal[match(lead, movers$name)] == movers$goal[match(parts$name, movers$name)]
  # 19.12: a unit whose row is open is not attached to a formation whose own row still waits, for it would have to stay with it.
  open <- journal$script[journal$script$status == "open" & journal$script$side == side, ]
  setting_out <- map_chr(in_play(state, unlist(map(seq_len(nrow(open)), \(i) row_units(open[i, ])))), \(name) leader_of(state, name))
  same <- same & !(parts$name %in% setting_out & !lead %in% setting_out)
  # 6.15: a formation goes as fast as its slowest unit, so a slower one is not attached on the march, only near the goal.
  far <- movers$far[match(parts$name, movers$name)]
  slower <- side == "commonwealth" & map_lgl(seq_len(nrow(parts)), \(i) !is.na(over[i]) && unit_cpa(state, parts$unit_id[i]) < unit_cpa(state, parts$assigned_to[i]))
  here <- state$units$active[over] & state$units$hex[over] == parts$hex & (same & (!slower | far <= 2) | parts$name %in% journal$detached & !same %in% FALSE)
  parts <- parts[here %in% TRUE & !parts$name %in% waiting & !lead %in% waiting, ]
  # 9.31: the units that a headquarters leads count with it, so a hex with others in it may not have room for them.
  orders <- list()
  for (i in seq_len(nrow(parts))) {
    order <- order_of("attach_unit", parts$unit_id[i], parts$assigned_to[i])
    after <- carry_out(state, order)
    if (is.na(after$case) && !stack_ok(after$state, parts$hex[i])) next
    if (is.na(after$case)) state <- after$state
    orders[[length(orders) + 1]] <- order
  }
  orders
}

# Where a headquarters and the parts taken off it come together again: the hex of whichever of them is nearest to where
# the row sends them. The one that stands there waits, the others go to it; NA for a unit that is no such part.
join_hex <- function(state, journal, name, goal) {
  apart <- parts_apart(state, journal)
  over <- if (name %in% apart$name) apart$over[match(name, apart$name)] else name
  group <- apart[apart$over == over, ]
  if (nrow(group) == 0) return(NA_character_)
  hexes <- c(group$over_hex[1], group$hex)
  hexes[which.min(hex_distance(hexes, rep(goal, length(hexes))))]
}

# The parts that script_detach() took off a headquarters and that are not attached to it again, with the hex of the headquarters.
parts_apart <- function(state, journal) {
  parts <- filter(state$units, .data$active, .data$name %in% journal$detached, is.na(.data$attached_to), on_map(.data$hex))
  over <- match(parts$assigned_to, state$units$unit_id)
  parts$over <- state$units$name[over]
  parts$over_hex <- state$units$hex[over]
  parts[state$units$active[over] & on_map(parts$over_hex), ]
}

# 32.34: the railway carries two supply units in a stage, in one direction. They go to the rail hex nearest to a Commonwealth unit
# of the open rows that has no fuel or no ammunition in reach, when one lies within five hexes of it (32.16); without such a
# unit the train is left to the random player.
script_rail_supply <- function(state, journal) {
  if (railway_closed(state)) return(list())
  movers <- script_movers(state, journal)
  movers <- movers[!map_lgl(movers$unit_id, \(id) in_supply(state, id, ammunition = 1, fuel = 1)), ]
  if (nrow(movers) == 0) return(random_player(state, "rail_supply_units", "commonwealth"))
  rails <- setdiff(rail_hexes(state), c(active_units(state, "axis")$hex, controlled_hexes(state, "axis")))
  gap <- map_dbl(rails, \(hex) min(hex_distance(rep(hex, nrow(movers)), movers$hex)))
  to <- rails[which.min(gap)]
  if (length(to) == 0 || min(gap) > 5) return(random_player(state, "rail_supply_units", "commonwealth"))
  units <- filter(supply_units(state, "commonwealth"), .data$kind == "supply unit", !is.na(.data$name), .data$fuel > 12, .data$ammunition > 0, .data$hex %in% rails)
  units <- units[hex_distance(units$hex, rep(to, nrow(units))) > 5, ]
  units <- units[order(units$motorization > 0, hex_distance(units$hex, rep(to, nrow(units)))), ]
  for (name in units$name) {
    order <- order_of("rail_supply_units", name, to)
    if (is.na(carry_out(state, order)$case)) return(list(order))
  }
  list()
}

transport_parts <- list(split_trucks = script_trucks, rail_supply_units = script_rail_supply, rail_move = script_rail, detach_unit = script_detach, attach_unit = script_attach)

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
  units <- filter(supply_units(state, side), !is.na(.data$name), .data$kind == "supply unit", .data$motorization < need, .data$fuel >= 12)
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

# 32.15: in the organization phase supplies go freely between the supply units of a hex. Those with the motorization points to
# move are filled first, one after the other, from those that stand and then from the last of the others. A unit that gives
# keeps an ammunition point, for a supply unit without either is removed.
fill_supply_units <- function(state, side) {
  units <- filter(supply_units(state, side), !is.na(.data$name), .data$kind == "supply unit", on_map(.data$hex))
  limits <- supply_unit_limits("supply unit")
  units$moves <- units$motorization >= limits$motorization
  units <- units[units$hex %in% units$hex[units$moves] & units$hex %in% units$hex[duplicated(units$hex)], ]
  units <- units[order(units$hex, !units$moves, -units$fuel, units$name), ]
  orders <- list()
  for (hex in unique(units$hex)) {
    rows <- which(units$hex == hex)
    for (to in rows[units$moves[rows]]) {
      for (from in rev(rows[rows > to])) {
        fuel <- min(limits$fuel - units$fuel[to], units$fuel[from])
        ammunition <- max(0, min(limits$ammunition - units$ammunition[to], units$ammunition[from] - 1))
        if (units$ammunition[from] < 1) fuel <- min(fuel, units$fuel[from] - 1)
        if (fuel + ammunition <= 0) next
        orders[[length(orders) + 1]] <- order_of("rearrange_supply", units$name[from], units$name[to], ammunition = ammunition, fuel = fuel)
        units$fuel[c(from, to)] <- units$fuel[c(from, to)] + c(-fuel, fuel)
        units$ammunition[c(from, to)] <- units$ammunition[c(from, to)] + c(-ammunition, ammunition)
      }
    }
  }
  orders
}

# 32.37: a side flies one supply unit in a game-turn, between major cities, villages and the boxes off the map, to a hex with a
# division or brigade headquarters. It goes to the nearest such hex within five hexes (32.16) of a unit of an open row that has
# more than two hexes to go and no fuel or no ammunition in reach, from a box off the map first. Without such a unit none flies:
# a supply unit flown by the random player to a camp that ran out of ammunition decides whether it surrenders (15.15).
script_flight <- function(state, journal, side) {
  if (get_mark(state, side, "supply unit flown") > 0) return(list())
  rows <- journal$script[journal$script$status == "open" & journal$script$side == side & journal$script$action == "move", ]
  movers <- bind_rows(map(seq_len(nrow(rows)), \(i) {
    names <- in_play(state, row_units(rows[i, ]))
    tibble(name = names, goal = rep(place_hex(journal, rows$target[i], state), length(names)))
  }))
  if (nrow(movers) == 0) return(list())
  movers$hex <- state$units$hex[match(movers$name, state$units$name)]
  movers <- movers[on_map(movers$hex), ]
  movers <- movers[hex_distance(movers$hex, movers$goal) > 2, ]
  movers <- movers[!map_lgl(movers$name, \(name) in_supply(state, find_unit(state, name), ammunition = 1, fuel = 1)), ]
  staff <- unique(filter(active_units(state, side), .data$headquarters, .data$stacking >= 2, on_map(.data$hex))$hex)
  staff <- staff[map_lgl(staff, \(hex) place_of(state, hex) %in% c("major city", "village"))]
  if (nrow(movers) == 0 || length(staff) == 0) return(list())
  gap <- map_dbl(staff, \(hex) min(hex_distance(rep(hex, nrow(movers)), movers$hex)))
  staff <- staff[order(gap)][sort(gap) <= 5]
  units <- filter(supply_units(state, side), .data$kind == "supply unit", !is.na(.data$name), .data$fuel > 12, .data$ammunition > 0)
  units <- units[order(on_map(units$hex), -units$fuel), ]
  for (to in staff) {
    for (name in units$name[units$hex != to]) {
      order <- order_of("fly_supply_unit", name, to)
      if (is.na(carry_out(state, order)$case)) return(list(order))
    }
  }
  list()
}

# 32.33: in the movement phase a supply unit may go with a combat unit that it starts and ends with. A formation of the
# script that would stand without ammunition or fuel in reach at the end of its way (32.21) takes one along, when the hex
# it leaves keeps another or keeps no combat unit. History gives no order for it.
supply_comes <- function(state, line, unit, id, path, journal) {
  if (state$options$logistics || !abstract_supply_on(state) || in_supply(state, id, ammunition = 1, fuel = max(1, fuel_to_move(state, id)))) return(state)
  side <- unit_of(state, id)$side
  here <- filter(supply_units(state, side, path[1]), .data$kind == "supply unit")
  free <- here[here$motorization >= supply_unit_limits("supply unit")$motorization & get_mark(state, here$name, "moved in") %in% c(0, 1), ]
  if (nrow(free) == 0 || nrow(here) < 2 && path[1] %in% combat_units(state, side)$hex) return(state)
  free <- free[order(-free$fuel), ]
  done <- carry_out(state, order_of("move_supply_unit", free$name[1], path, with = id))
  # 32.16, 32.33: where the way of the formation is too long for it, it goes with another unit that left the hex in this stage and stands
  # within two hexes of the formation.
  others <- in_play(state, setdiff(journal$departed$unit[journal$departed$key == paste(state$clock$turn, state$clock$stage) & journal$departed$hex == path[1]], unit))
  stand <- state$units$hex[match(others, state$units$name)]
  near <- which(on_map(stand) & stand != path[1])
  gap <- hex_distance(stand[near], rep(tail(path, 1), length(near)))
  near <- near[order(gap)][sort(gap) <= 2]
  for (other in near[!is.na(done$case) & done$case %in% "32.58"]) {
    way <- cheapest_path(state$map, path[1], stand[other], supply_unit_limits("supply unit")$cpa, character(), character(), "truck", state$weather, minefields_for(state, side),
                         cpa = supply_unit_limits("supply unit")$cpa)
    if (length(way) < 2) next
    went <- carry_out(state, order_of("move_supply_unit", free$name[1], way, with = find_unit(state, others[other])))
    if (!is.na(went$case)) next
    done <- went
    path <- way
    break
  }
  # 32.24: it waits for the convoy phase when a unit of the row that moves later draws its fuel here.
  after <- row_units(line)
  after <- in_play(state, after[seq_along(after) > max(match(unit, after), 0, na.rm = TRUE)])
  needs <- \(state) map_lgl(find_unit(state, after), \(other) in_supply(state, other, ammunition = 0, fuel = max(1, fuel_to_move(state, other))))
  if (is.na(done$case) && any(needs(state) & !needs(done$state))) return(state)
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
  # Where the defenders cannot be destroyed, driving them out of the hex is nearer to it than any loss.
  1000 * outcome_met(found$class, wanted) + 500 * (wanted == "destroyed" && found$class == "taken") + 100 * (if (wanted == "held") share[1] - share[2] else share[2] - share[1]) + 10 * (found$class == "destroyed" && wanted != "held")
}

try_order <- function(state, order) {
  dice <- get(".Random.seed", envir = globalenv())
  done <- carry_out(state, order)
  done$rng <- get(".Random.seed", envir = globalenv())
  assign(".Random.seed", dice, envir = globalenv())
  done
}

d66_faces <- as.vector(outer(1:6, 10 * 1:6, "+"))

search_assault <- function(state, ids, hex, wanted, defenders, journal, losses = NULL) {
  journal$trial <- TRUE
  on.exit(journal$trial <- FALSE)
  rolls <- c(attacker = 34, defender = 34, attacker_morale = 34, defender_morale = 34)
  judge <- function(rolls) {
    done <- try_order(state, order_of("close_assault", ids, hex, attacker_roll = rolls[["attacker"]], defender_roll = rolls[["defender"]],
                                      morale_rolls = unname(rolls[c("attacker_morale", "defender_morale")]), attacker_losses = losses))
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

units_above <- function(state, id) {
  above <- integer()
  repeat {
    id <- state$units$attached_to[match(id, state$units$unit_id)]
    if (is.na(id)) return(above)
    above <- c(above, id)
  }
}

reenact_assault <- function(state, line, journal) {
  hex <- place_hex(journal, line$target, state)
  names <- in_play(state, row_units(line))
  ids <- find_unit(state, names)
  near <- ids[map_lgl(state$units$hex[match(ids, state$units$unit_id)], \(at) on_map(at) && hexes_adjacent(at, hex))]
  # 3.33: a headquarters attacks only with combat units attached to it.
  bare <- state$units$headquarters[match(near, state$units$unit_id)] & !leads_combat_units(state, near)
  near <- near[!bare]
  near <- near[!map_lgl(near, \(id) any(setdiff(near, id) %in% units_above(state, id)))]
  # 8.17, 32.21: a unit that has marched too far to pay for an assault, or has no ammunition in reach, stays out of it, and the others
  # attack without it.
  spent <- !map_lgl(near, \(id) all(map_lgl(with_attached(state, id), \(one) may_fight(state, one, assault = TRUE))) &&
                      nrow(with_ammunition(state, unit_of(state, id), "assault")) > 0)
  if (!all(spent)) near <- near[!spent]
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
  # 17.5: a formation that gives itself up in the movement of its own side later in the stage is held by the units beside it. An assault
  # could drive it out of their reach (15.82).
  if (gives_up(state, journal, line)) {
    note_order(journal, state, line, line$unit, "close_assault", "no order", detail = paste(str_remove(line$target, "^unit:"), "gives itself up in this stage"))
    return(state)
  }
  # 15.15, 32.21: a few points do not attack a camp alone when the rest of the force beside it has no ammunition in reach.
  if (any(spent) && !all(spent) && 10 * toe_in(state, unlist(map(near, \(id) with_attached(state, id)))) < toe_in(state, defenders)) {
    note_order(journal, state, line, line$unit, "close_assault", "no order", detail = "the units with ammunition are too weak to attack alone")
    # 17.5: the enemy that is held here may give itself up in the next stage, as after an assault.
    journal$script$attempts[journal$script$id == line$id] <- line$attempts + 1
    return(state)
  }
  losses <- spare_last(state, journal, line, near)
  order <- order_of("close_assault", near, hex, attacker_losses = losses)
  found <- NULL
  if (journal$dice == "scripted") {
    found <- search_assault(state, near, hex, line$outcome, defenders, journal, losses)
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

# 15.83: the owner names the units that absorb the losses. A unit at its last strength point that another row still needs is spared
# where stronger units attack beside it.
spare_last <- function(state, journal, line, near) {
  rows <- journal$script[journal$script$status %in% c("open", "waiting") & journal$script$id != line$id, ]
  needed <- unlist(map(seq_len(nrow(rows)), \(i) row_units(rows[i, ])))
  size <- map_dbl(near, \(id) toe_in(state, id))
  at <- match(near, state$units$unit_id)
  if (!any(size == 1 & state$units$name[at] %in% needed & !state$units$headquarters[at])) return(NULL)
  strong <- size > 1 & map_lgl(near, \(id) any(plain_only(strength_in(state, id), "close_assault_attack", FALSE)$close_assault_attack %in% 1:99))
  if (!any(strong)) return(NULL)
  set_names(size[strong] - 1, near[strong])
}

gives_up <- function(state, journal, line) {
  rows <- journal$script[journal$script$status == "open" & journal$script$action == "surrender" & journal$script$side != line$side, ]
  state$clock$player_a %in% line$side && str_remove(line$target, "^unit:") %in% unlist(map(seq_len(nrow(rows)), \(i) row_units(rows[i, ])))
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
  if (journal$dice == "scripted") order$arguments$roll <- best_barrage_roll(state, order, targets[1], journal)
  done <- carry_out(state, order)
  note_order(journal, state, line, unit, "fire_barrage", if (is.na(done$case)) "played" else "refused", done$case, done$why %||% NA_character_,
             paste("at", state$units$name[match(targets[1], state$units$unit_id)]))
  require_rule(is.na(done$case), done$case, done$why)
  if (journal$dice == "scripted") {
    note_override(journal, played_at(state), line, paste("barrage of", line$target), "12.6", order$arguments$roll, tail(done$state$log$text, 1), TRUE, length(d66_faces))
  }
  done$state
}

# 30.21, 30.22: the ship fires at the strongest unit in the hex that can be a target.
reenact_bombard <- function(state, line, ship, journal) {
  hex <- place_hex(journal, line$target, state)
  mine <- state$ships[match(ship, state$ships$ship), ]
  targets <- combat_units(state, other_side(line$side), hex)
  targets <- targets$unit_id[map_lgl(seq_len(nrow(targets)), \(i) barrage_target(state, targets[i, ]))]
  points <- if (on_map(mine$hex)) ship_bombardment(mine$current, mine$type, hex_distance(mine$hex, hex)) else 0
  if (length(targets) == 0 || points == 0 || mine$fired) {
    note_order(journal, state, line, ship, "bombard_from_sea", "no order", detail = if (length(targets) == 0) paste("no target in", hex) else if (mine$fired) "has fired this stage (30.24)" else paste("in", mine$hex, "and out of range of", hex))
    return(state)
  }
  target <- targets[which.max(map_dbl(targets, \(id) sum(strength_in(state, id)$toe)))]
  order <- order_of("bombard_from_sea", ship, target)
  if (journal$dice == "scripted") order$arguments$roll <- best_barrage_roll(state, order, target, journal)
  done <- carry_out(state, order)
  note_order(journal, state, line, ship, "bombard_from_sea", if (is.na(done$case)) "played" else "refused", done$case, done$why %||% NA_character_,
             paste("at", state$units$name[match(target, state$units$unit_id)]))
  require_rule(is.na(done$case), done$case, done$why)
  if (journal$dice == "scripted") {
    note_override(journal, played_at(state), line, paste("bombardment of", line$target), "12.6", order$arguments$roll, tail(done$state$log$text, 1), TRUE, length(d66_faces))
  }
  done$state
}

best_barrage_roll <- function(state, order, target, journal) {
  journal$trial <- TRUE
  lost <- map_dbl(d66_faces, \(face) {
    done <- try_order(state, c(order[1], list(arguments = c(order$arguments, list(roll = face)))))
    if (is.na(done$case)) get_mark(done$state, target, "combat barrage loss") + 0.5 * unit_of(done$state, target)$pinned else -1
  })
  journal$trial <- FALSE
  d66_faces[which.max(lost)]
}

played_at <- function(state) list(turn = state$clock$turn, stage = state$clock$stage, step = current_step(state)$key)

close_row <- function(journal, row, status, result, state) {
  at <- journal$script$id == row
  journal$script$status[at] <- status
  journal$script$result[at] <- result
  journal$script$closed[at] <- script_stage(state$clock$turn, state$clock$stage)
}

arrived <- function(journal, state, line, names) {
  at <- state$units$hex[match(names, state$units$name)]
  goal <- place_hex(journal, line$target, state)
  length(names) > 0 && all(on_map(at)) && all(hex_distance(at, rep(goal, length(at))) <= line$within)
}

# A march is done as soon as its units stand where they were sent, and an assault or a surrender on a formation when nothing is left of it, so
# that a row that waits for it can begin in the same stage. All other rows are closed at the end of the stage (settle_script).
settle_early <- function(journal, state) {
  now <- script_stage(state$clock$turn, state$clock$stage)
  waiting <- journal$script$requires[journal$script$status == "waiting" & journal$script$index <= now]
  needed <- as.numeric(unlist(str_split(waiting[!is.na(waiting)], ";")))
  for (row in intersect(journal$script$id[journal$script$status == "open"], needed)) {
    line <- journal$script[journal$script$id == row, ]
    names <- in_play(state, row_units(line))
    if (line$action == "move" && arrived(journal, state, line, names)) close_row(journal, row, "done", "arrived", state)
    if (line$action == "assault" && unit_gone(state, line$target)) close_row(journal, row, "done", "destroyed", state)
    if (line$action == "surrender" && length(names) == 0) close_row(journal, row, "done", "out of play", state)
  }
}

settle_script <- function(journal, state) {
  now <- script_stage(state$clock$turn, state$clock$stage)
  open_rows(journal, state)
  for (row in journal$script$id[journal$script$status == "open"]) {
    line <- journal$script[journal$script$id == row, ]
    names <- if (line$action == "bombard") afloat(state, row_units(line)) else in_play(state, row_units(line))
    over <- now >= line$index + line$stages - 1 + line$patience
    if (length(names) == 0 && line$action == "surrender") {
      close_row(journal, row, "done", "out of play", state)
    } else if (length(names) == 0) {
      branch(journal, row, "the units of the row are out of play", "void")
      close_row(journal, row, "void", "units out of play", state)
    } else if (line$action == "move") {
      at <- state$units$hex[match(names, state$units$name)]
      if (arrived(journal, state, line, names)) {
        close_row(journal, row, "done", "arrived", state)
      } else if (any(journal$script$action == "assault" & journal$script$status == "done" & journal$script$side != line$side & journal$script$target == line$target & journal$script$closed >= line$index)) {
        branch(journal, row, paste(line$target, "fell before all units of the row arrived"), "given up")
        close_row(journal, row, "failed", paste("the place fell; stopped in", paste(unique(at), collapse = ", ")), state)
      } else if (over) {
        branch(journal, row, "not arrived when patience ran out", "given up")
        close_row(journal, row, "failed", paste("stopped in", paste(unique(at), collapse = ", ")), state)
      }
    } else if (line$action == "assault") {
      missed <- line$attempts > 0
      target <- place_hex(journal, line$target, state)
      if (unit_gone(state, line$target)) {
        close_row(journal, row, "done", "destroyed", state)
        next
      }
      # Also when the defenders left or gave themselves up after an assault that did not take the hex.
      if (missed && on_map(target) && nrow(combat_units(state, other_side(line$side), target)) == 0) {
        close_row(journal, row, "done", "taken", state)
        next
      }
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
    } else if (line$action == "surrender" && over) {
      given <- any(map_lgl(journal$orders, \(order) order$row == row && order$action == "voluntary_surrender" && order$result == "played"))
      close_row(journal, row, if (given) "done" else "failed", if (given) paste(paste(names, collapse = ", "), "got away") else "never given up", state)
    } else if (line$action %in% c("barrage", "bombard") && now >= line$index + line$stages - 1) {
      fired <- any(map_lgl(journal$orders, \(order) order$row == row && order$action %in% c("fire_barrage", "bombard_from_sea") && order$result == "played"))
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
  list(name = name, state = get0("state", envir = sys.frame(frame), inherits = FALSE), frame = sys.frame(frame))
}

# 3.5, 21.3: the sources tell how many tanks a unit had fit on some days. A breakdown roll that would take it below the next of these
# figures, at five tanks a point, falls on the face that comes nearest to it; every other roll stands. For armored cars of which a source
# only tells that they fought, the figure is the one point that a unit in combat needs (15.29).
strength_roll <- function(journal, site, value) {
  stack <- site$frame$stack[site$frame$rows, ]
  stack <- stack[stack$type %in% c("tank", "recce"), ]
  units <- site$state$units
  now <- script_stage(site$state$clock$turn, site$state$clock$stage)
  lines <- journal$strength[script_stage(journal$strength$turn, journal$strength$stage) >= now, ]
  room <- Inf
  for (i in seq_len(nrow(lines))) {
    ids <- units$unit_id[units$name %in% row_units(lines[i, ]) & units$active]
    if (!any(stack$unit_id %in% ids & str_detect(stack$model, lines$model[i]))) next
    held <- strength_in(site$state, ids)
    lost <- site$frame$stack$down[site$frame$stack$unit_id %in% ids & str_detect(site$frame$stack$model, lines$model[i])]
    left <- sum(held$toe[str_detect(held$model, lines$model[i])]) - sum(lost) - ceiling(lines$tanks[i] / 5)
    if (left < room) {
      room <- left
      line <- lines[i, ]
    }
  }
  if (is.infinite(room)) return(list(value = value))
  loss <- map_dbl(d66_faces, \(face) breakdown_check(stack$points[1], stack$shift[1], sum(stack$toe), face)$lost)
  if (loss[match(value, d66_faces)] <= max(room, 0)) return(list(value = value))
  below <- which(loss <= max(room, 0))
  best <- if (length(below) > 0) below[which.max(loss[below])] else which.min(loss)
  list(value = d66_faces[best], line = line, lost = loss[best])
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
    if (!journal$trial && site$name == "roll_breakdowns" && NROW(journal$strength) > 0) {
      kept <- strength_roll(journal, site, value)
      scripted <- !is.null(kept$line)
      value <- kept$value
      if (scripted) {
        note_override(journal, played_at(site$state), mutate(kept$line, id = NA_real_, outcome = paste(.data$tanks, if_else(.data$model == "ll", "point", "tanks"))), paste("breakdown,", kept$line$unit), "21.38", value,
                      paste(kept$lost, "points break down"), TRUE)
      }
    }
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
