#' Game state
#'
#' `game_new()` starts a game: a list of tibbles that every action takes and returns,
#' so actions can be chained with the pipe. `add_units()` puts units of
#' [order_of_battle] on the map, `add_custom_unit()` any other unit. Convoys of
#' trucks, ground support units and replacement points are units too, with category
#' `"truck"`, `"sgsu"` or `"replacement"`. `game_log()` shows what happened, with the
#' rule for each entry. `edit_unit()` changes columns of `state$units` without
#' checking rules, for set-ups and corrections.
#'
#' The parts of a game are `clock`, `options`, `map`, `weather`, `units`, `strength`,
#' `supplies`, `vehicles` (broken down and destroyed), `works` (facilities,
#' fortifications, minefields and wells), `projects`, `planes`, `ports`, `convoys`,
#' `ships`, `pool`, `prisoners` and `log`.
#'
#' @param map A map, see [campaign_map()].
#' @param turn,stage Game-turn and operations stage of the start.
#' @param logistics,air Whether the logistics and air games are played.
#' @param strict Whether actions are allowed only in their own segment.
#' @param version Name of a version of the game, see [versions()]; the game
#'   starts with its readings as rulings.
#' @param state A game.
#' @param unit_id Unit numbers.
#' @param hex Hex name, or an off-map box.
#' @param name,nation,category,stacking,basic_morale Values of a custom unit.
#' @param strength A strength table, see [strength_of()].
#' @param trucks Attached light, medium and heavy truck points, or the points of a
#'   convoy.
#' @param ... Columns to change, by name.
#' @param n Number of log entries.
#'
#' @returns A game, or a tibble for `game_log()`.
#' @family game state
#' @export
#' @examples
#' game <- game_new(example_map(), turn = 30, strict = FALSE) |>
#'   add_custom_unit("1 Test", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4)) |>
#'   add_custom_unit("2 Test", "German", "C2008", strength_of("Pz III H", 5))
#' game
#' game_log(game)
#' # A unit of the order of battle, by its number
#' order_of_battle[1, c("unit_id", "name", "nation")]
#' game <- add_units(game, unit_id = 1, hex = "C2003")
#' game$units[, c("unit_id", "name", "side", "category", "hex")]
#' # A correction that no rule is checked for
#' game <- edit_unit(game, "1 Test", hex = "C2004", cp_spent = 3)
#' game$units[game$units$name == "1 Test", c("name", "hex", "cp_spent")]
game_new <- function(map = example_map(), turn = 1, stage = 1, logistics = FALSE, air = FALSE, strict = TRUE, version = "spi-1979") {
  sequence <- sequence_of_play(logistics, air)
  step <- if (stage == 1) 1 else which(sequence$stage == stage)[1]
  structure(
    list(
      clock = list(turn = turn, stage = if (stage == 1) sequence$stage[1] else stage, step = step, initiative = NA_character_,
                   player_a = NA_character_, commonwealth_rail = FALSE),
      options = list(logistics = logistics, air = air, strict = strict, scenario = NA_character_, group = NA_real_),
      rulings = version_rulings(version),
      version = version,
      map = map,
      weather = list(kind = "normal", sections = LETTERS[1:5]),
      units = tibble(
        unit_id = integer(), name = character(), nation = character(), side = character(), category = character(),
        id_code = character(), headquarters = logical(), hex = character(), stacking = numeric(), max_toe = numeric(),
        assigned_to = integer(), attached_to = integer(), basic_morale = numeric(), morale = numeric(), cohesion = numeric(),
        light = numeric(), medium = numeric(), heavy = numeric(), cp_spent = numeric(), cp_moved = numeric(),
        engaged = logical(), pinned = logical(), reserve = numeric(), released = logical(), near_enemy = logical(),
        moved_now = logical(), halted = logical(), assaults = numeric(), bp = numeric(), bp_checked = numeric(), garrison = character(),
        engineering = logical(), back = logical(), air_pinned = logical(), training = numeric(), patrolled = logical(), retreated = logical(), no_water = numeric(),
        no_stores = numeric(), active = logical()
      ),
      strength = mutate(strength_of()[0, ], unit_id = integer(), .before = 1),
      supplies = tibble(hex = character(), side = character(), kind = character(), holder = character(), ammunition = numeric(),
                        fuel = numeric(), stores = numeric(), water = numeric()),
      vehicles = tibble(hex = character(), nation = character(), holder = character(), model = character(), status = character(), toe = numeric(),
                        towed_stage = logical(), towed_phase = logical()),
      works = tibble(hex = character(), kind = character(), level = numeric(), max_level = numeric(), side = character()),
      projects = tibble(project = character(), hex = character(), side = character(), units = list(), done = numeric(), needed = numeric()),
      planes = tibble(plane = character(), side = character(), nation = character(), squadron = character(), base = character(),
                      count = numeric(), refitted = numeric(), fuelled = numeric(), armed = numeric(), mission = character(), target = character(),
                      configuration = numeric(), pilot = numeric()),
      ports = tibble(port = character(), level = numeric(), blocked = numeric(), bombed = logical()),
      convoys = tibble(turn = numeric(), lane = numeric(), tons = numeric(), ammunition = numeric(), fuel = numeric(), stores = numeric(),
                       spotted = logical(), lost_percent = numeric(), arrived = logical(), stage = numeric()),
      ships = tibble(ship = character(), type = character(), gun = numeric(), aa = numeric(), current = numeric(), hex = character(),
                     at_sea = numeric(), in_port = numeric(), fired = logical()),
      pool = tibble(nation = character(), item = character(), points = numeric(), arrives_turn = numeric(), arrived = logical(),
                    lane = numeric(), lost = numeric()),
      prisoners = tibble(hex = character(), side = character(), nation = character(), points = numeric(), guards = numeric()),
      combat = new_combat(), done = character(),
      marks = tibble(subject = character(), mark = character(), value = numeric(), until = character()),
      log = tibble(turn = numeric(), stage = numeric(), step = character(), case = character(), text = character())
    ),
    class = "sandfront_game"
  )
}

#' @export
print.sandfront_game <- function(x, ...) {
  now <- current_step(x)
  units <- filter(x$units, .data$active)
  cat(sprintf("Game-turn %s, %s\n", x$clock$turn, if (now$stage %in% 1:3) paste("operations stage", now$stage) else now$phase))
  cat(sprintf("Now: %s, %s%s\n", now$phase, now$segment, if (is.na(now$side)) "" else paste0(" (", now$side, ")")))
  cat(sprintf("Units: %d Commonwealth, %d Axis\n", sum(units$side == "commonwealth"), sum(units$side == "axis")))
  invisible(x)
}

#' @rdname game_new
#' @export
add_units <- function(state, unit_id = 1, hex = "C2002") {
  local_rulings(state)
  known <- order_of_battle[match(unit_id, order_of_battle$unit_id), ]
  table <- bind_rows(state$strength[0, ], unit_strength(unit_id, state$clock$turn))
  rows <- pmap(list(seq_along(unit_id), rep_len(hex, length(unit_id))), \(i, at) {
    unit <- known[i, ]
    type <- unit_types[unit_types$nation == unit$nation & unit_types$id_code %in% unit$id_code, ]
    category <- if (nrow(type) == 0) "headquarters" else unit_category(type$type)
    parent <- parent_row(unit$unit_id)
    unit_row(unit_id = unit$unit_id, name = unit$name, nation = unit$nation, category = category, id_code = unit$id_code,
             hex = at, stacking = coalesce(counter_stacking(unit$unit_id), 0), basic_morale = coalesce(unit$basic_morale, 0),
             max_toe = max(sum(table$toe[table$unit_id == unit$unit_id]), if (category != "headquarters") type$max_toe, na.rm = TRUE), assigned_to = parent,
             morale = coalesce(unit$arrival_morale, unit$basic_morale, 0), engineering = unit$engineering %in% TRUE || category == "engineer")
  }) |>
    list_rbind()
  state$units <- bind_rows(state$units, rows)
  state$strength <- bind_rows(state$strength, table)
  untrained_horse(state, unit_id)
}

unit_category <- function(type) {
  case_when(
    str_detect(type, "tank battalion") & !str_detect(type, "anti-tank") ~ "tank",
    str_detect(type, "anti-tank") ~ "anti-tank",
    str_detect(type, "anti-air") ~ "anti-air",
    str_detect(type, "artillery") ~ "artillery",
    str_detect(type, "reconnaissance") ~ "recce",
    str_detect(type, "engineer") ~ "engineer",
    str_detect(type, "construction") ~ "construction",
    str_detect(type, "infantry") ~ "infantry",
    .default = "headquarters"
  )
}

unit_row <- function(unit_id, name, nation, category, hex, stacking = 1, basic_morale = 0, max_toe = 0, id_code = NA_character_,
                     assigned_to = NA_integer_, morale = basic_morale, trucks = c(0, 0, 0), engineering = FALSE) {
  tibble::new_tibble(list(
    unit_id = as.integer(unit_id), name = name, nation = nation, side = if (nation == "Commonwealth") "commonwealth" else "axis",
    category = category, id_code = id_code, headquarters = category == "headquarters", hex = hex_id(hex), stacking = stacking,
    max_toe = max_toe, assigned_to = as.integer(assigned_to), attached_to = NA_integer_, basic_morale = basic_morale, morale = morale,
    cohesion = 0, light = trucks[[1]], medium = trucks[[2]], heavy = trucks[[3]], cp_spent = 0, cp_moved = 0, engaged = FALSE,
    pinned = FALSE, reserve = 0, released = FALSE, near_enemy = FALSE, moved_now = FALSE, halted = FALSE, assaults = 0, bp = 0, bp_checked = 0,
    garrison = NA_character_, engineering = engineering, back = FALSE, air_pinned = FALSE, training = 0, patrolled = FALSE, retreated = FALSE, no_water = 0, no_stores = 0,
    active = TRUE
  ), nrow = 1)
}

#' @rdname game_new
#' @export
add_custom_unit <- function(state, name = "Test unit", nation = "Commonwealth", hex = "C2002", strength = NULL, category = NULL,
                            stacking = 1, basic_morale = 0, trucks = c(0, 0, 0)) {
  id <- max(10000L, state$units$unit_id) + 1L
  if (is.null(category)) {
    category <- if (is.null(strength)) "truck" else {
      class <- strength$class[1]
      case_when(str_detect(class, "tank") & !str_detect(class, "anti") ~ "tank", str_detect(class, "anti-tank") ~ "anti-tank",
                str_detect(class, "anti-air") ~ "anti-air", str_detect(class, "gun|artillery") ~ "artillery", .default = class)
    }
  }
  if (category %in% c("truck", "sgsu")) stacking <- 0
  state$units <- bind_rows(state$units, unit_row(id, name, nation, category, hex, stacking, basic_morale,
                                                 max_toe = sum(strength$toe), trucks = trucks, engineering = category == "engineer"))
  if (!is.null(strength)) state$strength <- bind_rows(state$strength, mutate(strength, unit_id = .env$id, .before = 1))
  state
}

#' @rdname game_new
#' @export
edit_unit <- function(state, unit_id, ...) {
  local_rulings(state)
  id <- find_unit(state, unit_id)
  changes <- list(...)
  for (column in names(changes)) state$units[[column]][match(id, state$units$unit_id)] <- changes[[column]]
  state
}

#' @rdname game_new
#' @export
game_log <- function(state, n = 20) tail(state$log, n)

note <- function(state, case, ...) {
  now <- current_step(state)
  state$log <- add_rows(state$log, list(turn = state$clock$turn, stage = as.numeric(now$stage), step = now$key, case = case, text = paste0(...)))
  state
}

find_unit <- function(state, unit) {
  id <- if (is.character(unit)) state$units$unit_id[match(unit, state$units$name)] else as.integer(unit)
  if (anyNA(match(id, state$units$unit_id))) abort(paste0("The game has no unit ", paste(unit, collapse = ", "), "."))
  id
}

unit_of <- function(state, unit) pick_rows(state$units, match(find_unit(state, unit), state$units$unit_id))

require_in_play <- function(units, case) {
  require_rule(all(units$active), case, paste(paste(units$name[!units$active], collapse = ", "), "is not in play."))
  invisible(units)
}

# 19.62: a unit that is eliminated, withdrawn or not yet in play takes no part in an order.
unit_in_play <- function(state, unit, case = "19.62") require_in_play(unit_of(state, unit), case)

units_in_play <- function(state, units, case = "19.62") require_in_play(units_of(state, units), case)

ids_in_play <- function(state, units, case = "19.62") require_in_play(unit_of(state, units), case)$unit_id

set_units <- function(state, id, ...) {
  rows <- match(id, state$units$unit_id)
  changes <- list(...)
  for (column in names(changes)) state$units <- set_cells(state$units, column, rows, changes[[column]])
  state
}

set_mark <- function(state, subject, mark, value = 1, until = c("segment", "stage", "turn", "game")) {
  if (length(until) != 1 || !until %in% c("segment", "stage", "turn", "game")) until <- arg_match(until)
  subject <- as.character(subject)
  marks <- state$marks
  old <- marks$mark == mark & marks$subject %in% subject
  if (any(old)) marks <- pick_rows(marks, which(!old))
  state$marks <- add_rows(marks, list(subject = subject, mark = mark, value = value, until = until))
  state
}

get_mark <- function(state, subject, mark, missing = 0) {
  rows <- which(state$marks$mark == mark)
  coalesce(state$marks$value[rows][match(as.character(subject), state$marks$subject[rows])], missing)
}

clear_marks <- function(state, until = c("segment", "stage", "turn")) {
  state$marks <- filter(state$marks, !.data$until %in% .env$until)
  # The marks of a stage or game-turn are cleared when it ends, which is where the next one begins.
  if ("stage" %in% until) state <- mark_rommel_stack(state)
  if ("turn" %in% until && (state$clock$turn + 1) %in% rating_turns()) state <- refresh_ratings(state, state$clock$turn + 1)
  state
}

# 31.0, item 4: the units Rommel begins an operations stage with.
mark_rommel_stack <- function(state) {
  rommel <- filter(state$units, .data$name == "Rommel", .data$active)
  if (nrow(rommel) != 1) return(state)
  with <- filter(state$units, .data$active, .data$side == rommel$side, .data$hex == rommel$hex, .data$unit_id != rommel$unit_id)
  if (nrow(with) == 0) return(state)
  set_mark(state, with$unit_id, "began stage with Rommel", 1, "stage")
}

with_rommel <- function(state, id) {
  if (get_mark(state, id, "began stage with Rommel") == 0) return(FALSE)
  rommel <- filter(state$units, .data$name == "Rommel", .data$active)
  nrow(rommel) == 1 && rommel$hex == unit_of(state, id)$hex
}

other_side <- function(side) if_else(side == "axis", "commonwealth", "axis")

# 9.21, 19.12, 19.13: a unit is attached to a parent that stands in its hex, and the counter of that parent stands for
# it. One that is recorded with a parent in another hex (left there under reading A of F113) has its own counter.
# The row of the parent for each unit, NA for a unit with its own counter.
parent_beside <- function(units) {
  over <- match(units$attached_to, units$unit_id)
  over[!(units$active[over] & units$hex[over] == units$hex) %in% TRUE] <- NA
  over
}

has_counter <- function(state, id) is.na(parent_beside(state$units))[match(id, state$units$unit_id)]

# The units that the counter of these units stands for: what is attached to them in their hex.
with_attached <- function(state, id) {
  units <- state$units
  over <- match(units$attached_to, units$unit_id)
  apart <- units$active[over] & units$hex[over] != units$hex
  state$units$attached_to[apart %in% TRUE] <- NA
  recorded_under(state, id)
}

# The units recorded as attached to these units, wherever they stand.
recorded_under <- function(state, id) {
  own <- state$units$unit_id
  over <- state$units$attached_to
  active <- state$units$active
  repeat {
    more <- own[active & over %in% id]
    all <- union(id, more)
    if (length(all) == length(id)) return(id)
    id <- all
  }
}

#' Units in a game
#'
#' `game_units()` lists the active units with what follows from the rules: capability
#' point allowance, size, whether a unit is a shell or motorized, and raw close
#' assault points. `unit_cpa()` and `unit_mover()` work out the allowance and the kind
#' of movement: trucks that can carry all of the infantry motorize it (8.91, 8.92). The
#' trucks of a formation belong to its highest headquarters, which tells them off to the
#' units in its hex (8.95, 8.96), and a formation moves at the pace of its slowest part
#' (6.15). Units that the chart marks with an asterisk keep the printed allowance,
#' whatever weapons they have (4.46). A unit that Rommel
#' began the operations stage with and that is still in his hex has 5 more (31.0,
#' item 4).
#'
#' A headquarters whose strength is guns only stays in play as a non-combat
#' headquarters when its last gun point is lost (3.34); every other unit without
#' strength points is eliminated (19.62), and 19.63 speaks of a headquarters that
#' was eliminated in that way.
#'
#' @param state A game.
#' @param side `"axis"`, `"commonwealth"` or `NULL` for both.
#' @param hex Hexes, or `NULL` for all.
#' @param unit Unit number or name.
#'
#' @returns A tibble, a number or a text.
#' @family game state
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Foot", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth"),
#'     trucks = c(0, 6, 0))
#' unit_cpa(game, "Foot")
#' unit_mover(game, "Foot")
#' game_units(game)
game_units <- function(state, side = NULL, hex = NULL) {
  local_rulings(state)
  units <- filter(state$units, .data$active)
  if (!is.null(side)) units <- filter(units, .data$side == .env$side)
  if (!is.null(hex)) units <- filter(units, .data$hex %in% hex_id(.env$hex))
  if (nrow(units) == 0) return(mutate(units, cpa = numeric(), mover = character(), size = character(), shell = logical(), toe = numeric(), attack = numeric(), defence = numeric()))
  tables <- map(units$unit_id, \(id) filter(state$strength, .data$unit_id == id))
  units |>
    mutate(
      cpa = map_dbl(.data$unit_id, \(id) unit_cpa(state, id)),
      mover = map_chr(.data$unit_id, \(id) unit_mover(state, id)),
      toe = map_dbl(tables, \(s) sum(s$toe)),
      size = unit_size(.data$stacking),
      shell = is_shell(.data$size, map_dbl(.data$unit_id, \(id) unit_share(state, id)), .data$category),
      attack = map_dbl(tables, \(s) raw_points(s, "close_assault_attack")),
      defence = map_dbl(tables, \(s) raw_points(s, "close_assault_defense"))
    )
}

unit_share <- function(state, id) {
  unit <- unit_of(state, id)
  if (unit$headquarters && unit$stacking >= 2) {
    assigned <- pick_rows(state$units, which(state$units$assigned_to %in% id))
    if (nrow(assigned) == 0) return(1)
    weight <- pmax(assigned$stacking, 0)
    return(if (sum(weight) == 0) 1 else sum(weight[assigned$unit_id %in% state$units$unit_id[state$units$active & parent_beside(state$units) %in% match(id, state$units$unit_id)]]) / sum(weight))
  }
  toe <- sum(state$strength$toe[state$strength$unit_id == id])
  if (unit$max_toe == 0) 1 else toe / unit$max_toe
}

#' @rdname game_units
#' @export
unit_cpa <- function(state, unit) {
  local_rulings(state)
  id <- find_unit(state, unit)
  fact_of(state, id, "cpa")
}

#' @rdname game_units
#' @export
unit_mover <- function(state, unit) {
  local_rulings(state)
  id <- find_unit(state, unit)
  fact_of(state, id, "mover")
}

strength_in <- function(state, id) pick_rows(state$strength, which(state$strength$unit_id %in% id))

lose_toe <- function(state, id, lost) {
  rows <- which(state$strength$unit_id %in% id)
  state$strength$toe[rows] <- pmax(0, state$strength$toe[rows] - lost)
  check_eliminated(state, id)
}

gun_classes <- c("artillery", "anti-tank", "anti-air")

# 3.34, 19.63, F121: a headquarters outlives the loss of its own points when they were guns or vehicles; under reading B
# every headquarters does.
headquarters_survives <- function(class) ruling("F121") == "B" || all(class %in% c(gun_classes, "tank", "recce"))

check_eliminated <- function(state, id) {
  for (one in id) {
    table <- strength_in(state, one)
    if (nrow(table) > 0 && sum(table$toe) <= 0 && unit_of(state, one)$active) {
      if (unit_of(state, one)$headquarters && headquarters_survives(table$class)) {
        if (get_mark(state, one, "non-combat headquarters") == 0) {
          state <- set_mark(state, one, "non-combat headquarters", 1, "game") |>
            note("3.34", unit_of(state, one)$name, " has lost its last point and stays as a non-combat headquarters")
        }
        next
      }
      state <- note(state, "19.62", unit_of(state, one)$name, " is eliminated") |> pass_on_trucks(one) |> await_return(one)
    }
  }
  state
}

require_step <- function(state, keys, side = NULL) {
  now <- current_step(state)
  if (!state$options$strict) return(invisible(state))
  require_rule(now$key %in% keys, "5.2", paste0("This is done in ", paste(keys, collapse = " or "), ", not in ", now$key, "."))
  if (!is.null(side) && !is.na(now$side)) require_rule(now$side == side, "5.2", paste("The phasing side is", now$side, "now."))
  invisible(state)
}
