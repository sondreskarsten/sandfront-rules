#' Formations that the schedule withdraws and returns
#'
#' The reinforcement schedule takes Commonwealth formations away for other
#' theatres and brings most of them back (20.8, 20.81). `withdrawals_listed()` lists
#' the formations that leave or come back in the current operations stage, with
#' their units in the game, their strength as a share of the maximum and whether
#' they stand in Cairo or Alexandria. `withdraw_formations()` takes the formations
#' that leave off the map (20.84). A unit that is not in Cairo or Alexandria, and
#' a formation below 75% of its strength, is eliminated and never returns (20.82,
#' 20.83, 20.85); the test is made on the formation as a whole. A unit below 75%
#' may stay if a similar one at 75% goes in its place, named in `substitutes`
#' (20.85). When the schedule brings the first one back, the one that went comes
#' instead (open point F211). With each
#' formation go the trucks that the schedule asks for, from its own first line
#' and then from the truck convoys in the hex; with abstract supply trucks count
#' as motorization points. [advance()] calls it at the end of the stage if the
#' player has not. `return_formations()` brings back what left, at full strength
#' unless the schedule gives another, with the listed trucks or those it left
#' with (20.76); [arrive()] calls it. By the note of the schedule a unit keeps the
#' weapons it left with, a reconnaissance unit has the upgrade of 20.51 if it may
#' have it, and a tank or gun unit may come with any weapon in production when it
#' left, named in `refit`.
#'
#' @param state A game.
#' @param hex Where the formations return: Cairo or Alexandria.
#' @param infantry Unit numbers or names of the infantry battalions to give up
#'   when the schedule asks for any; the strongest in Cairo and Alexandria if left
#'   out.
#' @param substitutes Units that go in place of due ones, named by the unit they
#'   replace: `c("4th Hussars" = "10th Royal Hussars")`.
#' @param refit Weapons of returning tank and gun units, named by the unit:
#'   `c("4th Hussars" = "A13 Cruiser")`.
#'
#' @returns `withdrawals_listed()` a tibble, the others a game.
#' @family replacements
#' @export
#' @examples
#' game <- game_new(example_map(), turn = 23, stage = 3, strict = FALSE) |>
#'   add_units(14:16, "E1730") |>
#'   edit_unit("1st Armored Bde HQ", heavy = 20)
#' withdrawals_listed(game)[, c("action", "name", "share", "in_base")]
#' gone <- withdraw_formations(game)
#' gone$units[, c("name", "active")]
#' tail(game_log(gone), 1)
#' gone$clock[c("turn", "stage")] <- list(31, 1)
#' back <- return_formations(gone)
#' back$units[, c("name", "active", "heavy")]
#' refitted <- return_formations(gone, refit = c("4th Hussars" = "A13 Cruiser"))
#' refitted$strength[, c("unit_id", "model", "toe")]
withdrawals_listed <- function(state) {
  local_rulings(state)
  listed <- filter(formation_moves, .data$turn == state$clock$turn, .data$stage == state$clock$stage)
  listed$units <- map2(listed$unit_ids, listed$action, \(ids, action) {
    if (action == "withdraw") intersect(ids, state$units$unit_id[state$units$active]) else returning(state, ids)
  })
  listed |>
    mutate(share = map_dbl(.data$units, \(ids) formation_share(state, ids)),
           in_base = map_lgl(.data$units, \(ids) length(ids) > 0 && all(state$units$hex[match(ids, state$units$unit_id)] %in% home_bases()))) |>
    select("action", "name", "units", "share", "in_base", "truck_points", "motorization_points", "any_infantry")
}

home_bases <- function() c("Cairo", "Alexandria", hex_id(unlist(locations$hex[locations$place %in% c("Cairo", "Alexandria")])))

formation_share <- function(state, ids) {
  rows <- match(ids, state$units$unit_id)
  most <- sum(state$units$max_toe[rows], na.rm = TRUE)
  if (length(ids) == 0 || most == 0) 1 else sum(state$strength$toe[state$strength$unit_id %in% ids]) / most
}

# A unit comes back if the schedule took it off the map, in the game or before the scenario began.
returning <- function(state, ids) {
  other <- get_mark(state, ids, "stood in by")
  if (ruling("F211") == "A") ids <- if_else(other > 0, as.integer(other), as.integer(ids))
  known <- ids %in% state$units$unit_id
  left <- get_mark(state, ids, "sent away") > 0
  start <- state$options$start %||% c(1, 1)
  before <- filter(formation_moves, .data$action == "withdraw", .data$turn * 3 + .data$stage < start[1] * 3 + start[2])
  ids[known & left | !known & ids %in% unlist(before$unit_ids)]
}

#' @rdname withdrawals_listed
#' @export
withdraw_formations <- function(state, infantry = NULL, substitutes = NULL) {
  local_rulings(state)
  key <- paste("withdrawals", state$clock$turn, state$clock$stage)
  if (get_mark(state, key, "done") > 0) return(state)
  due <- filter(withdrawals_listed(state), .data$action == "withdraw")
  if (nrow(due) == 0) return(state)
  weak <- map_int(names(substitutes), \(unit) find_unit(state, utils::type.convert(unit, as.is = TRUE)))
  instead <- map_int(unname(substitutes), \(unit) find_unit(state, unit))
  for (i in seq_along(weak)) state <- stand_in(state, weak[i], instead[i], unlist(due$units))
  require_rule(!anyDuplicated(weak) && !anyDuplicated(instead), "20.85", "Each substitute goes for one unit.")
  for (i in seq_len(nrow(due))) {
    ids <- due$units[[i]]
    if (length(ids) == 0) next
    swapped <- ids %in% weak
    ids[swapped] <- instead[match(ids[swapped], weak)]
    state <- send_away(state, ids, due$name[i], if (any(swapped)) formation_share(state, ids) else due$share[i])
  }
  asked <- max(due$any_infantry)
  if (asked > 0) {
    for (id in chosen_battalions(state, asked, infantry)) state <- send_away(state, id, unit_of(state, id)$name, 1)
  }
  if (!is.null(state$sent)) state <- send_trucks(state, due)
  state$sent <- NULL
  set_mark(state, key, "done", 1, "turn")
}

stand_in <- function(state, weak, instead, due) {
  units <- pick_rows(state$units, match(c(weak, instead), state$units$unit_id))
  require_rule(weak %in% due && !instead %in% due, "20.85", paste(units$name[1], "is not due, or", units$name[2], "is."))
  require_rule(formation_share(state, weak) < 0.75, "20.85", paste(units$name[1], "is strong enough to go itself."))
  require_rule(units$active[2] && units$side[2] == units$side[1] && formation_share(state, instead) >= 0.75, "20.85",
               paste(units$name[2], "is not at 75% of its strength."))
  alike <- map_lgl(c("category", "headquarters", "stacking"), \(column) identical(units[[column]][1], units[[column]][2]))
  require_rule(all(alike), "20.85", paste(units$name[2], "is not a unit like", units$name[1]))
  set_mark(state, weak, "stood in by", instead, "game") |>
    note("20.85", units$name[2], " is withdrawn in place of ", units$name[1])
}

send_away <- function(state, ids, name, share) {
  units <- pick_rows(state$units, match(ids, state$units$unit_id))
  there <- units$hex %in% home_bases()
  goes <- if (share >= 0.75) ids[there] else integer()
  lost <- setdiff(ids, goes)
  if (length(goes) > 0) {
    state$sent <- bind_rows(state$sent, tibble(unit_id = goes, hex = units$hex[there]))
    state <- set_mark(state, goes, "sent away", 1, "game") |>
      set_mark(goes, "sent away in game-turn", state$clock$turn, "game") |>
      leave_play(goes) |>
      release_attached(goes) |>
      note("20.84", name, " is withdrawn with ", length(goes), " units")
  }
  if (length(lost) > 0) {
    why <- if (share < 0.75) "at less than 75% of its strength" else "not in Cairo or Alexandria"
    for (id in lost) state <- pass_on_trucks(state, id)
    state <- note(state, "20.83", paste(unit_names(state, lost), collapse = ", "), if (length(lost) == 1) " is" else " are", " eliminated: ", why)
  }
  state
}

unit_names <- function(state, ids) state$units$name[match(ids, state$units$unit_id)]

# 20.82: any battalion at 75% may go, and the strongest if there is none.
chosen_battalions <- function(state, count, infantry = NULL) {
  if (!is.null(infantry)) return(map_int(infantry, \(unit) find_unit(state, unit)))
  open <- filter(state$units, .data$active, .data$side == "commonwealth", .data$category == "infantry", .data$stacking == 1)
  if (nrow(open) == 0) return(integer())
  share <- map_dbl(open$unit_id, \(id) formation_share(state, id))
  head(open$unit_id[order(!open$hex %in% home_bases(), share < 0.75, -share)], count)
}

# The transport that the schedule lists leaves with the formation: its own first line, then convoys in the hex.
send_trucks <- function(state, due) {
  need <- if (state$options$logistics) max(due$truck_points) else max(due$motorization_points)
  worth <- c(light = 0.5, medium = 1, heavy = 2)
  convoys <- filter(state$units, .data$active, .data$category == "truck", .data$side == "commonwealth", .data$hex %in% state$sent$hex)$unit_id
  taken <- c(light = 0, medium = 0, heavy = 0)
  for (id in state$sent$unit_id) taken <- taken + trucks_of(state, id)[names(taken)]
  for (id in convoys) {
    before <- trucks_of(state, id)
    for (type in c("heavy", "medium", "light")) {
      left <- need - sum(taken * worth)
      if (left <= 0) break
      part <- min(unit_of(state, id)[[type]], ceiling(left / worth[[type]]))
      state$units[[type]][match(id, state$units$unit_id)] <- unit_of(state, id)[[type]] - part
      taken[[type]] <- taken[[type]] + part
    }
    state <- lose_cargo(state, id, before)
    if (sum(trucks_of(state, id)) == 0) state <- leave_play(state, id)
  }
  for (type in names(taken)) state <- set_mark(state, state$sent$unit_id[1], paste("sent", type), taken[[type]], "game")
  short <- need - sum(taken * worth)
  note(state, "20.81", sum(taken * worth), " truck points leave with the withdrawal", if (short > 0) paste0("; the schedule asks for ", need) else "")
}

#' @rdname withdrawals_listed
#' @export
return_formations <- function(state, hex = "E1730", refit = NULL) {
  local_rulings(state)
  now <- filter(formation_moves, .data$action == "return", .data$turn == state$clock$turn, .data$stage == state$clock$stage)
  hex <- hex_id(hex)
  require_rule(hex %in% home_bases(), "20.76", "Returning units come in at Cairo or Alexandria.")
  given <- FALSE
  for (i in seq_len(nrow(now))) {
    ids <- returning(state, now$unit_ids[[i]])
    if (length(ids) == 0) next
    new <- setdiff(ids, state$units$unit_id)
    if (length(new) > 0) state <- add_units(state, new, hex)
    rows <- match(ids, state$units$unit_id)
    listed <- c(light = now$light[i], medium = now$medium[i], heavy = now$heavy[i])
    first <- ids[1]
    own <- map_dbl(set_names(names(listed)), \(type) sum(get_mark(state, ids, paste("sent", type))))
    trucks <- if (given) c(light = 0, medium = 0, heavy = 0) else if (anyNA(listed)) own else listed
    given <- given || !anyNA(listed)
    full <- unit_strength(ids, state$clock$turn)
    low <- now$infantry_toe[i]
    if (!is.na(low)) full$toe[full$class == "infantry"] <- pmin(full$toe[full$class == "infantry"], low)
    full <- returning_strength(state, full, refit, !is.na(low))
    state$strength <- bind_rows(state$strength[!state$strength$unit_id %in% ids, ], full)
    state <- set_units(state, ids, active = TRUE, hex = hex, light = 0, medium = 0, heavy = 0, cohesion = 0, engaged = FALSE, pinned = FALSE,
                       attached_to = NA_integer_, cp_spent = 0, bp = 0) |>
      set_mark(ids, "sent away", 0, "game") |>
      set_mark(now$unit_ids[[i]], "stood in by", 0, "game")
    for (type in names(trucks)) state <- set_mark(state, ids, paste("sent", type), 0, "game")
    state <- set_units(state, first, light = trucks[["light"]], medium = trucks[["medium"]], heavy = trucks[["heavy"]]) |>
      attach_at_start(ids) |>
      note("20.76", now$name[i], " returns with ", length(ids), " units")
  }
  state
}
