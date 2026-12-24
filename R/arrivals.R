#' Reinforcements and withdrawals in a game
#'
#' `arrive()` puts the units of [order_of_battle] that are due in the current stage on
#' the map, with the replacement points planned for this game-turn (20.1, 20.2).
#' Commonwealth units arrive in Cairo, Axis units in Tripoli (20.14, 20.15); another
#' hex can be given. `withdraw_unit()` takes a unit off the map in Cairo or Alexandria
#' (20.8, 20.9). `train_replacements()` counts one stage of training for replacement
#' points in a permitted hex (20.43).
#'
#' @param state A game.
#' @param commonwealth,axis Hex or box of arrival.
#' @param units Which of the units due to bring on, by number; `NULL` for all.
#' @param unit Unit number or name.
#' @param voluntary Whether the withdrawal is made for victory points.
#'
#' @returns A game.
#' @family replacements
#' @export
#' @examples
#' game <- game_new(example_map(), turn = 28, stage = 2, strict = FALSE) |>
#'   arrive()
#' game$units[, c("name", "nation", "hex")]
arrive <- function(state, commonwealth = "E1730", axis = "Tripoli", units = NULL) {
  local_rulings(state)
  require_step(state, "arrival")
  turn <- state$clock$turn
  stage <- current_step(state)$stage
  due <- filter(arrival_dates(), .data$arrives_turn == .env$turn, .data$arrives_stage == .env$stage, !.data$unit_id %in% state$units$unit_id)
  if (!is.null(units)) due <- filter(due, .data$unit_id %in% units)
  if (nrow(due) > 0) {
    state <- add_units(state, due$unit_id, if_else(due$nation == "Commonwealth", hex_id(commonwealth), hex_id(axis))) |>
      note("20.11", nrow(due), " units arrive: ", paste(due$name, collapse = ", "))
  }
  points <- which(state$pool$arrives_turn == turn & !state$pool$arrived)
  for (row in points) {
    batch <- state$pool[row, ]
    state <- add_replacements(state, batch$nation, batch$item, batch$points, if (batch$nation == "Commonwealth") commonwealth else axis)
    state$pool$arrived[row] <- TRUE
  }
  state
}

add_replacements <- function(state, nation, item, points, hex) {
  known <- item %in% weapons$weapon
  table <- if (known) strength_of(item, points) else {
    class <- case_when(str_detect(item, "(?i)infantry") ~ "infantry", str_detect(item, "(?i)recce") ~ "recce",
                       str_detect(item, "(?i)matilda|valentine|crusader|stuart|grant|sherman|^CA |^CV |^Pz") ~ "tank", .default = "artillery")
    bind_rows(strength_of()[0, ], tibble(model = item, class = class, toe = points, cpa = if (class == "infantry") 10 else 20))
  }
  add_custom_unit(state, paste(nation, item, "points", nrow(state$units) + 1), nation, hex, table, "replacement", 0, basic_morale = -3) |>
    note("20.21", points, " ", nation, " ", item, " points arrive")
}

#' @rdname arrive
#' @export
withdraw_unit <- function(state, unit, voluntary = FALSE) {
  local_rulings(state)
  me <- unit_of(state, unit)
  base <- hex_id(unlist(locations$hex[locations$place %in% c("Cairo", "Alexandria")]))
  toe <- sum(strength_in(state, me$unit_id)$toe)
  ok <- withdrawal_ok(toe, max(me$max_toe, toe), me$hex %in% c(base, "Cairo", "Alexandria"))
  if (voluntary) require_rule(ok, "64.75", paste(me$name, "needs 75% of its strength and must be in Cairo or Alexandria."))
  set_units(state, with_attached(state, me$unit_id), active = FALSE) |>
    note(if (voluntary) "20.9" else "20.84", me$name, if (ok) " is withdrawn" else " is eliminated because it could not withdraw as required")
}

#' @rdname arrive
#' @export
train_replacements <- function(state) {
  local_rulings(state)
  require_step(state, "training")
  city <- filter(state$map$hexes, .data$place %in% "major city")$hex
  east <- c(hex_id(unlist(locations$hex[locations$place %in% c("Cairo", "Alexandria")])), "Cairo", "Alexandria")
  rows <- which(state$units$active & state$units$category == "replacement" &
                  if_else(state$units$side == "axis", state$units$hex %in% c("Tripoli", city), state$units$hex %in% c(east, city)))
  state$units$training[rows] <- state$units$training[rows] + 1
  note(state, "20.43", length(rows), " replacement units train")
}

#' Arrival dates
#'
#' The game-turn and stage in which each unit of [order_of_battle] arrives. Eight
#' units have another date on the reinforcement schedule than on their unit sheet
#' (ruling F90), and four are dated on their sheet but missing from the schedule
#' (ruling F91).
#'
#' @returns A tibble with `unit_id`, `name`, `nation`, `arrives_turn` and
#'   `arrives_stage`.
#' @family replacements
#' @export
#' @examples
#' arrival_dates() |> dplyr::filter(arrives_turn == 22)
arrival_dates <- function() {
  schedule <- tribble(
    ~name, ~turn, ~stage,
    "22nd Armored Bde HQ", 51, 2,
    "102nd Anti-tank Regt", 43, 1,
    "78th Field Artillery Regt", 56, 2,
    "1st Bn d'inf de marine", 65, 3,
    "5th Panzer Regt HQ", 22, 1,
    "I/5 Panzer Bn", 22, 2,
    "II/5 Panzer Bn", 24, 2,
    "2nd Machinegewehr Bn", 25, 3
  )
  unlisted <- c("146th Field Artillery Regt", "27th Light AA Regt", "14th Bde Anti-tank Coy", "16th Bde Anti-tank Coy")
  dates <- order_of_battle |>
    filter(!is.na(.data$arrives_turn)) |>
    select("unit_id", "name", "nation", "arrives_turn", "arrives_stage")
  if (ruling("F90") == "A") {
    row <- match(dates$name, schedule$name)
    dates <- mutate(dates, arrives_turn = coalesce(schedule$turn[row], .data$arrives_turn), arrives_stage = coalesce(schedule$stage[row], .data$arrives_stage))
  }
  if (ruling("F91") == "B") dates <- filter(dates, !.data$name %in% unlisted)
  dates
}
