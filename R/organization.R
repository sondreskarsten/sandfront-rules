#' Formations
#'
#' `formation_chart()` gives the units a formation may have assigned (19.2, 19.3,
#' 19.31, 19.32, 19.33); the limits of Commonwealth armored formations change
#' with the game-turn (19.25). `assignment_ok()` checks a list of units against
#' it. `attachment_limit()` reads the units that may be attached on top of the
#' assigned ones (19.4, 19.5 with its errata), `attachment_room()` gives their
#' number and `attachment_kind_ok()` tells whether one more unit of a category
#' fits the limits by type.
#'
#' @param side `"allied"`, `"italian"` or `"german"`.
#' @param formation Name on the chart.
#' @param turn Game-turn.
#' @param units Names of unit types, as the chart uses them.
#' @param category Category of the unit to attach.
#' @param held Categories of the units attached without being assigned.
#'
#' @returns `formation_chart()` a tibble with `unit` (alternatives separated by
#'   `" / "`) and `count`, `assignment_ok()` and `attachment_kind_ok()` a logical,
#'   `attachment_limit()` a tibble and `attachment_room()` a number.
#' @family organization
#' @export
#' @examples
#' formation_chart("allied", "infantry brigade")
#' assignment_ok(rep("infantry battalion", 4), "allied", "infantry brigade")
#' attachment_limit("german", "infantry division")
#' attachment_room("german", "armor division")
#' attachment_kind_ok("tank", side = "allied", formation = "infantry division")
formation_chart <- function(side = "allied", formation = "infantry brigade", turn = 1) {
  table <- charts[[c(allied = "19.31", italian = "19.32", german = "19.33")[[side]]]]$formations
  in_time <- function(entry) {
    spans <- entry$turns
    if (is.null(spans)) return(TRUE)
    if (!is.list(spans[[1]]) && length(spans[[1]]) == 1) spans <- list(spans)
    any(map_lgl(spans, \(s) {
      s <- as.list(s)
      last_turn <- if (length(s) < 2 || is.null(s[[2]]) || is.na(s[[2]])) Inf else s[[2]]
      s[[1]] <= turn && turn <= last_turn
    }))
  }
  found <- keep(table, \(e) (e$formation == formation || str_starts(e$formation, fixed(paste0(formation, ", type")))) && in_time(e))
  if (length(found) == 0) abort(paste0("The chart has no formation ", formation, " in game-turn ", turn, "."))
  map(found[[1]]$composition, \(line) {
    tibble(unit = paste(unlist(line$one_of %||% line$unit), collapse = " / "), count = as.numeric(line$count %||% 1))
  }) |>
    list_rbind()
}

#' @rdname formation_chart
#' @export
assignment_ok <- function(units = "infantry battalion", side = "allied", formation = "infantry brigade", turn = 1) {
  slots <- formation_chart(side, formation, turn)
  for (unit in units) {
    fits <- which(slots$count > 0 & map_lgl(str_split(slots$unit, " / "), \(x) unit %in% x | "any unit" %in% x))
    if (length(fits) == 0) return(FALSE)
    exact <- fits[slots$unit[fits] != "any unit"]
    pick <- if (length(exact) > 0) exact[1] else fits[1]
    slots$count[pick] <- slots$count[pick] - 1
  }
  TRUE
}

#' @rdname formation_chart
#' @export
attachment_limit <- function(side = "allied", formation = "infantry division", turn = 1) {
  lines <- map(charts[["19.5"]]$rows, \(r) tibble(side = r[[1]], formation = r[[2]], max_attached = r[[3]], type_limits = r[[4]])) |>
    list_rbind()
  found <- filter(lines, .data$side == .env$side, .data$formation == .env$formation)
  if (nrow(found) > 0) return(found)
  dated <- filter(lines, .data$side == .env$side, str_starts(.data$formation, fixed(paste0(.env$formation, ", turn"))))
  span <- str_match(dated$formation, "turns (\\d+)(?:-(\\d+)|\\+)")
  dated[as.numeric(span[, 2]) <= turn & turn <= coalesce(as.numeric(span[, 3]), Inf), ]
}

#' @rdname formation_chart
#' @export
attachment_room <- function(side = "allied", formation = "infantry division", turn = 1) {
  found <- attachment_limit(side, formation, turn)
  if (nrow(found) == 0) return(0)
  numbers <- as.numeric(unlist(str_extract_all(found$max_attached[1], "\\d+")))
  if (length(numbers) == 0) 0 else if (str_detect(found$max_attached[1], "brigade")) max(numbers[numbers > 1], 3) else numbers[1]
}

#' @rdname formation_chart
#' @export
attachment_kind_ok <- function(category = "infantry", held = character(), side = "allied", formation = "infantry division", turn = 1) {
  found <- attachment_limit(side, formation, turn)
  limits <- if (nrow(found) == 0) "" else found$type_limits[1]
  most <- function(kind) {
    if (str_detect(limits, paste("no", kind))) return(0)
    hit <- str_match(limits, paste0("(\\d+) ", kind))[, 2]
    if (is.na(hit)) Inf else as.numeric(hit)
  }
  kind <- if (category %in% c("tank", "infantry", "recce")) category else "other"
  if (kind == "other") return(TRUE)
  # "1 infantry or 1 tank" is one unit of either kind; "and/or" leaves each kind its own limit.
  either <- str_match(limits, "(\\d+) (\\w+) or \\d+ (\\w+)")
  shared <- if (!is.na(either[1, 1]) && !str_detect(limits, "and/or") && kind %in% either[1, 3:4]) either[1, 3:4] else kind
  sum(held %in% shared) + 1 <= most(kind)
}

#' Battle groups and anti-tank points
#'
#' `battle_group_ok()` checks an Axis battle group (19.7, 19.72, 19.73).
#' `anti_tank_battery_ok()` checks an anti-tank battery of three to six points of
#' one gun formed from replacement points (19.8), or anti-tank points added to an
#' Axis brigade headquarters of infantry: up to six points (19.81), only while
#' all Axis anti-tank units are at 67% or more (19.82), the first time at least
#' three points (19.83), of one type of gun and never captured guns (19.86). The
#' points train as gun points (19.84), give the headquarters their allowance
#' (19.85) and leave its stacking value at zero (19.87), as
#' `augmented_headquarters()` shows. `infantry_anti_tank_limit()` is the number of
#' anti-tank points a Commonwealth battalion may hold from game-turn 75 (19.9,
#' 19.91, 19.94) and `infantry_anti_tank_ok()` checks an addition: the battalion
#' has an allowance of 10 and close assault ratings of 1/2 or 2/2 (19.92), gets
#' the guns as a second weapon (19.93) from trained gun points (19.95), and not
#' while an anti-tank regiment of its parent is below strength (19.96). The guns
#' move at the pace of the battalion (19.97), which `infantry_anti_tank_cpa()`
#' gives. `revive_headquarters()` applies 19.63: the headquarters is the cadre of
#' its formation (19.67).
#'
#' @param nation `"German"` or `"Italian"`.
#' @param tank,infantry,other,companies Battalions of each kind and companies.
#' @param in_play Italian battle groups already in play.
#' @param points Anti-tank points.
#' @param headquarters Whether they are added to a headquarters.
#' @param held Points the headquarters already has.
#' @param axis_strength Share of maximum strength of all Axis anti-tank units.
#' @param motorized Whether the battalion is historically motorized.
#' @param turn Game-turn.
#' @param surviving,assigned Assigned units that still exist, and that were assigned.
#' @param infantry_points Infantry replacement points spent.
#' @param same_gun Whether the points are of the type the headquarters holds.
#' @param captured Whether the guns were captured.
#' @param gun_cpa Allowance of the anti-tank points.
#' @param cpa Printed allowance of the battalion.
#' @param attack,defence Its close assault ratings.
#' @param regiments_full Whether the anti-tank regiments of its parents are at
#'   full strength.
#' @param truck_cpa Allowance of the trucks that carry the battalion, or `NA`.
#'
#' @returns Logicals, or a number of points; `augmented_headquarters()` a tibble.
#' @family organization
#' @export
#' @examples
#' battle_group_ok("German", tank = 1, infantry = 2, other = 1, companies = 2)
#' anti_tank_battery_ok(4)
#' augmented_headquarters(gun_cpa = 20)
#' infantry_anti_tank_limit(motorized = TRUE, turn = 80)
#' infantry_anti_tank_ok(points = 1, turn = 80)
#' infantry_anti_tank_cpa(truck_cpa = 20)
#' revive_headquarters(surviving = 2, assigned = 4, infantry_points = 2)
battle_group_ok <- function(nation = "German", tank = 0, infantry = 0, other = 0, companies = 0, in_play = 0) {
  battalions <- tank + infantry + other
  if (nation == "German") battalions <= 4 && tank <= 1 && infantry <= 2 && companies <= 2
  else battalions <= 3 && tank <= 1 && infantry <= 2 && companies <= 1 && in_play < 2
}

#' @rdname battle_group_ok
#' @export
anti_tank_battery_ok <- function(points = 3, headquarters = FALSE, held = 0, axis_strength = 1, same_gun = TRUE, captured = FALSE) {
  if (captured) return(FALSE)
  if (!headquarters) return(points >= 3 && points <= 6)
  axis_strength >= 0.67 && held + points <= 6 && (held > 0 || points >= 3) && (held == 0 || same_gun)
}

#' @rdname battle_group_ok
#' @export
augmented_headquarters <- function(gun_cpa = 20) tibble(cpa = gun_cpa, stacking = 0, training = training_stages("gun"))

#' @rdname battle_group_ok
#' @export
infantry_anti_tank_ok <- function(points = 1, held = 0, cpa = 10, motorized = FALSE, attack = 2, defence = 2, turn = 75,
                                  regiments_full = TRUE) {
  rated <- cpa == 10 && defence == 2 && attack %in% 1:2
  rated && regiments_full && held + points <= infantry_anti_tank_limit(motorized, turn)
}

#' @rdname battle_group_ok
#' @export
infantry_anti_tank_cpa <- function(truck_cpa = NA) coalesce(truck_cpa, 10)

#' @rdname battle_group_ok
#' @export
infantry_anti_tank_limit <- function(motorized = FALSE, turn = 75) if (turn < 75) 0 else if (motorized) 2 else 1

#' @rdname battle_group_ok
#' @export
revive_headquarters <- function(surviving = 0, assigned = 1, infantry_points = 2) {
  surviving >= 0.5 * assigned && infantry_points >= 2
}

#' Assignments and battle groups in a game
#'
#' `assign_unit()` assigns a unit to a parent formation in the reorganization
#' segment (19.2). Each counter is independent or assigned and attached, and a
#' division headquarters is always independent (19.0, 19.1, 19.11). The unit must
#' be independent, because a unit has one assigned parent and keeps its place
#' there wherever it is (19.13, 19.28); it is independent too when its parent has
#' been eliminated (19.22). It must be attached to the new parent (19.21), which
#' must have room: the number of units it was given at the start, eliminated ones
#' not counted (19.23, 19.62, 19.66), or `limit`. Commonwealth battalions pass
#' from one brigade to another without being independent, and a battalion given
#' in `swap` goes the other way (19.26); units assigned to a parent that never
#' came to Africa move in no other way (19.27).
#' `form_battle_group()` forms an Axis battle group in the reorganization
#' segment from units in one hex within the limits of [battle_group_ok()]: a new
#' headquarters to which the units are attached (19.7, 19.71, 19.72, 19.73).
#'
#' @param state A game.
#' @param unit,parent Unit numbers or names.
#' @param swap A battalion of the new brigade that goes to the old one, or `NULL`.
#' @param limit Units the parent may have assigned, or `NULL` for the number it
#'   has in the order of battle.
#' @param units Unit numbers or names of the group.
#' @param name Name of the battle group.
#'
#' @returns A game.
#' @family organization
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Bde HQ", "Commonwealth", "C2002", category = "headquarters", stacking = 2) |>
#'   add_custom_unit("1 Bn", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth")) |>
#'   attach_unit("1 Bn", "Bde HQ") |>
#'   assign_unit("1 Bn", "Bde HQ", limit = 3)
#' game_log(game)
#' group <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("I Pz", "German", "C2102", strength_of("Pz III H", 6)) |>
#'   add_custom_unit("I Inf", "German", "C2102", strength_of("s", 6, "Italian"),
#'                   category = "infantry") |>
#'   form_battle_group(c("I Pz", "I Inf"), "KG Test")
#' group$units[, c("name", "headquarters", "attached_to")]
#' tail(game_log(group), 1)
assign_unit <- function(state, unit, parent, swap = NULL, limit = NULL) {
  local_rulings(state)
  me <- unit_of(state, unit)
  over <- unit_of(state, parent)
  require_step(state, "reorganization", me$side)
  require_rule(!(me$headquarters && me$stacking >= 5), "19.0", "A division headquarters is always independent.")
  require_rule(!me$assigned_to %in% over$unit_id, "19.13", paste(me$name, "is assigned to", over$name, "already."))
  require_rule(me$attached_to %in% over$unit_id, "19.21", paste(me$name, "must be attached to", over$name, "to be assigned to it."))
  old <- state$units[match(me$assigned_to, state$units$unit_id), ]
  free <- is.na(me$assigned_to) || is.na(old$unit_id) || !old$active
  shuffle <- !free && me$nation == "Commonwealth" && me$stacking <= 1 && over$headquarters && over$stacking < 5
  require_rule(free || shuffle, "19.28", paste(me$name, "is assigned to", old$name, "and only independent units are assigned."))
  listed <- sum(order_of_battle$parent %in% over$name)
  ever <- sum(state$units$assigned_to %in% over$unit_id)
  most <- limit %||% (if (listed > 0) listed else max(ever, 1))
  now <- sum(state$units$assigned_to %in% over$unit_id & state$units$active)
  if (!is.null(swap)) {
    other <- unit_of(state, swap)
    require_rule(shuffle && other$assigned_to %in% over$unit_id && other$stacking <= 1, "19.26", "Battalions are exchanged between Commonwealth brigades.")
    state <- set_units(state, other$unit_id, assigned_to = me$assigned_to)
    now <- now - 1
  }
  require_rule(now + 1 <= most, "19.21", paste(over$name, "may have", most, "units assigned."))
  state |>
    set_units(me$unit_id, assigned_to = over$unit_id) |>
    note(if (shuffle) "19.26" else "19.21", me$name, " is assigned to ", over$name)
}

#' @rdname assign_unit
#' @export
form_battle_group <- function(state, units, name = "Kampfgruppe") {
  local_rulings(state)
  ids <- find_unit(state, units)
  rows <- state$units[match(ids, state$units$unit_id), ]
  require_step(state, "reorganization", "axis")
  one <- all(rows$side == "axis") && length(unique(rows$nation)) == 1 && length(unique(rows$hex)) == 1
  require_rule(one, "19.71", "A battle group is formed from Axis units of one nation in one hex.")
  require_rule(all(is.na(rows$attached_to)) && all(rows$active), "19.71", "The units must be on the map and not attached.")
  battalion <- rows$stacking >= 1
  groups <- state$units$unit_id[state$units$active & state$units$nation == rows$nation[1]]
  in_play <- sum(get_mark(state, groups, "battle group") > 0)
  fits <- battle_group_ok(rows$nation[1], sum(battalion & rows$category == "tank"), sum(battalion & rows$category == "infantry"),
                          sum(battalion & !rows$category %in% c("tank", "infantry")), sum(!battalion), in_play)
  require_rule(fits, if (rows$nation[1] == "German") "19.72" else "19.73", "The units exceed the limits of a battle group.")
  state <- add_custom_unit(state, name, rows$nation[1], rows$hex[1], category = "headquarters", stacking = min(2, sum(rows$stacking)))
  head <- tail(state$units$unit_id, 1)
  require_rule(stack_ok(state, rows$hex[1]), "19.71", "The battle group must keep to the stacking limit.")
  state |>
    set_units(ids, attached_to = head) |>
    set_mark(head, "battle group", 1, "game") |>
    note("19.71", name, " is formed from ", paste(rows$name, collapse = ", "))
}
