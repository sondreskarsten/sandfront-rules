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
  guns <- c("artillery", "anti-tank", "anti-air")
  if (kind == "other") return(!str_detect(limits, "1 gun class") || !category %in% guns || !any(held %in% guns))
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
#' must have a free place for a unit of that kind on chart 19.3, eliminated ones
#' not counted (19.21, 19.23, 19.62, 19.66). `free_slots()` lists the places of a
#' parent in the game-turn that no assigned unit holds; a parent without a row
#' on the chart has room for the number of units it was given at the start, and
#' `limit` sets a number for any parent. Commonwealth battalions pass
#' from one brigade to another without being independent, and a battalion given
#' in `swap` goes the other way (19.26); units assigned to a parent that never
#' came to Africa move in no other way (19.27). The 104th and the 155th Regiment
#' may pass to the 21st Panzer Division in November 1941, as the notes of the unit
#' sheets date it, or not at all (19.24); with the 155th the I/75 Artillery becomes
#' the II/155. By the notes of the unit sheets
#' the 22nd Guards Brigade attached to an armored division takes the place of a
#' motor brigade group and may follow its row, and the artillery regiments of the
#' brigades of the 10th Indian Division count against the three artillery units of
#' the division they are assigned to.
#' `form_battle_group()` forms an Axis battle group in the reorganization
#' segment from units in one hex within the limits of [battle_group_ok()]: a new
#' headquarters to which the units are attached (19.7, 19.71, 19.72, 19.73) for
#' the 2 points each of 19.42. By the notes of the unit sheet a German group has
#' at least one German unit and at most two artillery units, all German groups
#' together have at most three Italian units, and a group is disbanded when its
#' last unit of its own nation is detached: [detach_unit()] then sets the others
#' free and turns its anti-tank guns into replacement points.
#' `augment_anti_tank()` gives trained anti-tank points in the hex to an Axis
#' brigade headquarters of infantry (19.81 to 19.87) or to a Commonwealth infantry
#' battalion (19.91 to 19.97), within [anti_tank_battery_ok()] and
#' [infantry_anti_tank_ok()], for the points of a rebuilt unit (19.83). Both
#' sides begin in game-turn 75: case 19.91 says so for the Commonwealth, and box
#' 75 of the Axis game-turn record track on map D for the Axis batteries of 19.8.
#' `rebuild_headquarters()` brings an eliminated headquarters back for two trained
#' infantry points in the hex, if at least half of the units assigned to it exist
#' and are not attached to others ([revive_headquarters()], 19.63). It returns
#' where the points are, as a cadre without strength points (19.67).
#'
#' @inheritSection game_actions Units out of play
#' @param state A game.
#' @param unit,parent Unit numbers or names.
#' @param swap A battalion of the new brigade that goes to the old one, or `NULL`.
#' @param limit Units the parent may have assigned, or `NULL` for the number it
#'   has in the order of battle.
#' @param units Unit numbers or names of the group.
#' @param name Name of the battle group.
#' @param replacement Unit number or name of the anti-tank or infantry replacement points.
#' @param points Points to add.
#' @param headquarters Unit number or name of the eliminated headquarters.
#'
#' @returns A game, or for `free_slots()` a tibble with `unit` and `count`, `NULL`
#'   for a parent without a row on the chart.
#' @family organization
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Bde HQ", "Commonwealth", "C2002", category = "headquarters", stacking = 2) |>
#'   add_custom_unit("1 Bn", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth")) |>
#'   attach_unit("1 Bn", "Bde HQ") |>
#'   assign_unit("1 Bn", "Bde HQ", limit = 3)
#' game_log(game)
#' group <- game_new(example_map(), turn = 75, strict = FALSE) |>
#'   add_custom_unit("I Pz", "German", "C2102", strength_of("Pz III H", 6)) |>
#'   add_custom_unit("I Inf", "German", "C2102", strength_of("s", 6, "Italian"),
#'                   category = "infantry") |>
#'   form_battle_group(c("I Pz", "I Inf"), "KG Test")
#' group$units[, c("name", "headquarters", "attached_to")]
#' tail(game_log(group), 1)
#' crusader <- game_new(example_map(), turn = 60, strict = FALSE) |>
#'   add_units(order_of_battle$unit_id[order_of_battle$name == "21st Panzer Div HQ"], "C2102")
#' free_slots(crusader, "21st Panzer Div HQ")
#' cadre <- game |>
#'   edit_unit("Bde HQ", active = FALSE) |>
#'   edit_unit("1 Bn", attached_to = NA) |>
#'   add_custom_unit("Drafts", "Commonwealth", "C2002", strength_of("m", 2, "Commonwealth"),
#'                   category = "replacement", stacking = 0) |>
#'   edit_unit("Drafts", training = 3) |>
#'   rebuild_headquarters("Bde HQ", "Drafts")
#' game_log(cadre, 1)
#' guns <- group |>
#'   add_custom_unit("Pak", "German", "C2102", strength_of("5cm Pak 38", 4, "German"),
#'                   category = "replacement", stacking = 0) |>
#'   edit_unit("Pak", training = 1) |>
#'   augment_anti_tank("KG Test", "Pak", points = 4)
#' unit_cpa(guns, "KG Test")
assign_unit <- function(state, unit, parent, swap = NULL, limit = NULL) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  over <- unit_in_play(state, parent)
  require_step(state, "reorganization", me$side)
  require_rule(!(me$headquarters && me$stacking >= 5), "19.0", "A division headquarters is always independent.")
  sheet <- order_of_battle$sheet[match(me$unit_id, order_of_battle$unit_id)]
  require_rule(!sheet %in% "Assigned Units without a Parent Formation", "19.27", paste(me$name, "belongs to a parent that never came to Africa."))
  require_rule(!me$assigned_to %in% over$unit_id, "19.13", paste(me$name, "is assigned to", over$name, "already."))
  require_rule(me$attached_to %in% over$unit_id, "19.21", paste(me$name, "must be attached to", over$name, "to be assigned to it."))
  require_rule(!is_matruh(over), "19.21", paste("No unit is assigned to", over$name))
  old <- state$units[match(me$assigned_to, state$units$unit_id), ]
  free <- is.na(me$assigned_to) || is.na(old$unit_id) || !old$active
  shift <- which(historical_shifts$name == me$name & historical_shifts$parent == over$name)
  shifted <- length(shift) == 1 && same_month(state, historical_shifts$month[shift])
  shuffle <- !free && me$nation == "Commonwealth" && me$stacking <= 1 && over$headquarters && over$stacking < 5
  dated <- length(shift) == 1 && (!free || historical_shifts$by_sheet[shift])
  require_rule(shifted || shuffle || !dated, "19.24", paste("The shift of", me$name, "to", over$name, "is made in", historical_shifts$month[shift], "or not at all."))
  require_rule(free || shuffle || shifted, "19.28", paste(me$name, "is assigned to", old$name, "and only independent units are assigned."))
  listed <- sum(order_of_battle$parent %in% over$name)
  ever <- sum(state$units$assigned_to %in% over$unit_id)
  if (!is.null(swap)) {
    other <- unit_of(state, swap)
    require_rule(shuffle && other$assigned_to %in% over$unit_id && other$stacking <= 1, "19.26", "Battalions are exchanged between Commonwealth brigades.")
    state <- set_units(state, other$unit_id, assigned_to = me$assigned_to)
  }
  held <- state$units$unit_id[state$units$assigned_to %in% over$unit_id & state$units$active]
  limit <- limit %||% artillery_command(over) %|NA|% NULL
  slots <- if (is.null(limit)) parent_slots(state, over, c(held, me$unit_id))
  if (is.null(slots)) {
    most <- limit %||% (if (listed > 0) listed else max(ever, 1))
    require_rule(length(held) + 1 <= most, "19.21", paste(over$name, "may have", most, "units assigned."))
  } else {
    held <- c(held, brigade_guns(state, over, held))
    joining <- c(me$unit_id, brigade_guns(state, over, me$unit_id))
    fits <- length(fill_slots(state, c(held, joining), slots)$placed) >= length(fill_slots(state, held, slots)$placed) + length(joining)
    require_rule(fits || shifted && historical_shifts$by_sheet[shift], "19.21", paste(over$name, "has no free place for", me$name, "(chart 19.3)."))
  }
  state <- state |>
    set_units(me$unit_id, assigned_to = over$unit_id) |>
    note(if (shuffle) "19.26" else if (shifted) "19.24" else "19.21", me$name, " is assigned to ", over$name)
  if (length(shift) == 1 && !is.na(historical_shifts$new[shift])) state <- replace_counter(state, historical_shifts$old[shift], historical_shifts$new[shift])
  state
}

# 19.24: the shifts of assignment that the notes of the unit sheets date. With the 155th Regiment the I/75 becomes the II/155.
# 19.3: `by_sheet` marks the regiment whose place the unit sheet gives and chart 19.33, with two artillery units of one stacking point, does not.
historical_shifts <- tribble(
  ~name, ~parent, ~month, ~old, ~new, ~by_sheet,
  "104th Schutzen Regt HQ", "21st Panzer Div HQ", "1941-11", NA, NA, FALSE,
  "155th Artillery Regt HQ", "21st Panzer Div HQ", "1941-11", "I/75 Artillery Bn", "II/155 Artillery Bn", TRUE
)

same_month <- function(state, month) {
  date <- turn_date(state$clock$turn)
  sprintf("%d-%02d", as.integer(date$year), as.integer(date$month)) == month
}

#' @rdname assign_unit
#' @export
free_slots <- function(state, parent) {
  local_rulings(state)
  over <- unit_of(state, parent)
  held <- state$units$unit_id[state$units$assigned_to %in% over$unit_id & state$units$active]
  slots <- parent_slots(state, over, held)
  if (is.null(slots)) return(NULL)
  fill_slots(state, c(held, brigade_guns(state, over, held)), slots)$left
}

chart_formation <- function(unit) {
  if (!unit$headquarters || !unit$unit_id %in% order_of_battle$unit_id) return(NA_character_)
  name <- unit$name
  has <- \(pattern) str_detect(name, pattern)
  division <- unit$stacking >= 5
  switch(
    unit$nation,
    Commonwealth = case_when(
      division & has("Armored") ~ "armored division",
      division ~ "infantry division",
      has("Garrison|Selby") ~ NA,
      has("Support Group|7th Motor Bde") ~ "support group",
      has("Armored|Tank") ~ "armored brigade",
      has("18th Aus|1st Free French|Polish") ~ "infantry brigade (18th Australian, 1st Free French, Polish)",
      has("2nd Free French|1st Greek") ~ "Allied infantry brigade (2nd Free French, 1st Greek)",
      .default = "infantry brigade"
    ),
    Italian = case_when(
      is.na(unit$id_code) ~ NA,
      has("Ariete|Littorio") ~ "armored division",
      has("Libyan Tank Command") ~ "tank group (Libyan Tank Command)",
      has("Trieste|Trento") ~ "motorized infantry division",
      has("Libyan Infantry|Maletti|Folgore") ~ "Libyan or parachute infantry division",
      has("Div HQ") ~ "semi-motorized infantry division",
      has("Aresca|Trivioli") ~ "tank regiment (five battalions)",
      has("Corazzata") ~ "tank regiment",
      has("Bersaglieri") ~ "Bersaglieri infantry regiment",
      has("Camel") ~ "cavalry regiment",
      has("Saharan") ~ "Sahara detachment (infantry regiment)",
      has("RECAM") ~ "RECAM",
      .default = "infantry regiment"
    ),
    German = case_when(
      has("5th Light") ~ "5th Light Panzer Division",
      has("21st") ~ "21st Panzer Division",
      has("15th Panzer") ~ "15th Panzer Division",
      has("90th") ~ "90th Light Africa Division",
      has("164th") ~ "164th Light Africa Division",
      has("Panzer Reg") ~ "panzer regiment",
      has("15th Schutzen Bde") ~ "15th Infantry Brigade",
      has("Ramcke") ~ "Ramcke Brigade",
      has("288") ~ "288th Sonderverband Regiment",
      has("361st") ~ "361st Afrika Regiment (90th Light)",
      has("Art") ~ NA,
      .default = "infantry regiment"
    )
  )
}

chart_slots <- function(unit, turn = 1, formation = chart_formation(unit)) {
  last_turn <- c(`tank group (Libyan Tank Command)` = 26, `support group` = 91)[formation]
  if (is.na(formation) || turn > coalesce(last_turn, Inf)) return(NULL)
  formation_chart(c(Commonwealth = "allied", Italian = "italian", German = "german")[[unit$nation]], formation, turn) |>
    mutate(unit = str_remove(.data$unit, " \\(type I+V?\\)"),
           # note to chart 19.32
           count = .data$count + as.numeric(str_detect(!!unit$name, "Maletti") & .data$unit == "infantry regiment"))
}

slot_kinds <- function(state, unit) {
  type <- unit_types$type[unit_types$nation == unit$nation & unit_types$id_code %in% unit$id_code]
  type <- if (length(type) == 0) "" else type[1]
  has <- \(pattern) str_detect(unit$name, pattern)
  battalion <- unit$stacking >= 1
  machine_guns <- unit$nation != "German" && (has("MG|Machine") || unit$nation == "Italian" && unit$id_code %in% c("hh", "cc"))
  if (unit$headquarters || has("Articelere Regt")) {
    formation <- chart_formation(unit)
    return(c(
      str_remove(formation, " \\((18th|2nd Free).*"),
      if (is_motor_brigade(unit)) "support group",
      if (formation %in% "Bersaglieri infantry regiment") "infantry regiment",
      if (str_detect(coalesce(formation, ""), "288th|361st|^Sahara")) "infantry regiment",
      if (str_detect(coalesce(formation, ""), "^Allied")) "infantry brigade",
      if (has("Art") && !has("Command")) c("artillery group", "artillery regiment")
    ))
  }
  heavy_drop <- unit$nation == "German" && unit$id_code %in% "h"
  scorpions <- unit$category == "tank" && all(str_detect(strength_in(state, unit$unit_id)$model, "Scorpion"))
  kinds <- switch(
    unit$category,
    tank = c("tank battalion", if (scorpions) "engineer battalion"),
    infantry = c(
      if (machine_guns) if (battalion) "machinegun infantry battalion" else "motorized machinegun infantry company",
      if (!machine_guns && unit$stacking >= 2) "infantry regiment",
      if (!machine_guns && unit$stacking == 1 && !heavy_drop) "infantry battalion",
      if (has("Pioneer")) "engineer battalion",
      if (has("Bersaglieri") && battalion) "Bersaglieri infantry battalion",
      if (has("Bersaglieri") && unit$id_code %in% "n") "Bersaglieri motorcycle infantry battalion",
      if (heavy_drop) "heavy weapons parachute infantry battalion",
      # its sheet: the Central India Horse is assigned to the 4th Indian Division before it is trained as reconnaissance
      if (unit$unit_id %in% sheet_unit("Central India Horse")) "armored reconnaissance unit"
    ),
    artillery = c(if (battalion) "artillery unit", if (has("Regt")) "artillery regiment", if (battalion || type == "artillery battalion") "artillery battalion"),
    `anti-tank` = c(
      "anti-tank unit",
      if (battalion) c("anti-tank regiment", if (!has("SP ")) "anti-tank battalion", "tank destroyer battalion") else "anti-tank company"
    ),
    `anti-air` = c("anti-air unit", if (str_detect(type, "heavy")) "heavy anti-air unit" else c("light anti-air unit", if (battalion) "light anti-air regiment")),
    recce = c(
      "armored car unit", "armored reconnaissance unit", "armored reconnaissance battalion",
      if (has("Camel")) "cavalry battalion" else if (battalion) "armored car battalion",
      if (has("Bersaglieri")) "Bersaglieri motorcycle reconnaissance company"
    ),
    engineer = if (battalion) "engineer battalion" else "engineer company"
  )
  c(kinds, if (unit$category != "tank" && unit$stacking <= 1) "any unit")
}

fill_slots <- function(state, ids, slots) {
  parts <- c(`artillery regiment` = "artillery battalion", `artillery group` = "artillery unit", `anti-tank battalion` = "anti-tank company")
  shared <- which(slots$unit %in% names(parts))
  kinds <- map(ids, \(id) slot_kinds(state, unit_of(state, id)))
  split <- unname(as.list(expand.grid(rep(list(c(FALSE, TRUE)), length(shared)))))
  tries <- map(seq_len(2^length(shared)), \(i) {
    broken <- shared[map_lgl(split, \(x) x[i])]
    table <- slots
    table$unit[broken] <- parts[slots$unit[broken]]
    table$count[broken] <- 3 * slots$count[broken]
    c(match_slots(kinds, table), list(table = table, broken = broken))
  })
  best <- tries[[which.max(map_dbl(tries, \(x) length(x$placed)))]]
  used <- tabulate(best$placed_in, nrow(slots))
  used[best$broken] <- ceiling(used[best$broken] / 3)
  list(placed = ids[best$placed], left = filter(mutate(slots, count = .data$count - .env$used), .data$count > 0))
}

match_slots <- function(kinds, slots) {
  place <- rep(seq_len(nrow(slots)), slots$count)
  accepts <- str_split(slots$unit, " / ")
  open <- map(kinds, \(k) which(map_lgl(accepts, \(a) any(k %in% a))[place]))
  holder <- integer(length(place))
  seat <- function(i, seen) {
    for (p in setdiff(open[[i]], seen$places)) {
      seen$places <- c(seen$places, p)
      if (holder[p] == 0 || seat(holder[p], seen)) {
        holder[p] <<- i
        return(TRUE)
      }
    }
    FALSE
  }
  for (i in seq_along(kinds)) seat(i, new.env())
  list(placed = holder[holder > 0], placed_in = place[holder > 0])
}

is_battle_group <- function(state, id) get_mark(state, id, "battle group") > 0

battle_group_fits <- function(state, rows, nation, group = NA) {
  battalion <- rows$stacking >= 1
  others <- state$units$unit_id[state$units$active & state$units$nation == nation & !state$units$unit_id %in% group]
  others <- others[is_battle_group(state, others)]
  guns <- sum(battalion & rows$category == "artillery")
  italians <- if (nation == "German") sum(rows$nation == "Italian") + sum(state$units$attached_to %in% others & state$units$nation == "Italian" & state$units$active) else 0
  battle_group_ok(nation, sum(battalion & rows$category == "tank"), sum(battalion & rows$category == "infantry"),
                  sum(battalion & !rows$category %in% c("tank", "infantry")), sum(!battalion), length(others)) &&
    (nation != "German" || guns <= 2) && italians <= 3
}

disband_battle_group <- function(state, group) {
  head <- unit_of(state, group)
  members <- state$units$attached_to %in% head$unit_id & state$units$active
  if (!is_battle_group(state, head$unit_id) || any(state$units$nation[members] == head$nation)) return(state)
  guns <- filter(strength_in(state, head$unit_id), .data$toe > 0)
  state$strength <- filter(state$strength, .data$unit_id != head$unit_id)
  state <- set_units(state, state$units$unit_id[members], attached_to = NA_integer_)
  if (nrow(guns) > 0) {
    state <- add_custom_unit(state, paste(head$name, "guns"), head$nation, head$hex, select(guns, -"unit_id"), category = "replacement", stacking = 0)
    state <- set_units(state, tail(state$units$unit_id, 1), training = training_stages("gun"))
  }
  trucks_stand_alone(state, head$unit_id) |>
    leave_play(head$unit_id) |>
    note("19.71", head$name, " is disbanded")
}

#' @rdname assign_unit
#' @export
form_battle_group <- function(state, units, name = "Kampfgruppe") {
  local_rulings(state)
  ids <- ids_in_play(state, units)
  rows <- state$units[match(ids, state$units$unit_id), ]
  require_step(state, "reorganization", "axis")
  one <- all(rows$side == "axis") && length(unique(rows$hex)) == 1
  require_rule(one, "19.71", "A battle group is formed from Axis units in one hex.")
  nation <- if (any(rows$nation == "German")) "German" else "Italian"
  require_rule(all(is.na(rows$attached_to)) && all(rows$active), "19.71", "The units must be on the map and not attached.")
  require_rule(battle_group_fits(state, rows, nation), if (nation == "German") "19.72" else "19.73", "The units exceed the limits of a battle group.")
  state <- add_custom_unit(state, name, nation, rows$hex[1], category = "headquarters", stacking = min(2, sum(rows$stacking)))
  head <- tail(state$units$unit_id, 1)
  require_rule(stack_ok(state, rows$hex[1]), "19.71", "The battle group must keep to the stacking limit.")
  state |>
    spend_cp(ids, 2) |>
    spend_cp(head, 2 * length(ids)) |>
    set_units(ids, attached_to = head) |>
    set_mark(head, "battle group", 1, "game") |>
    note("19.71", name, " is formed from ", paste(rows$name, collapse = ", "))
}

infantry_headquarters <- function(state, unit) {
  if (unit$side != "axis" || !unit$headquarters || unit$stacking >= 5) return(FALSE)
  below <- filter(state$units, .data$attached_to %in% unit$unit_id, .data$active)
  if (!unit$unit_id %in% order_of_battle$unit_id) {
    return(unit$nation == "German" && is_battle_group(state, unit$unit_id) || any(below$category == "infantry" & below$stacking >= 1))
  }
  if (unit$nation == "Italian") return(!is.na(unit$id_code) && !str_detect(unit$name, "Corazzata|Aresca|Trivioli|Camel|RECAM|Div HQ"))
  type <- unit_types[unit_types$nation == "German" & unit_types$id_code %in% unit$id_code, ]
  any(map_lgl(type$hq_at_augmentation, isTRUE)) && !str_detect(unit$name, "Art")
}

axis_anti_tank_strength <- function(state) {
  units <- filter(state$units, .data$active, .data$side == "axis", .data$category == "anti-tank", .data$max_toe > 0, !is.na(.data$hex))
  if (nrow(units) == 0) return(1)
  min(map_dbl(units$unit_id, \(id) sum(strength_in(state, id)$toe)) / units$max_toe)
}

parent_regiments_full <- function(state, unit) {
  over <- unit$assigned_to
  while (!is.na(over)) {
    guns <- filter(state$units, .data$active, .data$assigned_to %in% over, .data$category == "anti-tank", .data$stacking >= 1)
    if (any(map_dbl(guns$unit_id, \(id) sum(strength_in(state, id)$toe)) < guns$max_toe)) return(FALSE)
    at <- match(over, state$units$unit_id)
    over <- if (is.na(at)) order_of_battle$unit_id[match(order_of_battle$parent[match(over, order_of_battle$unit_id)], order_of_battle$name)]
    else state$units$assigned_to[at]
  }
  TRUE
}

#' @rdname assign_unit
#' @export
rebuild_headquarters <- function(state, headquarters, replacement) {
  local_rulings(state)
  me <- unit_of(state, headquarters)
  from <- unit_in_play(state, replacement)
  require_step(state, "reorganization", me$side)
  away <- get_mark(state, me$unit_id, "sent away") + get_mark(state, me$unit_id, "withdrawn in game-turn")
  require_rule(me$headquarters && !me$active && away == 0, "19.63", paste(me$name, "is not an eliminated headquarters."))
  source <- strength_in(state, from$unit_id)
  require_rule(from$category == "replacement" && from$nation == me$nation && source$class[1] == "infantry", "19.63", "A headquarters takes infantry replacement points of its own nation.")
  require_rule(from$training >= training_stages("infantry"), "20.43", "The points are not trained.")
  parts <- pick_rows(state$units, which(state$units$assigned_to %in% me$unit_id))
  left <- sum(parts$active & (is.na(parts$attached_to) | parts$attached_to == me$unit_id))
  require_rule(nrow(parts) > 0 && revive_headquarters(left, nrow(parts), source$toe[1]), "19.63",
               paste(me$name, "needs two infantry points, and half of its units in play and not attached to others."))
  state$strength$toe[state$strength$unit_id == me$unit_id] <- 0
  state |>
    set_units(me$unit_id, active = TRUE, hex = from$hex, attached_to = NA_integer_, light = 0, medium = 0, heavy = 0, cohesion = 0) |>
    lose_toe(from$unit_id, 2) |>
    note("19.63", me$name, " is revived in ", from$hex, " with two infantry points")
}

#' @rdname assign_unit
#' @export
augment_anti_tank <- function(state, unit, replacement, points = 3) {
  local_rulings(state)
  me <- unit_of(state, unit)
  from <- unit_in_play(state, replacement)
  require_step(state, "reorganization")
  require_rule(me$active, "19.62", paste(me$name, "was eliminated."))
  require_rule(me$hex == from$hex, "20.41", "The points must be in the hex of the unit.")
  source <- strength_in(state, from$unit_id)
  case <- if (me$headquarters) "19.86" else "19.93"
  require_rule(from$category == "replacement" && source$class[1] == "anti-tank", case, "Only anti-tank replacement points are added.")
  require_rule(from$training >= training_stages("gun"), if (me$headquarters) "19.84" else "19.95", "The points are not trained.")
  require_rule(points <= source$toe[1], "20.41", "There are not that many points.")
  guns <- filter(strength_in(state, me$unit_id), .data$class == "anti-tank", .data$toe > 0)
  held <- sum(guns$toe)
  if (me$headquarters) {
    require_rule(state$clock$turn >= 75, "19.8", "The Axis forms ad hoc anti-tank batteries from game-turn 75.")
    require_rule(infantry_headquarters(state, me), "19.81", paste(me$name, "is not an Axis brigade headquarters of infantry."))
    share <- axis_anti_tank_strength(state)
    require_rule(share >= 0.67, "19.82", "An Axis anti-tank unit is below 67% of its strength.")
    require_rule(from$nation == me$nation, "19.86", "Captured guns are not added.")
    fits <- anti_tank_battery_ok(points, TRUE, held, share, held == 0 || guns$model[1] == source$model[1])
    require_rule(fits, if (held == 0) "19.83" else "19.86", paste(me$name, "may not take", points, source$model[1], "points."))
  } else {
    type <- unit_types[unit_types$nation == me$nation & unit_types$id_code %in% me$id_code, ]
    infantry <- me$side == "commonwealth" && me$category == "infantry" && me$stacking >= 1 && nrow(type) == 1
    require_rule(infantry && infantry_anti_tank_ok(0, 0, type$cpa, type$historically_motorized, type$close_assault_attack, type$close_assault_defense),
                 "19.92", paste(me$name, "is not a Commonwealth infantry battalion rated 1/2 or 2/2 with an allowance of 10."))
    require_rule(state$clock$turn >= 75, "19.91", "Infantry battalions take anti-tank points from game-turn 75.")
    require_rule(parent_regiments_full(state, me), "19.96", "An anti-tank regiment of its parents is below its maximum strength.")
    require_rule(held + points <= infantry_anti_tank_limit(type$historically_motorized, state$clock$turn), "19.94", paste(me$name, "has no room for", points, "points."))
  }
  row <- which(state$strength$unit_id == me$unit_id & state$strength$model == source$model[1])
  if (length(row) > 0) state$strength$toe[row[1]] <- state$strength$toe[row[1]] + points
  else state$strength <- bind_rows(state$strength, mutate(source[1, ], unit_id = me$unit_id, toe = points))
  over <- me$assigned_to[me$assigned_to %in% state$units$unit_id]
  state |>
    set_mark(me$unit_id, "non-combat headquarters", 0, "game") |>
    spend_cp(c(me$unit_id, over), rebuild_cp(points)) |>
    lose_toe(from$unit_id, points) |>
    note(if (me$headquarters) "19.83" else "19.93", me$name, " takes ", points, " ", source$model[1], " points")
}
