# Notes under the unit sheets that no numbered case repeats. The unit numbers are those of order_of_battle.

french_guns <- c("149mm (Fr.)", "155mm Rimailho (Fr.)")

# 24.79 (addendum): at most one flying boat facility and one other in a hex; a landing strip becomes an airfield and an
# alighting area a basin at the full cost.
facility_upgrades <- c(`landing strip` = "airfield", `alighting area` = "flying boat basin")

require_facility_site <- function(state, project, hex) {
  if (!project %in% air_facilities) return(invisible(state))
  water <- c("flying boat basin", "alighting area")
  same <- if (project %in% water) water else setdiff(air_facilities, water)
  there <- c(state$works$kind[state$works$hex == hex & (state$works$level > 0 | state$works$kind == "airfield")], state$projects$project[state$projects$hex == hex])
  there <- setdiff(intersect(there, same), names(facility_upgrades)[facility_upgrades == project])
  require_rule(length(there) == 0, "24.79", paste("There is a", there[1], "in", hex, "already."))
  invisible(state)
}


sheet_unit <- function(name) order_of_battle$unit_id[match(name, order_of_battle$name)]

is_matruh <- function(unit) unit$unit_id %in% sheet_unit("Matruh Garrison HQ")

is_selby <- function(unit) is_matruh(unit) & unit$name %in% "Selby Force"

# Sheet of Selby Force: the garrison headquarters of Mersa Matruh becomes the Selby Force in the second stage of
# game-turn 12 and is disbanded in the organization phase of the third stage of game-turn 21.
selby_force <- function(state, disband = FALSE) {
  me <- pick_rows(state$units, which(state$units$active & is_matruh(state$units)))
  if (nrow(me) == 0) return(state)
  if (stage_index(state) >= stage_number(12, 2) && !is_selby(me)) {
    state <- set_units(state, me$unit_id, name = "Selby Force", garrison = NA_character_) |>
      note("19.24", "the garrison headquarters of Mersa Matruh becomes the Selby Force")
  }
  if (!disband || stage_index(state) < stage_number(21, 3)) return(state)
  set_units(state, state$units$unit_id[state$units$attached_to %in% me$unit_id], attached_to = NA_integer_) |>
    trucks_stand_alone(me$unit_id) |>
    leave_play(me$unit_id) |>
    note("19.71", "the Selby Force is disbanded")
}

require_garrison_freed <- function(state, me) {
  held <- is_matruh(me) && !is_selby(me) && get_mark(state, me$unit_id, "assaulted garrison") == 0
  require_rule(!held, "19.0", paste(me$name, "does not move before it is assaulted or becomes the Selby Force."))
}

note_garrison_assaulted <- function(state, defenders) {
  held <- defenders$unit_id[is_matruh(defenders) & !is_selby(defenders)]
  if (length(held) == 0) state else set_mark(state, held, "assaulted garrison", 1, "game")
}

# Sheet of the 2nd Armored Division: back from Greece the 1st Armored Brigade is a training unit until game-turn 72.
is_training_brigade <- function(state, unit) {
  unit$unit_id %in% sheet_unit("1st Armored Bde HQ") && between(stage_index(state), stage_number(31, 1), stage_number(72, 1) - 1)
}

# Sheet of the 1st Free French Brigade: it attaches nothing while it has a unit more than chart 19.3 allows.
over_organization <- function(state, over) {
  if (!over$unit_id %in% sheet_unit("1st Free French Bde HQ")) return(FALSE)
  held <- state$units$unit_id[state$units$assigned_to %in% over$unit_id & state$units$active]
  length(held) > sum(chart_slots(over, state$clock$turn)$count)
}

# Sheet of the 15th Panzer Division: at most six infantry-type battalions under the 15th Schutzen Brigade, three of them directly.
brigade_battalions_ok <- function(state, me, over) {
  brigade <- sheet_unit("15th Schutzen Bde HQ")
  if (!me$category %in% "infantry" && !me$headquarters) return(TRUE)
  if (!over$unit_id %in% with_attached(state, brigade)) return(TRUE)
  battalions <- function(ids) {
    rows <- state$units[match(ids, state$units$unit_id), ]
    sum(rows$category == "infantry" & rows$stacking >= 1)
  }
  under <- battalions(setdiff(with_attached(state, brigade), with_attached(state, me$unit_id))) + battalions(with_attached(state, me$unit_id))
  direct <- battalions(state$units$unit_id[state$units$attached_to %in% brigade & state$units$active]) + battalions(me$unit_id) * (over$unit_id == brigade)
  under <= 6 && direct <= 3
}

# Sheet of the German artillery without a division: three units are assigned to an Afrika regiment, five are under ArKo 104.
artillery_command <- function(unit) {
  case_when(
    unit$nation != "German" ~ NA_real_,
    str_detect(unit$name, "Afrika Arty Regt HQ") ~ 3,
    unit$unit_id %in% sheet_unit("Artillery Command 104 HQ") ~ 5
  )
}

# Sheet of the unassigned Blackshirts: while it is first attached the 7th Legion may take two infantry battalions more and the 9th one.
legion_battalions <- function(state, over, me) {
  extra <- c("7th CCNN Legion HQ" = 2, "9th CCNN Legion HQ" = 1)[over$name] %|NA|% 0
  if (extra == 0 || !me$category %in% "infantry" || me$stacking < 1 || get_mark(state, over$unit_id, "first attachment over") > 0) return(0)
  if (is.na(over$attached_to)) 0 else extra
}

# Sheet of the 4th Indian Division: the Central India Horse is motorized infantry (l) until it is trained.
untrained_horse <- function(state, ids) {
  id <- sheet_unit("Central India Horse")
  row <- match(id, state$units$unit_id)
  if (!id %in% ids || state$units$morale[row] >= state$units$basic_morale[row]) return(state)
  horse <- strength_of("l", 6, "Commonwealth", state$clock$turn) |> mutate(unit_id = .env$id, .before = 1)
  state$strength <- bind_rows(filter(state$strength, .data$unit_id != .env$id), horse)
  set_units(state, id, category = "infantry", id_code = "l", max_toe = 6)
}

convert_horse <- function(state, id) {
  me <- unit_of(state, id)
  if (id != sheet_unit("Central India Horse") || me$id_code != "l" || me$morale < me$basic_morale) return(state)
  toe <- sum(strength_in(state, id)$toe)
  recce <- unit_strength(id, state$clock$turn) |> mutate(toe = .env$toe)
  state$strength <- bind_rows(filter(state$strength, .data$unit_id != .env$id), recce)
  type <- unit_types[unit_types$nation == "Commonwealth" & unit_types$id_code %in% "ll", ]
  set_units(state, id, category = "recce", id_code = "ll", max_toe = type$max_toe) |>
    note("17.34", me$name, " is trained and becomes a reconnaissance battalion")
}

# Sheets of the Tobruk, Bardia and Derna garrisons: no artillery point joins the coastal guns, and one anti-air point a stage at most.
is_coastal_group <- function(unit) is_emplaced(unit) | unit$nation == "Italian" & unit$name == "Tobruk Light AA Bn"

coastal_points_left <- function(state, me, class) {
  if (!is_coastal_group(me)) return(Inf)
  if (class %in% "anti-air") 1 - get_mark(state, me$unit_id, "anti-air points added") else 0
}

fixed_guns <- function(state, table) {
  rows <- match(table$unit_id, state$units$unit_id)
  table$class %in% "artillery" & is_emplaced(state$units)[rows]
}

#' Refits in Cairo
#'
#' Two notes under the Commonwealth unit sheets let a unit change its guns in
#' Cairo. The 102nd Anti-tank Regiment spends two game-turns there with trained
#' points of the SP 6-pounder (Deacon) and then takes them for as many of its own
#' anti-tank points, which become trained replacement points; it may do so as often
#' as wished. One regiment of the Royal Horse Artillery that is assigned to an
#' armored division, once in the game, spends four game-turns there and then
#' exchanges its 25-pounders for up to six SP 25-pounders (Bishop), as many as it
#' had when the refit began. They are not taken from the production. The 11th
#' Royal Horse Artillery finishes in the third stage of game-turn 92 at the
#' earliest, any other regiment in the third stage of game-turn 94.
#'
#' `begin_refit()` and `finish_refit()` are called in the reorganization step. A
#' refit ends without result when the regiment, or the Deacon points, leave Cairo.
#'
#' @param state A game.
#' @param unit Unit number or name of the regiment.
#' @param replacement Unit number or name of the Deacon points, for the 102nd only.
#'
#' @returns A game.
#' @family reinforcements
#' @export
#' @examples
#' regiment <- order_of_battle$unit_id[order_of_battle$name == "102nd Anti-tank Regt"]
#' game <- game_new(example_map(), turn = 88, strict = FALSE) |>
#'   add_units(regiment, "Cairo") |>
#'   add_custom_unit("Deacons", "Commonwealth", "Cairo",
#'                   strength_of("SP 6-pounder (Deacon)", 4),
#'                   category = "replacement", stacking = 0) |>
#'   edit_unit("Deacons", training = 1) |>
#'   begin_refit("102nd Anti-tank Regt", "Deacons")
#' game$clock$turn <- 90
#' game <- finish_refit(game, "102nd Anti-tank Regt")
#' game$strength[, c("unit_id", "model", "toe")]
#' tail(game_log(game), 1)
begin_refit <- function(state, unit, replacement = NULL) {
  local_rulings(state)
  me <- unit_of(state, unit)
  require_step(state, "reorganization", me$side)
  deacons <- me$unit_id == sheet_unit("102nd Anti-tank Regt")
  require_rule(deacons || is_horse_artillery(state, me), "4.45", paste(me$name, "is neither the 102nd Anti-tank Regiment nor horse artillery assigned to an armored division."))
  require_rule(me$active && in_cairo(me$hex), "4.45", paste(me$name, "refits in Cairo."))
  if (deacons) {
    require_rule(!is.null(replacement), "4.45", "The refit needs trained points of the SP 6-pounder.")
    from <- unit_of(state, replacement)
    table <- strength_in(state, from$unit_id)
    trained <- from$category == "replacement" && from$training >= training_stages("gun") && all(table$model == "SP 6-pounder (Deacon)") && sum(table$toe) > 0
    require_rule(trained && in_cairo(from$hex), "4.45", paste(from$name, "are no trained SP 6-pounder points in Cairo."))
    state <- set_mark(state, from$unit_id, "refit since", stage_index(state), "game") |> set_mark(me$unit_id, "refit with", from$unit_id, "game")
  } else {
    require_rule(get_mark(state, "commonwealth", "Bishops given") == 0, "4.45", "One regiment is refitted with SP 25-pounders in a game.")
    own <- strength_in(state, me$unit_id)
    guns <- sum(own$toe[own$model == "25-pounder Gun"])
    require_rule(guns > 0, "4.45", paste(me$name, "has no 25-pounders."))
    state <- set_mark(state, me$unit_id, "refit guns", guns, "game")
  }
  set_mark(state, me$unit_id, "refit since", stage_index(state), "game") |>
    note("4.45", me$name, " begins its refit in Cairo")
}

#' @rdname begin_refit
#' @export
finish_refit <- function(state, unit) {
  local_rulings(state)
  me <- unit_of(state, unit)
  require_step(state, "reorganization", me$side)
  state <- drop_refits(state)
  since <- get_mark(state, me$unit_id, "refit since")
  require_rule(since > 0, "4.45", paste(me$name, "is not being refitted."))
  own <- strength_in(state, me$unit_id)
  if (me$unit_id == sheet_unit("102nd Anti-tank Regt")) {
    require_rule(stage_index(state) - since >= 6, "4.45", "The refit takes two game-turns.")
    from <- unit_of(state, get_mark(state, me$unit_id, "refit with"))
    require_rule(get_mark(state, from$unit_id, "refit since") > 0, "4.45", paste(from$name, "did not stay in Cairo."))
    table <- strength_in(state, from$unit_id)
    old <- which(own$model != "SP 6-pounder (Deacon)" & own$toe > 0)
    count <- min(sum(table$toe), sum(own$toe[old]))
    lost <- numeric(nrow(own))
    for (i in old) lost[i] <- min(own$toe[i], count - sum(lost))
    state <- lose_toe(state, from$unit_id, count) |> swap_guns(me, own, lost, mutate(table[1, ], toe = .env$count))
    for (i in which(lost > 0)) {
      state <- add_custom_unit(state, paste("Commonwealth", own$model[i], "points", nrow(state$units) + 1), "Commonwealth", me$hex,
                               mutate(select(own[i, ], -"unit_id"), toe = .env$lost[i]), "replacement", 0, basic_morale = -3)
      state <- set_units(state, tail(state$units$unit_id, 1), training = training_stages("gun"))
    }
    state <- set_mark(state, from$unit_id, "refit since", 0, "game")
  } else {
    first <- if (str_detect(me$name, "^11th")) stage_number(92, 3) else stage_number(94, 3)
    require_rule(stage_index(state) - since >= 12, "4.45", "The refit takes four game-turns.")
    require_rule(stage_index(state) >= first, "4.45", paste(me$name, "does not finish its refit before game-turn", (first - 1) %/% 3 + 1, "stage 3."))
    require_rule(get_mark(state, "commonwealth", "Bishops given") == 0, "4.45", "One regiment is refitted with SP 25-pounders in a game.")
    count <- min(6, get_mark(state, me$unit_id, "refit guns"))
    state <- swap_guns(state, me, own, if_else(own$model == "25-pounder Gun", own$toe, 0), strength_of("SP 25-pounder Gun (Bishop)", count, "Commonwealth", state$clock$turn)) |>
      set_mark("commonwealth", "Bishops given", 1, "game")
  }
  set_mark(state, me$unit_id, "refit since", 0, "game") |>
    note("4.45", me$name, " is refitted with ", count, " points")
}

swap_guns <- function(state, me, own, lost, new) {
  state$strength <- state$strength[state$strength$unit_id != me$unit_id, ]
  kept <- mutate(own, toe = .data$toe - .env$lost) |> filter(.data$toe > 0)
  same <- match(new$model, kept$model)
  if (is.na(same)) kept <- bind_rows(kept, mutate(new, unit_id = me$unit_id)) else kept$toe[same] <- kept$toe[same] + new$toe
  state$strength <- bind_rows(state$strength, kept)
  state
}

in_cairo <- function(hex) hex %in% c("Cairo", hexes_of("Cairo"))

is_horse_artillery <- function(state, me) {
  if (me$category != "artillery" || !str_detect(me$name, "R(oya|y)l Horse Arty")) return(FALSE)
  home <- me$assigned_to
  while (!is.na(home) && home %in% state$units$unit_id) {
    over <- unit_of(state, home)
    if (over$stacking >= 5) return(str_detect(over$name, "Armored"))
    home <- over$assigned_to
  }
  FALSE
}

# A refit lasts while the regiment and its points stay in Cairo.
drop_refits <- function(state) {
  marked <- state$marks$mark == "refit since" & state$marks$value > 0
  if (!any(marked)) return(state)
  ids <- as.integer(state$marks$subject[marked])
  rows <- match(ids, state$units$unit_id)
  gone <- ids[!(state$units$active[rows] & in_cairo(state$units$hex[rows]))]
  if (length(gone) == 0) return(state)
  set_mark(state, gone, "refit since", 0, "game") |>
    note("4.45", paste(state$units$name[match(gone, state$units$unit_id)], collapse = ", "), " left Cairo and the refit ends")
}
