#' Victory
#'
#' `holds()` tells whether a side holds a place: an active combat unit with a close
#' assault rating outside parentheses and at least one strength point stands in one
#' of its hexes, or in all of them (60.82, 64.73). The points of 62.8 also go to a
#' unit of less than one strength point. `victory_table()` gives
#' the victory point table of a scenario (60.82, 62.8, 63.92, 64.73),
#' `victory_points()` scores it for both sides and `victory()` gives the result of
#' the scenario of the game (60.81, 60.82, 61.8, 62.8, 63.91, 63.92, 64.7, 64.71,
#' 64.72, 64.73, 64.76).
#'
#' The supply conditions of the victory cases are checked against the supplies in
#' the hex when the logistics game is played: stores for the turns named,
#' ammunition for the shots named, each gun at the rate of its class, fuel for 20
#' capability points under 64.73, and water for a month under 62.8 and for a week
#' under 64.73. The unit that holds the place needs them (62.8, 64.73); at El Alamein
#' every combat unit in the place does (63.92). A line of supply back to a base (60.81, 60.82,
#' 64.71, 64.72) depends on the roads of the printed maps; `supply_line()` traces
#' its first leg, from a hex to a dump of the side within a number of truck
#' movement points over the map of the game. In the campaign that dump must itself
#' have an open way, of any length, to Tobruk while no enemy holds it or to Nofilia,
#' where the road to Tripoli leaves the map (64.71, 64.72). The Halfaya Pass of 60.81 is the
#' hex the case names, C3922. Without a Commonwealth or Italian
#' condition met, 60.81 gives no winner; who wins 61.8 with Tobruk alone is ruling
#' F70. `track_capitals()` is called at the end of a game-turn in the campaign and
#' counts the turns in a row at whose end the Axis holds every hex of Alexandria
#' and Cairo, which wins outright after one full game-turn (64.71); with the
#' logistics game each of those hexes then needs a dump within 90 truck movement
#' points.
#'
#' @param state A game started with [scenario_game()].
#' @param place Name of a place in [locations] or the scenarios, or a hex.
#' @param side Side.
#' @param all_hexes Whether every hex of the place must be held.
#' @param name Name of a scenario.
#' @param in_supply Named logical vector by place; places left out count as supplied.
#' @param unused_replacements Points of 64.74 for the Axis and the Commonwealth, or
#'   `NULL` to count what the production charts still hold.
#' @param withdrawal_points Points of 64.75 for the Commonwealth; `NULL` counts them from
#'   the battalions that [withdraw_unit()] took out by choice and [return_unit()]
#'   brought back.
#' @param axis_supply_line Whether any Axis combat unit can trace a line of supply
#'   (60.82, 64.72). `NULL` works it out as far as the game holds it: no Axis
#'   combat unit on the map or in Tripoli is no line, and in a campaign with the
#'   logistics game a unit needs a dump within 60 truck movement points that Tobruk
#'   or Tripoli can supply.
#' @param hex Hex to trace from.
#' @param max_mp Truck movement points allowed.
#' @param dumps Hexes of the dumps that count; `NULL` for every dump of the side.
#'
#' @returns `holds()` and `supply_line()` a logical, `victory_table()` and
#'   `victory_points()` a tibble, `victory()` a list with `winner`, `level` and
#'   `points`, `track_capitals()` a game.
#' @family game state
#' @export
#' @examples
#' victory_table("Operation Crusader")
#' \donttest{
#' # scenario_game() takes more than five seconds
#' game <- scenario_game("The Italian Campaign")
#' victory_points(game)
#' victory(game)$winner
#' holds(game, "Tobruk", "axis")
#' holds(game, "Tobruk", "commonwealth")
#' }
#' # The first leg of a line of supply, from a hex to a dump of the side
#' small <- game_new(example_map(), strict = FALSE) |>
#'   add_dump("C2004", "axis", stores = 10)
#' supply_line(small, "C2002", "axis")
#' supply_line(small, "C2002", "axis", max_mp = 0.5)
#' # Every hex of Alexandria and Cairo held at the end of two game-turns
#' cities <- unlist(locations$hex[locations$place %in% c("Alexandria", "Cairo")])
#' taken <- game_new(example_map(), turn = 40, strict = FALSE)
#' for (hex in cities) {
#'   taken <- add_custom_unit(taken, paste("Bn", hex), "German", hex, strength_of("Pz III H", 5))
#' }
#' taken <- track_capitals(taken) |> track_capitals()
#' game_log(taken)[, c("case", "text")]
holds <- function(state, place = "Tobruk", side = "axis", all_hexes = FALSE) {
  local_rulings(state)
  garrisoned(state, place, side, all_hexes)
}

garrisoned <- function(state, place, side, all_hexes = FALSE, least = 1) {
  hexes <- place_hexes(place)
  if (length(hexes) == 0) return(FALSE)
  held <- map_lgl(hexes, \(hex) has_unit(state, hex, side, least))
  if (all_hexes) all(held) else any(held)
}

has_unit <- function(state, hex, side = "axis", least = 1) {
  units <- filter(state$units, .data$active, .data$side == .env$side, .data$hex == .env$hex, !.data$category %in% non_combat)
  if (nrow(units) == 0) return(FALSE)
  table <- filter(strength_in(state, units$unit_id), .data$toe > 0, .data$toe >= least)
  any(coalesce(table$close_assault_defense, 0) > 0 & !table$close_assault_defense_paren %in% TRUE)
}

place_hexes <- function(place) hexes_of(place)

place_supplied <- function(state, place, side, turns = 1, shots = 1, fuel_cp = 20, water_weeks = 0, every = FALSE) {
  if (!state$options$logistics) return(TRUE)
  # 63.92 asks the supplies of every combat unit in the place, 62.8 and 64.73 only of the unit that holds it
  every_hex <- str_detect(place, "both hexes")
  fed <- \(hex) {
    units <- filter(state$units, .data$active, .data$side == .env$side, .data$hex == .env$hex, !.data$category %in% non_combat)
    if (nrow(units) == 0) return(every && !every_hex)
    if (every) return(unit_supplied(state, units, hex, side, turns, shots, fuel_cp, water_weeks))
    any(map_lgl(seq_len(nrow(units)), \(i) unit_supplied(state, units[i, ], hex, side, turns, shots, fuel_cp, water_weeks)))
  }
  supplied <- map_lgl(place_hexes(place), fed)
  if (every || every_hex) all(supplied) else any(supplied)
}

unit_supplied <- function(state, units, hex, side, turns, shots, fuel_cp, water_weeks) {
  table <- strength_in(state, units$unit_id)
  have <- stock(state, hex, side)
  shot <- case_when(coalesce(table$barrage, 0) > 0 ~ ammunition_use(table$toe, "barrage"),
                    coalesce(table$anti_armor, 0) > 0 & !table$anti_armor_paren %in% TRUE ~ ammunition_use(table$toe, "anti-armor"),
                    .default = ammunition_use(table$toe, "assault", table$class))
  thirst <- 3 * water_weeks * water_use(sum(units$category == "infantry"), sum(table$toe[table$fuel_rate > 0]))
  have$stores >= sum(stores_use(table$toe)) * turns && have$ammunition >= sum(shot) * shots &&
    have$fuel >= fuel_use(table, fuel_cp, sum(units$light + units$medium + units$heavy)) && have$water >= thirst
}

#' @rdname holds
#' @export
victory_table <- function(name = "The Italian Campaign") {
  listed <- scenario_list()
  group <- scenarios[[listed$group[match(name, listed$name)]]]
  table <- group$victory_points
  empty <- tibble(case = character(), place = character(), hexes = list(), axis = numeric(), commonwealth = numeric())
  if (is.null(table) || !listed$victory[match(name, listed$name)] %in% c(table$case, "64.7")) return(empty)
  sides <- unlist(table$columns)
  places <- setdiff(names(table), c("case", "columns"))
  value <- function(place, side) {
    column <- match(side, if_else(sides == "italian", "axis", sides))
    if (is.na(column)) 0 else as.numeric(table[[place]][[column]])
  }
  tibble(case = table$case, place = places, hexes = map(places, place_hexes), axis = map_dbl(places, \(p) value(p, "axis")),
         commonwealth = map_dbl(places, \(p) value(p, "commonwealth")))
}

#' @rdname holds
#' @export
victory_points <- function(state, in_supply = NULL) {
  local_rulings(state)
  table <- victory_table(state$options$scenario)
  if (nrow(table) == 0) return(tibble(place = character(), side = character(), points = numeric(), held = logical(), known = logical()))
  needs <- switch(table$case[1], `62.8` = c(4, 3, 0, 4), `63.92` = c(1, 2, 20, 0), `64.73` = c(1, 3, 20, 1), c(0, 0, 0, 0))
  least <- if (table$case[1] == "62.8") 0 else 1
  map(seq_len(nrow(table)), \(i) {
    place <- table$place[i]
    known <- length(table$hexes[[i]]) > 0
    whole <- str_detect(place, "both hexes")
    map(c("axis", "commonwealth"), \(side) {
      held <- known && garrisoned(state, place, side, whole, least) && !isFALSE(unname(in_supply[place])) &&
        (all(needs == 0) || place_supplied(state, place, side, needs[1], needs[2], needs[3], needs[4], table$case[1] == "63.92"))
      tibble(place = place, side = side, points = table[[side]][i], held = held, known = known)
    }) |> list_rbind()
  }) |>
    list_rbind()
}

#' @rdname holds
#' @export
supply_line <- function(state, hex = "C2002", side = "axis", max_mp = 60, dumps = NULL) {
  local_rulings(state)
  hex <- hex_id(hex)
  dumps <- dumps %||% dump_hexes(state, side)
  if (hex %in% dumps) return(TRUE)
  dumps <- intersect(dumps, state$map$hexes$hex)
  if (!hex %in% state$map$hexes$hex || length(dumps) == 0) return(FALSE)
  foes <- unique(filter(state$units, .data$active, .data$side != .env$side)$hex)
  reach <- reachable_hexes(state$map, hex, max_mp, foes, enemy_controlled(state, side), "truck", state$weather, minefields_for(state, side), cpa = 30)
  any(dumps %in% reach$hex)
}

dump_hexes <- function(state, side = "axis") {
  unique(state$supplies$hex[state$supplies$side == side & (state$supplies$kind == "supply unit" | state$supplies$kind == "dump" & is.na(state$supplies$holder))])
}

# 64.71, 64.72: the dumps on open roads and tracks that lead to Tobruk, or to Nofilia, where the road to Tripoli leaves the map.
road_fed_dumps <- function(state) {
  dumps <- dump_hexes(state, "axis")
  if (!any(place_hexes("Nofilia") %in% state$map$hexes$hex)) return(dumps)
  foes <- supply_foes(state)
  known <- edge <- base_sources(foes)
  hostile <- setdiff(enemy_controlled(state, "axis"), known)
  routes <- filter(state$map$routes, .data$state == "open", !.data$from %in% foes, !.data$to %in% foes)
  while (length(edge) > 0) {
    edge <- setdiff(edge, hostile)
    edge <- setdiff(c(routes$to[routes$from %in% edge], routes$from[routes$to %in% edge]), known)
    known <- c(known, edge)
  }
  dumps[dumps %in% c("Tripoli", known)]
}

supply_foes <- function(state) unique(filter(state$units, .data$active, .data$side != "axis")$hex)

base_sources <- function(foes) setdiff(c(place_hexes("Tobruk"), place_hexes("Nofilia")), foes)

# The dump that a hex draws on must itself be supplied. The whole map is searched only for a dump off the roads.
fed_line <- function(state, hex, max_mp) {
  if (!supply_line(state, hex, "axis", max_mp)) return(FALSE)
  on_roads <- road_fed_dumps(state)
  if (supply_line(state, hex, "axis", max_mp, on_roads)) return(TRUE)
  near <- keep(setdiff(dump_hexes(state, "axis"), on_roads), \(dump) supply_line(state, hex, "axis", max_mp, dump))
  if (length(near) == 0) return(FALSE)
  foes <- supply_foes(state)
  hostile <- enemy_controlled(state, "axis")
  mines <- minefields_for(state, "axis")
  any(map_lgl(base_sources(foes), \(from) any(near %in% reachable_hexes(state$map, from, 1e6, foes, hostile, "truck", state$weather, mines, cpa = 30)$hex)))
}

capitals_supplied <- function(state) {
  if (!state$options$logistics) return(TRUE)
  all(map_lgl(c(place_hexes("Alexandria"), place_hexes("Cairo")), \(hex) fed_line(state, hex, 90)))
}

axis_in_supply <- function(state) {
  units <- filter(state$units, .data$active, .data$side == "axis", !.data$category %in% non_combat, .data$hex == "Tripoli" | on_map(.data$hex))
  if (nrow(units) == 0) return(FALSE)
  if (!state$options$logistics || state$options$scenario %in% "The Italian Campaign" || "Tripoli" %in% units$hex) return(TRUE)
  campaign <- scenario_list()$victory[match(state$options$scenario, scenario_list()$name)] %in% "64.7"
  any(map_lgl(unique(units$hex), \(hex) if (campaign) fed_line(state, hex, 60) else supply_line(state, hex, "axis", 60)))
}

#' @rdname holds
#' @export
track_capitals <- function(state) {
  local_rulings(state)
  both <- holds(state, "Alexandria", "axis", TRUE) && holds(state, "Cairo", "axis", TRUE)
  turns <- if (both) get_mark(state, "axis", "capitals held") + 1 else 0
  state <- set_mark(state, "axis", "capitals held", turns, "game")
  if (both) note(state, "64.71", "the Axis holds Alexandria and Cairo at the end of ", turns, " game-turns in a row") else state
}

#' Victory levels and points
#'
#' `crusader_level()` turns the difference of points into the level of 62.8,
#' `retreat_level()` the Axis points into that of 63.92 and `campaign_level()` the
#' ratio of the larger to the smaller total into that of 64.76: even is a draw, up
#' to one and a half to one marginal, up to two and a half to one decisive, more
#' smashing. `replacement_victory_points()` gives a point for each replacement
#' point of the production charts left unused, without planes, trucks and
#' Commonwealth infantry (64.74). `withdrawal_victory_points()` gives the
#' Commonwealth half a point a week, at most three, for each battalion withdrawn
#' by choice, and takes two for each that returns; `may_withdraw_again()` is the
#' six months a returned unit waits (64.75).
#'
#' @param difference Points of the leader less those of the other side.
#' @param points Axis points.
#' @param axis,commonwealth Totals.
#' @param available,used Replacement points listed and used.
#' @param item Kind of item.
#' @param side Side.
#' @param weeks Weeks each withdrawn battalion has been away.
#' @param returns Battalions that came back.
#' @param turn,returned_turn Game-turn now and that of the return.
#'
#' @returns Levels as text, points as numbers, a logical.
#' @family game state
#' @export
#' @examples
#' crusader_level(7)
#' retreat_level(4)
#' campaign_level(300, 150)
#' replacement_victory_points(35, 18, "Crusader I", "commonwealth")
#' withdrawal_victory_points(c(2, 10), returns = 1)
#' may_withdraw_again(turn = 60, returned_turn = 36)
#' may_withdraw_again(turn = 59, returned_turn = 36)
crusader_level <- function(difference = 0) {
  gap <- abs(difference)
  case_when(gap >= 10 ~ "strategic", gap >= 6 ~ "decisive", gap >= 1 ~ "tactical", .default = "draw")
}

#' @rdname crusader_level
#' @export
retreat_level <- function(points = 0) {
  case_when(points >= 10 ~ "strategic", points >= 4 ~ "substantive", points >= 1 ~ "marginal", .default = "victory")
}

#' @rdname crusader_level
#' @export
campaign_level <- function(axis = 0, commonwealth = 0) {
  if (axis == commonwealth) return("draw")
  ratio <- if (min(axis, commonwealth) <= 0) Inf else max(axis, commonwealth) / min(axis, commonwealth)
  if (ratio <= 1.5) "marginal" else if (ratio <= 2.5) "decisive" else "smashing"
}

#' @rdname crusader_level
#' @export
replacement_victory_points <- function(available = 0, used = 0, item = "tank", side = "axis") {
  counted <- !str_detect(str_to_lower(item), "plane|truck|aircraft") & !(side == "commonwealth" & str_detect(str_to_lower(item), "infantry"))
  sum(pmax(0, available - used) * counted)
}

# 64.74: what the production charts still hold, by the totals of the game that is played.
unused_points <- function(state, side) {
  nations <- if (side == "axis") c("German", "Italian") else "Commonwealth"
  lines <- map(nations, \(nation) {
    lines <- if (nation == "Commonwealth") charts[["20.78"]]$C_equipment else charts[["20.66"]][[str_to_lower(nation)]]
    items <- map_chr(lines, "item")
    listed <- map_dbl(lines, \(line) sum(as.numeric(keep(map(line$periods, "number"), is.numeric))))
    booked <- filter(state$pool, .data$nation == .env$nation, !(state$pool[["lane"]] %||% rep(NA, nrow(state$pool))) %in% 0)
    tibble(item = items, available = map2_dbl(items, listed, \(item, total) pool_total(state, nation, item, total)),
           used = map_dbl(items, \(item) sum(booked$points[booked$item == item])))
  }) |>
    list_rbind()
  replacement_victory_points(lines$available, lines$used, lines$item, side)
}

#' @rdname crusader_level
#' @export
withdrawal_victory_points <- function(weeks = 0, returns = 0) sum(pmin(3, 0.5 * weeks)) - 2 * returns

# 64.75: the weeks each battalion was away, over all its absences.
weeks_away <- function(state) {
  marks <- filter(state$marks, .data$mark %in% c("withdrawn in game-turn", "weeks withdrawn"), .data$value > 0)
  weeks <- if_else(marks$mark == "withdrawn in game-turn", state$clock$turn - marks$value, marks$value)
  as.numeric(tapply(weeks, marks$subject, sum))
}

#' @rdname crusader_level
#' @export
may_withdraw_again <- function(turn = 60, returned_turn = 30) turn - returned_turn >= 24

#' @rdname holds
#' @export
victory <- function(state, in_supply = NULL, unused_replacements = NULL, withdrawal_points = NULL, axis_supply_line = NULL) {
  local_rulings(state)
  withdrawal_points <- withdrawal_points %||% withdrawal_victory_points(weeks_away(state), sum(state$marks$value[state$marks$mark == "brought back"]))
  axis_supply_line <- axis_supply_line %||% axis_in_supply(state)
  scenario <- state$options$scenario
  case <- scenario_list()$victory[match(scenario, scenario_list()$name)]
  has <- \(places, side, hexes = places) all(map2_lgl(places, hexes, \(p, h) holds(state, h, side) && !isFALSE(unname(in_supply[p]))))
  score <- victory_points(state, in_supply)
  total <- \(side) sum(score$points[score$held & score$side == side])
  result <- function(winner, level, points = NULL) list(scenario = scenario, case = case, winner = winner, level = level, points = points)
  if (case == "60.81") {
    if (has("Alexandria", "axis") || has("Cairo", "axis")) return(result("axis", "strategic"))
    if (has("Tobruk", "commonwealth")) return(result("commonwealth", "strategic"))
    if (has(c("Mersa Matruh", "Siwa"), "axis")) return(result("axis", "decisive"))
    if (has(c("Bardia", "Fort Maddalena", "Sidi Omar", "Sollum", "Siwa"), "commonwealth")) return(result("commonwealth", "decisive"))
    if (has(c("Sidi Barrani", "Sollum", "Fort Maddalena", "Giarabub"), "axis")) return(result("axis", "tactical"))
    if (has(c("Sollum", "Halfaya Pass", "Siwa"), "commonwealth", c("Sollum", "C3922", "Siwa"))) return(result("commonwealth", "tactical"))
    return(result(NA_character_, "none"))
  }
  if (case == "60.82") {
    points <- c(axis = total("axis"), commonwealth = total("commonwealth"))
    if (!axis_supply_line) return(result("commonwealth", "strategic", points))
    winner <- if (points[[1]] == points[[2]]) NA_character_ else names(which.max(points))
    return(result(winner, if (is.na(winner)) "draw" else "victory", points))
  }
  if (case == "61.8") {
    if (has("Tobruk", "commonwealth")) return(result("commonwealth", if (has(c("Bardia", "Benghazi"), "commonwealth")) "smashing" else "victory"))
    if (!has("Tobruk", "axis")) return(result("commonwealth", "victory"))
    towns <- locations$place[map_lgl(locations$hex, \(h) length(unlist(h)) > 0 && all(nzchar(unlist(h))) && in_country(hex_id(unlist(h)[1]), "Egypt"))]
    towns <- towns[map_lgl(towns, \(p) any(map_hexes$place[match(place_hexes(p), map_hexes$hex)] %in% c("village", "major city")))]
    villages <- filter(state$map$hexes, .data$place %in% "village", !.data$hex %in% unlist(map(towns, place_hexes)))$hex
    villages <- villages[in_country(villages, "Egypt", state$map)]
    egypt <- sum(map_lgl(towns, \(p) has(p, "axis"))) + sum(map_lgl(villages, \(hex) has_unit(state, hex, "axis")))
    if (has(c("Benghazi", "Bardia"), "axis") && egypt >= 2) return(result("axis", "strategic"))
    if (has("Bardia", "axis")) return(result("axis", "decisive"))
    return(result(if (ruling("F70") == "A") "axis" else "commonwealth", "victory"))
  }
  if (case == "62.8") {
    points <- c(axis = total("axis"), commonwealth = total("commonwealth"))
    gap <- points[[1]] - points[[2]]
    return(result(if (gap == 0) NA_character_ else names(which.max(points)), crusader_level(gap), points))
  }
  if (case == "63.91") {
    brigade <- sum(filter(state$units, .data$active, .data$side == "axis", .data$hex %in% place_hexes("Alexandria"))$stacking) >= 2
    if (brigade) return(result("axis", "strategic"))
    toe <- function(side, section) {
      units <- filter(state$units, .data$active, .data$side == .env$side, str_sub(.data$hex, 1, 1) == section, on_map(.data$hex),
                      !str_detect(.data$name, "Layforce|SAS|Special Service|Special Air Service"))
      sum(strength_in(state, units$unit_id)$toe)
    }
    points <- c(axis = toe("axis", "E"), commonwealth = toe("commonwealth", "D"))
    return(result(if (points[[1]] == points[[2]]) NA_character_ else names(which.max(points)), if (points[[1]] == points[[2]]) "draw" else "tactical", points))
  }
  if (case == "63.92") {
    points <- total("axis")
    return(result(if (points >= 1) "axis" else "commonwealth", retreat_level(points), c(axis = points)))
  }
  if (get_mark(state, "axis", "capitals held") >= 2 && capitals_supplied(state)) return(result("axis", "outright"))
  if (!axis_supply_line && state$clock$turn >= 35) return(result("commonwealth", "automatic"))
  unused_replacements <- unused_replacements %||% c(axis = unused_points(state, "axis"), commonwealth = unused_points(state, "commonwealth"))
  points <- c(axis = total("axis") + unused_replacements[["axis"]],
              commonwealth = total("commonwealth") + unused_replacements[["commonwealth"]] + withdrawal_points)
  level <- campaign_level(points[[1]], points[[2]])
  result(if (level == "draw") NA_character_ else names(which.max(points)), level, points)
}
