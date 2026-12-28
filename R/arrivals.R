#' Reinforcements and withdrawals in a game
#'
#' `arrive()` puts the units of [order_of_battle] that are due in the current stage on
#' the map, with the replacement points planned for this game-turn (20.1, 20.2).
#' Commonwealth units arrive in Cairo, Axis units in Tripoli (20.14, 20.15); another
#' hex can be given. With the air game the rated pilots of the month arrive with the
#' first operations stage, two dice for each nationality on its pilot table
#' (34.83, charts 34.88, 34.89), and wait in the pool of their nation for
#' [assign_pilot()]; the planes of the week arrive with them (34.84, charts 34.86,
#' 34.87), the Commonwealth ones at a field off the map or in Cairo, the Axis ones in
#' the Tripoli box and the German bombers of 43.11 in the Mediterranean (34.81).
#' `planes` divides them otherwise; at most a tenth of a month's planes go to Malta.
#' The truck points that the schedule lists come as first line trucks with the units
#' of their nation, shared out by the strength points on foot, or alone when the
#' schedule names no unit (4.43); [split_trucks()] moves them. The Tiger convoy brings its
#' tank points to Alexandria in 32/3 (20.14). Of the truck points that the production
#' tables give, a tenth supplies the air facilities without the air game (58.43). To
#' Benghazi the Axis diverts one battalion or two companies in a stage (20.15).
#' The warships of chart 30.6 join the fleet at Alexandria. `withdrawals_due()` lists
#' the squadrons the Commonwealth gives up at the start of the month (34.85), which
#' [withdraw_squadron()] takes off; [advance()] does not leave the step while a due
#' squadron with twelve planes for the mission is left. `withdraw_unit()` takes a unit off the map in Cairo or Alexandria
#' (20.8, 20.9). `return_unit()` brings back there a unit that was withdrawn by choice, as it left
#' (20.14), which costs two victory points and keeps it in play for six months (64.75). `train_replacements()` counts one stage of training for replacement
#' points in a permitted hex (20.43): Tripoli or a major city for the Axis, the
#' places of 17.32 for the Commonwealth, and with an instructing battalion of
#' their kind in the hex (17.35). The Commonwealth points planned for a game-turn
#' arrive in three shares as even as possible, one in each operations stage,
#' counted over all types together (20.74). The South African road construction
#' battalion and the two New Zealand railroad construction units take no
#' replacement points: an eliminated one arrives again with the Commonwealth
#' reinforcements of the sixth operations stage after it was eliminated (key of
#' chart 20.3).
#'
#' Three headquarters take the place of another counter on their date: the 32nd
#' Army Tank Brigade (51/1), the 21st Panzer Division (58/2) and the 7th Motor
#' Brigade (68/2). The new counter keeps the hex, the state, the units and the stores of
#' the old one; it arrives as a reinforcement if the old one is out of play.
#'
#' @param state A game.
#' @param commonwealth,axis Hex or box of arrival.
#' @param units Which of the units due to bring on, by number; `NULL` for all.
#' @param pilot_rolls Sums of two dice for the pilots, named `Commonwealth`,
#'   `German` and `Italian` (34.83); rolled if left out.
#' @param planes Tibble of `plane`, `base` and `count` for the planes that go
#'   elsewhere than the default base (34.81).
#' @param refit Weapons of the units that return, see [return_formations()].
#' @param unit Unit number or name.
#' @param voluntary Whether the withdrawal is made for victory points.
#' @param hex Hex of Cairo or Alexandria where the returning unit arrives.
#'
#' @returns A game.
#' @family replacements
#' @export
#' @examples
#' game <- game_new(example_map(), turn = 28, stage = 2, strict = FALSE) |>
#'   arrive()
#' game$units[, c("name", "nation", "hex")]
#' school <- game |>
#'   add_custom_unit("Infantry points", "Commonwealth", "E1730",
#'                   strength_of("m", 5, "Commonwealth"), category = "replacement", stacking = 0) |>
#'   add_custom_unit("Teachers", "Commonwealth", "E1730", strength_of("m", 6, "Commonwealth")) |>
#'   train_replacements()
#' school$units[, c("name", "category", "training")]
#' gone <- withdraw_unit(game, "42nd Royal Tank Regt")
#' gone$units[, c("name", "active")]
#' tail(game_log(gone), 1)
#' # Withdrawn by choice in game-turn 40 and brought back in 44
#' away <- game_new(example_map(), turn = 40, strict = FALSE) |>
#'   add_custom_unit("Bn", "Commonwealth", "Cairo", strength_of("m", 8, "Commonwealth")) |>
#'   withdraw_unit("Bn", voluntary = TRUE)
#' away$clock$turn <- 44
#' return_unit(away, "Bn")$units[, c("name", "active", "hex")]
#' withdrawals_due(game_new(example_map(), turn = 35, air = TRUE))
arrive <- function(state, commonwealth = "E1730", axis = "Tripoli", units = NULL, pilot_rolls = NULL, planes = NULL, refit = NULL) {
  local_rulings(state)
  require_step(state, "arrival")
  turn <- state$clock$turn
  stage <- current_step(state)$stage
  state <- replace_counters(state)
  state <- land_pilots(state, turn, stage, pilot_rolls)
  state <- land_planes(state, turn, stage, planes)
  state <- land_ships(state, turn, stage)
  state <- return_formations(state, if (hex_id(commonwealth) %in% home_bases()) commonwealth else "E1730", refit)
  due <- filter(arrival_dates(state$options$scenario), .data$arrives_turn == .env$turn, .data$arrives_stage == .env$stage, !.data$unit_id %in% state$units$unit_id)
  if (!is.null(units)) due <- filter(due, .data$unit_id %in% units)
  if (hex_id(axis) %in% c("Benghazi", port_hexes("Benghazi"))) require_benghazi(state, due[due$nation != "Commonwealth", ])
  due <- due[map_lgl(nation_side(due$nation), \(side) scenario_allows(state, "reinforcements", side)), ]
  if (nrow(due) > 0) {
    alexandria <- commando_kind(due$name) %in% "Layforce" & !hex_id(commonwealth) %in% port_hexes("Alexandria")
    port <- hexes_of(arrival_place("Commonwealth", "Layforce"))[1]
    site <- case_when(alexandria ~ port, due$nation == "Commonwealth" ~ hex_id(commonwealth), .default = hex_id(axis))
    state <- add_units(state, due$unit_id, site) |>
      arrive_attached(due$unit_id) |>
      berth_commandos() |>
      settle_homes() |>
      join_panzer_division(due$name) |>
      note("20.11", nrow(due), " units arrive: ", paste(due$name, collapse = ", "))
  }
  state <- return_construction(state, hex_id(commonwealth))
  state <- land_listed_trucks(state, due, hex_id(commonwealth), hex_id(axis)) |> land_tiger_convoy() |> land_squadrons(hex_id(commonwealth), hex_id(axis))
  if (!"landed" %in% names(state$pool)) state$pool$landed <- rep(0, nrow(state$pool))
  state$pool$landed <- coalesce(state$pool$landed, 0)
  state$pool <- shipping_columns(state$pool)
  points <- which((state$pool$arrives_turn == turn | state$pool$arrives_turn < turn & state$pool$ashore > 0) & !state$pool$arrived)
  shipped <- points[!state$pool$lane[points] %in% c(NA, 0)]
  points <- setdiff(points, shipped[get_mark(state, convoy_key(turn, state$pool$lane[shipped]), "losses taken") == 0])
  # 20.74: the Commonwealth points of a game-turn, all types together, come in three shares as even as possible.
  ours <- which(state$pool$arrives_turn == turn & state$pool$nation == "Commonwealth")
  share <- if (stage %in% 1:3) sum(split_by_stage(sum(state$pool$points[ours]))[seq_len(stage)]) - sum(state$pool$landed[ours]) else Inf
  # chart 20.78: the infantry points of a game-turn all go to the city where the first of them landed
  city <- hex_id(commonwealth) %in% hexes_of("Alexandria")
  chosen <- get_mark(state, "commonwealth", paste("infantry city", turn))
  men_at <- if (chosen %in% c(0, 1 + city)) commonwealth else hexes_of(c("Cairo", "Alexandria")[chosen])[1]
  for (row in points) {
    batch <- state$pool[row, ]
    by_convoy <- state$options$logistics && !batch$lane %in% c(NA, 0)
    left <- if (by_convoy) batch$ashore - batch$landed else batch$points - batch$lost - batch$landed
    landing <- if (by_convoy) port_hexes(convoy_lanes(batch$arrives_turn)$port[convoy_lanes(batch$arrives_turn)$lane == batch$lane])[1] else axis
    now <- if (batch$nation == "Commonwealth") min(left, share) else left
    if (batch$nation == "Commonwealth") share <- share - now
    if (now > 0) state <- add_replacements(state, batch$nation, batch$item, now, if (batch$nation != "Commonwealth") landing else if (batch$item == "Infantry") men_at else commonwealth)
    if (now > 0 && batch$nation == "Commonwealth" && batch$item == "Infantry" && chosen == 0) state <- set_mark(state, "commonwealth", paste("infantry city", turn), 1 + city, "game")
    state$pool$landed[row] <- batch$landed + now
    state$pool$arrived[row] <- state$pool$landed[row] >= batch$points - batch$lost
  }
  state
}

# 20.12, 20.21, 34.83: what is due in the naval convoy arrival phase now entered. arrive() is the player's
# action, because the place of arrival is his to name for some units (20.14 Cairo or Alexandria, 20.15
# Tripoli or Benghazi) and the pilots take his dice: advance() lands nothing and says what waits.
announce_arrivals <- function(state) {
  state <- replace_counters(state)
  turn <- state$clock$turn
  stage <- current_step(state)$stage
  units <- sum(arrival_dates(state$options$scenario)$arrives_turn %in% turn & arrival_dates(state$options$scenario)$arrives_stage %in% stage & !arrival_dates(state$options$scenario)$unit_id %in% state$units$unit_id)
  points <- sum(state$pool$arrives_turn %in% turn & !state$pool$arrived %in% TRUE)
  nations <- c("Commonwealth", "German", "Italian")
  pilots <- isTRUE(state$options$air) && stage %in% 1 && get_mark(state, "pilots", paste("arrived", turn)) == 0 &&
    any(map_lgl(nations, \(n) any(map_dbl(2:12, \(roll) sum(pilots_arriving(n, turn, roll))) > 0)))
  planes <- if (planes_wait(state, turn, stage)) sum(map_dbl(nations, \(n) sum(planes_arriving(turn, n)$this_turn))) else 0
  ships <- nrow(ships_due(state, turn, stage))
  if (units == 0 && points == 0 && !pilots && planes == 0 && ships == 0) return(state)
  waiting <- c(if (units > 0) paste(units, "units"), if (planes > 0) paste(planes, "planes"), if (ships > 0) paste(ships, "warships"), if (points > 0) paste(points, "lots of replacement points"), if (pilots) "the pilots of the month")
  note(state, "20.12", paste(waiting, collapse = ", "), " are due in this phase and land with arrive(), which takes the place of arrival (20.14, 20.15)",
       if (pilots) " and the pilot dice (34.83)" else "")
}

# Notes of the unit sheets: a headquarters that is reorganized on a date gets another counter. What belonged to the
# old one belongs to the new one. A new counter whose old one is out of play arrives as a reinforcement. With the 21st Panzer Division come the 104th and 155th Regiments, and the II/155 takes
# the place of the I/75.
replace_counters <- function(state) {
  state <- selby_force(state)
  row <- match(names(taken_over), order_of_battle$name)
  now <- c(state$clock$turn, current_step(state)$stage)
  if (!now[2] %in% 1:3) return(state)
  due <- order_of_battle$arrives_turn[row] * 10 + order_of_battle$arrives_stage[row] <= now[1] * 10 + now[2]
  for (name in names(taken_over)[due]) {
    before <- state$units$name
    state <- replace_counter(state, taken_over[[name]], name)
    state <- join_panzer_division(state, setdiff(state$units$name, before))
  }
  state
}

join_panzer_division <- function(state, arrived) {
  if (!"21st Panzer Div HQ" %in% arrived) return(state)
  ids <- order_of_battle$unit_id[match(c("21st Panzer Div HQ", "104th Schutzen Regt HQ", "155th Artillery Regt HQ"), order_of_battle$name)]
  state$units$assigned_to[state$units$unit_id %in% ids[-1]] <- ids[1]
  if (ids[3] %in% state$units$unit_id) replace_counter(state, "I/75 Artillery Bn", "II/155 Artillery Bn") else state
}

replace_counter <- function(state, old, new) {
  ids <- order_of_battle$unit_id[match(c(old, new), order_of_battle$name)]
  row <- match(ids[1], state$units$unit_id)
  if (!state$units$active[row] %in% TRUE || ids[2] %in% state$units$unit_id) return(state)
  counter <- cached_units(ids[2], state$clock$turn)$units
  same <- c("unit_id", "name", "id_code", "stacking", "basic_morale", "engineering")
  state$units[row, same] <- counter[same]
  if (new == "II/155 Artillery Bn") state$units$assigned_to[row] <- counter$assigned_to
  for (link in c("assigned_to", "attached_to")) state$units[[link]][state$units[[link]] %in% ids[1]] <- ids[2]
  state$strength$unit_id[state$strength$unit_id == ids[1]] <- ids[2]
  state$supplies$holder[state$supplies$holder %in% as.character(ids[1])] <- as.character(ids[2])
  state$marks$subject[state$marks$subject %in% as.character(ids[1])] <- as.character(ids[2])
  note(state, "19.24", "the counter of ", new, " replaces that of ", old)
}

# 34.83: rated pilots arrive in the naval convoy arrival phase of the first operations stage of a month, two dice
# for each nationality on its table (charts 34.88, 34.89). They wait in the pool of their nation, a squadron of
# that name on the roster, until assign_pilot() gives them to a squadron (35.24, 40.12).
pilot_pool <- function(nation) paste(nation, "pilot pool")

land_pilots <- function(state, turn, stage, rolls = NULL) {
  if (!state$options$air || !stage %in% 1 || get_mark(state, "pilots", paste("arrived", turn)) > 0) return(state)
  nations <- c("Commonwealth", "German", "Italian")
  due <- nations[map_lgl(nations, \(n) any(map_dbl(2:12, \(roll) sum(pilots_arriving(n, turn, roll))) > 0))]
  if (length(due) == 0) return(state)
  rolled <- turn_date(turn)$week == 1
  rolls <- rolls %||% if (rolled) set_names(roll_2d6(length(due)), due) else set_names(rep(7, length(due)), due)
  if (is.null(names(rolls))) rolls <- set_names(rep_len(rolls, length(nations)), nations)
  require_rule(all(due %in% names(rolls)) && all(rolls[due] %in% 2:12), "34.83", paste("Two dice are rolled for the pilots of:", paste(due, collapse = ", ")))
  for (nation in due) {
    pilots <- pilots_arriving(nation, turn, rolls[[nation]])
    if (sum(pilots) == 0) next
    for (rating in rep(as.numeric(names(pilots)), pilots)) state <- enroll_pilot(state, pilot_pool(nation), rating)
    state <- note(state, "34.83", nation, " pilots arrive", if (rolled) paste0(", roll ", rolls[[nation]]) else "", ": ",
                  paste0(pilots[pilots > 0], " rated ", names(pilots)[pilots > 0], collapse = ", "))
  }
  set_mark(state, "pilots", paste("arrived", turn), 1, "turn")
}

arrive_attached <- function(state, ids) {
  attach_at_start(state, intersect(ids, detail_row(order_of_battle$unit_id[order_of_battle$details_on_other_sheet])))
}

add_replacements <- function(state, nation, item, points, hex) {
  kind <- str_match(item, "^(Light|Medium|Heavy)( trucks)?$")[, 2]
  if (!is.na(kind)) return(add_truck_points(state, nation, str_to_lower(kind), points, hex))
  model <- production_weapon(nation, item)
  known <- model %in% weapons$weapon
  table <- if (known) strength_of(model, points, nation, state$clock$turn) else {
    class <- case_when(str_detect(item, "(?i)infantry") ~ "infantry", str_detect(item, "(?i)recce") ~ "recce",
                       str_detect(item, "(?i)matilda|valentine|crusader|stuart|grant|sherman|^CA |^CV |^Pz") ~ "tank", .default = "artillery")
    bind_rows(strength_of()[0, ], tibble(model = item, class = class, toe = points, cpa = if (class == "infantry") 10 else 20))
  }
  add_custom_unit(state, paste(nation, item, "points", nrow(state$units) + 1), nation, hex, table, "replacement", 0, basic_morale = -3) |>
    note("20.21", points, " ", nation, " ", item, " points arrive")
}

# 20.62, 20.73: truck points of the production tables are trucks without a unit. Without the air game a tenth of
# them supplies the air facilities (58.43). Axis trucks have one table for both nations and come as Italian ones,
# which either nation may attach.
add_truck_points <- function(state, nation, kind, points, hex) {
  landed <- if (state$options$air) points else trucks_after_air_share(points)
  if (landed > 0) state <- add_truck_unit(state, paste(kind, "trucks"), if (nation == "trucks") "Italian" else nation, hex, set_names(landed, kind))
  note(state, if (landed < points) "58.43" else "20.21", landed, " of ", points, " ", kind, " truck points arrive",
       if (landed < points) "; the others supply the air facilities" else "")
}

add_truck_unit <- function(state, name, nation, hex, points) {
  trucks <- map_dbl(set_names(truck_types), \(type) coalesce(unname(points[type]), 0))
  add_custom_unit(state, paste(nation, name, nrow(state$units) + 1), nation, hex, category = "truck", trucks = unname(trucks))
}

# 20.15: what the Axis may divert to Benghazi in a stage.
require_benghazi <- function(state, due) {
  west <- combat_units(state, "commonwealth")$hex
  west <- west[on_map(west)]
  size <- counter_stacking(due$unit_id)
  sites <- port_hexes("Benghazi")
  held <- stack_points(state, sites[1]) + sum(size, na.rm = TRUE) <= stacking_limit(state$map$hexes$terrain[match(sites[1], state$map$hexes$hex)] %|NA|% "clear")
  ok <- benghazi_diversion_ok(sum(size >= 1, na.rm = TRUE), sum(size < 1, na.rm = TRUE), 0, any(hex_xy(west)$x <= hex_xy("D3714")$x), port_level(state, "Benghazi"), held)
  require_rule(ok, "20.15", "Benghazi takes one battalion or two companies in a stage, with no Commonwealth unit west of Mersa Matruh and the port at level 3 or better.")
  invisible(state)
}

# 4.43: the truck points on the reinforcement track are first line trucks. They go to the units that arrive with
# them, by strength points on foot, and stand alone if no unit does; split_trucks() passes them on.
land_listed_trucks <- function(state, due, commonwealth, axis) {
  listed <- filter(reinforcements, .data$action == "arrive", .data$turn == state$clock$turn, .data$stage == current_step(state)$stage)
  for (i in which(map_lgl(listed$trucks, \(t) sum(unlist(t)) > 0))) {
    nation <- listed$nation[i]
    key <- paste("trucks", state$clock$turn, current_step(state)$stage, nation, i)
    if (get_mark(state, key, "arrived") > 0 || !scenario_allows(state, "reinforcements", nation_side(nation))) next
    points <- map_dbl(set_names(truck_types), \(type) as.numeric(listed$trucks[[i]][[type]] %||% 0))
    if (!state$options$logistics) points <- c(light = 0, medium = motorization_rate(points[["medium"]], points[["heavy"]], state$options$air), heavy = 0)
    ids <- if (nrow(listed$units[[i]]) > 0) truck_owners(due$unit_id[due$nation == nation], listed$note[i])
    state <- set_mark(state, key, "arrived", 1, "turn")
    state <- if (length(ids) == 0) {
      add_truck_unit(state, "first line trucks", nation, if (nation == "Commonwealth") commonwealth else axis, points)
    } else {
      hand_out_trucks(state, ids, points)
    }
    state <- note(state, "4.43", paste(points, truck_types, collapse = ", "), " truck points arrive", if (!is.na(listed$note[i])) paste0(" (", listed$note[i], ")") else "")
  }
  state
}

# The notes of the reinforcement track that name the formation the trucks belong to.
truck_owners <- function(ids, note) {
  owner <- c(`the 2nd Armored Division` = "2nd Armored Div HQ", `14/70` = "14th Infantry Bde HQ", `5 In` = "5th Indian Division HQ", `29/5 In` = "29th Indian Bde HQ",
             `2/1` = "2nd Armored Bde HQ", `2 FF` = "2nd Free French Bde HQ", `18 In` = "18th Indian Bde HQ", `51` = "51st Infantry Div HQ",
             `the Greek brigade` = "1st Greek Bde HQ")[str_match(note, "^trucks belong to (.+)$")[, 2]]
  rows <- match(ids, order_of_battle$unit_id)
  over <- order_of_battle$parent[rows]
  above <- order_of_battle$parent[match(over, order_of_battle$name)]
  own <- ids[order_of_battle$name[rows] %in% owner | over %in% owner | above %in% owner]
  if (is.na(owner) || length(own) == 0) ids else own
}

hand_out_trucks <- function(state, ids, points) {
  rows <- match(ids, state$units$unit_id)
  slow <- coalesce(state$strength$cpa, 0) <= 10
  need <- map_dbl(ids, \(id) sum(state$strength$toe[slow & state$strength$unit_id == id]))
  if (sum(need) == 0) need <- as.numeric(seq_along(ids) == 1)
  for (type in truck_types) state$units[[type]][rows] <- state$units[[type]][rows] + share_out(points[[type]], need)
  state
}

share_out <- function(points, weights) {
  exact <- points * weights / sum(weights)
  whole <- floor_safe(exact)
  whole + (rank(whole - exact, ties.method = "first") <= round(points - sum(whole)))
}

# 20.14: the Tiger convoy brings tank replacement points to Alexandria in the third stage of game-turn 32.
land_tiger_convoy <- function(state) {
  due <- state$clock$turn == 32 && current_step(state)$stage %in% 3 && get_mark(state, "Tiger convoy", "arrived") == 0
  if (!due || !scenario_allows(state, "reinforcements", "commonwealth")) return(state)
  site <- port_hexes("Alexandria")[1]
  for (tank in names(tiger_convoy)) state <- add_replacements(state, "Commonwealth", tank, tiger_convoy[[tank]], site)
  set_mark(state, "Tiger convoy", "arrived", 1, "game") |> note("20.14", "the Tiger convoy unloads ", sum(tiger_convoy), " tank points in Alexandria")
}

# 22.61, 22.7: the unit sheets have no line for the three tank delivery squadrons and the
# German mobile squad; the schedules 20.14 and 20.15 bring them in at 29/2 and 24/3.
delivery_squadrons <- tibble::tibble(
  name = c(paste("Tank Delivery Squadron", LETTERS[1:3]), "Tank Recovery Squadron"),
  nation = c(rep("Commonwealth", 3), "German"), turn = c(29, 29, 29, 24), stage = c(2, 2, 2, 3)
)

add_squadrons <- function(state, squads, hex) {
  squads <- squads[!squads$name %in% state$units$name, ]
  for (i in seq_len(nrow(squads))) state <- add_custom_unit(state, squads$name[i], squads$nation[i], hex, strength_of()[0, ], "tank recovery", 0)
  if (nrow(squads) == 0) state else note(state, "22.61", paste(squads$name, collapse = ", "), " in ", hex)
}

land_squadrons <- function(state, commonwealth, axis) {
  due <- filter(delivery_squadrons, .data$turn == state$clock$turn, .data$stage == current_step(state)$stage)
  due <- due[map_lgl(nation_side(due$nation), \(side) scenario_allows(state, "reinforcements", side)), ]
  if (nrow(due) == 0) state else add_squadrons(state, due, if (due$nation[1] == "German") axis else commonwealth)
}

tiger_convoy <- c(`Mark VI Light` = 4, `Crusader Mk.I` = 13, `Matilda Mk.II` = 27, `A13 Cruiser` = 3)

#' @rdname arrive
#' @export
withdraw_unit <- function(state, unit, voluntary = FALSE) {
  local_rulings(state)
  me <- unit_of(state, unit)
  base <- hex_id(unlist(locations$hex[locations$place %in% c("Cairo", "Alexandria")]))
  gone <- with_attached(state, me$unit_id)
  ok <- withdrawal_ok(formation_share(state, gone), 1, me$hex %in% c(base, "Cairo", "Alexandria"))
  if (voluntary) require_rule(ok, "64.75", paste(me$name, "needs 75% of its strength and must be in Cairo or Alexandria."))
  if (voluntary) {
    back <- get_mark(state, me$unit_id, "returned in game-turn")
    require_rule(back == 0 || may_withdraw_again(state$clock$turn, back), "64.75", paste(me$name, "came back less than six months ago."))
    sent <- gone[state$units$category[match(gone, state$units$unit_id)] %in% c("infantry", "tank", "artillery", "anti-tank", "recce")]
    sent <- sent[map_dbl(sent, \(id) formation_share(state, id)) >= 0.75]
    state <- set_mark(state, sent, "withdrawn in game-turn", state$clock$turn, "game")
  }
  leave_play(state, gone) |>
    note(if (voluntary) "20.9" else "20.84", me$name, if (ok) " is withdrawn" else " is eliminated because it could not withdraw as required")
}

#' @rdname arrive
#' @export
return_unit <- function(state, unit, hex = "E1730") {
  local_rulings(state)
  me <- unit_of(state, unit)
  hex <- hex_id(hex)
  since <- get_mark(state, me$unit_id, "withdrawn in game-turn")
  require_rule(!me$active && since > 0, "20.9", paste(me$name, "was not withdrawn by choice."))
  require_rule(hex %in% home_bases(), "20.14", "Returning units arrive in Cairo or Alexandria.")
  size <- counter_stacking(me$unit_id) %|NA|% me$stacking
  room <- stacking_limit(state$map$hexes$terrain[match(hex, state$map$hexes$hex)] %|NA|% "major city")
  require_rule(stack_points(state, hex) + size <= room, "20.14", paste("There is no room for", me$name, "in", hex))
  state |>
    set_mark(me$unit_id, "weeks withdrawn", get_mark(state, me$unit_id, "weeks withdrawn") + state$clock$turn - since, "game") |>
    set_mark(me$unit_id, "withdrawn in game-turn", 0, "game") |>
    set_mark(me$unit_id, "returned in game-turn", state$clock$turn, "game") |>
    set_mark(me$unit_id, "brought back", get_mark(state, me$unit_id, "brought back") + 1, "game") |>
    set_units(me$unit_id, active = TRUE, hex = hex, attached_to = NA_integer_) |>
    note("64.75", me$name, " is brought back to ", hex, " for two victory points")
}

#' @rdname arrive
#' @export
train_replacements <- function(state) {
  local_rulings(state)
  require_step(state, "training")
  city <- filter(state$map$hexes, .data$place %in% "major city")$hex
  rows <- which(state$units$active & state$units$category == "replacement")
  placed <- map_lgl(rows, \(row) {
    if (state$units$side[row] == "axis") state$units$hex[row] %in% c(tab("training_box")$box, city) else in_training_place(state, state$units$hex[row])
  })
  rows <- rows[placed]
  commandos <- filter(state$units, .data$active, !is.na(commando_kind(.data$name)), .data$hex %in% c("Alexandria", port_hexes("Alexandria")))
  drilled <- integer()
  # 27.76, 27.89, chart 17.6: the replacements of a commando unit train with that unit.
  for (i in seq_len(nrow(commandos))) {
    pupils <- state$units$unit_id[rows[state$units$hex[rows] == commandos$hex[i]]]
    pupils <- pupils[map_lgl(pupils, \(id) all(strength_in(state, id)$class == "infantry"))]
    for (id in pupils) state <- set_mark(state, id, paste("trained with", commandos$unit_id[i]), get_mark(state, id, paste("trained with", commandos$unit_id[i])) + 1, "game")
    drilled <- union(drilled, pupils)
  }
  taught <- map_lgl(rows, \(row) replacement_instructed(state, state$units[row, ]) || state$units$unit_id[row] %in% drilled)
  for (row in rows[!taught]) state <- note(state, "17.35", state$units$name[row], " has no instructing battalion of its kind in ", state$units$hex[row])
  rows <- rows[taught]
  state$units$training[rows] <- state$units$training[rows] + 1
  note(state, "20.43", length(rows), " replacement units train")
}

# 20.43 with 17.35: infantry-type points need an infantry battalion at its basic morale in the hex, tank
# points a tank battalion. Gun points are uncrated, not trained (20.43), and 17.35 names no battalion for them:
# open point F155, played as A; under B they need the battalion that instructors() finds for them.
replacement_instructed <- function(state, me) {
  class <- strength_in(state, me$unit_id)$class
  if (length(class) > 0 && all(class %in% gun_classes) && played_reading("F155") == "A") return(TRUE)
  length(instructors(state, me)) > 0
}

#' Arrival dates
#'
#' `arrival_dates()` gives the game-turn and stage in which each unit of
#' [order_of_battle] arrives, as the reinforcement track shows it (20.11). Eight
#' units have another date on the reinforcement schedule than on their unit sheet
#' (ruling F90), and four are dated on their sheet but missing from the schedule
#' (ruling F91). In The Race for Tobruk the 18th Australian Brigade arrives in the
#' first stage of April 1941 (61.38). The 11th Royal Horse Artillery of game-turn
#' 92 is not listed: its sheet calls it the refitted regiment of the 1st Armored
#' Division and no unit of its own, see [begin_refit()].
#'
#' @param scenario Name of the scenario that is played, or `NA`.
#'
#' @returns A tibble with `unit_id`, `name`, `nation`, `arrives_turn` and
#'   `arrives_stage`.
#' @family replacements
#' @export
#' @examples
#' arrival_dates() |> dplyr::filter(arrives_turn == 22)
#' arrival_dates("The Race for Tobruk") |> dplyr::filter(name == "2/9 Aus Infantry Bn")
arrival_dates <- function(scenario = NA) {
  unlisted <- c("146th Field Artillery Regt", "27th Light AA Regt", "14th Bde Anti-tank Coy", "16th Bde Anti-tank Coy")
  dates <- order_of_battle |>
    filter(!is.na(.data$arrives_turn), !.data$details_on_other_sheet, .data$name != "11th Royal Horse Arty Regt") |>
    select("unit_id", "name", "nation", "arrives_turn", "arrives_stage")
  if (ruling("F90") == "A") {
    printed <- tab("arrivals")
    row <- match(as.character(dates$unit_id), printed$key)
    dates <- mutate(dates, arrives_turn = printed$turn[row], arrives_stage = printed$stage[row])
  }
  if (ruling("F91") == "B") dates <- filter(dates, !.data$name %in% unlisted)
  if (!scenario %in% "The Race for Tobruk") return(dates)
  brigade <- order_of_battle$unit_id[order_of_battle$name %in% "18th Aus Infantry Bde HQ" | order_of_battle$parent %in% "18th Aus Infantry Bde HQ"]
  late <- dates$unit_id %in% brigade
  mutate(dates, arrives_turn = if_else(late, date_turn(1941, 4, 1), .data$arrives_turn), arrives_stage = if_else(late, 1, .data$arrives_stage))
}

planes_wait <- function(state, turn, stage) isTRUE(state$options$air) && stage %in% 1 && get_mark(state, "planes", paste("arrived", turn)) == 0

ships_due <- function(state, turn, stage) {
  filter(ship_arrivals(), .data$turn == .env$turn, .data$stage %in% .env$stage, !.data$ship %in% state$ships$ship)
}

land_ships <- function(state, turn, stage) {
  due <- ships_due(state, turn, stage)
  for (i in seq_len(nrow(due))) state <- add_ship(state, due$ship[i], due$type[i], due$gun[i], due$aa[i], "Alexandria")
  if (nrow(due) == 0) state else note(state, "30.6", "ships join the fleet at Alexandria: ", paste(due$ship, collapse = ", "))
}

land_planes <- function(state, turn, stage, planes = NULL) {
  if (!planes_wait(state, turn, stage) || !scenario_allows(state, "reinforcements")) return(state)
  state <- set_mark(state, "planes", paste("arrived", turn), 1, "turn")
  based <- axis_basing_ok(state)
  for (nation in c("Commonwealth", "German", "Italian")) {
    due <- planes_arriving(turn, nation)
    due$model <- map_chr(due$plane, plane_model)
    due <- filter(due, !is.na(.data$model), .data$this_turn > 0)
    if (nrow(due) == 0) next
    side <- if (nation == "Commonwealth") "commonwealth" else "axis"
    sent <- filter(planes %||% tibble(plane = character(), base = character(), count = numeric()), .data$plane %in% due$model)
    to_malta <- sum(sent$count[base_region(sent$base) == "Malta"])
    if (to_malta > 0) {
      month <- paste("planes to Malta", turn_date(turn)$year, turn_date(turn)$month)
      state <- add_count(state, "Malta", month, to_malta, "game")
      require_rule(get_mark(state, "Malta", month) <= malta_arrival_limit(sum(due$month)), "34.81", "At most a tenth of the planes of a month arrive on Malta.")
    }
    for (i in seq_len(nrow(due))) {
      mine <- filter(sent, .data$plane == due$model[i])
      require_rule(sum(mine$count) <= due$this_turn[i], "34.84", paste("Only", due$this_turn[i], due$model[i], "arrive this week."))
      rest <- due$this_turn[i] - sum(mine$count)
      for (j in seq_len(nrow(mine))) state <- station_planes(state, side, nation, due$model[i], mine$base[j], mine$count[j])
      while (rest > 0) {
        base <- arrival_base(state, nation, due$model[i])
        now <- min(rest, arrival_room(state, nation, due$model[i], base))
        state <- station_planes(state, side, nation, due$model[i], base, now)
        rest <- rest - now
      }
    }
    state <- note(state, "34.84", nation, " planes arrive: ", paste(due$this_turn, due$model, collapse = ", "))
  }
  require_rule(!based || axis_basing_ok(state), "43.1", "Too few German bombers are based in Italy, Sicily and Crete.")
  state
}

arrival_base <- function(state, nation, plane) {
  if (nation != "Commonwealth") {
    if (!plane %in% c("He. 111", "Ju. 88D", "Fw. 200 C")) return("Tripoli")
    return(if (state$clock$turn < 35) "Sicily" else "Crete")
  }
  if (plane %in% flying_boats) return("Port Said")
  fields <- c(setdiff(off_map_fields, "Port Said"), hexes_of("Cairo"), hexes_of("Alexandria"))
  detect(fields, \(b) nrow(open_squadrons(state, nation, plane, b)) > 0) %||%
    detect(fields, \(b) base_room(state, b, "commonwealth") > 0) %||%
    detect(fields, \(b) nrow(open_squadrons(state, nation, plane, b, mixed = TRUE)) > 0) %||%
    fields[on_map(fields)][which.max(map_dbl(fields[on_map(fields)], \(b) base_room(state, b, "commonwealth")))]
}

# 35.21, 35.23: the squadrons at a base that still take planes of this type. 35.21 advises
# one type in a squadron and demands one class, so mixed squadrons are the last resort.
open_squadrons <- function(state, nation, plane, base, mixed = FALSE) {
  here <- state$planes$squadron[state$planes$nation == nation & state$planes$base == base & state$planes$count > 0]
  held <- filter(state$planes, .data$squadron %in% here, .data$count > 0, !table_squadron(.data$squadron))
  size <- sum(squadron_capacity(nation, state$clock$turn))
  held <- summarise(held, left = size - sum(.data$count), fits = if (mixed) one_class(c(.data$plane, .env$plane)) else all(.data$plane == .env$plane),
                    .by = "squadron")
  filter(held, .data$fits, .data$left > 0)
}

one_class <- function(planes) {
  class <- c(fighter = "fighter", transport = "transport", bomber = "bomber", `dive-bomber` = "bomber", `flying boat` = "bomber")[map_chr(planes, plane_kind)]
  length(unique(class[!is.na(class)])) <= 1
}

# 34.81: the squadron capacity limits arrivals on Malta and at the fields off the map, not in Cairo and Alexandria.
arrival_full <- function(state, base) !on_map(base) && base_room(state, base, "commonwealth") <= 0

arrival_room <- function(state, nation, plane, base) {
  open <- open_squadrons(state, nation, plane, base)
  if (nrow(open) == 0 && nation == "Commonwealth" && arrival_full(state, base)) open <- open_squadrons(state, nation, plane, base, mixed = TRUE)
  if (nrow(open) > 0) open$left[1] else sum(squadron_capacity(nation, state$clock$turn))
}

station_planes <- function(state, side, nation, plane, base, count) {
  region <- base_region(base)
  allowed <- if (side == "axis") region %in% c("Tripoli", "Italy", "Sicily", "Crete") else region == "Malta" || base %in% c(off_map_fields, hexes_of("Cairo"), hexes_of("Alexandria"))
  require_rule(allowed, "34.81", paste(nation, "planes do not arrive at", base))
  size <- sum(squadron_capacity(nation, state$clock$turn))
  while (count > 0) {
    full <- side == "commonwealth" && arrival_full(state, base)
    held <- open_squadrons(state, nation, plane, base)
    if (nrow(held) == 0 && full) held <- open_squadrons(state, nation, plane, base, mixed = TRUE)
    if (nrow(held) > 0) {
      squadron <- held$squadron[1]
      now <- min(count, held$left[1])
    } else {
      require_rule(!full, "34.81", paste("There is no room for another squadron at", base))
      taken <- unique(c(state$planes$squadron, state$units$name[state$units$category == "sgsu"]))
      squadron <- detect(paste(plane, seq_len(1 + length(taken))), \(s) !s %in% taken)
      now <- min(count, size)
    }
    row <- which(state$planes$squadron == squadron & state$planes$plane == plane & state$planes$base == base & is.na(state$planes$mission))
    if (length(row) > 0) {
      for (field in c("count", "refitted", "fuelled")) state$planes[[field]][row[1]] <- state$planes[[field]][row[1]] + now
    } else {
      state <- add_planes(state, plane, now, base, nation, squadron)
    }
    count <- count - now
  }
  state
}

#' @rdname arrive
#' @export
withdrawals_due <- function(state) {
  local_rulings(state)
  turn <- state$clock$turn
  row <- detect(charts[["34.86"]]$arrivals, \(r) r$turns[[1]] == turn)
  none <- tibble(type = character(), due = numeric(), condition = character())
  if (!isTRUE(state$options$air) || is.null(row) || is.null(row$withdraw_squadrons)) return(none)
  map(row$withdraw_squadrons, \(w) tibble(type = w$type, due = w$number, condition = w$condition %||% NA_character_)) |>
    list_rbind() |>
    mutate(due = .data$due - map_dbl(.data$type, \(t) get_mark(state, "withdrawn", t)))
}

withdrawal_candidates <- function(state, type = "bombing") {
  able <- function(plane) {
    spec <- filter(aircraft, .data$plane == .env$plane)
    any(!is.na(spec[[c(`combat air patrol` = "cap", bombing = "bomb", reconnaissance = "reconnaissance")[[type]]]]))
  }
  held <- filter(state$planes, .data$side == "commonwealth", .data$count > 0)
  away <- held$squadron[!withdrawal_base(held$base)]
  held |>
    filter(!.data$squadron %in% away) |>
    filter(map_lgl(.data$plane, able)) |>
    summarise(count = sum(.data$count), .by = "squadron") |>
    filter(.data$count >= 12)
}

withdrawal_base <- function(base) base_region(base) == "Malta" | str_starts(base, "E") | !on_map(base)

# 34.86: some months ask for squadrons with 12 Beaufighters or with 12 planes of 9 bomb points or more.
special_withdrawals <- function(state, type = "bombing") {
  asked <- filter(withdrawals_due(state), .data$type == .env$type)$condition %|NA|% ""
  number <- if (length(asked) == 0 || asked == "") 0 else if (str_starts(asked, "two")) 2 else 1
  wanted <- if (type == "bombing") unique(aircraft$plane[which(aircraft$bombload >= 9)]) else unique(aircraft$plane[str_starts(aircraft$plane, "Beaufighter")])
  fit <- state$planes |>
    filter(.data$plane %in% wanted) |>
    summarise(count = sum(.data$count), .by = "squadron") |>
    filter(.data$count >= 12)
  list(due = number - get_mark(state, "withdrawn as asked", type), squadrons = intersect(withdrawal_candidates(state, type)$squadron, fit$squadron))
}

require_withdrawals <- function(state) {
  due <- filter(withdrawals_due(state), .data$due > 0)
  open <- map_lgl(due$type, \(t) nrow(withdrawal_candidates(state, t)) > 0)
  require_rule(!any(open), "34.85", paste("The Commonwealth still withdraws:", paste(due$due[open], due$type[open], "squadron", collapse = ", ")))
  invisible(state)
}

# Key f of chart 20.3: the South African road construction battalion and the two New Zealand railroad
# construction units take no replacement points. An eliminated one comes back as a reinforcement in the
# sixth operations stage after the stage in which it was eliminated.
await_return <- function(state, id) {
  if (!state$units$category[match(id, state$units$unit_id)] %in% "construction") return(state)
  set_mark(state, id, "comes back", stage_index(state) + 6, "game")
}

return_construction <- function(state, hex) {
  gone <- state$units$unit_id[!state$units$active & state$units$category %in% "construction"]
  for (id in gone[get_mark(state, gone, "comes back") > 0 & get_mark(state, gone, "comes back") <= stage_index(state)]) {
    rows <- which(state$strength$unit_id == id)
    state$strength$toe[rows] <- rep_len(unit_strength(id, state$clock$turn)$toe, length(rows))
    state <- set_units(state, id, active = TRUE, hex = hex) |>
      set_mark(id, "comes back", 0, "game") |>
      set_mark(id, "eliminated", 0, "game") |>
      note("20.3", state$units$name[match(id, state$units$unit_id)], " comes back as a reinforcement, six operations stages after it was eliminated")
  }
  state
}

# 20.11 with F90: the dates of the reinforcement schedule, and those of the unit sheets for the units it does not correct.
arrival_schedule <- function() {
  tribble(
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
}

printed_arrivals <- function() {
  schedule <- arrival_schedule()
  dated <- filter(order_of_battle, !is.na(.data$arrives_turn))
  row <- match(dated$name, schedule$name)
  tibble(key = as.character(dated$unit_id), turn = coalesce(schedule$turn[row], dated$arrives_turn), stage = coalesce(schedule$stage[row], dated$arrives_stage))
}

# 9.1: the stacking points printed on the counter of a unit.
counter_stacking <- function(unit_id) {
  printed <- tab("stacking")
  printed$points[match(as.character(unit_id), printed$key)]
}
