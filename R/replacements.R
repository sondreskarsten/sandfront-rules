#' Replacement points
#'
#' Replacement points are strength points of a class: infantry, gun, tank or
#' recce (20.0, 20.2). `replacement_limits()` lists what the Axis pool (20.6,
#' 20.61, 20.66) or Commonwealth production (20.7, 20.71, 20.78) allows for a
#' game-turn: the total, the most for each period (20.23, 20.24) and the
#' shipping tonnage of a point. `replacement_tons()` is the tonnage that Axis
#' points take from the shipping of a game-turn, where they go before supplies
#' (20.62, 20.64); the Commonwealth has no such limit (20.75).
#' `infantry_and_trucks()` rolls for Commonwealth infantry and trucks (20.73) and
#' `roll_production()` does so in a game, once in the naval convoy schedule phase;
#' the points arrive four game-turns later. With `arrival` it is rolled before play
#' for the game-turns 105 and 106 of The Long Retreat (63.38).
#' `replacement_lead()` gives the turns between planning and arrival (20.21,
#' 20.63, and 20.72 with its errata). `split_by_stage()` spreads the points of a
#' game-turn as evenly as can be over its operations stages (20.74).
#' `replacement_need()` tells the points one strength point needs (20.3); an
#' upgraded Commonwealth infantry battalion needs one infantry point and not two
#' (20.77). `replacement_fits()` tells whether points of a class rebuild a unit:
#' infantry points go to infantry, headquarters and engineers, guns to units of
#' their kind, tanks to any tank unit and to recce units, recce points to recce
#' units (19.64, 19.65). In a game the unit characteristics chart says more: which weapons
#' an ID code takes and the most points of each, as eight anti-tank and three artillery
#' points in one anti-tank battalion or one tank point in a headquarters (4.46).
#' `replacement_battalions()` counts five points as a battalion (20.43, 20.45).
#' `rebuild_cp()` is the cost of absorbing points for the unit and its parent
#' (19.68, 20.48).
#'
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F128 (verified): How far ahead does the Commonwealth plan its production, where the sequence outlines
#'   differ? Played, reading A: one month, four game-turns (erratum to 20.72, 20.21#4,
#'   33.0#53). Reading B: two months (48.0#46). Reading C: two game-turns (5.2#11).
#' @param nation `"Commonwealth"`, `"German"`, `"Italian"` or `"trucks"` for Axis
#'   trucks.
#' @param state A game.
#' @param turn Game-turn: arrival for the Axis, planning for the Commonwealth.
#' @param arrival Game-turn the points arrive in; the one after the lead if left out.
#' @param truck_rolls Three dice for light, medium and heavy trucks.
#' @param infantry_roll Sum of two dice.
#' @param unit A line of chart 20.3.
#' @param points Replacement strength points.
#' @param item Item of the pool, as [replacement_limits()] names it.
#' @param stages Operations stages of the game-turn.
#' @param upgraded Whether the battalion was upgraded under 20.77.
#' @param class Class of the points: `"infantry"`, `"tank"`, `"recce"`,
#'   `"artillery"`, `"anti-tank"` or `"anti-air"`.
#' @param category Category of the unit.
#'
#' @returns `replacement_limits()` and `infantry_and_trucks()` tibbles, `roll_production()` a game,
#'   `replacement_need()` a text, `replacement_fits()` a logical, the others
#'   numbers.
#' @family reinforcements
#' @export
#' @examples
#' replacement_limits("German", turn = 60)
#' replacement_tons("Italian", "Infantry", 10, turn = 10)
#' infantry_and_trucks(35, truck_rolls = c(3, 4, 5), infantry_roll = 5)
#' game_new(example_map(), turn = 35, strict = FALSE) |>
#'   roll_production(truck_rolls = c(3, 4, 5), infantry_roll = 5) |>
#'   game_log(1)
#' replacement_lead("Commonwealth")
#' split_by_stage(20)
#' replacement_need("tank")
#' replacement_fits("tank", "infantry")
#' replacement_battalions(12)
#' rebuild_cp(5)
replacement_limits <- function(nation = "German", turn = 60) {
  lines <- switch(
    nation,
    Commonwealth = charts[["20.78"]]$C_equipment,
    trucks = charts[["20.66"]]$trucks,
    charts[["20.66"]][[str_to_lower(nation)]]
  )
  # 20.66: of two numbers the first is the limit of its period, and the total is their sum.
  map(lines, \(line) {
    totals <- map(line$periods, "number")
    open <- detect_index(line$periods, \(p) p$first_turn <= turn && (p$last_turn %||% Inf) >= turn)
    if (open == 0) return(NULL)
    period <- line$periods[[open]]
    tibble(item = line$item, total = sum(as.numeric(keep(totals[seq_len(open)], is.numeric))), max = as.numeric(period$max %||% NA), per = period$max_per,
           tons = as.numeric(line$tons %||% NA))
  }) |>
    list_rbind(ptype = tibble(item = character(), total = numeric(), max = numeric(), per = character(), tons = numeric()))
}

#' @rdname replacement_limits
#' @export
infantry_and_trucks <- function(turn = 1, truck_rolls = roll_d6(3), infantry_roll = roll_2d6()) {
  production <- charts[["20.78"]]
  trucks <- if (turn <= 107) {
    table <- production$A_trucks[[if (turn <= 30) "turns_1_30" else "turns_31_107"]]
    map_dbl(1:3, \(i) as.numeric(table[[truck_rolls[i]]][[i]]))
  } else c(0, 0, 0)
  span <- if (turn < 3 || turn > 107) NA else c("turns_3_30", "turns_31_46", "turns_47_102", "turns_103_107")[findInterval(turn, c(3, 31, 47, 103))]
  infantry <- if (is.na(span)) 0 else as.numeric(production$B_infantry[[span]][[infantry_roll - 1]])
  tibble(light = trucks[1], medium = trucks[2], heavy = trucks[3], infantry = infantry, arrives_turn = turn + replacement_lead("Commonwealth"))
}

#' @rdname replacement_limits
#' @export
roll_production <- function(state, truck_rolls = roll_d6(3), infantry_roll = roll_2d6(), arrival = NULL) {
  local_rulings(state)
  turn <- production_turn(state, "Commonwealth", arrival)
  rolled <- paste("production rolled for", turn)
  require_rule(get_mark(state, "commonwealth", rolled) == 0, "20.73", "The dice of the production tables are rolled once a game-turn.")
  require_arrival_allowed(state, "Commonwealth", turn + replacement_lead("Commonwealth"))
  made <- infantry_and_trucks(turn, truck_rolls, infantry_roll)
  points <- c(`Light trucks` = made$light, `Medium trucks` = made$medium, `Heavy trucks` = made$heavy, Infantry = made$infantry)
  if (!state$options$logistics) points <- points[!names(points) %in% c("Light trucks", "Heavy trucks")]
  points <- points[points > 0]
  state <- set_mark(state, "commonwealth", rolled, 1, "game")
  if (length(points) > 0) {
    state$pool <- bind_rows(shipping_columns(state$pool), tibble(nation = "Commonwealth", item = names(points), points = unname(points), arrives_turn = made$arrives_turn,
                                                                 arrived = FALSE, lane = NA_real_, lost = 0))
  }
  note(state, "20.73", if (length(points) == 0) "nothing" else paste(points, names(points), collapse = ", "), " will arrive in game-turn ", made$arrives_turn)
}

# 61.44: the Axis plans the convoys of the second and third game-turns, and what they carry, before The Race for Tobruk.
# 62.47: the Axis plans the replacements of all of November 1941 before Crusader begins, and those of the game-turn after
# it, whose schedule phase is past; 63.38: the Commonwealth those of game-turns 105 and 106 before The Long Retreat.
replacements_before_play <- function(state, nation) {
  axis <- nation != "Commonwealth"
  if (state$options$setup_group %in% 2 && axis) return(state$clock$turn + 1:2)
  if (state$options$setup_group %in% 3 && axis) return(state$clock$turn + 0:2)
  if (state$options$scenario %in% "The Long Retreat" && !axis) c(105, 106) else numeric()
}

# F129: the outline of each game names the phase in which arrivals are planned (5.2, 33.0, 48.0).
planning_step <- function(state) {
  local_rulings(state)
  switch(ruling("F129"), B = "convoy schedule", C = "arrival", if (state$options$air || state$options$logistics) "arrival" else "convoy schedule")
}

# The game-turn whose line of the charts is used: the one of the planning, the lead of 20.63 or 20.72 before the arrival.
production_turn <- function(state, nation, arrival = NULL) {
  lead <- replacement_lead(nation)
  if (!setup_is_open(state)) {
    require_step(state, planning_step(state))
    require_rule(is.null(arrival) || arrival == state$clock$turn + lead, "20.63", paste("Points are planned", lead, "game-turns ahead."))
    return(state$clock$turn)
  }
  ahead <- replacements_before_play(state, nation)
  arrival <- arrival %||% ahead[1]
  require_rule(arrival %in% ahead, "20.63", paste("No replacement points for game-turn", arrival, "are planned before play."))
  arrival - lead
}

# 60.47, 61.38, 63.38, 63.47: the scenarios say when replacement points may arrive.
require_arrival_allowed <- function(state, nation, turn) {
  if (is.na(state$options$scenario)) return(invisible(state))
  side <- if (nation == "Commonwealth") "commonwealth" else "axis"
  now <- stage_number(turn, 1)
  closed <- filter(scenario_rules(state$options$scenario), .data$action == "replacements", .data$side == .env$side, .data$closed_from <= .env$now, .data$closed_to >= .env$now)
  require_rule(nrow(closed) == 0, c(closed$case, "59.12")[1], paste("The scenario allows no replacement points in game-turn", turn))
  invisible(state)
}

# 63.38, 63.47, 64.53, 64.54: what the pool of an item holds in the scenario that is played.
pool_total <- function(state, nation, item, listed) {
  name <- state$options$scenario
  if (is.na(name)) return(listed)
  if (state$options$group %in% 4) return(scenario_replacement_points(name, if (nation == "Commonwealth") "commonwealth" else "axis", listed, if (nation == "trucks") "trucks" else item))
  if (name != "Short campaign") return(listed)
  if (nation == "trucks") return(short_campaign_pool(paste(str_to_lower(item), "trucks"), listed, nation))
  if (nation != "Italian") return(short_campaign_pool(item, listed, nation))
  early <- replacement_limits("Italian", 24)
  held <- early$total[early$item == item]
  if (length(held) == 0) listed else listed - held + short_campaign_pool(item, held, nation)
}

# The production charts shorten the names of the weapons.
production_weapons <- c(
  "Commonwealth Matilda" = "Matilda Mk.II", "Commonwealth Valentine" = "Valentine Mk.II", "Commonwealth Crusader Mk I" = "Crusader Mk.I",
  "Commonwealth Crusader Mk II" = "Crusader Mk.II", "Commonwealth Crusader Mk III" = "Crusader Mk.III", "Commonwealth Stuart" = "Stuart M3",
  "Commonwealth Grant" = "Grant M3", "Commonwealth Churchill" = "Churchill II", "Commonwealth Light AA" = "Light AA (Bofors 40mm)",
  "Commonwealth Heavy AA" = "Heavy AA (3.7\")", "Commonwealth 25-pounder" = "25-pounder Gun", "Commonwealth 155mm howitzer" = "155mm Howitzer",
  "Commonwealth 4.5\" gun" = "4.5\" Gun", "Commonwealth 5.5\" howitzer" = "5.5\" Gun/Howitzer", "Commonwealth SP 6-pounder" = "SP 6-pounder (Deacon)",
  "Italian Light AA" = "Light (20mm M/35 Breda)", "Italian Heavy AA (75/46)" = "Heavy (75/46 Mod. 34)", "Italian Heavy AA (90/53)" = "Heavy (90/53)",
  "Italian CV L.3 or CV 33/35" = "CV 33 (L3/35)", "Italian 65/17 gun" = "65/17 Gun", "Italian 75/27 gun" = "75/27 Gun",
  "Italian 75/18 howitzer" = "75/18 Gun-Howitzer", "Italian 100/17 howitzer" = "100/17 Howitzer", "Italian 105/28 gun" = "105/28 Gun",
  "Italian 149/13 howitzer" = "149/13 Howitzer", "Italian CA M13/40" = "M 13/40", "Italian CA M14/41" = "M 14/41", "Italian CA L6/40" = "L 6/40",
  "Italian 149mm (Fr.)" = "149mm Vichy French", "Italian Semovente 75/18 SP gun" = "75/18 SP Gun (Semovente)",
  "German 7.5cm IG18" = "7.5cm (IG18) Light Infantry Gun", "German 10.5cm K18" = "10.5cm (K18) Medium Gun", "German 15cm sFH18" = "15cm (sFH18) Medium Field Howitzer",
  "German 15cm sIG33" = "15cm (sIG33) Medium Infantry Gun", "German 15cm K18" = "15cm (K18) Gun", "German 5cm Pak38" = "5cm Pak 38",
  "German 2.8cm s.Pz.B.41 / 28/20 Pak" = "2.8cm s.Pz.B.41 or 28/20 Pak", "German Light AA" = "Light (20mm and 37mm Flak)", "German Heavy AA" = "Heavy (88mm Flak)",
  "German 21cm Mrs18" = "21cm (Mrs18) Howitzer", "German SP 10.5cm" = "10.5cm SP K18 Gun", "German Marder III" = "Marder III (SP)", "German 17cm K18" = "17cm (K18) Gun",
  "German Pz III J Special" = "Pz III J (Special)", "German Pz IV F2 Special" = "Pz IV F2 (Special)"
)
production_weapon <- function(nation, item) unname(production_weapons[paste(nation, item)]) %|NA|% item

#' @rdname replacement_limits
#' @export
replacement_lead <- function(nation = "German") if (nation == "Commonwealth") commonwealth_lead() else 2

# 20.72 with its erratum, F128: one month ahead; reading B takes the two months of 48.0, reading C the two game-turns of 5.2.
commonwealth_lead <- function() switch(ruling("F128"), B = 8, C = 2, 4)

#' @rdname replacement_limits
#' @export
replacement_need <- function(unit = "other infantry", upgraded = FALSE) {
  row <- detect(charts[["20.3"]]$rows, \(r) r[[1]] == unit)
  if (is.null(row)) abort(paste0("Chart 20.3 has no line for ", unit, "."))
  if (upgraded) "1 infantry" else row[[2]]
}

# Chart 20.3 goes by the unit symbol: which line of the chart a unit of the game is on.
rebuild_line <- function(state, me) {
  row <- match(me$unit_id, order_of_battle$unit_id)
  symbol <- order_of_battle$symbol[row] %|NA|% ""
  dropped <- str_detect(order_of_battle$sheet[row] %|NA|% "", "Folgore|Ramcke")
  armored <- any(coalesce(strength_in(state, me$unit_id)$armor_protection, 0) > 0)
  company <- me$stacking < 1 || str_detect(me$name, "(?i)\\b(coy|koy|company)\\b")
  case_when(
    me$category == "headquarters" ~ "any HQ",
    symbol == "cdo" ~ "commando (Layforce or SAS brigade)",
    me$category == "infantry" & dropped ~ "paratroop infantry (Folgore or Ramcke)",
    symbol %in% c("mg", "motmg") ~ "machinegun",
    symbol %in% c("hw", "mothw") ~ "heavy weapons (except Ramcke)",
    me$category == "infantry" & me$nation == "Italian" & str_detect(me$name, "Bersaglieri") ~ "Italian Bersaglieri",
    me$category == "engineer" & company ~ "engineer company",
    me$category == "engineer" ~ "engineer battalion (with Australian pioneers)",
    me$nation == "Commonwealth" & str_detect(me$name, "Pioneer") ~ "engineer battalion (with Australian pioneers)",
    me$category == "recce" & symbol == "acar" ~ "armored car",
    me$category == "recce" & armored ~ "armored recce",
    me$category == "recce" ~ "motorcycle recce, camel cavalry or reconnaissance",
    me$category %in% c("tank", "artillery", "anti-tank", "anti-air") ~ me$category,
    .default = "other infantry"
  )
}

rebuild_price <- function(state, me, class = "infantry") {
  line <- rebuild_line(state, me)
  need <- replacement_need(line, upgraded = get_mark(state, me$unit_id, "infantry upgraded") > 0)
  foot <- as.numeric(str_match(need, "(\\d+) infantry")[, 2])
  recce <- as.numeric(str_match(need, "(\\d+) armored recce")[, 2])
  points <- if (class == "infantry" && !is.na(foot)) foot else if (class == "recce" && !is.na(recce)) recce else 1
  list(points = points, guns = if (class == "infantry" && str_detect(need, "gun")) 1 else 0,
       fits = class == "infantry" && me$category == "recce" && !is.na(foot))
}

# 4.46: the weapons that the chart assigns to an ID code, with the most points of each.
chart_lines <- function(me) {
  row <- match(paste(me$nation, me$id_code), paste(unit_types$nation, unit_types$id_code))
  lines <- if (!is.na(row)) unit_types$assignable[[row]]
  if (NROW(lines) == 0) NULL else lines
}

on_chart_line <- function(line, class, model) {
  heavy <- str_detect(model, "Heavy")
  switch(line,
    `light anti-air` = class == "anti-air" & !heavy,
    `heavy anti-air` = class == "anti-air" & heavy,
    `anti-air` = , `heavy anti-air 3 or light anti-air` = class == "anti-air",
    `paradroppable artillery` = class == "artillery" & model %in% weapons$weapon[weapons$airdroppable %in% TRUE],
    reconnaissance = class == "recce",
    class == line
  )
}

# Room for points of a weapon on the chart, or NA where the chart leaves the unit to its kind (19.64).
chart_room <- function(me, own, class, model) {
  lines <- chart_lines(me)
  if (is.null(lines) || class == "infantry") return(NA_real_)
  mine <- which(map_lgl(lines$class, \(line) any(on_chart_line(line, class, model))))
  if (length(mine) == 0) return(0)
  held <- sum(own$toe[map_lgl(seq_len(nrow(own)), \(i) on_chart_line(lines$class[mine[1]], own$class[i], own$model[i]))])
  max(0, lines$max[mine[1]] - held)
}

takes_points <- function(state, me, source) {
  room <- chart_room(me, strength_in(state, me$unit_id), source$class[1], source$model[1])
  if (is.na(room)) replacement_fits(source$class[1], me$category) else room > 0
}

# 4.46: a tank regiment of the Commonwealth with American tanks only is full at nine points.
toe_limit <- function(me, own, model) {
  most <- unit_types$max_toe_us_tanks[unit_types$nation == me$nation & unit_types$id_code %in% me$id_code]
  models <- unique(c(own$model[own$toe > 0], model))
  if (length(most) == 1 && !is.na(most) && all(models %in% weapons$weapon[weapons$us_tank %in% TRUE])) min(most, me$max_toe) else me$max_toe
}

#' @rdname replacement_limits
#' @export
replacement_tons <- function(nation = "Italian", item = "Infantry", points = 1, turn = 10) {
  line <- filter(replacement_limits(nation, turn), .data$item == .env$item)
  if (nrow(line) == 0 || nation == "Commonwealth") 0 else points * coalesce(line$tons[1], 0)
}

#' @rdname replacement_limits
#' @export
split_by_stage <- function(points = 20, stages = 3) points %/% stages + as.numeric(seq_len(stages) <= points %% stages)

#' @rdname replacement_limits
#' @export
replacement_fits <- function(class = "infantry", category = "infantry") {
  case_when(
    class == "infantry" ~ category %in% c("infantry", "engineer", "headquarters"),
    class == "tank" ~ category %in% c("tank", "recce"),
    class == "recce" ~ category == "recce",
    class %in% c("artillery", "gun") ~ category == "artillery",
    .default = class == category
  )
}

#' @rdname replacement_limits
#' @export
replacement_battalions <- function(points = 5) points / 5

#' @rdname replacement_limits
#' @export
rebuild_cp <- function(points = 2) ceiling(points / 2)

#' Upgrades and withdrawals
#'
#' `upgrade_recce()` lists the points that upgrade an early recce unit and the new
#' ratings (20.5, 20.53, 20.54). `recce_upgrade_ok()` tells whether a unit may be
#' upgraded: an armored recce or armored car unit with an anti-armor rating of 0,
#' not a Commonwealth recce unit of an infantry division (20.51; the German
#' code is printed unreadably and is taken as ff, the code the unit chart dates,
#' or gg), with one point
#' of a permitted tank (20.52, 20.53) and not before the game-turn of ruling F26
#' (20.55). `upgrade_recce_unit()` does it in a game with trained tank points in
#' the hex: the point fills a gap, or brings no strength if the unit is full
#' (20.52). `upgrade_infantry_unit()` raises a Commonwealth infantry battalion
#' rated 1/2 to 2/2 with untrained infantry points in the hex, one for each of
#' its strength points, all at once (20.77); a point of the battalion then costs
#' one infantry point to replace. `upgrade_infantry_cost()` is the price of better ratings for
#' Commonwealth infantry from July 1942, one infantry point for each strength
#' point of a battalion rated 1/2, all at once (20.77). `withdrawal_ok()` tests
#' a unit that must be withdrawn: it is in Cairo or Alexandria at 75% or more,
#' and is eliminated otherwise (20.8, 20.82, 20.83, 20.85).
#' `withdrawal_choice()` picks among units of a type: those at 75% or more, or
#' the strongest if there is none (20.81, 20.82). `voluntary_withdrawal_points()`
#' scores a battalion withdrawn by choice (64.75). `benghazi_diversion_ok()`
#' tests the Axis reinforcements that land at Benghazi and not at Tripoli: one
#' battalion or two companies with up to ten truck points, while no Commonwealth
#' combat unit is at or west of Mersa Matruh, the port is at level three or
#' better and the stacking limit holds (20.15). `arrival_place()` names where
#' reinforcements and replacement points come in: Commonwealth units in Cairo,
#' Layforce and the tanks of the Tiger convoy in Alexandria, returning units and
#' points of the production in Cairo or Alexandria (20.14, 20.76), Axis units in
#' Tripoli (20.15).
#'
#' @inheritSection game_actions Units out of play
#' @param nation Nation.
#' @param toe,max_toe Strength and maximum strength.
#' @param turn Game-turn.
#' @param in_base Whether the unit is in Cairo or Alexandria.
#' @param weeks Game-turns since the withdrawal.
#' @param returned Whether the battalion came back.
#' @param id_code Letter code of the unit type.
#' @param anti_armor Anti-armor rating of the unit.
#' @param tank Model of the tank point.
#' @param infantry_division Whether the unit is assigned to an infantry division.
#' @param state A game.
#' @param unit,replacement Unit numbers or names of the recce or infantry unit and
#'   the tank or infantry points.
#' @param attack,defence Close assault ratings of the battalion.
#' @param share Strength of each unit as a share of its maximum.
#' @param battalions,companies,truck_points What is diverted.
#' @param commonwealth_west Whether a Commonwealth land combat unit is at or west
#'   of Mersa Matruh.
#' @param port_level Efficiency level of Benghazi.
#' @param stacking_ok Whether the units fit the stacking limit there.
#' @param what `"unit"`, `"Layforce"`, `"Tiger convoy"`, `"returning unit"` or
#'   `"production"`.
#'
#' @returns A tibble, numbers or a logical; `upgrade_recce_unit()` and
#'   `upgrade_infantry_unit()` a game.
#' @family reinforcements
#' @export
#' @examples
#' upgrade_recce("German")
#' recce_upgrade_ok("German", "gg", tank = "Pz II", turn = 40)
#' upgrade_infantry_cost(6, turn = 92)
#' withdrawal_ok(toe = 5, max_toe = 8)
#' withdrawal_choice(c(0.5, 0.8, 0.9))
#' voluntary_withdrawal_points(weeks = 9)
#' benghazi_diversion_ok(battalions = 1, truck_points = 10)
#' arrival_place("Commonwealth", "Tiger convoy")
#' game <- game_new(example_map(), turn = 40, strict = FALSE) |>
#'   add_custom_unit("Aufkl", "German", "C2102", strength_of("ff", 6, "German"),
#'                   category = "recce") |>
#'   add_custom_unit("Pz II points", "German", "C2102", strength_of("Pz II", 2),
#'                   category = "replacement", stacking = 0) |>
#'   edit_unit("Aufkl", max_toe = 8) |>
#'   edit_unit("Pz II points", training = 6) |>
#'   upgrade_recce_unit("Aufkl", "Pz II points")
#' game$strength[, c("model", "toe", "anti_armor", "close_assault_attack")]
#' tail(game_log(game), 1)
#' rifles <- game_new(example_map(), turn = 87, strict = FALSE) |>
#'   add_custom_unit("Rifles", "Commonwealth", "C2102", strength_of("n", 5, "Commonwealth")) |>
#'   add_custom_unit("Drafts", "Commonwealth", "C2102", strength_of("m", 6, "Commonwealth"),
#'                   category = "replacement", stacking = 0) |>
#'   upgrade_infantry_unit("Rifles", "Drafts")
#' rifles$strength[, c("model", "toe", "close_assault_attack", "close_assault_defense")]
upgrade_recce <- function(nation = "German") {
  tibble(points = list(switch(nation, Commonwealth = "Stuart M3", German = "Pz II", Italian = c("M11/39", "L 6/40", "Autoblinda 41"))),
         anti_armor = 1, close_assault_attack = 3)
}

# 16.11, 20.53: the tanks that the rules call light or let a reconnaissance unit take.
light_tanks <- c("CV 33 (L3/35)", "L 6/40", "M 11/39", "Mark VI Light", "Stuart M3", "Pz I", "Pz II")

#' @rdname upgrade_recce
#' @export
upgrade_infantry_unit <- function(state, unit, replacement) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  from <- unit_in_play(state, replacement)
  require_step(state, "reorganization", me$side)
  require_rule(me$hex == from$hex, "20.41", "The points must be in the hex of the unit.")
  own <- which(state$strength$unit_id == me$unit_id & state$strength$class == "infantry" & state$strength$toe > 0)
  source <- strength_in(state, from$unit_id) |> filter(.data$toe > 0)
  toe <- sum(state$strength$toe[own])
  rated <- length(own) > 0 && all(state$strength$close_assault_attack[own] %in% 1 & state$strength$close_assault_defense[own] %in% 2)
  cost <- if (rated && me$nation == "Commonwealth" && me$category == "infantry") upgrade_infantry_cost(toe, state$clock$turn) else NA_real_
  require_rule(!is.na(cost), "20.77", paste(me$name, "may not be upgraded: Commonwealth infantry rated 1/2, from July 1942."))
  require_rule(nrow(source) > 0 && source$class[1] == "infantry" && source$toe[1] >= cost, "20.77",
               paste(me$name, "needs", cost, "infantry points, for all its strength points at once."))
  state$strength$close_assault_attack[own] <- 2
  state |>
    set_mark(me$unit_id, "infantry upgraded", 1, "game") |>
    lose_toe(from$unit_id, cost) |>
    note("20.77", me$name, " is upgraded to 2/2 with ", cost, " infantry points")
}

#' @rdname upgrade_recce
#' @export
upgrade_infantry_cost <- function(toe = 6, turn = 92, attack = 1, defence = 2) {
  if (turn >= date_turn(1942, 7, 1) && attack == 1 && defence == 2) toe else NA_real_
}

#' @rdname upgrade_recce
#' @export
recce_upgrade_ok <- function(nation = "German", id_code = "gg", anti_armor = 0, tank = "Pz II", infantry_division = FALSE, turn = 40) {
  codes <- list(Commonwealth = c("hh", "jj", "kk", "ll", "mm", "nn", "pp", "qq", "rr", "ss", "tt"), German = c("ff", "gg"), Italian = "ww")
  allowed <- unlist(upgrade_recce(nation)$points)
  light <- nation == "Italian" && str_detect(tank, "(?i)recce|armou?red car")
  id_code %in% codes[[nation]] && anti_armor == 0 && !(nation == "Commonwealth" && infantry_division) &&
    (str_remove_all(tank, " ") %in% str_remove_all(allowed, " ") || light) && turn >= as.numeric(ruling("F26"))
}

#' @rdname upgrade_recce
#' @export
upgrade_recce_unit <- function(state, unit, replacement) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  from <- unit_in_play(state, replacement)
  require_step(state, "reorganization", me$side)
  require_rule(me$hex == from$hex, "20.41", "The points must be in the hex of the unit.")
  source <- strength_in(state, from$unit_id) |> filter(.data$toe > 0)
  own <- which(state$strength$unit_id == me$unit_id & state$strength$class %in% c("recce", "tank"))
  parent <- state$units[match(me$assigned_to, state$units$unit_id), ]
  division <- me$nation == "Commonwealth" && parent$stacking %in% 5:9 && !str_detect(parent$name %|NA|% "", "(?i)armou?r")
  code <- if (is.na(me$id_code)) upgrade_codes(me$nation)[1] else me$id_code
  fits <- me$category == "recce" && nrow(source) > 0 && length(own) > 0 &&
    recce_upgrade_ok(me$nation, code, min(coalesce(state$strength$anti_armor[own], 0)), source$model[1], division, state$clock$turn)
  require_rule(fits, "20.51", paste(me$name, "may not be upgraded with these points."))
  require_rule(from$training >= training_stages("tank"), "20.43", "The points need training.")
  have <- sum(strength_in(state, me$unit_id)$toe)
  state$strength$anti_armor[own] <- 1
  state$strength$close_assault_attack[own] <- 3
  if (have < me$max_toe) state$strength$toe[own[1]] <- state$strength$toe[own[1]] + 1
  state |>
    lose_toe(from$unit_id, 1) |>
    note("20.52", me$name, " is upgraded with one point of ", source$model[1])
}

upgrade_codes <- function(nation) switch(nation, Commonwealth = "hh", German = "ff", "ww")

#' @rdname upgrade_recce
#' @export
withdrawal_choice <- function(share = c(0.5, 0.8)) {
  ready <- which(share >= 0.75)
  if (length(ready) > 0) ready else which.max(share)
}

#' @rdname upgrade_recce
#' @export
benghazi_diversion_ok <- function(battalions = 1, companies = 0, truck_points = 0, commonwealth_west = FALSE, port_level = 3,
                                  stacking_ok = TRUE) {
  small <- (battalions == 1 && companies == 0) || (battalions == 0 && companies <= 2)
  small && truck_points <= 10 && !commonwealth_west && port_level >= 3 && stacking_ok
}

#' @rdname upgrade_recce
#' @export
withdrawal_ok <- function(toe = 6, max_toe = 8, in_base = TRUE) in_base && toe >= 0.75 * max_toe

#' @rdname upgrade_recce
#' @export
voluntary_withdrawal_points <- function(weeks = 1, returned = FALSE) if (returned) -2 else min(3, 0.5 * weeks)

#' @rdname upgrade_recce
#' @export
arrival_place <- function(nation = "Commonwealth", what = c("unit", "Layforce", "Tiger convoy", "returning unit", "production")) {
  what <- arg_match(what)
  if (nation != "Commonwealth") return("Tripoli")
  switch(what, unit = "Cairo", Layforce = , `Tiger convoy` = "Alexandria", c("Cairo", "Alexandria"))
}
