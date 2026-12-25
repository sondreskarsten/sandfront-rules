#' Calendar
#'
#' A game-turn is a week of a four-week month. Game-turn 1 is the third week of
#' September 1940. `turn_season()` follows the errata to 29.1; the two sources on
#' the end of spring differ in the third weeks of March and June, where ruling F42
#' is needed.
#'
#' @param turn Game-turn, 1 to 111.
#' @param year,month,week Date to convert.
#'
#' @returns `turn_date()` returns a tibble, `date_turn()` game-turns and
#'   `turn_season()` season names.
#' @family sequence of play
#' @export
#' @examples
#' turn_date(c(1, 35, 111))
#' date_turn(1941, 6, 1)
#' turn_season(30)
turn_date <- function(turn = 1) {
  weeks <- turn + 1
  months <- 8 + weeks %/% 4
  tibble(turn = turn, year = 1940 + months %/% 12, month = months %% 12 + 1, week = weeks %% 4 + 1)
}

#' @rdname turn_date
#' @export
date_turn <- function(year = 1940, month = 9, week = 3) {
  ((year - 1940) * 12 + month - 9) * 4 + week - 2
}

#' @rdname turn_date
#' @export
turn_season <- function(turn = 1) {
  pmap_chr(turn_date(turn), \(turn, year, month, week) {
    point <- month + week / 10
    if (point %in% c(3.3, 6.3)) {
      late <- ruling("F42") == "B"
      return(if (point == 3.3) (if (late) "winter" else "spring") else (if (late) "spring" else "summer"))
    }
    if (point > 3.3 && point < 6.3) "spring"
    else if (point > 6.3 && point < 9.3) "summer"
    else if (point >= 9.3 && point < 12.3) "fall"
    else "winter"
  })
}

#' Initiative
#'
#' `initiative_rating()` gives a side's rating (7.2). `initiative()` adds a die to
#' each rating and rolls again on a tie (7.14). In a game-turn in which Rommel
#' has been recalled to Germany the Axis rating is 3 (31.0).
#'
#' @param side `"commonwealth"` or `"axis"`.
#' @param turn Game-turn.
#' @param rommel Whether the Rommel counter is on the maps.
#' @param germans Whether German land combat units are on the maps.
#' @param raid_effect Whether a raid on Rommel holds the Axis rating at 3 (27.92).
#' @param rolls Dice, two for each attempt, Commonwealth first.
#' @param recalled Whether Rommel is in Germany this game-turn (31.0).
#'
#' @returns `initiative_rating()` a number, `initiative()` the side with the
#'   initiative.
#' @family sequence of play
#' @export
#' @examples
#' initiative_rating("axis", rommel = TRUE)
#' initiative(turn = 50, rommel = TRUE, germans = TRUE, rolls = c(6, 2))
initiative_rating <- function(side = "commonwealth", turn = 1, rommel = FALSE, germans = FALSE, raid_effect = FALSE, recalled = FALSE) {
  if (side == "commonwealth") return(if (turn <= 42) 3 else if (turn <= 90) 4 else 5)
  if (recalled) return(3)
  if (raid_effect) return(min(3, if (germans || rommel) 3 else 1))
  if (rommel) 6 else if (germans) 3 else 1
}

#' @rdname initiative_rating
#' @export
initiative <- function(turn = 1, rommel = FALSE, germans = FALSE, raid_effect = FALSE, rolls = roll_d6(40), recalled = FALSE) {
  ratings <- c(initiative_rating("commonwealth", turn),
               initiative_rating("axis", turn, rommel, germans, raid_effect, recalled))
  totals <- matrix(rolls, nrow = 2) + ratings
  decided <- which(totals[1, ] != totals[2, ])
  if (length(decided) == 0) return(NA_character_)
  if (totals[1, decided[1]] > totals[2, decided[1]]) "commonwealth" else "axis"
}

#' Weather
#'
#' Weather is found for each operations stage and is normal, hot, a sandstorm or a
#' rainstorm, by season and part of the map (29.0). `weather_roll()` reads the
#' weather for the season (29.6, 29.61) and, for storms, the map sections hit
#' (29.7); the player with the initiative rolls. `weather_at()` gives the weather
#' in a hex: hot weather is everywhere (29.31), storms spare the other sections
#' (29.41, 29.51), sandstorms the Nile delta, and Malta, Italy, Sicily, Crete and
#' the Tripoli and Tunis boxes never have weather, while the Commonwealth bases off
#' map E have the weather of that map (29.1). `storm_at_sea()` tells whether a
#' storm reaches the sea hexes: a rainstorm does, a sandstorm stops at the coast
#' (29.46, 29.52). `weather_effects()` lists what the weather does. Normal weather
#' does nothing (29.2). Hot weather adds water to construction (29.32), shifts the
#' breakdown column one to the right (29.33), takes 5% of fuel and water (29.34)
#' and doubles the water that units need (29.35). A sandstorm stops construction
#' (29.42) and flying (29.43), doubles movement costs (29.44), shifts the breakdown
#' column for a unit that spent half its capability points of the phase in it (29.45) and may
#' damage planes on the ground (29.47). A rainstorm stops flying (29.52) and
#' construction (29.54), refills depleted wells (29.53), closes wadis and bars
#' their water (29.55), turns roads into tracks (29.56), closes rivers without a
#' bridge (29.57) and the delta off the roads (29.58). `hot_weather_loss()` is
#' the loss of 29.34 for one holding: nothing from wells and oases and nothing from
#' what a unit is using.
#'
#' @param turn Game-turn.
#' @param roll Two dice, 11 to 66.
#' @param location Die for the map sections.
#' @param weather A result of `weather_roll()`.
#' @param hex Hex names.
#' @param terrain Terrain of the hexes, needed for delta hexes.
#' @param kind A kind of weather.
#' @param amount Fuel or water points.
#' @param source `"dump"`, `"truck"`, `"well"`, `"oasis"` or `"in use"`.
#'
#' @returns `weather_roll()` a list with `kind` and `sections`, `weather_at()` a
#'   character vector, `weather_effects()` a list, `storm_at_sea()` a logical and
#'   `hot_weather_loss()` a number.
#' @family sequence of play
#' @export
#' @examples
#' storm <- weather_roll(turn = 5, roll = 58, location = 2)
#' storm
#' weather_at(storm, c("C4807", "E1829"))
#' weather_effects("hot")$breakdown_shift
#' storm_at_sea("sandstorm")
#' hot_weather_loss(200, "dump")
weather_roll <- function(turn = 1, roll = roll_d66(), location = roll_d6()) {
  kind <- chart_result("29.61", turn_season(turn), 1, roll)
  sections <- if (kind %in% c("sandstorm", "rainstorm")) {
    str_remove_all(charts[["29.7"]]$rows[[location]][[2]], "\\*") |> str_split_1(",")
  } else {
    LETTERS[1:5]
  }
  list(kind = kind, sections = sections)
}

#' @rdname weather_roll
#' @export
weather_at <- function(weather = weather_roll(), hex = "C4807", terrain = "clear") {
  known <- str_detect(hex, "^[A-E]\\d{4}$")
  section <- if_else(hex %in% off_map_fields, "E", str_sub(hex, 1, 1))
  inside <- section %in% weather$sections
  spared <- weather$kind == "sandstorm" & (terrain %in% c("delta", "sea") | inside & is_sea(hex))
  if_else((known | section == "E") & inside & !spared, weather$kind, "normal")
}

# The weather in hexes of a game, with the terrain that a sandstorm spares (29.41).
weather_over <- function(state, hex) {
  ground <- if_else(hex %in% state$map$hexes$hex, state$map$hexes$terrain[match(hex, state$map$hexes$hex)], "clear")
  weather_at(state$weather, hex, ground)
}

#' @rdname weather_roll
#' @export
weather_effects <- function(kind = "normal") {
  storm <- kind %in% c("sandstorm", "rainstorm")
  list(
    movement_multiplier = if (kind == "sandstorm") 2 else 1,
    breakdown_shift = if (kind == "hot") 1 else 0,
    storm_breakdown_share = if (kind == "sandstorm") 0.5 else NA_real_,
    water_multiplier = if (kind == "hot") 2 else 1,
    evaporation = if (kind == "hot") 0.05 else 0,
    construction_water = if (kind == "hot") 10 else 0,
    construction = !storm,
    flying = !storm,
    patrols = !storm,
    field_repair = !storm,
    grounded_planes_at_risk = kind == "sandstorm",
    roads_as_tracks = kind == "rainstorm",
    wells_refill = kind == "rainstorm",
    wadi_water = kind != "rainstorm",
    wadis_need_road = kind == "rainstorm",
    rivers_need_bridge = kind == "rainstorm",
    delta_needs_road = kind == "rainstorm"
  )
}

#' @rdname weather_roll
#' @export
storm_at_sea <- function(kind = "rainstorm") kind == "rainstorm"

#' @rdname weather_roll
#' @export
hot_weather_loss <- function(amount = 100, source = "dump", kind = "hot") {
  if (source %in% c("well", "oasis", "in use") || !is.finite(amount)) return(0)
  floor_safe(amount * weather_effects(kind)$evaporation)
}
