#' Construction and demolition
#'
#' Fortifications, minefields, air and repair facilities, roads, railroads and
#' dumps are built by units under engineers with time and supplies (24.0, 24.1).
#' `construction_plan()` gives supplies, stages and unit requirements for a project
#' (24.17, 24.75). Text and chart disagree on seven projects; they need ruling F37.
#' Hot weather adds ten water points for each site except dumps (24.2, 24.21,
#' 29.32), and the crew still eats and drinks as usual (24.14).
#' `construction_site_ok()` checks terrain, enemy control and what the hex already
#' holds: minefields in clear, gravel or rough hexes, one to a hex and never in a
#' major city or an enemy-controlled hex (24.3, 24.35, 24.36); new fortifications
#' outside the barred terrain and outside enemy zones of control, while lost levels
#' are rebuilt even there (24.44, 24.45) and nothing else is built where a
#' fortification is under way (24.46); airfields and strips on their terrain,
#' flying boat facilities on the coast (24.7, 24.71, 24.73); temporary repair
#' facilities in a major city or village, not under enemy control, although any
#' repair facility is rebuilt or dismantled there (24.8, 24.81, 24.85, 24.87); no
#' road or railroad hex under enemy control (24.55, 24.65).
#' `construction_crew_ok()` checks the units (24.31, 24.42, 24.61, 24.72 with
#' errata, 24.82); units that do not build have no effect (24.24).
#' `construction_done()` counts stages: a stage with a storm in the hex, a pinned
#' crew or a crew that spent capability points does not count (24.12, 24.22, 24.23,
#' 29.42, 29.54), and a crew may always stop (24.16). A minefield takes one stage
#' (24.32), a fortification level three (24.42), an airfield or basin three and a
#' strip or alighting area one (24.74). `demolition_plan()` is the counterpart from
#' chart 24.18, with the 120 stores and 25 fuel points that a dismantled repair
#' facility returns (24.86) and the destruction of railroad hexes (24.66).
#'
#' @param project One of the names in `construction_projects()`.
#' @param weather Weather in the hex.
#' @param terrain Terrain of the hex.
#' @param place Place in the hex.
#' @param coastal Whether the hex is coastal.
#' @param enemy_zoc Whether the hex is enemy-controlled.
#' @param rebuild Whether destroyed levels are rebuilt.
#' @param existing Kinds of works already in the hex.
#' @param in_progress Projects under way in the hex.
#' @param crew A tibble with `kind` (`"engineer battalion"`, `"engineer company"`,
#'   `"engineer hq"`, `"sgsu"`, `"infantry"`, `"railroad"`, `"road construction"`,
#'   `"other"`), `nation` and `toe`; `foot` marks an engineering unit that is also an
#'   infantry battalion, such as the Pioneers.
#' @param stages_worked Logical vector, whether each stage counted.
#' @param target One of the names in `demolition_plan()`.
#'
#' @returns `construction_projects()` and `demolition_plan()` tibbles,
#'   `construction_plan()` a one-row tibble, the others logicals.
#' @family repair and construction
#' @export
#' @examples
#' construction_projects()
#' construction_plan("fortification")
#' construction_site_ok("fortification", "clear")
#' construction_site_ok("minefield", "clear", existing = "minefield")
#' construction_crew_ok("fortification", tibble::tibble(
#'   kind = c("engineer company", "infantry"), nation = "Commonwealth", toe = c(1, 4)
#' ))
#' construction_done("fortification", c(TRUE, TRUE, FALSE, TRUE))
#' demolition_plan("port of Benghazi")
construction_plan <- function(project = "fortification", weather = "normal") {
  row <- filter(construction_projects(), .data$project == .env$project)
  if (nrow(row) == 0) abort(paste0("Unknown project: ", project, "."))
  if (row$disputed) row <- filter(disputed_projects(), .data$project == .env$project, .data$source == ruling("F37"))
  extra <- if (project %in% c("dump", "dummy dump")) 0 else weather_effects(weather)$construction_water
  row |> transmute(project = .data$project, stores = .data$stores, ammunition = .data$ammunition, fuel = .data$fuel,
                   water = extra, stages = .data$stages, cp = .data$cp)
}

#' @rdname construction_plan
#' @export
construction_projects <- function() {
  tribble(
    ~project, ~stores, ~ammunition, ~fuel, ~stages, ~cp, ~disputed, ~case,
    "fortification", 30, 0, 0, 3, 0, FALSE, "24.4",
    "rebuild fortification", 30, 0, 0, 3, 0, FALSE, "24.45",
    "minefield", 15, 15, 0, 1, 0, FALSE, "24.33",
    "dummy minefield", 3, 0, 0, 1, 0, FALSE, "24.34",
    "railroad", 1, 0, 0, NA, 0, TRUE, "24.62",
    "rebuild railroad", 1, 0, 0, 1, 0, FALSE, "24.63",
    "road", 2, 0, 0, 1, 0, FALSE, "24.54",
    "temporary repair facility", 250, 0, NA, NA, 0, TRUE, "24.83",
    "rebuild repair facility", 50, 0, NA, 1, 0, TRUE, "24.84",
    "dismantle repair facility", 0, 0, 0, 1, 0, FALSE, "24.86",
    "destroy railroad", 0, 0, 0, 1, 0, FALSE, "24.66",
    "pipeline", 10, 0, 0, 1, 0, FALSE, "24.17",
    "airfield", 100, 0, 50, 3, 0, FALSE, "24.74",
    "landing strip", 20, 0, 10, 1, 0, FALSE, "24.74",
    "rebuild airfield", 20, 0, 10, 1, 0, FALSE, "24.76",
    "flying boat basin", 50, 0, 25, 3, 0, FALSE, "24.74",
    "alighting area", 10, 0, 10, 1, 0, FALSE, "24.74",
    "block Tobruk", 25, 50, 0, 1, 0, FALSE, "24.17",
    "block port", 10, 25, 0, 1, 0, FALSE, "24.17",
    "dump", NA, 0, 0, 0, 3, TRUE, "24.9",
    "dummy dump", 0, 0, 0, 0, NA, TRUE, "24.9"
  )
}

disputed_projects <- function() {
  tribble(
    ~source, ~project, ~stores, ~ammunition, ~fuel, ~stages, ~cp,
    "A", "railroad", 1, 0, 0, 2, 0,
    "B", "railroad", 1, 0, 0, 1, 0,
    "A", "temporary repair facility", 250, 0, 150, 3, 0,
    "B", "temporary repair facility", 250, 0, 50, 1, 0,
    "A", "rebuild repair facility", 50, 0, 30, 1, 0,
    "B", "rebuild repair facility", 50, 0, 10, 1, 0,
    "A", "dump", 20, 0, 0, 0, 3,
    "B", "dump", 10, 0, 0, 0, 3,
    "A", "dummy dump", 0, 0, 0, 0, 3,
    "B", "dummy dump", 0, 0, 0, 0, 2
  )
}

#' @rdname construction_plan
#' @export
construction_site_ok <- function(project = "fortification", terrain = "clear", place = NA, coastal = FALSE,
                                 enemy_zoc = FALSE, rebuild = FALSE, existing = character(), in_progress = character()) {
  in_zoc_ok <- project %in% c("rebuild fortification", "rebuild repair facility", "dismantle repair facility", "destroy railroad") ||
    (rebuild && project == "fortification")
  if (enemy_zoc && !in_zoc_ok) return(FALSE)
  if (any(in_progress %in% c("fortification", "rebuild fortification")) &&
      !project %in% c("block port", "block Tobruk", "flying boat basin", "alighting area")) return(FALSE)
  by_source <- function(text, chart) {
    if (terrain %in% text && terrain %in% chart) return(TRUE)
    if (!terrain %in% text && !terrain %in% chart) return(FALSE)
    terrain %in% if (ruling("F37") == "A") text else chart
  }
  switch(
    project,
    `rebuild fortification` = TRUE,
    fortification = if (rebuild) TRUE else {
      all <- c("clear", "gravel", "salt marsh", "heavy vegetation", "rough", "mountain", "delta", "desert", "major city", "swamp")
      by_source(setdiff(all, c("mountain", "salt marsh", "desert", "major city", "delta")),
                setdiff(all, c("salt marsh", "delta", "major city")))
    },
    minefield = ,
    `dummy minefield` = !place %in% "major city" && !any(c(existing, in_progress) %in% c("minefield", "dummy minefield")) &&
      by_source(c("clear", "gravel", "rough"), c("clear", "gravel", "salt marsh")),
    airfield = ,
    `landing strip` = ,
    `rebuild airfield` = by_source(c("clear", "rough", "major city", "desert", "gravel"), c("clear", "major city", "desert", "gravel")),
    `flying boat basin` = ,
    `alighting area` = isTRUE(coastal),
    `temporary repair facility` = place %in% c("major city", "village") && !"temporary repair facility" %in% c(existing, in_progress),
    `dismantle repair facility` = "temporary repair facility" %in% existing,
    TRUE
  )
}

#' @rdname construction_plan
#' @export
construction_crew_ok <- function(project = "fortification", crew = tibble(kind = "engineer battalion", nation = "Commonwealth", toe = 1)) {
  engineers <- crew$kind %in% c("engineer battalion", "engineer company", "engineer hq")
  battalion <- crew$kind == "engineer battalion"
  company <- crew$kind == "engineer company"
  allied_hq <- crew$kind == "engineer hq" & crew$nation == "Commonwealth"
  allied_sgsu <- crew$kind == "sgsu" & crew$nation == "Commonwealth"
  strong <- crew$toe >= 3
  infantry <- (crew$kind == "infantry" | battalion) & strong
  foot <- (crew$kind == "infantry" | (crew[["foot"]] %||% FALSE)) & strong
  switch(
    project,
    fortification = ,
    `rebuild fortification` = any(engineers) && any(foot) && sum(engineers | foot) >= 2,
    minefield = ,
    `dummy minefield` = any(battalion | company | allied_hq),
    railroad = any(crew$kind == "railroad"),
    `rebuild railroad` = any(battalion | company | allied_hq | crew$kind == "railroad"),
    `destroy railroad` = any(engineers | infantry | crew$kind == "railroad"),
    road = any(engineers | infantry | crew$kind == "road construction"),
    airfield = ,
    `flying boat basin` = any(battalion | allied_sgsu | allied_hq),
    `landing strip` = ,
    `alighting area` = ,
    `rebuild airfield` = any(battalion | company | crew$kind == "sgsu" | allied_hq),
    pipeline = ,
    `block Tobruk` = ,
    `block port` = any(battalion | allied_hq),
    dump = ,
    `dummy dump` = any(crew$toe >= 1),
    any(engineers)
  )
}

#' @rdname construction_plan
#' @export
construction_done <- function(project = "fortification", stages_worked = TRUE) {
  sum(stages_worked) >= construction_plan(project)$stages
}

#' @rdname construction_plan
#' @export
demolition_plan <- function(target = NULL) {
  plans <- tribble(
    ~target, ~crew, ~stages, ~ammunition, ~stores, ~returned_stores, ~returned_fuel,
    "dummy minefield", "any unit", 1, 0, 0, 0, 0,
    "minefield", "any engineers, or a tank battalion with 6 TOE of Scorpions", 1, 0, 0, 0, 0,
    "railroad", "any engineers, or infantry of 3 TOE", 1, 0, 0, 0, 0,
    "temporary repair facility", "any engineers", 1, 0, 0, 120, 25,
    "pipeline", "engineer headquarters, or any unit of 1 TOE", 1, 0, 0, 0, 0,
    "port of Tobruk", "engineer battalion or Allied engineer headquarters", 1, 25, 10, 0, 0,
    "port of Benghazi", "two engineer battalions or Allied engineer headquarters", 1, 100, 50, 0, 0,
    "other port", "engineer battalion or Allied engineer headquarters", 1, 50, 25, 0, 0
  )
  if (is.null(target)) plans else filter(plans, .data$target == .env$target)
}

#' Road and rail work
#'
#' Roads exist where the map shows an unfinished stretch, and bombed road hexes may
#' be rebuilt; nobody invents a road (24.5, 24.51). Until then such a hex is a track
#' (24.52). `work_hexes()` gives the hexes that a crew builds or rebuilds in one
#' construction segment: one for an infantry battalion of three points, an engineer
#' company or an engineer headquarters, three, the hex occupied and two next to
#' it, for an engineer battalion or a company or headquarters with such infantry
#' (24.53); three destroyed railroad hexes for any engineer unit (24.63); one hex
#' of new track for two railroad companies together, and half of one for a single
#' company (24.62). `road_work_ok()` and `rail_work_ok()` apply the limits on the
#' hex: an unfinished or destroyed road hex (24.51), not under enemy control
#' (24.55); for track, not enemy-controlled or enemy-occupied (24.65), only the
#' line from Mersa Matruh towards Tobruk, hex after hex from the railhead with none
#' skipped (24.6, 24.67), and never the dead line from Benghazi to Barce (24.6).
#' `work_stores()` is the supply for the hexes: two stores for a road hex (24.54),
#' one for a railroad hex (24.64). A finished stretch is simply noted (24.56).
#'
#' @param work `"road"`, `"rebuild railroad"` or `"railroad"`.
#' @param hexes Number of hexes.
#' @param state_of_hex `"unbuilt"`, `"destroyed"` or `"open"`.
#' @param enemy_zoc,enemy_occupied Whether the hex is enemy-controlled or
#'   enemy-occupied.
#' @param next_to_railhead Whether the hex continues the finished track.
#' @param line `"Matruh-Tobruk"` or `"Benghazi-Barce"`.
#' @inheritParams construction_plan
#'
#' @returns `work_hexes()` and `work_stores()` numbers, the others logicals.
#' @family repair and construction
#' @export
#' @examples
#' work_hexes("road", tibble::tibble(kind = "engineer battalion", nation = "German", toe = 1))
#' road_work_ok("unbuilt")
#' rail_work_ok("unbuilt", next_to_railhead = FALSE)
#' work_stores("road", 3)
work_hexes <- function(work = "road", crew = tibble(kind = "engineer battalion", nation = "Commonwealth", toe = 1)) {
  battalion <- any(crew$kind == "engineer battalion")
  small <- any(crew$kind %in% c("engineer company", "engineer hq"))
  infantry <- any(crew$kind == "infantry" & crew$toe >= 3)
  if (work == "rebuild railroad") return(if (battalion || small || any(crew$kind == "railroad")) 3 else 0)
  if (work == "railroad") {
    companies <- sum(crew$kind == "railroad")
    return(if (companies >= 2) 1 else if (companies == 1) 1 / construction_plan("railroad")$stages else 0)
  }
  if (battalion || small && infantry) 3 else if (small || infantry || any(crew$kind == "road construction")) 1 else 0
}

#' @rdname work_hexes
#' @export
road_work_ok <- function(state_of_hex = "unbuilt", enemy_zoc = FALSE) state_of_hex %in% c("unbuilt", "destroyed") && !enemy_zoc

#' @rdname work_hexes
#' @export
rail_work_ok <- function(state_of_hex = "unbuilt", enemy_zoc = FALSE, enemy_occupied = FALSE, next_to_railhead = TRUE, line = "Matruh-Tobruk") {
  if (line == "Benghazi-Barce" || enemy_zoc || enemy_occupied) return(FALSE)
  state_of_hex == "destroyed" || (state_of_hex == "unbuilt" && next_to_railhead)
}

#' @rdname work_hexes
#' @export
work_stores <- function(work = "road", hexes = 1) hexes * if (work == "road") 2 else 1

#' Limits on fortifications, facilities and mines
#'
#' `max_fortification()` is the highest level a hex can have: two, and three in
#' Cairo and Alexandria (24.48, 25.12, 25.13). `fortification_step_ok()` applies
#' 24.48: one level at a time and never above that limit. `air_facility_printed()`
#' tells where an air facility exists without a counter: every hex of Cairo, Malta
#' and the off-map bases (24.77, 24.78); all others are built or given by a
#' scenario. `air_facility_rebuild()` says how a destroyed facility comes back: an
#' airfield one capacity level at a time for the price of a landing strip, the
#' others from scratch (24.76). `repair_facility_limit_ok()` allows two temporary
#' repair facilities for each player (24.85). `minefield_losses()` rolls for
#' vehicles that enter an enemy minefield without engineers: 5 or 6 costs a point
#' (26.25).
#'
#' @param place Place in the hex.
#' @param name Name of the place.
#' @param level Level now.
#' @param hex Hex or box.
#' @param facility `"airfield"`, `"landing strip"`, `"flying boat basin"` or
#'   `"alighting area"`.
#' @param held Temporary repair facilities the player has or is building.
#' @param rolls One die for each unit of battalion size or less, and one for
#'   convoy trucks.
#'
#' @returns Numbers, logicals or a text.
#' @family repair and construction
#' @export
#' @examples
#' max_fortification("major city", "Cairo")
#' fortification_step_ok(level = 2)
#' air_facility_printed("E1730")
#' air_facility_rebuild("landing strip")
#' repair_facility_limit_ok(held = 2)
#' minefield_losses(c(3, 5, 6))
max_fortification <- function(place = NA, name = NA) {
  if (place %in% "major city" && name %in% c("Cairo", "Alexandria")) 3 else 2
}

#' @rdname max_fortification
#' @export
fortification_step_ok <- function(level = 0, place = NA, name = NA) level + 1 <= max_fortification(place, name)

#' @rdname max_fortification
#' @export
air_facility_printed <- function(hex = "E1730") {
  cairo <- hex_id(unlist(locations$hex[locations$place == "Cairo"]))
  hex_id(hex) %in% c(cairo, "Cairo", "Malta", "Valletta", "Tripoli", "Tunis", "Deversoir", "Crete", "Italy", "Sicily")
}

#' @rdname max_fortification
#' @export
air_facility_rebuild <- function(facility = "airfield") if (facility == "airfield") "rebuild airfield" else facility

#' @rdname max_fortification
#' @export
repair_facility_limit_ok <- function(held = 0) held < 2

#' @rdname max_fortification
#' @export
minefield_losses <- function(rolls = roll_d6()) as.numeric(rolls >= 5)

#' Construction in a game
#'
#' `begin_construction()` opens a project in the construction segment (24.11) with
#' every check of section 24: a crew in one hex with one project (24.15), not
#' pinned (24.23) and not in a storm (24.22, 29.42, 29.54), the right units
#' ([construction_crew_ok()]), the right hex ([construction_site_ok()]), one level
#' at a time for a fortification (24.48) or the rebuilding of a lost level
#' (24.45), two temporary repair facilities for each player (24.85), a bombed
#' repair facility of a major city only after the city level is restored (24.84),
#' road and rail hexes within the reach of the crew and in the state that allows
#' work ([work_hexes()], [road_work_ok()], [rail_work_ok()]). The supplies are taken
#' from the hex at once in the logistics game (24.13, 24.33, 24.43, 24.54, 24.64,
#' 24.83). `progress_construction()` counts the stage for each project
#' ([construction_done()]), drops projects whose crew left (24.16, 24.22) and
#' finishes those that are ready: a fortification level (24.42), a real or dummy
#' minefield (24.32, 24.34), road and railroad hexes, air facilities, a temporary
#' repair facility or its dismantling for 120 stores and 25 fuel points (24.86),
#' a destroyed railroad hex (24.66). Only the Commonwealth lays new track (54.42). `stop_construction()` ends the work of units
#' by choice (24.16). Dumps are built with [build_dump()] (24.9). A friendly unit in
#' the hex does not lift the enemy zone of control for the work: 10.26 does so for
#' movement only (24.36, 24.44, 24.55, 24.65, 24.73, 24.87, chart 24.17).
#'
#' `progress_construction()` reads the capability points spent in the stage, so it
#' is called in the last step before the stage ends. [advance()] counts the stage
#' there too, but finishes the work at the start of the next construction segment
#' (24.11, 24.32, 24.42), so a new airfield or railroad hex does not serve in the
#' phases before it. A stage does not count when a
#' storm lies on the hex of the crew or on the hex worked on (24.22).
#'
#' @inheritSection game_actions Units out of play
#' @param state A game.
#' @param project A name in [construction_projects()].
#' @param units Crew, as unit numbers or names.
#' @param hexes Hexes to work on for roads and railroads; the hex of the crew if
#'   left out.
#'
#' @returns A game.
#' @family repair and construction
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("RE", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 1),
#'     category = "engineer") |>
#'   begin_construction("minefield", "RE") |>
#'   progress_construction()
#' game$works
#' stopped <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("RE", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 1),
#'                   category = "engineer") |>
#'   begin_construction("minefield", "RE") |>
#'   stop_construction("RE")
#' stopped$projects
#' tail(game_log(stopped), 1)
begin_construction <- function(state, project = "minefield", units, hexes = NULL) {
  local_rulings(state)
  require_step(state, "construction")
  crew <- units_in_play(state, units)
  hex <- crew$hex[1]
  side <- crew$side[1]
  known <- construction_projects()
  require_rule(project %in% setdiff(known$project, c("dump", "dummy dump")), "24.17", paste(project, "is no construction project."))
  require_rule(all(crew$hex == hex), "24.0", "The crew must be in one hex.")
  require_rule(!any(crew$unit_id %in% unlist(state$projects$units)), "24.15", "A unit works on one project at a time.")
  require_rule(!any(crew$pinned | crew$air_pinned), "24.23", "Pinned units may not construct.")
  spot <- state$map$hexes[match(hex, state$map$hexes$hex), ]
  weather <- weather_at(state$weather, hex, spot$terrain)
  require_rule(weather_effects(weather)$construction, "24.22", paste("There is no construction in a", weather))
  kinds <- tibble(kind = engineer_kind(crew$category, crew$stacking, crew$headquarters, crew$engineering, crew$name),
                  nation = crew$nation, toe = map_dbl(crew$unit_id, \(id) sum(strength_in(state, id)$toe)), foot = crew$category == "infantry")
  crew_case <- c(fortification = "24.42", `rebuild fortification` = "24.42", minefield = "24.31", `dummy minefield` = "24.31",
                 railroad = "24.61", `rebuild railroad` = "24.61", `destroy railroad` = "24.66", road = "24.53", airfield = "24.72",
                 `flying boat basin` = "24.72", `landing strip` = "24.72", `alighting area` = "24.72", `rebuild airfield` = "24.72",
                 `temporary repair facility` = "24.82", `rebuild repair facility` = "24.82", `dismantle repair facility` = "24.82")
  require_rule(construction_crew_ok(project, kinds), if (project %in% names(crew_case)) crew_case[[project]] else "24.17",
               paste("These units cannot work on a", project))
  require_rule(project != "railroad" || side == "commonwealth", "54.42", "The Axis lays no new track.")
  hostile <- controlled_hexes(state, other_side(side))
  foes <- unique(state$units$hex[state$units$active & state$units$side != side])
  existing <- state$works$kind[state$works$hex == hex]
  under_way <- state$projects$project[state$projects$hex == hex]
  site_case <- c(fortification = "24.44", minefield = "24.35", `dummy minefield` = "24.35", airfield = "24.73", `landing strip` = "24.73",
                 `rebuild airfield` = "24.73", `flying boat basin` = "24.73", `alighting area` = "24.73", `temporary repair facility` = "24.85",
                 `dismantle repair facility` = "24.86")
  site_ok <- construction_site_ok(project, spot$terrain, spot$place, spot$coastal, hex %in% hostile, FALSE, existing, under_way)
  require_rule(site_ok, if (any(under_way %in% c("fortification", "rebuild fortification"))) "24.46"
               else if (hex %in% hostile && project %in% c("minefield", "dummy minefield")) "24.36"
               else if (hex %in% hostile && project == "temporary repair facility") "24.87"
               else if (project %in% names(site_case)) site_case[[project]] else "24.17", paste("A", project, "may not be built in", hex))
  require_facility_site(state, project, hex)
  plan <- construction_plan(project, weather)
  needed <- plan$stages
  targets <- hex
  top <- if (spot$place %in% "major city") max_fortification(spot$place, spot$name) else 2
  if (project == "fortification") {
    require_rule(fortification_step_ok(fort_level(state, hex), spot$place, spot$name), "24.48", paste("The fortification in", hex, "is at its highest level."))
  }
  if (project == "rebuild fortification") {
    known_fort <- spot$place %in% "major city" || "fortification" %in% existing
    require_rule(known_fort && fort_level(state, hex) < top, "24.45", paste("No fortification level was lost in", hex))
  }
  if (project == "temporary repair facility") {
    held <- sum(state$works$kind == project & state$works$side == side) + sum(state$projects$project == project & state$projects$side == side)
    require_rule(repair_facility_limit_ok(held), "24.85", "A player has at most two temporary repair facilities.")
  }
  if (project == "rebuild repair facility") {
    require_rule(spot$place %in% "major city" && fort_level(state, hex) >= top, "24.84", "The city level must be restored before the repair facility.")
  }
  if (project == "rebuild airfield") {
    field <- filter(state$works, .data$hex == .env$hex, .data$kind == "airfield")
    require_rule(nrow(field) > 0 && all(field$level < field$max_level), "24.76", paste("No airfield level was lost in", hex))
  }
  if (project %in% c("road", "rebuild railroad", "railroad", "destroy railroad")) {
    targets <- unique(hex_id(hexes %||% hex))
    near <- map_lgl(targets, \(h) h == hex || hexes_adjacent(h, hex))
    if (project == "road") {
      require_rule(length(targets) <= work_hexes("road", kinds) && all(near), "24.53", "The crew cannot work on that many road hexes, or so far away.")
      require_rule(all(map_lgl(targets, \(h) line_state(state, h, "road") %in% c("unbuilt", "destroyed"))), "24.51", "Only unfinished or destroyed road hexes are built.")
      require_rule(!any(targets %in% hostile), "24.55", "No enemy-controlled road hex is built or rebuilt.")
    }
    if (project == "rebuild railroad") {
      require_rule(length(targets) <= work_hexes("rebuild railroad", kinds) && all(near), "24.63", "An engineer unit rebuilds its hex and two next to it.")
      require_rule(all(map_lgl(targets, \(h) line_state(state, h, "railroad") == "destroyed")), "24.63", "Only destroyed railroad hexes are rebuilt.")
      require_rule(!any(targets %in% c(hostile, foes)), "24.65", "No enemy-controlled or enemy-occupied railroad hex is rebuilt.")
    }
    if (project == "railroad") {
      require_rule(length(targets) == 1 && targets != hex && all(near), "24.62", "New track is laid one hex at a time, next to the crew.")
      segment <- filter(state$map$routes, .data$type == "railroad", (.data$from == hex & .data$to == targets) | (.data$from == targets & .data$to == hex))
      railhead <- any(state$map$routes$type == "railroad" & state$map$routes$state == "open" & (state$map$routes$from == hex | state$map$routes$to == hex))
      require_rule(rail_work_ok(if (nrow(segment) > 0 && all(segment$state == "unbuilt")) "unbuilt" else "open", targets %in% hostile, targets %in% foes, railhead),
                   if (targets %in% c(hostile, foes)) "24.65" else "24.67", "Track is laid from the railhead, hex after hex.")
      if (sum(kinds$kind == "railroad") >= 2) needed <- 1
    }
    if (project == "destroy railroad") {
      targets <- hex
      require_rule(line_state(state, hex, "railroad") == "open", "24.66", paste("There is no railroad to destroy in", hex))
    }
  }
  if (state$options$logistics) {
    stores <- if (project %in% c("road", "rebuild railroad", "railroad")) work_stores(project, length(targets)) else plan$stores
    state <- take_supplies(state, hex, side, plan$ammunition, plan$fuel, stores, plan$water, holder = crew$unit_id, case = "24.13")
  }
  state$projects <- bind_rows(state$projects, tibble(project = project, hex = targets, side = side, units = rep(list(crew$unit_id), length(targets)),
                                                     done = 0, needed = needed))
  note(state, "24.11", "work starts on a ", project, " in ", paste(targets, collapse = ", "))
}

line_state <- function(state, hex, type) {
  routes <- filter(state$map$routes, .data$type == .env$type, .data$from == .env$hex | .data$to == .env$hex)
  if (paste("destroyed", type) %in% state$works$kind[state$works$hex == hex] || any(routes$state == "destroyed")) return("destroyed")
  if (nrow(routes) == 0) return("none")
  if (any(routes$state == "open") || get_mark(state, hex, paste(type, "built")) > 0) "open" else "unbuilt"
}

tear_road <- function(state, hex) {
  rows <- state$map$routes$type == "road" & state$map$routes$state == "open" & (state$map$routes$from == hex | state$map$routes$to == hex)
  state$map$routes$state[rows] <- "destroyed"
  state
}

open_road <- function(state, hex) {
  state$works <- filter(state$works, !(.data$hex == .env$hex & .data$kind == "destroyed road"))
  touching <- which(state$map$routes$type == "road" & state$map$routes$state != "open" & (state$map$routes$from == hex | state$map$routes$to == hex))
  others <- if_else(state$map$routes$from[touching] == hex, state$map$routes$to[touching], state$map$routes$from[touching])
  torn <- state$works$hex[state$works$kind == "destroyed road"]
  ready <- if_else(state$map$routes$state[touching] == "destroyed", !others %in% torn, map_lgl(others, \(h) line_state(state, h, "road") == "open"))
  state$map$routes$state[touching[ready]] <- "open"
  set_mark(state, hex, "road built", 1, "game")
}

#' @rdname begin_construction
#' @export
progress_construction <- function(state) {
  local_rulings(state)
  require_step(state, c("patrol", "stage end"))
  finish_construction(count_construction(state))
}

count_construction <- function(state) {
  jobs <- state$projects
  keep <- rep(TRUE, nrow(jobs))
  for (i in seq_len(nrow(jobs))) {
    job <- jobs[i, ]
    crew <- filter(state$units, .data$unit_id %in% job$units[[1]])
    spot <- crew$hex[1]
    present <- nrow(crew) > 0 && all(crew$active) && all(crew$hex == spot) && (spot == job$hex || isTRUE(hexes_adjacent(spot, job$hex)))
    if (!present) {
      keep[i] <- FALSE
      state <- note(state, "24.22", "the ", job$project, " in ", job$hex, " is given up because the crew left")
      next
    }
    worked <- all(crew$cp_spent == 0) && !any(crew$pinned | crew$air_pinned) &&
      all(map_lgl(weather_over(state, unique(c(spot, job$hex))), \(kind) weather_effects(kind)$construction))
    jobs$done[i] <- job$done + worked
    if (!worked) state <- note(state, "24.12", "the stage does not count for the ", job$project, " in ", job$hex)
  }
  state$projects <- jobs[keep, ]
  state
}

finish_construction <- function(state) {
  ready <- state$projects$done >= state$projects$needed
  jobs <- state$projects[ready, ]
  state$projects <- state$projects[!ready, ]
  for (i in seq_len(nrow(jobs))) {
    job <- jobs[i, ]
    state <- complete_construction(state, job, state$units$hex[match(job$units[[1]][1], state$units$unit_id)])
  }
  state
}

complete_construction <- function(state, job, spot) {
  hex <- job$hex
  open_railroad <- function(from, other = c(state$map$routes$from, state$map$routes$to)) {
    routes <- state$map$routes
    rows <- routes$type == "railroad" & routes$state == from & ((routes$from == hex & routes$to %in% other) | (routes$to == hex & routes$from %in% other))
    state$map$routes$state[rows] <- "open"
    state$works <- filter(state$works, !(.data$hex == .env$hex & .data$kind == "destroyed railroad"))
    state
  }
  done <- switch(
    job$project,
    fortification = ,
    `rebuild fortification` = {
      place <- state$map$hexes[match(hex, state$map$hexes$hex), ]
      top <- if (place$place %in% "major city") max_fortification(place$place, place$name) else 2
      level <- min(fort_level(state, hex) + 1, top)
      state$works <- filter(state$works, !(.data$hex == .env$hex & .data$kind == "fortification")) |>
        bind_rows(tibble(hex = hex, kind = "fortification", level = level, max_level = top, side = job$side))
      "24.42"
    },
    minefield = ,
    `dummy minefield` = {
      state$works <- bind_rows(state$works, tibble(hex = hex, kind = "minefield", level = 1, max_level = 1, side = job$side))
      if (job$project == "dummy minefield") state <- set_mark(state, hex, "dummy minefield", 1, until = "game")
      "24.32"
    },
    road = {
      state <- open_road(state, hex)
      "24.53"
    },
    `rebuild railroad` = {
      state <- open_railroad("destroyed")
      "24.63"
    },
    railroad = {
      state <- open_railroad("unbuilt", spot)
      "24.62"
    },
    `destroy railroad` = {
      state$works <- bind_rows(state$works, tibble(hex = hex, kind = "destroyed railroad", level = 0, max_level = 1, side = job$side))
      "24.66"
    },
    `temporary repair facility` = {
      state$works <- bind_rows(state$works, tibble(hex = hex, kind = job$project, level = 1, max_level = 1, side = job$side))
      "24.83"
    },
    `rebuild repair facility` = {
      state$marks <- filter(state$marks, !(.data$subject == .env$hex & .data$mark == "facility hit"))
      "24.84"
    },
    `dismantle repair facility` = {
      state$works <- filter(state$works, !(.data$hex == .env$hex & .data$kind == "temporary repair facility"))
      back <- demolition_plan("temporary repair facility")
      state <- put_supplies(state, hex, job$side, "loose", NA_character_, stores = back$returned_stores, fuel = back$returned_fuel)
      "24.86"
    },
    NA_character_
  )
  if (is.na(done)) return(finish_project(state, job))
  note(state, done, "a ", job$project, " is finished in ", hex)
}

#' @rdname begin_construction
#' @export
stop_construction <- function(state, units) {
  local_rulings(state)
  ids <- ids_in_play(state, units)
  mine <- map_lgl(state$projects$units, \(crew) any(crew %in% ids))
  require_rule(any(mine), "24.16", "These units are not constructing.")
  stopped <- state$projects[mine, ]
  state$projects <- state$projects[!mine, ]
  note(state, "24.16", "work stops on ", paste(stopped$project, "in", stopped$hex, collapse = ", "))
}
