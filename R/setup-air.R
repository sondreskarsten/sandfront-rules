plane_names <- c(
  `CR.42` = "C.R. 42 Falco", `CR.32` = "C.R. 32", `G.50` = "G. 50 Freccia", `MC.200` = "C 200 Saetta", `MC.202` = "C 202 Folgore", `Ba.65` = "Ba 65",
  `Ba.88` = "Ba 88 Lince", `BR.20` = "B.R. 20 Cicogna", `SM.79` = "S.M. 79 Sparviero", `SM.81` = "S.M. 81 Pipistrello", `Ca.309` = "Ca 309 Ghibli",
  `Ro.37bis` = "Ro 37bis", `Z.501 (printed 2S01)` = "Cant Z. 501 Gabbiano", `Z.1007` = "Cant Z. 1007bis Alcione", `Z.1007bis` = "Cant Z. 1007bis Alcione",
  Ju87D = "Ju. 87D", Ju88 = "Ju. 88D", Ju88D = "Ju. 88D", He111 = "He. 111", Bf109E = "Bf. 109E", Bf109F = "Bf. 109F", Bf109G = "Bf. 109G", Bf110C = "Bf. 110",
  Lysander = "Lysander Mk. I", Bombay = "Bombay Mk. I", Sunderland = "Sunderland", `Blenheim I` = "Blenheim Mk. I", `Blenheim IV` = "Blenheim Mk. IV",
  `Blenheim IVF` = "Blenheim Mk. IVF", `Blenheim IV (printed IVF)` = "Blenheim Mk. IV", Gladiator = "Gladiator Mk. II", `Sea Gladiator` = "Sea Gladiator",
  `Hurricane I` = "Hurricane Mk. I", `Hurricane IIA` = "Hurricane Mk. IIA", `Hurricane IIB` = "Hurricane Mk. IIB", `Hurricane IIC` = "Hurricane Mk. IIC",
  `Hurricane IID` = "Hurricane Mk. IID", `Morane 406` = "MS406", `Potez 63/11` = "63.11 (Potez)", Valentia = "Valentia", Swordfish = "Swordfish Mk. I",
  Maryland = "167 Maryland", Tomahawk = "P-40 Tomahawk", `Kittyhawk I` = "P-40 Kittyhawk I", `Kittyhawk II` = "P-40 Kittyhawk II",
  `Kittyhawk III` = "P-40 Kittyhawk III", Boston = "Boston Mk. III", `Boston III` = "Boston Mk. III", `Mitchell II` = "B-25 Mitchell II", Albacore = "Albacore",
  Hudson = "A-28 Hudson", `Spitfire VB` = "Spitfire Mk. VB", `Spitfire VC` = "Spitfire Mk. VC", Beaufighter = "Beaufighter Mk. IF",
  `Beaufighter IC` = "Beaufighter Mk. IF", `Beaufighter VIF` = "Beaufighter Mk. VIF", `Wellington I` = "Wellington Mk. I", `Wellington IC` = "Wellington Mk. I",
  Baltimore = "A-30 Baltimore I", `Baltimore I` = "A-30 Baltimore I"
)

uncharted_planes <- c(`Hurricane IIE` = "Hurricane Mk. IID", `Wellington II` = "Wellington Mk. I", `Wellington V` = "Wellington Mk. IV",
                      `Baltimore II` = "A-30 Baltimore I", `Baltimore III` = "A-30 Baltimore I",
                      `Wellington (model not printed)` = "Wellington Mk. I")

warships <- tribble(
  ~ship, ~type, ~gun, ~aa,
  "Queen Elizabeth", "BB", 6, 12, "Valiant", "BB", 6, 12, "Barham", "BB", 6, 12,
  "York", "CA", 4, 8, "Fiji", "CA", 4, 8,
  "Arethusa", "CL", 3, 6, "Ajax", "CL", 3, 6,
  "Euryalus", "CLAA", 2, 6, "Dido", "CLAA", 2, 6, "Naiad", "CLAA", 2, 6,
  "Marne", "DD", 1, 3, "Bedouin", "DD", 1, 3, "Partridge", "DD", 1, 2, "Ledbury", "DD", 1, 2, "Lance", "DD", 1, 2,
  "Jervis", "DD", 1, 2, "Mohawk", "DD", 1, 2, "Nubian", "DD", 1, 2, "Airedale", "DD", 1, 1
)

malta_fields <- c("Luqa", "Takali", "Hal Far", "Safi")
malta_boat_fields <- c(Kalafrana = "flying boat basin", Valetta = "alighting area")
box_flak <- c(Tunis = 15, Gabes = 10, Tripoli = 26, Tripolitania = 10)
off_map_fields <- c("Abu Seier", "Ismailia", "Fayid", "Deversoir", "Kabrit", "Port Said")

# 62.33: Operation Crusader lists the Commonwealth's off-map facilities one by one: Port Said, Kabrit, and Abu Seier and Fayid
# as landing strips that serve one squadron each. F218: a facility of chart 36.53 that such a list leaves out is not there (A),
# or stays as the chart has it (B). 60.33 lists all, 61.33 and 63.33 name them as a group.
offmap_squadrons <- function(state, base) {
  top <- offmap_facility(base, state$clock$turn)$max_squadrons
  if (is.na(state$options$scenario)) return(top)
  listed <- unlist(scenario_group(state$options$scenario)$commonwealth$air_facilities)
  listed <- listed[str_detect(listed, "off-map")]
  if (length(listed) == 0 || any(str_detect(listed, "off-map (fields|facilities)"))) return(top)
  mine <- listed[str_starts(listed, fixed(base))]
  if (length(mine) == 0) return(if (ruling("F218") == "A") 0 else top)
  if (str_detect(mine[1], "one squadron")) 1 else top
}
axis_boxes <- c("Tripoli", "Sicily", "Italy", "Crete")

#' Planes, pilots and ships at the start of a scenario
#'
#' `scenario_planes()` lists the planes a scenario starts with (59.31): the type on
#' the aircraft chart, how many there are, how many of them are refitted (59.32),
#' and the base where the scenario names one (61.33, 63.33). A type the scenarios
#' name but the chart lacks takes the chart line of ruling F201. The German planes
#' of 61.42 are those of the reinforcement schedule up to game-turn 26.
#' `scenario_ships()` lists the warships: those of chart 30.6 that have arrived by
#' the start (60.45, 61.37, 62.37), the numbers of 63.36, and the San Giorgio while
#' Tobruk is Italian (30.17). `ship_arrivals()` is chart 30.6 as a table.
#'
#' [scenario_game()] places what has a fixed base, Malta and the ships. Malta gets
#' the six facilities printed on sheet A: the airfields of Luqa, Takali, Hal Far and
#' Safi, the flying boat basin of Kalafrana and the alighting area of Valetta (44.11,
#' 44.12); the starting capacity of the scenario fills the airfields in that order.
#' The four off-map boxes get the anti-aircraft points printed in them: Tunis 15,
#' Gabes 10, Tripoli 26 and Tripolitania 10 (8.87).
#' `setup_planes()` lists what the owner still places, `place_setup_planes()` puts
#' planes of one type at an air facility of the side or in an off-map box as a
#' squadron (59.33), with a ground support unit if the facility is on the map
#' (59.35), and `assign_setup_pilots()` gives the listed pilots to fighter squadrons
#' (59.34). A field takes as many squadrons as its capacity (36.12). The
#' share of German bombers that must stand in the Mediterranean (43.11 to 43.13)
#' and the tenth of the Axis planes that may be in Italy at El Alamein (63.46) are
#' checked by `axis_basing_ok()`, which the first [advance()] after set-up demands.
#' The four Axis coastal ships of the counter sheets start empty in Tripoli, in
#' Operation Crusader in Benghazi; `place_setup_ship()` puts one in another port the
#' scenario allows (60.35, 62.46, 63.45). In a game from game-turn 1 it also lets one
#' of the first cruisers and two of the first destroyers start at Valletta (note of
#' chart 30.6).
#'
#' @param name Name of a scenario.
#' @param state A game started with [scenario_game()] with `air = TRUE`.
#' @param side Side.
#' @param plane Type of plane, as on the aircraft chart.
#' @param base Hex of an air facility, or an off-map base.
#' @param count Planes to place; all that fit in one squadron if `NULL`.
#' @param squadron Name of the squadron; made from the type if `NULL`.
#' @param support Whether a ground support unit starts with the squadron.
#' @param ship Name of a coastal ship, `"A"` to `"D"`, or of a warship.
#' @param port Port.
#' @param squadrons Fighter squadrons that receive the pilots, best pilot first;
#'   the largest squadrons if `NULL`.
#'
#' @returns `scenario_planes()`, `scenario_ships()`, `ship_arrivals()` and
#'   `setup_planes()` tibbles, `axis_basing_ok()` a logical value, the others a game.
#' @family scenarios
#' @export
#' @examples
#' scenario_planes("Operation Crusader")
#' scenario_ships("Graziani's Offensive")
#' \donttest{
#' game <- scenario_game("Graziani's Offensive", air = TRUE)
#' setup_planes(game)
#' game <- place_setup_planes(game, "axis", "C.R. 42 Falco", "C4507") |>
#'   assign_setup_pilots() |>
#'   place_setup_ship("A", "Tripoli")
#' game$planes[game$planes$side == "axis", c("squadron", "base", "count", "refitted")]
#' axis_basing_ok(game)
#' ship_arrivals()
#' }
scenario_planes <- function(name = "Graziani's Offensive") {
  group <- scenario_group(name)
  listed <- function(planes, side, nation, area, base = NA_character_, all_refitted = FALSE) {
    if (length(planes) == 0) return(NULL)
    imap(planes, \(n, plane) {
      n <- unlist(n)
      tibble(side = side, nation = nation, area = area, base = base, printed = plane, plane = plane_model(plane),
             count = as.numeric(n[1]), refitted = as.numeric(if (all_refitted) n[1] else n[2]))
    }) |> list_rbind()
  }
  axis <- group$axis$air
  ours <- group$commonwealth$air
  malta <- group$commonwealth$malta
  at <- function(entry) if (isTRUE(entry$off_map)) entry$at else str_extract(if (str_detect(entry$at, "Amiriya")) "Amiriya E3212" else entry$at, "[A-E]\\d{4}$")
  rows <- bind_rows(
    listed(axis$planes_total_refitted, "axis", "Italian", if (group$group == 1) "Africa" else "Africa or Mediterranean"),
    listed(axis$italian$planes_total_refitted, "axis", "Italian", "Africa or Mediterranean"),
    listed(axis$german$planes_total_refitted, "axis", "German", if (group$group == 4) "Africa" else "Africa or Mediterranean"),
    listed(axis$german$crete_total_refitted, "axis", "German", "Crete", "Crete"),
    if (group$group == 2) german_planes_due(26),
    listed(ours$planes_total_refitted, "commonwealth", "Commonwealth", "Africa"),
    map(ours$squadrons, \(s) listed(s$planes, "commonwealth", "Commonwealth", "Africa", str_replace(at(s), "C4907", "C4807"), TRUE)) |> list_rbind(),
    map(ours$bases, \(s) listed(s$planes, "commonwealth", "Commonwealth", "Africa", at(s), TRUE)) |> list_rbind(),
    listed(malta$planes_total_refitted, "commonwealth", "Commonwealth", "Malta", "Malta"),
    listed(malta$planes_refitted, "commonwealth", "Commonwealth", "Malta", "Malta", TRUE)
  )
  filter(rows, !is.na(.data$plane), .data$count > 0)
}

plane_model <- function(name = "CR.42") {
  if (name %in% names(uncharted_planes)) return(if (ruling("F201") == "A") uncharted_planes[[name]] else NA_character_)
  if (name %in% names(plane_names)) plane_names[[name]] else if (name %in% aircraft$plane) name else NA_character_
}

german_planes_due <- function(turn = 26) {
  map(seq_len(turn), \(t) planes_arriving(t, "German")) |>
    list_rbind() |>
    summarise(count = sum(.data$this_turn), .by = "plane") |>
    mutate(side = "axis", nation = "German", area = "Africa or Mediterranean", base = NA_character_, printed = .data$plane, refitted = .data$count)
}

#' @rdname scenario_planes
#' @export
ship_arrivals <- function() {
  map(charts[["30.6"]]$arrivals, \(entry) {
    tibble(turn = entry$turn, stage = entry$stage, ship = unlist(entry[setdiff(names(entry), c("turn", "stage"))], use.names = FALSE))
  }) |>
    list_rbind() |>
    left_join(warships, by = "ship")
}

#' @rdname scenario_planes
#' @export
scenario_ships <- function(name = "Graziani's Offensive") {
  group <- scenario_group(name)
  listed <- scenario_list()
  row <- match(name, listed$name)
  due <- filter(ship_arrivals(), stage_number(.data$turn, .data$stage) <= stage_number(listed$start_turn[row], listed$start_stage[row]))
  if (group$group == 4) {
    wanted <- c(CA = group$commonwealth$fleet$heavy_cruisers, light = group$commonwealth$fleet$light_cruisers, DD = group$commonwealth$fleet$destroyers)
    due <- mutate(due, class = if_else(.data$type %in% c("CL", "CLAA"), "light", .data$type)) |>
      arrange(.data$type) |>
      filter(row_number() <= coalesce(wanted[.data$class], 0), .by = "class") |>
      select(-"class")
  }
  fleet <- transmute(due, .data$ship, .data$type, .data$gun, .data$aa, hex = "Alexandria")
  if (group$group <= 2) fleet <- bind_rows(fleet, tibble(ship = "San Giorgio", type = "SG", gun = 2, aa = 6, hex = "C4807"))
  fleet
}

start_fleet <- function(state) {
  fleet <- scenario_ships(state$options$scenario)
  for (i in seq_len(nrow(fleet))) state <- add_ship(state, fleet$ship[i], fleet$type[i], fleet$gun[i], fleet$aa[i], fleet$hex[i])
  state
}

pilots_listed <- function(state, group) {
  axis <- group$axis$air
  read <- function(pilots, nation, malta = FALSE) {
    if (length(pilots) == 0) return(NULL)
    tibble(nation = nation, malta = malta, rating = as.numeric(names(pilots)), left = as.numeric(unlist(pilots)))
  }
  german <- if (group$group == 2) pilots_arriving("German", date_turn(1941, 3, 1)) else unlist(axis$german$pilots)
  out <- bind_rows(read(axis[["pilots"]], "Italian"), read(axis[["pilots_italian"]], "Italian"), read(axis$italian$pilots, "Italian"), read(as.list(german), "German"),
                   read(group$commonwealth$air$pilots, "Commonwealth"), read(group$commonwealth$malta$pilots, "Commonwealth", TRUE))
  arrange(filter(out, .data$left > 0), desc(.data$rating))
}

start_air <- function(state, group) {
  if (!state$options$air) return(state)
  for (hex in hexes_of("Cairo")) {
    if (is.null(facility_at(state, hex))) state <- add_work(state, hex, "airfield", facility_capacity("airfield"), "commonwealth")
  }
  malta <- group$commonwealth$malta
  room <- if (identical(malta$capacity, "full")) length(malta_fields) * facility_capacity("airfield") else malta$capacity %||% malta$capacity_sgsu %||% malta$capacity_squadrons
  for (field in malta_fields) {
    level <- min(facility_capacity("airfield"), room)
    room <- room - level
    state <- add_work(state, field, "airfield", level, "commonwealth", facility_capacity("airfield"))
  }
  for (field in names(malta_boat_fields)) {
    kind <- malta_boat_fields[[field]]
    state <- add_work(state, field, kind, if (identical(malta$capacity, "full")) facility_capacity(kind) else 0, "commonwealth", facility_capacity(kind))
  }
  state <- set_mark(state, "Malta", "flak points", malta$aa_points, "game")
  flak <- tab("box_flak")
  for (i in seq_len(nrow(flak))) state <- set_mark(state, flak$key[i], "flak points", flak$points[i], "game")
  crews <- c(Italian = group$axis$air$sgsu %||% group$axis$air$sgsu_italian %||% group$axis$air$italian$sgsu, German = group$axis$air$german$sgsu %||% NA,
             Commonwealth = if (is.null(group$commonwealth$air$bases)) group$commonwealth$air$sgsu %||% NA else sum(map_dbl(group$commonwealth$air$bases, \(b) b$sgsu %||% 0)))
  state$setup_crews <- crews
  state$setup_planes <- mutate(scenario_planes(state$options$scenario), left = .data$count, left_refitted = .data$refitted)
  state$setup_pilots <- pilots_listed(state, group)
  if (group$group == 4) state <- start_alamein_fields(state)
  fixed <- filter(state$setup_planes, !is.na(.data$base))
  for (i in seq_len(nrow(fixed))) {
    entry <- fixed[i, ]
    bases <- if (entry$base == "Malta") if (entry$plane %in% flying_boats) "Malta" else malta_fields else if (entry$base == "E3212") alamein_fields(state) else entry$base
    state <- place_everywhere(state, entry, bases)
  }
  assign_setup_pilots(state)
}

alamein_fields <- function(state) {
  around <- c(hex_id("E3212"), hex_neighbours("E3212"))
  state$works$hex[state$works$kind == "airfield" & state$works$hex %in% around]
}

start_alamein_fields <- function(state) {
  around <- c(hex_id("E3212"), hex_neighbours("E3212"))
  site <- function(hex) {
    row <- match(hex, state$map$hexes$hex)
    is.na(row) || construction_site_ok("airfield", state$map$hexes$terrain[row], state$map$hexes$place[row], state$map$hexes$coastal[row])
  }
  open <- keep(around, \(h) site(h) && is.null(facility_at(state, h)) && !is_sea(h))
  have <- sum(state$works$kind == "airfield" & state$works$hex %in% around)
  for (hex in head(open, max(0, 6 - have))) state <- add_work(state, hex, "airfield", facility_capacity("airfield"), "commonwealth")
  for (hex in unique(state$setup_planes$base)) {
    kind <- if (hex %in% hex_id("E2418")) "landing strip" else "airfield"
    if (!is.na(hex) && on_map(hex) && is.null(facility_at(state, hex))) state <- add_work(state, hex, kind, facility_capacity(kind), "commonwealth")
  }
  state
}

place_everywhere <- function(state, entry, bases) {
  size <- sum(squadron_capacity(entry$nation, state$clock$turn))
  repeat {
    left <- first(setup_rows(state, entry$side, entry$plane, entry$base)$left)
    if (is.na(left)) break
    open <- keep(bases, \(b) base_room(state, b, entry$side) > 0)
    if (length(open) == 0) break
    state <- place_setup_planes(state, entry$side, entry$plane, open[1], min(left, size))
  }
  state
}

base_room <- function(state, base, side) {
  busy <- unique(state$planes$squadron[state$planes$base == base & state$planes$count > 0])
  place <- facility_at(state, base)
  if (!is.null(place)) {
    if (!place$side %in% side) return(0)
    if (base_region(base) == "Malta") return(place$level - ceiling(sum(state$planes$count[state$planes$base == base]) / 18))
    return(place$level - length(busy))
  }
  if (on_map(base)) return(0)
  if (side == "commonwealth" && base %in% off_map_fields) return(offmap_squadrons(state, base) - length(busy))
  if (side == "commonwealth" && base != "Malta") return(0)
  if (side == "axis" && !base %in% axis_boxes) return(0)
  Inf
}

setup_rows <- function(state, side, plane, base) {
  waiting <- state$setup_planes
  at <- which(waiting$side == side & waiting$plane == plane & waiting$left > 0)
  rows <- pick_rows(waiting, at)
  rows$row <- at
  if (length(at) == 0) return(rows)
  region <- base_region(base)
  fits <- case_when(
    !is.na(rows$base) & rows$base == "Malta" ~ region == "Malta",
    !is.na(rows$base) & rows$base == "E3212" ~ base %in% c(hex_id("E3212"), hex_neighbours("E3212")),
    !is.na(rows$base) ~ rows$base == base,
    rows$area == "Africa" ~ region %in% c("Africa", "Tripoli"),
    .default = region %in% c("Africa", "Tripoli", "Italy", "Sicily") | (region == "Crete" & state$clock$turn >= 35)
  )
  pick_rows(rows, which(fits))
}

#' @rdname scenario_planes
#' @export
setup_planes <- function(state) {
  local_rulings(state)
  state$setup_planes
}

#' @rdname scenario_planes
#' @export
place_setup_planes <- function(state, side = "axis", plane = "C.R. 42 Falco", base = "C4507", count = NULL, squadron = NULL, support = TRUE) {
  local_rulings(state)
  require_rule(setup_is_open(state), "59.33", "Planes are placed before play begins.")
  base <- if (on_map(hex_id(base))) hex_id(base) else base
  rows <- setup_rows(state, side, plane, base)
  require_rule(nrow(rows) > 0, "59.31", paste("No", plane, "is waiting to be placed that may start at", base))
  row <- rows$row[1]
  spec <- state$setup_planes[row, ]
  size <- sum(squadron_capacity(spec$nation, state$clock$turn))
  count <- count %||% min(size, spec$left)
  require_rule(count >= 1 && count <= spec$left, "59.31", paste("Only", spec$left, plane, "are left."))
  squadron <- squadron %||% paste(plane, 1 + sum(str_starts(unique(state$planes$squadron), fixed(paste0(plane, " ")))))
  held <- sum(state$planes$count[state$planes$squadron == squadron])
  require_rule(held + count <= size, "35.23", paste("A squadron holds", size, "planes."))
  if (held == 0) require_rule(base_room(state, base, side) > 0, "36.12", paste("There is no room for another squadron at", base))
  fit <- min(count, spec$left_refitted)
  state <- add_planes(state, plane, count, base, spec$nation, squadron, refitted = fit, fuelled = count)
  state$setup_planes$left[row] <- spec$left - count
  state$setup_planes$left_refitted[row] <- spec$left_refitted - fit
  state <- note(state, "59.33", squadron, " starts at ", base, " with ", count, " planes, ", fit, " refitted")
  crews <- state$setup_crews[[spec$nation]]
  have <- sum(state$units$category == "sgsu" & state$units$nation == spec$nation)
  if (support && held == 0 && on_map(base) && have < coalesce(crews, sgsu_limit(spec$nation, sum(state$planes$count[state$planes$nation == spec$nation & on_map(state$planes$base)])))) state <- add_custom_unit(state, squadron, spec$nation, base, category = "sgsu")
  state
}

#' @rdname scenario_planes
#' @export
assign_setup_pilots <- function(state, squadrons = NULL) {
  local_rulings(state)
  require_rule(setup_is_open(state), "59.34", "Pilots are assigned before play begins.")
  roster <- pilot_roster(state)
  flies <- unique(aircraft$plane[aircraft$class == "fighter"])
  open <- state$planes |>
    filter(.data$plane %in% flies, is.null(.env$squadrons) | .data$squadron %in% .env$squadrons) |>
    mutate(malta = base_region(.data$base) == "Malta", room = .data$count - map_dbl(.data$squadron, \(s) sum(roster$squadron == s)))
  pilots <- state$setup_pilots
  for (i in seq_len(nrow(pilots))) {
    while (pilots$left[i] > 0) {
      fits <- which(open$nation == pilots$nation[i] & open$malta == pilots$malta[i] & open$room > 0)
      if (length(fits) == 0) break
      pick <- fits[which.max(open$room[fits])]
      state <- enroll_pilot(state, open$squadron[pick], pilots$rating[i])
      open$room[pick] <- open$room[pick] - 1
      pilots$left[i] <- pilots$left[i] - 1
    }
  }
  state$setup_pilots <- pilots
  state
}

#' @rdname scenario_planes
#' @export
axis_basing_ok <- function(state) {
  local_rulings(state)
  mine <- filter(state$planes, .data$side == "axis", .data$count > 0, !table_squadron(.data$squadron))
  region <- base_region(mine$base)
  shares <- bomber_shares_ok(state)
  alamein <- !state$options$setup_group %in% 4 || is.na(state$options$scenario) || state$options$group == 5 ||
    share_in_italy_ok(sum(mine$count[region %in% c("Italy", "Sicily")]), sum(mine$count))
  shares && alamein
}

based_bombers <- c("He. 111", "Ju. 88D", "Fw. 200 C")

bomber_shares_ok <- function(state) {
  mine <- filter(state$planes, .data$side == "axis", .data$count > 0, .data$plane %in% based_bombers, !table_squadron(.data$squadron))
  region <- base_region(mine$base)
  in_place <- function(where) sum(mine$count[region %in% where])
  bomber_basing_ok(state$clock$turn, in_place(c("Africa", "Tripoli")), in_place(c("Italy", "Sicily")), in_place("Crete"))
}

#' Flight distance between any two bases
#'
#' `flight_distance()` measures on the map between two hexes (37.12). From a
#' Commonwealth field off the map it adds the printed distance to its entry hex
#' (36.53), and from Malta, the Tripoli boxes, Sicily, Italy and Crete the shortest
#' way over a place of charts 37.4 (37.41, 41.82). [fly_mission()] uses it when no
#' distance is given.
#'
#' @param from,to Hexes or off-map bases.
#'
#' @returns A number of hexes, `Inf` if the charts allow no direct flight.
#' @family aircraft
#' @export
#' @examples
#' flight_distance("C4807", "C4321")
#' flight_distance("Deversoir", "E3613")
#' flight_distance("Crete", "C4507")
flight_distance <- function(from = "Crete", to = "C4807") {
  name <- function(base) if (base_region(base) == "Malta") "Malta" else if (on_map(hex_id(base))) hex_id(base) else base
  ends <- c(name(from), name(to))
  field <- ends %in% off_map_fields
  if (all(on_map(ends))) return(hex_distance(ends[1], ends[2]))
  if (any(field)) {
    spot <- offmap_facility(ends[field][1])
    if (all(field)) return(if (ends[1] == ends[2]) 0 else sum(map_dbl(ends, \(e) offmap_facility(e)$distance)) + hex_distance(spot$entry_hex, offmap_facility(ends[2])$entry_hex))
    return(spot$distance + flight_distance(spot$entry_hex, ends[!field]))
  }
  if (!any(on_map(ends))) {
    if (ends[1] == ends[2] || all(ends %in% c("Crete", "Sicily", "Italy"))) return(0)
    return(coalesce(place_distance(ends[1], ends[2], "air"), Inf))
  }
  hex <- ends[on_map(ends)]
  box <- ends[!on_map(ends)]
  places <- c(Nofilia = "A2703", Benghazi = "A4827", Derna = "B5925", Tobruk = "C4807", Bardia = "C4321", `Mersa Matruh` = "D3714", Alexandria = "E3613")
  legs <- map2_dbl(places, names(places), \(at, place) coalesce(place_distance(box, place, "air"), Inf) + hex_distance(at, hex))
  min(legs)
}

coastal_fleet <- c(A = 1000, B = 1000, C = 1000, D = 2000)

coastal_start_ports <- function(group) {
  on <- locations$place[locations$port & lengths(locations$hex) > 0]
  x <- map_dbl(on, \(port) hex_xy(port_hexes(port)[1])$x)
  switch(as.character(group),
         `1` = "Tripoli",
         `3` = on[str_sub(map_chr(on, \(port) port_hexes(port)[1]), 1, 1) %in% c("A", "B", "C")],
         `4` = c("Tripoli", on[x <= hex_xy(port_hexes("Tobruk")[1])$x]),
         c("Tripoli", on))
}

start_coastal_ships <- function(state) {
  port <- if (state$options$group %in% 3) "Benghazi" else "Tripoli"
  for (ship in names(coastal_fleet)) state <- add_coastal_ship(state, ship, port, coastal_fleet[[ship]])
  state
}

berth_setup_ship <- function(state, ship, port) {
  require_rule(setup_is_open(state), "30.6", "Warships change port before play begins.")
  first <- filter(ship_arrivals(), .data$turn == 1, .data$stage == 1, .data$type != "BB")
  require_rule(state$clock$turn == 1 && ship %in% first$ship && port %in% c("Alexandria", "Valletta"), "30.6", paste(ship, "may not start at", port))
  alike <- first$ship[(first$type == "DD") == (first$type[first$ship == ship] == "DD")]
  there <- setdiff(state$ships$ship[state$ships$hex == "Valletta"], ship)
  most <- if (first$type[first$ship == ship] == "DD") 2 else 1
  require_rule(port == "Alexandria" || sum(alike %in% there) < most, "30.6", "One cruiser and two destroyers may start at Valletta.")
  state$ships$hex[state$ships$ship == ship] <- port
  note(state, "30.6", ship, " starts at ", port)
}

#' @rdname scenario_planes
#' @export
place_setup_ship <- function(state, ship = "A", port = "Benghazi") {
  local_rulings(state)
  if (ship %in% state$ships$ship) return(berth_setup_ship(state, ship, port))
  case <- c("60.35", "59.54", "62.46", "63.45", "59.54")[state$options$group]
  require_rule(setup_is_open(state), case, "Coastal ships are placed before play begins.")
  require_rule(port %in% coastal_start_ports(state$options$group), case, paste("No coastal ship starts at", port))
  require_rule(!any(port_hexes(port) %in% state$units$hex[state$units$active & state$units$side == "commonwealth"]), case, paste(port, "is held by the enemy."))
  state$supplies$hex[coastal_ship_row(state, ship)] <- port_hexes(port)[1]
  note(state, case, "coastal ship ", ship, " starts at ", port)
}
