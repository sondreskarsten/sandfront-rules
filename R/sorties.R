#' Air operations in a game
#'
#' `add_planes()` bases planes at a facility; a squadron keeps to one class of
#' plane and to the nations of 35.28 (35.21), and flying boats sit only on basins
#' and alighting areas (34.4, 36.3). `ready_planes()` refuels, refits and arms a
#' squadron (38.0). On the map this is the work of a ground support unit in the hex
#' of the base (35.17, 38.22, 38.33, 38.42), which handles no more planes in a
#' stage than its squadron may hold (38.23) and adds one to the refit die for
#' planes of another squadron (38.35). A facility readies one squadron for each
#' capacity level (36.13, 36.16, 37.24), its hex serves as the dump (36.17, 38.24)
#' and the supplies of 38.21, 38.36, 38.43, 38.44 and 38.47 are spent when the
#' logistics game is played. Each part of the work is a choice (38.25, 38.36,
#' 38.41). Off the map nothing is spent and no ground unit is needed (36.5, 43.21,
#' 44.14, 44.16). `fly_mission()` sends planes to a hex (37.0, 39.0): it checks the
#' mission against the plane (34.18, 39.15, 39.18), range (37.11, 37.21), weather
#' (37.22), fuel and refit (37.15, 38.31), bombs for a bombing mission (41.14), the
#' number of planes, which is whole here and in `assign_scramble()`, `abort_mission()` and
#' `reassign_planes()` (37.15, 35.22, 39.34), the
#' ready capacity of the squadron (35.26, 37.24), a captured plane's wait (35.27),
#' an enemy next to the base
#' (39.11), the split between strategic and land support work (39.16, 39.19) and
#' the limits of night missions (39.42, 41.34, 41.37, 41.38). A flight uses all
#' the fuel (37.16) and may be made without ammunition (37.17). The distance is
#' counted by any path (37.12); the boxes of Italy, Sicily and Crete are one stage
#' apart whatever the distance (43.14). Any number of planes and missions may go to
#' a hex (39.1, 39.17), each squadron once an operations stage for land support
#' (39.14, 40.0). A transfer is one-way, needs no refit, doubles the range and
#' leaves the plane to be refitted (42.1, 42.13, 42.14); reconnaissance and
#' transport planes need their refit like others (42.2, 42.26, 42.36). Offensive
#' patrol seeks combat, defensive patrol covers friends or a place (40.22), and a
#' patrol flown at night is given as such (39.4, 40.94, 41.4, 41.43).
#' `fight_planes()` resolves air combat in a hex (45.0) before flak and missions
#' (45.13), `fire_flak()` the fire at enemy planes over a hex after air combat and
#' flak suppression (46.0, 46.23, 40.7, 40.73), `drop_bombs()` and
#' `strafe_target()` the mission (41.0, 41.1, 41.2, 41.21, 41.22, 41.3, 40.5, 40.6).
#' Bombing destroys flak points (41.33), strafing does not (40.76), and each level
#' an air facility loses costs a tenth of the planes on its ground (41.36). In the
#' Tripoli and Tunisia boxes the port is bombed as any other and the air facility
#' only for its planes, at the distance of the air distance chart (41.82, 41.83,
#' 41.84). Truck losses are spread by taking each point from the largest holding
#' (40.62). Regular missions over a hex are resolved before night ones (41.44): `drop_bombs()`
#' refuses a night mission while planes of a regular one have still to bomb or strafe the hex.
#' A strafe-and-bomb mission bombs the target it strafes (34.34, 39.2): units for infantry, armor
#' and flak, trucks for a convoy and first line trucks, the air facility for planes.
#' Which planes of a group `fire_flak()` shoots down is drawn at random (46.0); under reading B of
#' open point F150 those without a rated pilot go first, then the pilots of the lowest rating (45.66).
#' `return_planes()` brings all planes home, no longer fuelled
#' or refitted (37.23). Bombs are spent on every flight (38.45); the TacAir only in air combat, strafing or flak
#' suppression (38.43, 40.75, 50.2).
#'
#' A bombing result against units counts battalion equivalents; tank and gun
#' battalions count two (41.31). The targets are taken in the order of `units`.
#' Strategic missions are those to a convoy lane, named `"lane 1"` to `"lane 6"`,
#' Axis raids on Malta (39.13) and Commonwealth patrols over Malta flown in the
#' strategic air phase (chart 39.5). A lane must be in use (56.14) and its
#' distance is read from chart 56.18, for planes on the map through Benghazi,
#' Derna or Tobruk (41.62, 42.52). The Axis raids Malta only after
#' [malta_raid()], with the planes the table gives (44.25, 44.27, 44.29), and its
#' losses fall on the planes in play by their share of the raid (44.28). The raid
#' bombs air facilities; ships at Valletta are left to land support missions
#' (33.0 II.D, 44.21). Planes that search for convoys are not fought (42.54), and
#' a convoy fires one flak point for each 1,000 tons in its lane (56.16).
#' Planes are refitted by their own nation's line of the table (38.35), those of
#' strategic missions in the strategic maintenance phase and the others in the
#' tactical maintenance segment, where they also return (38.32).
#'
#' A pilot is one man in one plane (40.11, 40.16): `add_planes()` and
#' [assign_pilot()] put him on the roster `state$pilots`, he flies with his
#' squadron's planes and only his plane has his rating. A pilot shot down waits
#' for the roll of [recover_planes()] (45.63, 45.66).
#'
#' In air combat the squadrons in `attacker` fight those in `defender`. Fighters
#' fight fighters first (45.18); the side with more fighters in the hex attacks,
#' the side with the initiative when they are equal (45.16). Planes on other
#' missions are screened by their fighters and may be attacked only by the
#' fighters the attacker has in excess (45.15, 45.31, 45.32): `count` planes of
#' the squadrons named, or as many as `pairing` has entries. Fighters on
#' offensive patrol with an air zone reach into the six hexes around them (40.23,
#' 45.11). At night nothing is fought unless a search found the bombers (39.44,
#' 41.47).
#'
#' No mission is flown over a hex where enemy fighters patrol until they have
#' fought or gone home (40.26, 45.13, 45.14).
#'
#' Flak fires at each target group of 46.26 in turn (46.25, 46.27): infantry,
#' reconnaissance and tank units and the point of an air facility only at
#' strafers and dive-bombers (46.16, 46.22, 36.18), ships with their flak rating
#' wherever they are (30.38). Firing units use ammunition (46.14, 40.75). Flak
#' points recorded for an off-map box or a field on Malta are added and cannot be
#' suppressed or destroyed (41.85, 44.18). Fighters that suppress flak cause no
#' losses, take light and ship points out of the fire, also over ships (40.72,
#' 40.77), and planes that the fire turns back abort against their will (39.38).
#'
#' @inheritSection game_actions Units out of play
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F51 (inferred): May planes strafe a port that is a major city? Played, reading B: yes, as part of the
#'   raid on the port. Reading A: no.
#' * F55 (inferred): Does a transfer use up the refit of a plane? Played, reading A: yes, it must be
#'   refitted before another mission (42.14). Reading B: no (38.31).
#' * F116 (inferred): Whose nation sets the modifier of the refit die? Played, reading A: that of the
#'   planes (38.35#2, #3). Reading B: that of the ground unit that refits them (note to chart
#'   38.37).
#' @param state A game.
#' @param plane Name of a plane, see [aircraft]. In a squadron of several types it
#'   names the planes that are readied or fly; if left out, the first that still
#'   waits is readied and the first at base flies (35.21).
#' @param count Number of planes.
#' @param base,hex Hex, or an off-map base.
#' @param nation Nation of the squadron.
#' @param squadron Name of the squadron.
#' @param refitted,fuelled Planes that are ready.
#' @param pilot Pilot rating, 0 to 6.
#' @param roll,rolls,dice Dice; `rolls` for flak are two rolls of 11 to 66 for each
#'   group, for air combat see [air_battle()], for returning planes two dice for
#'   each plane that must crash land.
#' @param other_squadron Whether the ground unit belongs to another squadron.
#' @param refuel,refit,arm Which parts of the maintenance are done.
#' @param by_plane Whether each waiting plane is refitted on its own roll of two dice
#'   ([refit_plane()]) and not the squadron on one die ([refit_squadron()]); `roll` then
#'   holds one roll for each waiting plane, or the dice are rolled.
#' @param mission `"CAP-O"`, `"CAP-D"`, `"bomb"`, `"strafe"`, `"strafe and bomb"`,
#'   `"mine"`, `"reconnaissance"`, `"convoy reconnaissance"`, `"flak suppression"`,
#'   `"transport"`, `"airdrop"` or `"transfer"`.
#' @param configuration Configuration of the plane, see [plane_spec()].
#' @param distance Distance flown, in hexes; that of [flight_distance()] if left out.
#' @param aim Kind of target the planes are sent against (40.52, 41.12, 30.33): a
#'   target of [bombard()] for bombers, of [strafe()] for strafers. In a game that
#'   keeps to the sequence of play every bombing and strafing mission names it.
#' @param attacker,defender Squadrons.
#' @param pairing For each attacking plane the number of the defending plane it
#'   attacks; see [match_up()].
#' @param replies For each defending plane the number of the attacking plane it fires
#'   at (45.24); the first that attacks it if left out or `NA`.
#' @param side Side that fires.
#' @param heavy Heavy flak points, which fighters cannot suppress (40.74); those of
#'   the heavy anti-aircraft guns in the hex if left out.
#' @param target Kind of target, see [bombard()] and [strafe()].
#' @param units Units under attack, by number or name; ship names for the fleet.
#' @param with Other squadrons in the same raid: bombers, and for a port also
#'   strafers (40.66).
#' @param torpedo_roll Two dice for the planes that carry torpedoes against the
#'   fleet (41.72).
#' @param night Whether the mission is flown at night.
#' @param pilots Numbers of the pilots in `state$pilots` who fly; the best free
#'   pilots of the squadron if left out (35.24, 40.16).
#' @param groups Target groups the flak fires at, in this order, named as in the
#'   log (`"day other bomb"`, `"day fighter"`, `"night low"`); all if left out
#'   (46.0, 46.27).
#' @param density `"group"` counts the bombers and transports of the group
#'   fired at for the density shift (note under chart 46.3, erratum 46.4),
#'   `"hex"` all planes on other missions over the hex (46.0). If left out the
#'   ruling on open point F115 decides: the group, or the hex under ruling B.
#' @param allocation Under ruling B of open point F114 the flak points given to
#'   each group fired at, in the order of `groups` (46.0); not used under the
#'   default ruling, where all points fire at each group (46.27). Whole strength
#'   points are taken, each fires at one group in a step and pays for that one
#'   firing (50.2). A group is fired at once in a step (46.0, 46.27).
#'
#' @returns A game.
#' @family aircraft
#' @export
#' @examples
#' game <- game_new(example_map(), air = TRUE, strict = FALSE) |>
#'   add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian")) |>
#'   add_planes("Blenheim Mk. IV", 12, "C2002", "Commonwealth", "55 Sqn") |>
#'   fly_mission("55 Sqn", "C2004", "bomb") |>
#'   drop_bombs("55 Sqn", "units", "Foot", roll = 66) |>
#'   return_planes()
#' game_log(game)
#' game$planes
#' # A ground support unit readies its squadron: refit roll of 3, all refuelled
#' ready <- game_new(example_map(), air = TRUE, strict = FALSE) |>
#'   add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn", refitted = 0, fuelled = 0) |>
#'   add_sgsu("33 Sqn", "C2002") |>
#'   ready_planes("33 Sqn", roll = 3)
#' ready$planes[, c("squadron", "count", "refitted", "fuelled", "armed")]
#' # Over the target: air combat, then flak, then the strafing itself
#' raid <- game_new(example_map(), air = TRUE, strict = FALSE) |>
#'   add_custom_unit("Flak", "German", "C2005", strength_of("Heavy (88mm Flak)", 4, "German")) |>
#'   add_custom_unit("Foot", "Italian", "C2005", strength_of("s", 6, "Italian")) |>
#'   add_planes("Bf. 109E", 3, "C2009", "German", "JG 27") |>
#'   add_planes("Hurricane Mk. I", 6, "C2002", squadron = "33 Sqn") |>
#'   fly_mission("JG 27", "C2005", "CAP-D") |>
#'   fly_mission("33 Sqn", "C2005", "strafe", aim = "infantry") |>
#'   fight_planes("JG 27", "33 Sqn", rolls = c(66, 11, 66, 66, 66, 66)) |>
#'   fire_flak("C2005", "axis", rolls = c(66, 66)) |>
#'   strafe_target("33 Sqn", "infantry", "Foot", roll = 66)
#' game_log(raid)[, c("case", "text")]
#' raid$planes[, c("squadron", "mission", "count")]
add_planes <- function(state, plane = "Hurricane Mk. I", count = 12, base = "C2002", nation = plane_spec(plane)$nation[1],
                       squadron = paste(plane, "squadron"), refitted = count, fuelled = refitted, pilot = 0) {
  local_rulings(state)
  plane_spec(plane)
  base <- hex_id(base)
  there <- filter(state$planes, .data$squadron == .env$squadron, .data$count > 0)
  if (nrow(there) > 0) {
    kinds <- map_chr(there$plane, plane_kind)
    class <- c(fighter = "fighter", transport = "transport", bomber = "bomber", `dive-bomber` = "bomber", `flying boat` = "bomber")[kinds]
    held <- if (all(is.na(class))) NA_character_ else unname(class[!is.na(class)][1])
    require_rule(squadron_takes(there$nation[1], plane_spec(plane)$nation[1], held, plane), "35.21", paste(squadron, "does not take", plane))
  } else {
    require_rule(squadron_takes(nation, plane_spec(plane)$nation[1], NA, plane), "35.28", paste("A", nation, "squadron does not take", plane))
  }
  place <- facility_at(state, base, plane)
  if (!is.null(place)) require_rule(facility_takes(plane, place$kind), "34.4", paste(plane, "may not use a", place$kind))
  if (base == "Ethiopia") require_rule(offmap_facility("Ethiopia", state$clock$turn)$open, "36.53", "Ethiopia opens in game-turn 35.")
  if (base == "Ethiopia") require_rule(offmap_squadrons(state, "Ethiopia") > 0, "62.33", "The scenario lists no facility in Ethiopia.")
  state$planes <- bind_rows(state$planes, tibble(
    plane = plane, side = if (nation == "Commonwealth") "commonwealth" else "axis", nation = nation, squadron = squadron, base = base,
    count = count, refitted = refitted, fuelled = fuelled, armed = count, mission = NA_character_, target = NA_character_, configuration = 1, pilot = pilot
  ))
  if (pilot > 0 && plane_spec(plane, 1)$class == "fighter") state <- enroll_pilot(state, squadron, pilot)
  state
}

# Pilots are individuals who belong to a squadron (40.11, 35.24): `grounded` is
# the last stage in which he does not fly, `flying` the hex of his mission and
# `down` tells that his plane was shot down and no recovery roll was made yet.
pilot_roster <- function(state) {
  state$pilots %||% tibble(id = integer(), squadron = character(), rating = numeric(), grounded = numeric(), flying = character(),
                           down = logical(), alive = logical())
}

enroll_pilot <- function(state, squadron, rating, grounded = 0) {
  roster <- pilot_roster(state)
  state$pilots <- bind_rows(roster, tibble(id = nrow(roster) + 1L, squadron = squadron, rating = rating, grounded = grounded,
                                           flying = NA_character_, down = FALSE, alive = TRUE))
  state
}

# A squadron row that carries a rating and has no pilot on the roster holds one pilot of that rating.
legacy_pilot <- function(state, squadron) {
  rows <- which(state$planes$squadron == squadron & state$planes$count > 0 & coalesce(state$planes$pilot, 0) > 0)
  if (length(rows) == 0 || squadron %in% pilot_roster(state)$squadron) return(state)
  if (plane_spec(state$planes$plane[rows[1]], 1)$class != "fighter") return(state)
  enroll_pilot(state, squadron, max(state$planes$pilot[rows]), get_mark(state, squadron, "pilot grounded"))
}

board_pilots <- function(state, squadron, hex, count, ids = NULL) {
  state <- legacy_pilot(state, squadron)
  roster <- pilot_roster(state)
  free <- which(roster$squadron == squadron & roster$alive & !roster$down & is.na(roster$flying) & roster$grounded < stage_index(state))
  if (!is.null(ids)) {
    require_rule(all(ids %in% roster$id[free]) && !anyDuplicated(ids) && length(ids) <= count, "35.24",
                 paste("These pilots are not free to fly with", squadron))
    pick <- match(ids, roster$id)
  } else {
    pick <- head(free[order(-roster$rating[free])], count)
  }
  if (length(pick) > 0) state$pilots$flying[pick] <- hex
  state
}

pilots_in <- function(state, squadron, hex, taken = integer()) {
  roster <- pilot_roster(state)
  mine <- which(roster$squadron == squadron & roster$flying %in% hex & roster$alive & !roster$down & !roster$id %in% taken)
  roster$id[mine[order(-roster$rating[mine])]]
}

pilots_down <- function(state, ids) {
  ids <- ids[!is.na(ids)]
  if (length(ids) == 0) return(state)
  at <- match(ids, state$pilots$id)
  state$pilots$down[at] <- TRUE
  state$pilots$flying[at] <- NA_character_
  note(state, "45.66", length(ids), " rated pilots of ", paste(unique(state$pilots$squadron[at]), collapse = ", "), " are shot down")
}

# F150: which planes of a group flak shoots down. Drawn at random (A); under B the owner chooses, and the planes
# without a rated pilot go first, then the pilots of the lowest rating (the seats are in the order of pilots_in()).
flak_struck <- function(held, lost) if (played_reading("F150") == "B") rev(seq_len(held))[seq_len(lost)] else sample.int(held, lost)

table_squadron <- function(squadron) str_starts(squadron, "Malta table ")

# Losses of a raid on Malta fall on the planes in play by their share of the raid (44.28).
malta_loss_share <- function(state, rows, shot, room) {
  same <- list(state = state, lost = shot)
  outside <- get_mark(state, "Malta", "raid sent outside")
  if (outside == 0 || sum(shot) == 0) return(same)
  flights <- state$planes[rows, ]
  raid <- flights$side == "axis" & base_region(flights$target) == "Malta" & get_mark(state, flights$squadron, "role") == 2
  if (!any(raid & shot > 0)) return(same)
  real <- which(raid & !table_squadron(flights$squadron))
  total <- get_mark(state, "Malta", "raid lost") + sum(shot[raid])
  before <- get_mark(state, "Malta", "raid charged")
  owed <- max(0, malta_losses(total, get_mark(state, "Malta", "raid sent in play"), outside) - before)
  lost <- shot
  lost[raid] <- 0
  for (k in real) {
    part <- min(owed, shot[k])
    lost[k] <- part
    owed <- owed - part
  }
  for (k in real) {
    part <- min(owed, shot[k] + room[k] - lost[k])
    lost[k] <- lost[k] + part
    owed <- owed - part
  }
  state <- set_mark(state, "Malta", "raid lost", total, "turn") |>
    set_mark("Malta", "raid charged", before + sum(lost[raid]), "turn") |>
    note("44.28", sum(shot[raid]), " raiding planes are shot down over Malta, ", sum(lost[raid]), " of them planes in play")
  list(state = state, lost = lost)
}

planes_of <- function(state, squadron, flying = FALSE, plane = NULL) {
  rows <- which(state$planes$squadron %in% squadron & state$planes$count > 0 & (if (flying) !is.na(state$planes$mission) else is.na(state$planes$mission)))
  if (!is.null(plane)) {
    require_rule(any(state$planes$plane[rows] == plane), "35.21", paste(paste(squadron, collapse = ", "), "has no", plane, if (flying) "in the air." else "at base."))
    rows <- rows[state$planes$plane[rows] == plane]
  }
  if (length(rows) == 0) abort(paste0("No planes of ", paste(squadron, collapse = ", "), if (flying) " are in the air." else " are at base."))
  rows
}

air_facilities <- c("airfield", "landing strip", "flying boat basin", "alighting area")

# 24.79 (addendum): a hex may hold one flying boat facility and one other, so the plane tells which is meant. One that is
# being upgraded is out of use.
facility_at <- function(state, hex, plane = NULL) {
  rows <- which(state$works$hex == hex & state$works$kind %in% air_facilities)
  if (length(rows) == 0) return(NULL)
  if (!is.null(plane)) rows <- rows[order(!map_lgl(state$works$kind[rows], \(kind) facility_takes(plane[1], kind)))]
  place <- pick_rows(state$works, rows[1])
  if (any(state$projects$hex == hex & state$projects$project %in% facility_upgrades[place$kind])) place$level <- 0
  place
}

sgsu_at <- function(state, hex, side) filter(state$units, .data$active, .data$category == "sgsu", .data$hex == .env$hex, .data$side == .env$side)

flight_key <- function(squadron, hex) paste(squadron, hex, sep = " @ ")

carries_load <- function(planes) {
  spec <- plane_spec(planes$plane, planes$configuration)
  coalesce(as.numeric(spec$bombload), 0) > 0 || coalesce(as.numeric(spec$torpedo), 0) > 0
}

flight_mark <- function(state, rows, mark) get_mark(state, flight_key(state$planes$squadron[rows], state$planes$target[rows]), mark)

stage_index <- function(state) (state$clock$turn - 1) * 3 + min(3, max(1, as.numeric(current_step(state)$stage)))

base_to_lane <- function(base, lane) {
  if (on_map(base)) return(lane_distance(lane, "Africa", rally_legs(base)))
  if (base_region(base) %in% c("Sicily", "Italy", "Crete", "Malta")) lane_distance(lane, base_region(base)) else NA
}

base_region <- function(base) {
  case_when(
    on_map(base) ~ "Africa",
    str_detect(base, "Crete") ~ "Crete",
    str_detect(base, "Sicily") ~ "Sicily",
    str_detect(base, "Italy") ~ "Italy",
    str_detect(base, "Malta|Luqa|Hal Far|Takali|Ta Kali|Safi|Kalafrana|Valletta|Valetta") ~ "Malta",
    str_detect(base, "Tripoli|Tunis|Bizerta") ~ "Tripoli",
    .default = "Africa"
  )
}

enemy_next_to <- function(state, hex, side) {
  # 1979 erratum to 37.31 and 39.11: enemy units next to a major city have no effect on the planes in it
  if (!on_map(hex) || state$map$hexes$place[match(hex, state$map$hexes$hex)] %in% "major city") return(FALSE)
  foes <- combat_units(state, other_side(side))$hex
  foes <- foes[on_map(foes)]
  any(hex_distance(hex, foes) <= 1)
}

fighter_rows <- function(state, hex, side) {
  rows <- which(!is.na(state$planes$mission) & state$planes$target %in% hex & state$planes$side == side & state$planes$count > 0)
  rows[map_lgl(rows, \(r) may_start_air_combat(state$planes$plane[r], state$planes$configuration[r], state$planes$mission[r]))]
}

# 40.26, 45.13, 45.14: the missions in a hex wait until the enemy patrol over it has fought or left
require_passage <- function(state, rows) {
  hex <- state$planes$target[rows[1]]
  foes <- fighter_rows(state, hex, other_side(state$planes$side[rows[1]]))
  by_day <- all(flight_mark(state, rows, "night") == 0)
  require_rule(!by_day || length(foes) == 0 || get_mark(state, hex, "air combat") > 0, "45.14",
               paste0("Enemy fighters patrol over ", hex, "; the planes fight them or go home before any mission is flown there."))
  require_rule(!by_day || get_mark(state, hex, "night missions") == 0, "41.44", paste0("The night missions over ", hex, " are resolved already, and regular missions come first."))
}

# 41.44: planes over a hex that have still to bomb or strafe it by day
regular_waits <- function(state, hex) {
  rows <- which(state$planes$mission %in% c("bomb", "strafe", "strafe and bomb") & state$planes$target %in% hex & state$planes$count > 0 & state$planes$armed > 0)
  any(flight_mark(state, rows, "night") == 0)
}

whole_planes <- function(count) is.null(count) || all(count == round(count))

add_count <- function(state, subject, mark, n, until = "turn") {
  if (n <= 0) return(state)
  set_mark(state, subject, mark, get_mark(state, subject, mark) + n, until)
}

#' @rdname add_planes
#' @export
ready_planes <- function(state, squadron, other_squadron = FALSE, roll = roll_d6(), refuel = TRUE, refit = TRUE, arm = TRUE, by_plane = FALSE, plane = NULL) {
  local_rulings(state)
  require_step(state, c("air maintenance", "strategic maintenance"))
  if (state$options$strict) {
    flew <- get_mark(state, squadron, "role")
    now <- current_step(state)$key
    require_rule(!(flew == 2 && now == "air maintenance"), "38.32", paste(squadron, "flew a strategic mission and is readied in the strategic maintenance phase."))
    require_rule(!(flew == 1 && now == "strategic maintenance"), "38.32", paste(squadron, "flew land support missions and is readied in the tactical maintenance segment."))
  }
  rows <- planes_of(state, squadron, plane = plane)
  # 35.21: of several types in one squadron the first that still waits is served, unless `plane` names one
  # 37.23: planes that crash landed in this stage are recovered in the next one
  held <- state$planes$count[rows] - map_dbl(rows, \(r) get_mark(state, squadron, paste("crash landed", state$planes$plane[r], state$planes$base[r])))
  idle <- pmin(state$planes$refitted[rows], state$planes$fuelled[rows], state$planes$armed[rows]) < held
  tried <- function(row) paste("not refitted", state$planes$plane[row], state$planes$base[row])
  open <- idle & (state$planes$fuelled[rows] < held | state$planes$armed[rows] < held |
    map2_lgl(rows, held, \(r, n) get_mark(state, squadron, tried(r)) < n - state$planes$refitted[r]))
  row <- c(rows[open], rows)[1]
  mine <- mutate(state$planes[row, ], count = .env$held[match(.env$row, .env$rows)])
  require_scenario(state, "plane maintenance")
  if (refit) require_scenario(state, "refit", mine$nation)
  spec <- plane_spec(mine$plane, mine$configuration)
  crew_nation <- mine$nation
  crew <- NULL
  if (state$options$air && on_map(mine$base)) {
    crews <- sgsu_at(state, mine$base, mine$side)
    require_rule(nrow(crews) > 0, "35.17", paste("No ground support unit is in", mine$base))
    own <- crews$name == squadron
    crew <- if (any(own) && !other_squadron) crews[which(own)[1], ] else crews[order(own)[1], ]
    other_squadron <- crew$name != squadron
    crew_nation <- crew$nation
    place <- facility_at(state, mine$base, mine$plane)
    if (!is.null(place)) {
      busy <- filter(state$marks, .data$mark == paste("readied at", mine$base))$subject
      require_rule(squadron %in% busy || facility_handles(place$kind, place$level, length(busy)), "36.13",
                   paste("The", place$kind, "in", mine$base, "readies", place$level, "squadrons a stage."))
    }
    state <- set_mark(state, squadron, paste("readied at", mine$base), 1, "stage")
    if (get_mark(state, crew$unit_id, "unsupplied") > 0 && refit) {
      refit <- FALSE
      state <- note(state, "35.14", crew$name, " lacks its own supplies and refits no planes")
    }
  }
  boxed <- mine$nation == "German" && base_region(mine$base) %in% c("Italy", "Sicily", "Crete")
  limit <- if (boxed) Inf else sum(squadron_capacity(crew_nation, state$clock$turn))
  room <- function(mark) if (is.null(crew)) limit else max(0, limit - get_mark(state, crew$unit_id, mark))
  # 38.34: one roll for the planes under refit; those that failed wait for the next maintenance
  failed <- get_mark(state, squadron, tried(row))
  waiting <- if (refit) max(0, min(room("refitted"), mine$count - mine$refitted - failed)) else 0
  groups <- if (boxed) refit_groups(waiting) else waiting
  rolls <- c(roll, if (length(groups) > length(roll)) roll_d6(length(groups) - length(roll)))[seq_along(groups)]
  if (by_plane) rolls <- if (length(roll) == waiting) roll else replicate(waiting, roll_2d6())
  # 38.35, note to chart 38.37, F116: the planes' nation sets the modifier (A); under B that of the ground unit.
  refit_nation <- if (ruling("F116") == "B") crew_nation else plane_spec(mine$plane, 1)$nation
  mended <- if (by_plane) sum(map_lgl(rolls, \(dice) refit_plane(refit_nation, other_squadron, dice))) else min(waiting, sum(map2_dbl(groups, rolls, \(planes, die) refit_squadron(planes, refit_nation, other_squadron, die))))
  thirsty <- if (refuel) min(room("refuelled"), mine$count - mine$fuelled) else 0
  empty <- if (arm) mine$count - mine$armed else 0
  bombs <- coalesce(as.numeric(spec$bombload), 0) > 0 || coalesce(as.numeric(spec$torpedo), 0) > 0
  arming <- empty > 0 && (!bombs || !state$options$logistics || get_mark(state, squadron, "guns empty") > 0)
  if (state$options$logistics && on_map(mine$base)) {
    bill <- maintenance_supplies(thirsty, coalesce(as.numeric(spec$fuel), 0), if (bombs) empty else 0, arming)
    state <- take_supplies(state, mine$base, mine$side, bill$ammunition, bill$fuel, if (waiting > 0) bill$stores else 0, case = "38.24")
  }
  if (!state$options$logistics && (thirsty > 0 || arming) && get_mark(state, squadron, "abstract supply") == 0) {
    state <- supply_squadron(state, mine$base, mine$side, spec$class %in% c("fighter", "fighter-bomber")) |>
      set_mark(squadron, "abstract supply", 1, "stage")
  }
  if (!is.null(crew)) {
    state <- add_count(state, crew$unit_id, "refitted", waiting, "stage")
    state <- add_count(state, crew$unit_id, "refuelled", thirsty, "stage")
  }
  state <- set_mark(state, squadron, tried(row), failed + waiting - mended, "segment")
  state$planes$refitted[row] <- mine$refitted + mended
  state$planes$fuelled[row] <- mine$fuelled + thirsty
  state$planes$armed[row] <- mine$armed + empty
  if (empty > 0) state <- set_mark(state, squadron, "guns empty", 0, "game")
  note(state, "38.34", squadron, ": ", mended, " planes refitted, ", thirsty, " refuelled")
}

ready_at_most <- function(state, rows) {
  for (kind in c("refitted", "fuelled", "armed")) state$planes[[kind]][rows] <- pmin(state$planes[[kind]][rows], state$planes$count[rows])
  state
}

bomb_targets <- c("air facility", "port", "dump", "fortification", "railroad", "road", "trucks", "flak", "units", "fleet", "axis convoy")
strafe_targets <- c("infantry", "convoy", "first line trucks", "dump", "planes", "armor", "pipeline", "port")

mission_cases <- c(`CAP-O` = "40.21", `CAP-D` = "40.21", strafe = "40.51", bomb = "41.0", `strafe and bomb` = "39.2", mine = "41.39",
                   reconnaissance = "42.21", `convoy reconnaissance` = "42.52", `flak suppression` = "40.71", transport = "42.31",
                   airdrop = "42.41", transfer = "39.18")

#' @rdname add_planes
#' @export
fly_mission <- function(state, squadron, hex, mission = "bomb", count = NULL, configuration = 1, distance = NULL, night = FALSE, aim = NULL,
                        pilots = NULL, plane = NULL) {
  local_rulings(state)
  hex <- hex_id(hex)
  row <- planes_of(state, squadron, plane = plane)[1]
  mine <- state$planes[row, ]
  transfer <- mission == "transfer"
  spec <- plane_spec(mine$plane, configuration)
  require_rule(nrow(spec) == 1, "34.12", paste(mine$plane, "has no configuration", configuration))
  require_rule(mission != "scramble", "40.31", "A scramble has no hex; use scramble_planes().")
  require_rule(mission %in% names(mission_cases), "39.11", paste(mission, "is no mission."))
  require_rule(mission_capable(mine$plane, mission, configuration), mission_cases[[mission]], paste(mine$plane, "may not fly this mission:", mission))
  if (night) require_rule(mission_capable(mine$plane, mission, configuration, night = TRUE), "39.42", paste(mine$plane, "may not fly this mission at night."))
  lane <- str_detect(hex, "^lane ")
  over_malta <- base_region(hex) == "Malta"
  patrol_in_raid <- over_malta && mine$side == "commonwealth" && mission %in% c("CAP-O", "CAP-D") && current_step(state)$key %in% c("air planning", "malta raid")
  strategic <- lane || (mine$side == "axis" && over_malta && !identical(aim, "fleet")) || patrol_in_raid
  malta_raiding <- strategic && !lane && mine$side == "axis"
  extra <- table_squadron(squadron)
  require_rule(!extra || malta_raiding, "44.22", "The planes of the availability table fly only in the raid on Malta.")
  require_step(state, if (strategic) c("air planning", "malta raid", "convoy resolution") else "air assignment")
  if (malta_raiding) {
    require_rule(base_region(mine$base) != "Crete", "44.21", "Bombers from Italy, Sicily and Africa raid Malta, not those from Crete.")
    require_rule(get_mark(state, "Malta", "raid level") > 0, "44.25", "The Axis rolls on the availability table before it raids Malta; see malta_raid().")
    require_rule(get_mark(state, "Malta", "raid cancelled") == 0, "44.29", "The raid on Malta was called off; no planes may raid.")
  }
  if (strategic) require_rule(!mission %in% c("transfer", "transport", "airdrop"), "42.15", "Transfers and transports are flown in operations stages.")
  if (mission %in% c("CAP-O", "CAP-D") && str_detect(hex, "^lane ")) {
    require_rule(convoy_cap_ok(mine$side, base_region(mine$base)), "40.24", paste("Planes based in", base_region(mine$base), "fly no patrol over convoys."))
  }
  role <- get_mark(state, squadron, "role")
  require_rule(role %in% c(0, if (strategic) 2 else 1), "39.16", paste(squadron, "flies", if (strategic) "land support" else "strategic", "missions this game-turn."))
  if (strategic && !extra && state$options$strict) require_rule(role == 2, "41.0", paste(squadron, "was not set aside for strategic missions; see designate_strategic()."))
  require_rule(!enemy_next_to(state, mine$base, mine$side), "39.11", paste("An enemy unit is next to", mine$base))
  if (mission %in% c("bomb", "strafe and bomb", "mine")) require_rule(mine$armed > 0, "41.14", paste(squadron, "is not armed."))
  require_rule(state$clock$turn >= get_mark(state, squadron, "usable from"), "35.27", paste(squadron, "flies a game-turn after its capture."))
  mending <- get_mark(state, squadron, paste("repaired", state$clock$turn))
  waiting <- get_mark(state, paste(squadron, mine$plane), "scramble assigned")
  ready <- max(0, min(if (transfer) mine$fuelled else min(mine$fuelled, mine$refitted), mine$count - mending) - waiting)
  if (mission %in% c("bomb", "strafe and bomb", "mine")) ready <- min(ready, mine$armed)
  require_rule(whole_planes(count), "37.15", "Whole planes fly.")
  count <- count %||% ready
  require_rule(count > 0 && count <= ready, "37.15", paste(squadron, "has", ready, "planes ready."))
  if (malta_raiding && !extra) {
    boxed <- base_region(mine$base) %in% c("Sicily", "Italy")
    raid_tally <- paste("raid flown", if (boxed) "box" else "africa", mine$plane)
    sent <- get_mark(state, "Malta", raid_tally) + count
    if (boxed) {
      share <- get_mark(state, "Malta", paste("raid in play", mine$plane))
      require_rule(sent <= share, "44.25", paste("The availability table lets", share, mine$plane, "based in Italy and Sicily raid Malta."))
    } else {
      given <- get_mark(state, "Malta", paste("raid", mine$plane))
      require_rule(malta_from_africa(set_names(given, mine$plane), set_names(sent, mine$plane)) == sent, "44.27",
                   paste("The availability table gave", given, mine$plane, "; no more of them join from Africa."))
    }
  }
  if (lane) {
    number <- as.numeric(str_extract(hex, "\\d+"))
    require_rule(number %in% convoy_lanes(state$clock$turn)$lane, "56.14", paste(hex, "is not in use in this game-turn."))
    if (mission != "convoy reconnaissance") {
      sighted <- state$convoys$spotted[state$convoys$turn == state$clock$turn & state$convoys$lane == number]
      require_rule(any(sighted), "41.65", paste("No convoy was located in", hex, "yet; planes are assigned to a lane after the search."))
    }
    from <- base_region(mine$base)
    charted <- base_to_lane(mine$base, number)
    if (!is.na(charted)) {
      require_rule(is.finite(charted), "41.61", paste("Chart 56.18 gives no air distance from", from, "to", hex))
      distance <- charted
    }
  }
  if (!transfer && !extra) {
    aloft <- sum(state$planes$count[state$planes$squadron == squadron & !is.na(state$planes$mission)])
    limit <- squadron_capacity(mine$nation, state$clock$turn)[["ready"]]
    busy <- scramblers(state, squadron)
    require_rule(aloft + busy + count <= limit, "37.24", paste(squadron, "flies", limit, "planes at a time; the others are its reserve."))
  }
  require_capability(state, squadron, mine)
  range <- distance %||% flight_distance(mine$base, hex)
  # 29.0: weather belongs to an operations stage, and the strategic missions come before the first one
  storms <- if (strategic) character() else map_chr(keep(c(mine$base, hex), on_map), \(h) weather_over(state, h))
  require_rule(!any(storms %in% c("sandstorm", "rainstorm")), "37.22", "No plane flies into or out of a storm.")
  one_way <- transfer || identical(aim, "stay")
  require_rule(flight_allowed(mine$plane, configuration, range, one_way), "37.11", paste(hex, "is out of range."))
  spot <- state$map$hexes[match(hex, state$map$hexes$hex), ]
  if (transfer || identical(aim, "stay") || mission == "transport") {
    landing <- facility_at(state, hex, mine$plane)
    if (on_map(hex)) require_rule(!is.null(landing) && landing$level > 0, if (transfer) "42.11" else "42.33", paste(hex, "has no air facility."))
    if (!is.null(landing)) require_rule(facility_takes(mine$plane, landing$kind), "36.3", paste(mine$plane, "may not use a", landing$kind))
    if (!is.null(landing) && one_way) require_facility_room(state, squadron, hex)
    require_rule(!enemy_holds(state, hex, mine$side), "36.15", paste("Enemy combat units hold", hex))
    if (hex == "Ethiopia") require_rule(offmap_facility("Ethiopia", state$clock$turn)$open, "36.53", "Ethiopia opens in game-turn 35.")
    if (hex == "Ethiopia") require_rule(offmap_squadrons(state, "Ethiopia") > 0, "62.33", "The scenario lists no facility in Ethiopia.")
  }
  if (mission == "reconnaissance") {
    seen <- any(state$units$active & state$units$hex == hex & state$units$side != mine$side)
    require_rule(seen && !spot$place %in% "major city", "42.22", "Reconnaissance is flown over an enemy unit outside a major city.")
    raid <- !is.na(state$planes$mission) & state$planes$target %in% hex & state$planes$mission %in% c("bomb", "strafe and bomb", "mine")
    require_rule(!any(raid), "42.25", paste(hex, "is being bombed."))
  }
  if (mission %in% c("bomb", "strafe and bomb", "mine")) {
    viewed <- state$planes$mission %in% "reconnaissance" & state$planes$target %in% hex & state$planes$side == mine$side
    require_rule(!any(viewed), "42.25", paste(hex, "is being reconnoitred from the air."))
  }
  if (state$options$strict && mission %in% c("bomb", "strafe", "strafe and bomb") && !lane && !(strategic && base_region(hex) == "Malta")) {
    require_rule(!is.null(aim), "41.12", paste("Name the kind of target in", hex, "with `aim` before the flight."))
  }
  if (!is.null(aim) && aim != "stay" && mission %in% c("bomb", "strafe", "strafe and bomb")) {
    require_rule(aim != "coastal shipping", "41.34", "Axis coastal shipping cannot be bombed.")
    known <- c(if (mission != "strafe") bomb_targets, if (mission != "bomb") strafe_targets)
    require_rule(aim %in% known, if (mission == "strafe") "40.52" else "41.12", paste(aim, "is no kind of target for this mission."))
    if (mission == "strafe and bomb") aim <- bombed_as(aim)
  }
  if (!is.null(aim) && mission %in% c("bomb", "strafe and bomb")) {
    if (aim == "fleet") require_rule(!night, "41.34", "The fleet is not bombed at night.")
    if (night) require_rule(night_bombing_ok(aim, spot$coastal %in% TRUE), "41.37", paste("No night mission against", aim))
    torpedoes <- coalesce(as.numeric(spec$torpedo), 0) > 0 && coalesce(as.numeric(spec$bombload), 0) == 0
    if (torpedoes) require_rule(aim %in% c("fleet", "port", "axis convoy"), "41.17", "Torpedoes are used against ships and ports.")
    if (base_region(hex) == "Tripoli") require_rule(tripoli_target_ok(aim), "41.81", "Only the port and grounded planes are bombed there.")
  }
  require_rule(!base_region(hex) %in% c("Crete", "Sicily", "Italy") || mine$side == "axis", "36.5", "Axis bases in the Mediterranean may not be attacked.")
  if (base_region(mine$base) == "Crete" && mission %in% c("bomb", "strafe and bomb", "mine")) {
    date <- turn_date(state$clock$turn)
    tally <- paste("bombing", date$year, date$month)
    fresh <- get_mark(state, "Crete", "bombing now") == 0
    require_rule(!fresh || crete_bombing_ok(get_mark(state, "Crete", tally)), "43.23", "Bombers from Crete fly no bombing missions in four stages of each month.")
    if (fresh) state <- add_count(state, "Crete", tally, 1, "game") |> set_mark("Crete", "bombing now", 1, "stage")
  }
  state <- set_mark(state, squadron, "role", if (strategic) 2 else 1, "turn")
  state <- set_mark(state, squadron, paste("flew from", mine$base), 1, "stage")
  if (malta_raiding) {
    if (!extra) state <- add_count(state, "Malta", raid_tally, count, "turn")
    state <- add_count(state, "Malta", if (extra) "raid sent outside" else "raid sent in play", count, "turn")
  }
  if (!transfer && spec$class == "fighter") state <- board_pilots(state, squadron, hex, count, pilots)
  state$planes$count[row] <- mine$count - count
  state$planes$refitted[row] <- max(0, mine$refitted - count)
  state$planes$fuelled[row] <- max(0, mine$fuelled - count)
  loaded <- min(mine$armed, count)
  state$planes$armed[row] <- mine$armed - loaded
  flown <- mutate(mine, count = .env$count, refitted = 0, fuelled = 0, armed = .env$loaded, mission = .env$mission, target = .env$hex, configuration = .env$configuration)
  if (transfer) {
    flown <- mutate(flown, base = .env$hex, mission = NA_character_, target = NA_character_, refitted = if (ruling("F55") == "A") 0 else min(.env$mine$refitted, .env$count))
  }
  before <- state
  before$planes <- bind_rows(state$planes, mutate(flown, base = mine$base))
  state$planes <- filter(bind_rows(state$planes, flown), .data$count > 0)
  if (transfer && mine$plane %in% based_bombers && !bomber_shares_ok(state)) {
    homeward <- !bomber_shares_ok(before) && base_region(hex) %in% if (state$clock$turn < 35) c("Italy", "Sicily", "Crete") else "Crete"
    require_rule(homeward, "43.1", "Too few German bombers would be based in Italy, Sicily and Crete.")
  }
  if (transfer) state <- add_count(state, squadron, paste("in transfer to", hex), 1, "segment")
  key <- flight_key(squadron, hex)
  if (night && !transfer) state <- set_mark(state, key, "night", 1, "stage")
  if (!is.null(aim) && !transfer) state <- set_mark(state, key, paste("aim", aim), 1, "stage")
  note(state, "37.13", count, " ", mine$plane, " of ", squadron, " fly to ", hex, " (", mission, if (night) ", night" else "", ")")
}

# 36.15: combat units that stand in the hex of a facility hold it
enemy_holds <- function(state, hex, side) {
  any(state$units$active & state$units$hex == hex & state$units$side != side & !state$units$category %in% non_combat)
}

# 37.23: whether planes find their base gone, by bombing, demolition or enemy units in it
base_lost <- function(state, base, side) {
  home <- facility_at(state, base)
  get_mark(state, base, "facility lost") > 0 || (!is.null(home) && home$level <= 0) || enemy_holds(state, base, side)
}

# 36.12, 36.13, 36.2: a facility holds as many squadrons as it has levels, whatever their size
require_facility_room <- function(state, squadron, hex) {
  place <- facility_at(state, hex)
  if (is.null(place) || !on_map(hex)) return(invisible())
  there <- setdiff(state$planes$squadron[state$planes$base == hex & state$planes$count > 0], squadron)
  require_rule(facility_handles(place$kind, place$level, length(there)), "36.12",
               paste("The", place$kind, "in", hex, "has room for", place$level, "squadrons and holds", length(there)))
}

resolve_air_combat <- function(state, attacker = a, defender = d, rolls = NULL, night = FALSE, pairing = NULL, met = FALSE, count = NULL, a = NULL, d = NULL, replies = NULL) {
  # 45.11: squadrons by name, as in every other air action; rows of state$planes still work (`a` and `d` are the old names)
  a <- if (is.character(attacker)) flying_rows(state, attacker) else attacker
  d <- if (is.character(defender)) flying_rows(state, defender) else defender
  require_rule(length(a) > 0 && length(d) > 0, "45.11", "These squadrons have no planes in the air.")
  one <- state$planes[a, ]
  two <- state$planes[d, ]
  hex <- two$target[1]
  require_rule(all(one$side != two$side[1]) && all(two$side == two$side[1]) && all(two$target == hex), "45.11", "Planes fight enemy planes in one hex.")
  require_rule(!any(c(one$mission, two$mission) == "convoy reconnaissance"), "42.54", "Planes that search for convoys are not attacked in air combat.")
  dark <- night || any(flight_mark(state, d, "night") > 0)
  zone <- map_lgl(seq_along(a), \(i) {
    if (met || one$target[i] == hex) return(TRUE)
    if (one$mission[i] != "CAP-O" || !on_map(hex) || !on_map(one$target[i]) || hex_distance(one$target[i], hex) > 1) return(FALSE)
    mates <- fighter_rows(state, one$target[i], one$side[i])
    air_zone(sum(state$planes$count[mates][state$planes$mission[mates] == "CAP-O"]), dark)
  })
  require_rule(all(zone), "45.11", "The planes do not meet: only fighters on offensive patrol with an air zone reach the next hex (40.23).")
  if (dark) require_rule(all(flight_mark(state, a, "found") > 0), "41.47", "At night the fighters must find the bombers first.")
  starts <- function(p) map_lgl(seq_len(nrow(p)), \(i) may_start_air_combat(p$plane[i], p$configuration[i], p$mission[i]))
  hunted <- starts(two)
  require_rule(all(hunted) || !any(hunted), "45.18", "Fighters are fought first, screened planes in a second round.")
  screened <- !any(hunted)
  foes <- fighter_rows(state, hex, two$side[1])
  own <- if (met) a[starts(one)] else union(fighter_rows(state, hex, one$side[1]), a[starts(one)])
  # 45.18, 45.24: the fighters fight one first wave, and the screened planes are attacked after it
  fought <- function(rows) flight_mark(state, rows, "first wave") > 0
  if (screened) {
    require_rule(all(starts(one)), "45.12", "Only fighters on a fighter mission start air combat.")
    require_rule(met || !any(!fought(c(foes, own))) || length(foes) == 0, "45.18", "The fighters fight each other before the screened planes are attacked.")
    cover <- foes[map_lgl(foes, \(r) escort_ok(base_region(two$base[1]), base_region(state$planes$base[r])))]
    escort <- sum(state$planes$count[cover])
    # 45.32: a part of the squadrons attacks, the planes in excess; `count` names how many, or the pairing has one entry for each
    if (is.null(count) && !is.null(pairing) && length(pairing) < sum(one$count)) count <- length(pairing)
    if (!is.null(count)) {
      require_rule(count >= 1 && count <= sum(one$count), "45.32", paste("The squadrons named have", sum(one$count), "planes in the hex."))
      part <- pmin(one$count, pmax(0, count - cumsum(c(0, head(one$count, -1)))))
      a <- a[part > 0]
      one <- mutate(one, count = .env$part)[part > 0, ]
    }
    # 45.25, 45.32#1, #6: the second round is one round; a fighter that attacked screened planes in it has fired
    used_key <- paste(hex, one$side[1])
    used <- get_mark(state, used_key, "attacked screened planes")
    if (escort > 0) {
      free <- screened_attackers(sum(state$planes$count[own]), escort)
      require_rule(sum(one$count) <= free, "45.32", paste("Only", free, "fighters in excess may attack the screened planes; name them with `count`."))
      require_rule(sum(one$count) + used <= free, "45.32",
                   paste("Of the", free, "fighters in excess", used, "have attacked the screened planes in this round; a fighter attacks once in it (45.25)."))
      if (!is.null(count)) state <- note(state, "45.32", sum(one$count), " of the ", free, " fighters in excess attack the screened planes over ", hex)
    } else {
      require_rule(sum(one$count) + used <= sum(state$planes$count[own]), "45.25",
                   paste("Of the", sum(state$planes$count[own]), "fighters in the hex", used, "have attacked the screened planes in this round; a fighter attacks once in it."))
    }
    state <- set_mark(state, used_key, "attacked screened planes", used + sum(one$count), "segment")
  } else {
    require_rule(met || !any(fought(c(a, d))), "45.24", "These fighters have fought in this hex; name all that fight in one order.")
    more <- sum(state$planes$count[own])
    fewer <- if (met) sum(two$count) else sum(state$planes$count[foes])
    lead <- state$clock$initiative
    require_rule(more > fewer || (more == fewer && (is.na(lead) || lead == one$side[1])), "45.16", "The side with more fighters in the hex is the attacker.")
  }
  seated <- integer()
  cards <- function(p, rows, defending) {
    map(seq_len(nrow(p)), \(i) {
      spec <- plane_spec(p$plane[i], p$configuration[i])
      crew <- if (spec$class == "fighter") head(pilots_in(state, p$squadron[i], p$target[i], seated), p$count[i]) else integer()
      seated <<- c(seated, crew)
      crew <- c(crew, rep(NA_integer_, p$count[i] - length(crew)))
      mates <- which(!is.na(state$planes$mission) & state$planes$target %in% p$target[i] & state$planes$side == p$side[i] &
                       state$planes$mission %in% p$mission[i])
      bombers <- sum(state$planes$count[mates][map_chr(state$planes$plane[mates], plane_kind) %in% c("bomber", "dive-bomber", "flying boat", "fighter-bomber")])
      kind <- plane_kind(p$plane[i])
      bonus <- if (!defending || spec$class == "fighter" || kind == "transport") 0 else formation_bonus(bombers, kind == "dive-bomber", dark)
      tibble(row = rows[i], tacair = coalesce(as.numeric(spec$tacair), 0), pilot = 0,
             maneuver = plane_maneuver(p$plane[i], p$configuration[i], dark), fighter = spec$class == "fighter" && !p$mission[i] %in% c("bomb", "strafe and bomb"),
             armed = TRUE, bonus = bonus, dive = kind == "dive-bomber")[rep(1, p$count[i]), ] |>
        mutate(armed = seq_len(p$count[i]) <= p$armed[i], pilot = coalesce(pilot_roster(state)$rating[match(crew, pilot_roster(state)$id)], 0), pilot_id = crew)
    }) |>
      list_rbind()
  }
  hunters <- cards(one, a, FALSE)
  prey <- cards(two, d, TRUE)
  pairing <- pairing %||% match_up(nrow(hunters), nrow(prey), screened)
  result <- air_battle(hunters, prey, pairing, screened, rolls %||% roll_d66(2 * nrow(hunters) + nrow(prey)), replies)
  down_a <- result$shot_down[result$side == "attacker"]
  down_d <- result$shot_down[result$side == "defender"]
  rows <- c(a, d)
  seats <- bind_rows(hunters, prey)
  downs <- c(down_a, down_d)
  shot <- map_dbl(rows, \(r) sum(downs[seats$row == r]))
  shared <- malta_loss_share(state, rows, shot, state$planes$count[rows] - shot)
  state <- shared$state
  for (k in seq_along(rows)) {
    r <- rows[k]
    lost <- shared$lost[k]
    state$planes$count[r] <- state$planes$count[r] - lost
    state <- ready_at_most(state, r)
    if (plane_spec(state$planes$plane[r], 1)$class == "fighter") state <- add_count(state, state$planes$squadron[r], "shot down", lost)
    state <- pilots_down(state, head(seats$pilot_id[seats$row == r & downs], lost))
  }
  keys <- flight_key(c(one$squadron, two$squadron), c(one$target, two$target))
  state <- set_mark(state, keys, "acted", 1, "stage") |> set_mark(keys, "guns fired", 1, "stage")
  if (!met) state <- set_mark(state, hex, "air combat", 1, "stage")
  if (!met && !screened) state <- set_mark(state, keys, "first wave", 1, "stage")
  note(state, "45.5", paste(unique(one$squadron), collapse = ", "), " loses ", sum(shared$lost[seq_along(a)]), " and ", paste(unique(two$squadron), collapse = ", "), " ",
       sum(shared$lost[-seq_along(a)]), " planes over ", hex)
}

# 38.43: of the armed planes of a flight those that turn back have what the others do not carry
aborted_arms <- function(armed, before, part) max(0, armed - (before - part))

flying_rows <- function(state, squadron) {
  rows <- planes_of(state, squadron, TRUE)
  rows[state$planes$mission[rows] != "aborted"]
}

# 40.26, 45.14: fighters on offensive patrol attack the enemy planes in their hex, also when nobody gave the order
meet_patrols <- function(state) {
  up <- which(!is.na(state$planes$mission) & !state$planes$mission %in% c("aborted", "convoy reconnaissance") & state$planes$count > 0)
  up <- up[flight_mark(state, up, "night") == 0]
  for (hex in unique(state$planes$target[up][state$planes$mission[up] == "CAP-O"])) {
    here <- up[state$planes$target[up] == hex]
    if (get_mark(state, hex, "air combat") > 0 || length(unique(state$planes$side[here])) < 2) next
    sides <- map(c("axis", "commonwealth"), \(side) fighter_rows(state, hex, side))
    planes <- map_dbl(sides, \(rows) sum(state$planes$count[rows]))
    lead <- if (planes[1] == planes[2]) state$clock$initiative %in% "axis" else planes[1] > planes[2]
    hunters <- sides[[if (lead) 1 else 2]]
    foes <- setdiff(here[state$planes$side[here] != state$planes$side[hunters[1]]], integer())
    prey <- intersect(foes, sides[[if (lead) 2 else 1]])
    state <- note(state, "45.14", "the offensive patrol over ", hex, " attacks") |>
      resolve_air_combat(hunters, if (length(prey) > 0) prey else foes)
  }
  patrol_zones(state)
}

# 40.26, 40.23: a patrol that met nobody in its own hex attacks the enemy planes in one hex of its air zone
patrol_zones <- function(state) {
  up <- which(!is.na(state$planes$mission) & state$planes$mission == "CAP-O" & state$planes$count > 0 & on_map(state$planes$target))
  up <- up[flight_mark(state, up, "night") == 0 & flight_mark(state, up, "acted") == 0 & get_mark(state, state$planes$squadron[up], "intercepted") == 0]
  posts <- unique(state$planes[up, c("target", "side")])
  for (i in seq_len(nrow(posts))) {
    hunters <- up[state$planes$target[up] == posts$target[i] & state$planes$side[up] == posts$side[i]]
    hunters <- hunters[state$planes$count[hunters] > 0 & flight_mark(state, hunters, "acted") == 0]
    if (!air_zone(sum(state$planes$count[hunters]))) next
    foes <- which(!is.na(state$planes$mission) & !state$planes$mission %in% c("aborted", "convoy reconnaissance") & state$planes$count > 0 &
                    state$planes$side != posts$side[i] & on_map(state$planes$target))
    foes <- foes[flight_mark(state, foes, "night") == 0 & flight_mark(state, foes, "acted") == 0 & get_mark(state, state$planes$target[foes], "air combat") == 0]
    foes <- foes[hex_distance(rep(posts$target[i], length(foes)), state$planes$target[foes]) == 1]
    if (length(foes) == 0) next
    hex <- names(which.max(tapply(state$planes$count[foes], state$planes$target[foes], sum)))
    foes <- foes[state$planes$target[foes] == hex]
    prey <- intersect(foes, fighter_rows(state, hex, other_side(posts$side[i])))
    # 45.16: the side with more fighters is the attacker, whoever began the fight
    more <- sum(state$planes$count[prey]) > sum(state$planes$count[hunters])
    state <- note(state, "40.26", "the offensive patrol over ", posts$target[i], " attacks the planes over ", hex) |>
      resolve_air_combat(if (more) prey else hunters, if (more) hunters else if (length(prey) > 0) prey else foes, met = TRUE) |>
      set_mark(hex, "air combat", 1, "stage")
  }
  state
}

#' @rdname add_planes
#' @export
fight_planes <- function(state, attacker, defender, rolls = NULL, night = FALSE, pairing = NULL, count = NULL, replies = NULL) {
  local_rulings(state)
  require_step(state, c("air combat", "malta raid", "convoy resolution"))
  resolve_air_combat(state, flying_rows(state, attacker), flying_rows(state, defender), rolls, night, pairing, count = count, replies = replies)
}

#' @rdname add_planes
#' @export
fire_flak <- function(state, hex, side = "axis", rolls = NULL, night = FALSE, heavy = NULL, groups = NULL, density = NULL, allocation = NULL) {
  local_rulings(state)
  # F115: erratum 46.4 withdraws the chart for the note under 46.3, which counts the group; 46.0#26 is the other reading
  density <- density %||% if (ruling("F115") == "B") "hex" else "group"
  density <- arg_match(density, c("hex", "group"))
  require_step(state, c("flak", "malta raid", "convoy resolution"))
  hex <- hex_id(hex)
  guns <- filter(state$units, .data$active, .data$hex == .env$hex, .data$side == .env$side)
  place <- facility_at(state, hex)
  # 30.12, 30.17: the flak of the ships in the hex, the San Giorgio for the Axis
  ships <- ships_flak(state, hex, side)
  if (side == "axis" && str_detect(hex, "^lane ") && ships > 0) state <- note(state, "56.16", "the convoy in ", hex, " has ", ships, " flak points")
  cover <- sum(state$planes$count[planes_over(state, hex, side)][state$planes$mission[planes_over(state, hex, side)] == "flak suppression"])
  aims <- flak_targets(state, hex, side, night)
  over <- aims$row
  dark <- aims$dark
  group <- aims$group
  key <- aims$key
  if (length(over) == 0) return(state)
  kinds <- sort(unique(key))
  if (!is.null(groups)) {
    require_rule(all(groups %in% str_squish(kinds)) && !anyDuplicated(groups), "46.25",
                 paste("The target groups over", hex, "are:", paste(str_squish(kinds), collapse = ", ")))
    kinds <- kinds[match(groups, str_squish(kinds))]
  }
  # 46.0#11, #12, 46.27: the groups are attacked in any order, one attack each
  shot_at <- get_mark(state, paste(hex, side, str_squish(kinds)), "flak fired") > 0
  require_rule(!any(shot_at) || (is.null(groups) && !all(shot_at)), "46.27",
               paste("The flak in", hex, "has fired at this target group in this step:", paste(str_squish(kinds[shot_at]), collapse = ", ")))
  kinds <- kinds[!shot_at]
  # F114: all points at each group (46.27#1), or each point given to one group (46.0#14)
  divided <- ruling("F114") == "B"
  if (divided && length(kinds) > 1) {
    require_rule(is.numeric(allocation) && length(allocation) == length(kinds) && all(allocation >= 0), "46.0",
                 "Under ruling F114 B each flak point fires at one group: give `allocation`, the points for each group fired at.")
  }
  rolls <- rolls %||% roll_d66(2 * length(kinds))
  for (i in seq_along(kinds)) {
    rows <- over[key == kinds[i]]
    kind <- group[key == kinds[i]][1]
    by_night <- dark[key == kinds[i]][1]
    crews <- guns[flak_unit_fires(guns$category, kind), ]
    # 46.0, 46.14: each attack spends its ammunition before the next; guns without it are silent
    if (state$options$logistics && !divided) {
      bill <- map_dbl(crews$unit_id, \(id) ammunition_use(sum(filter(strength_in(state, id), coalesce(.data$anti_air, 0) > 0)$toe), "anti-air"))
      crews <- crews[bill > 0, ]
      bill <- bill[bill > 0]
      served <- numeric()
      # 50.2: a unit short of ammunition fires the strength points it can pay for
      for (k in seq_along(bill)) {
        served[k] <- min(bill[k], ammunition_use(floor_safe(usable_stock(state, hex, side, crews$unit_id[k])$ammunition / ammunition_use(1, "anti-air")), "anti-air"))
        if (served[k] > 0) state <- take_supplies(state, hex, side, ammunition = served[k], holder = crews$unit_id[k], case = "46.14")
        if (served[k] < bill[k]) state <- note(state, "46.14", crews$name[k], if (served[k] > 0) " has ammunition for a part of its guns only" else " has no ammunition for its guns")
      }
      share <- set_names(served / ammunition_use(1, "anti-air"), crews$unit_id)[bill > served]
      crews <- crews[served > 0, ]
    }
    firing <- strength_in(state, crews$unit_id)
    if (state$options$logistics && !divided) firing <- paid_guns(firing, share)
    boxed <- get_mark(state, hex, "flak points")
    points <- flak_points(firing, if (is.null(place)) NA else place$kind, kind == "low") + ships + boxed
    if (divided) {
      aimed <- aim_flak(state, hex, side, crews, points - raw_points(firing, "anti_air") - ships - boxed, ships + boxed, if (is.null(allocation)) Inf else allocation[i], str_squish(kinds[i]))
      state <- aimed$state
      firing <- aimed$firing
      points <- aimed$points
      boxed <- min(boxed, aimed$fixed)
    }
    big <- filter(firing, .data$class == "anti-air", str_detect(.data$model, "Heavy"))
    fixed <- heavy %||% (raw_points(big, "anti_air") + boxed)
    left <- max(min(points, fixed), suppress_flak(points, cover))
    heavies <- map_chr(state$planes$plane[rows], plane_kind) %in% c("bomber", "dive-bomber", "flying boat", "transport")
    others <- if (density == "group") sum(state$planes$count[rows][heavies]) else sum(state$planes$count[over][group == "other" & dark == by_night])
    hit <- flak(left, flak_table(kind), sum(state$planes$count[rows]), rolls[2 * i - 1:0], by_night, overhead = others)
    gone <- c(destroyed = hit$destroyed, aborted = hit$aborted)
    shot <- rep(0, length(rows))
    held <- state$planes$count[rows]
    # 46.0: which planes are struck is decided at random, the destroyed before those that turn back
    targets <- rep(rows, held)
    struck <- targets[sample.int(length(targets), min(length(targets), sum(gone)))]
    fate <- rep(names(gone), gone)[seq_along(struck)]
    for (row in rows) for (what in names(gone)) {
      part <- sum(struck == row & fate == what)
      state$planes$count[row] <- state$planes$count[row] - part
      if (what == "destroyed") shot[match(row, rows)] <- part
      if (what == "aborted" && part > 0) state$planes <- bind_rows(state$planes, mutate(state$planes[row, ], count = .env$part, mission = "aborted", armed = if (carries_load(state$planes[row, ])) 0 else aborted_arms(.data$armed, .data$count + .env$part, .env$part)))
    }
    shared <- malta_loss_share(state, rows, shot, state$planes$count[rows])
    state <- shared$state
    state$planes$count[rows] <- state$planes$count[rows] + shot - shared$lost
    state <- ready_at_most(state, rows)
    for (k in seq_along(rows)) {
      if (plane_spec(state$planes$plane[rows[k]], 1)$class != "fighter") next
      state <- add_count(state, state$planes$squadron[rows[k]], "shot down", shared$lost[k])
      crew <- pilots_in(state, state$planes$squadron[rows[k]], hex)
      if (length(crew) == 0 || shared$lost[k] == 0) next
      struck <- if (shared$lost[k] >= held[k]) seq_len(held[k]) else flak_struck(held[k], shared$lost[k])
      state <- pilots_down(state, crew[struck[struck <= length(crew)]])
    }
    state <- note(state, "46.3", left, " flak points over ", hex, " at ", str_squish(kinds[i]), ": ", hit$destroyed, " planes shot down, ", hit$aborted, " turned back")
    state <- set_mark(state, paste(hex, side, str_squish(kinds[i])), "flak fired", 1, "segment")
  }
  state
}

ships_flak <- function(state, hex, side) {
  if (side != "axis" || !str_detect(hex, "^lane ")) return(sum(state$ships$aa[ship_in(state, hex) & (state$ships$type == "SG") == (side == "axis")]))
  sailing <- state$convoys$turn == state$clock$turn & state$convoys$lane == as.numeric(str_extract(hex, "\\d+"))
  convoy_flak(sum(state$convoys$tons[sailing]))
}

planes_over <- function(state, hex, side) {
  which(!is.na(state$planes$mission) & state$planes$target %in% hex & state$planes$side != side & state$planes$count > 0)
}

# 46.25, 46.26: the planes over a hex that flak may fire at, each with its target group
flak_targets <- function(state, hex, side, night = FALSE) {
  over <- planes_over(state, hex, side)
  group <- flak_group(state$planes$mission[over], state$planes$plane[over])
  dark <- night | flight_mark(state, over, "night") > 0
  key <- paste(if_else(dark, "night", "day"), group, if_else(group == "other", state$planes$mission[over], ""))
  tibble(row = over, dark = dark, group = group, key = key)[!is.na(group), ]
}

# F114 B: the anti-air strength points of a hex that have not fired in this step. Infantry, recce and tanks, which
# fire at strafing planes only (46.22), stand first, then the best guns.
flak_guns_left <- function(state, crews) {
  guns <- filter(strength_in(state, crews$unit_id), coalesce(.data$anti_air, 0) > 0, .data$toe > 0) |>
    arrange(.data$unit_id, -.data$anti_air) |>
    mutate(toe = .data$toe - pmin(.data$toe, pmax(0, get_mark(.env$state, .data$unit_id[1], "flak toe fired") - (cumsum(.data$toe) - .data$toe))), .by = "unit_id")
  guns$low_only <- !flak_unit_fires(crews$category[match(guns$unit_id, crews$unit_id)], "other")
  arrange(guns, !.data$low_only, -.data$anti_air, .data$unit_id)
}

# F114 B, 46.0#14, 50.2: the points one target group gets. The air facility and the guns without strength points
# (ships, boxes) come first, then strength points of the units. Each of them fires once in the step and pays for one firing.
aim_flak <- function(state, hex, side, crews, facility, fixed, wanted, name) {
  spot <- paste(hex, side)
  facility <- max(0, facility - get_mark(state, spot, "facility flak fired"))
  fixed <- max(0, fixed - get_mark(state, spot, "fixed flak fired"))
  guns <- flak_guns_left(state, crews)
  held <- facility + fixed + sum(guns$toe * guns$anti_air)
  require_rule(wanted <= held || is.infinite(wanted), "46.0", paste("The flak in", hex, "has", held, "points left for", name, "(F114 B)."))
  from_facility <- min(facility, wanted)
  from_fixed <- min(fixed, wanted - from_facility)
  left <- wanted - from_facility - from_fixed
  each <- ammunition_use(1, "anti-air")
  for (i in seq_len(nrow(guns))) {
    asked <- min(guns$toe[i], ceiling_safe(left / guns$anti_air[i]))
    toe <- asked
    if (state$options$logistics && asked > 0) {
      toe <- min(asked, floor_safe(usable_stock(state, hex, side, guns$unit_id[i])$ammunition / each))
      if (toe > 0) state <- take_supplies(state, hex, side, ammunition = ammunition_use(toe, "anti-air"), holder = guns$unit_id[i], case = "46.14")
      if (toe < asked) state <- note(state, "46.14", crews$name[match(guns$unit_id[i], crews$unit_id)], if (toe > 0) " has ammunition for a part of its guns only" else " has no ammunition for its guns")
    }
    guns$toe[i] <- toe
    left <- max(0, left - toe * guns$anti_air[i])
    if (toe > 0) state <- set_mark(state, guns$unit_id[i], "flak toe fired", get_mark(state, guns$unit_id[i], "flak toe fired") + toe, "segment")
  }
  state <- set_mark(state, spot, "facility flak fired", get_mark(state, spot, "facility flak fired") + from_facility, "segment") |>
    set_mark(spot, "fixed flak fired", get_mark(state, spot, "fixed flak fired") + from_fixed, "segment")
  list(state = state, firing = guns, fixed = from_fixed, points = min(wanted, from_facility + from_fixed + sum(guns$toe * guns$anti_air)))
}

# 50.2: the guns that a unit short of ammunition can pay for, the best first
paid_guns <- function(strength, share) {
  for (id in names(share)) {
    rows <- which(strength$unit_id == as.numeric(id) & coalesce(strength$anti_air, 0) > 0)
    rows <- rows[order(-strength$anti_air[rows])]
    before <- cumsum(c(0, head(strength$toe[rows], -1)))
    strength$toe[rows] <- pmin(strength$toe[rows], pmax(0, share[[id]] - before))
  }
  strength
}

#' @rdname add_planes
#' @export
drop_bombs <- function(state, squadron, target = "units", units = NULL, roll = roll_d66(), night = FALSE, with = NULL, torpedo_roll = roll_d66()) {
  local_rulings(state)
  require_step(state, c("air missions", "malta raid", "convoy resolution"))
  all_rows <- flying_rows(state, c(squadron, with))
  hex <- state$planes$target[all_rows[1]]
  all_rows <- all_rows[state$planes$target[all_rows] == hex]
  rows <- all_rows[state$planes$mission[all_rows] %in% c("bomb", "strafe and bomb")]
  require_rule(length(rows) > 0, "41.0", "These planes are on no bombing mission.")
  strafers <- if (target == "port") all_rows[state$planes$mission[all_rows] %in% c("strafe", "strafe and bomb")] else integer()
  side <- state$planes$side[rows[1]]
  require_rule(all(state$planes$armed[rows] > 0), "41.14", "The planes carry no bombs.")
  require_passage(state, rows)
  aims <- filter(state$marks, .data$subject %in% flight_key(state$planes$squadron[rows], hex), str_starts(.data$mark, "aim "))$mark
  require_rule(length(aims) == 0 || all(aims == paste("aim", target)), "41.12", paste("These bombers were sent against", str_remove(aims[1], "^aim ")))
  if (side == "axis" && base_region(hex) == "Malta" && any(get_mark(state, state$planes$squadron[rows], "role") == 2)) {
    require_rule(target != "fleet", "33.0", "Warships at Valletta are attacked only by land support missions.")
    require_rule(target == "air facility", "44.21", "The strategic raid on Malta bombs its air facilities.")
  }
  night <- night || any(flight_mark(state, rows, "night") > 0)
  spot <- state$map$hexes[match(hex, state$map$hexes$hex), ]
  if (night) {
    require_rule(!regular_waits(state, hex), "41.44", paste("The regular missions over", hex, "are resolved first; planes that will not fly theirs go home (39.31)."))
    require_rule(night_bombing_ok(target, spot$coastal %in% TRUE), if (target == "fleet") "41.34" else "41.37", paste("No night mission against", target))
  }
  if (base_region(hex) == "Tripoli") require_rule(tripoli_target_ok(target), "41.81", "Only the port and grounded planes are bombed there.")
  city <- if (spot$place %in% "major city") fort_level(state, hex) else 0
  require_rule(bombing_allowed(target, city), "41.31", paste("The", target, "in", hex, "may not be bombed."))
  spec <- map2(state$planes$plane[rows], state$planes$configuration[rows], plane_spec) |> list_rbind()
  counts <- state$planes$count[rows]
  ids <- if (target == "fleet") integer() else ids_in_play(state, units)
  # 41.31: the result pins battalion equivalents, chosen as for a barrage (12.2): the units have to be named
  if (target == "units") {
    there <- filter(state$units, .data$active, .data$hex == .env$hex, .data$side != .env$side)
    require_rule(length(ids) > 0, "41.31", paste0("Name the units in ", hex, " that are bombed, in the order in which they are pinned",
                                                  if (nrow(there) > 0) paste0(": ", paste(there$name, collapse = ", ")) else "; no enemy unit is there", "."))
    require_rule(all(ids %in% there$unit_id), "41.31", paste("The units bombed are enemy units in", hex))
  }
  if (target == "trucks" && length(ids) > 0 && any(state$units$category[match(ids, state$units$unit_id)] != "truck")) {
    require_rule(all(spec$strafe_and_bomb %in% TRUE), "41.32", "Only planes with the dual capability bomb attached trucks.")
  }
  if (target == "flak") {
    rated <- map_lgl(ids, \(id) sum(raw_points(strength_in(state, id), "anti_air")) > 0)
    require_rule(all(rated), "41.33", "Only strength points with an anti-air rating are targets of flak destruction.")
  }
  state <- one_target(state, rows[state$planes$mission[rows] == "strafe and bomb"], target, ids)
  load <- coalesce(as.numeric(spec$bombload), 0)
  fish <- load == 0 & coalesce(as.numeric(spec$torpedo), 0) > 0
  require_rule(!any(fish) || target %in% c("fleet", "port"), "41.17", "Torpedoes are used against ships and ports.")
  require_rule(!(night && any(fish)), "41.45", "No torpedoes are carried at night.")
  power <- sum(map2_dbl(strafers, state$planes$count[strafers], \(r, n) n * coalesce(as.numeric(plane_spec(state$planes$plane[r], state$planes$configuration[r])$tacair), 0)))
  if (target == "port" && power > 0) require_rule(!spot$place %in% "major city" || ruling("F51") == "B", "40.55", "Planes may not strafe in a major city.")
  bombs <- counts * if_else(fish & target == "port", coalesce(as.numeric(spec$torpedo), 0), load)
  points <- bomb_points(bombs[!(fish & target == "fleet")], night, if (target == "port") power else 0)
  state$planes$armed[c(rows, if (target == "port") strafers)] <- 0
  state <- set_mark(state, flight_key(state$planes$squadron[rows], hex), "acted", 1, "stage")
  if (night) state <- set_mark(state, hex, "night missions", 1, "stage")
  if (target == "port" && length(strafers) > 0) state <- set_mark(state, flight_key(state$planes$squadron[strafers], hex), "guns fired", 1, "stage")
  tanks <- length(ids) > 0 && all(map_lgl(ids, \(id) all(class_as_target(state, unit_of(state, id)) == "armor")))
  shift <- if (on_map(hex)) bombing_shift(target, fort_level(state, hex), spot$place %in% "major city", target == "units" && tanks) else 0
  result <- if (points > 0) bombard(target, points, "bombs", shift, target == "units" && tanks, roll) else 0
  state <- note(state, "41.5", points, " bomb points on ", target, " in ", hex, ", roll ", roll, ": ", result)
  if (target == "fleet" && any(fish)) {
    tons <- sum(counts[fish] * as.numeric(spec$torpedo[fish]))
    more <- bombard("fleet", tons, "torpedoes", 0, FALSE, torpedo_roll)
    state <- note(state, "41.72", tons, " torpedo points on the fleet in ", hex, ", roll ", torpedo_roll, ": ", more)
    result <- result + more
  }
  if (target == "fleet") {
    require_rule(side == "axis", "41.34", "Axis coastal shipping cannot be bombed.")
    names <- units %||% state$ships$ship[ship_in(state, hex)]
    require_rule(length(names) > 0 && all(names %in% state$ships$ship[ship_in(state, hex)]), "30.32", paste("No such ships are in", hex))
    for (name in names) {
      if (result <= 0 || !name %in% state$ships$ship) next
      part <- min(result, state$ships$current[match(name, state$ships$ship)])
      result <- result - part
      state <- hit_ship(state, name, part)
    }
    return(state)
  }
  if (target == "dump") state <- reveal_dummies(state, hex, other_side(side))
  hit_target(state, hex, if (target == "flak") "guns" else target, result, other_side(side), ids)
}

# 39.2: the kind of target of a bombing mission that a strafed target belongs to
bombed_as <- function(target) {
  kinds <- c(infantry = "units", armor = "units", flak = "units", convoy = "trucks", `first line trucks` = "trucks", planes = "air facility")
  coalesce(unname(kinds[target]), target)
}

# 34.34, 39.2: a combined mission strafes and bombs one and the same target
one_target <- function(state, rows, target, ids = integer()) {
  if (length(rows) == 0) return(state)
  kind <- bombed_as(target)
  struck <- if (kind %in% c("units", "trucks") && length(ids) > 0) paste("struck", kind, ids) else paste("struck", kind)
  for (key in unique(flight_key(state$planes$squadron[rows], state$planes$target[rows]))) {
    before <- filter(state$marks, .data$subject == .env$key, str_starts(.data$mark, "struck "))$mark
    require_rule(length(before) == 0 || any(struck %in% before), "39.2", "A combined mission strafes and bombs the same target.")
    for (each in struck) state <- set_mark(state, key, each, 1, "stage")
  }
  state
}

# planes lost in proportion to the squadrons on the ground, the rest from the front of the list
spread_evenly <- function(gone, held) {
  if (length(held) == 0) return(numeric())
  lost <- floor_safe(gone * held / max(1, sum(held)))
  for (i in seq_along(held)) lost[i] <- lost[i] + min(held[i] - lost[i], max(0, gone - sum(lost)))
  lost
}

# 32.12: a supply unit is a supply dump on the map
dump_rows <- function(state, hex, side) {
  which(state$supplies$hex == hex & state$supplies$side == side &
          (is.na(state$supplies$holder) | state$supplies$kind %in% c("supply unit", "depot")))
}

# 54.12, 32.18: a dummy that is bombed or strafed is discovered
reveal_dummies <- function(state, hex, side) {
  dummy <- state$supplies$hex == hex & state$supplies$side == side & state$supplies$kind %in% c("dummy", "dummy supply unit")
  if (!any(dummy)) return(state)
  case <- if (any(state$supplies$kind[dummy] == "dummy")) "54.12" else "32.18"
  state$supplies <- state$supplies[!dummy, ]
  note(state, case, "a dummy in ", hex, " is revealed and removed")
}

# 32.15: a supply unit without ammunition and fuel is removed
drop_empty_supply <- function(state) {
  empty <- state$supplies$kind %in% c("supply unit", "depot") & state$supplies$ammunition + state$supplies$fuel <= 0
  state$supplies <- state$supplies[!empty, ]
  state
}

hit_target <- function(state, hex, target, result, side, ids = integer(), raid = FALSE) {
  if (result <= 0) return(state)
  if (!raid) state <- set_mark(state, hex, "bombarded", 1, "stage")
  lower <- function(kinds) {
    rows <- which(state$works$hex == hex & state$works$kind %in% kinds)
    state$works$level[rows] <<- pmax(0, state$works$level[rows] - result)
    length(rows) > 0
  }
  damage_dump <- function(percent) {
    rows <- dump_rows(state, hex, side)
    for (kind in c("ammunition", "fuel", "stores", "water")) {
      amount <- state$supplies[[kind]][rows]
      state$supplies[[kind]][rows] <<- if_else(is.finite(amount), amount - ceiling_safe(amount * percent / 100), amount)
    }
    state <<- drop_empty_supply(state)
  }
  is_armor <- map_lgl(ids, \(id) target %in% "units" && all(class_as_target(state, unit_of(state, id)) == "armor"))
  switch(
    target,
    units = for (id in ids) {
      # chart 41.5, note 4: among other targets the first armor takes one off what is left of the result
      if (is_armor[match(id, ids)] && !all(is_armor) && !any(is_armor[seq_len(match(id, ids) - 1)])) result <- result - 1
      size <- if (state$units$category[match(id, state$units$unit_id)] %in% c("tank", "artillery", "anti-tank")) 2 else 1
      if (result < size) break
      result <- result - size
      # 41.91 point 3: whether the unit is in an enemy zone of control when it is pinned, for the movement rules
      zone <- as.numeric(unit_of(state, id)$hex %in% enemy_controlled_from(state, unit_of(state, id)))
      state <- set_units(state, id, air_pinned = TRUE) |> set_mark(id, "air pinned in zone", zone, "turn") |>
        note("41.31", unit_of(state, id)$name, " is pinned from the air", if (zone > 0) " in an enemy zone of control (41.91)" else "")
    },
    flak = for (id in ids) {
      had <- sum(strength_in(state, id)$toe)
      state <- lose_points(state, id, min(had, result))
      result <- result - min(had, result)
    },
    guns = for (id in ids) {
      # 41.33: only strength points with an anti-air rating
      own <- strength_in(state, id)
      rated <- if_else(coalesce(own$anti_air, 0) > 0, own$toe, 0)
      lost <- pmin(rated, pmax(0, result - cumsum(c(0, head(rated, -1)))))
      if (sum(lost) > 0) state <- lose_toe(state, id, lost)
      result <- result - sum(lost)
    },
    trucks = for (id in ids) {
      row <- match(id, state$units$unit_id)
      had <- sum(unlist(state$units[row, c("light", "medium", "heavy")]))
      state <- lose_trucks(state, id, min(had, result))
      result <- result - min(had, result)
    },
    dump = {
      damage_dump(result)
      owed <- if (raid) 0 else dump_truck_loss(result)
      convoys <- filter(state$units, .data$active, .data$hex == .env$hex, .data$side == .env$side, .data$category == "truck", is.na(.data$attached_to))$unit_id
      for (id in convoys) {
        row <- match(id, state$units$unit_id)
        part <- min(owed, sum(unlist(state$units[row, c("light", "medium", "heavy")])))
        if (part > 0) state <- lose_trucks(state, id, part) |> note("41.35", part, " truck points are lost with the dump")
        owed <- owed - part
      }
    },
    `air facility` = {
      standing <- facility_at(state, hex)
      if (base_region(hex) != "Tripoli" && !is.null(standing)) result <- min(result, standing$level)
      if (base_region(hex) != "Tripoli") lower(air_facilities)
      parked <- which(state$planes$base == hex & is.na(state$planes$mission))
      # 41.36: the share is taken of all planes on the ground, the largest squadrons first
      gone <- floor_safe(sum(state$planes$count[parked]) * min(1, result / 10))
      parked <- parked[order(-state$planes$count[parked])]
      lost <- spread_evenly(gone, state$planes$count[parked])
      state$planes$count[parked] <- state$planes$count[parked] - lost
      state <- ready_at_most(state, parked)
      gone <- which(state$works$hex == hex & state$works$kind %in% air_facilities & state$works$level <= 0)
      if (on_map(hex) && length(gone) > 0) {
        state <- note(state, "36.14", "the ", state$works$kind[gone[1]], " in ", hex, " is destroyed")
        state$works <- state$works[-gone, ]
        state <- set_mark(state, hex, "facility lost", 1, "stage")
      }
    },
    fortification = {
      if (get_mark(state, hex, "fortification bombed") > 0) return(note(state, "41.37", "one fortification level a stage is lost in ", hex))
      state <- set_mark(state, hex, "fortification bombed", 1, "stage")
      if (!state$map$hexes$place[match(hex, state$map$hexes$hex)] %in% "major city") state <- set_mark(state, hex, "facility hit", 1, "stage")
      if (!any(state$works$hex == hex & state$works$kind == "fortification")) {
        level <- fort_level(state, hex)
        if (level > 0) state$works <- bind_rows(state$works, tibble(hex = hex, kind = "fortification", level = level, max_level = level, side = side))
      }
      result <- 1
      lower("fortification")
    },
    port = {
      port <- if (on_map(hex)) state$map$hexes$name[match(hex, state$map$hexes$hex)] else hex
      if (!port %in% state$ports$port) state$ports <- bind_rows(state$ports, tibble(port = port, level = port_spec(port)$level, blocked = 0, bombed = FALSE))
      row <- match(port, state$ports$port)
      state$ports$level[row] <- max(0, state$ports$level[row] - result)
      state$ports$bombed[row] <- TRUE
    },
    railroad = ,
    road = {
      state$works <- bind_rows(state$works, tibble(hex = hex, kind = paste("destroyed", target), level = 0, max_level = 1, side = side))
      if (target == "road") state <- tear_road(state, hex)
    }
  )
  state
}

#' @rdname add_planes
#' @export
strafe_target <- function(state, squadron, target = "infantry", units = NULL, roll = roll_d66(), dice = roll_d6(3)) {
  local_rulings(state)
  require_step(state, c("air missions", "malta raid"))
  rows <- flying_rows(state, squadron)
  rows <- rows[state$planes$mission[rows] %in% c("strafe", "strafe and bomb")]
  require_rule(length(rows) > 0, "40.51", "These planes are on no strafing mission.")
  require_rule(target != "port", "40.66", "A port is strafed as part of a bombing raid; name the strafers in drop_bombs().")
  require_rule(all(state$planes$armed[rows] > 0 | state$planes$mission[rows] == "strafe and bomb"), "38.43", "The planes have no ammunition.")
  require_passage(state, rows)
  hex <- state$planes$target[rows[1]]
  keys <- flight_key(state$planes$squadron[rows], hex)
  require_rule(all(get_mark(state, keys, "strafed") == 0), "40.53", "Each plane strafes one target on a mission.")
  aims <- filter(state$marks, .data$subject %in% keys, str_starts(.data$mark, "aim "))$mark
  require_rule(length(aims) == 0 || all(aims %in% paste("aim", c(target, if (all(state$planes$mission[rows] == "strafe and bomb")) bombed_as(target)))), "40.52", paste("These planes were sent against", str_remove(aims[1], "^aim ")))
  side <- other_side(state$planes$side[rows[1]])
  if (side == "commonwealth" && base_region(hex) == "Malta" && any(get_mark(state, state$planes$squadron[rows], "role") == 2)) {
    require_rule(target == "planes", "44.21", "The strategic raid on Malta is made on its air facilities.")
  }
  power <- sum(map2_dbl(rows, state$planes$count[rows], \(r, n) n * coalesce(as.numeric(plane_spec(state$planes$plane[r], state$planes$configuration[r])$tacair), 0)))
  city <- state$map$hexes$place[match(hex, state$map$hexes$hex)] %in% "major city"
  ids <- ids_in_play(state, units)
  classes <- map(ids, \(id) class_as_target(state, unit_of(state, id)))
  if (target == "infantry") require_rule(all(map_lgl(classes, \(k) "infantry" %in% k)), "40.54", "Only infantry-type units are strafed as infantry.")
  if (target == "armor") require_rule(all(map_lgl(classes, \(k) "armor" %in% k)), "40.65", "Only units with an armor protection rating are strafed as armor.")
  if (target == "pipeline") {
    pipes <- state$works$hex[state$works$kind == "pipeline" & state$works$side %in% side]
    require_rule(hex %in% pipes, "40.67", paste("There is no enemy pipeline in", hex))
  }
  fort <- if (fort_level(state, hex) > 0 || any(state$works$hex == hex & state$works$kind == "fortification")) fort_level(state, hex)
  result <- strafe(power, target, fort, city, state$planes$plane[rows], roll, dice, state$planes$configuration[rows])
  state <- one_target(state, rows[state$planes$mission[rows] == "strafe and bomb"], target, ids)
  state$planes$armed[rows[state$planes$mission[rows] == "strafe"]] <- 0
  state <- set_mark(state, keys, "strafed", 1, "stage") |> set_mark(keys, "acted", 1, "stage") |> set_mark(keys, "guns fired", 1, "stage")
  state <- note(state, "40.8", power, " TacAir on ", target, " in ", hex, ", roll ", roll, ": ", result)
  if (target == "dump") state <- reveal_dummies(state, hex, side)
  if (result == 0) return(state)
  if (target == "infantry") {
    carried <- ids[map_lgl(ids, \(id) unit_mover(state, id) != "foot")] |> map_int(\(id) carrier_of(state, id))
    for (id in carried[!is.na(carried)]) state <- lose_trucks(state, id, result, carried_men = TRUE) |> note("40.61", "the trucks that carried the infantry are lost with it")
    state <- hit_target(state, hex, "flak", result, side, ids)
    return(state)
  }
  if (target %in% c("convoy", "first line trucks")) return(hit_target(state, hex, "trucks", result, side, ids))
  if (target == "dump") {
    rows <- dump_rows(state, hex, side)
    for (kind in c("ammunition", "fuel", "stores", "water")) {
      amount <- state$supplies[[kind]][rows]
      state$supplies[[kind]][rows] <- if_else(is.finite(amount), amount - ceiling_safe(amount * result / 100), amount)
    }
    state <- drop_empty_supply(state)
    return(note(state, "40.64", result, "% of the dump in ", hex, " is destroyed"))
  }
  if (target == "pipeline") {
    return(cut_pipeline(state, hex, side) |> note("40.67", "the pipeline in ", hex, " is destroyed"))
  }
  if (target == "planes") {
    parked <- which(state$planes$base == hex & is.na(state$planes$mission) & state$planes$side == side)
    for (row in parked) {
      gone <- min(result, state$planes$count[row])
      result <- result - gone
      state$planes$count[row] <- state$planes$count[row] - gone
      state <- ready_at_most(state, row)
      state <- add_count(state, state$planes$squadron[row], "strafed on the ground", gone)
    }
  }
  if (target == "armor") {
    for (id in ids) {
      hit <- absorb_damage(filter(strength_in(state, id), .data$toe > 0), result)
      own <- strength_in(state, id)
      state <- lose_toe(state, id, coalesce(hit$lost[match(own$model, hit$model)], 0))
      result <- 0
    }
  }
  state
}

planes_out <- function(state, key) {
  out <- which(!is.na(state$planes$mission))
  length(out) > 0 && (key == "strategic maintenance" || any(get_mark(state, state$planes$squadron[out], "role") != 2))
}

#' @rdname add_planes
#' @export
return_planes <- function(state, rolls = NULL) {
  local_rulings(state)
  flown <- which(!is.na(state$planes$mission))
  out <- integer()
  if (state$options$strict && current_step(state)$key != "strategic maintenance") {
    out <- flown[get_mark(state, state$planes$squadron[flown], "role") == 2]
    flown <- setdiff(flown, out)
  }
  stranded <- map2_lgl(state$planes$base[flown], state$planes$side[flown], \(base, side) base_lost(state, base, side)) & flight_mark(state, flown, "aim stay") == 0
  doomed <- flown[flight_mark(state, flown, "crash") > 0 | stranded]
  if (length(doomed) > 0) {
    need <- 2 * sum(state$planes$count[doomed])
    rolls <- rolls %||% roll_d6(need)
    used <- 0
    for (row in doomed) {
      saved <- 0
      crew <- pilots_in(state, state$planes$squadron[row], state$planes$target[row])
      for (i in seq_len(state$planes$count[row])) {
        fate <- crash_landing(rolls[used + 1:2])
        saved <- saved + fate$plane
        used <- used + 2
        # 37.23: the pilot of a lost plane dies or returns a game-turn later
        at <- match(crew[i], state$pilots$id)
        if (fate$plane || is.na(at)) next
        state$pilots$alive[at] <- fate$pilot
        if (fate$pilot) state$pilots$grounded[at] <- stage_index(state) + 2
        state <- note(state, "37.23", "the pilot rated ", state$pilots$rating[at], " of ", state$planes$squadron[row], if (fate$pilot) " returns in a game-turn" else " is killed")
      }
      # 37.23: the planes that crash land are recovered in the next stage and ready in the stage after it
      state <- add_count(state, state$planes$squadron[row], paste("crash landed", state$planes$plane[row], state$planes$base[row]), saved, "stage")
      state <- note(state, "37.23", state$planes$count[row] - saved, " planes of ", state$planes$squadron[row], " are lost in crash landings")
      state$planes$count[row] <- saved
    }
  }
  # 38.43, 38.45, 40.75, 50.2: the bombload is spent on every flight, the TacAir only in air combat, strafing and flak suppression.
  fired <- flight_mark(state, flown, "guns fired") > 0 | state$planes$mission[flown] == "flak suppression"
  if (any(fired)) state <- set_mark(state, unique(state$planes$squadron[flown[fired]]), "guns empty", 1, "game")
  bombed <- flight_mark(state, flown, "bombs jettisoned") > 0 | map_lgl(flown, \(row) carries_load(state$planes[row, ]))
  state$planes$armed[flown[fired | bombed]] <- 0
  stays <- flown[flight_mark(state, flown, "aim stay") > 0]
  state$planes$base[stays] <- state$planes$target[stays]
  away <- flight_key(state$planes$squadron[out], state$planes$target[out])
  state$marks <- filter(state$marks, !str_detect(.data$subject, " @ ") | .data$subject %in% .env$away)
  if (!is.null(state$pilots)) state$pilots$flying[!flight_key(state$pilots$squadron, state$pilots$flying) %in% away] <- NA_character_
  waiting <- state$planes[out, ]
  # 45.63, 45.66: a squadron without a plane left still rolls for what was shot down
  gone <- setdiff(state$planes$squadron, state$planes$squadron[state$planes$count > 0])
  gone <- gone[!table_squadron(gone) & get_mark(state, gone, "shot down") + get_mark(state, gone, "strafed on the ground") > 0]
  if (length(gone) > 0) {
    state$fallen <- state$planes[match(gone, state$planes$squadron), ] |>
      mutate(count = 0, refitted = 0, fuelled = 0, armed = 0, mission = NA_character_, target = NA_character_, configuration = 1)
  }
  home <- if (length(out) > 0) state$planes[-out, ] else state$planes
  if (any(table_squadron(home$squadron))) home <- filter(home, !table_squadron(.data$squadron))
  home <- home |>
    mutate(home = is.na(.data$mission), mission = NA_character_, target = NA_character_) |>
    summarise(count = sum(.data$count), refitted = sum(.data$refitted), fuelled = sum(.data$fuelled), armed = sum(.data$armed), pilot = max(.data$pilot),
              configuration = 1, .by = c("plane", "side", "nation", "squadron", "base", "mission", "target")) |>
    filter(.data$count > 0) |>
    select(all_of(names(state$planes)))
  state$planes <- if (length(out) > 0) bind_rows(home, waiting) else home
  if (length(out) > 0) state <- note(state, "38.32", "planes on strategic missions return in the strategic air recovery")
  note(state, "37.23", "planes return to base")
}

#' Squadrons, aborts, scrambles and special flights in a game
#'
#' `add_sgsu()` puts the ground support unit of a squadron on the map, a vehicle
#' unit without stacking points that carries the squadron's name (35.0, 35.1,
#' 35.11, 35.12, 35.13, 35.2): within the numbers of 34.82, six to an airfield hex (36.12,
#' 36.14), after the waits of 34.82 and 35.18. It arrives in a Tripoli or Tunisia
#' box, or at Alexandria or Cairo, and drives to its planes in the truck convoy
#' phase; captured planes get a unit of the captor (34.82). `supply_sgsus()` takes the fuel,
#' water and stores each unit needs; one that goes without refits no planes that
#' stage (35.14). `overrun_sgsu()` removes a ground unit that an enemy combat unit
#' has reached while no friendly combat unit stood with it (35.12); its planes on
#' the ground are captured and fly for the captor a game-turn later, or are
#' destroyed (35.27). `reassign_planes()` moves planes between squadrons at one
#' base in the organization phase (35.22, 35.25). `withdraw_squadron()` takes a
#' Commonwealth squadron with all its planes out of play from Malta or map section E
#' (34.85); the special squadrons that the schedule names are among them (34.86).
#'
#' `abort_mission()` sends planes home before they have acted (39.31, 39.32,
#' 45.14): all or some (39.34), fighters within ten maneuver points of the best
#' enemy patrol fighter (39.35), others behind a sufficient screen (39.36, 39.37),
#' never fighters on offensive patrol or those that screen (39.37, 40.26). The
#' fuel and the bombs are spent (39.33, 41.13). `assign_scramble()` keeps
#' fighters on the ground for a scramble (40.31): they fly no other mission in that
#' stage, and in a strict game only they may scramble (40.32). `scramble_planes()`
#' rolls for a squadron on the ground to reach enemy planes (37.14, 40.3, 40.32 to
#' 40.34): the whole ready or assigned part of one squadron, never its reserve
#' (35.26), not one set aside for strategic missions (39.16), by night only night fighters against a night mission (40.91, 41.46). Planes that fail have
#' flown all the same (40.33). `intercept_mission()` lets three or more fighters on
#' offensive patrol fight a mission whose path enters their air zone, once a
#' stage and not at night (40.23, 40.27, 39.44, 42.12): its escort first, with the
#' larger side as the attacker (45.16, 45.18), then the screened planes with the
#' fighters in excess (45.32). `search_at_night()` rolls
#' for patrolling fighters to find night bombers in their own hex (41.46, 41.47).
#' `jettison()` drops extra tanks or bombs (38.26, 41.16, 45.7): the plane fights
#' at its better maneuver rating, a fighter-bomber becomes a fighter and bombs
#' nothing, and a plane now beyond its range crash lands on return.
#' `emergency_flight_from()` lets fuelled planes, reserves too, escape an enemy
#' next to their base at twice their range (37.3, 37.31 to 37.34), once (37.35);
#' planes in a major city are in no such danger (1979 erratum to 37.31).
#' `land_elsewhere()` sends planes whose base is lost to another facility, or to a
#' crash landing (37.23, 36.13). `assign_pilot()` gives a fighter squadron its
#' pilot (34.23, 35.24, 40.12 to 40.16). `recover_planes()` rolls for fighters
#' shot down and planes strafed on the ground (40.17, 40.63, 45.61, 45.62): a
#' fighter comes home on a one (45.63) and is mended for the same supplies without
#' a roll (45.64), its pilot lives on a one or two (45.66), and a mended plane
#' flies a game-turn later. The first rolls for fighters shot down are those of
#' the rated pilots who went down: one who lives flies again three stages later
#' (40.17), the others leave the roster.
#' `storm_refits()` undoes a fifth of the refits in a sandstorm (38.37).
#' `lay_mines()` rolls for each six bombers over a port (41.39).
#' `reconnoitre_hex()` reports enemy units, tanks first and dummy tanks among them
#' with three strength points (42.23, 42.24); the owner may misstate a strength by
#' up to two points. `decline_air_combat()` is for the case that neither side wants
#' to fight over a hex without fighters on offensive patrol: all planes there go
#' home and their missions are cancelled (45.14).
#' `deliver_by_air()` lands or drops a unit or supplies (42.3, 42.32 to 42.37, 42.4,
#' 42.41 to 42.48).
#'
#' @inheritSection game_actions Units out of play
#' @param state A game.
#' @param squadron,from,to Names of squadrons; for `land_elsewhere()` and
#'   `emergency_flight_from()` `to` is a base.
#' @param hex Hex.
#' @param nation Nation.
#' @param usaaf Whether the unit is American.
#' @param side Side, or `NULL` for both.
#' @param sgsu Name or number of the ground support unit.
#' @param destroy Whether the captor destroys the planes.
#' @param count Number of planes.
#' @param roll,rolls Dice.
#' @param night Whether the mission is flown at night.
#' @param path Hexes of a flight path.
#' @param misstated Strength points the owner adds to what is told of each unit,
#'   from -2 to 2.
#' @param target Squadron that is intercepted.
#' @param pairing See [match_up()].
#' @param what `"tanks"` or `"bombs"`.
#' @param distance Distance in hexes for a flight off the map.
#' @param plane Type of plane in a squadron of several types.
#' @param configuration Line of the aircraft chart the planes fly with; the first
#'   that scrambles if left out.
#' @param pilot Pilot rating; one German pilot is rated 6 (40.15).
#' @param moved Whether the pilot comes from another squadron, which he then leaves
#'   (40.13): the one named in `from`, or the first with a pilot of that rating.
#' @param new_type Whether he must learn another type of plane.
#' @param type Which of the withdrawals due the squadron counts for; the first it
#'   fits if `NULL`.
#' @param aces Whether pilots earn their own ratings (40.18).
#' @param unit Unit number or name.
#' @param ammunition,fuel,stores,water Supplies carried.
#' @param feature_distance Hexes from the drop hex to the nearest recognizable
#'   feature (42.44), measured on the map if left out.
#'
#' @returns A game.
#' @family aircraft
#' @export
#' @examples
#' game <- game_new(example_map(), air = TRUE, strict = FALSE) |>
#'   add_planes("Hurricane Mk. I", 12, "C2002", "Commonwealth", "33 Sqn") |>
#'   add_sgsu("33 Sqn", "C2002") |>
#'   add_planes("Ju. 87B", 9, "C2009", "German", "I/StG 1") |>
#'   fly_mission("I/StG 1", "C2004", "bomb") |>
#'   abort_mission("I/StG 1", count = 3) |>
#'   assign_scramble("33 Sqn") |>
#'   scramble_planes("33 Sqn", "C2004", roll = 2)
#' game$planes
#' game_log(game)
#' # Neither side wants to fight over C2005: all planes go home
#' met <- game_new(example_map(), air = TRUE, strict = FALSE) |>
#'   add_planes("Hurricane Mk. I", 12, "C2002", "Commonwealth", "33 Sqn") |>
#'   add_planes("C.R. 42 Falco", 9, "C2009", "Italian", "150a") |>
#'   fly_mission("33 Sqn", "C2005", "CAP-D") |>
#'   fly_mission("150a", "C2005", "CAP-D") |>
#'   decline_air_combat("C2005")
#' met$planes[, c("squadron", "mission")]
#' air_game <- function(...) game_new(example_map(), air = TRUE, strict = FALSE, ...)
#'
#' # A pilot joins, planes change squadron, and an enemy reaches the base
#' base <- air_game(turn = 30) |>
#'   add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
#'   add_planes("Hurricane Mk. I", 5, "C2002", squadron = "80 Sqn") |>
#'   add_sgsu("33 Sqn", "C2002") |>
#'   assign_pilot("33 Sqn", pilot = 3) |>
#'   reassign_planes("33 Sqn", "80 Sqn", count = 2)
#' base$planes[, c("squadron", "count", "pilot")]
#' # An emergency flight lands at an air facility (42.11)
#' base$works <- tibble::tibble(hex = "C2009", kind = "airfield", level = 6, max_level = 6,
#'   side = "commonwealth")
#' lost <- base |>
#'   add_custom_unit("Panzer", "German", "C2003", strength_of("Pz III H", 5)) |>
#'   emergency_flight_from("80 Sqn", "C2009", rolls = c(1, 3, 4, 6, 2)) |>
#'   overrun_sgsu("33 Sqn")
#' tail(game_log(lost)[, c("case", "text")], 4)
#'
#' # Upkeep with the logistics game and no dump, a withdrawal, a sandstorm
#' hungry <- game_new(example_map(), air = TRUE, logistics = TRUE, strict = FALSE) |>
#'   add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
#'   add_sgsu("33 Sqn", "C2002") |>
#'   supply_sgsus()
#' tail(game_log(hungry)$text, 1)
#' malta <- air_game() |>
#'   add_planes("Hurricane Mk. I", 12, "Luqa", squadron = "261 Sqn") |>
#'   withdraw_squadron("261 Sqn")
#' tail(game_log(malta)$text, 1)
#' storm <- air_game() |> add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn")
#' storm$weather <- list(kind = "sandstorm", sections = "C")
#' storm_refits(storm)$planes[, c("squadron", "count", "refitted")]
#'
#' # Interception from an air zone, a night search, jettisoned bombs
#' met <- air_game() |>
#'   add_planes("Ju. 87B", 3, "C2009", "German", "StG") |>
#'   add_planes("Hurricane Mk. I", 3, "C2002", squadron = "33 Sqn") |>
#'   fly_mission("33 Sqn", "C2006", "CAP-O") |>
#'   fly_mission("StG", "C2003", "bomb") |>
#'   intercept_mission("33 Sqn", "StG", path = paste0("C200", 9:3),
#'                     rolls = c(66, 11, 66, 66, 66, 66))
#' tail(game_log(met)[, c("case", "text")], 2)
#' dark <- air_game() |>
#'   add_planes("Wellington Mk. I", 6, "C2002", squadron = "37 Sqn") |>
#'   add_planes("C.R. 42 Falco", 3, "C2009", "Italian", "150a") |>
#'   fly_mission("37 Sqn", "C2010", "bomb", configuration = 2, night = TRUE, aim = "port") |>
#'   fly_mission("150a", "C2010", "CAP-O", night = TRUE) |>
#'   search_at_night("150a", roll = 1)
#' tail(game_log(dark)$text, 1)
#' light <- air_game() |>
#'   add_planes("Hurricane Mk. IIB", 6, "C2002", squadron = "274 Sqn") |>
#'   fly_mission("274 Sqn", "C2005", "bomb", configuration = 3) |>
#'   jettison("274 Sqn", "bombs")
#' light$planes[, c("squadron", "mission", "configuration")]
#'
#' # A fighter shot down is recovered on a one; a base is lost while planes are up
#' home <- air_game() |>
#'   add_planes("Bf. 109E", 3, "C2009", "German", "JG 27") |>
#'   add_planes("Hurricane Mk. I", 2, "C2002", squadron = "33 Sqn") |>
#'   fly_mission("JG 27", "C2005", "CAP-O") |>
#'   fly_mission("33 Sqn", "C2005", "CAP-D") |>
#'   fight_planes("JG 27", "33 Sqn", rolls = c(66, 11, 66, 66, 66)) |>
#'   return_planes() |>
#'   recover_planes("33 Sqn", rolls = 1)
#' tail(game_log(home)$text, 1)
#' stray <- air_game() |>
#'   add_planes("Hurricane Mk. I", 2, "C2002", squadron = "33 Sqn") |>
#'   fly_mission("33 Sqn", "C2008", "CAP-O") |>
#'   add_custom_unit("Panzer", "German", "C2002", strength_of("Pz III H", 5)) |>
#'   land_elsewhere("33 Sqn")
#' tail(game_log(stray)$text, 1)
#'
#' # Mines in a port, reconnaissance of a hex, an airborne drop
#' mined <- air_game() |>
#'   add_planes("He. 111", 12, "C2009", "German", "KG 26") |>
#'   fly_mission("KG 26", "Tobruk", "mine", distance = 40) |>
#'   lay_mines("KG 26", rolls = c(1, 6))
#' mined$ports
#' seen <- air_game() |>
#'   add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian")) |>
#'   add_custom_unit("Tanks", "Italian", "C2004", strength_of("Pz III H", 5)) |>
#'   add_planes("167 Maryland", 4, "C2002", squadron = "39 Sqn") |>
#'   fly_mission("39 Sqn", "C2004", "reconnaissance") |>
#'   reconnoitre_hex("39 Sqn", roll = 3)
#' tail(game_log(seen)[, c("case", "text")], 2)
#' dropped <- air_game() |>
#'   add_custom_unit("Folgore para", "Italian", "C2009", strength_of("s", 4, "Italian")) |>
#'   add_planes("Ju. 52/3m", 6, "C2009", "German", "KGzbV") |>
#'   fly_mission("KGzbV", "C2005", "airdrop") |>
#'   deliver_by_air("KGzbV", unit = "Folgore para")
#' tail(game_log(dropped)$text, 1)
add_sgsu <- function(state, squadron, hex = "C2002", nation = "Commonwealth", usaaf = FALSE) {
  local_rulings(state)
  hex <- hex_id(hex)
  side <- if (nation == "Commonwealth") "commonwealth" else "axis"
  lost <- get_mark(state, squadron, "sgsu lost", NA)
  # 34.82: the ground support units arrive in the naval convoy arrival phase, in the boxes or at Alexandria or Cairo.
  if (state$options$strict) {
    require_step(state, "arrival")
    require_rule(hex %in% sgsu_ports(side), "34.82", if (side == "axis") "Axis ground support units arrive in a Tripoli or Tunisia box." else "Commonwealth ground support units arrive at Alexandria or Cairo.")
  }
  require_rule(!any(state$planes$squadron == squadron & state$planes$side != side & state$planes$count > 0), "34.82", paste("The planes of", squadron, "belong to the other side."))
  require_rule(sgsu_may_arrive(nation, state$clock$turn, usaaf, lost), if (usaaf) "35.18" else "34.82", paste("The ground support unit of", squadron, "may not enter yet."))
  crews <- filter(state$units, .data$active, .data$category == "sgsu", .data$nation == .env$nation)
  # 34.82: planes count for their nation, captured ones for the nation whose unit has them.
  based <- sum(state$planes$count[state$planes$side == side & on_map(state$planes$base) &
                                    (side == "commonwealth" | state$planes$nation == nation | state$planes$nation == "Commonwealth" & state$planes$squadron %in% c(squadron, crews$name))])
  have <- nrow(crews)
  require_rule(have < sgsu_limit(nation, based), "34.82", paste(nation, "planes on the map allow", sgsu_limit(nation, based), "ground support units."))
  require_rule(have < sgsu_counters[[nation]] || extra_sgsu_ok(nation, off_map_full(state), off_map_share(state, nation), usaaf), "34.82",
               paste("The game has", sgsu_counters[[nation]], nation, "ground support counters, and more need", if (nation == "Commonwealth") "full facilities off the map." else "30% of its planes off the map."))
  place <- facility_at(state, hex)
  if (!is.null(place)) require_rule(nrow(sgsu_at(state, hex, "axis")) + nrow(sgsu_at(state, hex, "commonwealth")) < sgsu_room(place$kind), "36.12",
                                    paste("A", place$kind, "holds", sgsu_room(place$kind), "ground support units."))
  state <- add_custom_unit(state, squadron, nation, hex, category = "sgsu")
  if (usaaf) state$units$id_code[nrow(state$units)] <- "USAAF"
  note(state, "35.11", "the ground support unit of ", squadron, " is in ", hex)
}

sgsu_ports <- function(side) if (side == "axis") c("Tripoli", "Tripolitania", "Tunis", "Gabes", "Tunisia") else c(hexes_of("Alexandria"), hexes_of("Cairo"))

#' @rdname add_sgsu
#' @export
supply_sgsus <- function(state, side = NULL) {
  local_rulings(state)
  crews <- filter(state$units, .data$active, .data$category == "sgsu", on_map(.data$hex))
  if (!is.null(side)) crews <- filter(crews, .data$side == .env$side)
  if (!state$options$logistics) return(state)
  need <- sgsu_upkeep(as.numeric(current_step(state)$stage) <= 1)
  for (i in seq_len(nrow(crews))) {
    crew <- crews[i, ]
    have <- usable_stock(state, crew$hex, crew$side, crew$unit_id)
    if (have$fuel >= need$fuel && have$water >= need$water && have$stores >= need$stores) {
      state <- take_supplies(state, crew$hex, crew$side, fuel = need$fuel, stores = need$stores, water = need$water, holder = crew$unit_id, case = "35.14")
    } else {
      state <- set_mark(state, crew$unit_id, "unsupplied", 1, "stage") |> note("35.14", crew$name, " lacks supplies and refits no planes")
    }
  }
  state
}

#' @rdname add_sgsu
#' @export
overrun_sgsu <- function(state, sgsu, destroy = FALSE) {
  local_rulings(state)
  crew <- unit_in_play(state, sgsu)
  require_rule(crew$category == "sgsu" && crew$active, "35.12", paste(crew$name, "is no ground support unit."))
  guarded <- nrow(combat_units(state, crew$side, crew$hex)) > 0
  require_rule(!guarded && enemy_next_to(state, crew$hex, crew$side), "35.12", paste(crew$name, "is not exposed to an enemy combat unit."))
  lose_sgsu(state, crew, destroy)
}

lose_sgsu <- function(state, crew, destroy = FALSE) {
  state <- leave_play(state, crew$unit_id) |>
    set_mark(crew$name, "sgsu lost", state$clock$turn, "game") |>
    note("35.12", crew$name, " is eliminated")
  rows <- which(state$planes$squadron == crew$name & state$planes$base == crew$hex & is.na(state$planes$mission) & state$planes$count > 0)
  if (length(rows) == 0) return(state)
  taken <- sum(state$planes$count[rows])
  if (destroy) {
    state$planes <- state$planes[-rows, ]
    return(note(state, "35.27", taken, " planes of ", crew$name, " are destroyed on the ground"))
  }
  prize <- paste("captured", crew$name)
  state$planes$squadron[rows] <- prize
  state$planes$side[rows] <- other_side(crew$side)
  state$planes$pilot[rows] <- 0
  set_mark(state, prize, "usable from", state$clock$turn + 1, "game") |>
    note("35.27", taken, " planes of ", crew$name, " are captured")
}

#' @rdname add_sgsu
#' @export
reassign_planes <- function(state, from, to, count = 1) {
  local_rulings(state)
  require_step(state, "reorganization")
  a <- planes_of(state, from)[1]
  b <- planes_of(state, to)[1]
  old <- state$planes[a, ]
  new <- state$planes[b, ]
  require_rule(old$base == new$base && old$side == new$side, "35.22", "Planes that change squadron elsewhere fly a transfer mission to the new base.")
  orphan <- get_mark(state, from, "sgsu lost", NA) %in% state$clock$turn || (on_map(old$base) && !from %in% sgsu_at(state, old$base, old$side)$name &&
    !is.na(get_mark(state, from, "sgsu lost", NA)))
  ready <- squadron_capacity(new$nation, state$clock$turn)[["ready"]]
  require_rule(may_change_squadron(orphan, new$count, ready), "35.22", paste(to, "has half its planes or more, and", from, "has its ground support unit."))
  class <- c(fighter = "fighter", transport = "transport", bomber = "bomber", `dive-bomber` = "bomber", `flying boat` = "bomber")[plane_kind(new$plane)]
  require_rule(squadron_takes(new$nation, old$nation, unname(class), old$plane), "35.21", paste(to, "does not take", old$plane))
  require_rule(count >= 1 && count <= old$count && whole_planes(count), "35.22", paste(from, "has", old$count, "planes."))
  held <- sum(state$planes$count[state$planes$squadron == to])
  most <- sum(squadron_capacity(new$nation, state$clock$turn))
  require_rule(held + count <= most, "35.23", paste(to, "holds", held, "planes and may have", most))
  share <- function(x) min(x, count)
  moved <- mutate(old, squadron = .env$to, count = .env$count, refitted = share(old$refitted), fuelled = share(old$fuelled), armed = share(old$armed), pilot = new$pilot)
  state$planes$count[a] <- old$count - count
  state$planes$refitted[a] <- old$refitted - moved$refitted
  state$planes$fuelled[a] <- old$fuelled - moved$fuelled
  state$planes$armed[a] <- old$armed - moved$armed
  state$planes <- filter(bind_rows(state$planes, moved), .data$count > 0)
  note(state, "35.25", count, " ", old$plane, " go from ", from, " to ", to)
}

#' @rdname add_sgsu
#' @export
withdraw_squadron <- function(state, squadron, type = NULL) {
  local_rulings(state)
  rows <- which(state$planes$squadron == squadron)
  require_rule(length(rows) > 0 && all(state$planes$side[rows] == "commonwealth"), "34.85", "Only Commonwealth squadrons are withdrawn.")
  bases <- state$planes$base[rows]
  require_rule(all(withdrawal_base(bases)), "34.85", "Squadrons are withdrawn from Malta or map section E.")
  gone <- sum(state$planes$count[rows])
  due <- filter(withdrawals_due(state), .data$due > 0)
  open <- keep(type %||% due$type, \(t) squadron %in% withdrawal_candidates(state, t)$squadron)
  if (length(open) > 0) {
    asked <- special_withdrawals(state, open[1])
    fits <- squadron %in% asked$squadrons
    left <- due$due[due$type == open[1]]
    require_rule(fits || length(asked$squadrons) == 0 || left > asked$due, "34.86", paste("The schedule asks for", asked$due, "more squadron with 12 of the planes it names."))
    state <- add_count(state, "withdrawn", open[1], 1, "turn")
    if (fits && asked$due > 0) state <- add_count(state, "withdrawn as asked", open[1], 1, "turn")
  }
  state$planes <- state$planes[-rows, ]
  if (!is.null(state$pilots)) state$pilots <- filter(state$pilots, .data$squadron != .env$squadron)
  note(state, "34.85", squadron, " is withdrawn with ", gone, " planes and its pilots")
}

#' @rdname add_sgsu
#' @export
abort_mission <- function(state, squadron, count = NULL) {
  local_rulings(state)
  row <- flying_rows(state, squadron)[1]
  mine <- state$planes[row, ]
  key <- flight_key(mine$squadron, mine$target)
  require_rule(get_mark(state, key, "acted") == 0, "39.31", paste(squadron, "has already acted on this mission."))
  dark <- get_mark(state, key, "night") > 0
  foes <- fighter_rows(state, mine$target, other_side(mine$side))
  enemy <- sum(state$planes$count[foes])
  if (enemy > 0) {
    require_rule(mine$mission != "CAP-O", "40.26", "Fighters on offensive patrol may not decline combat.")
    mates <- which(!is.na(state$planes$mission) & state$planes$target %in% mine$target & state$planes$side == mine$side & state$planes$count > 0)
    wards <- mates[!state$planes$mission[mates] %in% c("CAP-O", "CAP-D", "aborted")]
    require_rule(mine$mission != "CAP-D" || length(wards) == 0, "39.37", "Fighters that screen other planes may not abort.")
    best <- max(map2_dbl(state$planes$plane[foes], state$planes$configuration[foes], \(p, c) plane_maneuver(p, c, dark)))
    screen <- sum(state$planes$count[mates][state$planes$mission[mates] == "CAP-D"])
    fighter <- plane_spec(mine$plane, mine$configuration)$class == "fighter"
    require_rule(may_abort(fighter, plane_maneuver(mine$plane, mine$configuration, dark), best, screen, enemy), if (fighter) "39.35" else "39.36",
                 paste(squadron, "cannot get away from the enemy fighters."))
  }
  count <- count %||% mine$count
  require_rule(count >= 1 && count <= mine$count && whole_planes(count), "39.34", paste(squadron, "has", mine$count, "planes on this mission."))
  state$planes$count[row] <- mine$count - count
  state$planes <- filter(bind_rows(state$planes, mutate(mine, count = .env$count, mission = "aborted", armed = if (carries_load(mine)) 0 else aborted_arms(.data$armed, .env$mine$count, .env$count))), .data$count > 0)
  state$planes$armed <- pmin(state$planes$armed, state$planes$count)
  note(state, "39.32", count, " planes of ", squadron, " abort; fuel and bombs are spent (39.33)")
}

#' @rdname add_sgsu
#' @export
decline_air_combat <- function(state, hex) {
  local_rulings(state)
  require_step(state, c("air combat", "malta raid", "convoy resolution"))
  hex <- if (str_detect(hex, "^lane ")) hex else hex_id(hex)
  rows <- which(!is.na(state$planes$mission) & !state$planes$mission %in% "aborted" & state$planes$target %in% hex & state$planes$count > 0)
  require_rule(length(unique(state$planes$side[rows])) == 2, "45.14", paste("The planes of the two sides do not meet over", hex))
  require_rule(get_mark(state, hex, "air combat") == 0, "39.31", paste("The planes have fought over", hex))
  patrols <- rows[state$planes$mission[rows] == "CAP-O"]
  require_rule(length(patrols) == 0, "45.14", "Fighters on offensive patrol must attack the enemy planes in their hex.")
  loaded <- map_lgl(rows, \(r) carries_load(state$planes[r, ]))
  state$planes$mission[rows] <- "aborted"
  state$planes$armed[rows[loaded]] <- 0
  note(state, "45.14", "neither side starts air combat over ", hex, "; all planes go home and their missions are cancelled")
}

require_capability <- function(state, squadron, mine) {
  place <- facility_at(state, mine$base, mine$plane)
  if (is.null(place)) return(invisible())
  busy <- filter(state$marks, .data$mark == paste("flew from", mine$base))$subject
  require_rule(squadron %in% busy || facility_handles(place$kind, place$level, length(busy)), "37.24",
               paste("The", place$kind, "in", mine$base, "handles", place$level, "squadrons a stage."))
}

# Planes of a squadron that wait to scramble, and those that scrambled without contact in this stage.
scramblers <- function(state, squadron) {
  waiting <- filter(state$marks, .data$mark == "scramble assigned", .data$subject %in% paste(.env$squadron, state$planes$plane[state$planes$squadron == .env$squadron]))
  sum(waiting$value) + get_mark(state, squadron, "scrambled in vain")
}

#' @rdname add_sgsu
#' @export
assign_scramble <- function(state, squadron, count = NULL, night = FALSE, plane = NULL) {
  local_rulings(state)
  require_step(state, "air assignment")
  mine <- state$planes[planes_of(state, squadron, plane = plane)[1], ]
  able <- any(map_lgl(seq_len(nrow(plane_spec(mine$plane))), \(line) mission_capable(mine$plane, "scramble", line, night)))
  require_rule(able, if (night) "41.46" else "40.31", paste(mine$plane, "may not scramble", if (night) "at night." else "by day."))
  require_rule(get_mark(state, squadron, "role") %in% c(0, 1), "39.16", paste(squadron, "flies strategic missions this game-turn."))
  require_capability(state, squadron, mine)
  held <- get_mark(state, paste(squadron, mine$plane), "scramble assigned")
  mending <- get_mark(state, squadron, paste("repaired", state$clock$turn))
  aloft <- sum(state$planes$count[state$planes$squadron == squadron & !is.na(state$planes$mission)])
  ready <- min(min(mine$fuelled, mine$refitted, mine$count - mending) - held, squadron_capacity(mine$nation, state$clock$turn)[["ready"]] - aloft - scramblers(state, squadron))
  require_rule(whole_planes(count), "37.15", "Whole planes fly.")
  count <- count %||% ready
  require_rule(count > 0 && count <= ready, "37.15", paste(squadron, "has", max(ready, 0), "planes ready."))
  set_mark(state, paste(squadron, mine$plane), "scramble assigned", held + count, "stage") |>
    set_mark(squadron, paste("flew from", mine$base), 1, "stage") |>
    set_mark(squadron, "role", 1, "turn") |>
    note("40.31", count, " planes of ", squadron, " wait on the ground to scramble")
}

#' @rdname add_sgsu
#' @export
scramble_planes <- function(state, squadron, hex, roll = roll_d6(), night = FALSE, path = NULL, configuration = NULL, plane = NULL) {
  local_rulings(state)
  require_step(state, "air assignment")
  hex <- hex_id(hex)
  row <- planes_of(state, squadron, plane = plane)[1]
  mine <- state$planes[row, ]
  # 34.12, 4.44: the first line of the aircraft chart that scrambles, unless `configuration` names one
  lines <- seq_len(nrow(plane_spec(mine$plane)))
  configuration <- configuration %||% c(lines[map_lgl(lines, \(line) mission_capable(mine$plane, "scramble", line, night))], 1)[1]
  require_rule(mission_capable(mine$plane, "scramble", configuration, night), if (night) "41.46" else "40.31", paste(mine$plane, "may not scramble", if (night) "at night." else "by day."))
  foes <- which(!is.na(state$planes$mission) & state$planes$target %in% hex & state$planes$side != mine$side & state$planes$count > 0 & !state$planes$mission %in% "aborted")
  require_rule(length(foes) > 0, "40.32", paste("No enemy planes are over", hex))
  dark <- any(flight_mark(state, foes, "night") > 0)
  require_rule(night == dark, "39.43", if (dark) "A night mission is met only by a night scramble." else "The enemy flies by day.")
  if (!is.null(path)) {
    between <- setdiff(hex_id(path), c(hex, mine$base))
    guarded <- any(map_lgl(between, \(h) length(fighter_rows(state, h, other_side(mine$side))) > 0))
    require_rule(!guarded, "40.33", "The path crosses a hex with other enemy fighters.")
  }
  require_rule(!enemy_next_to(state, mine$base, mine$side), "39.11", paste("An enemy unit is next to", mine$base))
  require_rule(on_map(mine$base) && on_map(hex), "40.33", "A scramble is flown on the map.")
  storms <- map_chr(c(mine$base, hex), \(h) weather_over(state, h))
  require_rule(!any(storms %in% c("sandstorm", "rainstorm")), "37.22", "No plane flies into or out of a storm.")
  require_rule(get_mark(state, squadron, "role") %in% c(0, 1), "39.16", paste(squadron, "flies strategic missions this game-turn."))
  require_rule(state$clock$turn >= get_mark(state, squadron, "usable from"), "35.27", paste(squadron, "flies a game-turn after its capture."))
  require_capability(state, squadron, mine)
  elsewhere <- filter(state$marks, .data$subject == .env$squadron, str_starts(.data$mark, "scrambled to "), .data$mark != paste("scrambled to", .env$hex))
  require_rule(nrow(elsewhere) == 0, "40.34", paste(squadron, "scrambles to one hex and is not split."))
  mending <- get_mark(state, squadron, paste("repaired", state$clock$turn))
  aloft <- sum(state$planes$count[state$planes$squadron == squadron & !is.na(state$planes$mission)])
  room <- squadron_capacity(mine$nation, state$clock$turn)[["ready"]] - aloft - get_mark(state, squadron, "scrambled in vain")
  require_rule(room > 0, "35.26", paste(squadron, "has flown what it may; its reserve does not scramble."))
  ready <- min(mine$fuelled, mine$refitted, mine$count - mending, room)
  assigned <- get_mark(state, paste(squadron, mine$plane), "scramble assigned")
  require_rule(assigned > 0 || !state$options$strict, "40.32", paste("Only planes assigned to scramble may take off; see assign_scramble() for", squadron))
  if (assigned > 0) ready <- min(ready, assigned)
  require_rule(ready > 0, "37.15", paste(squadron, "has no planes ready."))
  state <- set_mark(state, paste(squadron, mine$plane), "scramble assigned", 0, "stage") |>
    set_mark(squadron, paste("scrambled to", hex), 1, "stage") |>
    set_mark(squadron, paste("flew from", mine$base), 1, "stage")
  made <- scramble(hex_distance(mine$base, hex), roll, night)
  state$planes$refitted[row] <- mine$refitted - ready
  state$planes$fuelled[row] <- mine$fuelled - ready
  state <- set_mark(state, squadron, "role", 1, "turn")
  if (!made) return(note(add_count(state, squadron, "scrambled in vain", ready, "stage"), "40.33", squadron, " scrambles and fails to make contact over ", hex, " (roll ", roll, ")"))
  loaded <- min(mine$armed, ready)
  state$planes$count[row] <- mine$count - ready
  state$planes$armed[row] <- mine$armed - loaded
  state$planes <- filter(bind_rows(state$planes, mutate(mine, count = .env$ready, refitted = 0, fuelled = 0, armed = .env$loaded, mission = "CAP-O", target = .env$hex,
                                                             configuration = .env$configuration)), .data$count > 0)
  if (night) state <- set_mark(state, flight_key(squadron, hex), "night", 1, "stage")
  state <- board_pilots(state, squadron, hex, ready)
  note(state, "40.33", ready, " planes of ", squadron, " scramble and make contact over ", hex, " (roll ", roll, ")")
}

#' @rdname add_sgsu
#' @export
intercept_mission <- function(state, squadron, target, path, rolls = NULL, pairing = NULL) {
  local_rulings(state)
  require_step(state, "air assignment")
  a <- flying_rows(state, squadron)
  a <- a[state$planes$mission[a] == "CAP-O"]
  require_rule(length(a) > 0, "40.27", paste(squadron, "is not on offensive patrol."))
  at <- state$planes$target[a[1]]
  mates <- fighter_rows(state, at, state$planes$side[a[1]])
  zone <- air_zone(sum(state$planes$count[mates][state$planes$mission[mates] == "CAP-O"]), any(flight_mark(state, a, "night") > 0))
  require_rule(zone, "40.23", "Three fighters on offensive patrol by day have an air zone.")
  # 42.12: planes on a transfer land at once, and are met on their way in the segment in which they fly
  moved <- in_transfer(state, target)
  state$planes[moved, c("mission", "target")] <- list("transfer", state$planes$base[moved])
  d <- flying_rows(state, target)
  # 40.27: one mission is met; `path` leads to the hex it flies to
  bound <- state$planes$target[d] == tail(hex_id(path), 1)
  if (any(bound)) d <- d[bound]
  require_rule(all(flight_mark(state, d, "night") == 0), "39.44", "Night missions are not intercepted.")
  crossed <- keep(hex_id(path), on_map)
  require_rule(length(crossed) > 0 && any(map_lgl(crossed, \(h) hex_distance(at, h) <= 1)), "40.27", "The path stays out of the air zone.")
  require_rule(get_mark(state, squadron, "intercepted") == 0, "40.27", paste(squadron, "has intercepted a mission this stage."))
  state <- state |>
    set_mark(squadron, "intercepted", 1, "stage") |>
    note("40.27", squadron, " intercepts ", paste(target, collapse = ", ")) |>
    meet_mission(a, d, rolls, pairing)
  for (i in which(state$marks$subject %in% target & str_starts(state$marks$mark, "in transfer to "))) {
    state$marks$value[i] <- sum(state$planes$mission %in% "transfer" & state$planes$count > 0 & state$planes$squadron == state$marks$subject[i] & state$planes$target == str_remove(state$marks$mark[i], "in transfer to "))
  }
  state$planes[state$planes$mission %in% "transfer", c("mission", "target")] <- NA_character_
  state
}

in_transfer <- function(state, squadrons) {
  sent <- filter(state$marks, .data$subject %in% .env$squadrons, str_starts(.data$mark, "in transfer to "))
  unlist(map(seq_len(nrow(sent)), \(i) {
    landed <- state$planes$squadron == sent$subject[i] & state$planes$base == str_remove(sent$mark[i], "in transfer to ") & is.na(state$planes$mission) & state$planes$count > 0
    tail(which(landed), sent$value[i])
  }))
}

# 45.15, 45.18: an intercepted mission is met with its escort. The fighters fight a first wave in which the larger side is
# the attacker (45.16), and only patrol fighters in excess of the escort that is left attack the screened planes (45.32).
meet_mission <- function(state, a, d, rolls, pairing) {
  fights <- function(rows) rows[map_lgl(rows, \(r) may_start_air_combat(state$planes$plane[r], state$planes$configuration[r], state$planes$mission[r]))]
  planes <- function(rows) sum(state$planes$count[rows])
  guards <- fights(d)
  screened <- setdiff(d, guards)
  if (length(screened) > 0) {
    region <- base_region(state$planes$base[screened[1]])
    guards <- union(guards, keep(fighter_rows(state, state$planes$target[d[1]], state$planes$side[d[1]]), \(r) escort_ok(region, base_region(state$planes$base[r]))))
  }
  if (planes(guards) == 0) return(resolve_air_combat(state, a, d, rolls, FALSE, pairing, met = TRUE))
  lead <- state$clock$initiative
  larger <- planes(a) > planes(guards) || (planes(a) == planes(guards) && (is.na(lead) || lead == state$planes$side[a[1]]))
  hunters <- if (larger) a else guards
  prey <- if (larger) guards else a
  used <- 2 * planes(hunters) + planes(prey)
  state <- resolve_air_combat(state, hunters, prey, rolls, FALSE, pairing, met = TRUE)
  free <- screened_attackers(planes(a), planes(guards))
  if (length(screened) == 0 || free == 0) return(state)
  resolve_air_combat(state, a[state$planes$count[a] > 0], screened, if (is.null(rolls)) NULL else tail(rolls, -used), FALSE, met = TRUE, count = free)
}

#' @rdname add_sgsu
#' @export
search_at_night <- function(state, squadron, roll = roll_d6()) {
  local_rulings(state)
  rows <- flying_rows(state, squadron)
  mine <- state$planes[rows[1], ]
  require_rule(mine$mission %in% c("CAP-O", "CAP-D"), "41.47", paste(squadron, "flies no patrol."))
  raid <- which(!is.na(state$planes$mission) & state$planes$target %in% mine$target & state$planes$side != mine$side & state$planes$count > 0)
  require_rule(any(flight_mark(state, raid, "night") > 0), "41.46", "A search is made for a night mission in the fighters' own hex.")
  hunter <- mission_capable(mine$plane, "scramble", 1, night = TRUE)
  key <- flight_key(mine$squadron, mine$target)
  if (night_search(roll, hunter)) {
    return(set_mark(state, key, "found", 1, "stage") |> note("41.47", squadron, " finds the night bombers over ", mine$target, " (roll ", roll, ")"))
  }
  state$planes$mission[rows[state$planes$target[rows] == mine$target]] <- "aborted"
  note(state, "41.47", squadron, " finds nothing over ", mine$target, " and goes home (roll ", roll, ")")
}

#' @rdname add_sgsu
#' @export
jettison <- function(state, squadron, what = c("tanks", "bombs")) {
  local_rulings(state)
  what <- arg_match(what)
  rows <- flying_rows(state, squadron)
  for (row in rows) {
    mine <- state$planes[row, ]
    spec <- plane_spec(mine$plane, mine$configuration)
    key <- flight_key(mine$squadron, mine$target)
    if (what == "tanks") {
      require_rule(spec$drop_tanks %in% TRUE, "38.26", paste(mine$plane, "carries no extra tanks in this configuration."))
      clean <- drop_tanks_off(mine$plane, mine$configuration)
      state$planes$configuration[row] <- clean
      far <- on_map(mine$base) && on_map(mine$target) && hex_distance(mine$base, mine$target) > plane_spec(mine$plane, clean)$range
      if (far) state <- set_mark(state, key, "crash", 1, "stage")
      state <- note(state, "45.7", squadron, " drops its extra tanks", if (far) " and cannot reach its base" else "")
    } else {
      loaded <- spec$class == "fighter" && coalesce(as.numeric(spec$bombload), 0) > 0 && mine$mission %in% c("bomb", "strafe and bomb")
      require_rule(loaded, "45.7", "Only fighter-bombers on a bombing mission jettison their bombs.")
      all <- plane_spec(mine$plane)
      clean <- filter(all, coalesce(as.numeric(.data$bombload), 0) == 0, !is.na(.data$cap))
      if (nrow(clean) > 0) state$planes$configuration[row] <- clean$configuration[which.max(clean$maneuver)]
      state$planes$mission[row] <- "CAP-D"
      state <- set_mark(state, key, "bombs jettisoned", 1, "stage")
      state <- note(state, "45.7", squadron, " jettisons its bombs, which have no effect, and fights as fighters (41.16)")
    }
  }
  state
}

#' @rdname add_sgsu
#' @export
emergency_flight_from <- function(state, squadron, to, rolls = NULL, distance = NULL) {
  local_rulings(state)
  to <- hex_id(to)
  row <- planes_of(state, squadron)[1]
  mine <- state$planes[row, ]
  require_rule(enemy_next_to(state, mine$base, mine$side), "37.31", paste("No enemy combat unit is next to", mine$base))
  require_rule(mine$fuelled > 0, "37.32", paste(squadron, "has no fuelled planes."))
  tried <- paste("emergency flight from", mine$base)
  require_rule(get_mark(state, squadron, tried) == 0, "37.35", paste("The planes of", squadron, "tried to get away and are stuck on the ground."))
  range <- distance %||% flight_distance(mine$base, to)
  require_rule(range <= 2 * plane_spec(mine$plane, 1)$range, "37.34", paste(to, "is out of range."))
  storms <- map_chr(keep(c(mine$base, to), on_map), \(h) weather_over(state, h))
  require_rule(!any(storms %in% c("sandstorm", "rainstorm")), "37.22", "No plane flies into or out of a storm.")
  landing <- facility_at(state, to, mine$plane)
  if (on_map(to)) require_rule(!is.null(landing) && landing$level > 0, "42.11", paste(to, "has no air facility."))
  if (!is.null(landing)) require_rule(facility_takes(mine$plane, landing$kind), "36.3", paste(mine$plane, "may not use a", landing$kind))
  require_facility_room(state, squadron, to)
  require_rule(!enemy_holds(state, to, mine$side), "36.15", paste("Enemy combat units hold", to))
  state <- set_mark(state, squadron, tried, 1, "stage")
  rolls <- rolls %||% roll_d6(mine$fuelled)
  away <- sum(emergency_flight(plane_spec(mine$plane, 1)$class == "fighter", head(rolls, mine$fuelled)))
  state$planes$count[row] <- mine$count - away
  state$planes$fuelled[row] <- mine$fuelled - away
  state$planes$refitted[row] <- min(mine$refitted, mine$count - away)
  state$planes$armed[row] <- min(mine$armed, mine$count - away)
  keeps <- if (ruling("F55") == "A") 0 else min(mine$refitted, away)
  state$planes <- filter(bind_rows(state$planes, mutate(mine, count = .env$away, base = .env$to, fuelled = 0, refitted = .env$keeps, armed = 0)), .data$count > 0)
  note(state, "37.33", away, " of ", mine$fuelled, " fuelled planes of ", squadron, " escape to ", to)
}

#' @rdname add_sgsu
#' @export
land_elsewhere <- function(state, squadron, to = NULL) {
  local_rulings(state)
  rows <- planes_of(state, squadron, TRUE)
  for (row in rows) {
    mine <- state$planes[row, ]
    require_rule(base_lost(state, mine$base, mine$side), "37.23", paste("Planes return to their base of origin;", mine$base, "can take them."))
    if (is.null(to)) {
      state <- set_mark(state, flight_key(mine$squadron, mine$target), "crash", 1, "stage") |>
        note("37.23", squadron, " finds no facility and must crash land")
      next
    }
    there <- hex_id(to)
    landing <- facility_at(state, there, mine$plane)
    require_rule(!on_map(there) || (!is.null(landing) && landing$level > 0 && facility_takes(mine$plane, landing$kind)), "36.13", paste(there, "has no facility for these planes."))
    reach <- if (on_map(there) && on_map(mine$target)) hex_distance(mine$target, there) else 0
    require_rule(reach <= plane_spec(mine$plane, mine$configuration)$range, "34.11", paste(there, "is out of range."))
    require_rule(!enemy_holds(state, there, mine$side), "36.15", paste("Enemy combat units hold", there))
    state$planes$base[row] <- there
    state <- note(state, "37.23", squadron, " will land at ", there)
  }
  state
}

#' @rdname add_sgsu
#' @export
assign_pilot <- function(state, squadron, pilot = 1, moved = FALSE, new_type = FALSE, aces = FALSE, from = NULL) {
  local_rulings(state)
  rows <- which(state$planes$squadron == squadron & state$planes$count > 0)
  require_rule(length(rows) > 0 && all(map_chr(state$planes$plane[rows], \(p) plane_spec(p, 1)$class) == "fighter"), "34.23", "Pilots fly fighters and fighter-bombers.")
  require_rule(aces || pilot %in% c(0, 1, 2, 3, 4, 6), "40.15", "Pilots are rated 1, 2, 3, 4 or 6.")
  state <- legacy_pilot(state, squadron)
  state$planes$pilot[rows] <- pilot
  wait <- if (new_type) pilot_wait("new type") else if (moved) pilot_wait("reassigned") else 0
  # 34.83: a pilot of that rating who waits in the pool of the nation is the one who joins
  pooled <- which(pilot_roster(state)$squadron == pilot_pool(state$planes$nation[rows[1]]) & pilot_roster(state)$rating == pilot & pilot_roster(state)$alive)
  if (pilot > 0 && (moved || !is.null(from))) {
    # 40.13: he leaves the list of his old squadron, which `from` names or which has a pilot of that rating
    mates <- setdiff(unique(state$planes$squadron[state$planes$nation == state$planes$nation[rows[1]]]), squadron)
    for (each in intersect(from %||% mates, mates)) state <- legacy_pilot(state, each)
    roster <- pilot_roster(state)
    pooled <- which(roster$squadron %in% (from %||% mates) & roster$rating == pilot & roster$alive & !roster$down & is.na(roster$flying))
    require_rule(is.null(from) || length(pooled) > 0, "40.13", paste(from, "has no pilot rated", pilot, "to give."))
    if (length(pooled) > 0) {
      old <- roster$squadron[pooled[1]]
      left <- roster$rating[roster$squadron == old & roster$alive & roster$id != roster$id[pooled[1]]]
      state$planes$pilot[state$planes$squadron == old] <- max(0, left)
    }
  }
  if (pilot == 6 && !aces) {
    require_rule(all(state$planes$nation[rows] == "German"), "40.15", "The pilot rated 6 is German.")
    require_rule(length(pooled) > 0 || !any(pilot_roster(state)$rating == 6), "40.15", "There is one pilot rated 6.")
  }
  if (pilot > 0 && length(pooled) > 0) {
    state$pilots$squadron[pooled[1]] <- squadron
    state$pilots$grounded[pooled[1]] <- if (wait > 0) stage_index(state) + wait - 1 else 0
  } else if (pilot > 0) state <- enroll_pilot(state, squadron, pilot, if (wait > 0) stage_index(state) + wait - 1 else 0)
  if (wait > 0) state <- set_mark(state, squadron, "pilot grounded", stage_index(state) + wait - 1, "game")
  note(state, if (new_type) "40.14" else if (moved) "40.13" else "40.12", "a pilot rated ", pilot, " joins ", squadron,
       if (wait > 0) paste0(" and flies in ", wait, " stages") else "")
}

#' @rdname add_sgsu
#' @export
recover_planes <- function(state, squadron, rolls = NULL) {
  local_rulings(state)
  require_step(state, c("air maintenance", "strategic maintenance"))
  row <- which(state$planes$squadron == squadron & is.na(state$planes$mission))[1]
  if (is.na(row) && squadron %in% state$fallen$squadron) {
    state$planes <- bind_rows(state$planes, state$fallen[match(squadron, state$fallen$squadron), ])
    row <- nrow(state$planes)
  }
  require_rule(!is.na(row), "45.61", paste(squadron, "has no base to recover planes to."))
  mine <- state$planes[row, ]
  strafed <- get_mark(state, squadron, "strafed on the ground")
  shot <- get_mark(state, squadron, "shot down")
  rolls <- rolls %||% roll_d6(strafed + shot)
  charge <- state$options$logistics && on_map(mine$base)
  mend <- function(state) {
    have <- usable_stock(state, mine$base, mine$side)
    if (!charge) return(list(state = state, ok = TRUE))
    if (have$stores < 1 || have$fuel < 1) return(list(state = state, ok = FALSE))
    list(state = take_supplies(state, mine$base, mine$side, fuel = 1, stores = 1, case = "45.62"), ok = TRUE)
  }
  back <- 0
  pilots <- 0
  downed <- pilot_roster(state)
  downed <- downed$id[downed$squadron == squadron & downed$down & downed$alive]
  for (i in seq_len(strafed + shot)) {
    fate <- recover_plane(if (i <= strafed) "strafed" else "combat", rolls[i])
    if (i > strafed) pilots <- pilots + fate$pilot
    if (i > strafed && i - strafed <= length(downed)) {
      at <- match(downed[i - strafed], state$pilots$id)
      state$pilots$down[at] <- FALSE
      state$pilots$alive[at] <- fate$pilot
      if (fate$pilot) state$pilots$grounded[at] <- stage_index(state) + pilot_wait("recovered") - 1
      state <- note(state, if (fate$pilot) "40.17" else "45.66", "the pilot rated ", state$pilots$rating[at], " of ", squadron,
                    if (fate$pilot) paste(" is recovered and flies again in", pilot_wait("recovered"), "stages") else " is killed")
    }
    if (!fate$plane) next
    tried <- mend(state)
    state <- tried$state
    back <- back + tried$ok
  }
  state$planes$count[row] <- mine$count + back
  state$planes <- filter(state$planes, .data$count > 0)
  state <- set_mark(state, squadron, "strafed on the ground", 0, "turn") |>
    set_mark(squadron, "shot down", 0, "turn") |>
    add_count(squadron, paste("repaired", state$clock$turn), back, "game")
  note(state, "45.62", squadron, " recovers ", back, " of ", strafed + shot, " planes; ", pilots, " pilots of ", shot, " shot down survive (45.66)")
}

#' @rdname add_sgsu
#' @export
storm_refits <- function(state) {
  local_rulings(state)
  if (!state$options$air || nrow(state$planes) == 0) return(state)
  bases <- unique(state$planes$base[is.na(state$planes$mission) & on_map(state$planes$base)])
  for (base in bases) {
    if (weather_over(state, base) != "sandstorm" || get_mark(state, base, "sandstorm") > 0) next
    rows <- which(state$planes$base == base & is.na(state$planes$mission) & state$planes$refitted > 0)
    owed <- sandstorm_refits(sum(state$planes$refitted[rows]))
    total <- owed
    while (owed > 0 && length(rows) > 0) {
      for (row in rows) {
        if (owed == 0 || state$planes$refitted[row] == 0) next
        state$planes$refitted[row] <- state$planes$refitted[row] - 1
        owed <- owed - 1
      }
      rows <- rows[state$planes$refitted[rows] > 0]
    }
    state <- set_mark(state, base, "sandstorm", 1, "stage") |> note("38.37", total, " planes in ", base, " must be refitted again after the sandstorm")
  }
  state
}

#' @rdname add_sgsu
#' @export
lay_mines <- function(state, squadron, rolls = NULL) {
  local_rulings(state)
  rows <- flying_rows(state, squadron)
  rows <- rows[state$planes$mission[rows] == "mine"]
  require_rule(length(rows) > 0, "41.39", "These planes are on no mining mission.")
  require_rule(all(state$planes$armed[rows] > 0), "41.14", "The planes carry no mines.")
  require_passage(state, rows)
  hex <- state$planes$target[rows[1]]
  port <- if (on_map(hex)) state$map$hexes$name[match(hex, state$map$hexes$hex)] else hex
  require_rule(!is.na(port) && port %in% locations$place[locations$port %in% TRUE], "41.39", paste(hex, "is no port."))
  planes <- sum(state$planes$count[rows])
  loads <- rep(map2_dbl(state$planes$plane[rows], state$planes$configuration[rows], \(p, c) coalesce(as.numeric(plane_spec(p, c)$bombload), 0)), state$planes$count[rows])
  tries <- planes %/% 6
  rolls <- rolls %||% roll_d6(tries)
  laid <- sum(map_lgl(seq_len(tries), \(i) mine_harbor(mean(loads[6 * i - 5:0]), rolls[i])))
  if (laid > 0) state <- mine_port(state, port, laid)
  state$planes$armed[rows] <- 0
  set_mark(state, flight_key(state$planes$squadron[rows], hex), "acted", 1, "stage") |>
    note("41.39", planes, " bombers lay ", laid, " mines in ", port)
}

#' @rdname add_sgsu
#' @export
reconnoitre_hex <- function(state, squadron, roll = roll_d6(), misstated = 0) {
  local_rulings(state)
  rows <- flying_rows(state, squadron)
  rows <- rows[state$planes$mission[rows] == "reconnaissance"]
  require_rule(length(rows) > 0, "42.21", "These planes are on no reconnaissance mission.")
  require_rule(all(flight_mark(state, rows, "reported") == 0), "42.23", "These planes have reported on the hex.")
  require_passage(state, rows)
  hex <- state$planes$target[rows[1]]
  planes <- sum(state$planes$count[rows])
  seen <- reconnoitre_land(planes, roll)
  side <- state$planes$side[rows[1]]
  there <- filter(state$units, .data$active, .data$hex == .env$hex, .data$side != .env$side, !.data$category %in% c("truck", "sgsu"))
  # 42.24: dummy tanks count as a tank unit of three strength points
  decoys <- sum(state$works$hex == hex & state$works$kind == "dummy tanks" & state$works$side != side)
  there <- tibble(category = c(rep("tank", decoys), there$category),
                  toe = c(rep(3, decoys), map_dbl(there$unit_id, \(id) sum(strength_in(state, id)$toe))))
  there <- there[reveal_order(there$category), ]
  shown <- head(there, min(seen, nrow(there)))
  told <- pmax(0, shown$toe + rep_len(misstated, nrow(shown)))
  require_rule(all(report_ok(shown$toe, told)), "42.24", "The owner misstates the strength of a unit by two points at most.")
  keys <- flight_key(state$planes$squadron[rows], hex)
  state <- set_mark(state, keys, "acted", 1, "stage") |>
    set_mark(keys, "reported", 1, "stage") |>
    note("42.23", planes, " planes over ", hex, ", roll ", roll, ": ", if (is.finite(seen)) seen else "all", " units are described")
  for (i in seq_len(nrow(shown))) {
    state <- note(state, "42.24", shown$category[i], " unit of ", told[i], " strength points in ", hex)
  }
  state
}

# 42.41, sheet notes: the Folgore division, the Ramcke brigade and the SAS may be dropped, the Libyan parachute
# regiment may not. A unit that a player made is known by its name.
# 42.44: the way to the nearest major city, village, oasis, road, railroad or air facility, measured on the map
land_feature_distance <- function(state, hex) {
  spots <- state$map$hexes$hex[state$map$hexes$place %in% c("major city", "village", "oasis")]
  routes <- filter(state$map$routes, .data$type %in% c("road", "railroad"))
  marks <- unique(c(spots, routes$from, routes$to, state$works$hex[state$works$kind %in% air_facilities]))
  marks <- marks[on_map(marks) & !is.na(marks)]
  if (length(marks) == 0) return(Inf)
  min(hex_distance(rep(hex, length(marks)), marks))
}

is_airborne <- function(me) {
  sheet <- order_of_battle$sheet[match(me$unit_id, order_of_battle$unit_id)]
  if (commando_kind(me$name) %in% "SAS") return(TRUE)
  str_detect(sheet %|NA|% me$name, "(?i)para|airborne|fallschirm|folgore")
}

#' @rdname add_sgsu
#' @export
deliver_by_air <- function(state, squadron, unit = NULL, ammunition = 0, fuel = 0, stores = 0, water = 0, feature_distance = NULL) {
  local_rulings(state)
  rows <- flying_rows(state, squadron)
  rows <- rows[state$planes$mission[rows] %in% c("transport", "airdrop")]
  require_rule(length(rows) > 0, "42.31", "These planes are on no transport mission.")
  require_passage(state, rows)
  mine <- state$planes[rows[1], ]
  drop <- mine$mission == "airdrop"
  hex <- mine$target
  tons <- supply_tons(ammunition, fuel, stores, water)
  spot <- state$map$hexes[match(hex, state$map$hexes$hex), ]
  foes <- any(state$units$active & state$units$hex == hex & state$units$side != mine$side)
  friends <- any(state$units$active & state$units$hex == hex & state$units$side == mine$side)
  zoc <- on_map(hex) && hex %in% controlled_hexes(state, other_side(mine$side))
  toe <- 0
  if (!is.null(unit)) {
    me <- unit_in_play(state, unit)
    ids <- with_attached(state, me$unit_id)
    toe <- sum(strength_in(state, ids)$toe)
    require_own_counter(state, me$unit_id)
    require_rule(me$hex == mine$base && me$cp_spent == 0, "42.32", paste(me$name, "must start the stage with the transports and spend nothing."))
    trucks <- sum(unlist(state$units[match(ids, state$units$unit_id), c("light", "medium", "heavy")]))
    special <- unit_symbol(me$unit_id) %in% c("mcinf", "mcrec") || str_detect(me$name, "(?i)motor ?cycle")
    airborne <- is_airborne(me)
    require_rule(air_cargo_ok(me$category, trucks, special, airborne), "42.37", paste(me$name, "may not be carried by air."))
    if (drop) {
      require_rule(airborne, "42.41", paste(me$name, "is no airborne unit."))
      guns <- filter(strength_in(state, ids), .data$toe > 0, .data$class %in% gun_classes)
      grounded <- setdiff(guns$model, weapons$weapon[weapons$airdroppable %in% TRUE])
      require_rule(length(grounded) == 0, "42.41", paste("The chart does not let", paste(grounded, collapse = ", "), "be dropped."))
      last <- get_mark(state, me$unit_id, "dropped", NA)
      require_rule(is.na(last) || airdrop_due(stage_index(state) - last), "42.48", paste(me$name, "was dropped less than twelve stages ago."))
    }
  }
  key <- flight_key(mine$squadron, hex)
  carriers <- get_mark(state, key, "transports loaded") + transport_planes(toe, tons, mine$plane)
  require_rule(carriers <= sum(state$planes$count[rows]), "42.31", "The load needs more transports.")
  state <- set_mark(state, key, "transports loaded", carriers, "stage")
  if (drop) {
    feature_distance <- feature_distance %||% land_feature_distance(state, hex)
    if (tons > 0) require_rule(fuel == 0 && water == 0 && all(droppable(c("ammunition", "stores"))), "42.46", "Only ammunition and stores are dropped.")
    if (!is.null(unit)) {
      ok <- airdrop_allowed(spot$terrain, feature_distance, foes, zoc, friends, FALSE, weather_over(state, hex)) && !spot$place %in% "major city"
      require_rule(ok, "42.43", paste("No unit may be dropped into", hex))
    }
    if (tons > 0) {
      ok <- airdrop_allowed(spot$terrain, feature_distance, foes, zoc, friends, TRUE, weather_over(state, hex)) && !spot$place %in% "major city"
      require_rule(ok, "42.46", paste("No supplies may be dropped into", hex))
    }
  }
  if (tons > 0 && state$options$logistics && on_map(mine$base)) state <- take_supplies(state, mine$base, mine$side, ammunition, fuel, stores, water, case = "42.32")
  if (tons > 0) {
    state <- put_supplies(state, hex, mine$side, if (drop) "dump" else "air cargo", NA_character_, ammunition, fuel, stores, water) |>
      note(if (drop) "42.46" else "42.35", tons, " tons of supplies are ", if (drop) "dropped into " else "landed in ", hex)
  }
  if (!is.null(unit)) {
    state <- set_units(state, ids, hex = hex)
    if (drop) {
      state <- spend_cp(state, ids, action_cost("airdrop troops")) |>
        set_mark(me$unit_id, "dropped", stage_index(state), "game") |>
        set_mark(ids, "air landed", 2, "stage")
    } else {
      state <- spend_cp(state, ids, unit_cpa(state, me$unit_id)) |> set_mark(ids, "air landed", 1, "stage")
    }
    state <- note(state, if (drop) "42.42" else "42.34", me$name, if (drop) " is dropped into " else " is flown to ", hex)
  }
  set_mark(state, flight_key(state$planes$squadron[rows], hex), "acted", 1, "stage")
}

#' The Commonwealth fleet in a game
#'
#' `add_ship()` puts a ship in port with its gun and flak ratings (30.0, 30.1, 30.11,
#' 30.12). Ships are no units: they have no stacking points and hinder no movement
#' (30.14). `sail()` places a ship in a coastal or sea hex within 100 sea hexes of
#' Alexandria, east of hexrow 29 on map B (30.15, 30.23), or back; a ship that
#' leaves port loses the repair work done on it (30.37). From Alexandria it also takes
#' a ship to Valletta, which holds five, and from there only back; the stage of the
#' trip is neither time in port nor time at sea (30.18). A ship that fell below half its
#' guns stays in port until it has more than half again (30.36). `commandos` go aboard in
#' Alexandria as the ship is assigned, and are lost if it sinks before they land (30.36, ruling F213). Ships are assigned
#' before the harbour is attacked in the stage (30.43, 32.73). `bombard_from_sea()`
#' fires its guns at an enemy unit in play that a barrage may aim at (12.22, 12.31, 30.2)
#' as a barrage of actual artillery points (30.22):
#' the unit joins the combat record as barraged, the hex counts as barraged
#' (10.34, 16.21) and the loss is taken with the barrage losses (12.45); the ship then spends the next two stages in
#' Alexandria (30.25, ruling F43 for Valletta): `sail()` takes it nowhere else and
#' it does not bombard, and `recall_ships()` moves the ships that bombarded in
#' this stage, or spent their third stage in a row at sea (30.16), to Alexandria, for the end of the stage. The San Giorgio, a ship of type `"SG"`,
#' fires into the hexes next to it and stays where it is (30.17). `hit_ship()` takes damage points off (30.3,
#' 30.31). `move_by_sea()` carries a unit from port to port (30.5, 30.51): between
#' ports the Commonwealth controls (30.56), neither closed by bombing or blocked
#' below two thirds of its capacity (30.58), one transfer a stage for each port
#' (30.52). The troops that pass are marked on both ports, since they lower the
#' supplies the ports handle that stage (30.57, 30.59).
#'
#' Ratings are arguments because the counters were extracted only for the Queen
#' Elizabeth (6 and 12) and the guns of the Ajax (4).
#'
#' @inheritSection game_actions Units out of play
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F148 (ruling needed): Do the two stages in Alexandria after a bombardment (30.25) count towards the stages
#'   in port that 30.16 asks for the time in action? Played, reading A: yes: the same stages
#'   in port serve both. Reading B: no: they come on top.
#' @param state A game.
#' @param ship Name of the ship.
#' @param type `"BB"`, `"CA"`, `"CL"`, `"AA"` or `"DD"`.
#' @param gun,aa Gun and flak ratings.
#' @param hex Port or hex.
#' @param sea_hexes Distance from Alexandria in sea hexes.
#' @param commandos Layforce, the SAS or both, by number or name: they go aboard in Alexandria as the ship is
#'   assigned, and are lost if it sinks before they land (30.36).
#' @param target,unit Unit number or name; `target` is a hex when `facility` is given.
#' @param facility Facility the ship shells instead of a unit (12.55), see [barrage_facility()].
#' @param damage Damage points, see [bombard()].
#' @param from,to Ports.
#' @param roll Two dice, 11 to 66.
#'
#' @returns A game.
#' @family ports and convoys
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian")) |>
#'   add_ship("Queen Elizabeth", "BB", 6, 12) |>
#'   hit_ship("Queen Elizabeth", 2)
#' game$ships
#' # A battleship shells a unit on the coast and is then due in Alexandria
#' shelled <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Foot", "Italian", "C2305", strength_of("s", 6, "Italian")) |>
#'   add_ship("Valiant", "BB", 6, 12) |>
#'   sail("Valiant", "C2305", sea_hexes = 60) |>
#'   bombard_from_sea("Valiant", "Foot", roll = 66) |>
#'   recall_ships()
#' game_log(shelled)[, c("case", "text")]
#' shelled$ships[, c("ship", "hex", "fired")]
#' # Troops go from port to port on the printed map
#' shipped <- game_new(strict = FALSE) |>
#'   add_custom_unit("Foot", "Commonwealth", "Alexandria", strength_of("m", 3, "Commonwealth")) |>
#'   move_by_sea("Foot", from = "Alexandria", to = "Tobruk")
#' tail(game_log(shipped)$text, 1)
add_ship <- function(state, ship = "Queen Elizabeth", type = "BB", gun = 6, aa = 12, hex = "Alexandria") {
  local_rulings(state)
  state$ships <- bind_rows(state$ships, tibble(ship = ship, type = type, gun = gun, aa = aa, current = gun, hex = hex_id(hex), at_sea = 0, in_port = 2, fired = FALSE))
  set_mark(state, ship, "full flak", aa, "game")
}

# A ship in Alexandria lies in the harbour, so planes over a hex of the city meet it (30.32, 30.38).
ship_in <- function(state, hex) {
  harbour <- port_hexes("Alexandria")
  state$ships$hex == hex | hex %in% harbour & state$ships$hex %in% harbour
}

ship_row <- function(state, ship) {
  row <- match(ship, state$ships$ship)
  if (is.na(row)) abort(paste0("The game has no ship ", ship, "."))
  row
}

#' @rdname add_ship
#' @export
sail <- function(state, ship, hex, sea_hexes = 0, commandos = NULL) {
  local_rulings(state)
  require_step(state, "fleet")
  require_scenario(state, "fleet", "commonwealth")
  row <- ship_row(state, ship)
  mine <- state$ships[row, ]
  hex <- hex_id(hex)
  mending <- get_mark(state, ship, "below half") > 0
  # 5.2: the assignment segment comes before the repair segment, so a ship worked on this stage stays the stage out.
  require_rule(hex == mine$hex || get_mark(state, ship, "repaired now") == 0, "30.37", paste(ship, "is under repair this stage."))
  require_rule(get_mark(state, "axis", "harbour struck") == 0, "32.73", "The harbour was attacked, and ships are assigned before that.")
  if (ship_recalled(state, ship)) {
    ports <- if (ruling("F43") == "A") c("Alexandria", "Valletta") else "Alexandria"
    require_rule(hex %in% ports, "30.25", paste(ship, "bombarded and spends the next two stages in", paste(ports, collapse = " or ")))
  }
  if (hex %in% c("Alexandria", "Valletta")) {
    require_rule(mine$type != "SG", "30.17", "The San Giorgio may not move.")
    if (hex == mine$hex) return(note(state, "30.18", ship, " stays in ", hex))
    crossing <- mine$hex %in% c("Alexandria", "Valletta")
    if (!crossing) state <- set_mark(state, ship, "port change", 1, "stage")
    if (hex == "Valletta") {
      require_rule(crossing, "30.18", "Ships come to Valletta only from Alexandria.")
      require_rule(sum(state$ships$hex == "Valletta") < 5, "30.18", "Valletta holds five ships.")
    }
    if (crossing) {
      require_rule(ship_may_sail(mine$gun, mine$current, mending = mending), "30.36", paste(ship, "stays in port until it has more than half its guns again."))
      require_rule(get_mark(state, ship, "port change") == 0, "30.18", paste(ship, "is on its way this stage."))
      state <- set_mark(state, ship, "port change", 2, "stage") |> set_mark(ship, "repair stages", 0, "game") |>
        set_mark(ship, "worked on", 0, "game")
    }
    state$ships$hex[row] <- hex
    # the stage of the trip is neither time in port nor time at sea
    state$ships$in_port[row] <- if (crossing) mine$in_port - 1 else 0
    return(note(state, "30.18", ship, " sails to ", hex))
  }
  require_rule(mine$hex != "Valletta", "30.18", "From Valletta ships sail only to Alexandria.")
  spot <- state$map$hexes[match(hex, state$map$hexes$hex), ]
  require_rule(spot$coastal %in% TRUE || spot$terrain %in% "sea" || is_sea(hex), "30.15", paste(hex, "is no coastal or sea hex."))
  require_rule(sea_hexes <= 100 && hex_xy(hex)$x >= hex_xy("B0129")$x, "30.15", paste(hex, "is out of reach."))
  require_rule(mine$type != "SG", "30.17", "The San Giorgio may not move.")
  require_rule(get_mark(state, ship, "port change") == 0, "30.18", paste(ship, "has come into port this stage."))
  require_rule(ship_may_sail(mine$gun, mine$current, mine$in_port, mine$at_sea, mine$hex, mending) && port_stages_served(state, ship, mine$in_port, mine$at_sea),
               "30.16", paste(ship, "must stay in port."))
  state <- set_mark(state, ship, "repair stages", 0, "game") |> set_mark(ship, "worked on", 0, "game")
  state$ships$hex[row] <- hex
  state$ships$at_sea[row] <- if (mine$hex == "Alexandria") 0 else mine$at_sea
  state <- note(state, "30.15", ship, " sails to ", hex)
  if (is.null(commandos)) return(state)
  require_rule(mine$hex == "Alexandria", "30.15", paste(ship, "takes commandos aboard in Alexandria only."))
  require_rule(spot$coastal %in% TRUE, "27.72", paste(hex, "is no coastal hex."))
  state <- set_mark(state, ship, "sea hexes", sea_hexes, "stage")
  reduce(commandos, \(state, unit) board_commandos(state, unit, ship), .init = state)
}

#' @rdname add_ship
#' @export
bombard_from_sea <- function(state, ship, target, roll = roll_d66(), facility = NULL) {
  local_rulings(state)
  require_step(state, "barrage")
  row <- ship_row(state, ship)
  mine <- state$ships[row, ]
  mark <- if (is.null(facility)) unit_of(state, target) else list(hex = hex_id(target))
  require_rule(!mine$fired, "30.24", paste(ship, "has fired this stage."))
  require_rule(!ship_recalled(state, ship), "30.25", paste(ship, "bombarded and spends the next two stages in Alexandria."))
  if (is.null(facility)) {
    require_in_play(mark, "12.22")
    require_rule((mark$side == "axis") != (mine$type == "SG"), "12.31", "The target is a friendly unit.")
    require_rule(barrage_target(state, mark), "12.22", paste(mark$name, "is no target for a barrage."))
  }
  points <- if (on_map(mine$hex)) ship_bombardment(mine$current, mine$type, hex_distance(mine$hex, mark$hex)) else 0
  require_rule(points > 0, "30.21", paste(ship, "cannot reach", mark$hex))
  if (!is.null(facility)) {
    facility <- arg_match(facility, c("fortification", "major city", "road", "railroad", "dump", "air facility"))
    side <- if (mine$type == "SG") "axis" else "commonwealth"
    require_facility(state, mark$hex, facility, side)
    state$ships$fired[row] <- TRUE
    if (mine$type != "SG") state <- set_mark(state, ship, "bombarded", stage_index(state), "game")
    # 12.55, 30.22: a point of the gun rating is an actual point, which is ten raw ones (12.2).
    return(note(state, "12.55", ship, " fires ", points, " points at the ", facility, " in ", mark$hex) |>
             shell_facility(mark$hex, facility, 10 * points, side, roll))
  }
  fort <- fort_level(state, mark$hex)
  class <- class_as_target(state, mark)[1]
  hit <- barrage(points, class, barrage_shift(hex_terrain(state$map, mark$hex), fort, class), roll, ignore_pins = fort >= 3)
  state$ships$fired[row] <- TRUE
  if (mine$type != "SG") state <- set_mark(state, ship, "bombarded", stage_index(state), "game")
  state <- note(state, if (mine$type == "SG") "30.17" else "30.22", ship, " fires ", points, " points at ", mark$name, ", roll ", roll, ": ", if (hit$pinned) "pinned, " else "", hit$toe_loss, " points lost")
  # 30.22: the gun ratings work as actual artillery points, so the shelling is a barrage: the target has been
  # barraged (10.34, 12.0), its hex cannot be reconnoitered (16.21) and the loss falls with the other barrage
  # losses (12.45). The mark "bombarded" of the hex is another subject than that of the ship (30.25).
  state$done <- c(state$done, paste("held", mark$hex, points))
  state <- join_combat(state, mark$unit_id, is_phasing(state, mark$side), barraged = TRUE)
  state <- set_mark(state, mark$hex, "bombarded", 1, "stage")
  if (hit$pinned) state <- set_units(state, mark$unit_id, pinned = TRUE)
  if (hit$toe_loss > 0) state <- add_mark(state, mark$unit_id, "combat barrage loss", hit$toe_loss)
  state
}

# 30.36 (addendum), F213: commandos go aboard when the ship is assigned and are lost if it sinks before they land.
board_commandos <- function(state, unit, ship) {
  me <- unit_of(state, unit)
  require_own_counter(state, me$unit_id)
  who <- commando_kind(me$name)
  require_rule(!is.na(who), "27.7", paste(me$name, "is no commando unit."))
  require_rule(me$hex %in% c("Alexandria", port_hexes("Alexandria")), "27.72", paste(me$name, "goes aboard in Alexandria."))
  require_rule(me$light + me$medium + me$heavy == 0, if (who == "Layforce") "27.75" else "27.81", paste(me$name, "takes no trucks to sea."))
  set_mark(state, me$unit_id, paste("aboard", ship), 1, "stage") |>
    note("27.77", me$name, " goes aboard ", ship)
}

commandos_aboard <- function(state, ship) {
  ids <- state$units$unit_id[state$units$active & !is.na(commando_kind(state$units$name))]
  ids[ids %in% state$marks$subject[state$marks$mark %in% paste("aboard", ship)]]
}

go_ashore <- function(state, id) {
  state$marks <- filter(state$marks, !(.data$subject == as.character(id) & str_starts(.data$mark, "aboard ")))
  state
}

require_ashore <- function(state, me) {
  aboard <- state$marks$subject == me$unit_id & str_starts(state$marks$mark, "aboard ")
  require_rule(!any(aboard), "30.36", paste(me$name, "is aboard a warship."))
}

# 30.16, 30.25, F148: the two stages in Alexandria after a bombardment count towards the stages in port that the time in
# action asks for (A); under reading B they come on top.
port_stages_served <- function(state, ship, in_port, at_sea) {
  fired <- get_mark(state, ship, "bombarded")
  if (played_reading("F148") != "B" || fired == 0 || fired != stage_index(state) - in_port - 1) return(TRUE)
  in_port - 2 >= 2 * min(at_sea, 3)
}

# A ship that bombarded is due in port for the two stages after that one (30.25).
ship_recalled <- function(state, ship) {
  fired <- get_mark(state, ship, "bombarded")
  fired > 0 & stage_index(state) > fired & stage_index(state) <= fired + 2
}

#' @rdname add_ship
#' @export
recall_ships <- function(state) {
  local_rulings(state)
  due <- which(get_mark(state, state$ships$ship, "bombarded") == stage_index(state) & !state$ships$hex %in% c("Alexandria", "Valletta"))
  for (row in due) {
    state$ships$hex[row] <- "Alexandria"
    state$ships$in_port[row] <- 0
    state <- note(state, "30.25", state$ships$ship[row], " returns to Alexandria for two stages after its bombardment")
  }
  spent <- which(state$ships$at_sea >= 3 & state$ships$type != "SG" & !state$ships$hex %in% c("Alexandria", "Valletta"))
  for (row in spent) {
    state$ships$hex[row] <- "Alexandria"
    state$ships$in_port[row] <- 0
    state <- note(state, "30.16", state$ships$ship[row], " returns to Alexandria after three stages at sea")
  }
  state
}

#' @rdname add_ship
#' @export
hit_ship <- function(state, ship, damage = 1) {
  local_rulings(state)
  row <- ship_row(state, ship)
  after <- damage_ship(state$ships$current[row], state$ships$aa[row], damage)
  state$ships$current[row] <- after$gun
  state$ships$aa[row] <- after$aa
  state <- note(state, "30.34", ship, " takes ", damage, " damage", if (after$sunk) " and sinks" else "")
  if (after$gun < 0.5 * state$ships$gun[row]) state <- set_mark(state, ship, "below half", 1, "game")
  if (after$sunk) state$ships <- state$ships[-row, ]
  lost <- if (after$sunk) commandos_aboard(state, ship)
  for (id in lost) state <- note(state, "30.36", state$units$name[match(id, state$units$unit_id)], " is lost with ", ship) |> leave_play(id)
  state
}

#' @rdname add_ship
#' @export
move_by_sea <- function(state, unit, from = "Alexandria", to = "Tobruk") {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  require_step(state, "truck convoy")
  require_rule(me$side == "commonwealth", "30.5", "Only the Commonwealth moves troops by sea.")
  require_own_counter(state, me$unit_id)
  require_rule(me$cp_spent <= get_mark(state, me$unit_id, "barraged cp"), "30.55", paste(me$name, "has spent points this stage."))
  home <- hex_id(locations$hex[[match(from, locations$place)]])
  there <- hex_id(locations$hex[[match(to, locations$place)]])
  require_rule(me$hex %in% c(home, from), "30.55", paste(me$name, "is not in", from))
  level <- \(port) coalesce(state$ports$level[match(port, state$ports$port)], port_spec(port)$level)
  ids <- with_attached(state, me$unit_id)
  own <- points_away(state, ids)
  # 30.52, 30.54: one transfer a stage through a port, by as many units as the smaller port takes. 54.5, 55.3: a
  # unit without stacking points counts a half and takes the one place of a small port.
  way <- paste("sea transfer from", from, "to", to)
  size <- transport_points(state, me$unit_id) + get_mark(state, way, "points sent")
  landed <- get_mark(state, to, "tons in")
  require_rule(sea_transfer_allowed(from, to, size, level(from), level(to), landed), "30.54", paste("The ports do not handle", size, "stacking points."))
  require_rule(landed <= port_capacity(to, level(to), get_mark(state, to, "stacking in") + own)$tons, "30.57",
               paste(to, "has taken in", landed, "tons and has no room for the troops."))
  used <- paste("sea transfer", c(from, to))
  require_rule(way %in% state$done || !any(used %in% state$done), "30.52", "A port takes part in one transfer a stage.")
  closed <- map_lgl(c(from, to), \(port) {
    row <- match(port, state$ports$port)
    !is.na(row) && (state$ports$level[row] <= 0 || !port_handles_troops(port, min(state$ports$level[row], port_spec(port)$level - state$ports$blocked[row])))
  })
  require_rule(!any(closed), "30.58", "A port knocked out by bombing or blocked below two thirds of its capacity handles no troops.")
  held <- any(state$units$active & state$units$side == "axis" & state$units$hex %in% c(home, there) & !state$units$category %in% non_combat)
  require_rule(!held, "30.56", "Troops go by sea between ports the Commonwealth controls.")
  state$done <- c(state$done, used, way)
  state <- set_mark(state, way, "points sent", size, "stage") |>
    add_count(from, "troops through", own, "stage") |>
    add_count(to, "troops through", own, "stage") |>
    add_count(to, "stacking in", own, "stage")
  state |>
    spend_cp(ids, unit_cpa(state, me$unit_id)) |>
    set_units(ids, hex = there[1]) |>
    note("30.55", me$name, " goes by sea from ", from, " to ", to)
}
