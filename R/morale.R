#' Morale
#'
#' `morale_check()` adjusts basic morale, which runs from -3 to +3 (17.1), for the
#' cohesion of the moment of a close assault or probe (17.0, 17.2, 17.21) with a roll
#' on chart 17.4 (17.22). The result stays within -3 and +3 (17.23); cohesion beyond
#' -17 or +8 uses the last row (17.24). A surrender result takes the units prisoner
#' (17.25). Units with basic morale +1 or better, alone or combined, treat surrender
#' as -4, unless cohesion is -11 or worse or the enemy has three times their strength
#' (17.26). Units with Rommel add one, up to +4 (17.28 with its erratum; 31.0
#' item 3).
#' `morale_shift()` is the column shift for the assault, attacker minus defender
#' (15.61, 15.62).
#'
#' Two points need a ruling where they matter: F23 (cohesion -4, roll 56) and F18
#' (the three to one exception for an attacker).
#'
#' @param basic Basic morale.
#' @param cohesion Cohesion level.
#' @param roll Two dice, 11 to 66.
#' @param rommel Whether Rommel is stacked with the unit.
#' @param role `"attacker"` or `"defender"`.
#' @param own,enemy Raw assault strengths of the unit's side and of the enemy in this assault, for 17.26.
#' @param own_defence,enemy_attack Raw defensive strength of the side and offensive strength of the enemy (ruling F18).
#' @param attacker,defender Adjusted morale of the sides.
#'
#' @returns `morale_check()` a tibble with `modifier`, `morale` and `surrender`,
#'   `morale_shift()` a number.
#' @family combat
#' @export
#' @examples
#' morale_check(basic = 1, cohesion = -4, roll = 42)
#' morale_shift(attacker = 0, defender = 1)
morale_check <- function(basic = 0, cohesion = 0, roll = roll_d66(), rommel = FALSE, role = "defender",
                         own = 1, enemy = 1, own_defence = own, enemy_attack = enemy) {
  column <- chart_column("17.4", max(min(cohesion, 8), -17))
  result <- chart_result("17.4", "morale", column, roll)
  if (is.na(result)) result <- if (ruling("F23") == "A") "-2" else "-3"
  surrender <- result == "surrender"
  if (surrender && basic >= 1 && cohesion > -11) {
    outmatched <- if (role == "defender") enemy >= 3 * own
    else switch(ruling("F18"), A = enemy >= 3 * own, B = FALSE, C = enemy_attack >= 3 * own_defence)
    if (!outmatched) {
      surrender <- FALSE
      result <- "-4"
    }
  }
  modifier <- if (surrender) NA_real_ else as.numeric(result)
  tibble(modifier = modifier,
         morale = min(max(basic + modifier, -3), 3) + (if (rommel) 1 else 0),
         surrender = surrender)
}

#' @rdname morale_check
#' @export
morale_shift <- function(attacker = 0, defender = 0) attacker - defender

#' Training
#'
#' `training_stages()` gives the operations stages that points or units must train
#' (17.6, 20.43). `train_morale()` raises untrained morale by one for every six
#' stages, up to the basic rating (17.34). `training_place()` tells whether a place
#' is one of the Commonwealth training areas (17.32, 17.37).
#'
#' `train_units()` is called in the training step of the organization phase (5.2 C.3,
#' 33.0 C.3, 48.0 C.5) and counts the operations stage as a stage of training
#' for Commonwealth units below their basic morale (17.3, 17.31). The unit must
#' stand in a training area, must not have spent capability points in the stage
#' (17.33), and needs an instructor in its hex: a battalion at its full basic morale
#' with at least a third of its strength, a tank battalion for a unit with tanks and an
#' infantry battalion otherwise (17.35). Six stages raise morale by one (17.34).
#' Training is not compulsory (17.36), so nothing trains unless this is called; with
#' `units` left out every unit that qualifies trains, with units named a unit that
#' does not qualify stops the game with a `rule_violation`. It belongs to the last
#' step of a stage, before the capability points are cleared.
#'
#' @inheritSection game_actions Units out of play
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F161 (inferred): What does an interrupted training stage cost (17.33#2)? Played, reading A: that stage
#'   does not count (17.33#1). Reading B: the count of training stages starts again.
#' @param type `"infantry"`, `"tank"`, `"recce"`, `"gun"`, `"commando"` or `"morale"`.
#' @param arrival,basic Morale on arrival and basic morale.
#' @param stages Stages trained without spending capability points.
#' @param place Name of a place.
#' @param state A game.
#' @param units Unit numbers or names, or `NULL` for all that qualify.
#'
#' @returns A number, a logical for `training_place()` and a game for
#'   `train_units()`.
#' @family organization
#' @export
#' @examples
#' training_stages("tank")
#' train_morale(arrival = 0, basic = 2, stages = 13)
#' training_place(c("Helwan", "Tobruk"))
#' camp <- example_map()
#' camp$hexes$name[camp$hexes$hex == "C2002"] <- "Helwan"
#' game <- game_new(camp, strict = FALSE) |>
#'   add_custom_unit("Recruits", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth"),
#'     basic_morale = 1) |>
#'   add_custom_unit("Instructors", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth"),
#'     basic_morale = 1) |>
#'   edit_unit("Recruits", morale = 0, training = 5)
#' train_units(game, "Recruits")$units[, c("name", "morale", "training")]
training_stages <- function(type = "infantry") {
  unname(c(infantry = 3, tank = 6, recce = 6, `armored car` = 6, gun = 1, commando = 12, morale = 6)[type])
}

#' @rdname training_stages
#' @export
train_morale <- function(arrival = 0, basic = 1, stages = 6) pmin(arrival + stages %/% 6, basic)

#' @rdname training_stages
#' @export
training_place <- function(place = "Helwan") place %in% c("Cairo", "Helwan", "Alexandria", "Amiriya", "Aboukir", "Abougir", "Deghelia")

in_training_place <- function(state, hex) {
  areas <- locations$place[map_lgl(locations$hex, \(h) hex %in% hex_id(h))]
  named <- state$map$hexes$name[match(hex, state$map$hexes$hex)]
  any(training_place(c(areas, named, hex)))
}

instructors <- function(state, me) {
  own <- with_attached(state, me$unit_id)
  kind <- if (any(is_tank(strength_in(state, own)$class))) "tank" else "infantry"
  here <- filter(state$units, .data$active, .data$hex == me$hex, .data$side == me$side, !.data$unit_id %in% own,
                 .data$category == .env$kind, unit_size(.data$stacking) == "battalion", .data$morale >= .data$basic_morale)
  here$unit_id[map_lgl(here$unit_id, \(id) unit_share(state, id) >= 1 / 3)]
}

training_bar <- function(state, me) {
  if (me$nation != "Commonwealth") return(c("17.3", "Only Commonwealth units train."))
  if (me$morale >= me$basic_morale) return(c("17.34", paste(me$name, "is at its basic morale.")))
  if (!in_training_place(state, me$hex)) return(c("17.32", paste(me$name, "is in no training area.")))
  if (me$cp_spent > 0) return(c("17.33", paste(me$name, "spent capability points in this stage.")))
  if (get_mark(state, me$unit_id, "trained") > 0) return(c("17.34", paste(me$name, "has trained in this stage.")))
  if (length(instructors(state, me)) == 0) return(c("17.35", paste(me$name, "has no instructor battalion in its hex.")))
  NULL
}

#' @rdname training_stages
#' @export
train_units <- function(state, units = NULL) {
  local_rulings(state)
  require_step(state, "training")
  named <- !is.null(units)
  ids <- if (named) ids_in_play(state, units) else {
    filter(state$units, .data$active, .data$nation == "Commonwealth", .data$morale < .data$basic_morale,
           !.data$category %in% c("truck", "sgsu", "replacement"))$unit_id
  }
  for (id in ids) {
    me <- unit_of(state, id)
    bar <- training_bar(state, me)
    if (named && !is.null(bar)) rule_violation(bar[1], bar[2])
    if (!is.null(bar)) next
    stages <- me$training + 1
    gained <- stages %% training_stages("morale") == 0
    state <- set_units(state, id, training = stages, morale = train_morale(me$morale, me$basic_morale, if (gained) 6 else 0)) |>
      set_mark(id, "trained", 1, "stage") |>
      convert_horse(id) |>
      note("17.34", me$name, " trains", if (gained) paste0(" and reaches morale ", me$morale + 1) else "")
  }
  state
}

#' Surrender of materiel
#'
#' Share of tanks and guns, or of trucks, that an owner manages to destroy after a
#' voluntary surrender (17.55, 17.56): one die less one, times 10% for tanks and
#' guns and 20% for trucks, rounded down.
#'
#' @param points Points to be destroyed.
#' @param kind `"tank or gun"` or `"truck"`.
#' @param roll One die.
#'
#' @returns A number of points.
#' @family combat
#' @export
#' @examples
#' destroy_materiel(12, "truck", roll = 4)
destroy_materiel <- function(points = 10, kind = c("tank or gun", "truck"), roll = roll_d6()) {
  floor_safe(points * (roll - 1) * if (match.arg(kind) == "truck") 0.2 else 0.1)
}

#' Voluntary surrender in a game
#'
#' A player may give up the units of a hex (15.88, 17.5, 17.51). Everything in the hex
#' surrenders together, replacement points too; it may not be done from the barrage
#' step to the close assault step of a combat segment; and the units must be next to
#' an enemy combat unit whose hex they could move into (17.52). That unit, of any
#' size or status (17.53), accepts and spends two capability points; if it cannot,
#' there is no surrender (17.54). After the declaration the owner may try to destroy
#' tanks, guns and the trucks of the units (17.55, 17.56), but not truck convoys,
#' which move only in their own phase.
#'
#' @param state A game.
#' @param hex Hex whose units surrender.
#' @param to Enemy combat unit that accepts, as number or name.
#' @param destroy_first Two dice, for tanks and guns and for trucks, or `NULL`.
#'
#' @returns A game.
#' @family raiders and prisoners
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian")) |>
#'   add_custom_unit("Tanks", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 8))
#' voluntary_surrender(game, "C2004", "Tanks")$prisoners
voluntary_surrender <- function(state, hex = "C2004", to, destroy_first = NULL) {
  local_rulings(state)
  hex <- hex_id(hex)
  taker <- unit_of(state, to)
  mine <- filter(state$units, .data$active, .data$hex == .env$hex, .data$side != taker$side)
  require_rule(nrow(mine) > 0, "17.51", paste("No unit in", hex, "can surrender to", taker$name))
  barred <- c("barrage", "retreat", "assignment", "anti-armor", "assault")
  require_rule(!current_step(state)$key %in% barred, "17.52", "Units do not surrender voluntarily in the middle of a combat segment.")
  near <- taker$unit_id %in% combat_units(state, taker$side)$unit_id && hexes_adjacent(hex, taker$hex)
  require_rule(near, "17.52", paste(taker$name, "is no enemy combat unit next to", hex))
  open <- map_lgl(mine$unit_id, \(id) all(path_cost(state$map, c(hex, taker$hex), step_movers(state, id), state$weather)$allowed))
  require_rule(all(open), "17.52", paste("The units could not move from", hex, "into", taker$hex))
  cpa <- unit_cpa(state, taker$unit_id)
  limit <- movement_limit(cpa, unit_mover(state, taker$unit_id) != "foot", taker$reserve)
  require_rule(taker$cohesion > -26 && taker$cp_spent + 2 <= limit, "17.54", paste(taker$name, "cannot spend the two capability points."))
  spend_cp(state, taker$unit_id, 2, cpa) |>
    note("17.54", taker$name, " accepts the surrender of the units in ", hex, " for 2 points") |>
    surrender_units(mine$unit_id, taker$side, destroy_first)
}
