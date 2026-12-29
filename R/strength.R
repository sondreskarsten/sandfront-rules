#' Strength of units
#'
#' A strength table has a row for each weapon or troop type of a unit: `model`,
#' `class`, `toe` (strength points), the seven ratings of 11.1, `cpa`, `fuel_rate`
#' and `bar`. The ratings are barrage (11.11), vulnerability (11.12), anti-armor
#' (11.13), armor protection (11.14), close assault in attack and in defense (11.15)
#' and anti-aircraft (11.16). Columns ending in `_paren` mark ratings in parentheses,
#' which count only when no friendly combat unit with a plain rating shares the hex
#' (3.4, 15.17). `unit_ratings()` tells which of the seven a table has.
#'
#' `unit_strength()` builds the table for units of the order of battle.
#' `strength_of()` builds one from a weapon name or a unit characteristics code.
#'
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F94 (inferred): Which gun is the '15cm Med Gun'? Played, reading A: 15cm (sFH18) Medium Field
#'   Howitzer. Reading B: 15cm (sIG33) Medium Infantry Gun. Reading C: 15cm (K18) Gun.
#' @param unit_id Unit numbers in [order_of_battle].
#' @param turn Game-turn, for ratings that change with time.
#' @param model Weapon name in [weapons], or a unit code with `nation`.
#' @param toe Strength points.
#' @param nation Nation of a unit code: `"Commonwealth"`, `"Italian"` or `"German"`.
#'
#' @param strength A strength table.
#'
#' @returns A tibble; `unit_ratings()` a named logical vector.
#' @family units
#' @export
#' @examples
#' strength_of("Matilda Mk.II", 4)
#' strength_of("h", 5, nation = "Commonwealth")
#' unit_strength(1)
#' unit_ratings(strength_of("25-pounder Gun", 6))
strength_of <- function(model = "Matilda Mk.II", toe = 1, nation = NULL, turn = 1) {
  columns <- c(outer(c("barrage", "vulnerability", "anti_armor", "armor_protection", "close_assault_attack",
                       "close_assault_defense", "anti_air"), c("", "_paren"), paste0))
  if (is.null(nation) || model %in% weapons$weapon) {
    row <- weapons[weapons$weapon == model, ]
    if (!is.null(nation) && nation %in% row$nation) row <- pick_rows(row, which(row$nation == nation))
    if (nrow(row) == 0) abort(paste0("Unknown weapon: ", model, "."))
    row <- row[1, ]
    early <- turn < 63 && !is.na(row$anti_armor_before_turn_63)
    bar <- if (row$nation == "German" && row$class == "tank" && turn < 31) row$bar + 1 else row$bar
    out <- unclass(row)
    if (early) out$anti_armor <- row$anti_armor_before_turn_63
    out$bar <- bar
    out$model <- row$weapon
  } else {
    row <- unit_types[unit_types$nation == nation & unit_types$id_code == model, ]
    if (nrow(row) == 0) abort(paste0("Unknown unit code: ", model, "."))
    class <- case_when(
      str_detect(row$type, "infantry") ~ "infantry",
      str_detect(row$type, "reconnaissance") ~ "recce",
      str_detect(row$type, "engineer") ~ "engineer",
      str_detect(row$type, "construction") ~ "construction",
      .default = "headquarters"
    )
    vehicle <- class == "recce" && (coalesce(row$armor_protection, 0) > 0)
    out <- unclass(row)
    out$model <- row$id_code
    out$class <- class
    # 49.12: a headquarters with its strength in parentheses uses no fuel.
    out$fuel_rate <- if (row$cpa > 10 && !(class == "headquarters" && row$max_toe_paren %in% TRUE)) 1 else 0
    out$bar <- if (vehicle) coalesce(row$bar, -1) else if (nation == "Italian" && model == "xx") -2 else NA_real_
  }
  out$toe <- toe
  as_tibble(out[c("model", "class", "toe", columns, "cpa", "fuel_rate", "bar")])
}

#' Ratings that change with the game-turn
#'
#' Two ratings depend on the date: the anti-armor rating of the weapons with a
#' value for the time before game-turn 63 in [weapons] (the footnote of the unit
#' characteristics chart) and the breakdown rating of German tanks, which is one
#' higher before game-turn 31 (21.12). A game holds the ratings of a unit as they
#' were when it entered. `refresh_ratings()` sets them to the values of a
#' game-turn; a game does this by itself when game-turn 31 or 63 begins. A rating
#' that holds neither of the two printed values was set by hand and is left alone.
#'
#' @param state A game.
#' @param turn Game-turn.
#'
#' @returns A game.
#' @family units
#' @export
#' @examples
#' game <- game_new(example_map(), turn = 62, strict = FALSE) |>
#'   add_custom_unit("Guns", "Italian", "C2002", strength_of("75/27 Gun", 4, turn = 62))
#' refresh_ratings(game, 63)$strength$anti_armor
refresh_ratings <- function(state, turn = state$clock$turn) {
  rows <- which(state$strength$model %in% weapons$weapon)
  if (length(rows) == 0) return(state)
  nation <- state$units$nation[match(state$strength$unit_id[rows], state$units$unit_id)]
  changed <- 0
  for (i in seq_along(rows)) {
    row <- rows[i]
    early <- strength_of(state$strength$model[row], 1, nation[i], turn = 1)
    late <- strength_of(state$strength$model[row], 1, nation[i], turn = max(rating_turns()))
    now <- strength_of(state$strength$model[row], 1, nation[i], turn = turn)
    for (rating in c("anti_armor", "bar")) {
      held <- state$strength[[rating]][row]
      if (identical(early[[rating]], late[[rating]]) || is.na(held) || !held %in% c(early[[rating]], late[[rating]]) || held == now[[rating]]) next
      state$strength[[rating]][row] <- now[[rating]]
      changed <- changed + 1
    }
  }
  if (changed > 0) state <- note(state, "11.1", "ratings of game-turn ", turn, " take effect in ", changed, " strength rows")
  state
}

rating_turns <- function() c(31, 63)

#' @rdname strength_of
#' @export
unit_ratings <- function(strength = strength_of()) {
  ratings <- c("barrage", "vulnerability", "anti_armor", "armor_protection", "close_assault_attack", "close_assault_defense", "anti_air")
  map_lgl(set_names(ratings), \(r) any(coalesce(strength[[r]], 0) > 0 & strength$toe > 0))
}

#' @rdname strength_of
#' @export
unit_strength <- function(unit_id = 1, turn = 1) {
  map(unit_id, \(id) {
    unit <- order_of_battle[match(id, order_of_battle$unit_id), ]
    arms <- unit$weapons[[1]]
    from_arms <- if (is.null(arms) || nrow(arms) == 0) NULL else {
      pmap(arms, \(count, weapon, unit_type, ...) {
        if (!is.na(unit_type)) return(strength_of(unit_type, count, unit$nation, turn))
        if (is.na(weapon)) return(NULL)
        name <- if (identical(weapon, "15cm Med Gun")) {
          c(A = "15cm (sFH18) Medium Field Howitzer", B = "15cm (sIG33) Medium Infantry Gun", C = "15cm (K18) Gun")[[ruling("F94")]]
        } else weapon
        strength_of(name, count, unit$nation, turn)
      }) |> list_rbind()
    }
    type <- filter(unit_types, .data$nation == unit$nation, .data$id_code == unit$id_code)
    rated <- nrow(type) == 1 && any(!is.na(unlist(type[c("close_assault_attack", "close_assault_defense", "anti_air")])))
    troops <- if (rated && !is.na(unit$toe)) strength_of(unit$id_code, unit$toe, unit$nation, turn)
    table <- bind_rows(troops, from_arms) |> mutate(unit_id = id, .before = 1)
    if (nrow(table) == 0) return(table)
    if (is_emplaced(unit)) table$cpa <- 0
    table
  }) |>
    list_rbind()
}

#' Combat points
#'
#' `raw_points()` multiplies a rating by the strength points (11.3, 11.31), for all
#' rows of the table together, so that the raw points of every unit that acts on
#' one target are added up before they are divided (11.34); each separate barrage or
#' assault is worked out on its own (11.35). `actual_points()` divides by ten and
#' rounds halves up (11.32); four or fewer raw points give 0 (11.33). Under
#' reading B of ruling F130, the erratum to 11.32 read literally, raw points are
#' multiplied by ten instead.
#' `assault_points()` does this for both sides of a close assault, where raw points
#' count as actual points if both sides have fewer than ten (15.28). Anti-aircraft
#' points stay raw (11.37). Vulnerability and armor protection are never multiplied
#' (11.38).
#'
#' @param strength A strength table, see [strength_of()].
#' @param rating Name of the rating.
#' @param alone Whether ratings in parentheses count (15.17).
#' @param raw,attacker,defender Raw points.
#'
#' @returns `raw_points()` and `actual_points()` numbers, `assault_points()` a named
#'   vector.
#' @family combat
#' @export
#' @examples
#' raw_points(strength_of("25-pounder Gun", 6), "barrage")
#' actual_points(c(108, 65, 4))
#' assault_points(8, 6)
raw_points <- function(strength = strength_of(), rating = "close_assault_attack", alone = FALSE) {
  if (is.null(strength) || nrow(strength) == 0) return(0)
  value <- coalesce(strength[[rating]], 0)
  paren <- strength[[paste0(rating, "_paren")]] %in% TRUE
  sum(value * strength$toe * (!paren | alone))
}

#' @rdname raw_points
#' @export
actual_points <- function(raw = 10) if_else(raw <= 4, 0, if (ruling("F130") == "B") raw * 10 else round_half_up(raw / 10))

#' @rdname raw_points
#' @export
assault_points <- function(attacker = 10, defender = 10) {
  if (attacker < 10 && defender < 10) return(c(attacker = attacker, defender = defender))
  c(attacker = actual_points(attacker), defender = actual_points(defender))
}

#' Target classes
#'
#' The class a unit falls in for barrage, strafing and bombing (3.22). A unit whose
#' guns are partly armored counts as two targets.
#'
#' @param strength A strength table.
#' @param category Unit category.
#'
#' @returns A character vector of one or two classes.
#' @family units
#' @export
#' @examples
#' target_class(strength_of("25-pounder Gun", 6), "artillery")
#' target_class(strength_of("Grant M3", 6), "tank")
target_class <- function(strength = strength_of(), category = "tank") {
  if (category %in% c("tank", "dummy tank", "tank recovery")) return("armor")
  if (category == "truck") return("truck")
  if (category == "sgsu") return("infantry")
  armored <- coalesce(strength$armor_protection, 0) > 0
  if (category %in% c("artillery", "anti-tank", "anti-air")) {
    return(c(if (any(!armored) || length(armored) == 0) "gun", if (any(armored)) "armor"))
  }
  if (category %in% c("infantry", "headquarters") && any(coalesce(strength$barrage, 0) > 0)) return("gun")
  if (category %in% c("recce", "headquarters") && any(armored)) return("armor")
  "infantry"
}

#' Unit sizes and stacking
#'
#' `unit_size()` turns stacking points into an organization size (9.4).
#' `is_shell()` applies the thresholds of 9.26 and `effective_size()` counts a shell
#' one level lower (9.28). `stacking_limit()` is the terrain maximum (8.37, 9.16)
#' and `stacking_total()` adds up a stack, with at most five zero-point units
#' outside cities (9.25) and replacement points at one per five (9.4).
#'
#' @param stacking Printed stacking points.
#' @param category Unit category.
#' @param size Organization size: `"division"`, `"large brigade"`, `"brigade"`,
#'   `"battalion"` or `"company"`.
#' @param share Strength or attached units as a share of the maximum.
#' @param shell Whether the unit is a shell.
#' @param terrain Terrain of the hex.
#' @param replacement_points Unattached replacement points in the hex.
#' @param truck_points Truck points in convoy, for road stacking.
#'
#' @returns `unit_size()` and `effective_size()` names, `is_shell()` logicals, the
#'   others numbers.
#' @family units
#' @export
#' @examples
#' unit_size(c(5, 3, 2, 1, 0))
#' is_shell("battalion", 0.4)
#' effective_size("division", shell = TRUE)
#' stacking_limit("mountain")
#' stacking_total(c(2, 1, 1), replacement_points = 6)
unit_size <- function(stacking = 1) {
  rank <- findInterval(stacking, c(1, 2, 3, 5))
  rank[is.na(rank)] <- 0
  c("company", "battalion", "brigade", "large brigade", "division")[rank + 1]
}

#' @rdname unit_size
#' @export
is_shell <- function(size = "battalion", share = 1, category = "infantry") {
  guns <- category %in% "artillery"
  size %in% "division" & share <= 0.5 | size %in% c("large brigade", "brigade") & share < 2 / 3 - 1e-9 |
    size %in% "battalion" & (guns & share < 0.25 | !guns & share < 0.5)
}

#' @rdname unit_size
#' @export
effective_size <- function(size = "battalion", shell = FALSE) {
  lower <- c(division = "large brigade", `large brigade` = "battalion", brigade = "battalion",
             battalion = "company", company = "company")
  if_else(shell, unname(lower[size]), size)
}

size_points <- function(size) unname(c(division = 5, `large brigade` = 3, brigade = 2, battalion = 1, company = 0)[size])

#' @rdname unit_size
#' @export
stacking_limit <- function(terrain = "clear") {
  sandfront::terrain$stacking[match(terrain, sandfront::terrain$terrain)]
}

#' @rdname unit_size
#' @export
stacking_total <- function(stacking = 1, replacement_points = 0, truck_points = 0) {
  sum(stacking) + ceiling(replacement_points / 5) + 0.5 * ceiling(truck_points / 5)
}
