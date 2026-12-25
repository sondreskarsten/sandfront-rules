#' Patrols
#'
#' `patrol()` resolves a patrol: survival with a die that drops one for recce
#' (16.33), the number of battalions to describe (16.5) and the enemy's loss
#' (16.34). A hex without combat units is safe (16.32); a patrol that is wiped out
#' learns nothing and turns a capture of the enemy into a kill. Both players check
#' for losses, at different moments (16.31). `patrol_allowed()` checks the limits:
#' two points from a hex (16.13), three to a hex (16.14), five hexes (16.22),
#' cohesion better than -8 (16.15), no storm at either end (16.17), no hex that
#' was barraged or bombed and no stage with anti-armor fire or close assault by the
#' player, while a barrage of his own does not matter (16.21).
#' `patrol_supplies()` gives the ammunition and fuel (16.16). `patrol_eligible()`
#' tells which strength points may be detached as patrol points (16.11 with errata,
#' 16.12).
#'
#' @param points Patrol points sent.
#' @param recce Whether all points come from recce units.
#' @param combat_units Whether the target hex holds combat units.
#' @param rolls Three dice: survival, reconnaissance and objective loss.
#' @param per_hex Patrol points from each hex of origin.
#' @param range Distance to the target.
#' @param cohesion Cohesion of the units that supply points.
#' @param weather Weather at both ends.
#' @param target_bombed Whether the target was barraged or bombed this stage.
#' @param assaulted Whether the player made an anti-armor or close assault attack
#'   this stage.
#' @param category Unit category.
#' @param model Weapon name.
#' @param motorized Whether the infantry is motorized.
#'
#' @returns `patrol()` a tibble with `killed`, `captured`, `described`
#'   (`Inf` for all), `enemy_killed` and `enemy_captured`. `patrol_allowed()` and
#'   `patrol_eligible()` logicals, `patrol_supplies()` a tibble.
#' @family combat
#' @export
#' @examples
#' patrol(2, rolls = c(3, 4, 2))
#' patrol_allowed(per_hex = c(2, 1), range = 4)
#' patrol_supplies(3)
#' patrol_eligible(c("recce", "tank", "tank"), model = c(NA, "Mark VI Light", "Matilda Mk.II"))
#' patrol_eligible("infantry", motorized = c(TRUE, FALSE))
patrol <- function(points = 2, recce = FALSE, combat_units = TRUE, rolls = roll_d6(3)) {
  survival <- if (!combat_units) 0 else rolls[1] - (if (recce) 1 else 0)
  killed <- min(points, as.numeric(survival >= 5))
  captured <- min(points - killed, as.numeric(survival %in% c(4, 6)))
  net <- points - killed - captured
  described <- if (net < 1) 0 else charts[["16.7"]]$rows[[rolls[2]]][[min(net, 3) + 1]]
  enemy_killed <- as.numeric(rolls[3] == 6 || rolls[3] == 5 && net < 1)
  tibble(killed = killed, captured = captured, described = if (identical(described, "all")) Inf else as.numeric(described),
         enemy_killed = enemy_killed, enemy_captured = as.numeric(rolls[3] == 5 && net >= 1))
}

#' @rdname patrol
#' @export
patrol_allowed <- function(per_hex = 2, range = 1, cohesion = 0, weather = "normal", target_bombed = FALSE, assaulted = FALSE) {
  all(per_hex <= 2) && sum(per_hex) <= 3 && range <= 5 && all(cohesion > -8) &&
    !any(weather %in% c("rainstorm", "sandstorm")) && !target_bombed && !assaulted
}

#' @rdname patrol
#' @export
patrol_supplies <- function(points = 1) tibble(ammunition = points, fuel = 2 * points)

#' @rdname patrol
#' @export
patrol_eligible <- function(category = "recce", model = NA, motorized = FALSE) {
  category == "recce" | model %in% c("CV 33 (L3/35)", "Mark VI Light", "Pz I", "L 6/40", "Stuart M3") |
    (category == "infantry" & motorized)
}

#' What a patrol learns and whom it hurts
#'
#' `patrol_counts_as_combat()` tells which units make a hex dangerous for a patrol:
#' anti-air and engineer units do not (16.32). `patrol_report_units()` picks the
#' units the owner must describe (16.5): he chooses (16.52), battalions before
#' other sizes (16.53), no headquarters or anti-air units while combat units are
#' present, engineers allowed (16.54), and never a unit the patrolling player
#' excluded (16.55). `patrol_report_ok()` tests a reported strength, which must be
#' within two points of the truth (16.51). `patrol_loss_unit()` finds the unit that
#' takes the objective loss: a combat unit of the owner's choice, otherwise trucks,
#' anti-air, engineers and headquarters in that order (16.34).
#'
#' @param category Unit categories.
#' @param units A tibble with `name`, `category`, `size`, `toe` and `motorized`.
#' @param count Number of units to describe, `Inf` for all.
#' @param unwanted Names the patrolling player does not want described.
#' @param chosen Names the owner picks; the first eligible units if `NULL`.
#' @param reported,actual Reported and true strength points.
#' @param choice Position of the combat unit the owner picks.
#'
#' @returns `patrol_counts_as_combat()` and `patrol_report_ok()` logicals,
#'   `patrol_report_units()` a tibble and `patrol_loss_unit()` a position, `NA`
#'   when nothing can take the loss.
#' @family combat
#' @export
#' @examples
#' patrol_counts_as_combat(c("infantry", "anti-air", "engineer"))
#' here <- tibble::tibble(
#'   name = c("1 Bn", "Div HQ", "2 Coy"), category = c("infantry", "headquarters", "infantry"),
#'   size = c("battalion", "division", "company"), toe = c(6, 0, 2), motorized = FALSE
#' )
#' patrol_report_units(here, count = 2)
#' patrol_report_ok(reported = 8, actual = 6)
#' patrol_loss_unit(c("truck", "headquarters", "anti-air"))
patrol_counts_as_combat <- function(category = "infantry") {
  !category %in% c("anti-air", "engineer", "construction", "truck", "sgsu", "headquarters", "replacement", "tank recovery", "raider")
}

#' @rdname patrol_counts_as_combat
#' @export
patrol_report_units <- function(units = tibble(name = "1 Bn", category = "infantry", size = "battalion", toe = 6, motorized = FALSE),
                                count = 1, unwanted = character(), chosen = NULL) {
  fighting <- patrol_counts_as_combat(units$category)
  open <- if (any(fighting)) filter(units, .env$fighting | .data$category %in% c("engineer", "construction")) else units
  if (any(open$size == "battalion")) open <- filter(open, .data$size == "battalion")
  open <- filter(open, !.data$name %in% .env$unwanted)
  if (is.null(chosen)) return(slice_head(open, n = min(count, nrow(open))))
  require_rule(all(chosen %in% open$name), "16.52", "The owner may describe only units that the patrol rules allow.")
  require_rule(length(chosen) >= min(count, nrow(open)), "16.5", paste("The owner must describe", min(count, nrow(open)), "units."))
  open[match(chosen, open$name), ]
}

#' @rdname patrol_counts_as_combat
#' @export
patrol_report_ok <- function(reported = 6, actual = 6) abs(reported - actual) <= 2

#' @rdname patrol_counts_as_combat
#' @export
patrol_loss_unit <- function(category = "infantry", choice = 1) {
  fighting <- which(patrol_counts_as_combat(category))
  if (length(fighting) > 0) return(fighting[min(choice, length(fighting))])
  for (kind in list("truck", "anti-air", c("engineer", "construction"), "headquarters")) {
    hit <- which(category %in% kind)
    if (length(hit) > 0) return(hit[1])
  }
  NA_integer_
}

#' Dummy tank formations
#'
#' Decoys for enemy patrols (16.4). `dummy_tanks_allowed()` tells whether a player
#' may place another dummy, for 10 stores in the hex (16.42): three for each player,
#' one in a hex, none for Italian formations (16.43). `dummy_tank_values()` lists
#' what a dummy is: the size of a tank battalion, no combat value and no capability
#' points (16.41), without a counter and without the Household Cavalry on the unit
#' sheets (16.42, 16.47). `dummy_tank_report()` is what the owner tells a patrol:
#' any tank battalion, even one in play elsewhere (16.44), at any strength, and the
#' patrol cannot tell (16.45). `dummy_tanks_lost()` applies 16.46: any close assault
#' on the formation removes the dummy, and so does anti-armor fire when no real
#' armor is left.
#'
#' @param nation Nation.
#' @param in_play,in_hex Dummies already in play and in the hex.
#' @param stores Stores in the hex.
#' @param name Name the owner gives.
#' @param toe Strength the owner gives.
#' @param event `"close assault"` or `"anti-armor"`.
#' @param armor_left Real armor points left in the formation after the fire.
#'
#' @returns `dummy_tanks_allowed()` and `dummy_tanks_lost()` logicals, the others
#'   tibbles.
#' @family combat
#' @export
#' @examples
#' dummy_tanks_allowed("German", in_play = 2)
#' dummy_tank_values()
#' dummy_tank_report("4th Royal Tank Regt", toe = 9)
#' dummy_tanks_lost("anti-armor", armor_left = 3)
dummy_tanks_allowed <- function(nation = "German", in_play = 0, in_hex = 0, stores = 10) {
  nation != "Italian" && in_play < 3 && in_hex < 1 && stores >= 10
}

#' @rdname dummy_tanks_allowed
#' @export
dummy_tank_values <- function() {
  tibble(size = "battalion", cpa = 0, attack = 0, defence = 0, anti_armor = 0, stores = 10, max_per_player = 3, max_per_hex = 1, counter = FALSE)
}

#' @rdname dummy_tanks_allowed
#' @export
dummy_tank_report <- function(name = "Dummy Tank Battalion 1", toe = 6) {
  tibble(name = name, category = "tank", size = "battalion", toe = toe, motorized = TRUE)
}

#' @rdname dummy_tanks_allowed
#' @export
dummy_tanks_lost <- function(event = c("close assault", "anti-armor"), armor_left = 0) {
  event <- arg_match(event)
  event == "close assault" || armor_left <= 0
}
