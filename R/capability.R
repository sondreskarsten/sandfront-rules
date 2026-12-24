#' Capability points
#'
#' `action_cost()` reads the capability point summary (6.3); everything a unit does
#' costs points unless a case says otherwise (6.0, 6.12). `action_costs()` is the
#' summary itself, with the case that sets each cost. `formation_cpa()` is
#' the lowest allowance in a formation (6.15). `effective_cpa()` counts a printed
#' allowance of 0 as 10 for everything but movement (6.11). `cp_left()` is what
#' remains of the allowance of a stage, which covers both players' parts of it and
#' is not carried over or handed to another unit (6.13, 6.14, 6.16).
#' `disorganization()` gives the points earned by spending past the allowance
#' (6.21). `movement_limit()` is the most a unit may choose to spend in its own part
#' of the stage: 150% for non-motorized units (errata to 8.17), the allowance after
#' Reserve I and half of it, rounded down, after Reserve II (18.23, 18.24).
#' `can_motorize()` tells whether truck points carry a whole unit of infantry with
#' a basic allowance of 10 or less, or guns listed with 0+, and `carried_cpa()`
#' is the allowance it then has (6.17, 8.92, 8.95, 21.43).
#'
#' @param action An action of [action_costs()].
#' @param cpa Capability point allowance.
#' @param spent Points spent before, in the same stage.
#' @param cost Points now spent.
#' @param motorized Whether the unit is motorized.
#' @param reserve Reserve status the unit was released from: 0, 1 or 2.
#' @param movement Whether the allowance is wanted for movement.
#' @param toe Strength points to carry.
#' @param trucks Light, medium and heavy truck points.
#' @param basic_cpa Printed allowance of the unit.
#' @param guns Whether the unit is a gun unit listed with 0+.
#' @param type Slowest kind of truck used: `"light"`, `"medium"` or `"heavy"`.
#'
#' @returns Numbers, or a logical for `can_motorize()`. `action_costs()` returns a
#'   tibble.
#' @family capability points
#' @export
#' @examples
#' action_cost("phasing assault")
#' action_costs()
#' formation_cpa(c(25, 20, 10))
#' disorganization(cpa = 10, spent = 8, cost = 5)
#' movement_limit(10, motorized = FALSE)
#' effective_cpa(0)
#' cp_left(cpa = 8, spent = 6)
#' can_motorize(toe = 6, trucks = c(4, 2, 1))
#' carried_cpa("medium")
action_cost <- function(action = "phasing assault", cpa = 10) {
  costs <- action_costs()
  if (!action %in% costs$action) abort(paste0("Unknown action: ", action, "."))
  if (action == "blow dump") return(cpa / 3)
  costs$cp[match(action, costs$action)]
}

#' @rdname action_cost
#' @export
action_costs <- function() {
  tribble(
    ~action, ~cp, ~case,
    "detach", 1, "19.43",
    "attach assigned", 1, "19.41",
    "attach unassigned", 2, "19.42",
    "absorb 2 replacement points", 1, "19.68",
    "break contact", 2, "8.65",
    "disengage", 4, "8.66",
    "reserve", 0, "18.26",
    "phasing barrage", 5, "11.22",
    "phasing assault", 5, "11.22",
    "phasing undergoes barrage", 3, "11.23",
    "phasing probe", 2, "11.23",
    "non-phasing combat", 3, "11.21",
    "non-phasing probe", 2, "11.21",
    "patrol", 0, "16.0",
    "raider raid", 5, "27.52",
    "raid on Rommel", 10, "27.63",
    "SAS raid", 3, "27.87",
    "spot raider", 1, "27.44",
    "poison well", 1, "52.4",
    "sweeten well", 5, "52.4",
    "blow dump", NA, "54.14",
    "draw water", 1, "6.3",
    "load or unload trucks", 2, "6.3",
    "build dump", 3, "24.9",
    "build dummy dump", NA, "24.9",
    "airdrop troops", 5, "42.47",
    "accept surrender", 2, "17.54",
    "ready planes", 10, "38.1",
    "move cargo from broken trucks", 2, "21.45",
    "leave broken trucks", 1, "21.45"
  ) |>
    mutate(cp = if_else(.data$action == "build dummy dump", dummy_dump_cost(), .data$cp))
}

dummy_dump_cost <- function() {
  choice <- filter(rulings(), .data$flag == "F37")$choice
  if (is.na(choice)) NA_real_ else if (choice == "A") 3 else 2
}

#' @rdname action_cost
#' @export
formation_cpa <- function(cpa = c(10, 20)) min(cpa)

#' @rdname action_cost
#' @export
disorganization <- function(cpa = 10, spent = 0, cost = 0) {
  ceiling_safe(pmax(0, spent + cost - cpa) - pmax(0, spent - cpa))
}

#' @rdname action_cost
#' @export
movement_limit <- function(cpa = 10, motorized = TRUE, reserve = 0) {
  case_when(reserve == 1 ~ cpa, reserve == 2 ~ floor(cpa / 2), !motorized & cpa <= 10 ~ floor(1.5 * cpa), .default = Inf)
}

#' @rdname action_cost
#' @export
effective_cpa <- function(cpa = 0, movement = FALSE) if_else(cpa == 0 & !movement, 10, cpa)

#' @rdname action_cost
#' @export
cp_left <- function(cpa = 10, spent = 0) pmax(0, cpa - spent)

#' @rdname action_cost
#' @export
can_motorize <- function(toe = 6, trucks = c(0, 6, 0), basic_cpa = 10, guns = FALSE) {
  room <- sum(trucks * if (guns) c(0, 1, 1) else c(0.5, 1, 2))
  basic_cpa <= 10 && room >= toe
}

#' @rdname action_cost
#' @export
carried_cpa <- function(type = "medium", guns = FALSE) truck_cpa(type, 1, if (guns) "guns" else "infantry")

#' Cohesion
#'
#' `change_cohesion()` applies disorganization and reorganization points at once,
#' with a ceiling of +10 (6.22, 6.23). `idle_recovery()` gives the five points of an
#' idle stage, which stop at 0 (6.24). `group_cohesion()` finds the level of a
#' group: that of the largest unit, or the average of the largest ones (6.27).
#' `earns_idle_recovery()` tells which units get them: those that spent nothing in
#' the stage, were not in training (6.24) and did not go by rail (errata to 8.73).
#' `formation_cohesion()` does the same for units inside parent formations, working
#' out each formation before the formations are compared (6.28); the level of each
#' unit stays its own (6.29). `unit_cohesion()` reads that level for units of a
#' game with all that is attached to them. `is_collapsed()` tests for -26 and
#' `collapsed_may()` tells what such a unit may still do: it takes fuel and uses
#' stores and water, but does not move, attack or defend (6.26).
#'
#' @param cohesion Cohesion levels.
#' @param dp,rp Disorganization and reorganization points.
#' @param stacking Stacking points of the units.
#' @param id,parent Numbers of the units and of the unit each is attached to, `NA`
#'   for the units that are compared.
#' @param state A game.
#' @param units Unit numbers or names.
#' @param action `"move"`, `"attack"`, `"defend"`, `"refuel"` or `"consume"`.
#' @param cp_spent Capability points spent in the stage.
#' @param training Whether the unit trained or was trained in the stage.
#' @param by_rail Whether it moved by rail in the stage.
#'
#' @returns Numbers, or logicals for `is_collapsed()` and `collapsed_may()`.
#' @family capability points
#' @export
#' @examples
#' change_cohesion(2, dp = 5)
#' idle_recovery(c(-8, -2, 4))
#' earns_idle_recovery(cp_spent = c(0, 3, 0), by_rail = c(FALSE, FALSE, TRUE))
#' group_cohesion(c(-4, -1, 3), stacking = c(2, 2, 2))
#' formation_cohesion(c(0, 0, -4, -6, 2, 3), c(2, 2, 2, 1, 1, 1), 1:6, c(NA, NA, NA, 3, 3, 3))
#' is_collapsed(c(-25, -26))
#' collapsed_may("refuel", cohesion = -30)
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("1 Test", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4))
#' unit_cohesion(game, "1 Test")
change_cohesion <- function(cohesion = 0, dp = 0, rp = 0) pmin(cohesion - dp + rp, 10)

#' @rdname change_cohesion
#' @export
idle_recovery <- function(cohesion = 0) if_else(cohesion < 0, pmin(cohesion + 5, 0), cohesion)

#' @rdname change_cohesion
#' @export
group_cohesion <- function(cohesion = 0, stacking = rep(1, length(cohesion))) {
  round_half_up(mean(cohesion[stacking == max(stacking)]))
}

#' @rdname change_cohesion
#' @export
is_collapsed <- function(cohesion = 0) cohesion <= -26

#' @rdname change_cohesion
#' @export
formation_cohesion <- function(cohesion = 0, stacking = rep(1, length(cohesion)), id = seq_along(cohesion),
                               parent = rep(NA, length(cohesion))) {
  level <- function(i) {
    inside <- which(parent %in% id[i])
    if (length(inside) == 0) return(cohesion[i])
    group_cohesion(map_dbl(inside, level), stacking[inside])
  }
  top <- which(!parent %in% id)
  group_cohesion(map_dbl(top, level), stacking[top])
}

#' @rdname change_cohesion
#' @export
unit_cohesion <- function(state, units) {
  local_rulings(state)
  top <- find_unit(state, units)
  rows <- state$units[match(with_attached(state, top), state$units$unit_id), ]
  formation_cohesion(rows$cohesion, rows$stacking, rows$unit_id, if_else(rows$unit_id %in% top, NA_integer_, rows$attached_to))
}

#' @rdname change_cohesion
#' @export
collapsed_may <- function(action = c("move", "attack", "defend", "refuel", "consume"), cohesion = -26) {
  action <- arg_match(action)
  !is_collapsed(cohesion) | action %in% c("refuel", "consume")
}

#' @rdname change_cohesion
#' @export
earns_idle_recovery <- function(cp_spent = 0, training = FALSE, by_rail = FALSE) cp_spent == 0 & !training & !by_rail
