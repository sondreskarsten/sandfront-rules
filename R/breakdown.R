#' Breakdown
#'
#' `breakdown_check()` rolls for vehicles that stop (21.0, 21.3, 21.31, 21.34): two
#' dice read one after the other on the column of the breakdown points, where
#' fractions of points round up and everything from 71 is one column. There is no
#' check up to three points or below the 4-10 column (21.27, 21.33). The result is
#' a percentage of strength points, a truck point counting as one, rounded up; a
#' single point ignores 10% (21.35). `breakdown_shift()` adds the shifts, in
#' columns, for the vehicle (BAR: 21.12, 21.13) and the weather (21.32, 21.37).
#' Which half counts in a sandstorm is ruling F32. `vehicle_bar()` gives the
#' rating of a kind of vehicle where none is listed for the model: trucks two to
#' the left, armored cars and recce vehicles one (21.14). `breaks_down()` tells
#' which points are checked at all: trucks, tanks, armored cars and
#' self-propelled guns, not motorcycles, the vehicles of gun units or the points
#' of a headquarters (21.0, 21.1, 21.11 with its addenda).
#' `needs_breakdown_check()` applies the rule that a second check needs a higher
#' column (21.26).
#'
#' @param points Breakdown points collected.
#' @param shift Column shift.
#' @param toe Strength or truck points at risk.
#' @param roll Two dice, 11 to 66.
#' @param bar Breakdown adjustment rating, negative to the left. Trucks have -2.
#' @param weather Kind of weather.
#' @param sandstorm_cp_share,sandstorm_bp_share Share of the capability points or
#'   breakdown points that came in sandstorm hexes.
#' @param checked Breakdown points at the last check.
#' @param kind `"truck"`, `"tank"`, `"self-propelled gun"`, `"armored car"`,
#'   `"recce"`, `"motorcycle"`, `"gun"` or `"headquarters"`.
#'
#' @returns `breakdown_check()` a tibble with `percent` and `lost`,
#'   `breakdown_shift()` and `vehicle_bar()` numbers, the others logicals.
#' @family movement
#' @export
#' @examples
#' breakdown_check(35, breakdown_shift(-2, "hot"), toe = 20, roll = 33)
#' breakdown_check(35, breakdown_shift(1, "hot"), toe = 6, roll = 61)
#' vehicle_bar("truck")
#' breaks_down(c("tank", "motorcycle"))
#' # 21.26: checked at 15 points, 17 are in the same column and 27 in a higher one
#' needs_breakdown_check(points = c(17, 27), checked = 15)
breakdown_check <- function(points = 10, shift = 0, toe = 10, roll = roll_d66()) {
  column <- if (points <= 3) 0 else chart_column("21.38", ceiling_safe(points), shift)
  percent <- if (column <= 1) 0 else as.numeric(chart_result("21.38", "breakdown", column, roll))
  lost <- if (toe == 1 && percent == 10) 0 else ceiling_safe(toe * percent / 100)
  tibble(percent = percent, lost = lost)
}

#' @rdname breakdown_check
#' @export
breakdown_shift <- function(bar = -2, weather = "normal", sandstorm_cp_share = 0, sandstorm_bp_share = 0) {
  storm <- if (weather != "sandstorm" || (sandstorm_cp_share < 0.5 && sandstorm_bp_share < 0.5)) 0
  else if (sandstorm_cp_share >= 0.5 && sandstorm_bp_share >= 0.5) 1
  else if (ruling("F32") == "A") as.numeric(sandstorm_cp_share >= 0.5)
  else as.numeric(sandstorm_bp_share >= 0.5)
  bar + weather_effects(weather)$breakdown_shift + storm
}

#' @rdname breakdown_check
#' @export
vehicle_bar <- function(kind = "truck") unname(c(truck = -2, `armored car` = -1, recce = -1)[kind])

#' @rdname breakdown_check
#' @export
breaks_down <- function(kind = "tank") kind %in% c("truck", "tank", "self-propelled gun", "armored car", "recce")

#' @rdname breakdown_check
#' @export
needs_breakdown_check <- function(points = 10, checked = 0) {
  points > 3 & chart_column("21.38", ceiling_safe(points)) > chart_column("21.38", ceiling_safe(checked))
}

#' Repair
#'
#' `repair_allowed()` applies the conditions of 22.13, 22.22 and 22.36, with
#' rulings F34 and F35. `repair_cost()` gives the supplies (22.15). `repair()`
#' resolves an attempt on broken down vehicles (22.8) or destroyed tanks (22.44).
#' A tank delivery squadron, or the German mobile squad, subtracts one in the field
#' and may repair destroyed tanks there (22.62, 22.7).
#'
#' @param kind `"truck"`, `"recce"` or `"tank"` (tanks and self-propelled guns).
#' @param state `"broken down"` or `"destroyed"`.
#' @param place `"field"`, `"temporary"` or `"major"`.
#' @param toe Points of one type in the attempt.
#' @param roll One die, or one for each destroyed tank point.
#' @param squad Whether a tank delivery squadron or the mobile squad helps.
#' @param city_levels_lost Levels a major city has lost (22.34).
#' @param controller,owner Side of the repairer and nation of the tank.
#' @param enemy_zoc Whether the hex is enemy-controlled.
#' @param weather Weather in the hex.
#' @param towed_this_phase,towed_this_stage Whether the vehicle was towed.
#' @param in_city Whether a temporary facility lies in a major city.
#'
#' @returns `repair()` a tibble with `repaired` and `junked`, `repair_cost()` a
#'   tibble with `stores` and `fuel`, `repair_allowed()` a logical. A repaired truck
#'   result of 1 means one light or medium point, 2 one heavy or two others.
#' @family repair and construction
#' @export
#' @examples
#' repair("tank", place = "major", toe = 4, roll = 2)
#' repair("tank", "destroyed", place = "major", toe = 3, roll = c(1, 4, 6))
#' repair_cost("tank", "broken down", "temporary", toe = 4)
#' repair_allowed("temporary", weather = "sandstorm")
repair <- function(kind = c("tank", "recce", "truck"), state = c("broken down", "destroyed"),
                   place = c("field", "temporary", "major"), toe = 1, roll = roll_d6(), squad = FALSE,
                   city_levels_lost = 0, controller = "commonwealth", owner = "Commonwealth") {
  kind <- match.arg(kind)
  state <- match.arg(state)
  place <- match.arg(place)
  if (state == "destroyed") {
    require_rule(place != "field" || squad, "22.41", "Destroyed tanks are repaired only at a facility.")
    column <- if (place == "field") 2 else if (controller == "commonwealth") 6 else c(German = 3, Italian = 4, Commonwealth = 5)[[owner]]
    if (length(roll) < toe) roll <- c(roll, roll_d6(toe - length(roll)))
    rolls <- roll[seq_len(toe)] + (if (place == "temporary") 1 else 0)
    cells <- map_chr(pmin(rolls, 6), \(r) charts[["22.44"]]$rows[[r]][[column]])
    return(tibble(repaired = sum(cells == "R"), junked = sum(cells == "J")))
  }
  modifier <- if (squad && kind == "tank" && place == "field") -1 else 0
  if (place == "major") modifier <- modifier + c(0, 1, 2, 2)[city_levels_lost + 1]
  row <- charts[["22.8"]]$rows[[max(1, roll + modifier)]]
  if (place == "field" && kind != "tank") {
    return(tibble(repaired = min(as.numeric(row[[if (kind == "truck") 2 else 3]]), toe), junked = 0))
  }
  cell <- as.character(row[[c(field = 4, temporary = 5, major = 6)[[place]]]])
  percent <- as.numeric(str_remove(cell, "\\*"))
  if (str_detect(cell, "\\*") && toe == 1) percent <- 0
  tibble(repaired = ceiling_safe(toe * percent / 100), junked = 0)
}

#' @rdname repair
#' @export
repair_cost <- function(kind = "tank", state = "broken down", place = "field", toe = 1) {
  each <- if (state == "destroyed") c(2, 2) else if (place == "field") c(0, if (kind == "tank") 1 else 0) else c(1, 1)
  tibble(stores = each[1] * toe, fuel = each[2] * toe)
}

#' @rdname repair
#' @export
repair_allowed <- function(place = "field", enemy_zoc = FALSE, weather = "normal", towed_this_phase = FALSE,
                           towed_this_stage = FALSE, in_city = FALSE) {
  if (towed_this_phase) return(FALSE)
  if (towed_this_stage && switch(ruling("F34"), A = TRUE, B = FALSE, C = place != "field")) return(FALSE)
  if (place == "major") return(TRUE)
  if (!weather_effects(weather)$field_repair) return(FALSE)
  if (!enemy_zoc) return(TRUE)
  place == "temporary" && in_city && ruling("F35") == "A"
}

#' Towing and captured vehicles
#'
#' `towing_allowance()` is the distance in capability points per repair phase, moved
#' as a medium truck (21.63, 22.65). `towing_ok()` tells whether broken down
#' vehicles or destroyed tanks may be towed (21.4, 21.6, 21.61): in the repair
#' phase only, and not while they are being repaired (21.62) or after a field
#' repair failed in that phase (21.66); not out of an enemy-controlled hex without
#' friendly units, except at the instant of capture (21.5, 21.55, 21.64).
#' `towing_supplies()` shows that towing takes no supplies and no breakdown check
#' (21.65), and `tow_heads_home()` that the vehicles go toward the nearest repair
#' facility (21.67). `may_capture_vehicles()` tests the conditions of 21.52 and
#' 21.53. `vehicle_side()` tells how many breakdowns are placed where the unit
#' started, near an enemy (21.41).
#'
#' @param squad Whether a tank delivery squadron tows; it takes up to three points.
#' @param size Size of the capturing unit.
#' @param friendly_present Whether combat units, headquarters or engineers of the
#'   owner are stacked with the vehicles.
#' @param friendly_zoc Whether the hex is controlled by the owner.
#' @param broken Points broken down.
#' @param enemy_near Whether the unit began within two hexes of a larger enemy unit
#'   with nothing between them.
#' @param phase `"repair"` or another phase.
#' @param under_repair Whether the vehicles are being repaired.
#' @param failed_field_repair Whether a field repair failed in this phase.
#' @param enemy_zoc Whether the hex is enemy-controlled.
#' @param at_capture Whether this is the instant of capture.
#' @param before,after Distance to the nearest repair facility before and after.
#'
#' @returns A number or a logical; `towing_supplies()` a tibble.
#' @family repair and construction
#' @export
#' @examples
#' towing_allowance(squad = TRUE)
#' towing_ok(enemy_zoc = TRUE)
#' towing_supplies()
#' tow_heads_home(before = 6, after = 4)
#' may_capture_vehicles("battalion")
#' vehicle_side(5, enemy_near = TRUE)
towing_allowance <- function(squad = FALSE) if (squad) 20 else 10

#' @rdname towing_allowance
#' @export
towing_ok <- function(phase = "repair", under_repair = FALSE, failed_field_repair = FALSE, enemy_zoc = FALSE,
                      friendly_present = FALSE, at_capture = FALSE) {
  if (at_capture) return(TRUE)
  phase == "repair" && !under_repair && !failed_field_repair && (!enemy_zoc || friendly_present)
}

#' @rdname towing_allowance
#' @export
towing_supplies <- function() tibble(fuel = 0, stores = 0, water = 0, breakdown_check = FALSE)

#' @rdname towing_allowance
#' @export
tow_heads_home <- function(before = 5, after = 4) after <= before

#' @rdname towing_allowance
#' @export
may_capture_vehicles <- function(size = "battalion", friendly_present = FALSE, friendly_zoc = FALSE) {
  size != "company" && !friendly_present && !friendly_zoc
}

#' @rdname towing_allowance
#' @export
vehicle_side <- function(broken = 1, enemy_near = FALSE) if (enemy_near) ceiling(broken / 2) else 0
