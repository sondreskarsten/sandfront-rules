#' Barrage
#'
#' Resolves one barrage against one battalion-level target on chart 12.6 (12.41,
#' 12.43). The shift moves the column left in the target's favour (12.33); past the
#' first column there is no effect (12.34). Guns are never pinned (12.44) and units in
#' a level 3 city ignore pins (25.24). A number is the strength points destroyed
#' (12.45). A target with trucks in the hex takes a second roll (12.46), on the
#' column without the shift, because trucks get no terrain benefit (addendum to
#' 12.46); trucks that carried destroyed infantry are lost as well.
#'
#' @param points Actual barrage points.
#' @param target `"infantry"`, `"armor"`, `"gun"` or `"truck"`.
#' @param shift Column shift, see [barrage_shift()].
#' @param roll Two dice, 11 to 66.
#' @param truck_roll Two dice for the trucks, or `NULL` without trucks.
#' @param ignore_pins Whether the units ignore pins (25.24).
#'
#' @returns A tibble with `pinned`, `toe_loss` and `truck_loss`.
#' @family combat
#' @export
#' @examples
#' barrage(12, "infantry", shift = -2, roll = 65)
#' barrage(9, "gun", roll = 40)
barrage <- function(points = 10, target = c("infantry", "armor", "gun", "truck"), shift = 0,
                    roll = roll_d66(), truck_roll = NULL, ignore_pins = FALSE) {
  target <- match.arg(target)
  read <- function(part, roll) {
    column <- chart_column("12.6", points, if (part == "truck") 0 else shift)
    if (column == 0) "none" else chart_result("12.6", part, column, roll)
  }
  result <- read(target, roll)
  loss <- if (result %in% c("none", "pinned")) 0 else as.numeric(result)
  truck_loss <- if (is.null(truck_roll)) 0 else {
    hit <- read("truck", truck_roll)
    if (hit == "none") 0 else as.numeric(hit)
  }
  tibble(
    pinned = result != "none" && target %in% c("infantry", "armor") && !ignore_pins,
    toe_loss = if (target == "truck") 0 else loss,
    truck_loss = truck_loss + if (target == "truck") loss else 0
  )
}

#' Holding-off barrage
#'
#' Actual barrage points needed to hold off a hex instead of assaulting it: one for
#' each enemy battalion-equivalent that is not a gun unit (10.34).
#'
#' @param stacking,category Stacking points and categories of the units in the hex.
#' @param points Actual barrage points fired.
#'
#' @returns `holding_off_points()` a number, `holds_off()` a logical.
#' @family combat
#' @export
#' @examples
#' holding_off_points(c(1, 1, 1), c("infantry", "tank", "artillery"))
#' holds_off(2, c(1, 1, 1), c("infantry", "tank", "artillery"))
holding_off_points <- function(stacking = 1, category = "infantry") {
  sum(stacking[!category %in% c("artillery", "anti-tank", "anti-air") & stacking >= 1])
}

#' @rdname holding_off_points
#' @export
holds_off <- function(points = 1, stacking = 1, category = "infantry") {
  points >= holding_off_points(stacking, category)
}

#' Anti-armor fire
#'
#' `anti_armor_fire()` returns the damage points of one side's fire at a hex (14.6,
#' 14.41). The phasing player's roll moves up one row; 11 and 12 stay. One to four
#' raw points use column 0, and so does fire that terrain shifts below column 1
#' (14.32, 14.35, ruling F104). `absorb_damage()` removes at least enough strength
#' points to take the damage (14.43): each point absorbs its armor protection, which
#' is not multiplied by strength (11.38, 14.42), from any armor in the table (14.44),
#' and damage beyond all armor is ignored (14.45). Self-propelled guns use their
#' armor protection like other armor (erratum to 14.47). Halftracks count double
#' when nothing else can be hit, and at most two of their points are lost (14.48 with
#' its erratum).
#'
#' @param raw Raw anti-armor points.
#' @param shift Column shift, see [anti_armor_shift()].
#' @param phasing Whether the firing player is phasing.
#' @param roll Two dice, 11 to 66.
#' @param strength Strength table of the armor that can be hit, in the order in which
#'   its owner gives it up.
#' @param damage Armor protection points lost.
#' @param halftracks Whether the table holds only halftrack infantry.
#'
#' @returns `anti_armor_fire()` a number, `absorb_damage()` the table with a column
#'   `lost`.
#' @family combat
#' @export
#' @examples
#' anti_armor_fire(90, shift = -1, phasing = FALSE, roll = 45)
#' absorb_damage(strength_of("Pz III H", 5), damage = 7)[, c("model", "toe", "lost")]
anti_armor_fire <- function(raw = 50, shift = 0, phasing = TRUE, roll = roll_d66()) {
  if (raw < 1) return(0)
  points <- actual_points(raw)
  column <- min(points, 16) + shift
  column <- if (points > 0 && column < 1) (if (ruling("F104") == "A") 0 else 1) else max(column, 0)
  cells <- filter(chart_results, .data$chart == "14.6", .data$column == .env$column + 1) |> arrange(.data$low)
  row <- which(cells$low <= roll & cells$high >= roll)
  if (phasing) row <- max(row - 1, 1)
  as.numeric(cells$result[row])
}

#' @rdname anti_armor_fire
#' @export
absorb_damage <- function(strength = strength_of(), damage = 0, halftracks = FALSE) {
  protection <- coalesce(strength$armor_protection, 0) * if (halftracks) 2 else 1
  left <- damage
  allowance <- if (halftracks) 2 else Inf
  lost <- numeric(nrow(strength))
  for (i in seq_len(nrow(strength))) {
    if (left <= 0 || protection[i] <= 0) next
    lost[i] <- min(ceiling(left / protection[i]), strength$toe[i], allowance)
    left <- left - lost[i] * protection[i]
    allowance <- allowance - lost[i]
  }
  strength$lost <- lost
  strength
}

#' Points moved from anti-armor to close assault
#'
#' If the target hex holds no armor, up to half of the anti-armor strength points,
#' rounded down, may go to close assault (14.23).
#'
#' @param toe Strength points assigned to anti-armor.
#' @param armor_present Whether the hex holds armor, or dummies alone (16.46).
#'
#' @returns A number of strength points.
#' @family combat
#' @export
#' @examples
#' reassign_anti_armor(7, armor_present = FALSE)
reassign_anti_armor <- function(toe = 0, armor_present = TRUE) if (armor_present) 0 else floor(toe / 2)

#' Combined arms
#'
#' Actual close assault points that tanks lose without infantry from the same hex:
#' one for every one to three unsupported tank points, at most four (15.4). Only
#' tanks need the support, not recce units or self-propelled artillery; infantry,
#' machine gun and heavy weapons points give it. Four unsupported points of rating
#' 7 drop from three actual points to one (erratum to 15.4).
#'
#' @param tanks,infantry Strength points committed from one hex.
#'
#' @returns A number.
#' @family combat
#' @export
#' @examples
#' combined_arms_penalty(tanks = 4, infantry = 0)
combined_arms_penalty <- function(tanks = 0, infantry = 0) {
  pmin(4, ceiling(pmax(0, tanks - infantry) / 3))
}

#' Size shift
#'
#' Columns that the side with the larger unit gains (15.52, 15.53), positive for
#' the attacker.
#'
#' @param attacker,defender Sizes of the largest units that fight, see
#'   [effective_size()].
#'
#' @returns A number.
#' @family combat
#' @export
#' @examples
#' size_shift("division", "battalion")
#' size_shift("battalion", "brigade")
size_shift <- function(attacker = "battalion", defender = "battalion") {
  points <- size_points(c(attacker, defender))
  key <- paste(max(points), min(points))
  shift <- c("5 3" = 1, "5 2" = 2, "5 1" = 4, "5 0" = 8, "3 2" = 0, "3 1" = 2, "2 1" = 2, "3 0" = 4, "2 0" = 4, "1 0" = 2)
  value <- if (key %in% names(shift)) shift[[key]] else 0
  if (points[1] >= points[2]) value else -value
}

#' Close assault
#'
#' `assault_differential()` works out the final differential step by step: actual
#' points (15.26, 15.28), combined arms (15.4), terrain (15.3, with the shifts of
#' 15.31, 15.32, 15.33, 15.35 and 15.36), two to one (15.51), size (15.53), morale (15.62),
#' engineers (23.24), pinned defenders (15.56), a defender without a rating (15.54)
#' and defending tanks without fuel (49.4). The steps after the first shift the
#' column of chart 15.79, not the number (15.27): the last row gives the column
#' reached, named by its differential nearest to zero. `assault_result()` reads chart
#' 15.79 for both sides with one roll each, read in sequence for losses and added up
#' for engaged, retreat and captured results (15.71, 15.72, 15.73, 15.75); a roll without
#' losses can still give them (15.76), a retreat cancels an engaged result (15.74)
#' and columns +11 and up are overruns, which nobody chooses (15.77). A probe
#' ignores engaged results and leaves the units out of contact (15.93); whether an
#' attack is one need not be said before it is over (15.94, ruling F12).
#' `is_probe()` tests the 50% limit of 15.25, 15.91 and 15.92: the points committed
#' count all that the attacking units use in this or another attack of the segment.
#' `parenthesized_defence()` gives the two effects of 15.18.
#'
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F22 (inferred): What does defender column +2 of chart 15.79 show for rolls 34 to 36? Played, reading
#'   A: 10%. Reading B: 5%.
#' @param attacker_raw,defender_raw Raw points committed.
#' @param attacker_tanks,attacker_infantry,defender_tanks,defender_infantry Strength
#'   points for combined arms. Give a vector with an entry for each hex.
#' @param terrain Column shift of terrain, see [close_assault_shift()].
#' @param attacker_size,defender_size Largest units that fight.
#' @param morale Morale shift, see [morale_shift()].
#' @param engineers Whether engineers support an assault on a fortification that is
#'   not a major city.
#' @param all_pinned Whether every defender is pinned.
#' @param no_rating Whether the defenders have no defensive rating at all.
#' @param defending_tanks_unfueled Whether the defending tanks lack fuel.
#' @param differential Final differential.
#' @param attacker_roll,defender_roll Two dice each, 11 to 66.
#' @param capture_rolls One die for each side.
#' @param probe Whether the assault is a probe; engaged results are then ignored.
#' @param committed,available Strength points committed and available.
#' @param attacker_loss,defender_loss Loss percentages read from chart 15.79.
#'
#' @returns `assault_differential()` a tibble with a row for each step; the last is
#'   the total. `assault_result()` a list. `is_probe()` a logical.
#'   `parenthesized_defence()` a tibble with `applies`, `attacker_loss` and
#'   `survivors_captured`.
#' @family combat
#' @export
#' @examples
#' assault_differential(60, 80)
#' assault_result(4, attacker_roll = 44, defender_roll = 35, capture_rolls = c(1, 1))
#' is_probe(committed = 3, available = 7)
#' parenthesized_defence(attacker_raw = 30, defender_raw = 8, attacker_loss = 25, defender_loss = 20)
assault_differential <- function(attacker_raw = 60, defender_raw = 80, attacker_tanks = 0, attacker_infantry = 0,
                                 defender_tanks = 0, defender_infantry = 0, terrain = 0,
                                 attacker_size = "battalion", defender_size = "battalion", morale = 0,
                                 engineers = FALSE, all_pinned = FALSE, no_rating = FALSE,
                                 defending_tanks_unfueled = FALSE) {
  if (all_pinned || no_rating) defender_raw <- 0
  points <- assault_points(attacker_raw, defender_raw)
  attack <- max(0, points[["attacker"]] - sum(combined_arms_penalty(attacker_tanks, attacker_infantry)))
  defense <- max(0, points[["defender"]] - sum(combined_arms_penalty(defender_tanks, defender_infantry)))
  ratio <- if (all_pinned || no_rating) 0
  else if (attacker_raw == defender_raw) 0
  else if (attacker_raw >= 2 * defender_raw) 2
  else if (defender_raw >= 2 * attacker_raw) -2
  else 0
  steps <- tribble(
    ~step, ~columns, ~case,
    "attacker minus defender", attack - defense, "15.26",
    "terrain", terrain, "15.3",
    "two to one", ratio, "15.51",
    "size", size_shift(attacker_size, defender_size), "15.53",
    "morale", morale, "15.62",
    "engineers", if (engineers) 1 else 0, "23.24",
    "all defenders pinned", if (all_pinned) 2 else 0, "15.56",
    "defender without rating", if (no_rating && !all_pinned) 3 else 0, "15.54",
    "defending tanks without fuel", if (defending_tanks_unfueled) 2 else 0, "49.4"
  )
  bind_rows(steps, tibble(step = "final differential", columns = shift_differential(steps$columns[1], sum(steps$columns[-1])), case = "15.27"))
}

shift_differential <- function(basic = 0, shift = 0) {
  columns <- filter(chart_columns, .data$chart == "15.79")
  reached <- columns[min(max(chart_column("15.79", basic) + shift, 1), nrow(columns)), ]
  if (reached$to < 0) reached$to else if (reached$from > 0) reached$from else 0
}

#' @rdname assault_differential
#' @export
assault_result <- function(differential = 0, attacker_roll = roll_d66(), defender_roll = roll_d66(),
                           capture_rolls = roll_d6(2), probe = FALSE, no_rating = FALSE) {
  column <- chart_column("15.79", differential)
  loss <- function(side, roll) {
    value <- chart_result("15.79", paste(side, "loss"), column, roll)
    if (is.na(value)) value <- if (ruling("F22") == "A") "10" else "5"
    as.numeric(value)
  }
  hit <- function(part, roll) chart_result("15.79", part, column, d66_sum(roll))
  captured <- function(side, roll, die) {
    if (is.na(hit(paste(side, "captured"), roll))) 0 else charts[["15.89"]]$rows[[die]][[2]]
  }
  retreat <- as.numeric(coalesce(hit("defender retreat", defender_roll), "0"))
  engaged <- !is.na(hit("attacker engaged", attacker_roll)) && retreat == 0 && !probe
  list(
    differential = differential,
    overrun = differential >= 11,
    attacker_loss = if (no_rating) 0 else loss("attacker", attacker_roll),
    defender_loss = loss("defender", defender_roll),
    attacker_captured = if (no_rating) 0 else captured("attacker", attacker_roll, capture_rolls[1]),
    defender_captured = captured("defender", defender_roll, capture_rolls[2]),
    retreat = retreat,
    engaged = engaged,
    contact = !engaged && !probe
  )
}

#' @rdname assault_differential
#' @export
is_probe <- function(committed = 4, available = 10) committed < 0.5 * available

#' @rdname assault_differential
#' @export
parenthesized_defence <- function(attacker_raw = 30, defender_raw = 10, attacker_loss = 0, defender_loss = 0) {
  applies <- attacker_raw >= 3 * defender_raw
  tibble(applies = applies,
         attacker_loss = if (applies) max(0, attacker_loss - 20) else attacker_loss,
         survivors_captured = applies && defender_loss >= 20)
}

#' Losses in close assault
#'
#' `assault_loss_points()` turns a loss percentage into raw points: rounded up for
#' the attacker and in an overrun, down for the defender (15.83), with 10% more for
#' each hex not retreated (15.82). A force that probes with recce units only loses
#' less (15.95, ruling F16). `remove_losses()` takes enough strength points to absorb
#' them. `gun_losses()` gives the vulnerability points forward guns lose (15.84),
#' `captured_points()` the share that is captured, a percentage of the raw points
#' lost that is always rounded up (15.85, 15.86), and `heavy_losses()` tests the 30%
#' of the strength points committed that costs three disorganization points (15.87).
#' `split_losses()` spreads raw points lost over the hexes of a side in proportion
#' to the raw points of each (15.83).
#'
#' @param percent Loss percentage.
#' @param raw Total raw points of the side.
#' @param side `"attacker"` or `"defender"`.
#' @param overrun Whether the result is an overrun.
#' @param hexes_short Hexes of a required retreat not carried out.
#' @param recce_probe Whether only recce units probed.
#' @param strength Strength table, in the order in which its owner gives points up.
#' @param points Points to absorb.
#' @param rating Rating at which strength points absorb losses.
#' @param captured Captured percentage of the losses.
#' @param lost,committed Strength points lost and committed; raw points lost for
#'   `captured_points()`.
#' @param raw_by_hex Raw points of the side in each hex.
#'
#' @returns `remove_losses()` the table with a column `lost`, `heavy_losses()` a
#'   logical, the others numbers.
#' @family combat
#' @export
#' @examples
#' assault_loss_points(15, raw = 83, side = "attacker")
#' remove_losses(strength_of("Grant M3", 8), points = 13, rating = "close_assault_attack")$lost
#' gun_losses(9)
#' heavy_losses(lost = 3, committed = 10)
#' captured_points(lost = 10, captured = 33)
#' split_losses(7, raw_by_hex = c(30, 30))
assault_loss_points <- function(percent = 10, raw = 100, side = "attacker", overrun = FALSE, hexes_short = 0,
                                recce_probe = FALSE) {
  if (recce_probe && percent > 0) percent <- if (ruling("F16") == "A") max(0, percent - 10) else percent * 0.9
  points <- raw * (percent + 10 * hexes_short) / 100
  if (side == "attacker" || overrun) ceiling_safe(points) else floor_safe(points)
}

#' @rdname assault_loss_points
#' @export
remove_losses <- function(strength = strength_of(), points = 0, rating = "close_assault_defense") {
  value <- coalesce(strength[[rating]], 0)
  left <- points
  lost <- numeric(nrow(strength))
  for (i in seq_len(nrow(strength))) {
    if (left <= 0 || value[i] <= 0) next
    lost[i] <- min(ceiling_safe(left / value[i]), strength$toe[i])
    left <- left - lost[i] * value[i]
  }
  strength$lost <- lost
  strength
}

#' @rdname assault_loss_points
#' @export
gun_losses <- function(points = 0) if_else(points > 0, pmax(1, ceiling_safe(points / 2)), 0)

#' @rdname assault_loss_points
#' @export
captured_points <- function(lost = 0, captured = 0) ceiling_safe(lost * captured / 100)

#' @rdname assault_loss_points
#' @export
heavy_losses <- function(lost = 0, committed = 1) lost >= 0.3 * committed - 1e-9 & lost > 0

#' @rdname assault_loss_points
#' @export
split_losses <- function(points = 0, raw_by_hex = 1) {
  if (sum(raw_by_hex) <= 0) return(rep(0, length(raw_by_hex)))
  share <- points * raw_by_hex / sum(raw_by_hex)
  whole <- floor_safe(share)
  extra <- order(share - whole, decreasing = TRUE)[seq_len(round(points - sum(whole)))]
  whole[extra] <- whole[extra] + 1
  whole
}

#' Artillery position
#'
#' Vulnerability of guns by what they do (12.18, 12.19, 14.14): halved and rounded
#' up in an offensive close assault, 2 when used for anti-armor fire. The rating is
#' used as it stands, whatever the strength of the unit (11.38); a higher one means
#' a unit that is harder to hit.
#'
#' @param vulnerability Printed vulnerability rating.
#' @param use `"barrage"`, `"anti-armor"`, `"assault"` or `"defense"`.
#'
#' @returns A number.
#' @family combat
#' @export
#' @examples
#' gun_vulnerability(7, "assault")
gun_vulnerability <- function(vulnerability = 6, use = "barrage") {
  case_when(use == "anti-armor" ~ 2, use == "assault" ~ ceiling(vulnerability / 2), .default = vulnerability)
}

#' Capability points for combat
#'
#' `combat_cp()` gives what a unit spends in one combat segment (11.2), whichever
#' actions it takes: a
#' phasing unit never more than five and a non-phasing unit never more than three
#' (11.24). Defending against a full assault that ends at -4 or worse costs 1 (11.27)
#' and against a probe worse than -3 nothing (15.96). A probing unit that barrages
#' pays five all the same (11.26). `hex_combat_cp()` gives what every unit of a hex
#' pays, also those that took no part: the highest cost found there (11.25).
#'
#' @param phasing Whether the unit's owner is phasing.
#' @param assault,probe,barrages,barraged What happens to or by the unit.
#' @param differential Final differential of the assault.
#' @param costs Costs of the units of one hex.
#'
#' @returns A number of capability points.
#' @family capability points
#' @export
#' @examples
#' combat_cp(phasing = TRUE, probe = TRUE)
#' combat_cp(phasing = FALSE, assault = TRUE, differential = -5)
#' hex_combat_cp(c(5, 0, 0), phasing = TRUE)
combat_cp <- function(phasing = TRUE, assault = FALSE, probe = FALSE, barrages = FALSE, barraged = FALSE,
                      differential = 0) {
  if (phasing) return(max(0, if (assault || barrages) 5, if (barraged) 3, if (probe) 2))
  if (barrages || barraged) return(3)
  if (assault) return(if (differential <= -4) 1 else 3)
  if (probe) return(if (differential < -3) 0 else 2)
  0
}

#' @rdname combat_cp
#' @export
hex_combat_cp <- function(costs = 0, phasing = TRUE) min(max(c(costs, 0)), if (phasing) 5 else 3)
