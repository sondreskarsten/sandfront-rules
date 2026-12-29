#' Combat in a game
#'
#' These actions resolve combat between units of a game. They work out points,
#' terrain, size, morale and other shifts from the map and the units, roll the dice
#' unless you give the rolls, take losses, and record who took part.
#'
#' `set_position()` puts a unit with guns forward or back as a whole (12.1, 12.11);
#' the position stands once combat has begun (12.12). `fire_barrage()` fires at one
#' enemy unit (12.0, 12.23), named or by the label of [barrage_targets()] when it
#' is not known (12.24). Forward artillery may combine its fire (12.13), Italian
#' artillery only within its hex (12.14), and may split its strength points over
#' targets (12.15); artillery that is back does neither (12.16). Any adjacent target
#' may be fired at whatever the terrain (12.31, 12.35), once from each hex (12.32).
#' Pins count at once, but strength and truck points are taken off only when all
#' barrages are over (12.0, 12.45): `resolve_barrages()` does that, and the later
#' combat actions call it. A unit in reserve starts no fight (18.0). `fire_anti_armor()` fires at the armor in a hex, for either
#' side (14.0, 14.11, 14.12): units that are withheld, pinned or back are not hit
#' (14.13, 14.21, 14.44), a hex is fired on once (14.22), ammunition goes as it is
#' spent (14.24), terrain shifts the column (14.25, 14.31) and a strength point that
#' fired does not assault (14.26); half of the points come free for the assault if
#' the hex proves to hold no armor (14.23), or for a shot at another hex. Both sides
#' fire at the same time (14.0): `resolve_anti_armor()` takes the losses off when all have
#' fired, and the assaults and the end of the step call it, so a unit fires with the
#' strength it had before. A rating in parentheses fires only where
#' no plain rating does (addendum 14.15). `close_assault()` assaults a hex (15.0,
#' 15.22), with the defender's retreat. Units with a rating add it (15.11, 15.14);
#' pinned units, units that retreated into the hex and points held back add nothing
#' but count for the losses (15.12, 15.16); guns that are back are touched only by
#' an overrun (12.17, 15.13). The vulnerability points that forward guns lose are lost on top
#' of the raw points; under reading B of open point F118 they are part of them (15.84).
#' Attackers from several hexes join in one assault
#' (15.24). Attacking units whose assault makes the defender leave the hex, by a
#' retreat, by its losses or by a surrender, earn three reorganization points (6.24);
#' a unit that committed no strength point earns none. A headquarters named as attacker without `toe` brings the units attached
#' to it that can assault the hex, and pinned units are left out with a line in the log (12.44). A side that commits nothing is
#' treated by 15.29: a `toe` of 0 makes no assault, and units that have no points to commit are refused. After a probe the units
#' of both sides are not in contact (15.93): the mark `no contact` waives the points for breaking contact once. Strengths are those
#' left after anti-armor fire (11.0). Morale is that of the largest units (15.63,
#' 15.64, 17.27), one better for Axis units stacked with Rommel (31.0 item 3), a battalion or brigade with its parent using the parent's (17.1).
#' A unit whose parent stands in another hex counts and is rated by itself, for the size of the units in an assault (15.53) as for morale (19.13).
#' Units with ratings in parentheses that defend alone come under 15.18. Engaged
#' units are marked (15.81) and a unit at cohesion -17 or out of ammunition
#' surrenders (15.88). In the logistics game a unit without water does not assault
#' and defends with half its own raw points (52.51, 52.52), as [supply_limits()] gives it; tanks, armored cars,
#' reconnaissance units and infantry in armored vehicles without fuel in their hex attack neither armor nor hexes (49.4 of
#' the 1979 errata); an Italian battalion without pasta
#' that combat takes to cohesion -10 or worse is disorganized as at -26 (52.6). A forced retreat along a named path stops
#' before a hex without room, and the hexes not covered count as short (9.35). `duty_to_attack()` lists the hexes the phasing side must
#' attack (10.31). `unmet_duty()` lists those of them that were not attacked when
#' the close assault step ends: a hex is attacked by a close assault, by a probe
#' whose basic differential is -4 or better (10.31), or by barrages that together
#' reach the holding off points of 10.34 (10.33, 10.35). `settle_duty()` applies
#' 10.36 and 15.34 to the units that owed such an attack, under ruling F13: each
#' retreats, three hexes and 3 disorganization points or one hex where terrain bars
#' its assault, along the path given for it or the first legal one, and surrenders
#' when there is none. A unit attached to a parent in its hex retreats with the whole
#' formation, once (19.12, 19.13). A unit that has a way out and cannot pay for it,
#' for want of fuel, water, stores or cohesion (49.16, 52.51, 52.52, 52.6, 51.23,
#' 8.17), stays where it is with a line in the log: 10.36 gives surrender only to
#' a unit forced into an enemy zone of control. Both are to be called before `end_combat()`, which forgets
#' the attacks of the stage. A unit released from reserve makes one close assault in that stage (18.23,
#' 18.24), and one released from Reserve II earns a disorganization point in a
#' stage in which it assaults, fires anti-armor or barrages (18.24).
#' `end_combat()` charges the capability points of 11.2 to every unit
#' of a hex that took part (11.24 to 11.26), takes the water of their vehicles in the logistics game (52.42) and lifts pins; [advance()] calls it after
#' the close assault step.
#'
#' The owner removes the strength points that absorb his losses (15.83):
#' `attacker_losses` and `defender_losses` name the units and the strength points
#' each gives up, in that order, and only units that took part, or were pinned or
#' withheld, may be named. A unit whose rating stands in parentheses adds nothing beside
#' combat units and absorbs losses only when it is named, a quarter of them at most
#' (15.17). What they leave open, and everything when they are left
#' out, is taken from the first rows of the strength tables that can absorb it,
#' those of headquarters last.
#' Destroyed tanks are left as markers after anti-armor fire (14.46).
#'
#' @inheritSection game_actions Units out of play
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F119 (inferred): Do forward anti-tank guns take the vulnerability losses of 15.84(b)? Played, reading
#'   A: yes. Reading B: no, artillery only.
#' * F120 (verified): Do forward guns of the phasing player that took no part in the assault take the
#'   losses of 15.84(b)? Played, reading A: yes: 15.84#4 and #5 name forward guns without a
#'   limit. Reading B: no: only guns that took part; 12.17#1 charges guns that take no part on
#'   the non-phasing side only.
#' * F121 (inferred): Does a headquarters that loses all its own TOE points survive as a non-combat
#'   headquarters when the points were not guns? Played, reading A: no: only a headquarters
#'   that loses all its gun points survives (3.34#3); any other is eliminated (19.63). Reading
#'   B: yes: every headquarters survives the loss of its own points.
#' * F123 (inferred): May anti-tank units be placed back? Played, reading A: no: only units with a barrage
#'   rating take a position (12.11#1, addendum to 12.0); anti-armor guns are forward when they
#'   fire (14.13#2). Reading B: yes: every gun-class unit is placed forward or back (5.2#50,
#'   33.0#78, 48.0#67).
#' * F124 (ruling needed): Which basic morale does a battalion use while attached to a force it is not assigned
#'   to? Played, reading A: its own rating from the OA sheet (17.1#2). Reading B: that of the
#'   force it is attached to.
#' * F143 (inferred): Does any barrage meet the duty to attack of 10.31? Played, reading A: no: only a
#'   holding off barrage with the points of 10.34; otherwise the hex must be close assaulted
#'   (10.33#1, 10.34#1, 10.35#1). Reading B: yes: any barrage (10.31#1).
#' * F145 (inferred): Which fire of a unit released from Reserve II earns the disorganization point of
#'   18.24 (3)? Played, reading A: every close assault, anti-armor fire or barrage it makes in
#'   that stage, return fire included (18.24#6). Reading B: only attacks that it starts.
#' * F146 (inferred): Who gets the column shift for a minefield in anti-armor fire and close assault?
#'   Played, reading A: as chart 8.37: a defender in a minefield of its own side shifts one
#'   column, a defender in an enemy minefield none; an assaulting force in an enemy minefield
#'   gives the non-phasing side one column (note 13). Reading B: as 26.26#1: the defender
#'   shifts one column also when it stands in an enemy minefield.
#' * F151 (verified): May the units of a formation that are not pinned fire and assault while a battalion
#'   attached to it is pinned? Played, reading A: yes: the pin affects the battalion only
#'   (erratum to 12.44). Reading B: no.
#' * F203 (inferred): What becomes of the trucks and cargo of an eliminated unit without a parent in its
#'   hex? Played, reading A: they leave play with it. Reading B: they stay as a truck convoy
#'   of the same nation.
#' * F204 (inferred): Does the hexside that the phasing player assaults across shift the anti-armor fire of
#'   the non-phasing player? Played, reading A: no, only the hex of the armor fired at shifts
#'   it. Reading B: yes, as it shifts the fire of the phasing player.
#' * F216 (inferred): Does a unit without ammunition stop a rating in parentheses from being used in its
#'   hex (15.17, key of chart 4.46)? Played, reading A: yes: the rating counts only where no
#'   unit in the hex has the rating without parentheses (erratum to 3.4, 15.17). Reading B:
#'   no: only units that have ammunition stop it (key of charts 4.46 to 4.49).
#' @param state A game.
#' @param unit A unit number or name.
#' @param position `"forward"` or `"back"`.
#' @param firing,attackers Unit numbers or names.
#' @param target Unit number or name, or the label of a target that
#'   [barrage_targets()] gives, such as `"infantry 1"` (12.24).
#' @param target_hex Hex of a target named by its label, needed when several
#'   adjacent hexes hold a target with that label.
#' @param hex Hex fired on or assaulted.
#' @param toe Strength points used by each unit; all available ones if left out.
#' @param roll,truck_roll,attacker_roll,defender_roll Two dice, 11 to 66.
#' @param morale_rolls Two dice for the attacker's and the defender's morale.
#' @param capture_rolls Dice for the attacker's and the defender's captured share.
#' @param defender_toe Strength points each defending unit commits, by unit in the
#'   order of the hex.
#' @param attacker_losses,defender_losses Strength points the owner removes, a
#'   numeric vector named by unit such as `c(Fanti = 2, Cannoni = 1)`; `NULL` for
#'   the order of the strength tables.
#' @param elsewhere Strength points that the attackers commit to assaults on other hexes in the same
#'   segment and that have not been fought yet. They count toward the half that makes a full assault
#'   (15.25); those of assaults already made are counted by themselves.
#' @param retreat_path Path of a forced retreat, `NULL` for the cheapest one, or
#'   `character()` to stand and take the extra losses. A stack that does not fit
#'   where it goes splits by formation; the part without room stands (9.35).
#'
#' @returns A game; `duty_to_attack()` a character vector.
#' @family combat
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Tanks", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 8),
#'     basic_morale = 1) |>
#'   add_custom_unit("Guns", "Commonwealth", "C2003", strength_of("25-pounder Gun", 6)) |>
#'   add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian"))
#' fought <- game |>
#'   fire_barrage("Guns", "Foot", roll = 65) |>
#'   close_assault("Tanks", "C2004", attacker_roll = 44, defender_roll = 33, morale_rolls = c(33, 33))
#' game_log(fought)
#' # Guns go back before combat begins (12.11)
#' set_position(game, "Guns", "back") |>
#'   game_log()
#' # Losses of a barrage are taken off when all barrages are over (12.45)
#' shelled <- fire_barrage(game, "Guns", "Foot", roll = 66)
#' game_log(shelled)
#' shelled$strength[, c("unit_id", "model", "toe")]
#' settled <- resolve_barrages(shelled)
#' game_log(settled, 1)
#' settled$strength[, c("unit_id", "model", "toe")]
#' # Anti-armor fire at the armor in a hex, then the capability points of combat (11.2)
#' duel <- game |>
#'   add_custom_unit("Panzer", "German", "C2004", strength_of("Pz III H", 5)) |>
#'   fire_anti_armor("Tanks", "C2004", roll = 66)
#' game_log(duel)
#' resolve_anti_armor(duel)$strength[, c("unit_id", "model", "toe")]
#' paid <- end_combat(duel)
#' game_log(paid, 1)
#' paid$units[, c("name", "cp_spent")]
#' # The duty to attack belongs to the phasing side, here in its close assault step
#' contact <- game |>
#'   edit_unit("Foot", stacking = 3) |>
#'   advance_to("declaration") |>
#'   choose_player_a("commonwealth") |>
#'   advance(rolls = c(34, 3)) |>
#'   advance_to("assault")
#' duty_to_attack(contact)
#' unmet_duty(contact)
#' unmet_duty(close_assault(contact, "Tanks", "C2004", attacker_roll = 44, defender_roll = 33,
#'                          morale_rolls = c(33, 33), retreat_path = character()))
#' settle_duty(contact, paths = list(Tanks = c("C2103", "C2203", "C2303"))) |>
#'   game_log(3)
set_position <- function(state, unit, position = c("forward", "back")) {
  local_rulings(state)
  position <- match.arg(position)
  me <- unit_in_play(state, unit)
  require_step(state, "position")
  require_rule(has_guns(state, me), "12.11", paste(me$name, "has no guns to place."))
  require_rule(position == "forward" || me$category != "anti-tank" || ruling("F123") == "B", "12.11", paste(me$name, "is an anti-tank unit: only artillery takes a back position."))
  begun <- nrow(state$combat) > 0 || any(str_detect(state$done, "^(barrage|anti-armor|assault) "))
  require_rule(!begun, "12.12", "Gun positions do not change once combat has begun.")
  set_units(state, me$unit_id, back = position == "back") |>
    note("12.11", me$name, " is ", position)
}

new_combat <- function() {
  tibble(unit_id = integer(), phasing = logical(), assault = logical(), probe = logical(), barrages = logical(),
         barraged = logical(), differential = numeric(), fired = numeric())
}

join_combat <- function(state, ids, phasing, ..., spread = TRUE) {
  marks <- list(...)
  fired <- marks$fired
  marks$fired <- NULL
  units <- state$units
  named <- match(ids, units$unit_id)
  mates <- units$unit_id[units$active & units$side %in% units$side[named] & units$hex %in% units$hex[named]]
  combat <- state$combat
  for (id in if (spread) union(ids, mates) else ids) {
    row <- match(id, combat$unit_id)
    if (is.na(row)) {
      combat <- add_rows(combat, list(unit_id = id, phasing = phasing, assault = FALSE, probe = FALSE, barrages = FALSE,
                                      barraged = FALSE, differential = 99, fired = 0))
      row <- nrow(combat)
    }
    for (column in names(marks)) {
      combat <- set_cells(combat, column, row, if (is.logical(marks[[column]])) combat[[column]][row] || marks[[column]] else marks[[column]])
    }
    if (!is.null(fired) && id %in% ids) combat <- set_cells(combat, "fired", row, combat$fired[row] + fired)
  }
  state$combat <- combat
  state
}

fired_toe <- function(state, id) sum(state$combat$fired[state$combat$unit_id == id])

units_of <- function(state, units) map(units, \(u) unit_of(state, u)) |> list_rbind()

has_guns <- function(state, unit) {
  unit$category %in% c("artillery", "anti-tank", "anti-air") || any(coalesce(strength_in(state, unit$unit_id)$barrage, 0) > 0)
}

is_back <- function(units) units$back & units$category != "anti-tank"

is_withheld <- function(state, ids) get_mark(state, ids, "combat withheld") > 0

is_tank <- function(class) str_detect(class, "tank") & !str_detect(class, "anti")

fort_level <- function(state, hex) {
  built <- which(state$works$hex == hex & state$works$kind == "fortification")
  if (length(built) > 0) return(max(state$works$level[built]))
  place <- pick_rows(state$map$hexes, match(hex, state$map$hexes$hex))
  if (!place$place %in% "major city") return(0)
  if (place$name %in% c("Cairo", "Alexandria")) 3 else 2
}

is_phasing <- function(state, side) {
  now <- phasing_side(state)
  if (is.na(now)) TRUE else side == now
}

spend_ammunition <- function(state, unit, amount, action = "assault") {
  if (on_own_supplies(state, unit$unit_id)) return(state)
  if (!state$options$logistics) return(spend_abstract_ammunition(state, unit$unit_id, action, attached = FALSE))
  if (amount <= 0) return(state)
  take_supplies(state, unit$hex, unit$side, ammunition = amount, holder = unit$unit_id, case = "50.15")
}

# 15.4, 50.2: machine gun and heavy weapons units are known by the symbol on their counter; a unit that a
# player made has none and is known by its name.
heavy_infantry <- function(state, id) {
  row <- match(find_unit(state, id), state$units$unit_id)
  symbol <- unit_symbol(state$units$unit_id[row])
  named <- state$units$category[row] == "infantry" & str_detect(paste(state$units$name[row]), "(?i)machine ?gun|\\bMG\\b|heavy weapons")
  symbol %in% c("mg", "motmg", "hw", "mothw", "abnhw") | is.na(symbol) & named
}

unit_symbol <- function(id) order_of_battle$symbol[match(id, order_of_battle$unit_id)]

# 50.15, 32.21: a defender fights with the ammunition there is. Strength points that nothing is left for
# do not fight; with abstract supply a unit that cannot draw its point does not.
armed_defence <- function(state, active, defence) {
  for (i in seq_len(nrow(active))) {
    me <- active[i, ]
    table <- defence[[i]]
    heavy <- heavy_infantry(state, me$unit_id)
    if (state$options$logistics) {
      have <- sum(state$supplies$ammunition[usable_supplies(state, me$hex, me$side, me$unit_id)])
      rate <- ammunition_use(1, "assault", table$class, heavy)
      for (row in seq_len(nrow(table))) {
        fights <- min(table$toe[row], if (is.finite(have)) floor_safe(have / rate[row]) else Inf)
        table <- set_cells(table, "toe", row, fights)
        have <- have - fights * rate[row]
      }
    } else if (!draws_ammunition(state, me)) {
      table <- set_cells(table, "toe", seq_len(nrow(table)), 0)
    }
    defence[[i]] <- table
    if (sum(table$toe) > 0) state <- spend_ammunition(state, me, sum(ammunition_use(table$toe, "assault", table$class, heavy)))
  }
  list(state = state, defence = defence)
}

draws_ammunition <- function(state, me) {
  if (!abstract_supply_on(state)) return(TRUE)
  phasing <- (phasing_side(state) %|NA|% me$side) == me$side
  sum(state$supplies$ammunition[unit_sources(state, me)]) >= abstract_ammunition("assault", phasing)
}

# 50.12 with its erratum, 15.15: units without ammunition surrender under anti-armor fire and close
# assault. Units that fired in the stage had some when the fire was exchanged.
out_of_ammunition <- function(state, units) {
  if (state$options$logistics) {
    if (stock(state, units$hex[1], units$side[1])$ammunition > 0) return(FALSE)
    fired <- map_dbl(units$unit_id, \(id) fired_toe(state, id)) + get_mark(state, units$unit_id, "combat barrage toe")
    return(all(fired == 0))
  }
  !any(map_lgl(seq_len(nrow(units)), \(i) draws_ammunition(state, units[i, ])))
}

barrage_target <- function(state, unit) {
  if (unit$category %in% c("truck", "sgsu", "replacement")) return(FALSE)
  if (!unit$headquarters) return(TRUE)
  table <- pick_rows(state$strength, which(state$strength$unit_id %in% unit$unit_id & state$strength$toe > 0))
  plain <- coalesce(table$close_assault_defense, 0) > 0 & !table$close_assault_defense_paren %in% TRUE |
    coalesce(table$close_assault_attack, 0) > 0 & !table$close_assault_attack_paren %in% TRUE | coalesce(table$barrage, 0) > 0
  any(plain)
}

barrage_load <- function(state, guns, toe = NULL) {
  if (nrow(guns) > 1) {
    require_rule(!any(is_back(guns)), "12.16", "Artillery that is back may not combine fire.")
    require_rule(!any(guns$nation == "Italian") || length(unique(guns$hex)) == 1, "12.14", "Italian artillery combines fire only within its hex.")
  }
  fired <- get_mark(state, guns$unit_id, "combat barrage toe")
  require_rule(!any(is_back(guns) & fired > 0), "12.16", "Artillery that is back may not split its fire.")
  most <- pmin(toe %||% rep(Inf, nrow(guns)), pmax(0, land_barrage_limit(guns) - fired))
  used <- pmap(list(guns$unit_id, most, fired), \(id, limit, skip) use_toe(strength_in(state, id), "barrage", limit, skip))
  raw <- sum(map_dbl(used, \(t) raw_points(t, "barrage")))
  require_rule(raw > 0, "12.0", "These units have no barrage points left.")
  list(used = used, raw = raw, fired = fired)
}

# 8.17, 18.23, 18.24: fighting is spending too, so a unit does not choose a fight
# whose points it may no longer spend.
fight_cp <- function(state, id, assault = FALSE, probe = FALSE, barrages = FALSE) {
  row <- pick_rows(state$combat, which(state$combat$unit_id == id))
  combat_cp(TRUE, any(row$assault) || assault, any(row$probe) || probe, any(row$barrages) || barrages, any(row$barraged))
}

# 49.4 (1979 errata): tanks, armored cars, recce and infantry with armor in its vehicles. Other infantry gets out of its
# trucks to assault.
out_of_fuel <- function(state, id) {
  if (!state$options$logistics) return(FALSE)
  unit <- unit_of(state, id)
  own <- filter(strength_in(state, id), .data$toe > 0)
  carried <- any(own$class == "infantry" & coalesce(own$armor_protection, 0) > 0) && !is.na(carrier_of(state, id))
  (carried || any(is_tank(own$class) | own$class == "recce")) && held_in(state, unit$hex, unit$side, "fuel") <= 0
}

# 15.17, 3.4 (1979 errata): strengths in parentheses count when no unit in the hex has the rating without them.
# Key of chart 4.46: replacement points do not stop them; whether a unit without ammunition does is ruling F216.
# 3.35: a headquarters with combat units attached does not fight with its own tanks.
leads_combat_units <- function(state, id) fact_of(state, id, "fighters") %in% TRUE

able_strength <- function(state, ids) {
  own <- strength_in(state, ids)
  heads <- state$units$unit_id[state$units$unit_id %in% own$unit_id[is_tank(own$class)] & state$units$headquarters]
  heads <- heads[leads_combat_units(state, heads)]
  if (length(heads) == 0) return(own)
  set_cells(own, "toe", seq_len(nrow(own)), if_else(own$unit_id %in% heads & is_tank(own$class), 0, own$toe))
}

# 3.33: a headquarters without combat units attached attacks nothing by choice.
require_led_attack <- function(state, units) {
  heads <- units$unit_id[units$headquarters]
  bare <- heads[!leads_combat_units(state, heads)]
  require_rule(length(bare) == 0, "3.33", paste(paste(units$name[units$unit_id %in% bare], collapse = ", "), "has no combat units attached and may not attack."))
  invisible(state)
}

plain_rating <- function(state, hexes, side, rating) {
  ids <- state$units$unit_id[state$units$active & state$units$side == side & state$units$hex %in% hexes]
  ids <- setdiff(ids, state$units$unit_id[state$units$category == "replacement"])
  if (ruling("F216") == "B") ids <- ids[!map_lgl(ids, \(id) out_of_ammunition(state, pick_rows(state$units, match(id, state$units$unit_id))))]
  own <- able_strength(state, ids)
  any(own$toe > 0 & coalesce(own[[rating]], 0) > 0 & !own[[paste0(rating, "_paren")]] %in% TRUE)
}

may_fight <- function(state, id, ...) {
  !is_phasing(state, state$units$side[match(id, state$units$unit_id)]) || fight_cp(state, id, ...) <= voluntary_left(state, id)
}

require_points_to_fight <- function(state, ids, ...) {
  for (id in ids) {
    require_rule(may_fight(state, id, ...), c(landed_case(state, id), "18.23", "18.24")[get_mark(state, id, "released from") + 1],
                 paste(state$units$name[match(id, state$units$unit_id)], "may not choose to spend the points of this fight."))
  }
}

spend_barrage <- function(state, guns, load) {
  require_points_to_fight(state, guns$unit_id, barrages = TRUE)
  for (i in seq_len(nrow(guns))) {
    points <- sum(load$used[[i]]$toe)
    state <- spend_ammunition(state, guns[i, ], ammunition_use(points, "barrage"), "barrage")
    state <- set_mark(state, guns$unit_id[i], "combat barrage toe", load$fired[i] + points, "stage")
  }
  join_combat(state, guns$unit_id, is_phasing(state, guns$side[1]), barrages = TRUE)
}

# 18.24: a unit released from Reserve II earns one disorganization point in a stage
# in which it chooses to assault, to fire anti-armor or to barrage, return fire included (F145 A); under B only
# for attacks that its side starts as the phasing player.
reserve_fights <- function(state, ids) {
  owing <- ids[get_mark(state, ids, "released from") == 2 & get_mark(state, ids, "reserve fought") == 0]
  if (ruling("F145") == "B") owing <- owing[is_phasing(state, state$units$side[match(owing, state$units$unit_id)])]
  if (length(owing) == 0) return(state)
  add_dp(state, owing, 1, "18.24") |> set_mark(owing, "reserve fought", 1, "stage")
}

# 12.23, 12.24: a target the firing player does not know is named by its class and number
# in the hex, as barrage_targets() lists it, for example "infantry 2".
blind_target <- function(state, guns, target, hex = NULL) {
  if (!is.character(target) || length(target) != 1 || target %in% state$units$name || !str_detect(target, "^\\S+ \\d+$")) return(NULL)
  foes <- pick_rows(state$units, which(state$units$active & !state$units$side %in% guns$side & on_map(state$units$hex)))
  near <- unique(c(foes$hex, dummy_hexes(state, guns$side[1])))
  for (gun in unique(guns$hex)) near <- near[hexes_adjacent(gun, near)]
  hexes <- if (is.null(hex)) near else hex_id(hex)
  found <- map(hexes, \(h) {
    listed <- barrage_targets(state, h, known = state$units$unit_id)
    unit <- listed$unit_id[listed$target == target]
    unit[unit %in% foes$unit_id | is.na(unit) & h %in% dummy_hexes(state, guns$side[1])]
  }) |> unlist()
  require_rule(length(found) > 0, "12.24", paste0("There is no target ", target, " in ", paste(hexes, collapse = ", "), "."))
  require_rule(length(found) == 1, "12.24", paste0("Target ", target, " is in several adjacent hexes (", paste(near, collapse = ", "), "); name the hex."))
  if (is.na(found)) list(dummy = hexes[map_lgl(hexes, \(h) target %in% barrage_targets(state, h)$target)]) else found
}

dummy_hexes <- function(state, side) state$works$hex[state$works$kind == "dummy tanks" & !state$works$side %in% side]

# 12.44 with its erratum, F151: the pin holds the battalion fired at; under reading B it holds the other units of its
# formation from fire and assault too.
held_by_pin <- function(state, units) {
  if (ruling("F151") != "B") return(units$pinned)
  all <- state$units
  head <- coalesce(all$unit_id[parent_beside(all)], all$unit_id)
  pinned <- all$active & all$pinned
  units$pinned | head[match(units$unit_id, all$unit_id)] %in% c(head[pinned], all$unit_id[pinned])
}

# 15.84(b), F119: forward anti-tank guns take the vulnerability losses as forward artillery does (A); under B
# artillery alone takes them.
forward_gun_kinds <- function() if (ruling("F119") == "B") "artillery" else c("artillery", "anti-tank")

# 12.22, 16.4: a dummy tank formation is a target like any other, and nothing is lost there.
shell_dummy <- function(state, guns, target, hex, toe, roll) {
  require_rule(all(map_lgl(guns$hex, \(h) hexes_adjacent(h, hex))), "12.31", "Artillery fires at adjacent hexes.")
  shots <- paste("barrage", guns$hex, "dummy", hex)
  require_rule(!any(shots %in% state$done), "12.32", paste(target, "has been barraged from that hex."))
  load <- barrage_load(state, guns, toe)
  state <- spend_barrage(state, guns, load) |> reserve_fights(guns$unit_id)
  if (is_phasing(state, guns$side[1])) state <- set_mark(state, guns$side[1], "barrage made", 1, "stage")
  points <- actual_points(load$raw)
  state$done <- c(state$done, shots, paste("held", hex, points))
  there <- combat_ids(state, hex)
  if (length(there) > 0) state <- join_combat(state, there, !is_phasing(state, guns$side[1]), barraged = TRUE)
  set_mark(state, hex, "bombarded", 1, "stage") |>
    note("12.6", points, " points on ", target, " in ", hex, ", roll ", roll)
}

add_mark <- function(state, subject, mark, value) set_mark(state, subject, mark, get_mark(state, subject, mark) + value, "stage")

# 41.91 point 4, 41.92: no barrage, anti-armor fire or offensive close assault for a unit pinned from the air
require_no_air_pin <- function(state, units) {
  for (i in which(units$air_pinned)) {
    require_rule(bombed_unit(state, units[i, ])$may_attack, "41.91", paste(units$name[i], "is pinned from the air and starts no fight."))
  }
}

require_no_reserve <- function(state, units) {
  resting <- units$reserve > 0 & map_lgl(units$side, \(side) is_phasing(state, side))
  require_rule(!any(resting), "18.0", paste(paste(units$name[resting], collapse = ", "), "in reserve, which starts no fight."))
}

require_organized <- function(units) {
  broken <- units$cohesion <= -26
  require_rule(!any(broken), "6.26", paste(paste(units$name[broken], collapse = ", "), "at cohesion -26 or worse, which neither attacks nor defends."))
}

#' @rdname set_position
#' @export
fire_barrage <- function(state, firing, target, toe = NULL, roll = roll_d66(), truck_roll = roll_d66(), target_hex = NULL) {
  local_rulings(state)
  require_step(state, "barrage")
  guns <- units_in_play(state, firing)
  blind <- blind_target(state, guns, target, target_hex)
  if (is.list(blind)) {
    require_rule(all(get_mark(state, guns$unit_id, "fired at ships") == 0), "30.35", "Guns that fired at ships do not barrage this stage.")
    require_no_air_pin(state, guns)
    require_no_reserve(state, guns)
    require_organized(guns)
    return(shell_dummy(state, guns, target, blind$dummy, toe, roll))
  }
  mark <- unit_in_play(state, blind %||% target, "12.22")
  if (!is.null(blind)) mark$name <- paste(target, "in", mark$hex)
  require_rule(all(map_lgl(guns$hex, \(h) hexes_adjacent(h, mark$hex))), "12.31", "Artillery fires at adjacent hexes.")
  require_rule(all(guns$side != mark$side), "12.31", "The target is a friendly unit.")
  require_rule(all(get_mark(state, guns$unit_id, "fired at ships") == 0), "30.35", "Guns that fired at ships do not barrage this stage.")
  require_no_air_pin(state, guns)
  require_no_reserve(state, guns)
  require_organized(guns)
  require_rule(barrage_target(state, mark), "12.22", paste(mark$name, "is no target for a barrage."))
  shots <- paste("barrage", guns$hex, mark$unit_id)
  require_rule(!any(shots %in% state$done), "12.32", paste(mark$name, "has been barraged from that hex."))
  load <- barrage_load(state, guns, toe)
  state <- spend_barrage(state, guns, load) |> reserve_fights(guns$unit_id)
  if (is_phasing(state, guns$side[1])) state <- set_mark(state, guns$side[1], "barrage made", 1, "stage")
  points <- actual_points(load$raw)
  ground <- hex_terrain(state$map, mark$hex)
  fort <- fort_level(state, mark$hex)
  class <- class_as_target(state, mark)[1]
  parent <- pick_rows(state$units, which(state$units$active & state$units$unit_id %in% mark$attached_to & state$units$hex == mark$hex))
  carriers <- bind_rows(mark, parent)
  lorries <- carriers$light + carriers$medium + carriers$heavy
  hit <- barrage(points, class, barrage_shift(ground, fort, class), roll, if (sum(lorries) > 0) truck_roll, fort >= 3)
  state$done <- c(state$done, shots, paste("held", mark$hex, points))
  state <- join_combat(state, mark$unit_id, is_phasing(state, mark$side), barraged = TRUE)
  state <- set_mark(state, mark$hex, "bombarded", 1, "stage")
  state <- note(state, "12.6", points, " points on ", mark$name, ", roll ", roll, ": ", if (hit$pinned) "pinned, " else "", hit$toe_loss, " points lost")
  if (hit$pinned) state <- set_units(state, mark$unit_id, pinned = TRUE)
  if (hit$toe_loss > 0) state <- add_mark(state, mark$unit_id, "combat barrage loss", hit$toe_loss)
  # 12.46: the trucks of the target and of its parent take one roll, and what the target lacks comes off the parent
  gone <- pmin(lorries, pmax(0, hit$truck_loss - c(0, head(cumsum(lorries), -1))))
  for (i in which(gone > 0)) state <- add_mark(state, carriers$unit_id[i], "combat truck loss", gone[i])
  carrier <- if (hit$toe_loss > 0 && class == "infantry") carrier_of(state, mark$unit_id) else NA
  if (!is.na(carrier)) state <- add_mark(state, carrier, "combat carrier loss", hit$toe_loss)
  state
}

#' @rdname set_position
#' @export
resolve_barrages <- function(state) {
  local_rulings(state)
  kinds <- c("combat truck loss", "combat carrier loss", "combat barrage loss")
  due <- filter(state$marks, .data$mark %in% kinds, .data$value > 0) |> arrange(match(.data$mark, .env$kinds))
  state$marks <- filter(state$marks, !.data$mark %in% kinds)
  for (i in seq_len(nrow(due))) {
    me <- unit_of(state, as.integer(due$subject[i]))
    if (!me$active) next
    if (due$mark[i] != "combat barrage loss") {
      state <- lose_trucks(state, me$unit_id, due$value[i], carried_men = due$mark[i] == "combat carrier loss")
    } else {
      state <- lose_points(state, me$unit_id, due$value[i]) |>
        note("12.45", me$name, " loses ", due$value[i], " strength points to barrage")
    }
  }
  state
}

combat_ids <- function(state, hex) filter(state$units, .data$active, .data$hex == .env$hex, !.data$category %in% c("truck", "sgsu"))$unit_id

use_toe <- function(table, rating, limit = Inf, skip = 0, spent_on = rating) {
  free <- used <- table$toe
  for (i in order(!(coalesce(table[[spent_on]], 0) > 0))) {
    gone <- min(skip, free[i])
    free[i] <- free[i] - gone
    skip <- skip - gone
  }
  able <- coalesce(table[[rating]], 0) > 0
  for (i in seq_along(used)) {
    used[i] <- if (able[i]) min(free[i], limit) else 0
    limit <- limit - used[i]
  }
  set_cells(table, "toe", seq_along(used), used)
}

lose_points <- function(state, id, points) {
  table <- strength_in(state, id)
  left <- points
  lost <- numeric(nrow(table))
  for (i in seq_along(lost)) {
    lost[i] <- min(left, table$toe[i])
    left <- left - lost[i]
  }
  lose_toe(state, id, lost)
}

lose_trucks <- function(state, id, points, carried_men = FALSE, cargo = NULL) {
  types <- truck_types
  before <- trucks_of(state, id)
  row <- match(id, state$units$unit_id)
  for (i in seq_len(points)) {
    held <- unlist(state$units[row, types])
    if (sum(held) == 0) break
    type <- types[which.max(held)]
    state$units[[type]][row] <- state$units[[type]][row] - 1
  }
  state <- note(state, "12.46", state$units$name[row], " loses ", points, " truck points") |>
    lose_cargo(id, before, cargo, carried_men)
  if (state$units$category[row] != "truck" || sum(trucks_of(state, id)) > 0) return(state)
  leave_play(state, id) |> note("12.46", state$units$name[row], " has no trucks left")
}

# 12.46, 14.48, 40.61: the men ride in the trucks of their own unit or, by 8.96, in those of the formation above it.
carrier_of <- function(state, id) {
  units <- state$units
  row <- match(id, units$unit_id)
  if (units$light[row] + units$medium[row] + units$heavy[row] > 0) return(id)
  if (unit_cpa(state, id) <= 10) return(NA_integer_)
  for (step in seq_len(nrow(units))) {
    over <- match(units$attached_to[row], units$unit_id)
    if (is.na(over) || !units$active[over] || units$hex[over] != units$hex[row]) return(NA_integer_)
    if (units$light[over] + units$medium[over] + units$heavy[over] > 0) return(units$unit_id[over])
    row <- over
  }
  NA_integer_
}

armor_rows <- function(state, units) {
  trucked <- units$unit_id[!is.na(map_int(units$unit_id, \(id) carrier_of(state, id)))]
  strength_in(state, units$unit_id) |>
    filter(.data$toe > 0, coalesce(.data$armor_protection, 0) > 0, .data$class != "infantry" | .data$unit_id %in% trucked)
}

#' @rdname set_position
#' @export
fire_anti_armor <- function(state, firing, hex, toe = NULL, roll = roll_d66()) {
  local_rulings(state)
  require_step(state, "anti-armor")
  state <- resolve_barrages(state)
  hex <- hex_id(hex)
  guns <- units_in_play(state, firing)
  side <- guns$side[1]
  phasing <- is_phasing(state, side)
  if (phasing) require_led_attack(state, guns)
  require_rule(all(map_lgl(guns$hex, \(h) hexes_adjacent(h, hex))), "14.12", "Anti-armor fire goes at an adjacent hex.")
  require_rule(!any(is_back(guns)), "14.13", "Units that are back do not fire.")
  require_rule(!any(held_by_pin(state, guns)), "12.44", "Pinned units do not fire.")
  require_no_air_pin(state, guns)
  require_no_reserve(state, guns)
  require_organized(guns)
  require_rule(!any(guns$retreated), "14.12", "Units that retreated before assault into the hex do not fire.")
  require_rule(!any(is_withheld(state, guns$unit_id)), "14.11", "Units withheld from combat do not fire.")
  dry <- if (phasing) map_lgl(guns$unit_id, \(id) out_of_fuel(state, id)) else FALSE
  require_rule(!any(dry), "49.4", paste(paste(guns$name[dry], collapse = ", "), "has no fuel and does not attack armor."))
  shot <- paste("anti-armor", side, hex)
  require_rule(!shot %in% state$done, "14.22", paste("Hex", hex, "has been fired on."))
  foes <- filter(state$units, .data$active, .data$hex == .env$hex, .data$side != .env$side)
  require_rule(nrow(foes) > 0, "14.12", paste("There is no enemy in", hex))
  spent <- get_mark(state, guns$unit_id, "combat anti-armor toe")
  used <- pmap(list(guns$unit_id, toe %||% rep(Inf, nrow(guns)), spent), \(id, limit, skip) use_toe(able_strength(state, id), "anti_armor", limit, skip))
  alone <- !plain_rating(state, unique(guns$hex), side, "anti_armor")
  raw <- sum(map_dbl(used, \(t) raw_points(t, "anti_armor", alone)))
  require_rule(raw > 0, "14.11", "These units have no anti-armor points left.")
  for (i in seq_len(nrow(guns))) state <- spend_ammunition(state, guns[i, ], ammunition_use(sum(used[[i]]$toe), "anti-armor"), "anti-armor")
  sides <- if (phasing) map(unique(guns$hex), \(h) anti_armor_side(state$map, h, hex)) |> unlist() else if (ruling("F204") == "B") anti_armor_side(state$map, hex, guns$hex[1]) else character()
  for (h in unique(guns$hex)) {
    crossed <- if (phasing) hexside(state$map, h, hex)$feature else hexside(state$map, hex, h)$feature
    require_rule(!anti_armor_barred(crossed, route_between(state$map, h, hex)), "14.34", "The hexside rules out anti-armor fire.")
    require_rule(phasing || !"down escarpment" %in% crossed, "14.6", "A force that attacks down an escarpment is not harmed by anti-armor fire.")
  }
  mines <- if (phasing) mine_shift_at(state, hex, unique(guns$hex), other_side(side)) else "none"
  shift <- anti_armor_shift(hex_terrain(state$map, hex), fort_level(state, hex), sides, mines)
  damage <- anti_armor_fire(raw, shift, phasing, roll)
  state$done <- c(state$done, shot)
  if (state$options$logistics && any(!foes$category %in% c("truck", "sgsu")) && out_of_ammunition(state, foes)) {
    state <- note(state, "50.12", "the units in ", hex, " are out of ammunition")
    return(surrender_units(state, foes$unit_id, side))
  }
  state <- reserve_fights(state, guns$unit_id)
  if (phasing) state <- set_mark(state, side, "anti-armor made", 1, "stage")
  dummy <- any(state$works$hex == hex & state$works$kind == "dummy tanks" & state$works$side != side)
  armor_present <- nrow(armor_rows(state, foes)) > 0 || dummy
  for (i in seq_len(nrow(guns))) {
    points <- sum(used[[i]]$toe)
    state <- join_combat(state, guns$unit_id[i], phasing, fired = points - reassign_anti_armor(points, armor_present), spread = FALSE) |>
      set_mark(guns$unit_id[i], "combat anti-armor toe", spent[i] + points, "segment")
  }
  state <- join_combat(state, guns$unit_id, phasing, assault = TRUE)
  if (phasing) state <- join_combat(state, foes$unit_id, FALSE, assault = TRUE)
  state <- note(state, "14.6", raw, " raw points on ", hex, ", roll ", roll, ": ", damage, " damage")
  if (!armor_present) state <- note(state, "14.23", hex, " holds no armor; half of the points that fired may assault")
  open <- foes[!(is_withheld(state, foes$unit_id) | foes$pinned | is_back(foes)), ]
  table <- armor_rows(state, open)
  halftracks <- nrow(table) > 0 && all(table$class == "infantry")
  hit <- absorb_damage(table, damage, halftracks) |> filter(.data$lost > 0)
  for (i in seq_len(nrow(hit))) {
    state <- set_mark(state, hit$unit_id[i], paste("anti-armor loss", hit$model[i]), hit$lost[i], "stage") |>
      note("14.43", unit_of(state, hit$unit_id[i])$name, " loses ", hit$lost[i], " ", hit$model[i])
  }
  if (dummy) state <- remove_dummy_tanks(state, hex, "anti-armor", sum(armor_rows(state, foes)$toe) - sum(hit$lost))
  state
}

#' @rdname set_position
#' @export
resolve_anti_armor <- function(state) {
  local_rulings(state)
  state <- resolve_barrages(state)
  taken <- str_detect(state$marks$mark, "^anti-armor loss ")
  due <- state$marks[taken, ]
  state$marks <- state$marks[!taken, ]
  for (i in seq_len(nrow(due))) {
    owner <- unit_of(state, as.integer(due$subject[i]))
    if (!owner$active) next
    own <- strength_in(state, owner$unit_id)
    row <- match(str_remove(due$mark[i], "^anti-armor loss "), own$model)
    if (own$class[row] == "infantry") state <- lose_trucks(state, carrier_of(state, owner$unit_id), due$value[i], carried_men = TRUE)
    state <- lose_toe(state, owner$unit_id, if_else(seq_len(nrow(own)) == row, due$value[i], 0))
    if (is_tank(own$class[row])) state <- drop_vehicles(state, owner$hex, owner$nation, own$model[row], "destroyed", due$value[i])
    fired <- match(owner$unit_id, state$combat$unit_id)
    if (!is.na(fired)) state$combat$fired[fired] <- max(0, state$combat$fired[fired] - due$value[i])
  }
  state
}

anti_armor_side <- function(map, from, to) {
  crossed <- intersect(hexside(map, from, to)$feature, c("ridge", "down slope", "up slope", "down escarpment"))
  if (length(crossed) == 0) "none" else crossed
}

mine_at <- function(state, hex, side) {
  field <- filter(state$works, .data$hex == .env$hex, .data$kind == "minefield")
  if (nrow(field) == 0) "none" else if (field$side[1] == side) "friendly" else "enemy"
}

# 26.26 and chart 8.37 with its note 13: one shift for a defender in a minefield of
# its own side or for attackers standing in one, never both, and none for a
# defender in a field that the attacker laid (F146 A); under B, as 26.26 reads alone, the defender shifts in
# an enemy field too.
mine_shift_at <- function(state, hex, from, defender) {
  held <- mine_at(state, hex, defender)
  if (held == "friendly" || (held == "enemy" && ruling("F146") == "B")) return("friendly")
  if (any(map_chr(from, \(h) mine_at(state, h, defender)) == "friendly")) "enemy" else "none"
}

group_size <- function(state, ids) {
  units <- state$units
  tops <- pick_rows(units, which(units$unit_id %in% ids & !units$unit_id[parent_beside(units)] %in% ids))
  whole <- !tops$headquarters | leads_combat_units(state, tops$unit_id)
  size <- if_else(whole, unit_size(tops$stacking), "company")
  size <- effective_size(size, whole & map_lgl(match(tops$unit_id, units$unit_id), \(row) shell_at(state, row)))
  points <- size_points(size)
  list(size = size[which.max(points)], largest = tops$unit_id[points == max(points)])
}

unit_morale <- function(state, id) {
  units <- state$units
  row <- match(find_unit(state, id), units$unit_id)
  # 17.1, F124: a battalion attached to a force it is not assigned to uses its own rating; under reading B that of the force.
  parent <- which(units$active & seq_along(units$unit_id) %in% parent_beside(units)[row] & (ruling("F124") == "B" | units$unit_id %in% units$assigned_to[row]))
  if (length(parent) == 1 && units$stacking[row] < 5) units$morale[parent] else units$morale[row]
}

# 15.53 with its chart note: the largest unit that fights. A formation counts by
# what it commits, and one unit of a formation that fights alone as itself.
fighting_size <- function(state, ids, table) {
  used <- map_dbl(ids, \(id) sum(table$toe[table$unit_id == id]))
  fighters <- ids[used > 0]
  if (length(fighters) == 0) return(group_size(state, ids)$size)
  units <- state$units
  over <- \(id) {
    up <- units$attached_to[match(id, units$unit_id)]
    if (up %in% units$unit_id && units$hex[match(up, units$unit_id)] %in% units$hex[match(id, units$unit_id)]) up else NA_integer_
  }
  staff <- fighters
  up <- fighters
  while (length(up) > 0) {
    up <- setdiff(unlist(map(up, over)), c(staff, NA))
    staff <- c(staff, up)
  }
  for (i in seq_along(fighters)) {
    rows <- which(state$strength$unit_id == fighters[i])
    counted <- which(state$strength$class[rows] != "anti-tank" | units$category[match(fighters[i], units$unit_id)] != "infantry")
    state$strength$toe[rows] <- if_else(seq_along(rows) == c(counted, 1)[1], used[used > 0][i], 0)
  }
  same <- units$hex %in% units$hex[units$unit_id %in% fighters]
  led <- table(factor(units$attached_to[units$unit_id %in% staff], levels = staff))
  alone <- setdiff(staff[led == 1], fighters)
  state$units$attached_to[same & (!units$unit_id %in% staff | units$attached_to %in% alone)] <- NA
  group_size(state, staff[staff %in% fighters | staff %in% state$units$attached_to[state$units$unit_id %in% staff]])$size
}

# 6.22: the capability points of the fight, and the cohesion they cost, count
# for the morale of that fight. The points are paid at the end of the segment.
after_fight <- function(state, attackers, defenders, probe) {
  state <- join_combat(state, attackers, TRUE, assault = !probe, probe = probe) |>
    join_combat(defenders, FALSE, assault = !probe, probe = probe)
  for (i in which(state$combat$unit_id %in% c(attackers, defenders))) {
    cost <- fight_cost(state$combat[i, ])
    if (cost > 0) state <- spend_cp(state, state$combat$unit_id[i], cost)
  }
  state
}

fight_cost <- function(row) {
  hex_combat_cp(combat_cp(row$phasing, row$assault, row$probe, row$barrages, row$barraged, row$differential), row$phasing)
}

group_morale <- function(state, ids, roll, role, own, enemy, own_defence = own, enemy_attack = enemy) {
  largest <- pick_rows(state$units, which(state$units$unit_id %in% group_size(state, ids)$largest))
  rommel <- any(state$units$name == "Rommel" & state$units$active & state$units$hex %in% largest$hex) && all(largest$side == "axis")
  morale <- map_dbl(largest$unit_id, \(id) unit_morale(state, id))
  morale_check(round_half_up(mean(morale)), group_cohesion(largest$cohesion), roll, rommel, role, own, enemy, own_defence, enemy_attack)
}

toe_in <- function(state, ids) sum(strength_in(state, ids)$toe)

plain_only <- function(table, rating, alone) {
  if (alone || nrow(table) == 0) return(table)
  paren <- table[[paste0(rating, "_paren")]] %in% TRUE
  table$lent <- if_else(paren, coalesce(table[[rating]], 0), 0)
  table[[rating]][paren] <- 0
  table
}

#' @rdname set_position
#' @export
close_assault <- function(state, attackers, hex, toe = NULL, defender_toe = NULL, attacker_roll = roll_d66(), defender_roll = roll_d66(),
                          morale_rolls = roll_d66(2), capture_rolls = roll_d6(2), retreat_path = NULL,
                          attacker_losses = NULL, defender_losses = NULL, elsewhere = 0) {
  local_rulings(state)
  require_step(state, "assault")
  units_in_play(state, attackers)
  state <- resolve_anti_armor(state)
  party <- assault_party(state, attackers, hex_id(hex), toe)
  state <- party$state
  ids <- party$ids
  holds <- defended(state, hex_id(hex), unit_of(state, ids[1])$side)
  driven <- state$units$bp
  asked <- state$units$unit_id
  state <- assault_hex(state, ids, hex, party$toe, defender_toe, attacker_roll, defender_roll, morale_rolls, capture_rolls, retreat_path,
                       attacker_losses, defender_losses, elsewhere)
  # 8.12, 21.22, 21.24: a retreat collects breakdown points, and the vehicles are checked where they stopped.
  due <- state$units$active & on_map(state$units$hex) & state$units$bp > coalesce(driven[match(state$units$unit_id, asked)], 0) &
    needs_breakdown_check(state$units$bp, state$units$bp_checked)
  if (any(due)) state <- roll_breakdowns(state, state$units$unit_id[due])
  attacker <- unit_of(state, ids[1])
  if (holds) state <- capture_helpless(state, attacker, attacker$hex)
  if (!holds || defended(state, hex_id(hex), attacker$side)) return(state)
  rows <- match(ids[party$commits], state$units$unit_id)
  rows <- rows[state$units$active[rows]]
  if (length(rows) == 0) return(state)
  state$units$cohesion[rows] <- change_cohesion(state$units$cohesion[rows], rp = 3)
  note(state, "6.24", paste(state$units$name[rows], collapse = ", "), " earn 3 reorganization points for clearing ", hex_id(hex))
}

# Who assaults: a headquarters named without `toe` stands for itself and the units
# attached to it that can assault the hex; pinned units are left out (12.44) and the
# others go on. `commits` marks the units with close assault points to commit, the
# only ones that 6.24 rewards.
assault_party <- function(state, attackers, hex, toe = NULL) {
  named <- units_of(state, attackers)
  require_led_attack(state, named)
  ids <- named$unit_id
  if (is.null(toe)) {
    for (id in named$unit_id[named$headquarters]) {
      own <- state$units[match(setdiff(with_attached(state, id), ids), state$units$unit_id), ]
      if (nrow(own) == 0) next
      able <- !own$category %in% c("truck", "sgsu") & map_lgl(own$hex, \(h) hexes_adjacent(h, hex)) & own$reserve < 1 & !is_back(own) &
        !is_withheld(state, own$unit_id) & map_lgl(own$unit_id, \(each) may_fight(state, each, assault = TRUE) && !out_of_fuel(state, each))
      ids <- c(ids, own$unit_id[able])
      state <- note(state, "15.22", unit_of(state, id)$name, " assaults with ", paste(own$name[able], collapse = ", "),
                    if (any(!able)) paste0("; ", paste(own$name[!able], collapse = ", "), " cannot assault ", hex))
    }
  }
  units <- state$units[match(ids, state$units$unit_id), ]
  out <- units$pinned
  if (any(out) && !all(out)) {
    state <- note(state, "12.44", paste(units$name[out], collapse = ", "), " pinned and left out of the assault on ", hex)
    if (!is.null(toe)) toe <- toe[!out[seq_along(toe)]]
    ids <- ids[!out]
  }
  commits <- map2_lgl(ids, toe %||% rep(Inf, length(ids)), \(id, limit) {
    sum(use_toe(able_strength(state, id), "close_assault_attack", limit, fired_toe(state, id), "anti_armor")$toe) > 0
  })
  list(state = state, ids = ids, toe = toe, commits = commits)
}

defended <- function(state, hex, attacker) {
  any(state$units$active & state$units$hex == hex & state$units$side != attacker & !state$units$category %in% c("truck", "sgsu"))
}

assault_hex <- function(state, attackers, hex, toe = NULL, defender_toe = NULL, attacker_roll = roll_d66(), defender_roll = roll_d66(),
                        morale_rolls = roll_d66(2), capture_rolls = roll_d6(2), retreat_path = NULL,
                        attacker_losses = NULL, defender_losses = NULL, elsewhere = 0) {
  local_rulings(state)
  require_step(state, "assault")
  state <- resolve_anti_armor(state)
  hex <- hex_id(hex)
  units <- units_of(state, attackers)
  side <- units$side[1]
  require_rule(all(map_lgl(units$hex, \(h) hexes_adjacent(h, hex))), "15.21", "Units assault an adjacent hex.")
  require_rule(!any(held_by_pin(state, units)), "12.44", "Pinned units do not assault.")
  require_no_air_pin(state, units)
  require_rule(all(units$reserve < 1), "18.0", "Units in reserve do not assault.")
  require_organized(units)
  for (i in seq_len(nrow(units))) {
    require_rule(reserve_assault_ok(state, units$unit_id[i]), if (get_mark(state, units$unit_id[i], "released from") == 2) "18.24" else "18.23",
                 paste(units$name[i], "makes one close assault in the stage of its release."))
  }
  require_rule(all(get_mark(state, units$unit_id, "air landed") != 1), "42.34", "Units flown in only defend this stage.")
  require_rule(!any(is_withheld(state, units$unit_id)), "14.21", "Units withheld from combat do not assault.")
  require_rule(!any(is_back(units)), "12.16", "Units that are back do not assault.")
  fought <- filter(state$marks, str_detect(.data$mark, "^assaulted "), .data$subject %in% as.character(units$unit_id))
  others <- setdiff(str_remove(fought$mark, "^assaulted "), hex)
  require_rule(all(map_lgl(others, \(h) hexes_adjacent(h, hex))), "15.24", paste("Units that assaulted", paste(others, collapse = ", "), "assault", hex, "too only if the hexes adjoin."))
  if (state$options$logistics) {
    for (i in seq_len(nrow(units))) {
      limits <- supply_limits(state, units$unit_id[i])
      require_rule(limits$may_assault, limits$case, paste0(units$name[i], " lacks ", limits$lacks, " and does not assault."))
      require_rule(!out_of_fuel(state, units$unit_id[i]), "49.4", paste(units$name[i], "has no fuel and does not assault."))
    }
  }
  require_rule(!paste("assault", hex) %in% state$done, "15.23", paste("Hex", hex, "has been assaulted."))
  if (state$options$strict) require_rule(side %in% phasing_side(state), "15.0", "Only the phasing side assaults.")
  ground <- hex_terrain(state$map, hex)
  fort <- fort_level(state, hex)
  from <- unique(units$hex)
  sides <- map(from, \(h) hexside(state$map, h, hex)$feature) |> unlist() |> as.character()
  for (i in seq_len(nrow(units))) {
    motorized <- unit_mover(state, units$unit_id[i]) != "foot" && !units$category[i] %in% "infantry"
    require_rule(!assault_barred(ground, hexside(state$map, units$hex[i], hex)$feature, motorized, hex_terrain(state$map, units$hex[i])), "15.34", paste(units$name[i], "cannot assault that hex."))
  }
  defenders <- pick_rows(state$units, which(state$units$active & state$units$hex == hex & state$units$side != side))
  require_rule(nrow(defenders) > 0, "15.21", paste("There is no enemy in", hex))
  fighting <- pick_rows(defenders, which(!defenders$category %in% c("truck", "sgsu")))
  state <- note_garrison_assaulted(state, defenders)
  if (nrow(fighting) == 0) {
    state <- note(state, "17.5", "nothing in ", hex, " can fight")
    return(surrender_units(state, defenders$unit_id, side))
  }

  spent <- map_dbl(units$unit_id, \(id) fired_toe(state, id))
  attack <- pmap(list(units$unit_id, toe %||% rep(Inf, nrow(units)), spent), \(id, limit, skip) {
    use_toe(able_strength(state, id), "close_assault_attack", limit, skip, "anti_armor")
  }) |> list_rbind()
  attack <- attack[!fixed_guns(state, attack), ]
  # 15.29: an attacker who chooses to commit nothing (`toe` of 0) makes no assault; units named with nothing to commit are refused.
  require_rule(sum(attack$toe) > 0 || !is.null(toe), "15.29",
               paste0(paste(units$name, collapse = ", "), " have no close assault points to commit against ", hex, "; there is no assault."))
  if (sum(attack$toe) == 0) return(note(state, "15.29", "the attacker commits nothing against ", hex, "; there is no assault"))
  # 15.15, 15.21: defenders without ammunition surrender when they are assaulted, so only once the attacker commits points.
  if (if (state$options$logistics) stock(state, hex, defenders$side[1])$ammunition <= 0 && !any(on_own_supplies(state, fighting$unit_id)) else out_of_ammunition(state, fighting)) {
    state <- note(state, "15.15", "the units in ", hex, " are out of ammunition")
    return(surrender_units(state, defenders$unit_id, side))
  }
  doomed <- fighting$unit_id[fighting$cohesion <= -17]
  if (length(doomed) > 0) {
    state <- note(state, "15.88", "units at cohesion -17 or worse in ", hex, " surrender")
    state <- surrender_units(state, doomed, side)
    fighting <- filter(fighting, !.data$unit_id %in% doomed)
    defenders <- filter(defenders, !.data$unit_id %in% doomed)
    if (nrow(fighting) == 0) return(state)
  }

  mine <- able_strength(state, units$unit_id)
  available <- sum(mine$toe[coalesce(mine$close_assault_attack, 0) > 0])
  probe <- is_probe(sum(attack$toe) + sum(spent) + elsewhere, available)
  require_points_to_fight(state, units$unit_id, assault = !probe, probe = probe)
  alone_a <- set_names(map_lgl(from, \(h) !plain_rating(state, h, side, "close_assault_attack")), from)
  raw_a <- raw_points(attack, "close_assault_attack", alone_a[units$hex[match(attack$unit_id, units$unit_id)]])

  held <- is_withheld(state, fighting$unit_id) | is_back(fighting)
  # 41.92: a unit pinned from the air starts no fight, and defends when it is assaulted
  active <- fighting[!held & !fighting$pinned & !fighting$retreated, ]
  commit <- defender_toe %||% rep(Inf, nrow(fighting))
  commit <- commit[match(active$unit_id, fighting$unit_id)]
  everyone <- able_strength(state, fighting$unit_id)
  everyone <- pick_rows(everyone, which(everyone$toe > 0))
  alone_d <- !any(coalesce(everyone$close_assault_defense, 0) > 0 & !everyone$close_assault_defense_paren %in% TRUE)
  idle <- if (nrow(active) == 0) !all(fighting$pinned) else !is.null(defender_toe) && all(commit == 0)
  if (idle) {
    state$done <- c(state$done, paste("assault", hex), paste("duty", hex))
    state <- join_combat(state, units$unit_id, TRUE, assault = TRUE) |> reserve_fights(units$unit_id) |> set_mark(side, "assault made", 1, "stage")
    state <- note(state, "15.29", "the defender commits nothing in ", hex, " and must retreat three hexes")
    moved <- force_retreat(state, defenders$unit_id, hex, 3, retreat_path, from)
    state <- add_dp(moved$state, fighting$unit_id, 3, "15.29")
    if (moved$short == 0) return(state)
    # 15.82: each hex of the retreat that is not made costs another tenth.
    lost <- assault_loss_points(0, raw_points(everyone, "close_assault_defense", alone_d), "defender", hexes_short = moved$short)
    state <- note(state, "15.82", "the retreat is ", moved$short, " hexes short: ", lost, " points are lost")
    return(take_losses(state, list(plain_only(everyone, "close_assault_defense", alone_d)), lost, "close_assault_defense", 0, side, hex, defender_losses))
  }
  every <- pick_rows(everyone, which(everyone$unit_id %in% fighting$unit_id[!held]))
  defence <- map2(active$unit_id, commit, \(id, limit) {
    use_toe(able_strength(state, id), "close_assault_defense", limit, fired_toe(state, id), "anti_armor")
  })
  wanted <- sum(map_dbl(defence, \(t) sum(t$toe)))
  armed <- armed_defence(state, active, defence)
  defence <- list_rbind(armed$defence)
  if (sum(defence$toe) < wanted) state <- note(state, "50.15", "the ammunition in ", hex, " is enough for ", sum(defence$toe), " of ", wanted, " defending points")
  if (is.null(defence) || nrow(defence) == 0) defence <- everyone[0, ]
  factor <- if (state$options$logistics) map_dbl(fighting$unit_id, \(id) supply_limits(state, id)$defence_multiplier) else rep(1, nrow(fighting))
  raw_d <- 0
  for (f in unique(factor)) {
    raw_d <- raw_d + f * raw_points(defence[defence$unit_id %in% fighting$unit_id[factor == f], ], "close_assault_defense", alone_d)
  }
  for (i in which(factor != 1 & fighting$unit_id %in% defence$unit_id)) {
    limits <- supply_limits(state, fighting$unit_id[i])
    state <- note(state, limits$case, fighting$name[i], " lacks ", limits$lacks, " and defends with ", factor[i], " of its raw points")
  }
  rated_d <- raw_points(everyone, "close_assault_defense", alone_d)

  for (i in seq_len(nrow(units))) {
    own <- pick_rows(attack, which(attack$unit_id == units$unit_id[i]))
    state <- spend_ammunition(state, units[i, ], sum(ammunition_use(own$toe, "assault", own$class, heavy_infantry(state, units$unit_id[i]))))
  }
  for (id in active$unit_id) {
    own <- pick_rows(defence, which(defence$unit_id == id))
    if (sum(own$toe) == 0) next
    state <- spend_ammunition(state, unit_of(state, id), sum(ammunition_use(own$toe, "assault", own$class, heavy_infantry(state, id))))
  }

  tired <- after_fight(state, units$unit_id, fighting$unit_id, probe)
  morale_a <- group_morale(tired, units$unit_id, morale_rolls[1], "attacker", raw_a, raw_d,
                          raw_points(mine, "close_assault_defense"), raw_points(everyone, "close_assault_attack"))
  morale_d <- group_morale(tired, fighting$unit_id, morale_rolls[2], "defender", raw_d, raw_a)
  if (morale_a$surrender && morale_d$surrender) {
    state$done <- c(state$done, paste("assault", hex), paste("duty", hex))
    state <- join_combat(state, units$unit_id, TRUE, assault = !probe, probe = probe) |>
      join_combat(fighting$unit_id, FALSE, assault = !probe, probe = probe) |>
      reserve_fights(units$unit_id) |>
      set_mark(side, "assault made", 1, "stage") |>
      set_units(c(units$unit_id, fighting$unit_id), engaged = TRUE)
    return(note(state, "17.25", "both sides in ", hex, " are shaken; all units are engaged"))
  }
  if (morale_a$surrender) return(surrender_units(state, units$unit_id, other_side(side)))
  if (morale_d$surrender) return(surrender_units(state, fighting$unit_id, side))

  support <- \(t) t$class == "infantry" | t$unit_id %in% keep(unique(t$unit_id), \(id) heavy_infantry(state, id))
  per_hex <- map(from, \(h) {
    here <- pick_rows(attack, which(attack$unit_id %in% units$unit_id[units$hex == h]))
    c(sum(here$toe[is_tank(here$class)]), sum(here$toe[support(here)]), raw_points(here, "close_assault_attack", alone_a[[h]]))
  })
  unfueled <- state$options$logistics && any(is_tank(defence$class)) && stock(state, hex, defenders$side[1])$fuel <= 0
  steps <- assault_differential(
    raw_a, raw_d, map_dbl(per_hex, 1), map_dbl(per_hex, 2), sum(defence$toe[is_tank(defence$class)]), sum(defence$toe[support(defence)]),
    terrain = close_assault_shift(ground, fort, sides, mine_shift_at(state, hex, from, other_side(side))),
    attacker_size = fighting_size(state, units$unit_id, attack), defender_size = fighting_size(state, fighting$unit_id, defence),
    morale = morale_shift(morale_a$morale, morale_d$morale),
    engineers = fort > 0 && !state$map$hexes$place[match(hex, state$map$hexes$hex)] %in% "major city" &&
      any(filter(state$units, .data$active, .data$hex %in% from, .data$side == .env$side, !.data$pinned, !.data$air_pinned)$engineering),
    all_pinned = nrow(active) == 0, no_rating = nrow(active) > 0 && rated_d == 0, defending_tanks_unfueled = unfueled
  )
  final <- tail(steps$columns, 1)
  result <- assault_result(final, attacker_roll, defender_roll, capture_rolls, probe, rated_d == 0)
  soft <- if (alone_d && raw_d > 0) parenthesized_defence(raw_a, raw_d, result$attacker_loss, result$defender_loss) else NULL
  if (!is.null(soft) && soft$applies) {
    result$attacker_loss <- soft$attacker_loss
    state <- note(state, "15.18", "the attacker ignores its first 20% of losses")
  }
  state$done <- c(state$done, paste("assault", hex), if (!probe || steps$columns[1] >= -4) paste("duty", hex))
  state <- set_mark(state, units$unit_id, paste("assaulted", hex), 1, "segment")
  for (i in seq_len(nrow(units))) {
    state <- join_combat(state, units$unit_id[i], TRUE, fired = sum(attack$toe[attack$unit_id == units$unit_id[i]]), spread = FALSE)
  }
  state <- join_combat(state, units$unit_id, TRUE, assault = !probe, probe = probe, differential = final) |> reserve_fights(units$unit_id) |> set_mark(side, "assault made", 1, "stage")
  if (any(state$works$hex == hex & state$works$kind == "dummy tanks")) state <- remove_dummy_tanks(state, hex)
  state <- join_combat(state, fighting$unit_id, FALSE, assault = !probe, probe = probe, differential = final)
  state <- set_units(state, units$unit_id, assaults = units$assaults + 1)
  met <- unlist(map(c(units$unit_id, fighting$unit_id), \(id) with_attached(state, id)))
  if (probe) {
    state <- set_mark(state, met, "no contact", 1, "turn")
  } else {
    state$marks <- filter(state$marks, !(.data$mark == "no contact" & .data$subject %in% as.character(met)))
  }
  if (result$overrun) every <- everyone
  total_d <- raw_points(every, "close_assault_defense", alone_d)
  state <- note(state, "15.79", if (probe) "probe of " else "assault on ", hex, ": ", raw_a, " against ", raw_d, " raw points, differential ", final,
                ", losses ", result$attacker_loss, "% and ", result$defender_loss, "%")

  short <- 0
  if (result$retreat > 0) {
    moved <- force_retreat(state, defenders$unit_id, hex, result$retreat, retreat_path, from)
    state <- moved$state
    short <- moved$short
  }
  recce_probe <- probe && all(units$category == "recce")
  by_hex <- map(from, \(h) plain_only(filter(attack, .data$unit_id %in% units$unit_id[units$hex == h]), "close_assault_attack", alone_a[[h]]))
  whole <- list(plain_only(every, "close_assault_defense", alone_d))
  lost_a <- assault_loss_points(result$attacker_loss, raw_a + lent_points(state, by_hex, attacker_losses), "attacker", recce_probe = recce_probe)
  lost_d <- assault_loss_points(result$defender_loss, total_d + lent_points(state, whole, defender_losses), "defender", result$overrun, short)
  near_guns <- filter(state$units, .data$active, .data$side == .env$side, .data$hex %in% from, .data$category %in% forward_gun_kinds(), !is_back(state$units))
  # 15.84(b), 12.17, F120: under reading B forward guns of the phasing player that took no part pay nothing.
  if (ruling("F120") == "B") near_guns <- filter(near_guns, .data$unit_id %in% units$unit_id)
  far_guns <- filter(fighting, .data$category %in% forward_gun_kinds(), !is_back(fighting) | result$overrun)
  before_a <- toe_in(state, union(units$unit_id, near_guns$unit_id))
  before_d <- toe_in(state, fighting$unit_id)
  state <- take_losses(state, by_hex, split_losses(raw_beside_guns(lost_a, near_guns), map_dbl(per_hex, 3)), "close_assault_attack", result$attacker_captured,
                       other_side(side), hex, attacker_losses)
  state <- take_losses(state, whole, raw_beside_guns(lost_d, far_guns), "close_assault_defense", result$defender_captured, side, hex,
                       defender_losses)
  worn <- function(guns, attacking) {
    strength_in(state, guns$unit_id) |>
      filter(.data$toe > 0, !fixed_guns(.env$state, pick(everything()))) |>
      mutate(vulnerability = gun_vulnerability(.data$vulnerability, case_when(
        map_dbl(.data$unit_id, \(id) fired_toe(state, id)) > 0 & .data$class == "artillery" & !.data$unit_id %in% attack$unit_id[attack$toe > 0] ~ "anti-armor",
        .env$attacking & .data$unit_id %in% attack$unit_id[attack$toe > 0] ~ "assault",
        .default = "barrage"
      )))
  }
  if (lost_a > 0 && nrow(near_guns) > 0) {
    state <- take_losses(state, list(worn(near_guns, TRUE)), gun_losses(lost_a), "vulnerability", result$attacker_captured, other_side(side), hex, earlier = lost_a)
  }
  if (lost_d > 0 && nrow(far_guns) > 0) {
    state <- take_losses(state, list(worn(far_guns, FALSE)), gun_losses(lost_d), "vulnerability", result$defender_captured, side, hex, earlier = lost_d)
  }
  gone_a <- before_a - toe_in(state, union(units$unit_id, near_guns$unit_id))
  gone_d <- before_d - toe_in(state, fighting$unit_id)
  if (heavy_losses(gone_a, sum(attack$toe))) state <- add_dp(state, units$unit_id, 3)
  if (heavy_losses(gone_d, sum(defence$toe))) state <- add_dp(state, fighting$unit_id, 3)
  if (result$engaged) {
    state <- set_units(state, c(units$unit_id, fighting$unit_id), engaged = TRUE) |>
      note("15.81", "the units that fought over ", hex, " are engaged")
  }
  left <- fighting$unit_id[state$units$active[match(fighting$unit_id, state$units$unit_id)]]
  if (!is.null(soft) && soft$survivors_captured && toe_in(state, units$unit_id) > 0 && length(left) > 0) {
    state <- note(state, "15.18", "the survivors in ", hex, " are captured") |>
      surrender_units(left, side)
  }
  state
}

# 15.84(b), F118: the vulnerability points of forward guns are lost on top of the raw points (A); under B they are
# part of them, so the other units absorb what is left of the raw points.
raw_beside_guns <- function(lost, guns) if (ruling("F118") == "B" && nrow(guns) > 0) lost - gun_losses(lost) else lost

add_dp <- function(state, ids, dp, case = "15.87") {
  rows <- match(ids, state$units$unit_id)
  state$units$cohesion[rows] <- change_cohesion(state$units$cohesion[rows], dp)
  note(state, case, paste(state$units$name[rows], collapse = ", "), " earn ", dp, " disorganization points") |>
    check_pasta(ids)
}

# 15.85, 15.86: the captured percentage is rounded up once for the losses of a side. `earlier` are the raw
# points that an earlier call took.
take_losses <- function(state, tables, points, rating, captured, captor, hex, chosen = NULL, earlier = 0) {
  left <- sum(points)
  hit <- NULL
  if (!is.null(chosen)) {
    chosen <- named_losses(state, chosen)
    took_part <- unlist(map(tables, \(t) t$unit_id[t$toe > 0 & (coalesce(t[[rating]], 0) > 0 | lent_rating(t) > 0)]))
    require_rule(all(names(chosen) %in% took_part), "15.83", "Only units that took part, or were pinned or withheld, absorb losses.")
  }
  for (i in seq_along(tables)) {
    share <- min(points[i], left)
    if (share <= 0 || nrow(tables[[i]]) == 0) next
    lent <- place_lent(tables[[i]], share, rating, chosen)
    part <- bind_rows(lent, place_losses(state, tables[[i]], share - sum(lent$lost * lent[[rating]]), rating, chosen))
    left <- left - sum(part$lost * part[[rating]])
    hit <- bind_rows(hit, part)
  }
  if (is.null(hit) || nrow(hit) == 0) return(state)
  prisoners <- captured_points(earlier + sum(points), captured) - captured_points(earlier, captured)
  for (i in seq_len(nrow(hit))) {
    own <- strength_in(state, hit$unit_id[i])
    owner <- unit_of(state, hit$unit_id[i])
    row <- which(own$model == hit$model[i])[1]
    lost <- min(hit$lost[i], own$toe[row])
    state <- lose_toe(state, owner$unit_id, if_else(seq_len(nrow(own)) == row, lost, 0))
    state <- note(state, "15.83", owner$name, " loses ", lost, " ", hit$model[i])
    taken <- min(lost, ceiling_safe(prisoners / hit[[rating]][i]))
    prisoners <- prisoners - taken * hit[[rating]][i]
    if (taken > 0) state <- capture(state, hex, captor, owner$nation, hit$model[i], hit$class[i], taken)
  }
  state
}

named_losses <- function(state, chosen) {
  set_names(as.numeric(chosen), map_int(names(chosen), \(u) find_unit(state, if (str_detect(u, "^\\d+$")) as.integer(u) else u)))
}

# 15.17: the points of a unit with a rating in parentheses count for the losses when the owner names it.
lent_points <- function(state, tables, chosen = NULL) {
  if (is.null(chosen)) return(0)
  ids <- as.integer(names(keep(named_losses(state, chosen), \(points) points > 0)))
  sum(map_dbl(tables, \(t) sum((t$toe * lent_rating(t))[t$unit_id %in% ids])))
}

lent_rating <- function(table) if ("lent" %in% names(table)) table$lent else rep(0, nrow(table))

# 15.17: units with a rating in parentheses beside combat units absorb losses when the owner names them, a quarter at most.
place_lent <- function(table, share, rating, chosen = NULL) {
  table <- table[table$unit_id %in% as.integer(names(chosen)) & lent_rating(table) > 0, ]
  if (nrow(table) == 0) return(mutate(table, lost = numeric()))
  table[[rating]] <- table$lent
  left <- share / 4
  lost <- numeric(nrow(table))
  for (i in seq_len(nrow(table))) {
    mine <- as.character(table$unit_id[i])
    lost[i] <- min(table$toe[i], chosen[[mine]], floor_safe(left / table$lent[i]))
    chosen[[mine]] <- chosen[[mine]] - lost[i]
    left <- left - lost[i] * table$lent[i]
  }
  filter(mutate(table, lost = .env$lost), .data$lost > 0)
}

place_losses <- function(state, table, share, rating, chosen = NULL) {
  first <- table[0, ]
  for (id in names(chosen)) {
    rows <- filter(table, .data$unit_id == as.integer(id))
    allowed <- chosen[[id]]
    for (i in seq_len(nrow(rows))) {
      rows$toe[i] <- min(rows$toe[i], allowed)
      allowed <- allowed - rows$toe[i]
    }
    first <- bind_rows(first, rows)
  }
  placed <- remove_losses(first, share, rating) |> filter(.data$lost > 0)
  left <- share - sum(placed$lost * placed[[rating]])
  if (left <= 0) return(placed)
  taken <- placed$lost[match(paste(table$unit_id, table$model), paste(placed$unit_id, placed$model))]
  rest <- mutate(table, toe = .data$toe - coalesce(.env$taken, 0))
  staff <- rest$unit_id %in% state$units$unit_id[state$units$headquarters]
  bind_rows(placed, remove_losses(rest[order(staff), ], left, rating) |> filter(.data$lost > 0))
}

capture <- function(state, hex, captor, nation, model, class, toe) {
  if (class %in% c("infantry", "engineer", "construction", "headquarters")) {
    state$prisoners <- bind_rows(state$prisoners, tibble(hex = hex, side = captor, nation = nation, points = toe, guards = 0)) |>
      join_prisoners()
    return(set_mark(state, hex, "prisoners taken", 1, "segment") |> note("15.86", toe, " prisoner points taken"))
  }
  state <- drop_vehicles(state, hex, nation, model, "captured", toe, captor)
  note(state, "15.86", toe, " ", model, " captured")
}

force_retreat <- function(state, ids, hex, hexes, path = NULL, from = hex) {
  named <- !is.null(path)
  if (is.null(path)) {
    path <- find_retreat(state, ids, hex, hexes, from)
    reached <- if (length(path) == 0) 0 else min(hex_distance(c(hex, from), tail(path, 1)))
    if (reached < hexes && length(retreat_parts(state, ids)) > 1) return(retreat_in_parts(state, ids, hex, hexes, NULL, from))
  }
  if (length(path) == 0) return(list(state = note(state, "15.82", "the defenders of ", hex, " stand"), short = hexes))
  path <- if (path[1] == hex) hex_id(path) else c(hex, hex_id(path))
  if (named) {
    # 9.35: stacking limits hold in a forced retreat; a hex without room is not entered and counts as short.
    load <- stack_points(state, hex, units = ids)
    whole <- path
    if (!stack_ok(state, tail(path, 1), load) && length(retreat_parts(state, ids)) > 1) return(retreat_in_parts(state, ids, hex, hexes, path, from))
    while (length(path) > 1 && !stack_ok(state, tail(path, 1), load)) path <- head(path, -1)
    if (length(path) < length(whole)) state <- note(state, "9.35", "no room in ", whole[length(path) + 1], " for the units retreating from ", hex)
    if (length(path) == 1) return(list(state = note(state, "15.82", "the defenders of ", hex, " stand"), short = hexes))
  }
  city <- state$map$hexes$place[match(path, state$map$hexes$hex)] %in% "major city"
  gone <- min(hex_distance(c(hex, from), tail(path, 1)))
  short <- if (city[1] || tail(city, 1)) 0 else max(0, hexes - gone)
  for (id in ids) {
    unit <- unit_of(state, id)
    cost <- path_cost(state$map, path, step_movers(state, id), state$weather, minefields_for(state, unit$side))
    if (!all(cost$allowed)) next
    state <- spend_cp(state, id, sum(cost$cp))
    state <- set_units(state, id, hex = tail(path, 1), bp = unit$bp + sum(cost$breakdown)) |> note_storm(id, path, cost)
    state <- carry_cargo(state, id, tail(path, 1))
  }
  if (!any(state$units$active & state$units$hex == hex & state$units$side == unit$side)) state <- set_mark(state, hex, "vacated", 1, "stage")
  state <- release_unguarded(state) |>
    check_pasta(ids)
  list(state = note(state, "15.82", "the defenders of ", hex, " retreat to ", tail(path, 1)), short = short)
}

# 9.35: a stack that does not fit where it retreats to may split. Each formation goes with what is
# attached to it, the largest first; a part without room stands, and the hexes it is short count for
# its share of the raw points.
retreat_parts <- function(state, ids) {
  over <- state$units$attached_to[match(ids, state$units$unit_id)]
  tops <- ids[!over %in% ids]
  parts <- map(tops, \(id) intersect(with_attached(state, id), ids))
  hex <- state$units$hex[match(ids[1], state$units$unit_id)]
  parts[order(-map_dbl(parts, \(part) stack_points(state, hex, units = part)))]
}

retreat_in_parts <- function(state, ids, hex, hexes, path, from) {
  own <- strength_in(state, ids)
  raw <- own$toe * coalesce(own$close_assault_defense, 0)
  short <- 0
  for (part in retreat_parts(state, ids)) {
    moved <- force_retreat(state, part, hex, hexes, path, from)
    state <- moved$state
    share <- if (sum(raw) > 0) sum(raw[own$unit_id %in% part]) / sum(raw) else length(part) / length(ids)
    short <- short + moved$short * share
  }
  list(state = state, short = short)
}

find_retreat <- function(state, ids, hex, hexes, from = hex) {
  side <- unit_of(state, ids[1])$side
  foes <- unique(filter(state$units, .data$active, .data$side != .env$side)$hex)
  mover <- if (all(map_chr(ids, \(id) unit_mover(state, id)) == "foot")) unique(unlist(map(ids, \(id) step_movers(state, id)))) else "motorized"
  closed <- c(foes, enemy_controlled(state, side))
  load <- stack_points(state, hex, side, units = ids)
  held <- setdiff(unique(filter(state$units, .data$active, .data$side == .env$side, on_map(.data$hex))$hex), hex)
  full <- held[!map_lgl(held, \(h) stack_ok(state, h, load))]
  # 9.35: a hex that is empty of the side's units still holds no more than its limit.
  full <- union(full, setdiff(state$map$hexes$hex[which(stacking_limit(state$map$hexes$terrain) < load)], hex))
  found <- reachable_hexes(state$map, hex, 30, c(closed, full), mover = mover, weather = state$weather)
  found$distance <- reduce(map(c(hex, from), \(at) hex_distance(found$hex, rep(at, nrow(found)))), pmin)
  found <- filter(found, .data$distance >= 1, !.data$hex %in% .env$full)
  if (nrow(found) == 0) return(character())
  cities <- filter(state$map$hexes, .data$place %in% "major city")$hex
  goals <- c(filter(state$supplies, .data$side == .env$side, .data$kind == "dump")$hex, cities)
  goals <- goals[on_map(goals)]
  far <- min(hexes, max(found$distance))
  best <- found |>
    filter(.data$distance == .env$far | .data$distance < .env$far & .data$hex %in% .env$cities) |>
    mutate(goal = map_dbl(.data$hex, \(h) if (length(.env$goals) == 0) 0 else min(hex_distance(rep(h, length(.env$goals)), .env$goals)))) |>
    arrange(.data$goal, .data$cp)
  cheapest_path(state$map, hex, best$hex[1], avoid = c(closed, full), mover = mover, weather = state$weather)
}

#' Surrender in a game
#'
#' `surrender_units()` takes units out of a game by surrender (17.5): infantry
#' points become prisoners, tanks and guns are captured (17.51, 28.11) and the
#' units are no longer active. A construction unit that takes no replacement points comes
#' back as a reinforcement in the sixth operations stage after (chart 20.3, key f). `destroy_first` lets the owner destroy materiel with a die for tanks
#' and guns and one for trucks (17.56); truck convoys, which move only in their own
#' phase, cannot be destroyed (17.55). The captor gets the load of the trucks: a third
#' of the ammunition, half of the stores and all the fuel (50.16, 51.16). See [voluntary_surrender()] for the
#' conditions of a surrender that the owner chooses.
#'
#' @param state A game.
#' @param units Unit numbers or names.
#' @param captor Side that takes them.
#' @param destroy_first Two dice, or `NULL`.
#'
#' @returns A game.
#' @family raiders and prisoners
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian"))
#' surrender_units(game, "Foot", "commonwealth")$prisoners
surrender_units <- function(state, units, captor = "commonwealth", destroy_first = NULL) {
  local_rulings(state)
  on_foot <- c("infantry", "engineer", "construction", "headquarters")
  wrecked <- c(arms = 0, trucks = 0)
  if (!is.null(destroy_first)) {
    ids <- map_int(units, \(unit) unit_of(state, unit)$unit_id)
    arms <- filter(strength_in(state, ids), .data$toe > 0, !.data$class %in% .env$on_foot)
    lorries <- filter(state$units, .data$unit_id %in% .env$ids, .data$category != "truck")
    wrecked[["arms"]] <- destroy_materiel(sum(arms$toe), "tank or gun", destroy_first[1])
    wrecked[["trucks"]] <- destroy_materiel(sum(lorries$light, lorries$medium, lorries$heavy), "truck", destroy_first[2])
  }
  for (unit in units) {
    me <- unit_of(state, unit)
    table <- strength_in(state, me$unit_id) |> filter(.data$toe > 0)
    if (me$category == "headquarters" && nrow(table) == 0) state <- capture(state, me$hex, captor, me$nation, me$name, "headquarters", 1)
    for (i in seq_len(nrow(table))) {
      foot <- table$class[i] %in% on_foot
      toe <- table$toe[i]
      if (!foot) {
        gone <- min(toe, wrecked[["arms"]])
        wrecked[["arms"]] <- wrecked[["arms"]] - gone
        toe <- toe - gone
      }
      if (toe > 0) state <- capture(state, me$hex, captor, me$nation, table$model[i], table$class[i], toe)
    }
    spoilt <- list(all = me$light + me$medium + me$heavy, left = 0)
    for (type in c("light", "medium", "heavy")) {
      points <- me[[type]]
      if (me$category != "truck") {
        gone <- min(points, wrecked[["trucks"]])
        wrecked[["trucks"]] <- wrecked[["trucks"]] - gone
        points <- points - gone
      }
      state <- drop_vehicles(state, me$hex, me$nation, paste(type, "truck"), "captured", points, captor)
      spoilt$left <- spoilt$left + points
    }
    state$strength$toe[state$strength$unit_id == me$unit_id] <- 0
    kept <- if (!is.null(destroy_first) && me$category != "truck" && spoilt$all > 0) spoilt$left / spoilt$all else 1
    state <- surrender_cargo(state, me$unit_id, captor, kept) |> leave_play(me$unit_id) |> await_return(me$unit_id)
    if (me$headquarters || me$engineering || is_small_unit(me)) state <- set_mark(state, me$unit_id, "eliminated", 1, "game")
    state <- note(state, "17.5", me$name, " surrenders")
  }
  state
}

#' @rdname set_position
#' @export
duty_to_attack <- function(state) {
  local_rulings(state)
  side <- phasing_side(state)
  if (is.na(side)) return(character())
  mine <- filter(state$units, .data$active, .data$side == .env$side, !.data$pinned,
                 !.data$category %in% c(non_combat, "artillery", "anti-tank", "anti-air"))
  foes <- unique(combat_units(state, other_side(side))$hex)
  keep(foes, \(foe) any(mine$hex %in% zone_alone(state, foe, side)))
}

#' @rdname set_position
#' @export
unmet_duty <- function(state) {
  local_rulings(state)
  side <- phasing_side(state)
  keep(duty_to_attack(state), \(hex) {
    if (paste("duty", hex) %in% state$done) return(FALSE)
    points <- sum(as.numeric(str_match(state$done, paste0("^held ", hex, " (.+)$"))[, 2]), na.rm = TRUE)
    foes <- filter(combat_units(state, other_side(side), hex), !.data$headquarters)
    size <- if_else(shells_among(state, foes), shell_points(foes$stacking), foes$stacking)
    !(points > 0 && (ruling("F143") == "B" || holds_off(points, size, foes$category)))
  })
}

#' @param paths Retreat paths by unit name, a named list; units left out take the
#'   first legal path.
#' @rdname set_position
#' @export
settle_duty <- function(state, paths = list()) {
  local_rulings(state)
  side <- phasing_side(state)
  for (hex in unmet_duty(state)) {
    zone <- zone_alone(state, hex, side)
    owing <- filter(state$units, .data$active, .data$side == .env$side, .data$hex %in% .env$zone, must_attack(.data$category, .data$pinned))
    if (nrow(owing) == 0) next
    state <- note(state, "10.31", "the enemy in ", hex, " was not attacked")
    ground <- hex_terrain(state$map, hex)
    for (i in seq_len(nrow(owing))) {
      if (!state$units$active[match(owing$unit_id[i], state$units$unit_id)] || unit_of(state, owing$unit_id[i])$hex != owing$hex[i]) next
      # 19.12, 19.13: the counter of the parent stands for what is attached to it, and an attached unit shares its hex.
      # The formation owes the retreat as one; 10.32 lets off only what is nothing but guns or non-combat units.
      me <- unit_of(state, formation_of(state, owing$unit_id[i]))
      mine <- owing[owing$unit_id %in% with_attached(state, me$unit_id), ]
      barred <- all(map_lgl(seq_len(nrow(mine)), \(j) {
        motorized <- unit_mover(state, mine$unit_id[j]) != "foot" && !mine$category[j] %in% "infantry"
        hexes_adjacent(mine$hex[j], hex) && assault_barred(ground, hexside(state$map, mine$hex[j], hex)$feature, motorized, hex_terrain(state$map, mine$hex[j]))
      }))
      path <- paths[[me$name]] %||% paths[[owing$name[i]]]
      state <- if (!is.null(path)) fall_back(state, me$unit_id, path, barred) else default_fall_back(state, me, barred)
    }
  }
  state
}

# The highest parent in the hex that the unit is attached to, or the unit itself.
formation_of <- function(state, id) {
  repeat {
    over <- state$units$attached_to[match(id, state$units$unit_id)]
    row <- match(over, state$units$unit_id)
    if (is.na(over) || is.na(row) || !state$units$active[row] || state$units$hex[row] != state$units$hex[match(id, state$units$unit_id)]) return(id)
    id <- over
  }
}

# 10.36#3 gives surrender to a unit that would have to enter an enemy zone of control. A unit that has a way out and
# cannot use it for want of fuel, water, stores or cohesion (49.16, 52.51, 52.52, 52.6, 51.23, 8.17) is not that unit,
# and no case says what becomes of it: it stays, and the retreat it owes is logged.
default_fall_back <- function(state, me, barred = FALSE) {
  hexes <- switch(ruling("F13"), A = 1, B = 3, C = if (barred) 1 else 3)
  closed <- c(enemy_controlled(state, me$side), filter(state$units, .data$active, .data$side != me$side)$hex)
  routes <- list(me$hex)
  for (step in seq_len(hexes)) {
    routes <- map(routes, \(route) {
      nearby <- hex_neighbours(tail(route, 1))
      nearby <- nearby[nearby %in% state$map$hexes$hex & !nearby %in% closed]
      map(nearby[map_lgl(nearby, \(h) hex_distance(me$hex, h) == step)], \(h) c(route, h))
    }) |> unlist(recursive = FALSE)
  }
  refused <- list()
  for (route in routes) {
    moved <- tryCatch(fall_back(state, me$unit_id, route[-1], barred), rule_violation = \(e) e)
    if (!inherits(moved, "rule_violation")) return(moved)
    refused <- c(refused, list(moved))
  }
  means <- keep(refused, \(e) str_detect(e$case %||% "", "^(49|51|52)\\.|^8\\.17$|^9\\.35$"))
  if (length(means) == 0) return(fall_back(state, me$unit_id, NULL, barred))
  note(state, "10.36", me$name, " owes a retreat of ", hexes, if (hexes == 1) " hex" else " hexes", " and cannot make it: ",
       str_remove(conditionMessage(means[[1]]), "\\s+$"), " It stays in ", me$hex, "; no case gives a consequence")
}

#' @rdname set_position
#' @export
end_combat <- function(state) {
  local_rulings(state)
  state <- resolve_anti_armor(state)
  rows <- state$combat
  for (i in seq_len(nrow(rows))) {
    row <- rows[i, ]
    if (!state$units$active[match(row$unit_id, state$units$unit_id)]) next
    cost <- fight_cost(row)
    if (cost > 0) {
      state <- spend_cp(state, row$unit_id, cost) |> check_pasta(row$unit_id)
      if (row$barraged && !row$assault && !row$probe && !row$barrages) state <- add_count(state, row$unit_id, "barraged cp", cost, "stage")
      # 52.42: capability points spent in combat make the water of vehicles and trucks due as movement does.
      if (state$options$logistics) state <- charge_vehicle_water(state, row$unit_id)
    }
  }
  if (nrow(rows) > 0) state <- note(state, "11.2", nrow(rows), " units pay for combat")
  state$combat <- new_combat()
  state$done <- character()
  state$marks <- filter(state$marks, !str_starts(.data$mark, "combat "))
  set_units(state, state$units$unit_id, pinned = FALSE, retreated = FALSE, back = FALSE)
}
