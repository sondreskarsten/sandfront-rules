#' Combat in a game
#'
#' These actions resolve combat between units of a game. They work out points,
#' terrain, size, morale and other shifts from the map and the units, roll the dice
#' unless you give the rolls, take losses, and record who took part.
#'
#' `set_position()` puts a unit with guns forward or back as a whole (12.1, 12.11);
#' the position stands once combat has begun (12.12). `fire_barrage()` fires at one
#' enemy unit (12.0, 12.23). Forward artillery may combine its fire (12.13), Italian
#' artillery only within its hex (12.14), and may split its strength points over
#' targets (12.15); artillery that is back does neither (12.16). Any adjacent target
#' may be fired at whatever the terrain (12.31, 12.35), once from each hex (12.32).
#' Pins count at once, but strength and truck points are taken off only when all
#' barrages are over (12.0, 12.45): `resolve_barrages()` does that, and the later
#' combat actions call it. `fire_anti_armor()` fires at the armor in a hex, for either
#' side (14.0, 14.11, 14.12): units that are withheld, pinned or back are not hit
#' (14.13, 14.21, 14.44), a hex is fired on once (14.22), ammunition goes as it is
#' spent (14.24), terrain shifts the column (14.25, 14.31) and a strength point that
#' fired does not assault (14.26); half of the points come free for the assault if
#' the hex proves to hold no armor (14.23). A rating in parentheses fires only where
#' no plain rating does (addendum 14.15). `close_assault()` assaults a hex (15.0,
#' 15.22), with the defender's retreat. Units with a rating add it (15.11, 15.14);
#' pinned units, units that retreated into the hex and points held back add nothing
#' but count for the losses (15.12, 15.16); guns that are back are touched only by
#' an overrun (12.17, 15.13). Attackers from several hexes join in one assault
#' (15.24). A side that commits nothing is treated by 15.29. Strengths are those
#' left after anti-armor fire (11.0). Morale is that of the largest units (15.63,
#' 15.64, 17.27), a battalion or brigade with its parent using the parent's (17.1).
#' Units with ratings in parentheses that defend alone come under 15.18. Engaged
#' units are marked (15.81) and a unit at cohesion -17 or out of ammunition
#' surrenders (15.88). `duty_to_attack()` lists the hexes the phasing side must
#' attack (10.31). `end_combat()` charges the capability points of 11.2 to every unit
#' of a hex that took part (11.24 to 11.26) and lifts pins; [advance()] calls it after
#' the close assault step.
#'
#' Losses are taken from the first rows of the strength tables that can absorb them.
#' Destroyed tanks are left as markers after anti-armor fire (14.46).
#'
#' @param state A game.
#' @param unit A unit number or name.
#' @param position `"forward"` or `"back"`.
#' @param firing,attackers Unit numbers or names.
#' @param target Unit number or name.
#' @param hex Hex fired on or assaulted.
#' @param toe Strength points used by each unit; all available ones if left out.
#' @param roll,truck_roll,attacker_roll,defender_roll Two dice, 11 to 66.
#' @param morale_rolls Two dice for the attacker's and the defender's morale.
#' @param capture_rolls Dice for the attacker's and the defender's captured share.
#' @param defender_toe Strength points each defending unit commits, by unit in the
#'   order of the hex.
#' @param retreat_path Path of a forced retreat, `NULL` for the cheapest one, or
#'   `character()` to stand and take the extra losses.
#'
#' @returns A game; `duty_to_attack()` a character vector.
#' @family combat
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("Tanks", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 8), basic_morale = 1) |>
#'   add_custom_unit("Guns", "Commonwealth", "C2003", strength_of("25-pounder Gun", 6)) |>
#'   add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian"))
#' fought <- game |>
#'   fire_barrage("Guns", "Foot", roll = 65) |>
#'   close_assault("Tanks", "C2004", attacker_roll = 44, defender_roll = 33, morale_rolls = c(33, 33))
#' game_log(fought)
set_position <- function(state, unit, position = c("forward", "back")) {
  local_rulings(state)
  position <- match.arg(position)
  me <- unit_of(state, unit)
  require_step(state, "position")
  require_rule(has_guns(state, me), "12.11", paste(me$name, "has no guns to place."))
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
  named <- state$units[match(ids, state$units$unit_id), ]
  mates <- state$units$unit_id[state$units$active & state$units$side %in% named$side & state$units$hex %in% named$hex]
  for (id in if (spread) union(ids, mates) else ids) {
    row <- match(id, state$combat$unit_id)
    if (is.na(row)) {
      state$combat <- bind_rows(state$combat, tibble(unit_id = id, phasing = phasing, assault = FALSE, probe = FALSE, barrages = FALSE,
                                                     barraged = FALSE, differential = 99, fired = 0))
      row <- nrow(state$combat)
    }
    for (column in names(marks)) {
      state$combat[[column]][row] <- if (is.logical(marks[[column]])) state$combat[[column]][row] || marks[[column]] else marks[[column]]
    }
    if (!is.null(fired) && id %in% ids) state$combat$fired[row] <- state$combat$fired[row] + fired
  }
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
  built <- filter(state$works, .data$hex == .env$hex, .data$kind == "fortification")
  if (nrow(built) > 0) return(max(built$level))
  place <- state$map$hexes[match(hex, state$map$hexes$hex), ]
  if (!place$place %in% "major city") return(0)
  if (place$name %in% c("Cairo", "Alexandria")) 3 else 2
}

is_phasing <- function(state, side) {
  now <- phasing_side(state)
  if (is.na(now)) TRUE else side == now
}

spend_ammunition <- function(state, unit, amount, action = "assault") {
  if (!state$options$logistics) return(spend_abstract_ammunition(state, unit$unit_id, action))
  if (amount <= 0) return(state)
  take_supplies(state, unit$hex, unit$side, ammunition = amount, holder = unit$unit_id, case = "50.15")
}

heavy_infantry <- function(state, id) {
  unit <- unit_of(state, id)
  unit$category == "infantry" && str_detect(paste(unit$name), "(?i)machine ?gun|\\bMG\\b|heavy weapons")
}

barrage_target <- function(state, unit) {
  if (unit$category %in% c("truck", "sgsu", "replacement")) return(FALSE)
  if (!unit$headquarters) return(TRUE)
  table <- filter(strength_in(state, unit$unit_id), .data$toe > 0)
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
  used <- pmap(list(guns$unit_id, toe %||% rep(Inf, nrow(guns)), fired), \(id, limit, skip) use_toe(strength_in(state, id), "barrage", limit, skip))
  raw <- sum(map_dbl(used, \(t) raw_points(t, "barrage")))
  require_rule(raw > 0, "12.0", "These units have no barrage points left.")
  list(used = used, raw = raw, fired = fired)
}

spend_barrage <- function(state, guns, load) {
  for (i in seq_len(nrow(guns))) {
    points <- sum(load$used[[i]]$toe)
    state <- spend_ammunition(state, guns[i, ], ammunition_use(points, "barrage"), "barrage")
    state <- set_mark(state, guns$unit_id[i], "combat barrage toe", load$fired[i] + points, "stage")
  }
  join_combat(state, guns$unit_id, is_phasing(state, guns$side[1]), barrages = TRUE)
}

add_mark <- function(state, subject, mark, value) set_mark(state, subject, mark, get_mark(state, subject, mark) + value, "stage")

#' @rdname set_position
#' @export
fire_barrage <- function(state, firing, target, toe = NULL, roll = roll_d66(), truck_roll = roll_d66()) {
  local_rulings(state)
  require_step(state, "barrage")
  guns <- units_of(state, firing)
  mark <- unit_of(state, target)
  require_rule(all(map_lgl(guns$hex, \(h) hexes_adjacent(h, mark$hex))), "12.31", "Artillery fires at adjacent hexes.")
  require_rule(all(guns$side != mark$side), "12.31", "The target is a friendly unit.")
  require_rule(all(get_mark(state, guns$unit_id, "fired at ships") == 0), "30.35", "Guns that fired at ships do not barrage this stage.")
  require_rule(barrage_target(state, mark), "12.22", paste(mark$name, "is no target for a barrage."))
  shots <- paste("barrage", guns$hex, mark$unit_id)
  require_rule(!any(shots %in% state$done), "12.32", paste(mark$name, "has been barraged from that hex."))
  load <- barrage_load(state, guns, toe)
  state <- spend_barrage(state, guns, load)
  points <- actual_points(load$raw)
  ground <- hex_terrain(state$map, mark$hex)
  fort <- fort_level(state, mark$hex)
  class <- target_class(strength_in(state, mark$unit_id), mark$category)[1]
  parent <- filter(state$units, .data$active, .data$unit_id %in% mark$attached_to, .data$hex == mark$hex)
  own_trucks <- mark$light + mark$medium + mark$heavy
  holder <- if (own_trucks > 0) mark$unit_id else if (nrow(parent) == 1 && parent$light + parent$medium + parent$heavy > 0) parent$unit_id else NA
  hit <- barrage(points, class, barrage_shift(ground, fort, class), roll, if (!is.na(holder)) truck_roll, fort >= 3)
  state$done <- c(state$done, shots)
  state <- join_combat(state, mark$unit_id, is_phasing(state, mark$side), barraged = TRUE)
  state <- set_mark(state, mark$hex, "bombarded", 1, "stage")
  state <- note(state, "12.6", points, " points on ", mark$name, ", roll ", roll, ": ", if (hit$pinned) "pinned, " else "", hit$toe_loss, " points lost")
  if (hit$pinned) state <- set_units(state, mark$unit_id, pinned = TRUE)
  if (hit$toe_loss > 0) state <- add_mark(state, mark$unit_id, "combat barrage loss", hit$toe_loss)
  if (hit$truck_loss > 0) state <- add_mark(state, holder, "combat truck loss", hit$truck_loss)
  if (hit$toe_loss > 0 && class == "infantry" && own_trucks > 0) state <- add_mark(state, mark$unit_id, "combat truck loss", hit$toe_loss)
  state
}

#' @rdname set_position
#' @export
resolve_barrages <- function(state) {
  local_rulings(state)
  kinds <- c("combat barrage loss", "combat truck loss")
  due <- filter(state$marks, .data$mark %in% kinds, .data$value > 0)
  state$marks <- filter(state$marks, !.data$mark %in% kinds)
  for (i in seq_len(nrow(due))) {
    me <- unit_of(state, as.integer(due$subject[i]))
    if (!me$active) next
    if (due$mark[i] == "combat truck loss") {
      state <- lose_trucks(state, me$unit_id, due$value[i])
    } else {
      state <- lose_points(state, me$unit_id, due$value[i]) |>
        note("12.45", me$name, " loses ", due$value[i], " strength points to barrage")
    }
  }
  state
}

combat_ids <- function(state, hex) filter(state$units, .data$active, .data$hex == .env$hex, !.data$category %in% c("truck", "sgsu"))$unit_id

use_toe <- function(table, rating, limit = Inf, skip = 0, spent_on = rating) {
  free <- table$toe
  for (i in order(!(coalesce(table[[spent_on]], 0) > 0))) {
    gone <- min(skip, free[i])
    free[i] <- free[i] - gone
    skip <- skip - gone
  }
  for (i in seq_len(nrow(table))) {
    able <- coalesce(table[[rating]][i], 0) > 0
    table$toe[i] <- if (able) min(free[i], limit) else 0
    limit <- limit - table$toe[i]
  }
  table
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

lose_trucks <- function(state, id, points) {
  types <- c("light", "medium", "heavy")
  row <- match(id, state$units$unit_id)
  for (i in seq_len(points)) {
    held <- unlist(state$units[row, types])
    if (sum(held) == 0) break
    type <- types[which.max(held)]
    state$units[[type]][row] <- state$units[[type]][row] - 1
  }
  note(state, "12.46", state$units$name[row], " loses ", points, " truck points")
}

armor_rows <- function(state, units) {
  trucked <- units$unit_id[units$light + units$medium + units$heavy > 0]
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
  guns <- units_of(state, firing)
  side <- guns$side[1]
  phasing <- is_phasing(state, side)
  require_rule(all(map_lgl(guns$hex, \(h) hexes_adjacent(h, hex))), "14.12", "Anti-armor fire goes at an adjacent hex.")
  require_rule(!any(is_back(guns)), "14.13", "Units that are back do not fire.")
  require_rule(!any(guns$pinned), "12.44", "Pinned units do not fire.")
  require_rule(!any(guns$retreated), "14.12", "Units that retreated before assault into the hex do not fire.")
  require_rule(!any(is_withheld(state, guns$unit_id)), "14.11", "Units withheld from combat do not fire.")
  shot <- paste("anti-armor", side, hex)
  require_rule(!shot %in% state$done, "14.22", paste("Hex", hex, "has been fired on."))
  foes <- filter(state$units, .data$active, .data$hex == .env$hex, .data$side != .env$side)
  require_rule(nrow(foes) > 0, "14.12", paste("There is no enemy in", hex))
  spent <- map_dbl(guns$unit_id, \(id) fired_toe(state, id))
  used <- pmap(list(guns$unit_id, toe %||% rep(Inf, nrow(guns)), spent), \(id, limit, skip) use_toe(strength_in(state, id), "anti_armor", limit, skip))
  rated <- list_rbind(used) |> filter(.data$toe > 0)
  alone <- !any(!rated$anti_armor_paren %in% TRUE)
  raw <- sum(map_dbl(used, \(t) raw_points(t, "anti_armor", alone)))
  require_rule(raw > 0, "14.11", "These units have no anti-armor points left.")
  for (i in seq_len(nrow(guns))) state <- spend_ammunition(state, guns[i, ], ammunition_use(sum(used[[i]]$toe), "anti-armor"), "anti-armor")
  sides <- map(unique(guns$hex), \(h) hexside(state$map, h, hex)$feature) |> unlist() |> as.character()
  for (h in unique(guns$hex)) {
    require_rule(!anti_armor_barred(hexside(state$map, h, hex)$feature, route_between(state$map, h, hex)), "14.34", "The hexside rules out anti-armor fire.")
  }
  shift <- anti_armor_shift(hex_terrain(state$map, hex), fort_level(state, hex), sides, mine_at(state, hex, other_side(side)))
  damage <- anti_armor_fire(raw, shift, phasing, roll)
  state$done <- c(state$done, shot)
  armor_present <- nrow(armor_rows(state, foes)) > 0 || any(foes$category == "dummy tank")
  for (i in seq_len(nrow(guns))) {
    points <- sum(used[[i]]$toe)
    state <- join_combat(state, guns$unit_id[i], phasing, fired = points - reassign_anti_armor(points, armor_present), spread = FALSE)
  }
  state <- join_combat(state, guns$unit_id, phasing, assault = TRUE)
  if (phasing) state <- join_combat(state, foes$unit_id, FALSE, barraged = TRUE)
  state <- note(state, "14.6", raw, " raw points on ", hex, ", roll ", roll, ": ", damage, " damage")
  if (!armor_present) state <- note(state, "14.23", hex, " holds no armor; half of the points that fired may assault")
  open <- foes[!(is_withheld(state, foes$unit_id) | foes$pinned | is_back(foes)), ]
  table <- armor_rows(state, open)
  halftracks <- nrow(table) > 0 && all(table$class == "infantry")
  hit <- absorb_damage(table, damage, halftracks) |> filter(.data$lost > 0)
  for (i in seq_len(nrow(hit))) {
    owner <- unit_of(state, hit$unit_id[i])
    own <- strength_in(state, owner$unit_id)
    state <- lose_toe(state, owner$unit_id, if_else(own$model == hit$model[i], hit$lost[i], 0))
    if (is_tank(hit$class[i])) state <- drop_vehicles(state, hex, owner$nation, hit$model[i], "destroyed", hit$lost[i])
    if (hit$class[i] == "infantry") state <- lose_trucks(state, owner$unit_id, hit$lost[i])
    row <- match(owner$unit_id, state$combat$unit_id)
    if (!is.na(row)) state$combat$fired[row] <- max(0, state$combat$fired[row] - hit$lost[i])
    state <- note(state, "14.43", owner$name, " loses ", hit$lost[i], " ", hit$model[i])
  }
  state
}

mine_at <- function(state, hex, side) {
  field <- filter(state$works, .data$hex == .env$hex, .data$kind == "minefield")
  if (nrow(field) == 0) "none" else if (field$side[1] == side) "friendly" else "enemy"
}

group_size <- function(state, ids) {
  tops <- filter(state$units, .data$unit_id %in% ids, is.na(.data$attached_to) | !.data$attached_to %in% ids)
  size <- map_chr(tops$unit_id, \(id) {
    unit <- unit_of(state, id)
    whole <- !unit$headquarters || length(with_attached(state, id)) > 1
    size <- if (whole) unit_size(unit$stacking) else "company"
    effective_size(size, is_shell(size, unit_share(state, id), unit$category))
  })
  points <- size_points(size)
  list(size = size[which.max(points)], largest = tops$unit_id[points == max(points)])
}

unit_morale <- function(state, id) {
  unit <- unit_of(state, id)
  parent <- filter(state$units, .data$active, .data$unit_id %in% unit$attached_to, .data$unit_id %in% unit$assigned_to)
  if (nrow(parent) == 1 && unit$stacking < 5) parent$morale else unit$morale
}

group_morale <- function(state, ids, roll, role, own, enemy, own_defence = own, enemy_attack = enemy) {
  largest <- filter(state$units, .data$unit_id %in% group_size(state, ids)$largest)
  rommel <- any(state$units$name == "Rommel" & state$units$active & state$units$hex %in% largest$hex) && all(largest$side == "axis")
  morale <- map_dbl(largest$unit_id, \(id) unit_morale(state, id))
  morale_check(round_half_up(mean(morale)), group_cohesion(largest$cohesion), roll, rommel, role, own, enemy, own_defence, enemy_attack)
}

toe_in <- function(state, ids) sum(strength_in(state, ids)$toe)

plain_only <- function(table, rating, alone) {
  if (!alone && nrow(table) > 0) table[[rating]][table[[paste0(rating, "_paren")]] %in% TRUE] <- 0
  table
}

#' @rdname set_position
#' @export
close_assault <- function(state, attackers, hex, toe = NULL, defender_toe = NULL, attacker_roll = roll_d66(), defender_roll = roll_d66(),
                          morale_rolls = roll_d66(2), capture_rolls = roll_d6(2), retreat_path = NULL) {
  local_rulings(state)
  require_step(state, "assault")
  state <- resolve_barrages(state)
  hex <- hex_id(hex)
  units <- units_of(state, attackers)
  side <- units$side[1]
  require_rule(all(map_lgl(units$hex, \(h) hexes_adjacent(h, hex))), "15.21", "Units assault an adjacent hex.")
  require_rule(!any(units$pinned), "12.44", "Pinned units do not assault.")
  for (i in which(units$air_pinned)) require_rule(bombed_unit(state, units[i, ])$may_attack, "41.91", paste(units$name[i], "is pinned from the air."))
  require_rule(all(units$reserve < 1), "18.0", "Units in reserve do not assault.")
  require_rule(all(get_mark(state, units$unit_id, "air landed") == 0), "42.34", "Units landed from the air only defend this stage.")
  require_rule(!any(is_withheld(state, units$unit_id)), "14.21", "Units withheld from combat do not assault.")
  require_rule(!any(is_back(units)), "12.16", "Units that are back do not assault.")
  require_rule(!paste("assault", hex) %in% state$done, "15.23", paste("Hex", hex, "has been assaulted."))
  if (state$options$strict) require_rule(side %in% phasing_side(state), "15.0", "Only the phasing side assaults.")
  ground <- hex_terrain(state$map, hex)
  fort <- fort_level(state, hex)
  from <- unique(units$hex)
  sides <- map(from, \(h) hexside(state$map, h, hex)$feature) |> unlist() |> as.character()
  for (i in seq_len(nrow(units))) {
    motorized <- unit_mover(state, units$unit_id[i]) != "foot" && !units$category[i] %in% "infantry"
    require_rule(!assault_barred(ground, hexside(state$map, units$hex[i], hex)$feature, motorized), "15.34", paste(units$name[i], "cannot assault that hex."))
  }
  defenders <- filter(state$units, .data$active, .data$hex == .env$hex, .data$side != .env$side)
  require_rule(nrow(defenders) > 0, "15.21", paste("There is no enemy in", hex))
  fighting <- filter(defenders, !.data$category %in% c("truck", "sgsu"))
  if (nrow(fighting) == 0) {
    state <- note(state, "17.5", "nothing in ", hex, " can fight")
    return(surrender_units(state, defenders$unit_id, side))
  }

  if (state$options$logistics && stock(state, hex, defenders$side[1])$ammunition <= 0) {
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

  spent <- map_dbl(units$unit_id, \(id) fired_toe(state, id))
  attack <- pmap(list(units$unit_id, toe %||% rep(Inf, nrow(units)), spent), \(id, limit, skip) {
    use_toe(strength_in(state, id), "close_assault_attack", limit, skip, "anti_armor")
  }) |> list_rbind()
  if (sum(attack$toe) == 0) return(note(state, "15.29", "the attacker commits nothing against ", hex, "; there is no assault"))
  mine <- strength_in(state, units$unit_id)
  available <- sum(mine$toe[coalesce(mine$close_assault_attack, 0) > 0])
  probe <- is_probe(sum(attack$toe) + sum(spent), available)
  alone_a <- !any(coalesce(attack$close_assault_attack, 0) > 0 & attack$toe > 0 & !attack$close_assault_attack_paren %in% TRUE)
  raw_a <- raw_points(attack, "close_assault_attack", alone_a)

  held <- is_withheld(state, fighting$unit_id) | is_back(fighting)
  active <- fighting[!held & !fighting$pinned & !fighting$air_pinned & !fighting$retreated, ]
  commit <- defender_toe %||% rep(Inf, nrow(fighting))
  commit <- commit[match(active$unit_id, fighting$unit_id)]
  if (!is.null(defender_toe) && nrow(active) > 0 && all(commit == 0)) {
    state$done <- c(state$done, paste("assault", hex))
    state <- join_combat(state, units$unit_id, TRUE, assault = TRUE)
    state <- note(state, "15.29", "the defender commits nothing in ", hex, " and must retreat three hexes")
    moved <- force_retreat(state, defenders$unit_id, hex, 3, retreat_path)
    return(add_dp(moved$state, fighting$unit_id, 3, "15.29"))
  }
  everyone <- strength_in(state, fighting$unit_id) |> filter(.data$toe > 0)
  alone_d <- !any(coalesce(everyone$close_assault_defense, 0) > 0 & !everyone$close_assault_defense_paren %in% TRUE)
  every <- filter(everyone, .data$unit_id %in% fighting$unit_id[!held])
  defence <- map2(active$unit_id, commit, \(id, limit) {
    use_toe(strength_in(state, id), "close_assault_defense", limit, fired_toe(state, id), "anti_armor")
  }) |> list_rbind()
  if (is.null(defence) || nrow(defence) == 0) defence <- everyone[0, ]
  dry <- state$options$logistics && any(fighting$no_water > 0)
  raw_d <- raw_points(defence, "close_assault_defense", alone_d) * if (dry) 0.5 else 1
  rated_d <- raw_points(everyone, "close_assault_defense", alone_d)

  for (i in seq_len(nrow(units))) {
    own <- filter(attack, .data$unit_id == units$unit_id[i])
    state <- spend_ammunition(state, units[i, ], sum(ammunition_use(own$toe, "assault", own$class, heavy_infantry(state, units$unit_id[i]))))
  }
  for (id in active$unit_id) {
    own <- filter(defence, .data$unit_id == id)
    state <- spend_ammunition(state, unit_of(state, id), sum(ammunition_use(own$toe, "assault", own$class, heavy_infantry(state, id))))
  }

  morale_a <- group_morale(state, units$unit_id, morale_rolls[1], "attacker", raw_a, raw_d,
                          raw_points(mine, "close_assault_defense"), raw_points(everyone, "close_assault_attack"))
  morale_d <- group_morale(state, fighting$unit_id, morale_rolls[2], "defender", raw_d, raw_a)
  if (morale_a$surrender && morale_d$surrender) {
    state <- set_units(state, c(units$unit_id, fighting$unit_id), engaged = TRUE)
    return(note(state, "17.25", "both sides in ", hex, " are shaken; all units are engaged"))
  }
  if (morale_a$surrender) return(surrender_units(state, units$unit_id, other_side(side)))
  if (morale_d$surrender) return(surrender_units(state, fighting$unit_id, side))

  support <- \(t) t$class == "infantry" | t$unit_id %in% keep(unique(t$unit_id), \(id) heavy_infantry(state, id))
  per_hex <- map(from, \(h) {
    here <- filter(attack, .data$unit_id %in% units$unit_id[units$hex == h])
    c(sum(here$toe[is_tank(here$class)]), sum(here$toe[support(here)]), raw_points(here, "close_assault_attack", alone_a))
  })
  unfueled <- state$options$logistics && any(is_tank(defence$class)) && stock(state, hex, defenders$side[1])$fuel <= 0
  steps <- assault_differential(
    raw_a, raw_d, map_dbl(per_hex, 1), map_dbl(per_hex, 2), sum(defence$toe[is_tank(defence$class)]), sum(defence$toe[support(defence)]),
    terrain = close_assault_shift(ground, fort, sides, mine_at(state, hex, other_side(side))),
    attacker_size = group_size(state, units$unit_id)$size, defender_size = group_size(state, fighting$unit_id)$size,
    morale = morale_shift(morale_a$morale, morale_d$morale),
    engineers = fort > 0 && !state$map$hexes$place[match(hex, state$map$hexes$hex)] %in% "major city" &&
      any(filter(state$units, .data$active, .data$hex %in% from, .data$side == .env$side, !.data$pinned)$engineering),
    all_pinned = nrow(active) == 0, no_rating = nrow(active) > 0 && rated_d == 0, defending_tanks_unfueled = unfueled
  )
  final <- tail(steps$columns, 1)
  result <- assault_result(final, attacker_roll, defender_roll, capture_rolls, probe, rated_d == 0)
  soft <- if (alone_d && raw_d > 0) parenthesized_defence(raw_a, raw_d, result$attacker_loss, result$defender_loss) else NULL
  if (!is.null(soft) && soft$applies) {
    result$attacker_loss <- soft$attacker_loss
    state <- note(state, "15.18", "the attacker ignores its first 20% of losses")
  }
  state$done <- c(state$done, paste("assault", hex))
  for (i in seq_len(nrow(units))) {
    state <- join_combat(state, units$unit_id[i], TRUE, fired = sum(attack$toe[attack$unit_id == units$unit_id[i]]), spread = FALSE)
  }
  state <- join_combat(state, units$unit_id, TRUE, assault = !probe, probe = probe, differential = final)
  state <- join_combat(state, fighting$unit_id, FALSE, assault = !probe, probe = probe, differential = final)
  state <- set_units(state, units$unit_id, assaults = units$assaults + 1)
  if (result$overrun) every <- everyone
  total_d <- raw_points(every, "close_assault_defense", alone_d)
  state <- note(state, "15.79", if (probe) "probe of " else "assault on ", hex, ": ", raw_a, " against ", raw_d, " raw points, differential ", final,
                ", losses ", result$attacker_loss, "% and ", result$defender_loss, "%")

  short <- 0
  if (result$retreat > 0) {
    moved <- force_retreat(state, defenders$unit_id, hex, result$retreat, retreat_path)
    state <- moved$state
    short <- moved$short
  }
  recce_probe <- probe && all(units$category == "recce")
  lost_a <- assault_loss_points(result$attacker_loss, raw_a, "attacker", recce_probe = recce_probe)
  lost_d <- assault_loss_points(result$defender_loss, total_d, "defender", result$overrun, short)
  near_guns <- filter(state$units, .data$active, .data$side == .env$side, .data$hex %in% from, .data$category %in% c("artillery", "anti-tank"), !is_back(state$units))
  far_guns <- filter(fighting, .data$category %in% c("artillery", "anti-tank"), !is_back(fighting) | result$overrun)
  before_a <- toe_in(state, union(units$unit_id, near_guns$unit_id))
  before_d <- toe_in(state, fighting$unit_id)
  by_hex <- map(from, \(h) plain_only(filter(attack, .data$unit_id %in% units$unit_id[units$hex == h]), "close_assault_attack", alone_a))
  state <- take_losses(state, by_hex, split_losses(lost_a, map_dbl(per_hex, 3)), "close_assault_attack", result$attacker_captured, other_side(side), hex)
  state <- take_losses(state, list(plain_only(every, "close_assault_defense", alone_d)), lost_d, "close_assault_defense", result$defender_captured, side, hex)
  worn <- function(guns, attacking) {
    strength_in(state, guns$unit_id) |>
      filter(.data$toe > 0) |>
      mutate(vulnerability = gun_vulnerability(.data$vulnerability, case_when(
        map_dbl(.data$unit_id, \(id) fired_toe(state, id)) > 0 & .data$class == "artillery" & !.data$unit_id %in% attack$unit_id[attack$toe > 0] ~ "anti-armor",
        .env$attacking & .data$unit_id %in% attack$unit_id[attack$toe > 0] ~ "assault",
        .default = "barrage"
      )))
  }
  if (lost_a > 0 && nrow(near_guns) > 0) {
    state <- take_losses(state, list(worn(near_guns, TRUE)), gun_losses(lost_a), "vulnerability", result$attacker_captured, other_side(side), hex)
  }
  if (lost_d > 0 && nrow(far_guns) > 0) {
    state <- take_losses(state, list(worn(far_guns, FALSE)), gun_losses(lost_d), "vulnerability", result$defender_captured, side, hex)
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

add_dp <- function(state, ids, dp, case = "15.87") {
  rows <- match(ids, state$units$unit_id)
  state$units$cohesion[rows] <- change_cohesion(state$units$cohesion[rows], dp)
  note(state, case, paste(state$units$name[rows], collapse = ", "), " earn ", dp, " disorganization points")
}

take_losses <- function(state, tables, points, rating, captured, captor, hex) {
  left <- sum(points)
  hit <- NULL
  for (i in seq_along(tables)) {
    share <- min(points[i], left)
    if (share <= 0 || nrow(tables[[i]]) == 0) next
    part <- remove_losses(tables[[i]], share, rating) |> filter(.data$lost > 0)
    left <- left - sum(part$lost * part[[rating]])
    hit <- bind_rows(hit, part)
  }
  if (is.null(hit) || nrow(hit) == 0) return(state)
  prisoners <- captured_points(sum(points), captured)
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

capture <- function(state, hex, captor, nation, model, class, toe) {
  if (class %in% c("infantry", "engineer", "construction", "headquarters")) {
    state$prisoners <- bind_rows(state$prisoners, tibble(hex = hex, side = captor, points = toe, guards = 0))
    return(note(state, "15.86", toe, " prisoner points taken"))
  }
  state <- drop_vehicles(state, hex, nation, model, "captured", toe)
  note(state, "15.86", toe, " ", model, " captured")
}

force_retreat <- function(state, ids, hex, hexes, path = NULL) {
  if (is.null(path)) path <- find_retreat(state, ids, hex, hexes)
  if (length(path) == 0) return(list(state = note(state, "15.82", "the defenders of ", hex, " stand"), short = hexes))
  path <- if (path[1] == hex) hex_id(path) else c(hex, hex_id(path))
  city <- state$map$hexes$place[match(path, state$map$hexes$hex)] %in% "major city"
  gone <- hex_distance(hex, tail(path, 1))
  short <- if (city[1] || tail(city, 1)) 0 else max(0, hexes - gone)
  for (id in ids) {
    unit <- unit_of(state, id)
    cost <- path_cost(state$map, path, unit_mover(state, id), state$weather, minefields_for(state, unit$side))
    if (!all(cost$allowed)) next
    state <- spend_cp(state, id, sum(cost$cp))
    state <- set_units(state, id, hex = tail(path, 1), bp = unit$bp + sum(cost$breakdown))
    state <- carry_cargo(state, id, tail(path, 1))
  }
  state <- set_mark(state, hex, "vacated", 1, "stage") |>
    release_unguarded()
  list(state = note(state, "15.82", "the defenders of ", hex, " retreat to ", tail(path, 1)), short = short)
}

find_retreat <- function(state, ids, hex, hexes) {
  side <- unit_of(state, ids[1])$side
  foes <- unique(filter(state$units, .data$active, .data$side != .env$side)$hex)
  mover <- if (all(map_chr(ids, \(id) unit_mover(state, id)) == "foot")) "foot" else "motorized"
  found <- reachable_hexes(state$map, hex, 30, c(foes, enemy_controlled(state, side)), mover = mover, weather = state$weather)
  found <- mutate(found, distance = map_dbl(.data$hex, \(h) hex_distance(.env$hex, h))) |> filter(.data$distance >= 1)
  if (nrow(found) == 0) return(character())
  goals <- c(filter(state$supplies, .data$side == .env$side, .data$kind == "dump")$hex, filter(state$map$hexes, .data$place %in% "major city")$hex)
  found$goal <- map_dbl(found$hex, \(h) if (length(goals) == 0) 0 else min(map_dbl(goals, \(g) hex_distance(h, g))))
  best <- found |>
    mutate(enough = pmin(.data$distance, hexes)) |>
    filter(.data$enough == max(.data$enough)) |>
    arrange(.data$goal, .data$cp)
  cheapest_path(state$map, hex, best$hex[1], avoid = c(foes, enemy_controlled(state, side)), mover = mover, weather = state$weather)
}

#' Surrender in a game
#'
#' Units surrender: infantry points become prisoners, tanks and guns are captured
#' (17.51, 28.11). `destroy_first` lets the owner destroy materiel with a die for tanks
#' and guns and one for trucks (17.56); truck convoys, which move only in their own
#' phase, cannot be destroyed (17.55). See [voluntary_surrender()] for the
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
  for (unit in units) {
    me <- unit_of(state, unit)
    table <- strength_in(state, me$unit_id) |> filter(.data$toe > 0)
    for (i in seq_len(nrow(table))) {
      foot <- table$class[i] %in% c("infantry", "engineer", "construction", "headquarters")
      toe <- table$toe[i]
      if (!foot && !is.null(destroy_first)) toe <- toe - destroy_materiel(toe, "tank or gun", destroy_first[1])
      if (toe > 0) state <- capture(state, me$hex, captor, me$nation, table$model[i], table$class[i], toe)
    }
    for (type in c("light", "medium", "heavy")) {
      points <- me[[type]]
      if (!is.null(destroy_first) && me$category != "truck") points <- points - destroy_materiel(points, "truck", destroy_first[2])
      state <- drop_vehicles(state, me$hex, me$nation, paste(type, "truck"), "captured", points)
    }
    state$strength$toe[state$strength$unit_id == me$unit_id] <- 0
    state <- set_units(state, me$unit_id, active = FALSE)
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
  keep(foes, \(foe) {
    alone <- state
    alone$units <- filter(alone$units, .data$side == .env$side | .data$hex == .env$foe)
    any(mine$hex %in% controlled_hexes(alone, other_side(side)))
  })
}

#' @rdname set_position
#' @export
end_combat <- function(state) {
  local_rulings(state)
  state <- resolve_barrages(state)
  rows <- state$combat
  for (i in seq_len(nrow(rows))) {
    row <- rows[i, ]
    if (!state$units$active[match(row$unit_id, state$units$unit_id)]) next
    cost <- hex_combat_cp(combat_cp(row$phasing, row$assault, row$probe, row$barrages, row$barraged, row$differential), row$phasing)
    if (cost > 0) state <- spend_cp(state, row$unit_id, cost)
  }
  if (nrow(rows) > 0) state <- note(state, "11.2", nrow(rows), " units pay for combat")
  state$combat <- new_combat()
  state$done <- character()
  state$marks <- filter(state$marks, !str_starts(.data$mark, "combat "))
  set_units(state, state$units$unit_id, pinned = FALSE, retreated = FALSE, back = FALSE)
}
