#' Supply units in a game
#'
#' The abstract supply of games without the logistics game (32.0, 32.1, with the
#' changes of 47.0, 47.1 for the air game). Supply units, dummies and depots are rows
#' of `state$supplies`; a supply unit starts with 40 ammunition and 60 fuel and never
#' holds more (32.12, 32.15), a depot with 40 and 180 (47.14).
#'
#' `add_supply_unit()` places one, within the stacking of 32.14 and 47.82 and one
#' dummy for every three real units received (32.18, 32.41); from then on the game
#' takes fuel and ammunition from supply units. `supply_units()` lists them.
#' `supply_in_range()` lists those a unit can draw on: within half its allowance,
#' counted as a medium truck or on foot, not through impassable terrain or enemy
#' zones of control without friendly units (32.16); a ground support unit reaches
#' 15 points (47.13). `spend_abstract_fuel()` takes the fuel of 32.23 and 32.24 the
#' first time a unit moves in a stage and again when it passes its allowance;
#' movement in a game calls it. `spend_abstract_ammunition()` takes the ammunition
#' of 32.21 and chart 50.2 at the instant of combat (32.22), for anti-aircraft
#' fire only from gun units (47.21); patrols and the fleet need none (32.2, 32.25).
#' `supply_squadron()` takes the fuel and ammunition of a squadron (47.2, 47.22,
#' 47.23), free at off-map facilities (47.11) and for the Commonwealth within reach
#' of Cairo and Alexandria (47.12). A depot gives only to ground support units and
#' to its own motorization points until it is down to 60 fuel (47.14).
#'
#' `rearrange_supply()` moves points between supply units of a hex in the
#' organization phase (32.15); depots neither give nor take (47.14).
#' `destroy_supply_units()` is the attempt of 32.17. A supply unit is captured by
#' an enemy combat unit that enters its hex (32.13) and a dummy is removed (32.18);
#' movement in a game does this.
#'
#' @param state A game.
#' @param hex Hex name or off-map box.
#' @param side `"axis"` or `"commonwealth"`.
#' @param kind `"supply unit"`, `"dummy supply unit"` or `"depot"`.
#' @param ammunition,fuel Points; the full load if left out.
#' @param motorization Motorization points that carry it (32.32).
#' @param name Name of the supply unit; numbered if left out.
#' @param unit Unit number or name.
#' @param exceeding Whether the unit passes its allowance now.
#' @param action `"assault"`, `"barrage"`, `"anti-air"` or `"anti-armor"`; the last
#'   needs none.
#' @param phasing Whether the unit is phasing; taken from the game if left out.
#' @param attached Whether the unit pays for the units attached to it too; a fight
#'   that lists every counter takes the points of each one alone.
#' @param base Hex of the air facility.
#' @param fighters Whether the squadron flies fighters or fighter-bombers.
#' @param squadrons Number of squadrons.
#' @param from,to Names of supply units.
#' @param rolls One die for each supply unit in the hex.
#'
#' @returns A game; `supply_units()` and `supply_in_range()` tibbles.
#' @family abstract rules
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("1 Tanks", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4)) |>
#'   add_supply_unit("C2002", "commonwealth")
#' game <- move_unit(game, "1 Tanks", "C2003")
#' supply_units(game)
#' game <- spend_abstract_ammunition(game, "1 Tanks", "assault")
#' supply_in_range(game, "1 Tanks")
#'
#' # Passing the allowance costs the fuel again; then points go to a second supply unit
#' game <- spend_abstract_fuel(game, "1 Tanks", exceeding = TRUE) |>
#'   add_supply_unit("C2002", "commonwealth", ammunition = 10, fuel = 10, name = "S2") |>
#'   rearrange_supply("commonwealth supply 1", "S2", ammunition = 20, fuel = 30)
#' supply_units(game)
#'
#' # A unit in the hex tries to destroy both supply units: 1 to 3 succeeds
#' game <- add_custom_unit(game, "Foot", "Commonwealth", "C2002",
#'                         strength_of("m", 6, "Commonwealth"))
#' destroy_supply_units(game, "C2002", "commonwealth", rolls = c(2, 5)) |> supply_units()
#'
#' # With the air game two bomber squadrons draw on a depot
#' game_new(example_map(), air = TRUE, strict = FALSE) |>
#'   add_supply_unit("C2204", "commonwealth", kind = "depot", name = "D1") |>
#'   supply_squadron("C2204", "commonwealth", fighters = FALSE, squadrons = 2) |>
#'   supply_units()
add_supply_unit <- function(state, hex = "C2002", side = "commonwealth", kind = c("supply unit", "dummy supply unit", "depot"),
                            ammunition = NULL, fuel = NULL, motorization = 0, name = NULL) {
  local_rulings(state)
  kind <- match.arg(kind)
  hex <- hex_id(hex)
  limits <- supply_unit_limits(kind)
  ammunition <- ammunition %||% limits$ammunition
  fuel <- fuel %||% limits$fuel
  require_rule(!state$options$logistics, "32.0", "Supply units are used only without the logistics game.")
  require_rule(kind != "depot" || state$options$air, "47.14", "Depots are used only with the air game.")
  require_rule(ammunition <= limits$ammunition && fuel <= limits$fuel, if (kind == "depot") "47.14" else "32.15",
               paste0("A ", kind, " holds at most ", limits$ammunition, " ammunition and ", limits$fuel, " fuel."))
  require_rule(supply_stack_ok(state, hex, kind), "32.14", paste("Too many supply units in", hex))
  if (kind == "dummy supply unit") {
    placed <- get_mark(state, side, "dummies placed") + 1
    require_rule(placed <= dummies_allowed(get_mark(state, side, "supply units received")), "32.18", "One dummy for every three supply units received.")
    state <- set_mark(state, side, "dummies placed", placed, "game")
  }
  new_supply_unit(state, hex, side, kind, ammunition, fuel, motorization, name)
}

new_supply_unit <- function(state, hex, side, kind, ammunition, fuel, motorization = 0, name = NULL) {
  made <- get_mark(state, side, "supply units made") + 1
  if (kind == "supply unit") state <- set_mark(state, side, "supply units received", get_mark(state, side, "supply units received") + 1, "game")
  name <- name %||% paste(side, "supply", made)
  if (name %in% state$supplies$holder) abort(paste0("There is a supply unit ", name, " already."))
  state$supplies <- bind_rows(state$supplies, tibble(hex = hex, side = side, kind = kind, holder = name, ammunition = ammunition, fuel = fuel, stores = 0, water = 0))
  state |>
    set_mark(side, "supply units made", made, "game") |>
    set_mark(name, "motorization", motorization, "game") |>
    set_mark("game", "abstract supply", 1, "game") |>
    note(if (kind == "depot") "47.14" else if (kind == "supply unit") "32.12" else "32.18", "a ", kind, " (", name, ") is placed in ", hex)
}

supply_kinds <- c("supply unit", "dummy supply unit", "depot")

organization_steps <- c("water", "reorganization", "construction", "training", "supply distribution", "tactical shipping")

abstract_supply_on <- function(state) !state$options$logistics && get_mark(state, "game", "abstract supply") > 0

place_of <- function(state, hex) state$map$hexes$place[match(hex, state$map$hexes$hex)]

supply_row <- function(state, supply_unit) {
  row <- which(state$supplies$holder %in% supply_unit & state$supplies$kind %in% supply_kinds)
  if (length(row) != 1) abort(paste0("The game has no supply unit ", paste(supply_unit, collapse = ", "), "."))
  row
}

supply_stack_ok <- function(state, hex, kind, moving = character()) {
  if (!on_map(hex)) return(TRUE)
  here <- state$supplies[state$supplies$hex == hex & state$supplies$kind %in% supply_kinds & !state$supplies$holder %in% moving, ]
  depots <- sum(here$kind == "depot") + (kind == "depot")
  counted <- sum(here$kind != "depot") + (kind != "depot") + max(0, depots - 1)
  city <- place_of(state, hex) %in% "major city" || hex %in% hex_id(unlist(locations$hex[locations$major_city]))
  counted <= supply_stack_limit(if (city) "major city" else NA_character_)
}

#' @rdname add_supply_unit
#' @export
supply_units <- function(state, side = NULL, hex = NULL) {
  local_rulings(state)
  rows <- filter(state$supplies, .data$kind %in% supply_kinds)
  if (!is.null(side)) rows <- filter(rows, .data$side == .env$side)
  if (!is.null(hex)) rows <- filter(rows, .data$hex %in% hex_id(.env$hex))
  transmute(rows, name = .data$holder, hex = .data$hex, side = .data$side, kind = .data$kind, ammunition = .data$ammunition, fuel = .data$fuel,
            motorization = get_mark(state, .data$holder, "motorization"))
}

supply_sources <- function(state, hex, side, range = 5, mover = "truck", cpa = 30, sgsu = FALSE) {
  mine <- which(state$supplies$side == side & state$supplies$kind %in% c("supply unit", "depot"))
  mine <- mine[sgsu | state$supplies$kind[mine] == "supply unit"]
  here <- mine[state$supplies$hex[mine] == hex]
  away <- setdiff(mine, here)
  away <- away[on_map(state$supplies$hex[away])]
  if (length(away) == 0 || !on_map(hex)) return(here)
  away <- away[hex_distance(hex, state$supplies$hex[away]) <= 2 * range]
  if (length(away) == 0) return(here)
  reach <- supply_reach(state, hex, side, range, mover, cpa)
  near <- away[state$supplies$hex[away] %in% reach$hex]
  c(here, near[order(reach$cp[match(state$supplies$hex[near], reach$hex)])])
}

supply_reach <- function(state, hex, side, range, mover, cpa) {
  friends <- unique(state$units$hex[state$units$active & state$units$side == side])
  foes <- unique(state$units$hex[state$units$active & state$units$side != side])
  avoid <- union(setdiff(controlled_hexes(state, other_side(side)), friends), foes)
  reachable_hexes(state$map, hex, range, avoid = avoid, mover = mover, weather = state$weather, cpa = cpa)
}

unit_sources <- function(state, me) {
  cpa <- unit_cpa(state, me$unit_id)
  if (me$category == "sgsu") return(supply_sources(state, me$hex, me$side, 15, "truck", cpa, sgsu = TRUE))
  mover <- if (unit_mover(state, me$unit_id) == "foot") "foot" else "truck"
  supply_sources(state, me$hex, me$side, supply_range(cpa), mover, cpa)
}

#' @rdname add_supply_unit
#' @export
supply_in_range <- function(state, unit) {
  local_rulings(state)
  me <- unit_of(state, unit)
  rows <- state$supplies[unit_sources(state, me), ]
  transmute(rows, name = .data$holder, hex = .data$hex, kind = .data$kind, ammunition = .data$ammunition, fuel = .data$fuel)
}

draw_supply <- function(state, rows, who, ammunition = 0, fuel = 0, case = "32.15") {
  wanted <- c(ammunition = ammunition, fuel = fuel)
  for (kind in names(wanted)[wanted > 0]) {
    have <- sum(state$supplies[[kind]][rows])
    require_rule(have >= wanted[[kind]], case, paste0(who, " has ", have, " points of ", kind, " in supply range; ", wanted[[kind]], " are needed."))
    left <- wanted[[kind]]
    for (row in rows) {
      part <- min(left, state$supplies[[kind]][row])
      state$supplies[[kind]][row] <- state$supplies[[kind]][row] - part
      left <- left - part
    }
  }
  settle_supply_units(state)
}

settle_supply_units <- function(state) {
  real <- state$supplies$kind %in% c("supply unit", "depot")
  spent <- real & state$supplies$kind == "depot" & depot_becomes_regular(state$supplies$fuel)
  if (any(spent)) {
    state$supplies$kind[spent] <- "supply unit"
    state <- note(state, "47.14", paste(state$supplies$holder[spent], collapse = ", "), " now counts as a regular supply unit")
  }
  empty <- real & state$supplies$ammunition <= 0 & state$supplies$fuel <= 0
  if (!any(empty)) return(state)
  gone <- state$supplies$holder[empty]
  state$supplies <- state$supplies[!empty, ]
  note(state, "32.15", paste(gone, collapse = ", "), " is used up and removed")
}

abstract_move_fuel <- function(state, me, ids, moving, exceeding = FALSE) {
  if (!abstract_supply_on(state) || moving <= 0 || !on_map(me$hex) || on_own_supplies(state, me$unit_id)) return(state)
  rows <- state$units[match(ids, state$units$unit_id), ]
  each <- abstract_unit_fuel(rows$category, rows$stacking, rows$light + rows$medium + rows$heavy, rows$name)
  cpa <- unit_cpa(state, me$unit_id)
  times <- max(1, ceiling_safe((me$cp_spent + moving) / cpa), 1 + exceeding)
  paid <- get_mark(state, me$unit_id, "abstract fuel")
  if (times <= paid) return(state)
  state <- set_mark(state, ids, "abstract fuel", times, "stage")
  due <- (times - paid) * sum(each)
  own <- use_starting_load(state, ids, "fuel", due)
  state <- own$state
  due <- own$left
  if (due <= 0) return(state)
  state |>
    draw_supply(unit_sources(state, me), me$name, fuel = due, case = "32.23") |>
    note("32.24", me$name, " takes ", due, " fuel from a supply unit")
}

#' @rdname add_supply_unit
#' @export
spend_abstract_fuel <- function(state, unit, exceeding = FALSE) {
  local_rulings(state)
  me <- unit_of(state, unit)
  abstract_move_fuel(state, me, with_attached(state, me$unit_id), 1, exceeding)
}

#' @rdname add_supply_unit
#' @export
spend_abstract_ammunition <- function(state, unit, action = c("assault", "barrage", "anti-air", "anti-armor"), phasing = NULL, attached = TRUE) {
  local_rulings(state)
  action <- match.arg(action)
  if (!abstract_supply_on(state)) return(state)
  me <- unit_of(state, unit)
  if (action == "anti-armor" || !on_map(me$hex)) return(state)
  guns <- me$category %in% c("artillery", "anti-tank", "anti-air")
  if (action == "anti-air" && (!state$options$air || !guns)) return(state)
  ids <- with_attached(state, me$unit_id)
  if (!attached) ids <- c(me$unit_id, units_above(state, me$unit_id))
  counters <- sum(map_lgl(if (attached) ids else me$unit_id, \(id) sum(strength_in(state, id)$toe) > 0))
  phasing <- phasing %||% ((phasing_side(state) %|NA|% me$side) == me$side)
  need <- abstract_ammunition(action, phasing, if (attached) max(1, counters) else counters)
  case <- if (action == "anti-air") "47.21" else "32.21"
  own <- use_starting_load(state, ids, "ammunition", need)
  state <- own$state
  need <- own$left
  if (need <= 0) return(state)
  state |>
    draw_supply(unit_sources(state, me), me$name, ammunition = need, case = case) |>
    note(case, me$name, " takes ", need, " ammunition from a supply unit for ", action)
}

#' @rdname add_supply_unit
#' @export
supply_squadron <- function(state, base = "C2002", side = "commonwealth", fighters = TRUE, squadrons = 1) {
  local_rulings(state)
  base <- hex_id(base)
  if (!abstract_supply_on(state) || !state$options$air) return(state)
  if (!on_map(base)) return(note(state, "47.11", "the squadrons at ", base, " have unlimited supplies"))
  if (side == "commonwealth") {
    depots <- hex_id(unlist(locations$hex[locations$place %in% c("Cairo", "Alexandria")]))
    on_this_map <- depots[depots %in% state$map$hexes$hex]
    near <- base %in% depots || length(on_this_map) > 0 && any(on_this_map %in% supply_reach(state, base, side, 15, "truck", 30)$hex)
    if (near) return(note(state, "47.12", "the squadrons at ", base, " draw on Cairo and Alexandria"))
  }
  bill <- squadron_supplies(side, fighters)
  state |>
    draw_supply(supply_sources(state, base, side, 15, "truck", 30, sgsu = TRUE), paste("The air facility in", base),
                ammunition = bill$ammunition * squadrons, fuel = bill$fuel * squadrons, case = if (bill$ammunition > 0) "47.22" else "47.23") |>
    note("47.23", squadrons, " squadrons in ", base, " take ", bill$fuel * squadrons, " fuel and ", bill$ammunition * squadrons, " ammunition (47.13)")
}

#' @rdname add_supply_unit
#' @export
rearrange_supply <- function(state, from, to, ammunition = 0, fuel = 0) {
  local_rulings(state)
  require_step(state, organization_steps)
  a <- supply_row(state, from)
  b <- supply_row(state, to)
  giver <- state$supplies[a, ]
  taker <- state$supplies[b, ]
  require_rule(giver$hex == taker$hex && giver$side == taker$side, "32.15", "Supplies are rearranged between supply units of one hex.")
  require_rule(giver$kind != "depot" && taker$kind != "depot", "47.14", "A depot neither absorbs supplies nor gives them to other supply units.")
  require_rule(taker$kind == "supply unit" && giver$kind == "supply unit", "32.18", "A dummy holds nothing.")
  require_rule(ammunition >= 0 && fuel >= 0 && giver$ammunition >= ammunition && giver$fuel >= fuel, "32.15", paste(from, "does not hold that much."))
  limits <- supply_unit_limits("supply unit")
  require_rule(taker$ammunition + ammunition <= limits$ammunition && taker$fuel + fuel <= limits$fuel, "32.15",
               "A supply unit never holds more than 40 ammunition and 60 fuel.")
  state$supplies$ammunition[c(a, b)] <- state$supplies$ammunition[c(a, b)] + c(-ammunition, ammunition)
  state$supplies$fuel[c(a, b)] <- state$supplies$fuel[c(a, b)] + c(-fuel, fuel)
  state |>
    note("32.15", ammunition, " ammunition and ", fuel, " fuel go from ", from, " to ", to) |>
    settle_supply_units()
}

#' @rdname add_supply_unit
#' @export
destroy_supply_units <- function(state, hex = "C2002", side = "commonwealth", rolls = NULL) {
  local_rulings(state)
  hex <- hex_id(hex)
  require_step(state, "movement", side)
  here <- filter(state$units, .data$active, .data$hex == .env$hex, .data$side == .env$side)
  rows <- which(state$supplies$hex == hex & state$supplies$kind %in% supply_kinds)
  require_rule(nrow(here) > 0 && length(rows) > 0, "32.17", "Units destroy only supply units they are stacked with.")
  names <- state$supplies$holder[rows]
  require_rule(all(get_mark(state, names, "destroy attempt") == 0), "32.17", "One attempt on a supply unit in a segment.")
  rolls <- rolls %||% roll_d6(length(rows))
  for (id in here$unit_id) state <- spend_cp(state, id, ceiling_safe(unit_cpa(state, id) / 2))
  gone <- destroy_supply_unit(rep_len(rolls, length(rows)), sum(here$stacking))
  state <- set_mark(state, names, "destroy attempt", 1, "segment")
  if (any(gone)) state$supplies <- state$supplies[-rows[gone], ]
  note(state, "32.17", sum(gone), " of ", length(rows), " supply units in ", hex, " are destroyed")
}

capture_in_hex <- function(state, ids, hex) {
  movers <- state$units[match(ids, state$units$unit_id), ]
  side <- movers$side[1]
  fighting <- any(!movers$category %in% non_combat)
  pipes <- which(state$works$hex == hex & state$works$kind == "pipeline" & state$works$side != side)
  if (length(pipes) > 0) {
    state$works$kind[pipes] <- "destroyed pipeline"
    state <- note(state, "52.25", "the pipeline in ", hex, " is destroyed")
  }
  theirs <- which(state$supplies$hex == hex & state$supplies$side != side & (state$supplies$kind %in% supply_kinds | is.na(state$supplies$holder)))
  if (length(theirs) == 0) return(state)
  found <- state$supplies[theirs, ]
  dummy <- found$kind %in% c("dummy", "dummy supply unit")
  taken <- !dummy & fighting
  if (any(dummy | taken)) state$supplies <- state$supplies[-theirs[dummy | taken], ]
  if (any(dummy)) state <- note(state, if (any(found$kind[dummy] == "dummy")) "54.12" else "32.18", "a dummy in ", hex, " is revealed and removed")
  units <- found[taken & found$kind %in% supply_kinds, ]
  if (nrow(units) > 0) {
    state$supplies <- bind_rows(state$supplies, mutate(units, side = .env$side))
    state <- note(state, "32.13", paste(units$holder, collapse = ", "), " is captured in ", hex)
  }
  dumps <- found[taken & !found$kind %in% supply_kinds, ]
  for (i in seq_len(nrow(dumps))) {
    usable <- captured_supplies(dumps$ammunition[i], dumps$stores[i], dumps$fuel[i])
    state <- state |>
      put_supplies(hex, side, dumps$kind[i], NA_character_, usable$ammunition, usable$fuel, usable$stores, dumps$water[i]) |>
      set_mark(hex, "dump captured", 1, "segment") |>
      note("50.16", "a dump is captured in ", hex, ": a third of the ammunition and half of the stores (51.16) can be used")
  }
  state
}

#' Moving supply units
#'
#' How the supply units of the abstract rules move (32.3, 47.3): by land, rail, sea
#' and air (32.31).
#'
#' `motorize_supply_unit()` attaches motorization points of a truck counter in the
#' hex to a supply unit, or detaches them with a negative number, in the
#' organization phase (32.32): 30 carry a supply unit, 6 a dummy and 50 a depot
#' (47.31). Each medium and each heavy truck point of the counter is one
#' (59.63); medium points are taken first, and points given back return as
#' medium ones. Motorization points stand in for truck points and count as medium
#' trucks (32.5, 32.51, 32.52, 32.53); they do not break down (32.55), are lost
#' with their unit (32.56) and, with the air game, are strafed and bombed as
#' trucks (47.5, 47.51, 47.52, 47.53).
#'
#' `move_supply_unit()` moves one by land with an allowance of 15 that it never
#' passes (32.58), in the truck convoy phase or, if it begins and stays with a
#' friendly combat unit, in the movement phase, not in both (32.33); a depot moves
#' only in the truck convoy phase (47.32). A real supply unit burns one fuel point
#' in a stage in which it moves (32.24), a depot from its own stock (47.14).
#' `react_supply_unit()` moves one of the other side out of the way of an enemy
#' combat unit that moves adjacent, unless that unit has an allowance of 35 or more
#' (32.58).
#'
#' `rail_supply_units()` sends at most two Commonwealth supply units along the
#' railway in one direction in a stage (32.34); a depot counts as two (47.33).
#' `ship_supply_unit()` carries one by sea: the Axis with 2,000 tons of coastal
#' shipping in at most two ships (32.35), 3,000 for a depot (47.34); the
#' Commonwealth one in a stage between Alexandria, Benghazi and Tobruk, to a port
#' at half its capacity or better, in place of troops (32.36), and never a depot
#' (47.33). `fly_supply_unit()` flies one supply unit of a side in a game-turn
#' (32.37): in the organization phase, between major cities, villages and off-map
#' boxes, for 12 fuel from the hex of origin, with no enemy combat unit within
#' five hexes of it, not beyond the foremost friendly division, to a hex with a
#' friendly division or brigade headquarters; with the air game it takes the
#' transport planes of 47.35. It does not move again in the stage.
#'
#' @inheritSection game_actions Units out of play
#' @param state A game.
#' @param supply_unit,supply_units Names of supply units.
#' @param convoy Truck counter that gives or takes the motorization points.
#' @param points Motorization points; negative to detach.
#' @param path Hexes to move through.
#' @param with Combat unit the supply unit stays with in the movement phase.
#' @param to Destination: a hex, or a port for `ship_supply_unit()`.
#' @param from Port of origin.
#' @param approached_by Enemy unit that moved adjacent.
#' @param ships Axis coastal ships used, see [add_coastal_ship()].
#' @param planes Transport planes used, with the air game.
#'
#' @returns A game.
#' @family abstract rules
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_supply_unit("C2002", "commonwealth", motorization = 30, name = "S1") |>
#'   move_supply_unit("S1", c("C2003", "C2004"))
#' supply_units(game)
#' rail_supply_units(game, "S1", "C2008") |> supply_units()
#'
#' # Out of the way of infantry that comes adjacent
#' near <- game_new(example_map(), strict = FALSE) |>
#'   add_supply_unit("C2002", "commonwealth", motorization = 30, name = "S1") |>
#'   add_custom_unit("Bersaglieri", "Italian", "C2003", strength_of("s", 6, "Italian"))
#' react_supply_unit(near, "S1", "C2001", "Bersaglieri") |> game_log(1)
#'
#' # One supply unit gets motorization points and is flown to a division
#' # headquarters, another goes by sea
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_supply_unit("C2001", "commonwealth", name = "S2") |>
#'   add_supply_unit("Alexandria", "commonwealth", name = "S3") |>
#'   add_custom_unit("Lorries", "Commonwealth", "C2001", category = "truck",
#'                   trucks = c(0, 40, 0)) |>
#'   add_custom_unit("7 Armd Div", "Commonwealth", "C2006", category = "headquarters",
#'                   stacking = 5) |>
#'   motorize_supply_unit("S2", "Lorries", points = 30) |>
#'   fly_supply_unit("S2", "C2006") |>
#'   ship_supply_unit("S3", "Alexandria", "Tobruk")
#' game_log(game, 3)[, c("case", "text")]
#' supply_units(game)
motorize_supply_unit <- function(state, supply_unit, convoy, points = 30) {
  local_rulings(state)
  require_step(state, organization_steps)
  row <- supply_row(state, supply_unit)
  mine <- state$supplies[row, ]
  trucks <- unit_in_play(state, convoy)
  require_rule(trucks$hex == mine$hex && trucks$side == mine$side, "32.32", "Motorization points and supply unit must be in one hex.")
  # 8.97, 59.66: a unit gives its trucks to a truck counter first, with split_trucks().
  require_rule(trucks$category == "truck", "32.32", paste(trucks$name, "is no truck counter; its trucks are detached first (8.97)."))
  held <- get_mark(state, supply_unit, "motorization")
  require_rule(trucks$medium + trucks$heavy - points >= 0 && held + points >= 0, "32.32", "There are not that many motorization points.")
  # 59.63: each medium and each heavy truck point is a motorization point; medium points are taken first.
  medium <- min(points, trucks$medium)
  state |>
    set_units(trucks$unit_id, medium = trucks$medium - medium, heavy = trucks$heavy - (points - medium)) |>
    set_mark(supply_unit, "motorization", held + points, "game") |>
    note("32.32", supply_unit, " has ", held + points, " motorization points")
}

#' @rdname motorize_supply_unit
#' @export
move_supply_unit <- function(state, supply_unit, path, with = NULL) {
  local_rulings(state)
  row <- supply_row(state, supply_unit)
  mine <- state$supplies[row, ]
  convoy <- !current_step(state)$key %in% "movement"
  require_step(state, c("truck convoy", "movement"), mine$side)
  path <- hex_id(path)
  if (path[1] != mine$hex) path <- c(mine$hex, path)
  there <- tail(path, 1)
  limits <- supply_unit_limits(mine$kind)
  require_rule(get_mark(state, supply_unit, "motorization") >= limits$motorization, if (mine$kind == "depot") "47.31" else "32.32",
               paste0(supply_unit, " needs ", limits$motorization, " motorization points to move."))
  require_rule(get_mark(state, supply_unit, "flown") == 0, "32.37", paste(supply_unit, "was flown this stage and does not move."))
  phase <- if (convoy) 2 else 1
  before <- get_mark(state, supply_unit, "moved in")
  rested <- get_mark(state, supply_unit, "cp spent") == 0
  require_rule(before %in% c(0, phase), "32.33", "A supply unit moves in the movement phase or in the truck convoy phase, not in both.")
  if (!convoy) {
    require_rule(mine$kind != "depot", "47.32", "A depot moves only in the truck convoy phase.")
    friends <- combat_units(state, mine$side)
    escort <- if (is.null(with)) friends[0, ] else filter(friends, .data$unit_id %in% ids_in_play(state, with))
    require_rule(nrow(escort) > 0 && all(escort$hex == there), "32.33", "In the movement phase a supply unit begins and stays with a friendly combat unit.")
  }
  foes <- unique(state$units$hex[state$units$active & state$units$side != mine$side])
  require_rule(!any(path[-1] %in% foes), "8.13", "The path enters an enemy-occupied hex.")
  friends <- unique(state$units$hex[state$units$active & state$units$side == mine$side])
  hostile <- setdiff(controlled_hexes(state, other_side(mine$side)), friends)
  require_rule(!any(path[-1] %in% hostile), "10.29", paste(supply_unit, "may not enter an enemy zone of control."))
  cost <- path_cost(state$map, path, "truck", state$weather, minefields_for(state, mine$side), FALSE, limits$cpa)
  require_rule(all(cost$allowed), "8.13", paste(supply_unit, "cannot follow that path."))
  spent <- get_mark(state, supply_unit, "cp spent") + sum(cost$cp)
  require_rule(spent <= limits$cpa + 1e-9, "32.58", paste0(supply_unit, " would spend ", spent, " points; its allowance is ", limits$cpa, "."))
  require_rule(supply_stack_ok(state, there, mine$kind, supply_unit), if (mine$kind == "depot") "47.82" else "32.14", paste("Too many supply units in", there))
  if (rested && mine$kind != "dummy supply unit") {
    sources <- if (mine$kind == "depot") row else which(state$supplies$hex == mine$hex & state$supplies$side == mine$side & state$supplies$kind == "supply unit")
    state <- draw_supply(state, sources, supply_unit, fuel = 1, case = "32.24")
  }
  row <- which(state$supplies$holder %in% supply_unit)
  if (length(row) == 0) return(note(state, "32.15", supply_unit, " burned its last fuel"))
  state$supplies$hex[row] <- there
  state |>
    set_mark(supply_unit, "moved in", phase, "stage") |>
    set_mark(supply_unit, "cp spent", spent, "stage") |>
    note(if (mine$kind == "depot") "47.32" else "32.33", supply_unit, " goes from ", path[1], " to ", there, " for ", sum(cost$cp), " points")
}

#' @rdname motorize_supply_unit
#' @export
react_supply_unit <- function(state, supply_unit, path, approached_by) {
  local_rulings(state)
  row <- supply_row(state, supply_unit)
  mine <- state$supplies[row, ]
  foe <- unit_in_play(state, approached_by)
  require_step(state, "movement")
  require_rule(!mine$side %in% phasing_side(state) && foe$side != mine$side, "8.51", "Only the side that is not phasing reacts.")
  near <- on_map(mine$hex) && on_map(foe$hex) && hex_distance(mine$hex, foe$hex) == 1 && nrow(combat_units(state, foe$side, foe$hex)) > 0
  require_rule(near, "8.51", "A reaction answers an enemy combat unit that moves adjacent.")
  require_rule(supply_unit_reacts(unit_cpa(state, foe$unit_id)), "32.58", paste(foe$name, "is too fast for", supply_unit, "to react."))
  limits <- supply_unit_limits(mine$kind)
  require_rule(get_mark(state, supply_unit, "motorization") >= limits$motorization, if (mine$kind == "depot") "47.31" else "32.32",
               paste0(supply_unit, " needs ", limits$motorization, " motorization points to move."))
  path <- hex_id(path)
  if (path[1] != mine$hex) path <- c(mine$hex, path)
  there <- tail(path, 1)
  require_rule(!any(path[-1] %in% state$units$hex[state$units$active & state$units$side != mine$side]), "8.13", "The path enters an enemy-occupied hex.")
  require_rule(!any(path[-1] %in% enemy_controlled(state, mine$side)), "8.55", "Reacting units may not enter an enemy zone of control.")
  cost <- path_cost(state$map, path, "truck", state$weather, minefields_for(state, mine$side), FALSE, limits$cpa)
  require_rule(all(cost$allowed), "8.13", paste(supply_unit, "cannot follow that path."))
  before <- get_mark(state, supply_unit, "cp spent")
  require_rule(before + sum(cost$cp) <= limits$cpa + 1e-9, "32.58", paste0(supply_unit, " would spend ", before + sum(cost$cp), " points; its allowance is ", limits$cpa, "."))
  require_rule(supply_stack_ok(state, there, mine$kind, supply_unit), if (mine$kind == "depot") "47.82" else "32.14", paste("Too many supply units in", there))
  if (before == 0 && mine$kind != "dummy supply unit") {
    sources <- if (mine$kind == "depot") row else which(state$supplies$hex == mine$hex & state$supplies$side == mine$side & state$supplies$kind == "supply unit")
    state <- draw_supply(state, sources, supply_unit, fuel = 1, case = "32.24")
  }
  row <- which(state$supplies$holder %in% supply_unit)
  if (length(row) == 0) return(note(state, "32.15", supply_unit, " burned its last fuel"))
  state$supplies$hex[row] <- there
  state |>
    set_mark(supply_unit, "cp spent", before + sum(cost$cp), "stage") |>
    note("32.58", supply_unit, " reacts to ", foe$name, " and goes to ", there, " for ", sum(cost$cp), " points")
}

rail_connected <- function(state, from, to) {
  lines <- working_rails(state)
  seen <- from
  repeat {
    more <- setdiff(c(lines$to[lines$from %in% seen], lines$from[lines$to %in% seen]), seen)
    if (length(more) == 0) break
    seen <- c(seen, more)
  }
  from != to && to %in% seen && from %in% c(lines$from, lines$to)
}

rail_direction <- function(from, to) {
  east <- sign(hex_xy(to)$x - hex_xy(from)$x)
  if (east != 0) east else 2 * sign(hex_xy(to)$y - hex_xy(from)$y)
}

#' @rdname motorize_supply_unit
#' @export
rail_supply_units <- function(state, supply_units, to = "C2008") {
  local_rulings(state)
  require_step(state, "rail", "commonwealth")
  to <- hex_id(to)
  rows <- map_int(supply_units, \(name) supply_row(state, name))
  mine <- state$supplies[rows, ]
  require_rule(all(mine$side == "commonwealth"), "32.34", "Only the Commonwealth moves supply units by rail.")
  require_rule(!railway_closed(state), "54.34", "The railway is closed this stage: in one operations stage of each month it carries nothing.")
  require_rule(all(get_mark(state, supply_units, "flown") == 0), "32.37", "A supply unit that was flown does not move this stage.")
  load <- sum(map_dbl(mine$kind, \(kind) supply_unit_limits(kind)$rail_equivalent)) + get_mark(state, "railway", "supply units")
  require_rule(load <= 2, if (any(mine$kind == "depot")) "47.33" else "32.34", "The railway carries two supply units in a stage; a depot counts as two.")
  ways <- unique(c(map_dbl(mine$hex, \(from) rail_direction(from, to)), get_mark(state, "railway", "supply direction", missing = NA)))
  require_rule(length(ways[!is.na(ways)]) == 1, "32.34", "Supply units go by rail in one direction in a stage.")
  require_rule(all(map_lgl(mine$hex, \(from) rail_connected(state, from, to))), "32.34", paste("No intact railway leads to", to))
  for (i in seq_along(rows)) {
    require_rule(supply_stack_ok(state, to, mine$kind[i], mine$holder[i]), "32.14", paste("Too many supply units in", to))
    state$supplies$hex[rows[i]] <- to
  }
  state |>
    set_mark("railway", "supply units", load, "stage") |>
    set_mark("railway", "supply direction", ways[!is.na(ways)], "stage") |>
    note("32.34", paste(supply_units, collapse = ", "), " go by rail to ", to)
}

port_hexes <- function(port) {
  site <- locations$hex[match(port, locations$place)]
  found <- if (length(site) == 0 || is.na(match(port, locations$place))) character() else hex_id(unlist(site))
  c(found, port)
}

port_level <- function(state, port) coalesce(state$ports$level[match(port, state$ports$port)], port_spec(port)$level)

#' @rdname motorize_supply_unit
#' @export
ship_supply_unit <- function(state, supply_unit, from = "Alexandria", to = "Tobruk", ships = character()) {
  local_rulings(state)
  row <- supply_row(state, supply_unit)
  mine <- state$supplies[row, ]
  at_sea <- str_starts(mine$hex, "at sea")
  require_rule(at_sea || mine$hex %in% port_hexes(from), "32.31", paste(supply_unit, "is not in", from))
  require_rule(get_mark(state, supply_unit, "flown") == 0, "32.37", paste(supply_unit, "was flown this stage and does not move."))
  there <- port_hexes(to)[1]
  require_rule(supply_stack_ok(state, there, mine$kind, supply_unit), "32.14", paste("Too many supply units in", to))
  if (mine$side == "commonwealth") {
    require_step(state, "arrival")
    require_rule(mine$kind != "depot", "47.33", "The Commonwealth may not move a depot by sea.")
    require_rule(all(c(from, to) %in% c("Alexandria", "Benghazi", "Tobruk")), "32.36", "Supply units sail only between Alexandria, Benghazi and Tobruk.")
    require_rule(get_mark(state, "commonwealth", "supply unit by sea") == 0, "32.36", "One supply unit goes by sea in a stage.")
    require_rule(port_level(state, to) >= 0.5 * port_spec(to)$level, "32.36", paste(to, "works below half of its capacity."))
    used <- paste("sea transfer", c(from, to))
    require_rule(!any(used %in% state$done), "32.36", "The supply unit takes the place of troops through these ports.")
    state$done <- c(state$done, used)
    state <- set_mark(state, "commonwealth", "supply unit by sea", 1, "stage")
  } else {
    require_step(state, "truck convoy", "axis")
    need <- supply_unit_limits(mine$kind)$coastal_tons
    rows <- map_int(ships, \(ship) coastal_ship_row(state, ship))
    require_rule(length(ships) %in% 1:2 && sum(get_mark(state, ships, "tonnage")) >= need, if (mine$kind == "depot") "47.34" else "32.35",
                 paste0("A ", mine$kind, " takes ", need, " tons of coastal shipping in at most two ships."))
    require_rule(all(state$supplies$hex[rows] %in% if (at_sea) mine$hex else port_hexes(from)), "32.35", "The ships are not where the supply unit is.")
    require_rule(all((get_mark(state, ships, "carries unit") > 0) == at_sea), "32.35", "The supply unit sails on in the ships that carry it.")
    require_rule(all(c(state$supplies$ammunition[rows], state$supplies$fuel[rows], state$supplies$stores[rows], state$supplies$water[rows]) == 0),
                 "56.34", "A ship carries one kind of cargo at a time.")
    require_rule(port_level(state, to) > 0, "56.33", paste(to, "is neutralized."))
    foes <- state$units$hex[state$units$active & state$units$side == "commonwealth"]
    require_rule(!any(port_hexes(to) %in% foes), "56.33", paste(to, "is held by the enemy."))
    trip <- coastal_trip(state, ships[1], to)
    require_rule(all(get_mark(state, ships, "ship cp") == 0), "56.34", "A ship loads in port at the start of the phase.")
    left <- if (at_sea) 50 else 45
    if (trip$way + 5 > left) {
      state <- stay_at_sea(state, ships, trip, max(0, trip$way - left))
      state$supplies$hex[row] <- state$supplies$hex[rows[1]]
      return(set_mark(state, ships, "carries unit", 1, "game"))
    }
    state$supplies$hex[rows] <- there
    state <- state |> set_mark(ships, "ship cp", 50 - left + trip$way + 5, "stage") |> set_mark(ships, "carries unit", 0, "game")
  }
  state$supplies$hex[row] <- there
  note(state, if (mine$side == "axis") "32.35" else "32.36", supply_unit, " goes by sea from ", from, " to ", to)
}

#' @rdname motorize_supply_unit
#' @export
fly_supply_unit <- function(state, supply_unit, to = "C2006", planes = 0) {
  local_rulings(state)
  require_step(state, organization_steps)
  to <- hex_id(to)
  row <- supply_row(state, supply_unit)
  mine <- state$supplies[row, ]
  require_rule(mine$kind != "depot", if (state$options$air) "47.35" else "32.37", "Only regular supply units are carried by air.")
  require_rule(get_mark(state, mine$side, "supply unit flown") == 0, "32.37", "A side flies one supply unit in a game-turn.")
  field <- function(hex) !on_map(hex) || place_of(state, hex) %in% c("major city", "village")
  require_rule(field(mine$hex) && field(to), "32.37", "Origin and destination are major cities, villages or off-map boxes.")
  foes <- combat_units(state, other_side(mine$side))$hex
  foes <- foes[on_map(foes)]
  require_rule(!on_map(mine$hex) || !any(hex_distance(mine$hex, foes) <= 5), "32.37", "An enemy combat unit is within five hexes of the hex of origin.")
  friends <- filter(state$units, .data$active, .data$side == mine$side)
  divisions <- filter(friends, .data$stacking >= 5, on_map(.data$hex))
  if (on_map(to)) {
    front <- hex_xy(divisions$hex)$x
    here <- hex_xy(to)$x
    ahead <- if (mine$side == "axis") here > max(front, -Inf) else here < min(front, Inf)
    require_rule(nrow(divisions) > 0 && !ahead, "32.37", "The destination lies beyond the foremost friendly division.")
  }
  staff <- filter(friends, .data$hex == .env$to, .data$headquarters, .data$stacking >= 2, !str_detect(.data$name, "(?i)battle.?group|kampfgruppe"))
  require_rule(nrow(staff) > 0, "32.37", "The destination needs a friendly division or brigade headquarters.")
  require_rule(supply_stack_ok(state, to, mine$kind, supply_unit), "32.14", paste("Too many supply units in", to))
  if (state$options$air) {
    plan <- supply_unit_airlift(mine$side, "part")
    load <- if (mine$kind == "dummy supply unit") "dummy" else if (mine$ammunition <= plan$max_ammunition && mine$fuel <= plan$max_fuel) "part" else "full"
    need <- supply_unit_airlift(mine$side, load)$planes
    require_rule(planes >= need, "47.35", paste0(supply_unit, " takes ", need, " transport planes."))
  }
  sources <- which(state$supplies$hex == mine$hex & state$supplies$side == mine$side & state$supplies$kind == "supply unit")
  state <- draw_supply(state, sources, paste("The hex of", supply_unit), fuel = 12, case = "32.37")
  row <- which(state$supplies$holder %in% supply_unit)
  if (length(row) == 0) return(note(state, "32.37", supply_unit, " burned its last fuel for the flight"))
  state$supplies$hex[row] <- to
  state |>
    set_mark(supply_unit, "flown", 1, "stage") |>
    set_mark(mine$side, "supply unit flown", 1, "turn") |>
    note(if (state$options$air) "47.35" else "32.37", supply_unit, " is flown from ", mine$hex, " to ", to)
}

#' Arrival of supply units and abstract convoys
#'
#' `plan_supply_units()` rolls for the supply units of a side at the start of a
#' game-turn (32.4, 32.43): the Axis for two game-turns later with the convoy
#' letter of the month of planning (32.44, chart 32.46), the Commonwealth for four
#' game-turns later with the period of arrival (32.45, chart 32.47). With the air
#' game depots come on top (47.4, 47.41, 47.42). `receive_supply_units()` places
#' the Commonwealth units that are due in Cairo; when more than three arrive, one
#' for every three may go to Alexandria (32.42).
#'
#' Axis supply units come by convoy (32.42, 32.6, 47.6). `plan_abstract_convoy()`
#' assigns supply units, motorization points and replacement points of the next
#' game-turn to a lane, without a tonnage limit (32.61, 47.61), at most three supply
#' units and 20 motorization points to a lane (32.62), or three regular units,
#' three depots and 25 points with the air game (47.62).
#' `attack_abstract_convoy()` is the Commonwealth attack on a lane in any weather
#' (32.63): bomb points from chart 32.66 and two dice on the bombardment table
#' (32.64), with the replacement points of the game-turn in the first lane planned
#' and the losses of 32.65 or 47.65 taken when the convoy lands. With the
#' air game convoys are found and bombed by planes (47.63, 47.64).
#'
#' `raid_alexandria()` is one of the Axis attacks on the fleet in Alexandria
#' (32.7, 32.71): their number is rolled once (32.72), one is made in a stage in
#' the fleet phase (32.73), not in a rainstorm or sandstorm on map E (32.75), and
#' the damage of 32.74 goes to ships in the harbour as the Axis likes. With the air
#' game the fleet is bombed by planes instead (47.7, 58.2).
#'
#' `remove_anti_air()` takes out the anti-aircraft units and points that have no
#' use without the air game (32.8, 32.81, 32.82, 32.83, 32.84).
#' `monthly_truck_losses()` takes the abstract losses of the month before, in the
#' first convoy stage of a month: of motorization points on map E for the
#' Commonwealth and on map A and off the map for the Axis, from truck units
#' before units that carry their own (32.57), or, with the
#' logistics game and without the air game, of trucks in proportion to type and to
#' convoys and units (58.4, 58.42). With the air and abstract logistics games
#' there is no such loss (47.51).
#'
#' @param state A game.
#' @param side `"axis"` or `"commonwealth"`.
#' @param roll One die.
#' @param hex Hex of Cairo or Alexandria.
#' @param count Supply units to place; all that are due if left out.
#' @param kind `"supply unit"` or `"depot"`.
#' @param lane Lane number.
#' @param supply_units,depots,motorization,replacements Cargo of the lane.
#' @param division_hex Hex of the westernmost qualifying Commonwealth division; the
#'   westernmost division on the map if left out.
#' @param dice Two dice, 11 to 66.
#' @param ships Damage points by ship name; if left out the ships in harbour take them
#'   in turn, each up to its guns.
#' @param campaign Whether it is a campaign game; by default read from the scenario of the game (32.72).
#' @param plan_roll The die for the number of attacks, used at the first attack.
#'
#' @returns A game.
#' @family abstract rules
#' @export
#' @examples
#' game <- game_new(example_map(), turn = 40, strict = FALSE) |>
#'   plan_supply_units("axis", roll = 4) |>
#'   plan_supply_units("commonwealth", roll = 3)
#' game_log(game)
#' game_new(example_map(), turn = 20, strict = FALSE) |>
#'   add_custom_unit("88", "German", "C2002", strength_of("Light (20mm and 37mm Flak)", 2)) |>
#'   remove_anti_air() |>
#'   game_log()
#'
#' # The Axis units planned above go into a lane a game-turn later, the convoy is
#' # attacked as it sails, and the Commonwealth units arrive in Cairo
#' game$clock$turn <- 41
#' game <- plan_abstract_convoy(game, lane = 2, supply_units = 2, motorization = 20)
#' game$clock$turn <- 42
#' game <- attack_abstract_convoy(game, lane = 2, division_hex = "C2105", dice = 66)
#' game$clock$turn <- 44
#' game <- receive_supply_units(game, "commonwealth", "E1730")
#' game_log(game)[, c("turn", "case", "text")]
#'
#' # A raid on the fleet in Alexandria
#' game_new(example_map(), strict = FALSE) |>
#'   add_ship("Warspite", "BB", gun = 6, aa = 12, hex = "Alexandria") |>
#'   raid_alexandria(roll = 6, dice = 11, plan_roll = 2) |>
#'   game_log()
#'
#' # Motorization points lost on map E in the first game-turn of November 1940
#' game_new(example_map(), turn = date_turn(1940, 11, 1), strict = FALSE) |>
#'   add_custom_unit("Rear", "Commonwealth", "E2002", category = "truck", trucks = c(0, 100, 0)) |>
#'   monthly_truck_losses("commonwealth") |>
#'   game_log(1)
plan_supply_units <- function(state, side = "axis", roll = roll_d6()) {
  local_rulings(state)
  require_step(state, "convoy schedule")
  require_rule(!state$options$logistics, "32.0", "Supply units are used only without the logistics game.")
  require_rule(get_mark(state, side, "supply units planned") == 0, "32.43", "Supply units are planned once in a game-turn.")
  turn <- state$clock$turn
  lead <- if (side == "axis") 2 else 4
  units <- supply_units_arriving(side, if (side == "axis") turn else turn + lead, roll)
  depots <- if (state$options$air) depots_arriving(side, units, turn + lead) else 0
  state |>
    set_mark(side, paste("supply units due", turn + lead), units, "game") |>
    set_mark(side, paste("depots due", turn + lead), depots, "game") |>
    set_mark(side, "supply units planned", 1, "turn") |>
    note(if (side == "axis") "32.44" else "32.45", side, " plans ", units, " supply units", if (depots > 0) paste(" and", depots, "depots (47.41)") else "",
         " for game-turn ", turn + lead)
}

#' @rdname plan_supply_units
#' @export
receive_supply_units <- function(state, side = "commonwealth", hex = "E1730", count = NULL, kind = c("supply unit", "depot")) {
  local_rulings(state)
  kind <- match.arg(kind)
  require_step(state, "arrival")
  require_rule(side == "commonwealth", "32.42", "Axis supply units arrive by convoy.")
  hex <- hex_id(hex)
  turn <- state$clock$turn
  mark <- paste(if (kind == "depot") "depots due" else "supply units due", turn)
  due <- get_mark(state, side, mark)
  count <- count %||% due
  require_rule(count <= due, if (kind == "depot") "47.42" else "32.45", paste(due, kind, "are due."))
  total <- get_mark(state, side, paste(mark, "in all"), missing = due)
  state <- set_mark(state, side, paste(mark, "in all"), total, "turn")
  cairo <- port_hexes("Cairo")
  far <- !hex %in% cairo
  if (far) {
    sent <- get_mark(state, side, paste("sent to Alexandria", turn)) + count
    require_rule(hex %in% port_hexes("Alexandria") && sent <= alexandria_share(total), "32.42",
                 "Supply units are placed in Cairo; of more than three, one in three may go to Alexandria.")
    state <- set_mark(state, side, paste("sent to Alexandria", turn), sent, "turn")
  }
  for (i in seq_len(count)) state <- add_supply_unit(state, hex, side, kind)
  state |>
    set_mark(side, mark, due - count, "game") |>
    note("32.42", count, " ", kind, "s arrive in ", hex)
}

convoy_key <- function(turn, lane) paste("convoy", turn, lane)

#' @rdname plan_supply_units
#' @export
plan_abstract_convoy <- function(state, lane = 2, supply_units = 0, depots = 0, motorization = 0, replacements = 0) {
  local_rulings(state)
  require_step(state, "convoy schedule")
  require_rule(!state$options$logistics, "32.61", "With the logistics game convoys carry tonnage, see plan_convoy().")
  sails <- state$clock$turn + 1
  open <- filter(convoy_lanes(sails), .data$lane == .env$lane)
  require_rule(nrow(open) == 1, "56.14", paste("Lane", lane, "is closed."))
  require_rule(open$port != "Bizerta" || get_mark(state, "Bizerta", "open") > 0, "55.17", "Bizerta is closed.")
  air <- state$options$air
  require_rule(depots == 0 || air, "47.14", "Depots are used only with the air game.")
  key <- convoy_key(sails, lane)
  cargo <- c(`supply units` = supply_units, depots = depots, motorization = motorization, replacements = replacements) +
    map_dbl(c("supply units", "depots", "motorization", "replacements"), \(item) get_mark(state, key, item))
  limit <- if (air) 25 else 20
  require_rule(cargo[["supply units"]] <= 3 && cargo[["depots"]] <= 3 && cargo[["motorization"]] <= limit, if (air) "47.62" else "32.62",
               paste0("A lane takes three supply units", if (air) ", three depots" else "", " and ", limit, " motorization points."))
  lanes <- convoy_lanes(sails)$lane
  booked <- \(item) sum(map_dbl(setdiff(lanes, lane), \(other) get_mark(state, convoy_key(sails, other), item)))
  require_rule(booked("supply units") + cargo[["supply units"]] <= get_mark(state, "axis", paste("supply units due", sails)), "32.44",
               paste("The Axis planned", get_mark(state, "axis", paste("supply units due", sails)), "supply units for game-turn", sails))
  require_rule(booked("depots") + cargo[["depots"]] <= get_mark(state, "axis", paste("depots due", sails)), "47.41", "The Axis gets one depot for each regular supply unit.")
  if (!any(state$convoys$turn == sails & state$convoys$lane == lane)) {
    state$convoys <- bind_rows(state$convoys, tibble(turn = sails, lane = lane, tons = 0, ammunition = 0, fuel = 0, stores = 0,
                                                     spotted = FALSE, lost_percent = 0, arrived = FALSE))
  }
  for (item in names(cargo)) state <- set_mark(state, key, item, cargo[[item]], "game")
  state <- book_replacements(state, sails, lane)
  note(state, if (air) "47.61" else "32.61", "lane ", lane, " carries ", cargo[["supply units"]], " supply units, ", cargo[["depots"]], " depots, ",
       cargo[["motorization"]], " motorization points and ", cargo[["replacements"]], " replacement points")
}

#' @rdname plan_supply_units
#' @export
attack_abstract_convoy <- function(state, lane = 2, division_hex = NULL, dice = roll_d66()) {
  local_rulings(state)
  require_step(state, "convoy resolution")
  require_rule(!state$options$air, "47.64", "With the air game convoys are bombed by planes.")
  turn <- state$clock$turn
  row <- which(state$convoys$turn == turn & state$convoys$lane == lane & !state$convoys$arrived)
  require_rule(length(row) > 0, "32.63", paste("No convoy uses lane", lane))
  key <- convoy_key(turn, lane)
  require_rule(get_mark(state, key, "attacked") == 0, "32.63", "Each arriving convoy is attacked once.")
  if (is.null(division_hex)) {
    divisions <- filter(state$units, .data$active, .data$side == "commonwealth", .data$stacking >= 5, on_map(.data$hex))
    divisions <- divisions[!map_lgl(divisions$unit_id, \(id) unit_is_shell(state, id)), ]
    division_hex <- if (nrow(divisions) < 2) NA_character_ else divisions$hex[order(hex_xy(divisions$hex)$x)][2]
  }
  bombs <- if (is.na(division_hex)) 0 else abstract_convoy_bombs(lane, division_hex)
  percent <- if (bombs <= 0) 0 else bombard("axis convoy", bombs, roll = dice)
  state$convoys$lost_percent[row] <- percent
  state |>
    set_mark(key, "attacked", 1, "turn") |>
    note("32.64", "the convoy in lane ", lane, " is attacked with ", bombs, " bomb points and loses ", percent, "%")
}

land_abstract_convoy <- function(state, convoy, port, site) {
  key <- convoy_key(convoy$turn, convoy$lane)
  cargo <- map_dbl(set_names(c("supply units", "depots", "motorization", "replacements")), \(item) get_mark(state, key, item))
  lost <- abstract_convoy_losses(convoy$lost_percent, cargo[["supply units"]], cargo[["motorization"]], cargo[["replacements"]], cargo[["depots"]])
  regular <- cargo[["supply units"]] - lost$supply_units - min(lost$either, cargo[["supply units"]])
  depots <- cargo[["depots"]] - max(0, lost$either - cargo[["supply units"]])
  for (i in seq_len(regular)) state <- add_arriving_supply_unit(state, site, "supply unit")
  for (i in seq_len(depots)) state <- add_arriving_supply_unit(state, site, "depot")
  points <- cargo[["motorization"]] - lost$motorization
  if (points > 0) state <- add_custom_unit(state, paste("motorization", convoy$turn, convoy$lane), "German", site, category = "truck", trucks = c(0, points, 0))
  state |>
    sink_replacements(convoy$turn, convoy$lane, convoy$lost_percent) |>
    set_mark(key, "losses taken", 1, "game") |>
    set_mark(key, "replacements lost", lost$replacements, "turn") |>
    note(if (state$options$air) "47.65" else "32.65", "lane ", convoy$lane, " lands ", regular, " supply units, ", depots, " depots and ", points,
         " motorization points at ", port, "; ", lost$replacements, " replacement points are lost")
}

add_arriving_supply_unit <- function(state, hex, kind) {
  limits <- supply_unit_limits(kind)
  made <- get_mark(state, "axis", "supply units made") + 1
  state$supplies <- bind_rows(state$supplies, tibble(hex = hex, side = "axis", kind = kind, holder = paste("axis supply", made),
                                                     ammunition = limits$ammunition, fuel = limits$fuel, stores = 0, water = 0))
  if (kind == "supply unit") state <- set_mark(state, "axis", "supply units received", get_mark(state, "axis", "supply units received") + 1, "game")
  state |>
    set_mark("axis", "supply units made", made, "game") |>
    set_mark("game", "abstract supply", 1, "game")
}

#' @rdname plan_supply_units
#' @export
raid_alexandria <- function(state, ships = NULL, roll = roll_d6(), dice = roll_d66(), campaign = state$options$group %in% 5,
                            plan_roll = roll_d6()) {
  local_rulings(state)
  require_step(state, "fleet")
  require_rule(!state$options$air, "47.7", "With the air game the fleet is bombed by planes.")
  left <- get_mark(state, "axis", "fleet attacks left", missing = fleet_attacks(plan_roll, campaign))
  require_rule(left > 0, "32.72", "The Axis has made all its attacks on the fleet.")
  require_rule(get_mark(state, "axis", "fleet attack") == 0, "32.73", "One attack on the fleet in a stage.")
  storm <- state$weather$kind %in% c("rainstorm", "sandstorm") && "E" %in% state$weather$sections
  require_rule(!storm, "32.75", "No attack in a rainstorm or sandstorm on map E.")
  damage <- attack_fleet(roll, dice, campaign)
  harbour <- state$ships$ship[state$ships$hex %in% port_hexes("Alexandria")]
  require_rule(all(names(ships) %in% harbour) && !anyDuplicated(names(ships)), "32.74", "The damage goes to ships in Alexandria harbour only.")
  require_rule(all(ships >= 0) && sum(ships) <= damage && all(ships <= state$ships$current[match(names(ships), state$ships$ship)]), "32.74",
               paste("The attack has", damage, "damage points to spread, and no ship takes more than its gun rating."))
  state <- state |>
    set_mark("axis", "fleet attacks left", left - 1, "game") |>
    set_mark("axis", "fleet attack", 1, "stage") |>
    set_mark("axis", "harbour struck", 1, "stage") |>
    note("32.74", "the fleet in Alexandria takes ", damage, " damage points")
  if (is.null(ships)) return(usual_spread(state, damage))
  for (ship in names(ships)[ships > 0]) state <- hit_ship(state, ship, ships[[ship]])
  state
}

#' @rdname plan_supply_units
#' @export
remove_anti_air <- function(state) {
  local_rulings(state)
  require_rule(!state$options$air, "32.8", "Anti-aircraft units stay in play with the air game.")
  guns <- state$strength$unit_id[state$strength$class %in% "anti-air" & state$strength$toe > 0]
  units <- filter(state$units, .data$active, .data$unit_id %in% guns | .data$category == "anti-air" | .data$id_code %in% c("z", "bb", "ss", "tt", "uu"))
  for (i in seq_len(nrow(units))) {
    unit <- units[i, ]
    whole <- abstract_anti_air(unit$nation, unit$id_code)$unit_removed || unit$side == "commonwealth" && unit$category == "anti-air"
    rows <- which(state$strength$unit_id == unit$unit_id & state$strength$class %in% "anti-air" & state$strength$toe > 0)
    out <- rows[map_lgl(state$strength$model[rows], \(weapon) whole || abstract_anti_air(unit$nation, unit$id_code, weapon)$points_removed)]
    if (length(out) > 0) state$strength$toe[out] <- 0
    bare <- sum(state$strength$toe[state$strength$unit_id == unit$unit_id]) <= 0
    if (whole || length(out) > 0 && bare) state <- leave_play(state, unit$unit_id)
    case <- switch(unit$nation, Commonwealth = "32.81", German = "32.82", "32.83")
    if (whole || length(out) > 0) state <- note(state, case, unit$name, if (whole || bare) " is removed from play" else " loses its anti-air points")
  }
  state
}

#' @rdname plan_supply_units
#' @export
monthly_truck_losses <- function(state, side = "axis") {
  local_rulings(state)
  require_step(state, c("convoy schedule", "convoy resolution"))
  turn <- state$clock$turn
  require_rule(turn_date(turn)$week == 1, "32.57", "Losses are taken in the first convoy stage of a month.")
  abstract <- !state$options$logistics
  require_rule(!state$options$air, if (abstract) "47.51" else "58.42", "With the air game trucks are lost to planes only.")
  require_rule(get_mark(state, side, "truck losses taken") == 0, "32.57", "The losses of the month are taken once.")
  types <- c("light", "medium", "heavy")
  mine <- filter(state$units, .data$active, .data$side == .env$side, .data$light + .data$medium + .data$heavy > 0)
  total <- sum(mine$light + mine$medium + mine$heavy)
  home <- if (side == "axis") !on_map(mine$hex) | str_starts(mine$hex, "A") else str_starts(mine$hex, "E")
  state <- set_mark(state, side, "truck losses taken", 1, "turn")
  if (abstract) {
    left <- min(truck_losses(turn, side, total), sum((mine$light + mine$medium + mine$heavy)[home]))
    lost <- left
    # 32.57: the owner takes them from where he likes; truck units go first, off the map before on it, and units that ride last.
    for (i in which(home)[order(mine$category[home] != "truck", on_map(mine$hex[home]))]) {
      for (type in types) {
        part <- min(left, mine[[type]][i])
        state$units[[type]][match(mine$unit_id[i], state$units$unit_id)] <- mine[[type]][i] - part
        left <- left - part
      }
    }
    return(note(state, "32.57", side, " loses ", lost, " of ", total, " motorization points"))
  }
  percent <- if (total == 0) 0 else 100 * truck_losses(turn, side, 1000) / 1000
  convoy <- mine$category == "truck"
  share <- spread_truck_losses(map_dbl(types, \(type) sum(mine[[type]][convoy])), map_dbl(types, \(type) sum(mine[[type]][!convoy])), percent)
  before <- map(set_names(mine$unit_id), \(id) trucks_of(state, id))
  for (group in c("convoy", "attached")) {
    for (k in 1:3) {
      left <- share[[group]][k]
      for (i in which(convoy == (group == "convoy"))) {
        part <- min(left, mine[[types[k]]][i])
        state$units[[types[k]]][match(mine$unit_id[i], state$units$unit_id)] <- mine[[types[k]]][i] - part
        left <- left - part
      }
    }
  }
  for (id in mine$unit_id) state <- lose_cargo(state, id, before[[as.character(id)]])
  note(state, "58.42", side, " loses ", sum(share$convoy), " truck points in convoys and ", sum(share$attached), " with units (", percent, "%)")
}

#' Prisoners left without guards in the desert
#'
#' Players may not march prisoners into the deep desert and then withdraw the
#' guards so that the escapees die of thirst (28.24). `stranded_prisoners()` lists
#' the groups of prisoners that have fewer guards than they need (28.14) in a
#' hex without water for them and with no unit of their own side within eight
#' hexes on foot, which is as far as the 8 capability points of 28.24 reach. The
#' rule is one of conduct: the engine can show the cases, not judge the intent.
#'
#' @param state A game.
#'
#' @returns A tibble with `hex`, `side` (the captor), `points`, `guards` and
#'   `escaping`, the points that would get away.
#' @family raiders and prisoners
#' @export
#' @examples
#' stranded_prisoners(game_new())
stranded_prisoners <- function(state) {
  local_rulings(state)
  held <- filter(camps(state$prisoners), .data$points > 0, on_map(.data$hex))
  out <- mutate(held, escaping = numeric(nrow(held)))[0, ]
  for (i in seq_len(nrow(held))) {
    group <- held[i, ]
    gone <- prisoner_care(group$points, group$guards, FALSE)$escaped
    if (gone <= 0) next
    own <- other_side(group$side)
    friends <- unique(filter(state$units, .data$active, .data$side == .env$own, on_map(.data$hex))$hex)
    near <- any(map_lgl(friends, \(hex) hex_distance(group$hex, hex) <= 8 && hexes_within(state, group$hex, hex, 8, mover = "foot")))
    wet <- !is.na(water_source(state, group$hex, own)) || place_of(state, group$hex) %in% c("oasis", "village", "bir")
    if (!near && !wet) out <- bind_rows(out, mutate(group, escaping = gone))
  }
  out
}
