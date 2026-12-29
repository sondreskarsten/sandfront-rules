#' Supplies in a game
#'
#' `add_dump()` places supplies in a hex and `stock()` adds up what a side can use
#' there. `load_supplies()` moves supplies between a dump and a unit's trucks: free in
#' the supply distribution segment, two capability points at other times (53.24,
#' 6.3). A convoy with no points left neither loads nor unloads (53.24), a hex takes
#' no more than chart 54.12 allows (54.13, and the supply distribution segment of
#' 48.0), supplies that came by rail stay for the stage (54.35) and supplies a truck
#' unloaded do not leapfrog on another truck (53.25). Only trucks carry cargo
#' (49.2). The load of a unit follows its trucks: what is lost with them (12.46,
#' 40.62, 41.32), captured (50.16, 51.16), split off or left in play goes the same
#' way, and room taken by replacement points that ride along is not there for
#' supplies. `build_dump()` opens a dump (24.9, 54.1, 54.11) with a unit that has a
#' strength point, not in an enemy zone of control, also when a friendly unit
#' stands there (10.26 lifts the zone for movement only), nor in a sandstorm or a
#' rainstorm (29.42, 29.54). Dummies may not pass half of the real dumps in play
#' (chart 24.17, open point F219). `demolish_dump()` blows
#' one up (54.14). `draw_from_well()` and `treat_water()` use wells (52.1, 52.11,
#' 52.14, 52.16, 52.17) and pipelines (52.23). When the logistics game is played,
#' movement and combat take their fuel and ammunition from the stock in the hex,
#' own trucks first; that of second and third line trucks must be unloaded (49.15,
#' 49.16, 50.15). The owner may choose any source in the hex: after
#' `draw_first(source = "dump")` a unit draws on the dump and spares its own load
#' (49.16). Vehicles left without water do not move (52.5, 52.51).
#'
#' A combat unit also carries enough ammunition by itself to fire once (50.0,
#' 50.17). `ammunition_load()` gives that amount for a unit: for each strength
#' point the rate of the costliest fire it can make (chart 50.2).
#' `issue_ammunition()` fills the loads from the stock in the hex of each unit; a
#' game does this when the supply distribution and tactical shipping segments
#' are over. A unit spends its own load before any other ammunition, no other
#' unit can use it, it goes where the unit goes, and `stock()` counts the loads
#' of the units in the hex. `fill_tanks()` does the same with fuel, at no cost in
#' points, up to `fuel_load()`: what each weapon burns when it moves its own
#' whole allowance and what the tanks of the trucks hold by chart 54.2 (49.14, 49.16). It then runs on its own tanks, away from any dump (49.15). An
#' enemy combat unit that enters a hex captures its dump with a third of the
#' ammunition and half of the stores (50.16, 51.16), removes a dummy (54.12) and
#' destroys a pipeline (52.25).
#'
#' @inheritSection game_actions Units out of play
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F62 (inferred): From which trucks may units draw supplies directly? Played, reading B: first line
#'   trucks only. Reading A: all trucks in the hex.
#' @param state A game.
#' @param hex Hex name.
#' @param side Side.
#' @param ammunition,fuel,stores,water Points; use `Inf` for unlimited supplies.
#' @param kind `"dump"`, `"dummy"` or `"supply unit"`.
#' @param unit Unit number or name.
#' @param units Unit numbers or names; all combat units if left out.
#' @param unload Whether supplies go from the unit to the dump.
#' @param extra_thirds Extra thirds of the allowance, 0 to 2.
#' @param just_captured,enemy_cp See [blow_dump()]; `NULL` reads them from the game.
#' @param roll,check Dice.
#' @param attempt `"poison"` or `"sweeten"`.
#' @param source `"own load"` or `"dump"`: what the unit uses first.
#' @param retreating Whether the unit blows the dump as it retreats before combat:
#'   one third of the allowance only, and it must leave the hex (54.14).
#'
#' @returns A game; `stock()` a tibble.
#' @family supply
#' @export
#' @examples
#' game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
#'   add_custom_unit("1 Test", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4)) |>
#'   add_dump("C2002", "commonwealth", ammunition = 40, fuel = 100)
#' game <- move_unit(game, "1 Test", "C2003")
#' stock(game, "C2002", "commonwealth")
#'
#' # The load the unit carries by itself, filled from a dump in its hex
#' ammunition_load(game, "1 Test")
#' game <- add_dump(game, "C2003", "commonwealth", ammunition = 20)
#' issue_ammunition(game)$supplies
#'
#' # The fuel in its own tanks
#' fuel_load(game, "1 Test")
#' tanked <- add_dump(game, "C2003", "commonwealth", fuel = 200) |>
#'   advance_to("movement") |>
#'   fill_tanks("1 Test")
#' tanked$supplies
#' # The owner spares the fuel in the tanks and moves on that of the dump
#' draw_first(tanked, "1 Test", "dump") |>
#'   move_unit("1 Test", "C2004") |>
#'   stock("C2003", "commonwealth")
#'
#' # Trucks load at a dump, engineers build one, a unit blows one up, and a unit
#' # at a bir draws water and then poisons the well
#' supply <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
#'   add_custom_unit("Convoy", "Commonwealth", "C2004", category = "truck", trucks = c(0, 10, 0)) |>
#'   add_custom_unit("RE", "Commonwealth", "C2004", strength_of("m", 3, "Commonwealth"),
#'                   category = "engineer") |>
#'   add_custom_unit("Rear", "Commonwealth", "C2004", strength_of("m", 6, "Commonwealth")) |>
#'   add_custom_unit("Foot", "Commonwealth", "C1808", strength_of("m", 6, "Commonwealth")) |>
#'   add_dump("C2004", "commonwealth", fuel = 1000, stores = 100) |>
#'   load_supplies("Convoy", fuel = 50) |>
#'   build_dump("RE") |>
#'   demolish_dump("Rear", roll = 4) |>
#'   draw_from_well("Foot", roll = 5, check = 6) |>
#'   treat_water("Foot", "poison", roll = 1)
#' game_log(supply)[, c("case", "text")]
#' supply$supplies
add_dump <- function(state, hex, side = "commonwealth", ammunition = 0, fuel = 0, stores = 0, water = 0, kind = "dump") {
  local_rulings(state)
  if (kind == "dump") state <- set_mark(state, hex_id(hex), "dump built", 1, "game")
  put_supplies(state, hex_id(hex), side, if (kind == "dummy dump") "dummy" else kind, NA_character_, ammunition, fuel, stores, water)
}

put_supplies <- function(state, hex, side, kind, holder, ammunition = 0, fuel = 0, stores = 0, water = 0) {
  row <- which(state$supplies$hex == hex & state$supplies$side == side & state$supplies$kind == kind & state$supplies$holder %in% holder)
  if (length(row) == 0) {
    state$supplies <- add_rows(state$supplies, list(hex = hex, side = side, kind = kind, holder = as.character(holder),
                                                    ammunition = ammunition, fuel = fuel, stores = stores, water = water))
    return(state)
  }
  amounts <- list(ammunition = ammunition, fuel = fuel, stores = stores, water = water)
  for (column in names(amounts)) state$supplies <- set_cells(state$supplies, column, row, state$supplies[[column]][row] + amounts[[column]])
  state
}

usable_supplies <- function(state, hex, side, holder = NULL) {
  shared <- which(state$supplies$hex == hex & state$supplies$side == side)
  convoys <- unloading_trucks(state)
  shared <- shared[!state$supplies$holder[shared] %in% as.character(convoys) & !state$supplies$kind[shared] %in% c(supply_kinds, "ship", "dummy", "load", "wreck")]
  c(own_loads(state, holder), shared)
}

# 49.16, 50.15, F62: second and third line trucks unload before a unit may use their cargo; under reading A a unit draws
# on every truck in its hex.
unloading_trucks <- function(state) {
  if (ruling("F62") == "A") return(character())
  state$units$unit_id[state$units$category == "truck"]
}

usable_stock <- function(state, hex, side, holder = NULL) {
  rows <- state$supplies[usable_supplies(state, hex, side, holder), ]
  tibble(ammunition = sum(rows$ammunition), fuel = sum(rows$fuel), stores = sum(rows$stores), water = sum(rows$water))
}

# 50.0, 50.17: the load a unit carries by itself is its own and goes where the unit is.
own_loads <- function(state, id) {
  if (is.null(id)) return(integer())
  loads <- which(state$supplies$kind == "load")
  loads[state$supplies$holder[loads] %in% as.character(id)]
}

loads_in <- function(state, hex, side) {
  here <- state$units$unit_id[state$units$active & state$units$hex == hex & state$units$side == side]
  own_loads(state, here)
}

#' @rdname add_dump
#' @export
stock <- function(state, hex, side = "commonwealth") {
  local_rulings(state)
  as_tibble(map(c(ammunition = "ammunition", fuel = "fuel", stores = "stores", water = "water"), \(kind) held_in(state, hex, side, kind)))
}

held_in <- function(state, hex, side, kind) {
  hex <- hex_id(hex)
  sum(state$supplies[[kind]][c(usable_supplies(state, hex, side), loads_in(state, hex, side))])
}

take_supplies <- function(state, hex, side, ammunition = 0, fuel = 0, stores = 0, water = 0, holder = NA, case = "49.15", partial = FALSE) {
  rows <- usable_supplies(state, hex, side, if (all(is.na(holder))) NULL else holder)
  rows <- rows[order(!state$supplies$holder[rows] %in% as.character(holder), decreasing = isTRUE(get_mark(state, holder[1], "draws on dumps") == 1))]
  wanted <- c(ammunition = ammunition, fuel = fuel, stores = stores, water = water)
  for (kind in names(wanted)[wanted > 0]) {
    held <- state$supplies[[kind]]
    have <- sum(held[rows])
    require_rule(partial || have >= wanted[[kind]], case, paste0("There are ", have, " points of ", kind, " in ", hex, "; ", wanted[[kind]], " are needed."))
    left <- min(wanted[[kind]], have)
    for (row in rows) {
      part <- min(left, held[row])
      if (is.finite(held[row])) held[row] <- held[row] - part
      left <- left - part
    }
    state$supplies <- set_cells(state$supplies, kind, seq_along(held), held)
  }
  state
}

#' @rdname add_dump
#' @export
draw_first <- function(state, unit, source = c("own load", "dump")) {
  local_rulings(state)
  source <- arg_match(source)
  me <- unit_in_play(state, unit)
  set_mark(state, me$unit_id, "draws on dumps", as.numeric(source == "dump"), "game") |>
    note("49.16", me$name, " uses the supplies of its ", source, " first")
}

# 49.12: motorcycles use no fuel.
fuelled_strength <- function(state, id) {
  table <- strength_in(state, id)
  if (unit_symbol(id) %in% c("mcinf", "mcrec")) table$fuel_rate <- 0
  table
}

burn_fuel <- function(state, me, ids, moving, stages = 1, chosen = TRUE) {
  if (!state$options$logistics) return(abstract_move_fuel(state, me, ids, moving))
  if (me$category == "sgsu") return(state)
  require_rule(me$no_water == 0 || unit_mover(state, me$unit_id) == "foot", "52.51", paste(me$name, "has no water for its vehicles and may not move."))
  if (moving > 0) {
    over <- me$cp_spent + moving > unit_cpa(state, me$unit_id)
    for (id in ids) {
      limits <- supply_limits(state, id)
      barred <- chosen && over && !limits$may_exceed_cpa && limits$case %in% c("52.52", "52.6")
      require_rule(!barred, limits$case, paste0(unit_of(state, id)$name, " lacks ", limits$lacks, " and may not choose to pass its allowance."))
    }
    state <- charge_vehicle_water(state, ids)
  }
  steps <- function(id, cp) {
    row <- match(id, state$units$unit_id)
    fuel_use(fuelled_strength(state, id), cp, state$units$light[row] + state$units$medium[row] + state$units$heavy[row])
  }
  for (id in ids) {
    moved <- state$units$cp_moved[match(id, state$units$unit_id)]
    needed <- stages * (steps(id, moved + moving) - steps(id, moved))
    if (me$category == "truck") {
      own <- which(state$supplies$holder %in% as.character(id))
      if (sum(state$supplies$fuel[own]) >= needed && length(own) > 0) {
        state <- take_from_rows(state, own, "fuel", needed)
        next
      }
    }
    state <- take_supplies(state, me$hex, me$side, fuel = needed, holder = id, case = "49.16")
  }
  state
}

#' @rdname add_dump
#' @export
ammunition_load <- function(state, unit) {
  local_rulings(state)
  ammunition_loads(state, unit_of(state, unit)$unit_id)
}

ammunition_loads <- function(state, ids) {
  units <- state$units[match(ids, state$units$unit_id), ]
  table <- state$strength[which(state$strength$unit_id %in% ids & state$strength$toe > 0), ]
  heavy <- heavy_infantry(state, ids)[match(table$unit_id, ids)]
  can <- function(rating) coalesce(table[[rating]], 0) > 0
  rates <- list(
    if_else(can("barrage"), ammunition_use(1, "barrage"), 0),
    if_else(can("anti_armor"), ammunition_use(1, "anti-armor"), 0),
    if_else(can("anti_air"), ammunition_use(1, "anti-air"), 0),
    if_else(can("close_assault_attack") | can("close_assault_defense"), ammunition_use(1, "assault", table$class, heavy), 0)
  )
  rate <- if (played_reading("F154") == "B") reduce(rates, `+`) else do.call(pmax, rates)
  need <- sum_by(rate * table$toe, match(table$unit_id, ids), length(ids))
  if_else(units$category %in% c("truck", "sgsu", "replacement", "raider"), 0, need)
}

#' @rdname add_dump
#' @export
issue_ammunition <- function(state, units = NULL) {
  local_rulings(state)
  if (!state$options$logistics) return(state)
  if (!is.null(units)) require_step(state, "supply distribution")
  ids <- if (!is.null(units)) ids_in_play(state, units) else filter(state$units, .data$active, !.data$category %in% c("truck", "sgsu", "replacement", "raider"))$unit_id
  issued <- 0
  full <- ammunition_loads(state, ids)
  at <- match(ids, state$units$unit_id)
  for (i in seq_along(ids)) {
    id <- ids[i]
    hex <- state$units$hex[at[i]]
    side <- state$units$side[at[i]]
    mine <- own_loads(state, id)
    if (length(mine) > 0) state$supplies <- set_cells(state$supplies, "hex", mine, hex)
    wanted <- full[i] - sum(state$supplies$ammunition[mine])
    if (wanted <= 0) next
    shared <- usable_supplies(state, hex, side)
    part <- min(wanted, sum(state$supplies$ammunition[shared]))
    if (part <= 0) next
    state <- take_supplies(state, hex, side, ammunition = part, case = "50.17") |>
      put_supplies(hex, side, "load", as.character(id), ammunition = part)
    issued <- issued + part
  }
  if (issued > 0) state <- note(state, "50.17", "units take ", issued, " ammunition as their own load")
  state
}

#' @rdname add_dump
#' @export
fuel_load <- function(state, unit) {
  local_rulings(state)
  me <- unit_of(state, unit)
  if (me$category == "sgsu") return(0)
  fuel_capacity(fuelled_strength(state, me$unit_id)) + sum(trucks_of(state, me$unit_id) * map_dbl(truck_types, truck_load, cargo = "fuel_capacity"))
}

#' @rdname add_dump
#' @export
fill_tanks <- function(state, units) {
  local_rulings(state)
  require_step(state, c("supply distribution", "movement", "truck convoy"))
  for (id in ids_in_play(state, units)) {
    me <- unit_of(state, id)
    wanted <- fuel_load(state, id) - sum(state$supplies$fuel[own_loads(state, id)])
    part <- min(wanted, sum(state$supplies$fuel[usable_supplies(state, me$hex, me$side)]))
    if (part <= 0) next
    state <- take_supplies(state, me$hex, me$side, fuel = part, case = "49.16") |>
      put_supplies(me$hex, me$side, "load", as.character(id), fuel = part) |>
      note("49.16", me$name, " fills up with ", part, " fuel")
  }
  state
}

start_tanks <- function(state) {
  if (!state$options$logistics || ruling("F202") != "B") return(state)
  for (id in filter(state$units, .data$active, on_map(.data$hex))$unit_id) {
    me <- unit_of(state, id)
    state <- put_supplies(state, me$hex, me$side, "load", as.character(id), fuel = fuel_load(state, id))
  }
  state
}

carry_cargo <- function(state, ids, hex) {
  state$supplies$hex[state$supplies$holder %in% as.character(ids)] <- hex
  capture_in_hex(state, ids, hex)
}

cargo_key <- function(hex, side, kind) paste("cargo", hex, side, kind)

dump_place <- function(state, hex, side) {
  if (!on_map(hex)) return("off-map")
  place <- place_of(state, hex)
  if (place %in% "major city") return("major city")
  if (get_mark(state, hex, "dump built") == 0) "no dump" else if (place %in% "village") "village" else "other"
}

require_room <- function(state, hex, side, amounts) {
  room <- unlist(dump_capacity(dump_place(state, hex, side)))
  held <- unlist(stock_of_dumps(state, hex, side))[names(room)]
  amounts <- unlist(amounts)[names(room)]
  require_rule(all(amounts == 0 | held + amounts <= room), "54.13", paste0("The hex ", hex, " holds at most ", paste(room, names(room), collapse = ", "), "."))
}

cargo_share <- function(trucks, ammunition = 0, fuel = 0, stores = 0, water = 0) {
  amounts <- c(ammunition = ammunition, fuel = fuel, stores = stores, water = water)
  used <- names(amounts)[amounts != 0]
  sum(vapply(used, \(cargo) amounts[[cargo]] / sum(trucks * room_rates(cargo)), numeric(1)))
}

room_rates <- function(cargo) {
  if (is.null(derived_cache$room[[cargo]])) derived_cache$room[[cargo]] <- map_dbl(c("light", "medium", "heavy"), \(type) truck_load(type, cargo))
  derived_cache$room[[cargo]]
}

#' @rdname add_dump
#' @export
load_supplies <- function(state, unit, ammunition = 0, fuel = 0, stores = 0, water = 0, unload = FALSE) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  free <- current_step(state)$key == "supply distribution"
  own <- state$supplies[state$supplies$holder %in% as.character(me$unit_id) & state$supplies$kind != "load", ]
  trucks <- c(me$light, me$medium, me$heavy)
  amounts <- c(ammunition = ammunition, fuel = fuel, stores = stores, water = water)
  cost <- if (free) 0 else action_cost("load or unload trucks")
  if (me$category == "truck" && cost > 0) {
    require_rule(me$cp_spent + cost <= unit_cpa(state, me$unit_id), "53.24", paste(me$name, "has no points left to load or unload."))
  }
  if (unload) {
    require_rule(nrow(own) > 0 && all(c(own$ammunition, own$fuel, own$stores, own$water) >= c(ammunition, fuel, stores, water)), "53.24", paste(me$name, "does not carry that much."))
    require_room(state, me$hex, me$side, amounts)
    row <- which(state$supplies$holder %in% as.character(me$unit_id) & state$supplies$kind != "load")
    state$supplies[row, c("ammunition", "fuel", "stores", "water")] <- state$supplies[row, c("ammunition", "fuel", "stores", "water")] - list(ammunition, fuel, stores, water)
    state <- put_supplies(state, me$hex, me$side, "dump", NA_character_, ammunition, fuel, stores, water)
    for (kind in names(amounts)[amounts > 0]) {
      key <- cargo_key(me$hex, me$side, kind)
      state <- state |>
        set_mark(key, "moved", get_mark(state, key, "moved") + amounts[[kind]], "stage") |>
        set_mark(key, "moved now", 1, "segment") |>
        set_mark(key, "moved cp", max(get_mark(state, key, "moved cp"), me$cp_spent + cost), "stage")
    }
  } else {
    share <- cargo_share(trucks, sum(own$ammunition) + ammunition, sum(own$fuel) + fuel, sum(own$stores) + stores, sum(own$water) + water)
    men <- sum(strength_in(state, passengers(state, me$unit_id))$toe)
    if (men > 0) share <- share + men / truck_room(trucks, "infantry")
    require_rule(share <= 1 + 1e-9, if (sum(trucks) == 0) "49.2" else "54.2",
                 if (sum(trucks) == 0) paste(me$name, "has no trucks; tanks and men on foot carry no supplies as cargo.")
                 else paste0("The load is ", round(100 * share), "% of what the trucks of ", me$name, " carry."))
    require_rule(me$category != "truck" || dump_place(state, me$hex, me$side) != "no dump", "24.9", paste("There is no dump in", me$hex, "and truck convoys do not load supplies that lie there."))
    dumps <- which(state$supplies$hex == me$hex & state$supplies$side == me$side & (is.na(state$supplies$holder) | state$supplies$kind == "wreck"))
    piped <- water_source(state, me$hex, me$side) %in% "unlimited"
    inherited <- 0
    for (kind in names(amounts)[amounts > 0]) {
      amount <- amounts[[kind]]
      if (kind == "water" && piped) next
      have <- sum(state$supplies[[kind]][dumps])
      require_rule(have >= amount, "53.24", paste("The dump does not hold", amount, kind))
      key <- cargo_key(me$hex, me$side, kind)
      railed <- get_mark(state, key, "railed")
      moved <- get_mark(state, key, "moved")
      require_rule(have - railed >= amount, "54.35", paste("Supplies that came by rail do not move again this stage."))
      second_hand <- max(0, amount - (have - railed - moved))
      if (second_hand > 0) {
        require_rule(get_mark(state, key, "moved now") == 0, "53.25", "Supplies do not pass from truck to truck within one segment.")
        inherited <- max(inherited, get_mark(state, key, "moved cp"))
        state <- set_mark(state, key, "moved", moved - second_hand, "stage")
      }
      left <- amount
      for (row in dumps) {
        part <- min(left, state$supplies[[kind]][row])
        if (is.finite(state$supplies[[kind]][row])) state$supplies[[kind]][row] <- state$supplies[[kind]][row] - part
        left <- left - part
      }
    }
    if (inherited > me$cp_spent) {
      require_rule(inherited + cost <= unit_cpa(state, me$unit_id), "53.25", "The cargo has spent the points of its first trucks and goes no further this stage.")
      state <- set_units(state, me$unit_id, cp_spent = inherited)
    }
    state <- put_supplies(state, me$hex, me$side, "cargo", as.character(me$unit_id), ammunition, fuel, stores, water)
  }
  if (!free) state <- spend_cp(state, me$unit_id, cost)
  note(state, "53.24", me$name, if (unload) " unloads " else " loads ", ammunition, " ammunition, ", fuel, " fuel, ", stores, " stores, ", water, " water")
}

stock_of_dumps <- function(state, hex, side) {
  rows <- state$supplies[state$supplies$hex == hex & state$supplies$side == side & is.na(state$supplies$holder) & state$supplies$kind == "dump", ]
  tibble(ammunition = sum(rows$ammunition), fuel = sum(rows$fuel), stores = sum(rows$stores), water = sum(rows$water))
}

# Chart 24.17, F219: whose dumps count towards the half
dummy_dump_ok <- function(state, side) {
  lots <- filter(state$supplies, is.na(.data$holder), .data$kind %in% c("dump", "dummy"), .data$side %in% if (ruling("F219") == "A") .env$side else c("axis", "commonwealth"))
  lots <- distinct(lots, .data$hex, .data$side, .data$kind)
  sum(lots$kind == "dummy") + 1 <= sum(lots$kind == "dump") / 2
}

#' @rdname add_dump
#' @export
build_dump <- function(state, unit, kind = "dump") {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  require_step(state, "construction", NULL)
  require_rule(!me$hex %in% controlled_hexes(state, other_side(me$side)), "24.17", "A dump may not be built in an enemy zone of control.")
  require_rule(!str_starts(me$hex, "in transit"), "54.12", "The In Transit boxes hold no dumps.")
  require_rule(sum(strength_in(state, me$unit_id)$toe) >= 1, "24.9", paste(me$name, "has no strength point to build a dump."))
  if (kind != "dump") require_rule(dummy_dump_ok(state, me$side), "24.17", "Dummy dumps may not pass half of the real dumps in play.")
  weather <- weather_over(state, me$hex)
  require_rule(weather_effects(weather)$construction, if (weather == "sandstorm") "29.42" else "29.54", paste("There is no construction in a", weather))
  plan <- construction_plan(if (kind == "dump") "dump" else "dummy dump")
  if (state$options$logistics && plan$stores > 0) state <- take_supplies(state, me$hex, me$side, stores = plan$stores, holder = me$unit_id, case = "24.13")
  state |>
    spend_cp(me$unit_id, plan$cp) |>
    add_dump(me$hex, me$side, kind = kind) |>
    note("24.9", me$name, " builds a ", kind, " in ", me$hex)
}

#' @rdname add_dump
#' @export
demolish_dump <- function(state, unit, extra_thirds = 0, just_captured = NULL, enemy_cp = NULL, roll = roll_d6(), retreating = FALSE) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  require_rule(!me$category %in% c("artillery", "anti-tank", "anti-air"), "54.14", "A gun unit may not blow up a dump.")
  phasing <- phasing_side(state)
  require_rule(!state$options$strict || retreating || is.na(phasing) || me$side == phasing, "54.14", "Only a phasing unit, or one that retreats before combat, may blow up a dump.")
  mark <- paste("blow dump", me$hex)
  require_rule(!mark %in% state$done, "54.14", "An attempt was made on this dump.")
  require_rule(extra_thirds %in% 0:2 && !(retreating && extra_thirds > 0), "54.14", "A retreating unit spends one third of its allowance, others up to three thirds.")
  cpa <- unit_cpa(state, me$unit_id)
  cost <- ceiling_safe(cpa / 3) * (1 + extra_thirds)
  require_rule(me$cp_spent + min(cost, cpa) <= cpa, "54.14", "A unit does not pass its allowance to blow up a dump.")
  cost <- min(cost, cpa)
  rows <- which(state$supplies$hex == me$hex & is.na(state$supplies$holder))
  require_rule(length(rows) > 0, "54.14", paste("There is no dump in", me$hex))
  total <- sum(state$supplies[rows, c("ammunition", "fuel", "stores", "water")])
  city <- state$map$hexes$place[match(me$hex, state$map$hexes$hex)] %in% "major city"
  here <- filter(state$units, .data$active, .data$hex == me$hex, .data$side == me$side)
  just_captured <- just_captured %||% (get_mark(state, me$hex, "dump captured") > 0)
  enemy_cp <- enemy_cp %||% enemy_truck_cp(state, me$hex, me$side)
  percent <- blow_dump(roll, extra_thirds, any(here$stacking >= 5), sum(here$stacking), city, total, just_captured, enemy_cp)
  for (kind in c("ammunition", "fuel", "stores", "water")) {
    amount <- state$supplies[[kind]][rows]
    state$supplies[[kind]][rows] <- if_else(is.finite(amount), amount - ceiling_safe(amount * percent / 100), amount)
  }
  state$done <- c(state$done, mark)
  state |>
    spend_cp(me$unit_id, cost) |>
    note("54.17", me$name, " destroys ", percent, "% of the dump in ", me$hex, if (retreating) " and must leave the hex (54.14)" else "")
}

enemy_truck_cp <- function(state, hex, side, limit = 20) {
  foes <- combat_units(state, other_side(side))$hex
  if (!on_map(hex) || length(foes) == 0) return(limit)
  reach <- reachable_hexes(state$map, hex, limit, mover = "truck", weather = state$weather)
  near <- reach$cp[reach$hex %in% foes]
  min(near, limit)
}

#' @rdname add_dump
#' @export
draw_from_well <- function(state, unit, roll = roll_d6(), check = roll_d6()) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  place <- state$map$hexes$place[match(me$hex, state$map$hexes$hex)]
  source <- water_source(state, me$hex, me$side)
  require_rule(!is.na(source), "52.11", paste("There is no well in", me$hex))
  state <- if (current_step(state)$key == "water") state else spend_cp(state, me$unit_id, action_cost("draw water"))
  if (is.na(place) || !place %in% c("major city", "oasis", "village", "bir")) {
    return(note(state, "52.23", me$name, " draws on the pipeline in ", me$hex, ", which gives unlimited water"))
  }
  spoiled <- filter(state$works, .data$hex == me$hex, .data$kind %in% c("depleted well", "poisoned well"))
  if (nrow(spoiled) > 0 && !place %in% c("major city", "oasis")) return(note(state, "52.14", "the well in ", me$hex, " gives no water"))
  found <- draw_water(place, roll, check)
  if (found$depleted) state$works <- bind_rows(state$works, tibble(hex = me$hex, kind = "depleted well", level = 0, max_level = 0, side = me$side))
  state |>
    put_supplies(me$hex, me$side, "dump", NA_character_, water = found$water) |>
    note("52.13", me$name, " draws ", found$water, " water")
}

water_source <- function(state, hex, side) {
  place <- place_of(state, hex)
  if (!on_map(hex) || place %in% c("major city", "oasis")) return("unlimited")
  if (pipeline_connected(state, hex, side)) return("unlimited")
  if (place %in% c("village", "bir")) "well" else NA_character_
}

water_flows <- function(state, hex, side) {
  free <- !on_map(hex) | place_of(state, hex) %in% c("major city", "oasis")
  for (one in unique(side[!free])) {
    here <- which(!free & side == one)
    near <- unique(hex[here])
    sources <- pipeline_sources(state, one)
    free[here] <- hex[here] %in% near[map_lgl(near, \(h) pipeline_connected(state, h, one, sources))]
  }
  free
}

rail_hexes <- function(state) {
  lines <- filter(state$map$routes, .data$type == "railroad", .data$state == "open", !barce_line(.data$from, .data$to))
  setdiff(unique(c(lines$from, lines$to)), torn_rails(state))
}

working_rails <- function(state) {
  torn <- torn_rails(state)
  filter(state$map$routes, .data$type == "railroad", .data$state == "open", !barce_line(.data$from, .data$to), !.data$from %in% torn, !.data$to %in% torn)
}

torn_rails <- function(state) state$works$hex[state$works$kind == "destroyed railroad"]

barce_line <- function(from, to) str_sub(from, 1, 1) %in% c("A", "B") & str_sub(to, 1, 1) %in% c("A", "B")

pipeline_sources <- function(state, side) {
  union(state$map$hexes$hex[state$map$hexes$place %in% "major city"], rail_water(state, side))
}

# 52.22, 63.73: the railway carries water for the Commonwealth, and from Tobruk for the Axis at El Alamein. Once the line is
# cut, by its destruction, by a raid on its pipeline (27.52 with its addendum) or by the enemy on it, the water runs only as
# far as the line is whole (52.25).
rail_water <- function(state, side) {
  axis <- side == "axis"
  if (axis && !isTRUE(state$options$setup_group == 4)) return(character())
  lines <- water_rails(state, side)
  wells <- if (axis) hexes_of("Tobruk") else state$map$hexes$hex[state$map$hexes$place %in% "major city"]
  enemy <- unique(state$units$hex[state$units$active & state$units$side != side])
  cuts <- union(state$works$hex[state$works$kind == "destroyed pipeline"], enemy)
  all <- unique(c(lines$from, lines$to))
  if (!axis && length(torn_rails(state)) == 0 && !any(all %in% cuts)) return(all)
  lines <- filter(lines, !.data$from %in% cuts, !.data$to %in% cuts)
  seen <- intersect(all, setdiff(wells, cuts))
  repeat {
    more <- setdiff(c(lines$to[lines$from %in% seen], lines$from[lines$to %in% seen]), seen)
    if (length(more) == 0) return(seen)
    seen <- c(seen, more)
  }
}

# 52.22, F134: the line from Benghazi to Barce carries no water; under reading B it does for the Commonwealth.
water_rails <- function(state, side) {
  if (side == "axis" || ruling("F134") != "B") return(working_rails(state))
  torn <- torn_rails(state)
  filter(state$map$routes, .data$type == "railroad", .data$state == "open", !.data$from %in% torn, !.data$to %in% torn)
}

cut_pipeline <- function(state, hex, side) {
  rows <- which(state$works$hex == hex & state$works$kind == "pipeline" & state$works$side %in% side)
  if (length(rows) == 0) {
    state$works <- bind_rows(state$works, tibble(hex = hex, kind = "destroyed pipeline", level = 0, max_level = 1, side = side))
  } else {
    state$works$kind[rows] <- "destroyed pipeline"
  }
  state
}

pipeline_connected <- function(state, hex, side, sources = pipeline_sources(state, side)) {
  if (hex %in% sources) return(TRUE)
  pipes <- state$works$hex[state$works$kind == "pipeline"]
  if (!hex %in% pipes) return(FALSE)
  seen <- hex
  repeat {
    near <- unique(unlist(map(seen, hex_neighbours)))
    if (any(near %in% sources)) return(TRUE)
    more <- setdiff(intersect(near, pipes), seen)
    if (length(more) == 0) return(FALSE)
    seen <- c(seen, more)
  }
}

pipeline_site_ok <- function(state, hex, side) {
  near <- hex_neighbours(hex)
  pipes <- state$works$hex[state$works$kind == "pipeline"]
  !hex %in% pipes && (any(near %in% pipeline_sources(state, side)) || hex %in% pipeline_sources(state, side) ||
                        any(map_lgl(intersect(near, pipes), \(pipe) pipeline_connected(state, pipe, side))))
}

#' @rdname add_dump
#' @export
treat_water <- function(state, unit, attempt = c("poison", "sweeten"), roll = roll_d6()) {
  local_rulings(state)
  attempt <- match.arg(attempt)
  me <- unit_in_play(state, unit)
  place <- state$map$hexes$place[match(me$hex, state$map$hexes$hex)]
  require_rule(place %in% c("village", "bir"), "52.16", "Only the wells of villages and birs can be poisoned.")
  mark <- paste("poison", me$hex, state$clock$turn, state$clock$stage)
  if (attempt == "poison") require_rule(!mark %in% state$log$text, "52.16", "One attempt failed this stage.")
  cost <- action_cost(paste(attempt, "well"))
  if (attempt == "sweeten") require_rule(me$cp_spent + cost <= unit_cpa(state, me$unit_id), "52.17", paste(me$name, "may not pass its allowance to sweeten a well."))
  state <- spend_cp(state, me$unit_id, cost)
  worked <- treat_well(attempt, roll)
  if (attempt == "poison" && worked) state$works <- bind_rows(state$works, tibble(hex = me$hex, kind = "poisoned well", level = 0, max_level = 0, side = me$side))
  if (attempt == "poison" && !worked) state <- note(state, "52.16", mark)
  if (attempt == "sweeten" && worked) state$works <- filter(state$works, !(.data$hex == me$hex & .data$kind == "poisoned well"))
  note(state, if (attempt == "poison") "52.16" else "52.17", me$name, if (worked) " succeeds to " else " fails to ", attempt, " the well in ", me$hex)
}

infantry_rows <- function(state, id) {
  which(state$strength$unit_id %in% id & !state$strength$class %in% c("tank", "anti-tank", "artillery", "anti-air", "recce"))
}

lose_infantry <- function(state, id, points) {
  for (row in infantry_rows(state, id)) {
    part <- min(points, state$strength$toe[row])
    state$strength$toe[row] <- state$strength$toe[row] - part
    points <- points - part
  }
  check_eliminated(state, id)
}

nearest_dump <- function(state, hex, side, kind = "stores") {
  rows <- which(state$supplies$side == side & is.na(state$supplies$holder) & state$supplies$kind == "dump" & state$supplies[[kind]] > 0)
  if (length(rows) == 0) return(NA_character_)
  here <- rows[state$supplies$hex[rows] == hex]
  if (length(here) > 0 || !on_map(hex)) return(if (length(here) > 0) hex else state$supplies$hex[rows[1]])
  away <- rows[on_map(state$supplies$hex[rows])]
  if (length(away) == 0) return(state$supplies$hex[rows[1]])
  state$supplies$hex[away[which.min(hex_distance(hex, state$supplies$hex[away]))]]
}

feed_captives <- function(state, hex, side, stores, case) {
  from <- nearest_dump(state, hex, side)
  if (is.na(from)) return(note(state, case, "no stores for the prisoners or guards in ", hex))
  take_supplies(state, from, side, stores = stores, partial = TRUE, case = case)
}

#' Half rations and pasta
#'
#' `set_half_rations()` puts a unit on half rations for the game-turn (51.2,
#' 51.23): allowed only while the stores in its hex do not cover the need of all the
#' units there, those already on half rations counted at half, it
#' halves the stores taken in the stores expenditure stage, and the unit may then
#' not choose to pass its allowance or enter an enemy zone of control, which the
#' mark `"half rations"` on the unit records. Stores are issued once a game-turn
#' (51.0, 51.11): one point for a headquarters or engineer unit (51.13), two for
#' each guard point (51.17), and for prisoners in each stage before anyone else,
#' from the nearest dump when the hex has none (51.12). Units in an oasis are fed
#' and watered there (52.3). Infantry-type points starve (51.22). Stores must be
#' in the hex and unloaded (51.15); construction takes its own (51.14).
#' `pasta_cohesion()` gives the cohesion an Italian battalion acts at without its
#' pasta point (52.6); the stores stage issues the point and marks `"no pasta"`.
#'
#' @inheritSection game_actions Units out of play
#' @param state A game.
#' @param unit Unit number or name.
#' @param cohesion Cohesion level.
#' @param fed Whether the battalion got its pasta point.
#'
#' @returns A game, or a cohesion level.
#' @family supply
#' @export
#' @examples
#' game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
#'   add_custom_unit("1 Foot", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth")) |>
#'   add_dump("C2002", "commonwealth", stores = 12) |>
#'   set_half_rations("1 Foot")
#' pasta_cohesion(-12, fed = FALSE)
set_half_rations <- function(state, unit) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  require_rule(short_of_stores(state, me$hex, me$side), "51.23", "Half rations are allowed only when the stores do not go round.")
  state |>
    set_mark(me$unit_id, "half rations", 1, "turn") |>
    note("51.23", me$name, " goes on half rations")
}

#' @rdname set_half_rations
#' @export
pasta_cohesion <- function(cohesion = 0, fed = TRUE) if_else(!fed & cohesion <= -10, pmin(cohesion, -26), cohesion)

# 51.23: the units of the side in the hex need more than it holds, those on half rations counted at two a point.
short_of_stores <- function(state, hex, side) {
  units <- filter(state$units, .data$active, .data$hex == .env$hex, .data$side == .env$side, !.data$category %in% c("truck", "sgsu"))
  units <- units[!on_own_supplies(state, units$unit_id), ]
  if (nrow(units) == 0 || place_of(state, hex) %in% "oasis") return(FALSE)
  half <- get_mark(state, units$unit_id, "half rations") > 0
  held_in(state, hex, side, "stores") < sum(map_dbl(seq_len(nrow(units)), \(i) stores_need(state, pick_rows(units, i), half[i])))
}

stores_need <- function(state, unit, half = FALSE) {
  toe <- sum(state$strength$toe[state$strength$unit_id %in% unit$unit_id])
  kind <- if (unit$category == "engineer") "engineer" else if (unit$headquarters) "headquarters" else "unit"
  stores_use(toe, kind, half)
}

# 51.22, F122: under reading B the loss to hunger is rounded once for the units of a side in a hex that lack stores.
# Each unit loses the whole points of its own share, and the points the rounding adds go to the largest remainders.
starve_by_hex <- function(state, hungry) {
  if (is.null(hungry)) return(state)
  hungry <- mutate(hungry, share = if_else(.data$turns >= 2 & .data$turns %% 2 == 0, .data$men * .data$turns / 100, 0))
  for (group in split(hungry, paste(hungry$hex, hungry$side))) {
    lost <- floor(group$share)
    extra <- round_half_up(sum(group$share)) - sum(lost)
    first <- order(-(group$share - lost))[seq_len(extra)]
    lost[first] <- lost[first] + 1
    lost <- pmin(lost, group$men)
    for (i in which(lost > 0)) state <- lose_infantry(state, group$unit_id[i], lost[i]) |> note("51.22", group$name[i], " loses ", lost[i], " points to hunger")
  }
  state
}

spend_stores <- function(state) {
  guarded <- filter(camps(state$prisoners), .data$guards > 0)
  for (i in seq_len(nrow(guarded))) state <- feed_captives(state, guarded$hex[i], guarded$side[i], stores_use(guarded$guards[i], "guard"), "51.17")
  units <- filter(state$units, .data$active, !.data$category %in% c("truck", "sgsu"))
  oasis <- place_of(state, units$hex) %in% "oasis" | on_own_supplies(state, units$unit_id)
  half <- get_mark(state, units$unit_id, "half rations") > 0
  hungry <- NULL
  for (i in seq_len(nrow(units))) {
    unit <- pick_rows(units, i)
    row <- match(unit$unit_id, state$units$unit_id)
    if (oasis[i]) {
      state$units <- set_cells(state$units, "no_stores", row, 0)
      next
    }
    need <- stores_need(state, unit, half[i])
    if (held_in(state, unit$hex, unit$side, "stores") >= need) {
      state <- take_supplies(state, unit$hex, unit$side, stores = need, holder = unit$unit_id, case = "51.1")
      state$units <- set_cells(state$units, "no_stores", row, 0)
    } else {
      state$units$no_stores[row] <- unit$no_stores + 1
      state$units$cohesion[row] <- change_cohesion(unit$cohesion, 1)
      state <- note(state, "51.21", unit$name, " goes without stores")
      men <- sum(state$strength$toe[infantry_rows(state, unit$unit_id)])
      starved <- starvation(men, unit$no_stores + 1)
      if (ruling("F122") == "B") {
        hungry <- bind_rows(hungry, tibble(unit_id = unit$unit_id, name = unit$name, hex = unit$hex, side = unit$side, men = men, turns = unit$no_stores + 1))
      } else if (starved > 0) {
        state <- lose_infantry(state, unit$unit_id, starved) |> note("51.22", unit$name, " loses ", starved, " points to hunger")
      }
    }
  }
  state <- starve_by_hex(state, hungry)
  italians <- filter(state$units, .data$active, .data$nation == "Italian", unit_size(.data$stacking) == "battalion", !.data$headquarters,
                     !.data$category %in% c("truck", "sgsu"), on_map(.data$hex))
  flows <- water_flows(state, italians$hex, italians$side)
  for (i in seq_len(nrow(italians))) {
    unit <- pick_rows(italians, i)
    row <- match(unit$unit_id, state$units$unit_id)
    before <- get_mark(state, unit$unit_id, "cohesion before pasta", missing = NA)
    fed <- flows[i] || held_in(state, unit$hex, unit$side, "water") >= 1
    if (fed) {
      if (!flows[i]) state <- take_supplies(state, unit$hex, unit$side, water = 1, holder = unit$unit_id, case = "52.6")
      if (!is.na(before)) {
        state$units$cohesion[row] <- before
        state$marks <- filter(state$marks, !(.data$subject == as.character(unit$unit_id) & .data$mark == "cohesion before pasta"))
        state <- note(state, "52.6", unit$name, " gets its pasta and is at cohesion ", before, " again")
      }
      next
    }
    state <- set_mark(state, unit$unit_id, "no pasta", 1, "turn")
    state <- check_pasta(state, unit$unit_id)
    state <- note(state, "52.6", unit$name, " gets no pasta point")
  }
  # 35.14, F162: with the air game the stores point of a ground support unit is taken with its fuel and
  # water at the air maintenance of the first operations stage (supply_sgsus()), once a game-turn.
  bases <- filter(state$units, .data$active, .data$category == "sgsu", !isTRUE(state$options$air))
  for (i in seq_len(nrow(bases))) state <- take_supplies(state, bases$hex[i], bases$side[i], stores = 1, holder = bases$unit_id[i], partial = TRUE)
  # 48.0, stage IV: the stores and the pasta water are issued before fuel and water are reduced.
  loses <- evaporates(state)
  state$supplies <- mutate(state$supplies,
    fuel = if_else(loses, map2_dbl(.data$fuel, .data$side, \(x, s) evaporate(x, if (s == "axis") "German" else "Commonwealth", state$clock$turn)), .data$fuel),
    water = if_else(loses, map2_dbl(.data$water, .data$side, \(x, s) evaporate(x, if (s == "axis") "German" else "Commonwealth", state$clock$turn)), .data$water))
  note(state, "49.3", "fuel and water spill and evaporate")
}

# 49.3, F133: the rows of the supply table that lose fuel and water. Reading A takes it wherever it is kept
# (49.3#2); reading B only on the map (49.3#3), so not in the boxes off the map and not aboard a coastal ship.
# 29.34: the loss of a hot stage spares what units carry for their own use.
evaporates <- function(state, hot = FALSE) {
  local_rulings(state)
  carried <- hot & state$supplies$kind %in% "load"
  if (ruling("F133") == "A") return(!carried)
  on_map(state$supplies$hex) & !state$supplies$kind %in% "ship" & !carried
}

# 52.6: a battalion without its pasta point that is, or falls, to cohesion -10 or worse acts as at -26.
# Called when the point is missed and by whatever lowers cohesion later in the game-turn.
check_pasta <- function(state, ids) {
  for (id in ids[get_mark(state, ids, "no pasta") > 0]) {
    row <- match(id, state$units$unit_id)
    now <- state$units$cohesion[row]
    if (is.na(get_mark(state, id, "cohesion before pasta", missing = NA)) && pasta_cohesion(now, FALSE) != now) {
      state <- set_mark(state, id, "cohesion before pasta", now, "game")
      state$units$cohesion[row] <- pasta_cohesion(now, FALSE)
      state <- note(state, "52.6", state$units$name[row], " has no pasta point at cohesion ", now, " and is disorganized as at -26")
    }
  }
  state
}

no_shortage <- tibble(lacks = NA_character_, case = NA_character_, may_move = TRUE, may_assault = TRUE, may_exceed_cpa = TRUE, may_enter_zoc = TRUE,
                      defence_multiplier = 1)

#' What a unit may not do for lack of supplies
#'
#' `supply_limits()` reads what the stores and water segments recorded for a unit
#' and gives what follows for movement and combat, from [shortage()]: a unit
#' without water (52.51, 52.52), an Italian battalion without its pasta point
#' (52.6) and a unit on half rations (51.23). Movement in the logistics game
#' refuses a move that would take a unit without water or pasta past its
#' allowance, and takes the water of vehicles and trucks when they first use
#' capability points in a stage (52.42).
#'
#' @param state A game.
#' @param unit Unit number or name.
#'
#' @returns A tibble with one row: `lacks` (what is short, `NA` if nothing),
#'   `case`, `may_move`, `may_assault`, `may_exceed_cpa`, `may_enter_zoc` and
#'   `defence_multiplier`, the factor for the raw defence strength of this unit.
#' @family supply
#' @export
#' @examples
#' game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
#'   add_custom_unit("Foot", "German", "C1903", strength_of("m", 6, "German")) |>
#'   edit_unit("Foot", no_water = 1)
#' supply_limits(game, "Foot")
supply_limits <- function(state, unit) {
  local_rulings(state)
  me <- unit_of(state, unit)
  found <- list()
  foot <- me$no_water > 0 && unit_mover(state, me$unit_id) == "foot"
  if (me$no_water > 0) found <- c(found, list(mutate(shortage("water", if (foot) "infantry" else "tank"), case = if (foot) "52.52" else "52.51")))
  if (get_mark(state, me$unit_id, "no pasta") > 0) found <- c(found, list(mutate(shortage("pasta"), case = "52.6")))
  if (get_mark(state, me$unit_id, "half rations") > 0) found <- c(found, list(mutate(shortage("half rations"), case = "51.23")))
  if (length(found) == 0) return(no_shortage)
  all <- list_rbind(found)
  first <- function(ok) which(!ok)[1] %|NA|% 1
  tibble(lacks = paste(all$lacks, collapse = ", "), case = all$case[first(all$may_exceed_cpa)], may_move = all(all$may_move),
         may_assault = all(all$may_assault), may_exceed_cpa = all(all$may_exceed_cpa), may_enter_zoc = all(all$may_enter_zoc),
         defence_multiplier = min(all$defence_multiplier))
}

# 52.42: the water of vehicle and truck points is due in a stage where they use capability points. A convoy that carries
# water (52.45) is not without it (52.51) and takes it from its own load, as it does fuel (49.18).
charge_vehicle_water <- function(state, ids) {
  due <- get_mark(state, ids, "water due")
  for (i in which(due > 0)) {
    unit <- unit_of(state, ids[i])
    own <- if (unit$category == "truck") min(due[i], cargo_of(state, unit$unit_id)[["water"]]) else 0
    if (own > 0) state <- take_from_rows(state, cargo_rows(state, unit$unit_id), "water", own)
    state <- take_supplies(state, unit$hex, unit$side, water = due[i] - own, holder = unit$unit_id, case = "52.42", partial = TRUE) |>
      set_mark(ids[i], "water due", 0, "stage") |>
      note("52.42", unit$name, " uses capability points and takes ", due[i], " water for its vehicles")
  }
  state
}

spend_water <- function(state) {
  held <- filter(camps(state$prisoners), .data$points > 0)
  for (i in seq_len(nrow(held))) state <- feed_captives(state, held$hex[i], held$side[i], prisoner_care(held$points[i])$stores, "51.12")
  units <- filter(state$units, .data$active, on_map(.data$hex))
  promised <- numeric()
  weather <- weather_over(state, units$hex)
  rate <- map_dbl(unique(weather), \(kind) water_use(1, 0, kind, 0))[match(weather, unique(weather))]
  flows <- water_flows(state, units$hex, units$side) | on_own_supplies(state, units$unit_id)
  for (i in seq_len(nrow(units))) {
    unit <- pick_rows(units, i)
    foot <- unit$category %in% c("infantry", "engineer")
    vehicles <- unit$light + unit$medium + unit$heavy + if (foot) 0 else sum(state$strength$toe[state$strength$unit_id %in% unit$unit_id])
    need <- as.numeric(foot) * rate[i]
    later <- vehicles * rate[i]
    key <- paste(unit$hex, unit$side)
    kept <- coalesce(promised[key], 0)
    row <- match(unit$unit_id, state$units$unit_id)
    if (flows[i]) {
      state$units <- set_cells(state$units, "no_water", row, 0)
    } else if (unit$category == "truck" && later > 0 && cargo_of(state, unit$unit_id)[["water"]] >= later) {
      state <- set_mark(state, unit$unit_id, "water due", later, "stage")
      state$units <- set_cells(state$units, "no_water", row, 0)
    } else if (held_in(state, unit$hex, unit$side, "water") - kept >= need + later) {
      state <- take_supplies(state, unit$hex, unit$side, water = need, holder = unit$unit_id, case = "52.4")
      if (later > 0) {
        state <- set_mark(state, unit$unit_id, "water due", later, "stage")
        promised[key] <- kept + later
      }
      state$units <- set_cells(state$units, "no_water", row, 0)
    } else {
      state$units$no_water[row] <- unit$no_water + 1
      state <- note(state, "52.5", unit$name, " goes without water")
      if (foot && thirst_losses(unit$no_water + 1) > 0) state <- lose_points(state, unit$unit_id, 1)
    }
  }
  state
}

#' Construction and repair in a game
#'
#' `start_project()` checks the site and crew, takes the supplies and opens a project
#' (24.1); only the Commonwealth lays new track (54.42) and nothing is built in an enemy zone of control, also when a friendly unit stands in
#' the hex (24.36, chart 24.17). `work_projects()` counts the stage for every project whose crew stayed in
#' the hex and spent no points, and finishes those that are ready.
#' `repair_vehicles()` tries to repair marked vehicles in a hex (22.0), each type
#' once in a repair phase (22.23 to 22.25, 22.34) and at a facility only where there
#' is one (22.31), and
#' `tow_vehicles()` moves them (21.6), toward the nearest temporary or major repair
#' facility (21.67) and never in a hex the enemy controls unless a friendly unit is
#' there (21.64). A failed field repair cannot come before the towing of the same
#' phase, because the towing step is played first (21.66). A vehicle is towed once in a
#' repair phase (21.63). With `path = "Tripoli"` the Axis tows from hex A2802 toward the
#' major facility in the Tripoli box (22.31): the vehicles go off the map like a unit
#' with an allowance of 10 and arrive after six stages (8.84, 8.89, ruling F214), under
#' way in the place the log names. When the side has no facility the direction is free. Cargo left with broken down trucks moves and
#' comes back with them.
#'
#' @inheritSection game_actions Units out of play
#' @param state A game.
#' @param project A name in [construction_projects()].
#' @param units Crew, as unit numbers or names.
#' @param hex Hex name.
#' @param model Vehicle model of the marker.
#' @param status `"broken down"` or `"destroyed"`.
#' @param place `"field"`, `"temporary"` or `"major"`.
#' @param side Side that repairs or tows.
#' @param toe Points; all if left out.
#' @param roll Dice, see [repair()].
#' @param path Hexes for towing, or `"Tripoli"` from hex A2802 or on the way there.
#' @param squad Whether a tank delivery squadron helps.
#'
#' @returns A game.
#' @family repair and construction
#' @export
#' @examples
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("RE", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 1),
#'     category = "engineer") |>
#'   start_project("minefield", "RE")
#' work_projects(game)$works
#'
#' # Broken down trucks: a repair in the field, then the rest is towed away
#' game$vehicles <- tibble::tibble(hex = "C1905", nation = "Commonwealth", model = "medium truck",
#'                                 status = "broken down", toe = 3, towed_stage = FALSE,
#'                                 towed_phase = FALSE)
#' game <- repair_vehicles(game, "C1905", "medium truck", roll = 1)
#' game <- tow_vehicles(game, "C1905", "medium truck", path = c("C1905", "C1906"))
#' game_log(game, 2)[, c("case", "text")]
#' game$vehicles
start_project <- function(state, project = "minefield", units) {
  local_rulings(state)
  require_step(state, "construction")
  crew <- units_in_play(state, units)
  hex <- crew$hex[1]
  require_rule(all(crew$hex == hex), "24.0", "The crew must be in one hex.")
  busy <- unlist(state$projects$units)
  require_rule(!any(crew$unit_id %in% busy), "24.15", "A unit works on one project at a time.")
  spot <- state$map$hexes[match(hex, state$map$hexes$hex), ]
  hostile <- hex %in% controlled_hexes(state, other_side(crew$side[1]))
  require_rule(construction_site_ok(project, spot$terrain, spot$place, spot$coastal, hostile), "24.17", paste("A", project, "may not be built in", hex))
  kinds <- tibble(
    kind = case_when(
      crew$headquarters & crew$engineering ~ "engineer hq",
      crew$category == "engineer" & crew$stacking < 1 ~ "engineer company",
      crew$category == "engineer" | crew$category == "infantry" & crew$engineering ~ "engineer battalion",
      crew$category == "construction" ~ "railroad",
      crew$category %in% c("infantry", "sgsu") ~ crew$category,
      .default = "other"
    ),
    nation = crew$nation, toe = map_dbl(crew$unit_id, \(id) sum(strength_in(state, id)$toe))
  )
  require_rule(construction_crew_ok(project, kinds), "24.17", paste("These units cannot build a", project))
  require_rule(project != "railroad" || crew$side[1] == "commonwealth", "54.42", "The Axis lays no new track.")
  if (project == "pipeline") {
    side <- crew$side[1]
    require_rule(!spot$place %in% "oasis" && pipeline_site_ok(state, hex, side), "52.21",
                 "A pipeline runs on from a well in a major city, from another pipeline or, for the Commonwealth, from the railway; never from an oasis (52.3).")
    require_rule(get_mark(state, side, "pipeline started") == 0, "52.24", "One hex of pipeline is built in an operations stage.")
    state <- set_mark(state, side, "pipeline started", 1, "stage")
  }
  require_facility_site(state, project, hex)
  plan <- construction_plan(project, weather_at(state$weather, hex, spot$terrain))
  if (state$options$logistics) {
    state <- take_supplies(state, hex, crew$side[1], plan$ammunition, plan$fuel, plan$stores, plan$water, holder = crew$unit_id, case = "24.13")
  }
  state$projects <- bind_rows(state$projects, tibble(project = project, hex = hex, side = crew$side[1], units = list(crew$unit_id), done = 0, needed = plan$stages))
  note(state, "24.11", "work starts on a ", project, " in ", hex)
}

#' @rdname start_project
#' @export
work_projects <- function(state) {
  local_rulings(state)
  require_step(state, "stage end")
  if (nrow(state$projects) == 0) return(state)
  counted <- pmap_lgl_safe(state$projects, \(project, hex, side, units, done, needed) {
    crew <- filter(state$units, .data$unit_id %in% units, .data$active)
    nrow(crew) == length(units) && all(crew$hex == hex) && all(crew$cp_spent == 0) && !any(crew$pinned) &&
      weather_effects(weather_over(state, hex))$construction
  })
  state$projects$done <- state$projects$done + counted
  ready <- state$projects[state$projects$done >= state$projects$needed, ]
  state$projects <- state$projects[state$projects$done < state$projects$needed, ]
  for (i in seq_len(nrow(ready))) state <- finish_project(state, ready[i, ])
  state
}

pmap_lgl_safe <- function(rows, f) unlist(pmap(rows, f))

finish_project <- function(state, job) {
  kind <- str_remove(job$project, "^rebuild ")
  if (kind == "pipeline") state$works <- filter(state$works, !(.data$hex == job$hex & .data$kind == "destroyed pipeline"))
  if (kind %in% facility_upgrades) state$works <- filter(state$works, !(.data$hex == job$hex & .data$kind %in% names(facility_upgrades)[facility_upgrades == .env$kind]))
  built <- which(state$works$hex == job$hex & state$works$kind == kind)
  if (length(built) > 0) {
    state$works$level[built] <- pmin(state$works$level[built] + 1, max(state$works$max_level[built]))
  } else {
    top <- c(fortification = 2, airfield = 6, `landing strip` = 1, `flying boat basin` = 3, `alighting area` = 1)
    limit <- if (kind %in% names(top)) top[[kind]] else 1
    state$works <- bind_rows(state$works, tibble(hex = job$hex, kind = kind, level = if (kind == "fortification") 1 else limit, max_level = limit, side = job$side))
  }
  note(state, "24.11", "a ", job$project, " is finished in ", job$hex)
}

#' @rdname start_project
#' @export
repair_vehicles <- function(state, hex, model, status = "broken down", place = "field", side = "commonwealth", toe = NULL, roll = NULL, squad = FALSE) {
  local_rulings(state)
  require_step(state, "maintenance", side)
  hex <- hex_id(hex)
  if (hex %in% c("Alexandria", port_hexes("Alexandria"))) require_scenario(state, "repair", side)
  row <- which(state$vehicles$hex == hex & state$vehicles$model == model & state$vehicles$status == status & held_by(state$vehicles) == side)
  require_rule(length(row) > 0, "22.11", paste("There is no", model, "to repair in", hex))
  row <- row[1]
  marker <- state$vehicles[row, ]
  city <- state$map$hexes$place[match(hex, state$map$hexes$hex)] %in% "major city"
  hostile <- hex %in% controlled_hexes(state, other_side(side))
  ok <- repair_allowed(place, hostile, weather_over(state, hex), marker$towed_phase, marker$towed_stage, city)
  require_rule(ok, "22.13", paste("No repair is possible in", hex))
  require_rule(place %in% c("field", repair_site(state, hex, side)), "22.31", paste("There is no", place, "repair facility in", hex))
  require_rule(!repair_rolled(state, hex, marker, side, place), "22.25", paste("The", model, "in", hex, "have had their die in this repair phase."))
  state <- mark_repair(state, hex, marker, side, place)
  toe <- min(toe %||% marker$toe, marker$toe)
  class <- weapons$class[match(model, weapons$weapon)]
  kind <- if (str_detect(model, " truck$")) "truck" else if (class %in% "recce" || model %in% unit_types$id_code) "recce" else "tank"
  bill <- repair_cost(kind, status, place, toe)
  if (state$options$logistics) state <- take_supplies(state, hex, side, stores = bill$stores, fuel = bill$fuel, case = "22.13")
  dice <- roll %||% roll_d6(if (status == "destroyed") toe else 1)
  worked <- repair(kind, status, place, toe, dice, squad, controller = side, owner = marker$nation)
  wrecked <- wrecked_trucks(state, hex, side)
  state$vehicles$toe[row] <- marker$toe - worked$repaired - worked$junked
  state$vehicles <- filter(state$vehicles, .data$toe > 0)
  state <- note(state, "22.8", worked$repaired, " of ", toe, " ", model, " repaired in ", hex)
  if (worked$repaired == 0) return(if (place == "field" && status != "destroyed") set_mark(state, paste(hex, model), "field repair failed", 1, "stage") else state)
  nation <- if (status == "captured") c(commonwealth = "Commonwealth", axis = "German")[[side]] else marker$nation
  if (kind == "truck") {
    points <- as.numeric(c("light", "medium", "heavy") == str_remove(model, " truck$")) * worked$repaired
    state <- add_custom_unit(state, paste("repaired", model, nrow(state$log)), nation, hex, category = "truck", trucks = points)
    return(unload_wreck(state, hex, side, worked$repaired / wrecked, tail(state$units$unit_id, 1)))
  }
  state <- add_custom_unit(state, paste("repaired", model, nrow(state$log)), nation, hex, strength_of(model, worked$repaired, marker$nation), "replacement", 0)
  set_units(state, tail(state$units$unit_id, 1), training = 99)
}

#' @rdname start_project
#' @export
tow_vehicles <- function(state, hex, model, path, side = "commonwealth", squad = FALSE, toe = NULL) {
  local_rulings(state)
  require_step(state, "towing", side)
  hex <- hex_id(hex)
  row <- which(state$vehicles$hex == hex & state$vehicles$model == model & held_by(state$vehicles) == side)
  require_rule(length(row) > 0, "21.61", paste("There is no", model, "in", hex))
  row <- row[!state$vehicles$towed_phase[row] %in% TRUE]
  require_rule(length(row) > 0, "21.63", paste("The", model, "in", hex, "were towed in this repair phase."))
  held <- state$vehicles$toe[row]
  require_rule(is.null(toe) || toe > 0 && toe <= sum(held), "21.63", paste("There are", sum(held), "points of", model, "in", hex))
  path <- hex_id(path)
  if (path[1] != hex) path <- c(hex, path)
  failed <- get_mark(state, paste(hex, model), "field repair failed") > 0
  hostile <- hex %in% controlled_hexes(state, other_side(side))
  friends <- any(state$units$active & state$units$side == side & state$units$hex == hex)
  require_rule(towing_ok(failed_field_repair = failed, enemy_zoc = hostile, friendly_present = friends), if (failed) "21.66" else "21.61",
               paste(model, "in", hex, if (failed) "were not repaired in the field and may not be towed in this phase." else "are in an enemy zone of control without a friendly unit."))
  goal <- tail(path, 1)
  if (goal == "Tripoli") {
    goal <- off_map_tow(hex, side)
  } else {
    cost <- path_cost(state$map, path, "truck", state$weather, minefields_for(state, side))
    require_rule(all(cost$allowed) && sum(cost$cp) <= towing_allowance(squad), "21.63", paste("Towing covers at most", towing_allowance(squad), "points."))
    require_tow(state, path, side)
  }
  if (!is.null(toe) && toe < sum(held)) {
    part <- pmin(held, pmax(0, toe - (cumsum(held) - held)))
    rest <- mutate(state$vehicles[row, ], toe = held - .env$part)
    state$vehicles$toe[row] <- part
    row <- row[part > 0]
    state$vehicles <- bind_rows(state$vehicles, filter(rest, .data$toe > 0))
  }
  state <- tow_wreck(state, row, goal)
  state$vehicles$hex[row] <- goal
  state$vehicles$towed_stage[row] <- TRUE
  state$vehicles$towed_phase[row] <- TRUE
  state$vehicles <- filter(state$vehicles, .data$toe > 0)
  note(state, "21.63", if (!is.null(toe)) paste0(toe, " "), model, " towed from ", hex, " to ", goal)
}

# 8.83, 8.84, 8.89, F214: a wreck is towed off the map like a unit with an allowance of 10, one stage in each repair phase.
off_map_tow <- function(hex, side) {
  require_rule(side == "axis", "8.82", "Only the Axis enters the boxes off the map.")
  require_rule(ruling("F214") == "A", "21.63", "Vehicles are towed on the map only.")
  under_way <- str_match(hex, "^in tow to Tripoli, stage (\\d+)")[, 2]
  require_rule(hex == hex_id("A2802") || !is.na(under_way), "8.85", "The map is left from hex A2802.")
  needed <- off_map_stages("Nofilia", "Tripoli", towing_allowance())
  done <- coalesce(as.numeric(under_way), 0) + 1
  if (done >= needed) "Tripoli" else paste("in tow to Tripoli, stage", done, "of", needed)
}

require_tow <- function(state, path, side) {
  own <- unique(state$units$hex[state$units$active & state$units$side == side])
  for (hex in intersect(path, controlled_hexes(state, other_side(side)))) {
    require_rule(towing_ok(enemy_zoc = TRUE, friendly_present = hex %in% own), "21.64", paste("Nothing is towed in", hex, "which the enemy controls."))
  }
  require_rule(tow_heads_home(repair_distance(state, path[1], side), repair_distance(state, tail(path, 1), side)), "21.67",
               paste("Vehicles are towed toward the nearest temporary or major repair facility, not from", path[1], "to", tail(path, 1)))
}

repair_distance <- function(state, hex, side) {
  facilities <- state$works$hex[state$works$kind %in% c("temporary repair facility", "major repair facility") & state$works$side == side]
  major <- if (side == "commonwealth") unlist(map(c("Alexandria", "Cairo"), hexes_of)) else character()
  tobruk <- hexes_of("Tobruk")
  held <- !any(state$units$active & state$units$side != side & state$units$hex %in% tobruk)
  spots <- keep(unique(c(facilities, major, if (held) tobruk)), on_map)
  tripoli <- if (side == "axis" && ruling("F214") == "A") flight_distance("Tripoli", hex)
  if (length(spots) == 0) return(tripoli %||% 0)
  min(hex_distance(rep(hex, length(spots)), spots), tripoli)
}

#' Convoys, ports and replacements in a game
#'
#' `plan_convoy()` books cargo in a lane within the tonnage and the capacity of the
#' port (56.0, 56.2): one convoy a lane, up to six in a game-turn (56.11, 56.12),
#' planned one game-turn ahead in any mix of fuel, ammunition and stores (56.21,
#' 56.22, 56.23), with no limit to a lane but the tonnage (56.17). Replacement
#' points planned for that game-turn take their tonnage first (56.24). Lane and
#' port stay as booked (56.15, 56.25) and the Axis may assign the tonnage to an
#' operations stage of the game-turn with `stage` (erratum 56.25), one booking for
#' each stage: it unloads from that stage on. `roll_convoy_tonnage()` rolls the tonnage of the next game-turn
#' in the row of its month (56.21, charts 56.4 and 56.5) and keeps it; every
#' booking is tested against it, and a strict game rolls it with the first
#' booking. At shipping rate G the tonnage over the capacity of a port may go to
#' Tripoli, which then takes any tonnage (erratum to chart 55.3): `overflow` books
#' it so, and what the port cannot unload in a stage unloads at Tripoli. Before play
#' begins the convoys of September 1940 are planned (60.37), those of the second and
#' third game-turn in the scenarios that start with Rommel (61.44), and the next one
#' in Crusader, whose first game-turn begins after its convoy schedule; `turn` names
#' the game-turn. A convoy for a port the Commonwealth holds
#' is not booked and one already booked never lands (56.15). Replacement points due by
#' sea share the losses of the convoy they are booked in (41.67) and land with it;
#' points booked in no convoy go in the largest one of the game-turn. Bizerta takes convoys
#' only after it opened (55.17). `sail_convoys()` applies a loss from bombing to
#' the convoys of the turn (56.13, 56.26). `plan_replacements()` books points of
#' the pool or of production (20.6, 20.7), within the limits per turn, half month, month and
#' game, in the convoy schedule phase, or before play the points of November 1941 in Crusader (62.47) and the
#' Commonwealth points of game-turns 105 and 106 in The Long Retreat (63.38). `arrivals()` lists the reinforcements, withdrawals and replacement points
#' due now. Convoys that sailed unload when the arrival step is reached (56.28), as
#' far as the port takes tonnage in that operations stage (55.1, 55.13, 55.14,
#' chart 55.3); the rest waits for the next stage. The replacement points of a convoy
#' land first (20.64), at the port of its lane and within the stacking it takes, five
#' points to one stacking point (20.45, chart 55.3). Troops landed by the player's
#' own planning lower the tonnage of the port by a tenth for each stacking point
#' (erratum 30.57), scheduled reinforcements do not (55.15, 55.16). Commonwealth ships off an Axis
#' port do not stop a convoy (55.28). Without the air game three quarters of the
#' fuel landed go to the air force (58.0, 58.3); attacks on convoys and on the fleet
#' then follow section 32 (58.1, 58.2). The Commonwealth ships nothing in: all it
#' needs is in Cairo (57.0), see [open_cairo()]; along the coast it ships with
#' [ship_supplies()].
#'
#' @section Open points:
#' The functions of this page read these open points of the rulebook; [set_rulings()]
#' chooses another reading for a game and [rulings()] lists them all. The status is that of
#' [open_points]: `verified` and `inferred` points are settled from the documentation, a point
#' marked `ruling needed` or `unverifiable` is not, and its reading played is a fill.
#'
#' * F129 (inferred): In which phase are the arrivals of replacement points planned? Played, reading A: as
#'   each sequence prints it: in the naval convoy schedule phase of the land game (5.2#10,
#'   #11), in the naval convoy arrival phase with the air or logistics game (33.0#52, #53,
#'   48.0#45, #46). Reading B: always in the naval convoy schedule phase (20.72#2). Reading C:
#'   always in the naval convoy arrival phase.
#' @param state A game.
#' @param lane Lane number.
#' @param ammunition,fuel,stores Cargo in points.
#' @param limit Tonnage available if it is lower than the tonnage rolled, see
#'   [convoy_tonnage()].
#' @param roll One die for the tonnage of the game-turn (56.21), used when it
#'   has not been rolled yet.
#' @param stage Operations stage, 1 to 3, the tonnage is assigned to (erratum
#'   56.25); the first if left out.
#' @param arrival Game-turn the replacement points arrive in: two game-turns after the planning for the Axis, four for
#'   the Commonwealth; before play the one that is planned then (62.47, 63.38).
#' @param turn Game-turn the convoy sails in; if left out the next one, before play
#'   the first that is planned then.
#' @param overflow Whether tonnage over the capacity of the port goes to Tripoli
#'   (erratum to chart 55.3, shipping rate G only).
#' @param replacements Whether the Axis replacement points due in that game-turn, and
#'   booked nowhere else, go in this convoy (56.24, 56.25).
#' @param percent Percentage lost.
#' @param nation `"German"`, `"Italian"`, `"Commonwealth"` or `"trucks"`.
#' @param item Item of [replacement_limits()].
#' @param points Replacement points.
#'
#' @returns A game, or a tibble for `arrivals()`.
#' @family ports and convoys
#' @export
#' @examples
#' game <- game_new(turn = 40, logistics = TRUE, strict = FALSE) |>
#'   plan_convoy(2, ammunition = 500, fuel = 8000, stores = 1000, limit = 12000) |>
#'   plan_replacements("German", "Infantry", 10)
#' game$convoys
#' game$pool
#'
#' # A game-turn later the points go in a convoy of their own choice and share its losses
#' later <- game
#' later$clock$turn <- 41
#' plan_convoy(later, 2, fuel = 800, limit = 12000, replacements = TRUE)$pool
#'
#' # The tonnage of the next game-turn, rolled in the row of its month
#' roll_convoy_tonnage(game, roll = 4) |> game_log(1)
#'
#' # In the game-turn the convoy sails it loses a fifth to bombing
#' game$clock$turn <- 41
#' sail_convoys(game, lane = 2, percent = 20)$convoys
#'
#' # The replacement points are due a game-turn later
#' game$clock$turn <- 42
#' arrivals(game)
plan_convoy <- function(state, lane = 2, ammunition = 0, fuel = 0, stores = 0, limit = Inf, roll = roll_d6(), stage = NULL, overflow = FALSE,
                        replacements = FALSE, turn = NULL) {
  local_rulings(state)
  sails <- sailing_turn(state, turn)
  require_rule(all(c(ammunition, fuel, stores) >= 0), "56.22", "Cargo is counted from nought.")
  # 56.21, 56.22: the tonnage of the game-turn is rolled once and binds every booking; a strict game rolls it with the first booking
  if (state$options$strict && is.na(convoy_tonnage_rolled(state, sails)) && !is.na(convoy_level(sails))) state <- roll_convoy_tonnage(state, roll, turn)
  limit <- min(limit, convoy_tonnage_rolled(state, sails), na.rm = TRUE)
  open <- filter(convoy_lanes(sails), .data$lane == .env$lane)
  require_rule(nrow(open) == 1, "56.14", paste("Lane", lane, "is closed."))
  if (!is.na(state$options$scenario)) require_rule(lane %in% convoy_lanes_allowed(state$options$scenario, sails), "60.37", paste("The scenario closes lane", lane, "in game-turn", sails))
  require_rule(open$port != "Bizerta" || get_mark(state, "Bizerta", "open") > 0, "55.17", "Bizerta is closed until a 12 is rolled for it.")
  foes <- state$units$hex[state$units$active & state$units$side == "commonwealth"]
  require_rule(!any(port_hexes(open$port) %in% foes), "56.15", paste(open$port, "is held by the Commonwealth."))
  tons <- supply_tons(ammunition, fuel, stores)
  booked <- filter(state$convoys, .data$turn == .env$sails)
  shipped <- convoy_replacement_tons(state, sails)
  require_rule(sum(booked$tons) + tons + shipped <= limit, "56.22", paste0("The tonnage available is ", limit, "; replacement points take ", shipped, " tons of it (56.24)."))
  room <- 3 * port_tons(state, open$port, sails)
  same <- filter(booked, .data$lane %in% convoy_lanes(sails)$lane[convoy_lanes(sails)$port == open$port])
  key <- convoy_key(sails, lane)
  if (overflow) {
    # erratum to chart 55.3: at shipping rate G the tonnage over the capacity of the port may go to Tripoli
    require_rule(convoy_level(sails) %in% "G" && open$port != "Tripoli", "55.3",
                 "Only at shipping rate G may tonnage over the capacity of a port other than Tripoli go to Tripoli (erratum).")
    state <- set_mark(state, key, "overflow to Tripoli", 1, "game")
  } else {
    require_rule(sum(same$tons) + tons <= room, "56.27", paste(open$port, "takes", room, "tons in the three stages of a game-turn."))
  }
  if (!is.null(stage)) {
    # erratum 56.25: the Axis may assign tonnage to any operations stage of the game-turn, that of one lane to several
    require_rule(length(stage) == 1 && stage %in% 1:3, "56.25", "A convoy is assigned to operations stage 1, 2 or 3 of the game-turn.")
  }
  state$convoys <- bind_rows(state$convoys, tibble(turn = sails, lane = lane, tons = tons, ammunition = ammunition, fuel = fuel, stores = stores,
                                                   spotted = FALSE, lost_percent = 0, arrived = FALSE, stage = as.numeric(stage %||% NA)))
  if (replacements) state <- book_replacements(state, sails, lane)
  note(state, "56.21", tons, " tons booked in lane ", lane, if (!is.null(stage)) paste(" for operations stage", stage) else "")
}

# 56.21: a convoy is planned one game-turn ahead, before play begins those of convoys_before_play().
sailing_turn <- function(state, turn = NULL) {
  if (!setup_is_open(state)) {
    require_step(state, "convoy schedule")
    require_rule(is.null(turn) || turn == state$clock$turn + 1, "56.21", "A convoy is planned one game-turn ahead.")
    return(state$clock$turn + 1)
  }
  ahead <- convoys_before_play(state)
  turn <- turn %||% ahead[1]
  require_rule(turn %in% ahead, "56.21", paste("No convoy for game-turn", turn, "is planned before play."))
  turn
}

# 60.37: those of September 1940; 61.44: the second and the third game-turn. A scenario that begins after the
# convoy schedule phase of its first game-turn, as Crusader does, starts with the next game-turn planned (56.21).
convoys_before_play <- function(state) {
  turn <- state$clock$turn
  if (!state$options$logistics) return(numeric())
  if (state$options$setup_group %in% 1) return(turn:date_turn(1940, 9, 4))
  if (state$options$setup_group %in% 2) return(turn + 1:2)
  if (state$options$setup_group %in% 3) turn + 1 else numeric()
}

# 55.13, chart 55.3 and its erratum: tons of convoys the port takes in an operations stage; at shipping rate G what is
# over the capacity of the ports may go to Tripoli.
port_tons <- function(state, port, turn, stacking = 0) {
  if (port == "Tripoli" && convoy_level(turn) %in% "G") Inf else port_capacity(port, port_level(state, port), stacking)$tons
}

convoy_tonnage_rolled <- function(state, sails) get_mark(state, "convoy tonnage", paste("game-turn", sails), NA_real_)

#' @rdname plan_convoy
#' @export
roll_convoy_tonnage <- function(state, roll = roll_d6(), turn = NULL) {
  local_rulings(state)
  sails <- sailing_turn(state, turn)
  level <- convoy_level(sails)
  require_rule(!is.na(level), "56.21", paste("The convoy level chart has no letter for game-turn", sails))
  require_rule(is.na(convoy_tonnage_rolled(state, sails)), "56.21", paste("The tonnage of game-turn", sails, "is rolled already."))
  tons <- convoy_tonnage(level, roll)
  set_mark(state, "convoy tonnage", paste("game-turn", sails), tons, "game") |>
    note("56.21", "level ", level, ", roll ", roll, ": ", tons, " tons of convoys for game-turn ", sails)
}

shipping_columns <- function(pool) {
  pool$lane <- coalesce(pool[["lane"]] %||% rep(NA_real_, nrow(pool)), NA_real_)
  pool$lost <- coalesce(pool[["lost"]] %||% rep(0, nrow(pool)), 0)
  pool$ashore <- coalesce(pool[["ashore"]] %||% rep(0, nrow(pool)), 0)
  pool
}

at_sea <- function(pool, turn) which(pool$arrives_turn == turn & !pool$arrived & pool$nation %in% c("German", "Italian", "trucks") & !pool$lane %in% 0)

book_replacements <- function(state, turn, lane) {
  state$pool <- shipping_columns(state$pool)
  rows <- at_sea(state$pool, turn)
  rows <- rows[is.na(state$pool$lane[rows])]
  if (length(rows) == 0) return(state)
  state$pool$lane[rows] <- lane
  note(state, "56.25", sum(state$pool$points[rows]), " replacement points go in the convoy of lane ", lane)
}

book_leftovers <- function(state) {
  if (!state$options$logistics) return(state)
  turn <- state$clock$turn
  sailing <- filter(state$convoys, .data$turn == .env$turn)
  if (nrow(sailing) == 0) return(state)
  book_replacements(state, turn, sailing$lane[order(-sailing$tons, sailing$lane)][1])
}

cargo_type_of <- function(nation, item) {
  class <- weapons$class[match(item, weapons$weapon)]
  kind <- case_when(nation == "trucks" ~ "trucks", str_detect(item, "(?i)infantry") ~ "infantry", str_detect(item, "(?i)recce") ~ "recce",
                    is_tank(coalesce(class, "")) | str_detect(item, "^CA |^CV |^Pz") ~ "tanks", .default = "guns")
  if_else(kind == "trucks", kind, paste(nation, kind))
}

sink_replacements <- function(state, turn, lane, percent) {
  state$pool <- shipping_columns(state$pool)
  rows <- at_sea(state$pool, turn)
  rows <- rows[state$pool$lane[rows] %in% lane]
  if (length(rows) == 0 || percent <= 0) return(state)
  charted <- state$options$logistics
  type <- if (charted) cargo_type_of(state$pool$nation[rows], state$pool$item[rows]) else state$pool$nation[rows]
  for (kind in unique(type)) {
    mine <- rows[type == kind]
    total <- sum(state$pool$points[mine])
    sunk <- if (charted) ceiling_safe(total * percent / 100) else if (kind == "trucks") abstract_convoy_losses(percent, motorization = total)$motorization else replacement_convoy_losses(total, percent)
    state$pool$lost[mine] <- first_points(state$pool$points[mine], sunk)
  }
  note(state, if (charted) "41.67" else "32.65", sum(state$pool$lost[rows]), " of ", sum(state$pool$points[rows]), " replacement points in lane ", lane, " are lost")
}

convoy_replacement_tons <- function(state, sails) {
  state$pool <- shipping_columns(state$pool)
  due <- filter(state$pool, .data$arrives_turn == .env$sails, !.data$lane %in% 0, .data$nation %in% c("German", "Italian", "trucks"), !.data$arrived)
  if (nrow(due) == 0) return(0)
  sum(pmap_dbl(list(due$nation, due$item, due$points), \(nation, item, points) {
    listed <- replacement_limits(nation, sails - replacement_lead(nation))
    points * coalesce(listed$tons[match(item, listed$item)], 0)
  }))
}

#' @rdname plan_convoy
#' @export
sail_convoys <- function(state, lane, percent = 0) {
  local_rulings(state)
  require_step(state, "convoy resolution")
  row <- which(state$convoys$turn == state$clock$turn & state$convoys$lane == lane)
  state$convoys$lost_percent[row] <- percent
  note(state, "41.66", "the convoy in lane ", lane, " loses ", percent, "%")
}

# Chart 55.3: replacement points of a convoy use the stacking of its port, five to a stacking point (20.45), before the
# supplies (20.64); the rest waits for the next stage. Each stacking point costs a tenth of the tonnage (erratum 30.57).
land_points <- function(state, turn, lane) {
  if (!state$options$logistics) return(state)
  lanes <- convoy_lanes(turn)
  port <- lanes$port[lanes$lane == lane]
  if (any(port_hexes(port) %in% state$units$hex[state$units$active & state$units$side == "commonwealth"])) return(state)
  state$pool <- shipping_columns(state$pool)
  rows <- at_sea(state$pool, turn)
  rows <- rows[state$pool$lane[rows] %in% lane]
  men <- rows[state$pool$nation[rows] != "trucks"]
  used <- get_mark(state, port, "stacking in")
  room <- port_capacity(port, port_level(state, port), tons = get_mark(state, port, "tons in"))$stacking_in - used
  waiting <- state$pool$points[men] - state$pool$lost[men] - state$pool$ashore[men]
  landed <- first_points(waiting, max(0, min(sum(waiting), floor_safe(5 * room))))
  state$pool$ashore[men] <- state$pool$ashore[men] + landed
  trucks <- setdiff(rows, men)
  state$pool$ashore[trucks] <- state$pool$points[trucks] - state$pool$lost[trucks]
  if (sum(landed) == 0) return(state)
  set_mark(state, port, "stacking in", used + sum(landed) / 5, "stage") |>
    note("55.3", sum(landed), " replacement points land at ", port, if (sum(landed) < sum(waiting)) paste0("; ", sum(waiting) - sum(landed), " wait for the next stage") else "")
}

land_convoys <- function(state) {
  # The naval convoy arrival phase begins when supply distribution and tactical shipping are over.
  state <- issue_ammunition(state)
  state <- book_leftovers(state)
  rows <- which(state$convoys$turn <= state$clock$turn & !state$convoys$arrived)
  under_way <- unique(filter(state$convoys, .data$turn == state$clock$turn)$lane)
  for (lane in under_way[get_mark(state, convoy_key(state$clock$turn, under_way), "losses taken") > 0]) state <- land_points(state, state$clock$turn, lane)
  for (row in rows) {
    convoy <- state$convoys[row, ]
    lanes <- convoy_lanes(convoy$turn)
    port <- lanes$port[lanes$lane == convoy$lane]
    site <- port_hexes(port)[1]
    key <- convoy_key(convoy$turn, convoy$lane)
    # erratum 56.25: tonnage assigned to a later operations stage of its game-turn waits for it
    if (convoy$turn == state$clock$turn && coalesce(convoy$stage, 0) > coalesce(suppressWarnings(as.numeric(current_step(state)$stage)), 3)) next
    foes <- state$units$hex[state$units$active & state$units$side == "commonwealth"]
    if (any(port_hexes(port) %in% foes)) {
      state$convoys$arrived[row] <- TRUE
      state <- note(state, "56.15", "the convoy for ", port, " is cancelled: the Commonwealth holds the port") |>
        sink_replacements(convoy$turn, convoy$lane, 100) |>
        set_mark(key, "losses taken", 1, "game")
      next
    }
    if (any(map_dbl(c("supply units", "depots", "motorization", "replacements"), \(item) get_mark(state, key, item)) > 0)) {
      state <- land_abstract_convoy(state, convoy, port, site)
      state$convoys$arrived[row] <- TRUE
      next
    }
    left <- unlist(convoy[c("ammunition", "fuel", "stores")])
    booking <- paste("losses of booking", row)
    if (get_mark(state, key, booking) == 0) {
      left <- left - convoy_losses(left, convoy$lost_percent)
      if (get_mark(state, key, "losses taken") == 0) state <- sink_replacements(state, convoy$turn, convoy$lane, convoy$lost_percent)
      state <- set_mark(state, key, booking, 1, "game") |> set_mark(key, "losses taken", 1, "game") |> land_points(convoy$turn, convoy$lane)
    }
    capacity <- port_tons(state, port, convoy$turn, get_mark(state, port, "stacking in"))
    room <- max(0, capacity - get_mark(state, port, "tons in"))
    weight <- supply_tons(left[["ammunition"]], left[["fuel"]], left[["stores"]])
    share <- if (weight <= room) 1 else room / weight
    landed <- if (share >= 1) left else floor_safe(left * share)
    fuel <- if (state$options$air) landed[["fuel"]] else fuel_after_air_share(landed[["fuel"]])
    state <- put_supplies(state, site, "axis", "dump", NA_character_, landed[["ammunition"]], fuel, landed[["stores"]])
    state$convoys[row, c("ammunition", "fuel", "stores")] <- as.list(left - landed)
    state$convoys$arrived[row] <- share >= 1
    unloaded <- supply_tons(landed[["ammunition"]], landed[["fuel"]], landed[["stores"]])
    state <- state |>
      set_mark(port, "tons in", get_mark(state, port, "tons in") + unloaded, "stage") |>
      note("56.28", "a convoy unloads ", round(unloaded), " tons at ", port,
           if (share < 1) paste0("; ", round(weight - unloaded), " tons wait for the next stage, the port takes ", capacity, " tons a stage (55.14)") else "")
    # erratum to chart 55.3: at shipping rate G the tonnage over the capacity of the port may go to Tripoli
    if (share < 1 && port != "Tripoli" && convoy_level(convoy$turn) %in% "G" && get_mark(state, key, "overflow to Tripoli") > 0) {
      rest <- left - landed
      sent <- supply_tons(rest[["ammunition"]], rest[["fuel"]], rest[["stores"]])
      if (sent > 0) {
        fuel <- if (state$options$air) rest[["fuel"]] else fuel_after_air_share(rest[["fuel"]])
        state <- put_supplies(state, port_hexes("Tripoli")[1], "axis", "dump", NA_character_, rest[["ammunition"]], fuel, rest[["stores"]])
        state$convoys[row, c("ammunition", "fuel", "stores")] <- as.list(rest * 0)
        state$convoys$arrived[row] <- TRUE
        state <- set_mark(state, "Tripoli", "tons in", get_mark(state, "Tripoli", "tons in") + sent, "stage") |>
          note("55.3", round(sent), " tons over the capacity of ", port, " unload at Tripoli (shipping rate G, erratum)")
      }
    }
  }
  due <- arrivals(state)
  if (nrow(due) > 0) state <- note(state, "20.11", "due: ", paste(due$what, collapse = "; "))
  state
}

#' @rdname plan_convoy
#' @export
plan_replacements <- function(state, nation = "German", item = "Infantry", points = 1, arrival = NULL) {
  local_rulings(state)
  turn <- production_turn(state, nation, arrival)
  limits <- filter(replacement_limits(nation, turn), .data$item == .env$item)
  require_arrival_allowed(state, nation, turn + replacement_lead(nation))
  require_rule(nrow(limits) == 1, "20.66", paste("No", item, "may be planned in game-turn", turn))
  require_rule(points > 0, "20.61", "Replacement points are planned from one upwards.")
  require_rule(state$options$logistics || nation != "trucks" || item == "Medium", "32.52", "Without the logistics rules only medium truck points come, as motorization points.")
  limits$total <- pool_total(state, nation, item, limits$total)
  state$pool <- shipping_columns(state$pool)
  booked <- filter(state$pool, .data$nation == .env$nation, .data$item == .env$item, !.data$lane %in% 0)
  planned_turn <- booked$arrives_turn - replacement_lead(nation)
  month <- turn_date(turn)$month
  half <- ceiling(turn_date(turn)$week / 2)
  span <- switch(limits$per, game_turn = planned_turn == turn,
                 two_weeks = map_lgl(planned_turn, \(t) turn_date(t)$month == month && ceiling(turn_date(t)$week / 2) == half && abs(turn - t) < 4),
                 month = map_lgl(planned_turn, \(t) turn_date(t)$month == month && turn - t < 6))
  require_rule(is.na(limits$max) || sum(booked$points[span]) + points <= limits$max, "20.61", paste0("At most ", limits$max, " ", item, " per ", str_replace(limits$per, "_", " ")))
  require_rule(sum(booked$points) + points <= limits$total, "20.61", paste("The pool holds", limits$total, item, "for the whole game."))
  local <- item %in% french_guns
  state$pool <- bind_rows(state$pool, tibble(nation = nation, item = item, points = points, arrives_turn = turn + replacement_lead(nation), arrived = local,
                                           lane = NA_real_, lost = 0))
  # note to chart 20.66: the French guns stand in the Tunis box and are called up without delay or convoy
  if (local) return(add_replacements(state, nation, item, points, "Tunis") |> note("20.66", points, " ", item, " points are called up in Tunis"))
  note(state, "20.63", points, " ", nation, " ", item, " planned")
}

#' @rdname plan_convoy
#' @export
arrivals <- function(state) {
  local_rulings(state)
  turn <- state$clock$turn
  stage <- current_step(state)$stage
  listed <- reinforcements[reinforcements$turn == turn & reinforcements$stage == stage, ]
  units <- map2(listed$units, listed$nation, \(u, n) tibble(nation = n, what = if (is.data.frame(u)) as.character(u$unit) else character())) |> list_rbind()
  if (nrow(listed) > 0) units <- bind_rows(tibble(nation = character(), what = character(), action = character()),
                                           pmap(list(listed$units, listed$nation, listed$action), \(u, n, a) {
                                             tibble(nation = n, what = if (is.data.frame(u)) as.character(u$unit) else character(), action = a)
                                           }) |> list_rbind())
  points <- filter(shipping_columns(state$pool), .data$arrives_turn == .env$turn, !.data$arrived, .data$points > .data$lost) |>
    mutate(points = .data$points - .data$lost)
  bind_rows(units, tibble(nation = points$nation, what = paste(points$points, points$item), action = rep("replacement", nrow(points))))
}

#' Fuel, trucks and the railway in a game
#'
#' `siphon_fuel()` passes fuel that one unit carries to another in the same hex
#' when the hex holds no other fuel (49.1, 49.17): up to the capacity of the
#' receiver, for three capability points each, in a movement segment.
#' With `from = "vehicles"` the fuel comes from the abandoned or broken down enemy
#' vehicles in the hex, not from destroyed ones, as `siphon_source_ok()` tells
#' (49.17). They hold the fuel their trucks carried; what is in their own tanks is
#' open point F209. Fuel is counted in points and
#' burned by vehicles that move (49.0, 49.11, 49.12); it travels on trucks, never
#' as cargo of tanks or of men on foot (49.2), and trucks that carry it burn it too
#' (49.18).
#'
#' `recover_vehicles()` lets a unit with engineering capability in an adjacent hex
#' outside the salt marsh take over vehicles abandoned there (53.3, 53.32): ten
#' points for the unit, none if an enemy combat unit is next to either hex.
#' `recovery_allowed()` is the test.
#'
#' `rail_supplies()` moves supplies of one kind from dump to dump along the
#' Commonwealth railway in the rail phase (54.3, 54.31, 54.33, 54.35, and the
#' sequence of play of 48.0 against 54.43): 1,500 tons in a stage in each direction
#' (54.32), not in the direction troops took that stage, and not again that stage
#' once unloaded. The stage of the month in which the railway is not used (54.34)
#' is named by `close_railway()`. `railway_closed()` tells whether the railway
#' carries nothing in the current stage: the stage that was named or, if none
#' was named, the last operations stage of the month (54.34). The Axis uses the
#' line with rolling stock it bought
#' with `buy_rolling_stock()`: 250 stores and 100 fuel at a rail hex for 300 tons a
#' stage, on at least five connected hexes it controls (those its combat units went
#' through last, 54.41, F207), in the naval convoy stage (54.43, F206), never on the Barce line
#' and never with new track (54.4, 54.42, 54.43, 54.45, 54.46). `rail_load_ok()` is
#' the test of what a train carries.
#'
#' Trucks come in three lines: with a unit, between units and forward dumps, and
#' between ports and dumps (53.0, 53.1, 53.11, 53.12, 53.13, 53.14); convoys move
#' in their own segment (53.2, 53.21) and a unit at cohesion -5 keeps its trucks
#' (53.23). Supplies that a truck unloaded are not loaded by another truck in the
#' same segment, and later in the stage they carry the points their first trucks
#' spent (53.25); [load_supplies()] applies this. A hex takes what chart 54.12
#' allows (54.13); dumps should lie within a stage of truck travel (54.16).
#'
#' @inheritSection game_actions Units out of play
#' @param state A game.
#' @param from,to Units for `siphon_fuel()`, or `from = "vehicles"`; hexes for `rail_supplies()`.
#' @param fuel Points of fuel.
#' @param status Status of the enemy vehicles.
#' @param unit Unit number or name.
#' @param hex Hex name.
#' @param model Vehicle model of the marker.
#' @param engineering Whether the recovering unit has engineering capability.
#' @param adjacent Whether it is next to the hex of the vehicles.
#' @param in_salt_marsh Whether it stands in a salt marsh itself.
#' @param enemy_adjacent Whether an enemy combat unit is next to either hex.
#' @param kind `"ammunition"`, `"fuel"` or `"stores"`.
#' @param kinds Kinds of supplies on the train.
#' @param amount Points of supplies.
#' @param side Side.
#' @param sets Sets of rolling stock.
#' @param hexes Connected rail hexes the Axis controls.
#' @param troops_same_direction Whether troops went that way this stage.
#'
#' @returns A game; `siphon_source_ok()` and `rail_load_ok()` logicals,
#'   `recovery_allowed()` a tibble.
#' @family supply
#' @export
#' @examples
#' game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
#'   add_dump("C2002", "commonwealth", fuel = 4000) |>
#'   add_dump("C2008", "commonwealth") |>
#'   rail_supplies("C2002", "C2008", "fuel", 4000)
#' stock(game, "C2008", "commonwealth")
#' siphon_source_ok("destroyed")
#' recovery_allowed(engineering = TRUE)
#' rail_load_ok(c("fuel", "stores"))
#'
#' # A tank unit drains the trucks in its hex, which holds no other fuel
#' game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
#'   add_custom_unit("Convoy", "German", "C1903", category = "truck", trucks = c(0, 10, 0)) |>
#'   add_custom_unit("Pz", "German", "C1903", strength_of("Pz III H", 5)) |>
#'   add_dump("C1903", "axis", fuel = 60) |>
#'   load_supplies("Convoy", fuel = 60) |>
#'   siphon_fuel("Convoy", "Pz", fuel = 50)
#' game_log(game, 1)[, c("case", "text")]
#'
#' # Engineers next to the salt marsh take over trucks abandoned in it
#' game <- add_custom_unit(game, "Pioniere", "German", "C1904", strength_of("m", 3, "German"),
#'                         category = "engineer")
#' game$vehicles <- tibble::tibble(hex = "C1905", nation = "German", model = "medium truck",
#'                                 status = "abandoned", toe = 3, towed_stage = FALSE,
#'                                 towed_phase = FALSE)
#' recover_vehicles(game, "Pioniere", "C1905", "medium truck") |> game_log(1)
#'
#' # The Axis buys rolling stock and runs a train
#' game_new(example_map(), logistics = TRUE, strict = FALSE) |>
#'   add_dump("C2002", "axis", fuel = 5200, stores = 500) |>
#'   add_dump("C2008", "axis") |>
#'   add_custom_unit("Panzer", "German", "C2002", strength_of("Pz III H", 5)) |>
#'   move_unit("Panzer", sprintf("C20%02d", 2:8)) |>
#'   buy_rolling_stock("C2002", sets = 2) |>
#'   rail_supplies("C2002", "C2008", "fuel", 4800, side = "axis") |>
#'   game_log(2)
#'
#' # Open now; closed in the last stage of January 1941, as no other stage was named
#' railway_closed(game)
#' last_stage <- game_new(example_map(), turn = date_turn(1941, 1, 4), stage = 3,
#'                        logistics = TRUE, strict = FALSE)
#' railway_closed(last_stage)
#' at_rail <- game_new(example_map(), stage = 1, logistics = TRUE, strict = FALSE) |>
#'   advance_to("rail")
#' railway_closed(close_railway(at_rail))
siphon_fuel <- function(state, from, to, fuel = 1) {
  local_rulings(state)
  if (identical(from, "vehicles")) return(siphon_vehicles(state, to, fuel))
  giver <- unit_in_play(state, from)
  taker <- unit_in_play(state, to)
  require_step(state, c("movement", "truck convoy"))
  require_rule(giver$hex == taker$hex, "49.17", "Both units must be in the same hex.")
  require_rule(stock_of_dumps(state, giver$hex, giver$side)$fuel <= 0, "49.17", "Fuel is siphoned only when the hex holds no other fuel.")
  source <- which(state$supplies$holder %in% as.character(giver$unit_id))
  held <- sum(state$supplies$fuel[state$supplies$holder %in% as.character(taker$unit_id)])
  require_rule(sum(state$supplies$fuel[source]) >= fuel, "49.17", paste(giver$name, "does not carry that much fuel."))
  capacity <- fuel_load(state, taker$unit_id)
  require_rule(held + fuel <= capacity, "49.17", paste0(taker$name, " holds at most ", capacity, " fuel."))
  state <- take_from_rows(state, source, "fuel", fuel)
  state |>
    put_supplies(taker$hex, taker$side, "load", as.character(taker$unit_id), fuel = fuel) |>
    spend_cp(c(giver$unit_id, taker$unit_id), 3) |>
    note("49.17", taker$name, " siphons ", fuel, " fuel from ", giver$name)
}

siphon_vehicles <- function(state, to, fuel) {
  taker <- unit_of(state, to)
  require_step(state, c("movement", "truck convoy"))
  owner <- other_side(taker$side)
  left <- state$vehicles$hex == taker$hex & held_by(state$vehicles) == owner & siphon_source_ok(state$vehicles$status)
  require_rule(any(left), "49.17", paste("No abandoned or broken down enemy vehicle stands in", taker$hex))
  source <- wreck_rows(state, taker$hex, owner)
  require_rule(sum(state$supplies$fuel[source]) >= fuel, "49.17", paste("The enemy vehicles hold", sum(state$supplies$fuel[source]), "fuel."))
  held <- sum(state$supplies$fuel[state$supplies$holder %in% as.character(taker$unit_id)])
  capacity <- fuel_load(state, taker$unit_id)
  require_rule(held + fuel <= capacity, "49.17", paste0(taker$name, " holds at most ", capacity, " fuel."))
  take_from_rows(state, source, "fuel", fuel) |>
    put_supplies(taker$hex, taker$side, "load", as.character(taker$unit_id), fuel = fuel) |>
    spend_cp(taker$unit_id, 3) |>
    note("49.17", taker$name, " siphons ", fuel, " fuel from enemy vehicles")
}

take_from_rows <- function(state, rows, kind, amount) {
  for (row in rows) {
    part <- min(amount, state$supplies[[kind]][row])
    if (is.finite(state$supplies[[kind]][row])) state$supplies[[kind]][row] <- state$supplies[[kind]][row] - part
    amount <- amount - part
  }
  state
}

#' @rdname siphon_fuel
#' @export
siphon_source_ok <- function(status = "broken down") status %in% c("abandoned", "broken down")

#' @rdname siphon_fuel
#' @export
recovery_allowed <- function(engineering = FALSE, adjacent = TRUE, in_salt_marsh = FALSE, enemy_adjacent = FALSE) {
  tibble(allowed = engineering && adjacent && !in_salt_marsh && !enemy_adjacent, cp = 10)
}

#' @rdname siphon_fuel
#' @export
recover_vehicles <- function(state, unit, hex, model) {
  local_rulings(state)
  me <- unit_in_play(state, unit)
  hex <- hex_id(hex)
  row <- which(state$vehicles$hex == hex & state$vehicles$model == model & state$vehicles$status == "abandoned")
  require_rule(length(row) > 0, "53.32", paste("No abandoned", model, "in", hex))
  foes <- combat_units(state, other_side(me$side))$hex
  foes <- foes[on_map(foes)]
  near <- any(hex_distance(me$hex, foes) <= 1) || any(hex_distance(hex, foes) <= 1)
  test <- recovery_allowed(me$engineering, hex_distance(me$hex, hex) == 1, hex_terrain(state$map, me$hex) == "salt marsh", near)
  require_rule(test$allowed, "53.32", "Recovery takes a unit with engineering capability in an adjacent hex outside the salt marsh, with no enemy combat unit adjacent.")
  marker <- state$vehicles[row[1], ]
  state$vehicles <- state$vehicles[-row[1], ]
  state <- spend_cp(state, me$unit_id, test$cp)
  truck <- str_detect(model, " truck$")
  points <- as.numeric(c("light", "medium", "heavy") == str_remove(model, " truck$")) * marker$toe
  state <- if (truck) {
    add_custom_unit(state, paste("recovered", model, nrow(state$log)), marker$nation, me$hex, category = "truck", trucks = points)
  } else {
    add_custom_unit(state, paste("recovered", model, nrow(state$log)), marker$nation, me$hex, strength_of(model, marker$toe, marker$nation), stacking = 0)
  }
  state |>
    set_units(tail(state$units$unit_id, 1), attached_to = me$unit_id) |>
    note("53.32", me$name, " recovers ", marker$toe, " ", model, " from ", hex)
}

#' @rdname siphon_fuel
#' @export
rail_load_ok <- function(kinds = "fuel", troops_same_direction = FALSE) {
  length(unique(kinds)) == 1 && all(kinds %in% c("ammunition", "fuel", "stores")) && !troops_same_direction
}

rail_barred <- function(state, hexes) {
  rails <- rail_hexes(state)
  held <- intersect(combat_units(state, "axis")$hex, rails)
  length(held) > 0 && any(hex_xy(hexes)$x < max(hex_xy(held)$x))
}

# 54.41: a rail hex belongs to the side whose land combat unit last went through it.
hold_rails <- function(state, side, hexes, ids) {
  hexes <- intersect(hexes, rail_hexes(state))
  if (length(hexes) == 0 || !any(ids %in% combat_units(state, side)$unit_id)) return(state)
  set_mark(state, hexes, "rail held", if (side == "axis") 1 else 0, "game")
}

# F207: under reading B the Axis begins a scenario holding every rail hex west of its most easterly combat unit.
start_rails <- function(state) {
  if (ruling("F207") != "B") return(state)
  rails <- rail_hexes(state)
  axis <- combat_units(state, "axis")$hex
  axis <- axis[on_map(axis)]
  west <- rails[hex_xy(rails)$x < max(hex_xy(axis)$x, -Inf)]
  if (length(west) == 0) return(state)
  set_mark(state, west, "rail held", 1, "game")
}

axis_rails <- function(state, hex = NULL) {
  rails <- rail_hexes(state)
  held <- rails[get_mark(state, rails, "rail held") == 1 | rails %in% combat_units(state, "axis")$hex]
  held <- setdiff(held, combat_units(state, "commonwealth")$hex)
  lines <- filter(working_rails(state), .data$from %in% held, .data$to %in% held)
  joined <- function(seen) {
    repeat {
      more <- setdiff(c(lines$to[lines$from %in% seen], lines$from[lines$to %in% seen]), seen)
      if (length(more) == 0) return(seen)
      seen <- c(seen, more)
    }
  }
  if (!is.null(hex)) return(if (hex %in% held) joined(hex) else character())
  parts <- map(held, joined)
  if (length(parts) == 0) character() else parts[[which.max(lengths(parts))]]
}

# 54.43, F206: under B, the default, the Axis runs its trains in the naval convoy stage, once a game-turn; under A in its
# truck convoy movement phase of each operations stage.
axis_rail_steps <- function() if (ruling("F206") == "A") "truck convoy" else c("convoy schedule", "convoy resolution")

keep_rolling_stock <- function(state) {
  sets <- get_mark(state, "axis", "rolling stock")
  if (sets == 0) return(state)
  hexes <- length(axis_rails(state))
  if (hexes < 5) buy_rolling_stock(state, rail_hexes(state)[1], 0, hexes) else set_mark(state, "axis", "rail hexes", hexes, "game")
}

#' @rdname siphon_fuel
#' @export
rail_supplies <- function(state, from = "C2002", to = "C2008", kind = "fuel", amount = 0, side = "commonwealth") {
  local_rulings(state)
  from <- hex_id(from)
  to <- hex_id(to)
  if (side == "axis") require_step(state, axis_rail_steps(), "axis") else require_step(state, "rail", "commonwealth")
  require_rule(state$options$logistics, "54.3", "Without the logistics game the railway carries supply units, see rail_supply_units().")
  require_rule(!railway_closed(state), "54.34", "The railway is closed this stage: in one operations stage of each month it carries nothing.")
  way <- rail_direction(from, to)
  require_rule(rail_load_ok(kind, get_mark(state, paste(side, "railway", way), "troops") > 0), if (kind == "water") "54.33" else "54.31",
               "A train carries fuel, ammunition or stores, and not in the direction troops took this stage.")
  carried <- get_mark(state, paste(side, "railway", way), "kind", missing = NA)
  kinds <- c("ammunition", "fuel", "stores")
  require_rule(is.na(carried) || carried == match(kind, kinds), "54.33", "The railway carries one kind of supplies at a time.")
  require_rule(side == "axis" || !rail_barred(state, c(from, to)), "8.78", "Rail hexes west of a rail hex held by an Axis combat unit are not used.")
  require_rule(side != "axis" || all(c(from, to) %in% axis_rails(state, from)), "54.41", "The Axis runs trains only over the connected rail hexes that it controls.")
  require_rule(rail_connected(state, from, to), "54.35", paste("No intact railway leads from", from, "to", to))
  tons <- amount * c(ammunition = 4, fuel = 0.125, stores = 1)[[kind]]
  used <- get_mark(state, paste(side, "railway", way), "tons")
  stock <- get_mark(state, "axis", "rolling stock")
  capacity <- rail_capacity(side, stock, get_mark(state, "axis", "rail hexes"))
  require_rule(used + tons <= capacity, if (side == "axis") "54.43" else "54.32", paste0("The railway carries ", capacity, " tons in a stage in one direction."))
  key <- cargo_key(from, side, kind)
  rows <- which(state$supplies$hex == from & state$supplies$side == side & is.na(state$supplies$holder) & state$supplies$kind == "dump")
  have <- sum(state$supplies[[kind]][rows])
  require_rule(have - get_mark(state, key, "railed") >= amount, "54.35", paste("The dump in", from, "does not hold", amount, kind, "that may move."))
  require_room(state, to, side, replace(c(ammunition = 0, fuel = 0, stores = 0, water = 0), kind, amount))
  state <- take_from_rows(state, rows, kind, amount)
  state <- do.call(put_supplies, c(list(state, to, side, "dump", NA_character_), set_names(list(amount), kind)))
  there <- cargo_key(to, side, kind)
  state |>
    set_mark(there, "railed", get_mark(state, there, "railed") + amount, "stage") |>
    set_mark(paste(side, "railway", way), "tons", used + tons, "stage") |>
    set_mark(paste(side, "railway", way), "kind", match(kind, kinds), "stage") |>
    note("54.35", amount, " ", kind, " go by rail from ", from, " to ", to)
}

# 54.34: one operations stage of each calendar month is the unused one. If the railway has not been closed when the
# last operations stage of the month comes, that stage is the one in which it carries nothing.
#' @rdname siphon_fuel
#' @export
railway_closed <- function(state) {
  if (get_mark(state, "railway", "closed") > 0) return(TRUE)
  now <- turn_date(state$clock$turn)
  last <- state$clock$stage %in% 3 && turn_date(state$clock$turn + 1)$month != now$month
  last && get_mark(state, "railway", paste("closed in", paste(now$year, now$month))) == 0
}

#' @rdname siphon_fuel
#' @export
close_railway <- function(state) {
  local_rulings(state)
  month <- paste(turn_date(state$clock$turn)$year, turn_date(state$clock$turn)$month)
  require_rule(get_mark(state, "railway", paste("closed in", month)) == 0, "54.34", "The railway is closed for one stage of a month.")
  state |>
    set_mark("railway", "closed", 1, "stage") |>
    set_mark("railway", paste("closed in", month), 1, "game") |>
    note("54.34", "the railway is not used this stage")
}

#' @rdname siphon_fuel
#' @export
buy_rolling_stock <- function(state, hex = "C2002", sets = 1, hexes = length(axis_rails(state, hex_id(hex)))) {
  local_rulings(state)
  hex <- hex_id(hex)
  require_rule(hex %in% rail_hexes(state), "54.43", paste(hex, "is no working rail hex."))
  if (hexes < 5) {
    return(state |>
      set_mark("axis", "rolling stock", 0, "game") |>
      set_mark("axis", "rail hexes", hexes, "game") |>
      note("54.45", "the Axis holds fewer than five connected rail hexes; its rolling stock is destroyed"))
  }
  bill <- rolling_stock_cost(sets)
  state |>
    take_supplies(hex, "axis", stores = bill$stores, fuel = bill$fuel, case = "54.43") |>
    set_mark("axis", "rolling stock", get_mark(state, "axis", "rolling stock") + sets, "game") |>
    set_mark("axis", "rail hexes", hexes, "game") |>
    note("54.43", "the Axis puts ", sets, " sets of rolling stock on the line at ", hex)
}

#' Ports and coastal shipping in a game
#'
#' `set_port()` records the level of a port and what blocks it; Tobruk starts with
#' the San Giorgio in its harbour (55.25). `block_port()` scuttles ships in a
#' harbour (55.2, 55.21, 55.22, 55.23): an engineer battalion or a Commonwealth
#' headquarters with engineers in the port hex spends ammunition and stores that
#' are in the hex, in the construction phase, for one level in a stage (55.24).
#' `clear_port()` undoes it at the cost of 55.26; when Commonwealth engineers have
#' cleared Tobruk, the San Giorgio is gone (30.17). `mine_port()` lays mines from the
#' air and `sweep_mines()` rolls for each mine with an engineer unit that then does
#' nothing else that stage (55.27). `roll_bizerta()` is the roll of two dice that
#' opens Bizerta from the first game-turn of June 1941 (55.17). Levels come back by
#' themselves at the end of a stage without bombs (55.18).
#'
#' `add_coastal_ship()` gives the Axis a coastal ship with its tonnage (56.3,
#' 56.31) and `sail_coastal()` moves it in the truck convoy phase only (56.32): 50
#' points, one for a hex at sea or on the coast (30.14) and five each to load and to
#' unload (56.34), one kind of supplies at a time and never troops, tanks or guns,
#' not into a port at level zero or one the enemy holds (56.33). Four of the boxes west of map A make a
#' stage (56.31 in the 1979 errata), so one box counts 12.5 points; the way is the
#' shortest by sea, and the last box ends off Nofilia, as in chart 8.89 (open point
#' F212). A ship whose
#' points run out stays at sea and goes on, or turns back, in the next stage. One
#' that arrives with fewer than five points keeps its cargo until then; sail it to
#' the port where it lies to unload. It may go on after unloading while its
#' points last and needs no fuel (56.35). Coastal and tactical shipping cannot be
#' attacked (56.33, 58.1).
#'
#' `ship_supplies()` is the tactical shipping of the Commonwealth (5.2 and 48.0,
#' tactical shipping segment): its coastal shipping has no counters and is limited
#' only by port capacity, so supplies go from the dumps of one port to another
#' within the tons each port handles in an operations stage at its present level
#' (55.13, 55.14, chart 55.3), counted on the marks `"tons out"` and `"tons in"`.
#' It cannot be attacked (58.1).
#'
#' `open_cairo()` gives the Commonwealth its unlimited fuel, ammunition, stores and
#' water in Cairo (57.0).
#'
#' @param state A game.
#' @param port Name of the port.
#' @param level Efficiency level; the starting level if left out.
#' @param blocked Levels lost to blocking and mines.
#' @param unit,units Engineer units in the port hex.
#' @param mines Number of mines laid.
#' @param rolls One die for each mine.
#' @param roll Sum of two dice.
#' @param ship Name of the ship.
#' @param tons Tonnage printed on the counter.
#' @param to Port of destination.
#' @param from Port of origin.
#' @param ammunition,fuel,stores,water Points to ship.
#' @param load Named amount to load before sailing, such as `c(fuel = 800)`.
#' @param unload Whether the cargo is unloaded on arrival.
#' @param hex Hex of Cairo.
#'
#' @returns A game.
#' @family ports and convoys
#' @export
#' @examples
#' game <- game_new(printed_map(), turn = 40, logistics = TRUE, strict = FALSE) |>
#'   set_port("Tobruk") |>
#'   add_dump("Tripoli", "axis", fuel = 8000) |>
#'   add_coastal_ship("Coaster", "Tripoli", tons = 500) |>
#'   sail_coastal("Coaster", "Benghazi", load = c(fuel = 4000))
#' game_log(game, 1)
#' game$ports
#' stock(game, "A4827", "axis")
#' roll_bizerta(game, roll = 12) |> game_log(1)
#'
#' # Tobruk with the San Giorgio in the harbour: engineers block or clear a level
#' harbour <- game_new(example_map(), turn = 40, logistics = TRUE, strict = FALSE) |>
#'   set_port("Tobruk", level = 2, blocked = 3) |>
#'   add_custom_unit("RE", "Commonwealth", "C4807", strength_of("m", 3, "Commonwealth"),
#'                   category = "engineer") |>
#'   add_dump("C4807", "commonwealth", ammunition = 200, stores = 200)
#' block_port(harbour, "RE", "Tobruk")$ports
#' clear_port(harbour, "RE", "Tobruk")$ports
#'
#' # Two mines are laid and the engineers sweep one of them
#' mine_port(harbour, "Tobruk", mines = 2) |>
#'   sweep_mines("RE", "Tobruk", rolls = c(3, 4)) |>
#'   game_log(2)
#'
#' # Cairo is opened and supplies are shipped from Alexandria to Tobruk
#' shipped <- open_cairo(harbour) |>
#'   add_dump("Alexandria", "commonwealth", fuel = 8000, stores = 5000) |>
#'   ship_supplies("Alexandria", "Tobruk", fuel = 800, stores = 500)
#' game_log(shipped, 2)[, c("case", "text")]
#' stock(shipped, "E1730", "commonwealth")
#' stock(shipped, "C4807", "commonwealth")
set_port <- function(state, port = "Tobruk", level = NULL, blocked = NULL) {
  local_rulings(state)
  group <- state$options$group
  level <- level %||% starting_port_level(port, if (is.na(group)) 3 else group)
  blocked <- blocked %||% if (port == "Tobruk" && level < port_spec(port)$level) min(3, port_spec(port)$level - level) else 0
  state$ports <- bind_rows(filter(state$ports, .data$port != .env$port), tibble(port = port, level = level, blocked = blocked, bombed = FALSE))
  note(state, if (port == "Tobruk" && blocked > 0) "55.25" else "55.12", port, " works at level ", level, " of ", port_spec(port)$level)
}

known_port <- function(state, port) {
  if (port %in% state$ports$port) return(state)
  state$ports <- bind_rows(state$ports, tibble(port = port, level = port_spec(port)$level, blocked = 0, bombed = FALSE))
  state
}

harbour_crew <- function(state, units, port, case) {
  crew <- units_in_play(state, units)
  able <- (crew$category == "engineer" | crew$category == "infantry" & crew$engineering) & crew$stacking >= 1 | crew$side == "commonwealth" & crew$headquarters & crew$engineering
  require_rule(all(able) && all(crew$hex %in% port_hexes(port)), case, "The work takes an engineer battalion or a Commonwealth headquarters with engineers in the port hex.")
  require_rule(all(get_mark(state, crew$unit_id, "harbour work") == 0), "55.27", "These engineers do other harbour work this stage.")
  crew
}

#' @rdname set_port
#' @export
block_port <- function(state, unit, port = "Tobruk") {
  local_rulings(state)
  require_step(state, "construction")
  bill <- harbor_work(port, "block")
  crew <- harbour_crew(state, unit, port, "55.22")
  require_rule(!crew$hex[1] %in% controlled_hexes(state, other_side(crew$side[1])), "24.17", paste(port, "is in an enemy zone of control."))
  state <- known_port(state, port)
  row <- match(port, state$ports$port)
  require_rule(get_mark(state, port, "level changed") == 0, "55.24", "A port changes by one level in an operations stage.")
  require_rule(state$ports$level[row] > 0, "55.22", paste(port, "is at level zero."))
  state <- take_supplies(state, crew$hex[1], crew$side[1], ammunition = bill$ammunition, stores = bill$stores,
                         water = if (state$weather$kind == "hot") 10 else 0, holder = crew$unit_id, case = "55.22")
  state$ports$level[row] <- state$ports$level[row] - 1
  state$ports$blocked[row] <- state$ports$blocked[row] + 1
  state |>
    set_mark(port, "level changed", 1, "stage") |>
    set_mark(crew$unit_id, "harbour work", 1, "stage") |>
    note(if (port == "Tobruk") "55.23" else "55.22", crew$name[1], " blocks the harbour of ", port, ", now at level ", state$ports$level[row])
}

#' @rdname set_port
#' @export
clear_port <- function(state, units, port = "Tobruk") {
  local_rulings(state)
  require_step(state, "construction")
  bill <- harbor_work(port, "clear")
  crew <- harbour_crew(state, units, port, "55.26")
  require_rule(nrow(crew) >= bill$engineer_units, "55.26", paste(port, "takes", bill$engineer_units, "engineer units."))
  state <- known_port(state, port)
  row <- match(port, state$ports$port)
  wrecks <- state$ports$blocked[row] - get_mark(state, port, "mines")
  require_rule(wrecks > 0, "55.26", paste("The harbour of", port, "is not blocked."))
  require_rule(get_mark(state, port, "level changed") == 0, "55.26", "A port changes by one level in an operations stage.")
  state <- take_supplies(state, crew$hex[1], crew$side[1], ammunition = bill$ammunition, stores = bill$stores, holder = crew$unit_id, case = "55.26")
  state$ports$blocked[row] <- state$ports$blocked[row] - 1
  state$ports$level[row] <- min(port_spec(port)$level, state$ports$level[row] + 1)
  state |>
    set_mark(port, "level changed", 1, "stage") |>
    set_mark(crew$unit_id, "harbour work", 1, "stage") |>
    note("55.26", paste(crew$name, collapse = ", "), " clear the harbour of ", port, ", now at level ", state$ports$level[row]) |>
    remove_san_giorgio(port, crew$side[1], wrecks - 1)
}

# 30.17: the San Giorgio is gone when enemy engineers have cleared the harbour that it blocks (55.25, 55.26).
remove_san_giorgio <- function(state, port, side, wrecks) {
  if (port != "Tobruk" || side != "commonwealth" || wrecks > 0 || !any(state$ships$type == "SG")) return(state)
  state$ships <- filter(state$ships, .data$type != "SG")
  note(state, "30.17", "the San Giorgio is removed from the harbour of Tobruk")
}

#' @rdname set_port
#' @export
mine_port <- function(state, port = "Tobruk", mines = 1) {
  local_rulings(state)
  state <- known_port(state, port)
  row <- match(port, state$ports$port)
  laid <- min(mines, state$ports$level[row])
  state$ports$level[row] <- state$ports$level[row] - laid
  state$ports$blocked[row] <- state$ports$blocked[row] + laid
  state |>
    set_mark(port, "mines", get_mark(state, port, "mines") + laid, "game") |>
    note("55.27", laid, " mines lower ", port, " to level ", state$ports$level[row])
}

#' @rdname set_port
#' @export
sweep_mines <- function(state, unit, port = "Tobruk", rolls = NULL) {
  local_rulings(state)
  require_step(state, "construction")
  crew <- harbour_crew(state, unit, port, "55.27")
  mines <- get_mark(state, port, "mines")
  require_rule(mines > 0, "55.27", paste("There are no mines in", port))
  require_rule(all(crew$cp_spent == 0), "55.27", "Engineers that sweep mines spend no capability points that stage.")
  rolls <- rolls %||% roll_d6(mines)
  swept <- clear_mines(rep_len(rolls, mines))
  row <- match(port, state$ports$port)
  state$ports$blocked[row] <- state$ports$blocked[row] - swept
  state$ports$level[row] <- min(port_spec(port)$level, state$ports$level[row] + swept)
  state |>
    set_mark(port, "mines", mines - swept, "game") |>
    set_mark(crew$unit_id, "harbour work", 1, "stage") |>
    set_mark(crew$unit_id, "may not move", 1, "stage") |>
    note("55.27", crew$name[1], " sweeps ", swept, " of ", mines, " mines in ", port)
}

#' @rdname set_port
#' @export
roll_bizerta <- function(state, roll = roll_2d6()) {
  local_rulings(state)
  require_rule(get_mark(state, "Bizerta", "open") == 0, "55.17", "Bizerta is open.")
  require_rule(state$clock$turn >= 35, "55.17", "Bizerta cannot open before the first game-turn of June 1941.")
  require_rule(get_mark(state, "Bizerta", "rolled") == 0, "55.17", "The Axis rolls for Bizerta once in a game-turn.")
  open <- bizerta_opens(state$clock$turn, roll)
  state <- set_mark(state, "Bizerta", "rolled", 1, "turn")
  if (open) state <- set_port(set_mark(state, "Bizerta", "open", 1, "game"), "Bizerta", port_spec("Bizerta")$level, 0)
  note(state, "55.17", "Bizerta ", if (open) "opens" else "stays closed", " on a roll of ", roll)
}

sea_reach <- function(from) {
  if (!is.null(derived_cache[[paste("sea", from)]])) return(derived_cache[[paste("sea", from)]])
  reach <- set_names(0, from)
  front <- from
  steps <- 0
  while (length(front) > 0) {
    steps <- steps + 1
    near <- setdiff(unique(unlist(map(front, hex_neighbours))), names(reach))
    front <- near[is_sea(near) | near %in% map_hexes$hex[map_hexes$coastal]]
    reach[front] <- steps
  }
  derived_cache[[paste("sea", from)]] <- reach
  reach
}

sea_points <- function(from, to) {
  boxes <- c(Tripolitania = 1, Tripoli = 2, Gabes = 3, Tunis = 4, Bizerta = 4)
  box <- function(place) coalesce(unname(boxes[place]), 0)
  if (from == to) return(0)
  crossed <- 50 / 4 * abs(box(from) - box(to))
  if (box(from) > 0 && box(to) > 0) return(crossed)
  if (ruling("F212") == "B") crossed <- crossed - 50 / 4 * (crossed > 0) + (crossed > 0)
  ends <- c(if (box(from) > 0) hex_id("A2703") else from, if (box(to) > 0) hex_id("A2703") else to)
  if (ends[1] == ends[2]) return(crossed)
  reach <- sea_reach(ends[1])
  crossed + 1 + min(reach[intersect(hex_neighbours(ends[2]), names(reach))])
}

coastal_trip <- function(state, ship, to) {
  here <- state$supplies$hex[coastal_ship_row(state, ship)]
  course <- str_match(here, "^at sea from (.+) to (.+)$")
  if (is.na(course[1])) {
    ports <- locations$place[locations$port]
    from <- first(c(ports[map_lgl(ports, \(port) here %in% port_hexes(port))], here))
    return(list(at_sea = FALSE, from = from, to = to, way = sea_points(port_hexes(from)[1], port_hexes(to)[1])))
  }
  require_rule(to %in% course[2:3], "56.31", paste0(ship, " is ", here, "; it goes on or turns back."))
  left <- get_mark(state, ship, "sea left")
  if (to == course[3]) return(list(at_sea = TRUE, from = course[2], to = to, way = left))
  list(at_sea = TRUE, from = course[3], to = to, way = sea_points(port_hexes(course[2])[1], port_hexes(course[3])[1]) - left)
}

stay_at_sea <- function(state, ships, trip, left) {
  state$supplies$hex[state$supplies$kind == "ship" & state$supplies$holder %in% ships] <- paste("at sea from", trip$from, "to", trip$to)
  state |>
    set_mark(ships, "ship cp", 50, "stage") |>
    set_mark(ships, "sea left", left, "game") |>
    note("56.31", paste(ships, collapse = " and "), " at sea for ", trip$to, " with ", left, " points to go")
}

coastal_ship_row <- function(state, ship) {
  row <- which(state$supplies$kind == "ship" & state$supplies$holder %in% ship)
  if (length(row) != 1) abort(paste0("The game has no coastal ship ", ship, "."))
  row
}

#' @rdname set_port
#' @export
add_coastal_ship <- function(state, ship = "Coaster", port = "Tripoli", tons = 500) {
  local_rulings(state)
  if (ship %in% state$supplies$holder) abort(paste0("There is a ship ", ship, " already."))
  state$supplies <- bind_rows(state$supplies, tibble(hex = port_hexes(port)[1], side = "axis", kind = "ship", holder = ship,
                                                     ammunition = 0, fuel = 0, stores = 0, water = 0))
  set_mark(state, ship, "tonnage", tons, "game")
}

#' @rdname set_port
#' @export
sail_coastal <- function(state, ship = "Coaster", to = "Benghazi", load = NULL, unload = TRUE) {
  local_rulings(state)
  require_step(state, "truck convoy", "axis")
  row <- coastal_ship_row(state, ship)
  here <- state$supplies$hex[row]
  require_rule(get_mark(state, ship, "carries unit") == 0, "32.35", paste(ship, "carries a supply unit."))
  trip <- coastal_trip(state, ship, to)
  aboard <- unlist(state$supplies[row, c("ammunition", "fuel", "stores", "water")])
  loads <- as.numeric(!is.null(load))
  if (!is.null(load)) {
    kind <- names(load)[1]
    require_rule(!trip$at_sea && get_mark(state, ship, "ship cp") == 0, "56.34", "A ship loads in port at the start of the phase.")
    require_rule(length(load) == 1 && kind %in% names(aboard), "56.34", "A ship loads one kind of supplies, never troops, tanks or guns.")
    require_rule(all(aboard[names(aboard) != kind] == 0), "56.34", "A ship carries one kind of cargo at a time.")
    weight <- do.call(supply_tons, as.list(set_names(aboard[[kind]] + load[[1]], kind)))
    require_rule(weight <= get_mark(state, ship, "tonnage"), "56.31", paste0(ship, " carries ", get_mark(state, ship, "tonnage"), " tons."))
    state <- do.call(take_supplies, c(list(state, here, "axis"), as.list(load), list(case = "56.34")))
    row <- coastal_ship_row(state, ship)
    state$supplies[[kind]][row] <- state$supplies[[kind]][row] + load[[1]]
  }
  left <- 50 - get_mark(state, ship, "ship cp") - 5 * loads
  require_rule(left > 0, "56.31", paste(ship, "has spent its 50 points."))
  require_rule(port_level(state, to) > 0, "56.33", paste(to, "is neutralized."))
  foes <- state$units$hex[state$units$active & state$units$side == "commonwealth"]
  require_rule(!any(port_hexes(to) %in% foes), "56.33", paste(to, "is held by the enemy."))
  if (trip$way > left) return(stay_at_sea(state, ship, trip, trip$way - left))
  there <- port_hexes(to)[1]
  state$supplies$hex[row] <- there
  unload <- unload && left - trip$way >= 5
  voyage <- coastal_voyage(trip$way, loads, as.numeric(unload))
  spent <- get_mark(state, ship, "ship cp") + voyage$cp
  if (unload) {
    cargo <- as.list(unlist(state$supplies[row, c("ammunition", "fuel", "stores", "water")]))
    require_room(state, there, "axis", cargo)
    state$supplies[row, c("ammunition", "fuel", "stores", "water")] <- list(0, 0, 0, 0)
    state <- do.call(put_supplies, c(list(state, there, "axis", "dump", NA_character_), cargo))
  }
  state |>
    set_mark(ship, "ship cp", spent, "stage") |>
    note(if (unload) "56.34" else "56.35", ship, " sails to ", to, " for ", voyage$cp, " points", if (unload) " and unloads" else "")
}

#' @rdname set_port
#' @export
ship_supplies <- function(state, from = "Alexandria", to = "Tobruk", ammunition = 0, fuel = 0, stores = 0, water = 0) {
  local_rulings(state)
  require_step(state, "tactical shipping")
  ports <- locations$place[locations$port]
  require_rule(all(c(from, to) %in% ports) && from != to, "48.0", "Tactical shipping carries cargo between two African ports.")
  state <- known_port(known_port(state, from), to)
  foes <- state$units$hex[state$units$active & state$units$side == "axis"]
  require_rule(!any(c(port_hexes(from), port_hexes(to)) %in% foes), "48.0", "Both ports must be free of the enemy.")
  cargo <- c(ammunition = ammunition, fuel = fuel, stores = stores, water = water)
  tons <- supply_tons(ammunition, fuel, stores, water)
  require_rule(all(cargo >= 0) && tons > 0, "48.0", "Nothing is shipped.")
  room <- function(port, mark) port_capacity(port, port_level(state, port), get_mark(state, port, "stacking in"))$tons - get_mark(state, port, mark)
  for (end in list(c(from, "tons out"), c(to, "tons in"))) {
    require_rule(tons <= room(end[1], end[2]) + 1e-9, "55.13",
                 paste0(end[1], " has ", max(0, room(end[1], end[2])), " ", end[2], " left in this operations stage; the cargo weighs ", tons, "."))
  }
  rows <- which(state$supplies$hex %in% port_hexes(from) & state$supplies$side == "commonwealth" & is.na(state$supplies$holder) &
                  state$supplies$kind == "dump")
  for (kind in names(cargo)[cargo > 0]) {
    have <- sum(state$supplies[[kind]][rows])
    require_rule(have >= cargo[[kind]], "48.0", paste0("The dumps of ", from, " hold ", have, " ", kind, "."))
    left <- cargo[[kind]]
    for (row in rows) {
      part <- min(left, state$supplies[[kind]][row])
      if (is.finite(state$supplies[[kind]][row])) state$supplies[[kind]][row] <- state$supplies[[kind]][row] - part
      left <- left - part
    }
  }
  there <- port_hexes(to)[1]
  require_room(state, there, "commonwealth", c(ammunition = ammunition, fuel = fuel, stores = stores, water = water))
  state |>
    put_supplies(there, "commonwealth", "dump", NA_character_, ammunition, fuel, stores, water) |>
    set_mark(from, "tons out", get_mark(state, from, "tons out") + tons, "stage") |>
    set_mark(to, "tons in", get_mark(state, to, "tons in") + tons, "stage") |>
    note("48.0", "the Commonwealth ships ", tons, " tons of supplies from ", from, " to ", to)
}

#' @rdname set_port
#' @export
open_cairo <- function(state, hex = "E1730") {
  local_rulings(state)
  state |>
    add_dump(hex, "commonwealth", ammunition = Inf, fuel = Inf, stores = Inf, water = Inf) |>
    note("57.0", "Cairo holds unlimited supplies for the Commonwealth")
}
