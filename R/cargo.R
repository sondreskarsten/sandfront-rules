truck_types <- c("light", "medium", "heavy")
supply_goods <- c("ammunition", "fuel", "stores", "water")

trucks_of <- function(state, id) unlist(state$units[match(id, state$units$unit_id), truck_types])

truck_room <- function(trucks, cargo) sum(trucks * map_dbl(truck_types, truck_load, cargo = cargo))

cargo_rows <- function(state, id) which(state$supplies$kind == "cargo" & state$supplies$holder %in% as.character(id))

cargo_of <- function(state, id) colSums(state$supplies[cargo_rows(state, id), supply_goods])

passengers <- function(state, id) state$units$unit_id[state$units$active & state$units$category == "replacement" & state$units$attached_to %in% id]

truck_use <- function(state, id, trucks = trucks_of(state, id)) {
  aboard <- cargo_of(state, id)
  men <- sum(strength_in(state, passengers(state, id))$toe)
  cargo_share(trucks, aboard[["ammunition"]], aboard[["fuel"]], aboard[["stores"]], aboard[["water"]]) + if (men > 0) men / truck_room(trucks, "infantry") else 0
}

take_cargo <- function(state, id, goods) {
  for (kind in names(goods)[goods > 0]) {
    left <- goods[[kind]]
    for (row in cargo_rows(state, id)) {
      part <- min(left, state$supplies[[kind]][row])
      state$supplies[[kind]][row] <- state$supplies[[kind]][row] - part
      left <- left - part
    }
  }
  state
}

put_cargo <- function(state, hex, side, kind, holder, goods) {
  if (sum(goods) <= 0) return(state)
  put_supplies(state, hex, side, kind, holder, goods[["ammunition"]], goods[["fuel"]], goods[["stores"]], goods[["water"]])
}

cargo_on_lost <- function(state, id, before) {
  now <- trucks_of(state, id)
  aboard <- cargo_of(state, id)
  kept <- map_dbl(supply_goods, \(kind) if (truck_room(before, kind) > 0) truck_room(now, kind) / truck_room(before, kind) else 0)
  aboard - floor_safe(aboard * kept)
}

cargo_too_much <- function(state, id) {
  aboard <- cargo_of(state, id)
  use <- if (sum(aboard) > 0) truck_use(state, id) else 0
  if (use <= 1 + 1e-9) return(aboard * 0)
  aboard - if (is.finite(use)) floor_safe(aboard / use) else aboard * 0
}

lose_passengers <- function(state, id, before) {
  now <- trucks_of(state, id)
  for (rider in passengers(state, id)) {
    toe <- sum(strength_in(state, rider)$toe)
    lost <- toe - floor_safe(toe * truck_room(now, "infantry") / truck_room(before, "infantry"))
    if (lost > 0) state <- lose_points(state, rider, lost) |> note("40.62", lost, " replacement points are lost with the trucks that carried them")
  }
  state
}

lose_cargo <- function(state, id, before, picked = NULL, carried_men = FALSE) {
  if (carried_men) return(take_cargo(state, id, cargo_too_much(state, id)))
  if (is.null(picked)) {
    gone <- cargo_on_lost(state, id, before)
    state <- take_cargo(state, id, gone) |> lose_passengers(id, before)
  } else {
    lost <- before - trucks_of(state, id)
    gone <- cargo_of(state, id) * 0
    gone[[picked]] <- min(cargo_of(state, id)[[picked]], truck_room(lost, picked))
    state <- take_cargo(state, id, gone)
  }
  over <- cargo_too_much(state, id)
  gone <- gone + over
  state <- take_cargo(state, id, over)
  if (sum(gone) == 0) return(state)
  note(state, if (is.null(picked)) "12.46" else "27.58", "with the trucks go ", paste(gone[gone > 0], names(gone)[gone > 0], collapse = ", "))
}

strand_cargo <- function(state, id, start = NULL, share = 0) {
  me <- state$units[match(id, state$units$unit_id), ]
  over <- cargo_too_much(state, id)
  if (sum(over) == 0) return(state)
  back <- round(over * share)
  take_cargo(state, id, over) |>
    put_cargo(me$hex, me$side, "wreck", "broken down trucks", over - back) |>
    put_cargo(start %||% me$hex, me$side, "wreck", "broken down trucks", back) |>
    note("21.43", "the broken down trucks of ", me$name, " keep ", paste(over[over > 0], names(over)[over > 0], collapse = ", "))
}

hand_over_cargo <- function(state, from, to, before, goods = NULL) {
  side <- state$units$side[match(from, state$units$unit_id)]
  hex <- state$units$hex[match(from, state$units$unit_id)]
  if (is.null(goods)) {
    aboard <- cargo_of(state, from)
    goods <- floor_safe(aboard - aboard * map_dbl(supply_goods, \(kind) if (truck_room(before, kind) > 0) truck_room(trucks_of(state, from), kind) / truck_room(before, kind) else 0))
  } else {
    goods <- replace(cargo_of(state, from) * 0, names(goods), goods)
    require_rule(all(goods <= cargo_of(state, from)), "53.11", "The trucks do not carry that much.")
  }
  state <- take_cargo(state, from, goods) |> put_cargo(hex, side, "cargo", to, goods)
  for (id in c(from, to)) {
    over <- cargo_too_much(state, id)
    state <- take_cargo(state, id, over) |> put_cargo(hex, side, "dump", NA_character_, over)
  }
  state
}

wreck_rows <- function(state, hex, side) which(state$supplies$kind == "wreck" & state$supplies$hex == hex & state$supplies$side == side)

wrecked_trucks <- function(state, hex, side) {
  lots <- state$vehicles$hex == hex & held_by(state$vehicles) == side & str_detect(state$vehicles$model, " truck$") & state$vehicles$status != "destroyed"
  sum(state$vehicles$toe[lots])
}

part_of_wreck <- function(state, hex, side, share) {
  held <- colSums(state$supplies[wreck_rows(state, hex, side), supply_goods])
  if (share >= 1) held else floor_safe(held * share)
}

take_wreck <- function(state, hex, side, goods) {
  row <- wreck_rows(state, hex, side)
  if (length(row) == 0) return(state)
  state$supplies[row[1], supply_goods] <- state$supplies[row[1], supply_goods] - as.list(goods)
  if (sum(state$supplies[row[1], supply_goods]) <= 0) state$supplies <- state$supplies[-row[1], ]
  state
}

move_wreck <- function(state, from, to, side, share = 1, new_side = side) {
  if (length(wreck_rows(state, from, side)) == 0 || from == to && side == new_side) return(state)
  goods <- part_of_wreck(state, from, side, share)
  state <- take_wreck(state, from, side, goods)
  if (side != new_side) {
    usable <- captured_supplies(goods[["ammunition"]], goods[["stores"]], goods[["fuel"]])
    goods <- c(ammunition = usable$ammunition, fuel = usable$fuel, stores = usable$stores, water = goods[["water"]])
  }
  put_cargo(state, to, new_side, "wreck", "broken down trucks", goods)
}

unload_wreck <- function(state, hex, side, share, id) {
  if (length(wreck_rows(state, hex, side)) == 0) return(state)
  goods <- part_of_wreck(state, hex, side, share)
  state <- take_wreck(state, hex, side, goods) |> put_cargo(hex, side, "cargo", as.character(id), goods)
  over <- cargo_too_much(state, id)
  take_cargo(state, id, over) |> put_cargo(hex, side, "dump", NA_character_, over)
}

surrender_cargo <- function(state, id, captor, share = 1) {
  me <- state$units[match(id, state$units$unit_id), ]
  goods <- floor_safe(cargo_of(state, id) * share)
  usable <- captured_supplies(goods[["ammunition"]], goods[["stores"]], goods[["fuel"]])
  state$units[match(id, state$units$unit_id), truck_types] <- as.list(c(0, 0, 0))
  state$supplies <- filter(state$supplies, !.data$holder %in% as.character(id))
  if (sum(goods) == 0) return(state)
  put_cargo(state, me$hex, captor, "wreck", "broken down trucks", c(ammunition = usable$ammunition, fuel = usable$fuel, stores = usable$stores, water = goods[["water"]])) |>
    note("50.16", "the load of ", me$name, " is captured with its trucks: a third of the ammunition and half of the stores (51.16) can be used")
}

leave_play <- function(state, ids) {
  state$supplies <- filter(state$supplies, !(.data$holder %in% as.character(ids) & .data$kind %in% c("cargo", "load")))
  set_units(state, ids, active = FALSE) |> release_attached(ids)
}

# 19.46: what was attached to a unit that is lost stays with the formation that unit was attached to, or stands by itself.
release_attached <- function(state, ids) {
  orphans <- which(state$units$active & state$units$attached_to %in% ids)
  if (length(orphans) == 0) return(state)
  host <- state$units$attached_to
  while (any(host[orphans] %in% ids)) host[orphans] <- host[match(host[orphans], state$units$unit_id)]
  state$units$attached_to[orphans] <- host[orphans]
  loose <- orphans[is.na(host[orphans])]
  mark_setup_stacks(state, unique(state$units$hex[loose]))
}

pass_on_trucks <- function(state, id) {
  me <- state$units[match(id, state$units$unit_id), ]
  trucks <- trucks_of(state, id)
  if (me$headquarters || me$engineering || is_small_unit(me)) state <- set_mark(state, id, "eliminated", 1, "game")
  if (sum(trucks) == 0) return(leave_play(state, id))
  over <- state$units[state$units$active & state$units$unit_id %in% me$attached_to & state$units$hex == me$hex, ]
  if (nrow(over) == 0 && ruling("F203") == "A") return(leave_play(state, id) |> note("19.62", "the trucks of ", me$name, " leave play with it"))
  if (nrow(over) == 0) return(trucks_stand_alone(state, id) |> leave_play(id))
  give_trucks(state, id, over$unit_id) |>
    leave_play(id) |>
    note("8.96", "the trucks of ", me$name, " go to ", over$name)
}

# 53.11: trucks detached from their unit get a counter of their own.
trucks_stand_alone <- function(state, id) {
  me <- state$units[match(id, state$units$unit_id), ]
  if (sum(trucks_of(state, id)) == 0) return(state)
  state <- add_custom_unit(state, paste("trucks of", me$name), me$nation, me$hex, category = "truck", trucks = c(0, 0, 0))
  give_trucks(state, id, tail(state$units$unit_id, 1)) |>
    note("53.11", "the trucks of ", me$name, " stand by themselves")
}

give_trucks <- function(state, id, to) {
  me <- state$units[match(id, state$units$unit_id), ]
  goods <- cargo_of(state, id)
  state$units[match(to, state$units$unit_id), truck_types] <- as.list(trucks_of(state, to) + trucks_of(state, id))
  state$units[match(id, state$units$unit_id), truck_types] <- as.list(c(0, 0, 0))
  take_cargo(state, id, goods) |> put_cargo(me$hex, me$side, "cargo", as.character(to), goods)
}

tow_wreck <- function(state, rows, to) {
  lots <- rows[str_detect(state$vehicles$model[rows], " truck$")]
  if (length(lots) == 0) return(state)
  from <- state$vehicles$hex[lots[1]]
  side <- held_by(state$vehicles)[lots[1]]
  move_wreck(state, from, to, side, sum(state$vehicles$toe[lots]) / wrecked_trucks(state, from, side))
}
