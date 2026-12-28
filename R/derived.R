pick_rows <- function(table, rows) {
  out <- lapply(unclass(table), `[`, rows)
  attributes(out) <- list(names = names(table), row.names = .set_row_names(length(rows)), class = class(table))
  out
}

add_rows <- function(table, new) {
  if (!identical(names(table), names(new))) return(bind_rows(table, as_tibble(new)))
  size <- lengths(new)
  n <- if (any(size == 0)) 0 else max(size)
  out <- unclass(table)
  for (column in names(new)) out[[column]] <- c(out[[column]], rep_len(new[[column]], n))
  attributes(out) <- list(names = names(table), row.names = .set_row_names(length(out[[1]])), class = class(table))
  out
}

set_cells <- function(table, column, rows, value) {
  kind <- class(table)
  out <- unclass(table)
  out[[column]][rows] <- value
  class(out) <- kind
  out
}

derived_cache <- new.env(parent = emptyenv())
derived_cache$areas <- list()
derived_cache$room <- list()

# 53.11: first line trucks carry the men of their unit or its supplies. What the cargo fills is not there for the men.
first_line_cargo <- function(state) {
  rows <- which(state$supplies$kind == "cargo")
  rows <- rows[state$units$category[match(state$supplies$holder[rows], state$units$unit_id)] != "truck"]
  held <- unclass(state$supplies)[c("holder", "ammunition", "fuel", "stores", "water")] |> map(\(x) x[rows])
  some <- held$ammunition + held$fuel + held$stores + held$water > 0
  map(held, \(x) x[some])
}

spare_trucks <- function(units, cargo) {
  for (i in seq_along(cargo$holder)) {
    row <- match(cargo$holder[i], units$unit_id)
    trucks <- c(units$light[row], units$medium[row], units$heavy[row])
    left <- max(0, 1 - cargo_share(trucks, cargo$ammunition[i], cargo$fuel[i], cargo$stores[i], cargo$water[i]))
    units$light[row] <- trucks[1] * left
    units$medium[row] <- trucks[2] * left
    units$heavy[row] <- trucks[3] * left
  }
  units
}

unit_facts <- function(state) {
  units <- unclass(state$units)[c("unit_id", "name", "nation", "side", "category", "id_code", "hex", "attached_to", "light", "medium", "heavy", "active")]
  strength <- unclass(state$strength)[c("unit_id", "class", "toe", "cpa")]
  marks <- state$marks
  read <- list(units = units, strength = strength, marks = marks, supplies = unclass(state$supplies)[c("kind", "holder", "ammunition", "fuel", "stores", "water")],
               version = active_version(), rulings = active_rulings())
  if (identical(derived_cache$read, read)) return(derived_cache$facts)
  led <- marks$subject[marks$mark == "began stage with Rommel" & coalesce(marks$value, 0) != 0]
  seen <- list(units = units, strength = strength, led = led, cargo = first_line_cargo(state), version = active_version(), rulings = active_rulings())
  facts <- keep_recent("kept", seen, \() derive_units(spare_trucks(units, seen$cargo), strength, led))
  derived_cache$read <- read
  derived_cache$facts <- facts
  facts
}

keep_recent <- function(name, seen, find) {
  kept <- derived_cache[[name]]
  for (i in seq_along(kept)) {
    if (identical(kept[[i]]$seen, seen)) {
      if (i > 1) derived_cache[[name]] <- c(kept[i], kept[-i])
      return(kept[[i]]$facts)
    }
  }
  facts <- find()
  derived_cache[[name]] <- head(c(list(list(seen = seen, facts = facts)), derived_cache[[name]]), 6)
  facts
}

least_by <- function(x, group, n) {
  out <- rep(Inf, n)
  at <- order(group, x)
  first <- at[!duplicated(group[at])]
  out[group[first]] <- x[first]
  out[unique(group[is.na(x)])] <- NA
  out
}

sum_by <- function(x, group, n) {
  out <- numeric(n)
  if (length(group) == 0) return(out)
  total <- rowsum(x, group)
  out[as.integer(rownames(total))] <- total[, 1]
  out
}

formation_pairs <- function(units) {
  n <- length(units$unit_id)
  parent <- match(units$attached_to, units$unit_id)
  parent[!units$active | is.na(units$attached_to)] <- NA
  over <- member <- top <- at <- seq_len(n)
  repeat {
    top <- parent[top]
    on <- which(!is.na(top))
    top <- top[on]
    at <- at[on]
    new <- which(!(top * (n + 1) + at) %in% (over * (n + 1) + member))
    if (length(new) == 0) break
    top <- top[new]
    at <- at[new]
    over <- c(over, top)
    member <- c(member, at)
  }
  list(over = over, member = member)
}

# 3.4 C (addenda): emplaced guns have a CPA of 0 and never move; the guns of 0+ do with trucks.
is_emplaced <- function(units) units$nation == "Italian" & units$id_code %in% "pp"

# Chart 4.48: the anti-air guns of a coastal defense group may be moved on trucks once its artillery is gone.
keeps_emplaced <- function(units, strength) {
  units$unit_id %in% strength$unit_id[strength$class == "artillery" & strength$toe > 0] | units$medium + units$heavy == 0
}

# 8.96: the highest formation in the hex controls the trucks of all that is attached to it.
trucks_under <- function(units) {
  top <- seq_along(units$unit_id)
  over <- match(units$attached_to, units$unit_id)
  over[!units$active | units$apart %in% TRUE] <- NA
  seen <- 0
  while (any(up <- !is.na(over[top])) && seen < length(top)) {
    top[up] <- over[top[up]]
    seen <- seen + 1
  }
  top
}

# 8.95: the owner tells the trucks off one by one. Guns need medium or heavy trucks, the rest is for the men.
carried_by_formation <- function(units, men, guns) {
  n <- length(units$unit_id)
  top <- trucks_under(units)
  pool <- map(units[c("light", "medium", "heavy")], \(points) sum_by(points, top, n))
  guns <- sum_by(guns, top, n)
  room <- 0.5 * pool$light + pmax(0, pool$medium - guns) + 2 * (pool$heavy - pmax(0, guns - pool$medium))
  enough <- guns <= pool$medium + pool$heavy & sum_by(men, top, n) <= room
  list(rides = enough[top], light = pool$light[top], medium = pool$medium[top], heavy = pool$heavy[top])
}

goes_on_foot <- function(class, cpa) class %in% c("infantry", "engineer", "construction") & cpa <= 10 | cpa == 0 | class %in% towed_classes()

# F127: under reading B anti-tank and anti-aircraft guns have no transport of their own and move only on truck points.
towed_classes <- function() if (ruling("F127") == "B") c("anti-tank", "anti-air")

own_allowance <- function(units, strength) {
  n <- length(units$unit_id)
  live <- which(strength$toe > 0)
  row <- match(strength$unit_id[live], units$unit_id)
  live <- live[!is.na(row)]
  row <- row[!is.na(row)]
  extra <- strength$class[live] == "anti-tank" & units$category[row] == "infantry" & units$nation[row] == "Commonwealth"
  live <- live[!extra]
  row <- row[!extra]
  cpa <- if_else(strength$class[live] %in% towed_classes(), 0, strength$cpa[live])
  toe <- strength$toe[live]
  walks <- goes_on_foot(strength$class[live], cpa)
  on_foot <- tabulate(row[walks], n) > 0
  guns <- on_foot & tabulate(row[walks & cpa != 0], n) == 0
  room <- if_else(guns, units$medium + units$heavy, 0.5 * units$light + units$medium + 2 * units$heavy)
  lifted <- sum_by(toe[walks], row[walks], n)
  alone <- on_foot & room >= lifted
  pool <- carried_by_formation(units, if_else(guns, 0, lifted), if_else(guns, lifted, 0))
  carry <- map(c("light", "medium", "heavy"), \(type) {
    rate <- if_else(guns, truck_cpa(type, 1, "guns"), truck_cpa(type, 1, "infantry"))
    if_else(if_else(alone, units[[type]], pool[[type]]) > 0, coalesce(rate, Inf), Inf)
  })
  carried <- pmin(carry[[1]], carry[[2]], carry[[3]], least_by(cpa[!walks], row[!walks], n))
  out <- if_else(alone | on_foot & pool$rides, carried, least_by(cpa, row, n))
  bare <- which(tabulate(row, n) == 0)
  known <- paste(unit_types$nation, unit_types$id_code)
  single <- which(!known %in% known[duplicated(known)])
  type <- single[match(paste(units$nation, units$id_code)[bare], known[single])]
  out[bare] <- if_else(is.na(type), if_else(units$category[bare] == "sgsu", sgsu_cpa(units$nation[bare], units$id_code[bare]), Inf), as.numeric(unit_types$cpa)[type])
  out <- if_else(units$category == "truck", if_else(units$medium + units$heavy > 0, 30, 40), out)
  raiders <- which(units$category == "raider")
  out[raiders] <- map_dbl(raiders, \(i) raider_limits(str_extract(units$name[i], "LRDG|Almasy|Layforce|SAS"))$cpa)
  out[units$name == "Rommel" & units$side == "axis"] <- 60
  fixed <- match(paste(units$nation, units$id_code), known[unit_types$keeps_cpa %in% TRUE])
  out[!is.na(fixed)] <- as.numeric(unit_types$cpa[unit_types$keeps_cpa %in% TRUE])[fixed[!is.na(fixed)]]
  out[is_emplaced(units) & keeps_emplaced(units, strength)] <- 0
  on_trucks <- units$category == "replacement" & units$category[match(units$attached_to, units$unit_id)] %in% "truck"
  out[on_trucks] <- Inf
  out
}

derive_units <- function(units, strength, led = character()) {
  placeless <- units[names(units) != "hex"]
  placeless$apart <- units$hex != units$hex[match(units$attached_to, units$unit_id)]
  formed <- keep_recent("formed", list(units = placeless, strength = strength, version = active_version(), rulings = active_rulings()), \() derive_formations(placeless, strength))
  cpa <- formed$cpa
  rommel <- which(units$name == "Rommel" & units$active)
  if (length(rommel) == 1) {
    beside <- units$hex == units$hex[rommel] & as.character(units$unit_id) %in% led
    cpa[beside] <- cpa[beside] + 5
  }
  cycles <- unname(c(mcinf = "motorcycle", mcrec = "motorcycle recce")[unit_symbol(units$unit_id)])
  mover <- if_else(cpa <= 10, "foot", if_else(formed$size == 1 & !is.na(cycles), cycles, formed$rides))
  # 19.12: only what stands with its parent counts for it.
  together <- which(!units$category[formed$member] %in% non_combat & units$hex[formed$member] == units$hex[formed$over])
  fighters <- tabulate(formed$over[together], length(units$unit_id)) > 0
  split <- unique(units$hex[formed$over[units$hex[formed$over] != units$hex[formed$member]]])
  list(unit_id = units$unit_id, cpa = cpa, mover = mover, size = formed$size, fighters = fighters, split = split, led = led)
}

derive_formations <- function(units, strength) {
  n <- length(units$unit_id)
  pairs <- formation_pairs(units)
  over <- pairs$over
  member <- pairs$member
  within <- function(test) tabulate(over[test[member]], n)
  cpa <- least_by(own_allowance(units, strength)[member], over, n)
  cpa[!is.finite(cpa)] <- 30
  size <- tabulate(over, n)
  heavier <- sum_by((units$medium + units$heavy)[member], over, n)
  light <- sum_by(units$light[member], over, n)
  recce <- units$category == "recce" & !is_desert_patrol(units)
  rides <- case_when(
    within(units$category == "truck") > 0 & heavier > 0 ~ "truck",
    within(units$category == "truck") > 0 ~ "light truck",
    light > 0 & within(units$category %in% c("infantry", "engineer")) > 0 ~ "light truck",
    within(recce) == size ~ "recce",
    .default = "motorized"
  )
  list(over = over, member = member, cpa = cpa, size = size, rides = rides)
}

fact_of <- function(state, id, fact) {
  facts <- unit_facts(state)
  facts[[fact]][match(id, facts$unit_id)]
}
