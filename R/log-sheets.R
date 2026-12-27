#' Log sheets as data
#'
#' `fill_log_sheets()` writes the log sheets of a game (4.5) as tables: everything the 13
#' printed forms have a field for, one fact in one place, numbers as numbers, and keys to
#' join on. `filled_in` in [log_sheet_fields] names the table and column of every printed
#' field. The game is not changed; the sheets are read from it, so they never hold
#' anything that the game does not.
#'
#' With `earlier`, the sheets filled in before, only the tables are redone whose part
#' of the game has changed; the others are taken over. The sheets keep a short hash of
#' what they were read from, not the game, so they are small to store. All tables have `turn`, `stage` and
#' `side`, so those of several stages can be bound together. Each side keeps its own
#' sheets secret from the other (4.5): give `side`, or filter on it.
#'
#' The tables:
#' * `counters`: a row for each combat unit or headquarters that stands on the map for all that is
#'   attached to it in its hex (19.12), with the printed `form` it belongs on (4.52), allowance, points
#'   spent, cohesion, the most points it can produce (actual points; raw for anti-aircraft fire, 11.37),
#'   the supplies it holds and those it needs. `fuel_need` is for the whole allowance and
#'   `fuel_step` for one movement of up to five points (49.13), `ammunition_need` a full load, `stores_need`
#'   for a game-turn, `water_need` for a stage in which everything moves.
#' * `boxes`: a row for each weapon system of each unit of a counter, or one for a unit without any
#'   (4.52). `section` is `"counter"` for the unit the counter shows, `"maneuver"`, `"support"` for units
#'   directly under a division that is not a Commonwealth armored one, or `"augmentation"` for a unit that is attached and not assigned;
#'   `over` is the unit it is attached to. A unit that is assigned and stands elsewhere has a row with
#'   `detached` and no strength. A rating in parentheses (15.17) has `TRUE` in the column ending in `_paren`.
#' * `truck_loads`: for each counter or truck convoy the points of light, medium and heavy trucks by what they
#'   carry: the four supplies, `"guns"`, `"infantry"` (men, prisoners' guards and replacement points) or `"empty"`.
#'   Their sum is all its trucks. The game holds what the trucks of a unit carry, not which truck carries it;
#'   each cargo is spread over the three types alike, as when trucks are lost (12.46).
#' * `truck_convoys` and `riders`: the truck counters, and the units that ride on them.
#' * `vehicles`: broken down, destroyed and captured vehicles, by the side that holds them.
#' * `naval_convoys` and `naval_replacements`: convoys not landed yet and coastal ships, and the replacement points
#'   on the way by item. `tons` counts the replacement points in.
#' * `prisoners` and `guards`: `camp` is more than five points in a hex that do not move (28.14).
#' * `squadrons` and `planes`: where the squadrons are, and a row for each plane. The game counts the planes that are fuelled,
#'   refitted and armed; the first ones of a squadron are taken to be all three.
#' * `air_missions`: planes under way by target, mission, base and squadron.
#' * `dumps`: supplies on the ground, with dummies and supply units. `built` is `FALSE` for supplies outside a dump (24.9).
#' * `supply_needs` and `supply_stocks`: what a side needs and has, by where it lies.
#' * `requisitions`: what a counter lacks of its needs and of its full strength.
#'
#' @param state A game.
#' @param side `"axis"`, `"commonwealth"` or `NULL` for both.
#' @param tables Names of the tables wanted, or `NULL` for all.
#' @param earlier Sheets of the same game filled in before, or `NULL`.
#'
#' @returns A named list of tibbles.
#' @family game state
#' @export
#' @examples
#' game <- game_new(example_map(), turn = 40, logistics = TRUE, strict = FALSE) |>
#'   add_custom_unit("1 Bde HQ", "Commonwealth", "C2002", category = "headquarters",
#'     stacking = 2, trucks = c(2, 6, 1)) |>
#'   add_custom_unit("1 Bn", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth")) |>
#'   attach_unit("1 Bn", "1 Bde HQ") |>
#'   add_dump("C2002", "commonwealth", ammunition = 400, fuel = 2000, stores = 500) |>
#'   load_supplies("1 Bde HQ", fuel = 240)
#' sheets <- fill_log_sheets(game)
#' sheets$counters[, c("counter", "cpa", "close_assault_attack", "fuel", "fuel_need")]
#' sheets$truck_loads
#' # After a change in the game only the tables that it touches are redone
#' game <- add_dump(game, "C2005", "commonwealth", fuel = 100)
#' fill_log_sheets(game, earlier = sheets)$dumps
#' # Where each printed field is
#' log_sheet_fields[log_sheet_fields$form == "vehicle_repair", c("field", "filled_in")]
fill_log_sheets <- function(state, side = NULL, tables = NULL, earlier = NULL) {
  local_rulings(state)
  side <- side %||% c("axis", "commonwealth")
  side <- arg_match(side, c("axis", "commonwealth"), multiple = TRUE)
  tables <- tables %||% names(sheet_sources)
  wanted <- arg_match(tables, names(sheet_sources), multiple = TRUE)
  parts <- unique(unlist(map(sheet_sources[wanted], "reads")))
  seen <- vapply(c(rulings = "rulings", options = "options", set_names(parts)), \(part) hash(state[[part]]), "")
  keys <- map_chr(sheet_sources[wanted], \(source) hash(list(side, state$clock$turn, seen[c("rulings", "options", source$reads)])))
  kept <- attr(earlier, "read")
  same <- names(keys)[names(keys) %in% names(kept) & names(keys) %in% names(earlier) & keys == kept[names(keys)]]
  redo <- setdiff(wanted, same)
  makers <- unique(map_chr(sheet_sources[redo], "maker"))
  field <- if (any(c("field_sheets", "supply_sheets") %in% makers)) field_facts(state, side)
  made <- flatten_sheets(map(makers, \(maker) sheet_makers[[maker]](state, side, field)))
  now <- list(turn = state$clock$turn, stage = as.numeric(current_step(state)$stage))
  sheets <- c(unclass(earlier)[same], made[redo])[wanted] |>
    map(\(table) dated(table, now))
  attr(sheets, "read") <- keys
  sheets
}

dated <- function(table, now) {
  columns <- unclass(table)
  columns <- c(map(now, \(x) rep(x, nrow(table))), columns[setdiff(names(columns), names(now))])
  tibble::new_tibble(columns, nrow = nrow(table))
}

flatten_sheets <- function(sheets) do.call(c, c(list(list()), sheets))

field_reads <- c("units", "strength", "supplies", "marks", "weather", "map")

# The parts of a game that a table is read from, and the function that writes it.
sheet_sources <- list(
  counters = list(maker = "field_sheets", reads = field_reads),
  boxes = list(maker = "field_sheets", reads = field_reads),
  truck_loads = list(maker = "field_sheets", reads = field_reads),
  requisitions = list(maker = "field_sheets", reads = field_reads),
  truck_convoys = list(maker = "convoy_sheets", reads = c("units", "strength")),
  riders = list(maker = "convoy_sheets", reads = c("units", "strength")),
  vehicles = list(maker = "vehicle_sheets", reads = "vehicles"),
  naval_convoys = list(maker = "naval_sheets", reads = c("convoys", "pool", "supplies")),
  naval_replacements = list(maker = "naval_sheets", reads = c("convoys", "pool", "supplies")),
  prisoners = list(maker = "prisoner_sheets", reads = c("prisoners", "units", "strength", "marks")),
  guards = list(maker = "prisoner_sheets", reads = c("prisoners", "units", "strength", "marks")),
  squadrons = list(maker = "air_sheets", reads = c("planes", "units", "pilots")),
  planes = list(maker = "air_sheets", reads = c("planes", "units", "pilots")),
  air_missions = list(maker = "air_sheets", reads = c("planes", "units", "pilots")),
  dumps = list(maker = "dump_sheets", reads = c("supplies", "marks", "map")),
  supply_needs = list(maker = "supply_sheets", reads = c(field_reads, "planes", "prisoners")),
  supply_stocks = list(maker = "supply_sheets", reads = c(field_reads, "planes", "prisoners"))
)

# 19.12: the counter on the map stands for what is attached to it in its hex.
counter_rows <- function(units) {
  over <- match(units$attached_to, units$unit_id)
  over[units$hex[over] != units$hex] <- NA
  top <- seq_along(over)
  while (any(up <- !is.na(over[top]))) top[up] <- over[top[up]]
  top
}

sums_by <- function(table, group, n) vapply(table, \(x) sum_by(x, group, n), numeric(n)) |>
  matrix(nrow = n, ncol = length(table), dimnames = list(NULL, names(table)))

held_by_units <- function(state, units, kind) {
  rows <- state$supplies[state$supplies$kind == kind & state$supplies$holder %in% units$unit_id, ]
  sums_by(rows[supply_goods], match(rows$holder, units$unit_id), nrow(units))
}

field_facts <- function(state, side) {
  units <- state$units[state$units$active & state$units$side %in% side, ]
  n <- nrow(units)
  strength <- state$strength[state$strength$unit_id %in% units$unit_id & state$strength$toe > 0, ]
  row <- match(strength$unit_id, units$unit_id)
  toe <- sum_by(strength$toe, row, n)
  top <- counter_rows(units)
  counted <- !units$category %in% c("truck", "sgsu", "replacement")
  facts <- unit_facts(state)
  cpa <- facts$cpa[match(units$unit_id, facts$unit_id)]
  trucks <- as.matrix(units[truck_types])
  steps <- ceiling_safe(cpa / 5)
  rate <- coalesce(strength$fuel_rate, 0) * !unit_symbol(strength$unit_id) %in% c("mcinf", "mcrec")
  foot <- units$category %in% c("infantry", "engineer")
  weather <- if_else(on_map(units$hex), weather_over(state, units$hex), "normal")
  water <- map_dbl(unique(weather), \(kind) water_use(1, 0, kind, 0))[match(weather, unique(weather))]
  ration <- if_else(get_mark(state, units$unit_id, "half rations") > 0, stores_use(1, half_rations = TRUE), stores_use(1))
  eats <- case_when(units$category %in% c("truck", "sgsu") ~ 0, units$category == "engineer" ~ stores_use(kind = "engineer"),
                    units$headquarters ~ stores_use(kind = "headquarters"), .default = ration * toe)
  each <- sum_by(rate * strength$toe, row, n) + rowSums(trucks)
  need <- cbind(ammunition = ammunition_loads(state, units$unit_id), fuel = each * steps, stores = eats,
                water = (foot + rowSums(trucks) + if_else(foot, 0, toe)) * water, step = each * pmin(steps, 1),
                points = pmax(0, units$max_toe - toe) * counted)
  list(units = units, strength = strength, row = row, toe = toe, top = top, counted = counted, cpa = cpa, trucks = trucks, need = need,
       cargo = held_by_units(state, units, "cargo"), load = held_by_units(state, units, "load"))
}

field_sheets <- function(state, side, field) {
  loads <- load_table(state, field)
  counters <- counter_table(state, field)
  held <- counters[supply_goods]
  lacks <- map2(counters[paste0(supply_goods, "_need")], held, \(need, have) pmax(0, need - have)) |> set_names(supply_goods)
  empty <- loads[loads$cargo == "empty", ]
  spare <- map(set_names(truck_types, paste0("empty_", truck_types)), \(type) {
    of_type <- empty[empty$truck == type, ]
    coalesce(of_type$trucks[match(counters$unit_id, of_type$unit_id)], 0)
  })
  list(
    counters = select(counters, -"points_need"),
    boxes = box_table(state, field),
    truck_loads = loads,
    requisitions = bind_cols(counters[c("side", "unit_id", "counter")], as_tibble(spare), as_tibble(lacks), replacement_points = counters$points_need)
  )
}

counter_table <- function(state, field) {
  units <- field$units
  n <- nrow(units)
  points <- combat_points(state, field)
  total <- function(x) sums_by(as_tibble(x), field$top, n)
  need <- total(field$need)
  held <- total(field$cargo + field$load)
  shown <- which(field$top == seq_len(n) & field$counted)
  several <- tabulate(field$top, n) > 1
  cohesion <- units$cohesion
  cohesion[several & field$counted] <- map_dbl(units$unit_id[several & field$counted], \(id) unit_cohesion(state, id))
  tibble(
    side = units$side, unit_id = units$unit_id, counter = units$name, form = printed_form(units), hex = units$hex, nation = units$nation,
    assigned_to = units$assigned_to, basic_morale = units$basic_morale, morale = units$morale, cpa = field$cpa, cp_spent = units$cp_spent,
    cohesion = cohesion, breakdown_points = units$bp, as_tibble(points), as_tibble(held),
    ammunition_need = need[, "ammunition"], fuel_need = need[, "fuel"], fuel_step = need[, "step"], stores_need = need[, "stores"],
    water_need = need[, "water"], points_need = need[, "points"]
  )[shown, ]
}

# 4.52: armored and German divisions, infantry divisions, and all that is smaller.
printed_form <- function(units) {
  form <- rep("brigade", nrow(units))
  for (i in which(units$headquarters & units$stacking >= 5)) {
    kind <- chart_formation(units[i, ]) %|NA|% formation_key(units[i, ])$formation
    form[i] <- if (units$nation[i] == "German" || str_detect(kind, "(?i)armor|tank|panzer")) "armored_division" else "infantry_division"
  }
  form
}

# 11.3, 11.37, 15.17, 3.35: what all units of a counter can produce together.
combat_points <- function(state, field) {
  units <- field$units
  ratings <- c("anti_air", "barrage", "anti_armor", "close_assault_attack", "close_assault_defense")
  able <- able_strength(state, units$unit_id[units$category != "replacement"])
  at <- match(able$unit_id, units$unit_id)
  place <- paste(units$side, units$hex)[at]
  map(set_names(ratings), \(rating) {
    value <- coalesce(able[[rating]], 0) * able$toe
    paren <- able[[paste0(rating, "_paren")]] %in% TRUE
    alone <- rating %in% c("anti_armor", "close_assault_attack", "close_assault_defense") & !place %in% place[value > 0 & !paren]
    raw <- sum_by(value * (!paren | alone) * field$counted[at], field$top[at], nrow(units))
    if (rating == "anti_air") raw else actual_points(raw)
  })
}

box_table <- function(state, field) {
  units <- field$units
  shown <- units$unit_id[field$top]
  shown[!field$counted[field$top]] <- NA
  home <- match(units$assigned_to, units$unit_id)
  own <- field$top[home] == field$top
  away <- !is.na(home) & !own & !is.na(shown[home])
  # 4.52: a Commonwealth armored division keeps all its units together.
  division <- (units$headquarters & units$stacking >= 5 & !(units$nation == "Commonwealth" & printed_form(units) == "armored_division"))[field$top]
  section <- case_when(field$top == seq_along(field$top) ~ "counter", !own %in% TRUE ~ "augmentation",
                       division & units$attached_to %in% shown & !units$headquarters & units$stacking < 2 ~ "support", .default = "maneuver")
  present <- tibble(side = units$side, counter_id = shown, unit_id = units$unit_id, unit = units$name, section = section,
                    detached = FALSE, over = units$attached_to,
                    assigned_to = units$assigned_to, category = units$category, hex = units$hex, garrison = units$garrison, engineering = units$engineering,
                    no_water = units$no_water, no_stores = units$no_stores)[!is.na(shown), ]
  gone <- tibble(side = units$side, counter_id = shown[home], unit_id = units$unit_id, unit = units$name,
                 section = if_else(units$headquarters | units$stacking >= 2 | !division[home], "maneuver", "support"), detached = TRUE, over = NA_integer_,
                 assigned_to = units$assigned_to, category = units$category, hex = units$hex, garrison = units$garrison, engineering = units$engineering,
                 no_water = NA_real_, no_stores = NA_real_)[away, ]
  weapons_held <- field$strength[!names(field$strength) %in% "unit_id"]
  at <- split(seq_along(field$row), factor(field$row, levels = seq_len(nrow(units))))
  mine <- at[match(present$unit_id, units$unit_id)]
  mine[lengths(mine) == 0] <- list(NA_integer_)
  bind_rows(bind_cols(present[rep(seq_len(nrow(present)), lengths(mine)), ], weapons_held[as.integer(unlist(mine)), ]), gone) |>
    arrange(.data$side, .data$counter_id, .data$section != "counter", .data$detached)
}

# 53.11, 54.2: the trucks of a counter by what they carry.
load_table <- function(state, field) {
  units <- field$units
  n <- nrow(units)
  trucks <- field$trucks
  top <- field$top
  room <- map(set_names(c(supply_goods, "infantry")), \(cargo) map_dbl(truck_types, truck_load, cargo = cargo))
  fill <- function(amount, cargo) if_else(amount > 0, amount / drop(trucks %*% room[[cargo]]), 0)
  aboard <- units$category == "replacement" & units$attached_to %in% units$unit_id[units$category == "truck"]
  riding <- sum_by(field$toe[aboard], match(units$attached_to[aboard], units$unit_id), n)
  loads <- cbind(field$cargo[, supply_goods, drop = FALSE], infantry = riding)
  shares <- vapply(names(room), \(cargo) fill(loads[, cargo], cargo), numeric(n)) |> matrix(nrow = n, ncol = length(room))
  by_top <- function(x) sums_by(as_tibble(x), top, n)
  used <- map(set_names(seq_along(room), names(room)), \(i) by_top(trucks * shares[, i]))
  points <- map(set_names(seq_along(room), names(room)), \(i) by_top(sweep(trucks * shares[, i], 2, room[[i]], "*")))
  spare <- by_top(trucks * pmax(0, 1 - rowSums(shares)))
  lifted <- lifted_troops(state, field)
  guns <- cbind(light = 0 * lifted$guns, medium = pmin(lifted$guns, spare[, "medium"]), heavy = pmin(pmax(0, lifted$guns - spare[, "medium"]), spare[, "heavy"]))
  spare <- spare - guns
  seats <- drop(spare %*% room$infantry)
  men <- spare * if_else(seats > 0, pmin(1, lifted$men / seats), 0)
  used$infantry <- used$infantry + men
  points$infantry <- points$infantry + sweep(men, 2, room$infantry, "*")
  used <- c(used, list(guns = guns, empty = spare - men))
  points <- c(points, list(guns = guns, empty = guns * 0))
  imap(used, \(held, load) tibble(side = rep(units$side, 3), unit_id = rep(units$unit_id, 3), convoy = rep(units$category == "truck", 3),
                                   truck = rep(truck_types, each = n), cargo = load, trucks = as.vector(held), points = as.vector(points[[load]]))) |>
    list_rbind() |>
    filter(.data$trucks > 1e-9) |>
    arrange(.data$side, .data$unit_id, match(.data$truck, truck_types))
}

# 8.91 to 8.96: the men and guns on foot that the trucks of a counter carry.
lifted_troops <- function(state, field) {
  units <- unclass(state$units)[c("unit_id", "name", "nation", "side", "category", "id_code", "hex", "attached_to", truck_types, "active")]
  units <- spare_trucks(units, first_line_cargo(state))
  units$apart <- units$hex != units$hex[match(units$attached_to, units$unit_id)]
  strength <- unclass(state$strength)[c("unit_id", "class", "toe", "cpa")]
  bare <- units
  bare[truck_types] <- map(bare[truck_types], \(points) points * 0)
  rides <- units$unit_id[which(own_allowance(units, strength) > own_allowance(bare, strength) & units$category != "replacement")]
  own <- field$strength
  carried <- own$unit_id %in% rides & goes_on_foot(own$class, own$cpa)
  gun <- !own$unit_id %in% own$unit_id[carried & own$cpa != 0]
  at <- field$top[field$row]
  n <- nrow(field$units)
  list(guns = sum_by(own$toe[carried & gun], at[carried & gun], n), men = sum_by(own$toe[carried & !gun], at[carried & !gun], n))
}

convoy_sheets <- function(state, side, field) {
  units <- state$units[state$units$active & state$units$side %in% side, ]
  convoys <- units[units$category == "truck", ]
  aboard <- units[units$attached_to %in% convoys$unit_id, ]
  toe <- sum_by(state$strength$toe[state$strength$unit_id %in% aboard$unit_id],
                match(state$strength$unit_id[state$strength$unit_id %in% aboard$unit_id], aboard$unit_id), nrow(aboard))
  list(
    truck_convoys = select(convoys, "side", "unit_id", convoy = "name", "hex", "cp_spent", "light", "medium", "heavy"),
    riders = tibble(side = aboard$side, convoy_id = aboard$attached_to, unit_id = aboard$unit_id, unit = aboard$name, category = aboard$category, toe = toe)
  )
}

vehicle_sheets <- function(state, side, field) {
  lots <- mutate(state$vehicles, side = held_by(state$vehicles)) |>
    filter(.data$side %in% .env$side, .data$toe > 0) |>
    select("side", "hex", "model", "nation", "status", "toe")
  list(vehicles = lots)
}

naval_sheets <- function(state, side, field) {
  pool <- shipping_columns(state$pool) |>
    filter(!.data$arrived, !.data$lane %in% 0, .data$nation %in% c("German", "Italian", "trucks"), "axis" %in% .env$side) |>
    mutate(points = .data$points - .data$lost - .data$ashore) |>
    filter(.data$points > 0)
  sort <- if_else(pool$nation == "trucks", "trucks", if_else(str_detect(pool$item, "(?i)infantry"), "infantry", "other"))
  sailings <- distinct(pool, .data$nation, .data$arrives_turn)
  listed <- pmap(sailings, \(nation, arrives_turn) {
    lines <- replacement_limits(nation, arrives_turn - replacement_lead(nation))
    tibble(key = paste(nation, arrives_turn, lines$item), tons = lines$tons)
  }) |>
    list_rbind(ptype = tibble(key = character(), tons = numeric()))
  each <- coalesce(listed$tons[match(paste(pool$nation, pool$arrives_turn, pool$item), listed$key)], 0)
  goods <- tibble(side = rep("axis", nrow(pool)), arrives_turn = pool$arrives_turn, lane = pool$lane, nation = pool$nation, item = pool$item, kind = sort,
                  points = pool$points, tons = pool$points * each)
  carried <- summarise(goods, trucks = sum(.data$points[.data$kind == "trucks"]), infantry = sum(.data$points[.data$kind == "infantry"]),
                       other = sum(.data$points[.data$kind == "other"]), extra = sum(.data$tons), .by = c("arrives_turn", "lane"))
  booked <- filter(state$convoys, !.data$arrived, "axis" %in% .env$side) |>
    select(arrives_turn = "turn", "lane", arrives_stage = "stage", "tons", "ammunition", "fuel", "stores") |>
    arrange(.data$arrives_turn, .data$lane, .data$arrives_stage)
  # The points of a lane land with the first of its bookings.
  key <- paste(booked$arrives_turn, booked$lane)
  first <- match(key, paste(carried$arrives_turn, carried$lane))
  first[duplicated(key)] <- NA
  sailing <- bind_cols(booked, carried[first, c("trucks", "infantry", "other", "extra")]) |>
    bind_rows(carried[!paste(carried$arrives_turn, carried$lane) %in% key, ]) |>
    mutate(side = rep("axis", n()), .before = 1)
  ships <- state$supplies[state$supplies$kind == "ship" & state$supplies$side %in% side, ]
  course <- str_match(ships$hex, "^at sea from (.+) to (.+)$")
  coasters <- tibble(side = ships$side, ship = ships$holder, hex = if_else(is.na(course[, 1]), ships$hex, NA_character_), from = course[, 2], to = course[, 3],
                     tons = supply_tons(ships$ammunition, ships$fuel, ships$stores, ships$water), ships[supply_goods])
  blank <- tibble(side = character(), lane = numeric(), ship = character(), hex = character(), from = character(), to = character(), arrives_turn = numeric(),
                  arrives_stage = numeric(), tons = numeric(), ammunition = numeric(), fuel = numeric(), stores = numeric(), water = numeric(),
                  trucks = numeric(), infantry = numeric(), other = numeric())
  convoys <- bind_rows(blank, sailing, coasters) |>
    mutate(across(all_of(c("tons", supply_goods, "trucks", "infantry", "other")), \(x) coalesce(x, 0)), tons = .data$tons + coalesce(.data$extra, 0)) |>
    select(-"extra")
  list(naval_convoys = convoys, naval_replacements = goods)
}

prisoner_sheets <- function(state, side, field) {
  held <- filter(state$prisoners, .data$side %in% .env$side, .data$points > 0)
  sites <- camps(held)
  at <- match(paste(held$hex, held$side), paste(sites$hex, sites$side))
  watch <- filter(state$units, .data$active, .data$side %in% .env$side, str_starts(.data$name, "Guards "))
  origin <- get_mark(state, watch$unit_id, "guards of", missing = NA)
  watch <- tibble(side = watch$side, hex = watch$hex, unit_id = watch$unit_id, marker = watch$name,
                  points = map_dbl(watch$unit_id, \(id) sum(strength_in(state, id)$toe)), cp_spent = watch$cp_spent, origin_id = as.integer(origin),
                  origin = state$units$name[match(origin, state$units$unit_id)])
  # Guards that are a number beside the prisoners and no unit.
  loose <- sites[sites$guards > 0 & !paste(sites$hex, sites$side) %in% paste(watch$hex, watch$side), ]
  list(
    prisoners = tibble(side = held$side, hex = held$hex, nation = held$nation, points = held$points,
                       camp = sites$points[at] > prisoner_limits()$camp_over & get_mark(state, held$hex, "prisoners marched") == 0,
                       cp_spent = get_mark(state, held$hex, "prisoners cp")),
    guards = bind_rows(watch, tibble(side = loose$side, hex = loose$hex, points = loose$guards))
  )
}

air_sheets <- function(state, side, field) {
  flights <- filter(state$planes, .data$side %in% .env$side, .data$count > 0)
  crews <- filter(state$units, .data$active, .data$category == "sgsu", .data$side %in% .env$side)
  line <- rep(seq_len(nrow(flights)), flights$count)
  within <- sequence(flights$count)
  type <- paste(flights$side, flights$base, flights$squadron, flights$plane, sep = "\r")[line]
  planes <- tibble(side = flights$side[line], base = flights$base[line], squadron = flights$squadron[line], plane = flights$plane[line],
                   id = as.integer(stats::ave(seq_along(line), type, FUN = seq_along)), pilot = NA_integer_, pilot_rating = NA_real_,
                   fuelled = within <= flights$fuelled[line], ready = within <= flights$refitted[line], armed = within <= flights$armed[line],
                   mission = flights$mission[line], target = flights$target[line])
  based <- summarise(flights, planes = sum(.data$count), .by = c("side", "squadron", "base", "plane"))
  idle <- crews[!paste(crews$name, crews$hex) %in% paste(based$squadron, based$base), ]
  squadrons <- bind_rows(based, tibble(side = idle$side, squadron = idle$name, base = idle$hex, plane = NA_character_, planes = rep(0, nrow(idle)))) |>
    mutate(sgsu_id = crews$unit_id[match(paste(.data$squadron, .data$base), paste(crews$name, crews$hex))])
  list(
    squadrons = squadrons, planes = seat_pilots(state, planes),
    air_missions = filter(flights, !is.na(.data$mission)) |>
      summarise(planes = sum(.data$count), .by = c("side", "target", "mission", "base", "squadron", "plane"))
  )
}

# 35.24, 40.11: a rated pilot sits in the first fighter of his squadron that is where he is.
seat_pilots <- function(state, planes) {
  pilots <- pilot_roster(state)
  pilots <- pilots[pilots$alive & !pilots$down & pilots$squadron %in% planes$squadron, ]
  if (nrow(pilots) == 0) return(planes)
  kinds <- unique(planes$plane)
  fighters <- kinds[map_lgl(kinds, \(kind) plane_spec(kind, 1)$class %in% c("fighter", "fighter-bomber"))]
  seats <- which(planes$plane %in% fighters)
  key <- paste(planes$squadron, planes$target)[seats]
  wish <- paste(pilots$squadron, pilots$flying)
  turn <- function(x) stats::ave(seq_along(x), x, FUN = seq_along)
  at <- match(paste(wish, turn(wish)), paste(key, turn(key)))
  planes$pilot[seats[at[!is.na(at)]]] <- pilots$id[!is.na(at)]
  planes$pilot_rating[seats[at[!is.na(at)]]] <- pilots$rating[!is.na(at)]
  planes
}

dump_sheets <- function(state, side, field) {
  dumps <- state$supplies[state$supplies$side %in% side & state$supplies$kind %in% c("dump", "dummy", supply_kinds), ]
  built <- !on_map(dumps$hex) | place_of(state, dumps$hex) %in% "major city" | get_mark(state, dumps$hex, "dump built") > 0
  dumps <- tibble(side = dumps$side, hex = dumps$hex, kind = dumps$kind, supply_unit = dumps$holder, built = built | dumps$kind != "dump", dumps[supply_goods])
  list(dumps = dumps[dumps$kind != "dump" | dumps$built | rowSums(dumps[supply_goods]) > 0, ])
}

supply_sheets <- function(state, side, field) {
  units <- field$units
  convoy <- units$category == "truck"
  sides <- match(units$side, side)
  total <- function(x, rows = rep(TRUE, length(x))) sum_by(x[rows], sides[rows], length(side))
  crews <- total(as.numeric(units$category == "sgsu"))
  planes <- filter(state$planes, .data$side %in% .env$side, .data$count > 0, on_map(.data$base))
  kinds <- distinct(planes, .data$plane, .data$configuration)
  specs <- map(seq_len(nrow(kinds)), \(i) plane_spec(kinds$plane[i], kinds$configuration[i])[1, ])
  each <- match(paste(planes$plane, planes$configuration), paste(kinds$plane, kinds$configuration))
  number <- function(column) map_dbl(specs, \(spec) coalesce(as.numeric(spec[[column]]), 0))[each]
  bombs <- number("bombload") > 0 | number("torpedo") > 0
  bill <- maintenance_supplies(planes$count, number("fuel"), if_else(bombs, planes$count, 0), tacair = FALSE)
  rounds <- maintenance_supplies(0, 0, 0)$ammunition
  in_air <- function(x) sum_by(x, match(planes$side, side), length(side))
  watch <- camps(state$prisoners) |> filter(.data$side %in% .env$side)
  needs <- tibble(
    side = side, stores = total(field$need[, "stores"]) + sum_by(stores_use(watch$guards, "guard"), match(watch$side, side), length(side)) + crews * sgsu_upkeep(TRUE)$stores,
    convoy_trucks = total(rowSums(field$trucks), convoy), air_fuel = in_air(bill$fuel) + crews * sgsu_upkeep()$fuel,
    combat_fuel = total(field$need[, "fuel"], !convoy & field$counted), combat_fuel_step = total(field$need[, "step"], !convoy & field$counted),
    combat_ammunition = total(field$need[, "ammunition"]), air_ammunition = in_air(bill$ammunition + rounds * !bombs)
  )
  dumps <- dump_sheets(state, side)$dumps
  lying <- bind_rows(
    mutate(dumps[c("side", supply_goods)], place = "dumps"),
    mutate(as_tibble(field$cargo), side = units$side, place = if_else(.env$convoy, "truck convoys", "first line trucks")),
    mutate(as_tibble(field$load), side = units$side, place = "units")
  )
  list(supply_needs = needs, supply_stocks = summarise(lying, across(all_of(supply_goods), sum), .by = c("side", "place")))
}

sheet_makers <- list(field_sheets = field_sheets, convoy_sheets = convoy_sheets, vehicle_sheets = vehicle_sheets, naval_sheets = naval_sheets,
                     prisoner_sheets = prisoner_sheets, air_sheets = air_sheets, dump_sheets = dump_sheets, supply_sheets = supply_sheets)
