step_plan <- tribble(
  ~step, ~who, ~action,
  "air planning", "commonwealth", "withdraw_squadron",

  "air planning", "commonwealth", "send_malta_flak",
  "air planning", "commonwealth", "rebuild_air_facility",
  "air planning", "both", "designate_strategic",
  "air planning", "axis", "malta_raid",
  "air planning", "commonwealth", "fly_over_malta",
  "malta raid", "axis", "cancel_malta_raid",
  "malta raid", "axis", "fly_mission",
  "malta raid", "both", "fight_planes",
  "malta raid", "both", "fire_flak",
  "malta raid", "axis", "drop_bombs",
  "convoy schedule", "axis", "roll_bizerta",
  "convoy schedule", "axis", "plan_replacements",
  "convoy schedule", "axis", "roll_convoy_tonnage",
  "convoy schedule", "axis", "plan_convoy",
  "convoy schedule", "axis", "plan_chariot_raid",
  "convoy schedule", "both", "plan_supply_units",
  "convoy schedule", "axis", "plan_abstract_convoy",
  "convoy schedule", "commonwealth", "plan_commonwealth",
  "convoy schedule", "commonwealth", "roll_production",
  "convoy schedule", "both", "set_half_rations",
  "convoy resolution", "axis", "rail_supplies",
  "convoy resolution", "axis", "rail_move",
  "convoy resolution", "commonwealth", "search_lanes",
  "convoy resolution", "commonwealth", "reconnoitre_lane",
  "convoy resolution", "axis", "guard_lanes",
  "convoy resolution", "commonwealth", "bomb_lanes",
  "convoy resolution", "both", "fight_planes",
  "convoy resolution", "axis", "fire_flak",
  "convoy resolution", "commonwealth", "bomb_convoy",
  "convoy resolution", "commonwealth", "attack_abstract_convoy",
  "declaration", "both", "choose_player_a",
  "water", "both", "draw_from_well",
  "reorganization", "both", "detach_unit",
  "reorganization", "both", "attach_unit",
  "reorganization", "both", "absorb_replacements",
  "reorganization", "both", "assign_unit",
  "reorganization", "both", "augment_anti_tank",
  "reorganization", "both", "detach_together",
  "reorganization", "both", "return_guards",
  "reorganization", "commonwealth", "move_on_malta",
  "reorganization", "both", "fly_supply_unit",
  "reorganization", "axis", "form_battle_group",
  "reorganization", "both", "split_trucks",
  "reorganization", "both", "reassign_planes",
  "reorganization", "both", "assign_pilot",
  "reorganization", "both", "form_guards",
  "reorganization", "both", "form_raiders",
  "reorganization", "both", "upgrade_recce_unit",
  "reorganization", "commonwealth", "upgrade_infantry_unit",
  "reorganization", "both", "rebuild_headquarters",
  "reorganization", "commonwealth", "withdraw_unit",
  "reorganization", "commonwealth", "return_unit",
  "reorganization", "both", "motorize_supply_unit",
  "reorganization", "both", "rearrange_supply",
  "construction", "both", "start_project",
  "construction", "both", "begin_construction",
  "construction", "both", "build_dump",
  "construction", "both", "block_port",
  "construction", "both", "clear_port",
  "construction", "both", "sweep_mines",
  "construction", "both", "place_dummy_tanks",
  "construction", "both", "stop_construction",
  "training", "commonwealth", "train_units",
  "training", "commonwealth", "train_replacements",
  "supply distribution", "both", "load_supplies",
  "supply distribution", "both", "issue_ammunition",
  "supply distribution", "both", "fill_tanks",
  "tactical shipping", "commonwealth", "ship_supplies",
  "arrival", "commonwealth", "receive_supply_units",
  "arrival", "both", "add_sgsu",
  "arrival", "axis", "plan_replacements",
  "arrival", "commonwealth", "plan_commonwealth",
  "arrival", "commonwealth", "roll_production",
  "arrival", "commonwealth", "release_from_base",
  "arrival", "commonwealth", "return_squadron",
  "arrival", "commonwealth", "ship_supply_unit",
  "fleet", "commonwealth", "sail",
  "fleet", "commonwealth", "repair_ship",
  "fleet", "axis", "raid_alexandria",
  "fleet", "axis", "chariot_attack",
  "air assignment", "both", "transfer_planes",
  "air assignment", "both", "fly_mission",
  "air assignment", "both", "assign_scramble",
  "air assignment", "both", "scramble_planes",
  "air assignment", "both", "intercept_mission",
  "air combat", "both", "search_at_night",
  "air combat", "both", "jettison",
  "air combat", "both", "abort_mission",
  "air combat", "both", "fight_planes",
  "air combat", "both", "decline_air_combat",
  "flak", "both", "fire_flak",
  "air missions", "both", "drop_bombs",
  "air missions", "both", "strafe_target",
  "air missions", "both", "reconnoitre_hex",
  "air missions", "both", "lay_mines",
  "air missions", "both", "deliver_by_air",
  "air missions", "axis", "chariot_attack",
  "air maintenance", "engine", "return_planes",
  "air maintenance", "both", "land_elsewhere",
  "air maintenance", "both", "recover_planes",
  "air maintenance", "both", "ready_planes",
  "strategic maintenance", "engine", "return_planes",
  "strategic maintenance", "both", "recover_planes",
  "strategic maintenance", "both", "ready_planes",
  "reserve", "phasing", "set_reserve",
  "movement", "phasing", "fill_tanks",
  "movement", "phasing", "move_to_map",
  "movement", "phasing", "move_unit",
  "movement", "phasing", "unstack",
  "movement", "other", "react",
  "movement", "other", "react_supply_unit",
  "movement", "phasing", "off_map_move",
  "movement", "phasing", "supply_raider",
  "movement", "phasing", "move_raider",
  "movement", "phasing", "raid_hex",
  "movement", "phasing", "sas_raid",
  "movement", "phasing", "spot_raider",
  "movement", "phasing", "land_commandos",
  "movement", "phasing", "reembark_commandos",
  "movement", "phasing", "raid_on_rommel",
  "movement", "phasing", "tow_captured",
  "movement", "phasing", "move_prisoners_free",
  "movement", "phasing", "demolish_dump",
  "movement", "phasing", "siphon_fuel",
  "movement", "phasing", "treat_water",
  "movement", "phasing", "draw_first",
  "movement", "phasing", "claim_destroyed_tanks",
  "movement", "phasing", "recover_vehicles",
  "movement", "phasing", "overrun_sgsu",
  "movement", "phasing", "destroy_supply_units",
  "movement", "other", "emergency_flight_from",
  "movement", "phasing", "move_supply_unit",
  "position", "both", "set_position",
  "barrage", "both", "fire_barrage",
  "barrage", "both", "barrage_facility",
  "barrage", "both", "fire_at_ships",
  "barrage", "both", "bombard_from_sea",
  "retreat", "other", "retreat_before_assault",
  "retreat", "other", "leave_vehicles",
  "assignment", "both", "withhold_units",
  "anti-armor", "both", "fire_anti_armor",
  "assault", "phasing", "close_assault",
  "assault", "both", "move_prisoners_free",
  "release", "phasing", "release_reserve",
  "release", "phasing", "repeat_movement",
  "truck convoy", "phasing", "move_to_map",
  "truck convoy", "phasing", "move_sgsu",
  "truck convoy", "phasing", "haul_supplies",
  "truck convoy", "phasing", "sail_coastal",
  "truck convoy", "phasing", "buy_rolling_stock",
  "truck convoy", "phasing", "rail_supplies",
  "truck convoy", "phasing", "rail_move",
  "truck convoy", "phasing", "ship_supply_unit",
  "truck convoy", "phasing", "move_by_sea",
  "truck convoy", "phasing", "march_points",
  "truck convoy", "phasing", "march_prisoners",
  "truck convoy", "phasing", "move_escapees",
  "truck convoy", "phasing", "move_supply_unit",
  "truck convoy", "other", "intercept_convoy",
  "rail", "commonwealth", "close_railway",
  "rail", "phasing", "rail_supplies",
  "rail", "phasing", "rail_move",
  "rail", "phasing", "rail_supply_units",
  "towing", "phasing", "tow_vehicles",
  "towing", "phasing", "squadron_tow",
  "maintenance", "phasing", "repair_hex",
  "maintenance", "phasing", "repair_vehicles",
  "patrol", "both", "send_patrol"
)

combat_actions <- c("fire_barrage", "barrage_facility", "bombard_from_sea", "fire_anti_armor", "close_assault")

repeated_actions <- c("move_unit", "unstack", "react", "off_map_move", "move_raider", "raid_hex", "move_supply_unit", "set_position", "fire_barrage", "barrage_facility",
                      "bombard_from_sea", "retreat_before_assault", "withhold_units", "fire_anti_armor", "close_assault", "release_reserve", "send_patrol", "fly_mission",
                      "scramble_planes", "sail", "sail_coastal", "tow_vehicles", "rail_supplies", "build_dump", "attach_unit", "assign_unit", "begin_construction",
                      "drop_bombs", "strafe_target", "fight_planes", "detach_unit", "start_project")

order_of <- function(action, ...) list(action = action, arguments = list(...))

pick_some <- function(x, n = 1) x[sample.int(length(x), min(n, length(x)))]

pick_row <- function(x) x[sample.int(nrow(x), min(1, nrow(x))), ]

active_units <- function(state, side) pick_rows(state$units, which(state$units$active & state$units$side == side))

free_units <- function(state, side) {
  filter(active_units(state, side), on_map(.data$hex), has_counter(.env$state, .data$unit_id), !.data$pinned, .data$cohesion > -26)
}

fighting_units <- function(state, side) {
  filter(combat_units(state, side), on_map(.data$hex), has_counter(.env$state, .data$unit_id), !.data$pinned, .data$cohesion > -26)
}

contacts <- function(state, units, side) {
  foes <- unique(active_units(state, other_side(side))$hex)
  foes <- foes[on_map(foes)]
  hexes <- unique(units$hex)
  near <- map(hexes, \(hex) intersect(hex_neighbours(hex), foes))
  tibble(hex = rep(hexes, lengths(near)), foe_hex = as.character(unlist(near))) |>
    inner_join(select(units, "unit_id", "hex", "category"), by = "hex", relationship = "many-to-many")
}

axis_train <- function(state) {
  capacity <- rail_capacity("axis", get_mark(state, "axis", "rolling stock"), length(axis_rails(state)))
  rails <- axis_rails(state)
  held <- filter(dumps_of(state, "axis"), .data$hex %in% rails)
  if (capacity == 0 || nrow(held) == 0) return(list())
  from <- held[which.max(held$fuel + held$stores), ]
  to <- setdiff(held$hex[get_mark(state, held$hex, "dump built") > 0], from$hex)
  if (length(to) == 0) return(list())
  to <- to[which.max(hex_xy(to)$x)]
  tons <- c(fuel = 0.125, stores = 1)
  kind <- names(tons)[which.max(c(from$fuel, from$stores) * tons)]
  amount <- floor(min(from[[kind]] / 2, capacity / tons[[kind]], room_in_dump(state, to, "axis")[[kind]]))
  if (amount < 1) return(list())
  list(order_of("rail_supplies", from$hex, to, kind, amount, side = "axis"))
}

ready_squadrons <- function(state, side) {
  planes <- state$planes[state$planes$side == side & is.na(state$planes$mission) & state$planes$count > 0 & !table_squadron(state$planes$squadron), ]
  mending <- get_mark(state, planes$squadron, paste("repaired", state$clock$turn))
  usable <- get_mark(state, planes$squadron, "usable from") <= state$clock$turn
  planes$ready <- pmin(planes$fuelled, planes$refitted, planes$count - mending) - get_mark(state, paste(planes$squadron, planes$plane), "scramble assigned")
  planes$role <- get_mark(state, planes$squadron, "role")
  planes[usable & planes$ready > 0, ]
}

busy_planes <- function(state) state$planes[!is.na(state$planes$mission) & state$planes$mission != "aborted" & state$planes$count > 0, ]

# F114 B: the flak of a hex divided over the target groups by their planes, in whole strength points
divided_flak <- function(state, hex, side) {
  aims <- flak_targets(state, hex, side)
  kinds <- sort(unique(aims$key))
  if (length(kinds) < 2) return(order_of("fire_flak", hex, side))
  planes <- map_dbl(kinds, \(kind) sum(state$planes$count[aims$row[aims$key == kind]]))
  low <- aims$group[match(kinds, aims$key)] == "low"
  crews <- filter(state$units, .data$active, .data$hex == .env$hex, .data$side == .env$side, .data$category != "replacement")
  guns <- flak_guns_left(state, crews)
  place <- facility_at(state, hex)
  pool <- c(rep(1, ships_flak(state, hex, side) + get_mark(state, hex, "flak points")), rep(guns$anti_air[!guns$low_only], floor_safe(guns$toe[!guns$low_only])))
  points <- numeric(length(kinds))
  for (i in seq_along(kinds)) {
    sums <- c(0, cumsum(pool))
    taken <- if (i == length(kinds)) length(pool) else which.min(abs(sums - sum(pool) * planes[i] / sum(planes[i:length(kinds)]))) - 1
    points[i] <- sums[taken + 1]
    pool <- pool[seq_along(pool) > taken]
  }
  first <- match(TRUE, low)
  if (!is.na(first)) points[first] <- points[first] + flak_points(guns[guns$low_only, ], if (is.null(place)) NA else place$kind, TRUE)
  order_of("fire_flak", hex, side, groups = str_squish(kinds), allocation = points)
}

# 45.14: flights over which no enemy patrol waits
cleared <- function(state, planes) {
  open <- map2_lgl(planes$target, planes$side, \(hex, side) get_mark(state, hex, "air combat") > 0 || length(fighter_rows(state, hex, other_side(side))) == 0)
  planes[open, ]
}

capable <- function(planes, mission) {
  if (nrow(planes) == 0) return(planes)
  kinds <- unique(planes$plane)
  able <- lengths(map(kinds, loads_for, mission)) > 0
  planes[planes$plane %in% kinds[able] & (planes$armed > 0 | !mission %in% c("bomb", "strafe", "strafe and bomb", "mine")), ]
}

loads_for <- function(plane, mission) keep(plane_spec(plane)$configuration, \(load) mission_capable(plane, mission, load))

sortie <- function(state, side, mission, hexes, aim = NULL, planes = ready_squadrons(state, side), role = 1) {
  planes <- pick_row(capable(planes[planes$role %in% c(0, role), ], mission))
  if (nrow(planes) == 0 || length(hexes) == 0) return(list())
  load <- pick_some(loads_for(planes$plane, mission))
  range <- plane_spec(planes$plane, load)$range
  hexes <- pick_some(hexes, 6)
  far <- map_dbl(hexes, \(hex) if (str_starts(hex, "lane ")) coalesce(base_to_lane(planes$base, as.numeric(str_extract(hex, "\\d+"))), 0) else flight_distance(planes$base, hex))
  hexes <- hexes[far <= range]
  if (length(hexes) == 0) return(list())
  limit <- squadron_capacity(planes$nation, state$clock$turn)[["ready"]]
  # 41.12, 40.52: the kind of target is named with the mission
  if (is.null(aim) && mission %in% c("bomb", "strafe", "strafe and bomb") && !str_starts(hexes[1], "lane ")) {
    seen <- if (mission == "strafe") strafe_aims(state, side, hexes[1], planes$plane, load) else bomb_aims(state, side, hexes[1])
    if (length(seen) == 0) return(list())
    aim <- pick_some(seen)
  }
  list(order_of("fly_mission", planes$squadron, hexes[1], mission, count = min(planes$ready, limit), configuration = load, aim = aim))
}

# F129: whether the arrivals of replacement points are planned in this step; the simulated player does it once a game-turn
plans_now <- function(state) {
  now <- current_step(state)
  now$key == planning_step(state) && (now$key != "arrival" || state$clock$stage == 1)
}

bomb_aims <- function(state, side, hex) {
  foes <- filter(active_units(state, other_side(side)), .data$hex == .env$hex)
  dump <- hex %in% dumps_of(state, other_side(side))$hex
  field <- hex %in% state$works$hex[state$works$kind %in% air_facilities & state$works$level > 0]
  c(if (nrow(foes) > 0) "units", if (dump) "dump", if (field) "air facility", if (any(foes$category == "truck")) "trucks")
}

strafe_aims <- function(state, side, hex, plane, configuration) {
  foes <- filter(active_units(state, other_side(side)), .data$hex == .env$hex)
  parked <- any(state$planes$base == hex & is.na(state$planes$mission) & state$planes$side != side & state$planes$count > 0)
  hunter <- plane == "Hurricane Mk. IID" && configuration == 2
  c(if (any(foes$category == "infantry")) "infantry", if (hunter && any(foes$category == "tank")) "armor", if (any(foes$category == "truck")) "convoy",
    if (hex %in% dumps_of(state, other_side(side))$hex) "dump", if (parked) "planes")
}

aim_of <- function(state, squadron, hex) {
  str_remove(filter(state$marks, .data$subject == flight_key(.env$squadron, .env$hex), str_starts(.data$mark, "aim "))$mark, "^aim ")
}

lane_fighters <- function(state, side) {
  planes <- ready_squadrons(state, side)
  planes[map_lgl(base_region(planes$base), \(based) convoy_cap_ok(side, based)), ]
}

one_each <- function(orders) orders[!duplicated(map_chr(orders, \(order) as.character(order$arguments[[1]])))]

way_to <- function(state, id, goals = NULL, budget = 4, reach = legal_moves(state, id, points)) {
  me <- unit_of(state, id)
  side <- me$side
  cpa <- unit_cpa(state, id)
  points <- min(budget, cpa - me$cp_spent)
  if (points <= 0 || !on_map(me$hex) || !can_run(state, id, points) || any(held_in_base(state, with_attached(state, id)))) return(NULL)
  foes <- unique(active_units(state, other_side(side))$hex)
  zones <- controlled_hexes(state, other_side(side))
  hostile <- setdiff(zones, unique(combat_units(state, side)$hex))
  timid <- me$category %in% non_combat
  reach <- filter(reach, .data$hex != me$hex, !.data$hex %in% c(foes, if (timid) zones))
  west <- hex_xy("A2109")$x
  if (side == "commonwealth") reach <- reach[hex_xy(reach$hex)$x >= west, ]
  if (nrow(reach) == 0) return(NULL)
  goals <- goals[on_map(goals)]
  far <- if (length(goals) > 0) map_dbl(reach$hex, \(hex) min(hex_distance(hex, goals)))
  target <- if (length(goals) > 0) reach$hex[order(far, reach$cp)][1] else pick_some(reach$hex)
  if (length(goals) > 0 && min(far) >= min(hex_distance(me$hex, goals))) return(NULL)
  mover <- step_movers(state, id)
  mines <- minefields_for(state, side)
  shut <- if (timid) c(foes, hostile) else foes
  # 9.33: where the road is full and the terrain beside it closed, the unit takes another way.
  for (try in 1:5) {
    path <- cheapest_path(state$map, me$hex, target, points, shut, hostile, mover, state$weather, mines, cpa = cpa)
    if (is.null(path) || length(path) < 2) return(NULL)
    aside <- if (mover[1] == "foot") character() else crowded_roads(state, id, path[-1])
    if (length(aside) == 0) break
    around <- path_cost(state$map, path, mover, state$weather, mines, cpa = cpa, off_road = aside)
    if (all(around$allowed) && sum(around$cp) <= points) break
    stuck <- if (all(around$allowed)) aside else path[-1][!around$allowed]
    if (try == 5 || target %in% stuck) return(NULL)
    shut <- c(shut, stuck)
  }
  if (me$hex %in% zones && path[2] %in% hostile) return(NULL)
  if (side == "commonwealth" && any(hex_xy(path)$x < west)) return(NULL)
  weight <- stack_points(state, me$hex, units = with_attached(state, id))
  if (!stack_ok(state, target, weight)) return(NULL)
  list(path = path, off_road = aside)
}

movers <- function(state, side) {
  filter(free_units(state, side), .data$hex %in% state$map$hexes$hex, !.data$air_pinned, .data$reserve == 0, !.data$halted, !.data$moved_now,
         !.data$category %in% c("truck", "sgsu", "replacement", "raider"))
}

in_supply <- function(state, id, ammunition = 0, fuel = 0) {
  me <- unit_of(state, id)
  near <- which(state$supplies$side == me$side & state$supplies$kind == "supply unit")
  near <- near[state$supplies$hex[near] == me$hex | on_map(state$supplies$hex[near]) & on_map(me$hex)]
  near <- near[hex_distance(rep(me$hex, length(near)), state$supplies$hex[near]) <= 2 * supply_range(unit_cpa(state, id))]
  ids <- with_attached(state, id)
  ammunition <- ammunition - sum(get_mark(state, ids, "starting ammunition"))
  fuel <- fuel - sum(get_mark(state, ids, "starting fuel"))
  enough <- \(rows) sum(state$supplies$ammunition[rows]) >= ammunition && sum(state$supplies$fuel[rows]) >= fuel
  on_own_supplies(state, id) || ammunition <= 0 && fuel <= 0 || enough(near) && enough(unit_sources(state, me))
}

abstract_need <- function(state, id, action = "barrage", phasing = TRUE) {
  counters <- sum(map_lgl(with_attached(state, id), \(one) sum(strength_in(state, one)$toe) > 0))
  abstract_ammunition(action, phasing, max(1, counters))
}

with_ammunition <- function(state, units, action = "barrage") {
  if (!state$options$logistics && !abstract_supply_on(state)) return(units)
  if (!state$options$logistics) {
    if (action == "anti-armor" || nrow(units) == 0) return(units)
    phasing <- phasing_side(state) %in% units$side[1]
    return(units[map_lgl(units$unit_id, \(id) in_supply(state, id, abstract_need(state, id, action, phasing))), ])
  }
  if (nrow(units) == 0) return(units)
  held <- map2_dbl(units$unit_id, units$hex, \(id, hex) sum(state$supplies$ammunition[usable_supplies(state, hex, units$side[1], id)]))
  units[held >= pmax(1, ammunition_loads(state, units$unit_id)) | on_own_supplies(state, units$unit_id), ]
}

can_run <- function(state, id, points) {
  me <- unit_of(state, id)
  if (!state$options$logistics) {
    if (!abstract_supply_on(state) || points <= 0) return(TRUE)
    ids <- carried_with(state, id)
    rows <- state$units[match(ids, state$units$unit_id), ]
    times <- max(1, ceiling_safe((me$cp_spent + points) / unit_cpa(state, id))) - get_mark(state, id, "abstract fuel")
    return(in_supply(state, id, fuel = max(0, times) * sum(abstract_unit_fuel(rows$category, rows$stacking, rows$light + rows$medium + rows$heavy, rows$name))))
  }
  all(map_lgl(carried_with(state, id), \(each) {
    row <- match(each, state$units$unit_id)
    cost <- \(cp) fuel_use(fuelled_strength(state, each), cp, state$units$light[row] + state$units$medium[row] + state$units$heavy[row])
    moved <- state$units$cp_moved[row]
    needed <- cost(moved + points) - cost(moved)
    # 49.18: a convoy burns the fuel it carries.
    aboard <- if (me$category == "truck") cargo_of(state, each)[["fuel"]] else 0
    aboard >= needed || sum(state$supplies$fuel[usable_supplies(state, me$hex, me$side, each)]) >= needed
  }))
}

dumps_of <- function(state, side) {
  state$supplies[state$supplies$side == side & state$supplies$kind == "dump" & is.na(state$supplies$holder), ]
}

rich_dumps <- function(state, side) {
  dumps <- dumps_of(state, side)
  rich <- dumps$hex[dumps$ammunition >= 100 | dumps$stores >= 100]
  setdiff(rich, needy_hexes(state, side))
}

needy_hexes <- function(state, side) {
  units <- combat_units(state, side)
  units <- units[on_map(units$hex), ]
  hexes <- unique(units$hex)
  short <- map_lgl(hexes, \(hex) {
    held <- usable_stock(state, hex, side)
    here <- units$unit_id[units$hex == hex]
    # 54.13: a hex without a dump takes no fuel and 50 points of ammunition and stores, and is not short of more.
    top <- dump_capacity(dump_place(state, hex, side))
    held$stores < min(20, top$stores) || held$ammunition < min(sum(ammunition_loads(state, here)), top$ammunition) ||
      held$fuel < min(sum(map_dbl(here, \(id) fuel_load(state, id))) / 2, top$fuel)
  })
  setdiff(hexes[short], supplied_by_convoy(state, side))
}

supplied_by_convoy <- function(state, side) {
  trucks <- convoy_units(state, side)
  loaded <- map_lgl(trucks$unit_id, \(id) laden(state, id))
  trucks$hex[loaded & trucks$cp_spent > 0]
}

# 22.11, 22.5: a repair is a choice, and repaired tanks and recce become replacement points that need room (9.31).
repairs_fit <- function(state, hex, vehicles) {
  points <- sum(vehicles$toe[!str_detect(vehicles$model, " truck$")])
  points == 0 || points <= points_room(state, hex)
}

# A convoy is laden when it has ammunition, or stores beyond one point for each of its trucks.
laden <- function(state, id) {
  load <- cargo_of(state, id)
  load[["ammunition"]] >= 1 || load[["stores"]] > sum(trucks_of(state, id))
}

haul_orders <- function(state, me, open, rich, needy) {
  side <- me$side
  load <- cargo_of(state, me$unit_id)
  full <- laden(state, me$unit_id)
  unload <- function(hex) {
    free <- room_in_dump(state, hex, side)
    own <- me$light + me$medium + me$heavy
    spare <- c(0, own * ceiling_safe(unit_cpa(state, me$unit_id) / 5), 0, own)
    brought <- pmin(floor(pmax(0, c(load[["ammunition"]], load[["fuel"]], load[["stores"]], load[["water"]]) - spare)), free)
    if (sum(brought) == 0) return(list())
    list(order_of("load_supplies", me$unit_id, ammunition = brought[1], fuel = brought[2], stores = brought[3], water = brought[4], unload = TRUE))
  }
  if (full && me$hex %in% needy) {
    here <- unload(me$hex)
    if (length(here) > 0) return(here)
    open <- setdiff(open, me$hex)
  }
  # 8.85: the way to the supplies in Tripoli leaves the map from A2802.
  if (!full && side == "axis" && "Tripoli" %in% rich) {
    if (me$hex == "A2802") return(list(order_of("off_map_move", me$unit_id, "Tripoli")))
    rich <- c(rich, "A2802")
  }
  points <- detect(c(unit_cpa(state, me$unit_id) - 5, 15, 5), \(cp) can_run(state, me$unit_id, cp)) %||% 1
  way <- way_to(state, me$unit_id, if (full) open else rich, points)
  if (is.null(way)) return(list())
  c(list(order_of("move_unit", me$unit_id, way$path, off_road = way$off_road)), if (full && tail(way$path, 1) %in% needy) unload(tail(way$path, 1)))
}

room_in_dump <- function(state, hex, side) {
  room <- unlist(dump_capacity(dump_place(state, hex, side)))
  held <- unlist(stock_of_dumps(state, hex, side))[names(room)]
  replace(pmax(room - held, 0), is.infinite(room), Inf)
}

convoy_units <- function(state, side) {
  filter(active_units(state, side), .data$category == "truck", is.na(.data$attached_to), .data$light + .data$medium + .data$heavy > 0)
}

cargo_plan <- function(trucks, have, shares = c(ammunition = 0.2, fuel = 0.35, stores = 0.2, water = 0.25)) {
  shares <- shares * (have > 0)
  if (sum(shares) == 0) return(shares)
  shares <- shares / sum(shares)
  room <- map_dbl(names(shares), \(kind) sum(trucks * map_dbl(c("light", "medium", "heavy"), \(type) truck_load(type, kind))))
  set_names(pmin(floor(room * shares), have), names(shares))
}

engineers_of <- function(state, side) {
  filter(free_units(state, side), .data$category %in% c("engineer", "construction") | .data$engineering, !.data$unit_id %in% unlist(state$projects$units))
}

lanes_open <- function(state, turn = state$clock$turn) convoy_lanes(turn)$lane

supply_names <- function(state, side) state$supplies$holder[state$supplies$side == side & state$supplies$kind %in% supply_kinds]

random_orders <- list(
  withdraw_squadron = function(state, side) {
    due <- filter(withdrawals_due(state), .data$due > 0)
    taken <- character()
    out <- list()
    for (i in seq_len(nrow(due))) {
      open <- setdiff(withdrawal_candidates(state, due$type[i])$squadron, taken)
      asked <- special_withdrawals(state, due$type[i])
      first <- pick_some(setdiff(asked$squadrons, taken), min(due$due[i], max(0, asked$due)))
      go <- c(first, pick_some(setdiff(open, first), due$due[i] - length(first)))
      taken <- c(taken, go)
      out <- c(out, map(go, \(squadron) order_of("withdraw_squadron", squadron, due$type[i])))
    }
    out
  },
  send_malta_flak = function(state, side) {
    if (state$options$group %in% 4) return(list())
    list(order_of("send_malta_flak", pick_some(malta_fields), heavy = 1))
  },
  rebuild_air_facility = function(state, side) {
    if (!scenario_allows(state, "malta construction", "commonwealth")) return(list())
    hurt <- filter(state$works, .data$hex %in% malta_fields, .data$level < .data$max_level)
    map(hurt$hex, \(field) order_of("rebuild_air_facility", field))
  },
  raid_on_rommel = function(state, side) {
    raiders <- filter(active_units(state, side), .data$category == "raider", str_detect(.data$name, "LRDG"))
    rommel <- filter(state$units, .data$active, .data$name == "Rommel")$hex
    near <- raiders$unit_id[map_lgl(raiders$hex, \(hex) length(rommel) == 1 && on_map(hex) && on_map(rommel) && hex_distance(hex, rommel) <= 1)]
    map(head(near, 1), \(id) order_of("raid_on_rommel", id))
  },
  cancel_malta_raid = function(state, side) {
    open <- get_mark(state, "Malta", "raid level") > 0 && get_mark(state, "Malta", "raid cancelled") == 0
    if (open && sample(20, 1) == 1) list(order_of("cancel_malta_raid")) else list()
  },
  designate_strategic = function(state, side) {
    if (get_mark(state, "Malta", "raid level") > 0) return(list())
    planes <- filter(ready_squadrons(state, side), .data$role == 0)
    home <- planes[base_region(planes$base) %in% (if (side == "axis") c("Sicily", "Italy") else "Malta"), ]
    scouts <- if (side == "commonwealth") capable(planes, "convoy reconnaissance")
    aside <- unique(c(home$squadron, pick_some(scouts$squadron, 2)))
    if (length(aside) == 0) list() else list(order_of("designate_strategic", aside))
  },
  malta_raid = function(state, side) {
    left <- map_dbl(1:4, \(level) malta_commitment(commitment_row(state), level) - get_mark(state, "Malta", paste("level", level, "used")))
    levels <- which(left > 0)
    planes <- filter(state$planes, .data$side == .env$side, .data$base %in% c("Sicily", "Italy"), .data$count > 0)
    if (length(levels) == 0 || nrow(planes) == 0) return(list())
    list(order_of("malta_raid", pick_some(levels)))
  },
  fly_over_malta = function(state, side) {
    planes <- filter(ready_squadrons(state, side), base_region(.data$base) == "Malta")
    sortie(state, side, "CAP-O", "Luqa", planes = planes, role = 2)
  },
  roll_bizerta = function(state, side) if (state$clock$turn >= 35 && get_mark(state, "Bizerta", "open") == 0) list(order_of("roll_bizerta")) else list(),
  plan_replacements = function(state, side) {
    if (!plans_now(state)) return(list())
    nation <- pick_some(c("German", "Italian", "trucks"))
    limits <- replacement_limits(nation, state$clock$turn)
    if (nation == "trucks" && !state$options$logistics) limits <- limits[limits$item == "Medium", ]
    if (is.null(limits) || nrow(limits) == 0) return(list())
    map(pick_some(limits$item, 2), \(item) order_of("plan_replacements", nation, item, 1))
  },
  plan_commonwealth = function(state, side) {
    if (!plans_now(state)) return(list())
    limits <- replacement_limits("Commonwealth", state$clock$turn)
    if (is.null(limits) || nrow(limits) == 0) return(list())
    map(pick_some(limits$item, 2), \(item) order_of("plan_replacements", "Commonwealth", item, 1))
  },
  roll_production = function(state, side) if (!plans_now(state) || get_mark(state, "commonwealth", paste("production rolled for", state$clock$turn)) > 0) list() else list(order_of("roll_production")),
  roll_convoy_tonnage = function(state, side) {
    sails <- state$clock$turn + 1
    if (!state$options$logistics || is.na(convoy_level(sails)) || !is.na(convoy_tonnage_rolled(state, sails))) return(list())
    list(order_of("roll_convoy_tonnage"))
  },
  plan_convoy = function(state, side) if (state$options$logistics) convoy_orders(state, state$clock$turn + 1) else list(),
  plan_chariot_raid = function(state, side) {
    ready <- state$options$group %in% c(3, 5) && chariot_in_time(state) && chariot_plan_date(state, chariot_due(state)$turn) >= date_turn(1941, 7, 1) && chariot_plan_open(state)
    if (ready) list(order_of("plan_chariot_raid")) else list()
  },
  plan_supply_units = function(state, side) if (state$options$logistics) list() else list(order_of("plan_supply_units", side)),
  plan_abstract_convoy = function(state, side) {
    if (state$options$logistics) return(list())
    sails <- state$clock$turn + 1
    due <- get_mark(state, "axis", paste("supply units due", sails))
    lanes <- filter(convoy_lanes(sails), .data$port != "Bizerta")$lane
    out <- list()
    for (lane in lanes) {
      part <- min(3, due)
      due <- due - part
      out <- c(out, list(order_of("plan_abstract_convoy", lane, supply_units = part, motorization = 20)))
    }
    out
  },
  set_half_rations = function(state, side) {
    if (!state$options$logistics) return(list())
    hungry <- fighting_units(state, side)
    hungry <- hungry[hungry$hex %in% keep(unique(hungry$hex), \(hex) short_of_stores(state, hex, side)), ]
    map(pick_some(hungry$unit_id), \(id) order_of("set_half_rations", id))
  },
  search_lanes = function(state, side) {
    lanes <- lanes_open(state)
    one_each(unlist(map(pick_some(lanes, 2), \(lane) sortie(state, side, "convoy reconnaissance", paste("lane", lane), role = 2)), recursive = FALSE))
  },
  reconnoitre_lane = function(state, side) {
    flown <- filter(busy_planes(state), .data$mission == "convoy reconnaissance")
    pmap(list(flown$squadron, flown$target), \(squadron, lane) order_of("reconnoitre_lane", squadron, as.numeric(str_remove(lane, "lane "))))
  },
  guard_lanes = function(state, side) {
    lanes <- unique(state$convoys$lane[state$convoys$turn == state$clock$turn & state$convoys$spotted])
    unlist(map(pick_some(lanes, 1), \(lane) sortie(state, side, "CAP-D", paste("lane", lane), planes = lane_fighters(state, side), role = 2)), recursive = FALSE)
  },
  bomb_lanes = function(state, side) {
    lanes <- unique(state$convoys$lane[state$convoys$turn == state$clock$turn & state$convoys$spotted])
    one_each(unlist(map(lanes, \(lane) c(sortie(state, side, "bomb", paste("lane", lane), role = 2), sortie(state, side, "CAP-O", paste("lane", lane), planes = lane_fighters(state, side), role = 2))), recursive = FALSE))
  },
  bomb_convoy = function(state, side) {
    flown <- filter(busy_planes(state), .data$mission == "bomb", .data$side == .env$side, str_starts(.data$target, "lane ")) |> cleared(state = state)
    map(unique(flown$target), \(lane) {
      raid <- unique(flown$squadron[flown$target == lane])
      order_of("bomb_convoy", raid[1], as.numeric(str_remove(lane, "lane ")), with = raid[-1])
    })
  },
  attack_abstract_convoy = function(state, side) {
    if (state$options$logistics || state$options$air) return(list())
    lanes <- unique(state$convoys$lane[state$convoys$turn == state$clock$turn])
    map(pick_some(lanes, 1), \(lane) order_of("attack_abstract_convoy", lane))
  },
  draw_from_well = function(state, side) {
    if (!state$options$logistics) return(list())
    units <- free_units(state, side)
    units <- units[!duplicated(units$hex), ]
    wells <- units$unit_id[map_lgl(units$hex, \(hex) identical(water_source(state, hex, side), "well"))]
    map(wells, \(id) order_of("draw_from_well", id))
  },
  detach_unit = function(state, side) {
    held <- filter(active_units(state, side), !is.na(.data$attached_to), on_map(.data$hex))
    map(pick_some(held$unit_id), \(id) order_of("detach_unit", id))
  },
  attach_unit = function(state, side) {
    loose <- filter(free_units(state, side), .data$stacking < 5, !.data$category %in% c("truck", "sgsu", "replacement", "raider"))
    pairs <- inner_join(select(loose, "unit_id", "hex", "assigned_to"), select(filter(active_units(state, side), .data$headquarters), over = "unit_id", "hex"),
                        by = "hex", relationship = "many-to-many")
    pairs <- pairs[pairs$unit_id != pairs$over, ]
    own <- pairs[pairs$assigned_to %in% pairs$over & pairs$assigned_to == pairs$over, ]
    chosen <- if (nrow(own) > 0) own[own$over == pick_some(unique(own$over)), ] else pick_row(pairs)
    map(seq_len(nrow(chosen)), \(i) order_of("attach_unit", chosen$unit_id[i], chosen$over[i]))
  },
  absorb_replacements = function(state, side) {
    spare <- filter(active_units(state, side), .data$category == "replacement")
    out <- list()
    for (id in pick_some(spare$unit_id, 3)) {
      from <- unit_of(state, id)
      source <- strength_in(state, id)
      if (nrow(source) == 0 || source$toe[1] < 1) next
      special <- source$class[1] == "infantry" & !is.na(commando_kind(active_units(state, side)$name))
      special <- active_units(state, side)[special & active_units(state, side)$hex == from$hex, ]
      special <- special[map_lgl(special$unit_id, \(unit) sum(strength_in(state, unit)$toe) + 1 <= special$max_toe[match(unit, special$unit_id)]) %in% TRUE, ]
      if (nrow(special) > 0 && from$training >= training_stages("commando") && source$toe[1] >= 3) {
        out <- c(out, list(order_of("absorb_replacements", special$unit_id[1], id, 1)))
        next
      }
      need <- training_stages(if (source$class[1] %in% c("tank", "recce", "infantry")) source$class[1] else "gun")
      if (from$training < need) next
      units <- filter(active_units(state, side), .data$hex == from$hex, .data$nation == from$nation, .data$category != "replacement", is.na(commando_kind(.data$name)))
      gone <- pick_rows(state$units, which(!state$units$active & state$units$nation == from$nation & get_mark(state, state$units$unit_id, "eliminated") > 0))
      units <- bind_rows(units, gone[gone$category == "engineer" | is_small_unit(gone), ])
      units <- units[map_lgl(seq_len(nrow(units)), \(i) takes_points(state, units[i, ], source)), ]
      units <- units[map_lgl(seq_len(nrow(units)), \(i) {
        price <- rebuild_price(state, units[i, ], source$class[1])
        price$guns == 0 && price$points <= source$toe[1]
      }), ]
      units <- units[map_lgl(units$unit_id, \(unit) sum(strength_in(state, unit)$toe) + 1 <= units$max_toe[match(unit, units$unit_id)]) %in% TRUE, ]
      if (nrow(units) > 0) out <- c(out, list(order_of("absorb_replacements", pick_some(units$unit_id), id, 1)))
    }
    out
  },
  assign_unit = function(state, side) {
    held <- filter(active_units(state, side), !is.na(.data$attached_to), is.na(.data$assigned_to) | .data$assigned_to != .data$attached_to, !(.data$headquarters & .data$stacking >= 5))
    over <- state$units$name[match(held$attached_to, state$units$unit_id)]
    shift <- match(paste(held$name, over), paste(historical_shifts$name, historical_shifts$parent))
    shifts <- !is.na(shift) & map_lgl(historical_shifts$month[shift], \(month) same_month(state, month))
    held <- held[is.na(held$assigned_to) | !held$assigned_to %in% active_units(state, side)$unit_id | shifts, ]
    me <- pick_row(held)
    map(seq_len(nrow(me)), \(i) order_of("assign_unit", me$unit_id, me$attached_to))
  },
  rebuild_headquarters = function(state, side) {
    lost <- filter(state$units, !.data$active, .data$side == .env$side, .data$headquarters)
    lost <- lost[get_mark(state, lost$unit_id, "eliminated") > 0, ]
    if (nrow(lost) == 0) return(list())
    spare <- filter(active_units(state, side), .data$category == "replacement", .data$training >= training_stages("infantry"), on_map(.data$hex))
    spare <- spare[map_lgl(spare$unit_id, \(id) any(strength_in(state, id)$class == "infantry" & strength_in(state, id)$toe >= 2)), ]
    left <- map_lgl(lost$unit_id, \(id) {
      own <- filter(state$units, .data$assigned_to %in% id)
      nrow(own) > 0 && revive_headquarters(sum(own$active & (is.na(own$attached_to) | own$attached_to %in% own$unit_id)), nrow(own))
    })
    pair <- pick_row(inner_join(select(lost[left, ], "unit_id", "nation"), select(spare, from = "unit_id", "nation"), by = "nation", relationship = "many-to-many"))
    map(seq_len(nrow(pair)), \(i) order_of("rebuild_headquarters", pair$unit_id, pair$from))
  },
  augment_anti_tank = function(state, side) {
    guns <- filter(active_units(state, side), .data$category == "replacement", .data$training >= training_stages("gun"))
    guns <- guns[map_lgl(guns$unit_id, \(id) any(strength_in(state, id)$class == "anti-tank" & strength_in(state, id)$toe > 0)), ]
    if (nrow(guns) == 0) return(list())
    units <- filter(active_units(state, side), .env$state$clock$turn >= 75, if (.env$side == "axis") .data$headquarters & .data$stacking < 5 else .data$category == "infantry")
    pair <- pick_row(inner_join(select(units, "unit_id", "hex", "nation"), select(guns, from = "unit_id", "hex", "nation"), by = c("hex", "nation"), relationship = "many-to-many"))
    map(seq_len(nrow(pair)), \(i) order_of("augment_anti_tank", pair$unit_id, pair$from, if (side == "axis") 3 else 1))
  },
  detach_together = function(state, side) {
    held <- filter(active_units(state, side), !is.na(.data$attached_to), on_map(.data$hex), .data$stacking == 1, .data$category != "replacement")
    pairs <- filter(held, n() >= 2, .by = "attached_to")
    if (nrow(pairs) == 0) return(list())
    list(order_of("detach_together", head(pairs$unit_id[pairs$attached_to == pick_some(pairs$attached_to)], 2)))
  },
  return_guards = function(state, side) {
    guards <- filter(active_units(state, side), str_starts(.data$name, "Guards "))
    guards <- guards[!guards$hex %in% state$prisoners$hex[state$prisoners$side == side & state$prisoners$points > 0], ]
    home <- get_mark(state, guards$unit_id, "guards of", missing = NA)
    back <- guards[which(state$units$hex[match(home, state$units$unit_id)] == guards$hex & state$units$active[match(home, state$units$unit_id)]), ]
    map(pick_some(back$unit_id), \(id) order_of("return_guards", id))
  },
  move_on_malta = function(state, side) {
    planes <- filter(state$planes, base_region(.data$base) == "Malta", .data$base %in% malta_fields, .data$count > 0, is.na(.data$mission))
    planes <- pick_row(planes[get_mark(state, planes$squadron, "role") == 0, ])
    if (nrow(planes) == 0) return(list())
    map(pick_some(setdiff(malta_fields, planes$base)), \(field) order_of("move_on_malta", planes$squadron, field))
  },
  fly_supply_unit = function(state, side) {
    if (state$options$logistics || get_mark(state, side, "supply unit flown") > 0) return(list())
    field <- function(hex) !on_map(hex) | state$map$hexes$place[match(hex, state$map$hexes$hex)] %in% c("major city", "village")
    tanked <- summarise(filter(state$supplies, .data$side == .env$side, .data$kind == "supply unit"), fuel = sum(.data$fuel), .by = "hex")
    foes <- combat_units(state, other_side(side))$hex
    foes <- foes[on_map(foes)]
    units <- filter(supply_units(state, side), .data$kind != "depot", !is.na(.data$name), field(.data$hex), .data$hex %in% tanked$hex[tanked$fuel >= 12])
    units <- pick_row(units[map_lgl(units$hex, \(hex) !on_map(hex) || !any(hex_distance(rep(hex, length(foes)), foes) <= 5)), ])
    if (nrow(units) == 0) return(list())
    staff <- unique(filter(active_units(state, side), .data$headquarters, .data$stacking >= 2)$hex)
    staff <- setdiff(staff[field(staff)], units$hex)
    front <- hex_xy(filter(active_units(state, side), .data$stacking >= 5, on_map(.data$hex))$hex)$x
    staff <- staff[map_lgl(staff, \(hex) !on_map(hex) || length(front) > 0 && if (side == "axis") hex_xy(hex)$x <= max(front) else hex_xy(hex)$x >= min(front))]
    planes <- if (state$options$air) sum(filter(ready_squadrons(state, side), .data$plane %in% unique(state$planes$plane[map_lgl(state$planes$plane, mission_capable, mission = "transport")]))$ready) else 0
    staff <- staff[map_lgl(staff, \(hex) supply_stack_ok(state, hex, units$kind))]
    lift <- supply_unit_airlift(side, if (units$kind == "supply unit") "full" else "dummy")$planes
    if (state$options$air && planes < lift) return(list())
    map(pick_some(staff), \(hex) order_of("fly_supply_unit", units$name, hex, planes))
  },
  form_battle_group = function(state, side) {
    units <- filter(free_units(state, side), .data$nation == "German", .data$stacking == 1, .data$category %in% c("infantry", "tank"))
    pairs <- filter(units, n() >= 2, .by = "hex")
    if (nrow(pairs) == 0) return(list())
    here <- pairs[pairs$hex == pick_some(pairs$hex), ]
    list(order_of("form_battle_group", head(here$unit_id[order(here$category)], 2), paste("Kampfgruppe", nrow(state$units) + 1)))
  },
  split_trucks = function(state, side) {
    convoys <- convoy_units(state, side)
    units <- filter(free_units(state, side), .data$category == "infantry", .data$cohesion > -5)
    if (!state$options$logistics) {
      first <- filter(active_units(state, side), .data$category == "infantry", on_map(.data$hex))
      first <- first[historically_motorized(first) & first$light + first$medium + first$heavy == 0, ]
      if (nrow(first) > 0) units <- units[units$unit_id %in% first$unit_id, ]
    }
    pair <- pick_row(inner_join(select(units, "unit_id", "hex"), select(filter(convoys, .data$medium >= 2), convoy = "unit_id", "hex"), by = "hex", relationship = "many-to-many"))
    map(seq_len(nrow(pair)), \(i) order_of("split_trucks", pair$unit_id, pair$convoy, c(0, 1, 0)))
  },
  reassign_planes = function(state, side) {
    planes <- filter(state$planes, .data$side == .env$side, is.na(.data$mission), .data$count > 0)
    pairs <- inner_join(select(planes, from = "squadron", "base", "plane", "nation"), select(planes, to = "squadron", "base", "plane", "nation", held = "count"),
                        by = c("base", "plane", "nation"), relationship = "many-to-many")
    pairs <- pairs[pairs$from != pairs$to & pairs$held < map_dbl(pairs$nation, \(nation) squadron_capacity(nation, state$clock$turn)[["ready"]]) / 2, ]
    pair <- pick_row(pairs)
    map(seq_len(nrow(pair)), \(i) order_of("reassign_planes", pair$from, pair$to, 1))
  },
  assign_pilot = function(state, side) {
    if (is.null(state$pilots)) return(list())
    nations <- if (side == "axis") c("German", "Italian") else "Commonwealth"
    out <- list()
    for (nation in nations) {
      waiting <- pick_row(filter(state$pilots, .data$squadron == pilot_pool(nation), .data$alive))
      planes <- filter(state$planes, .data$nation == .env$nation, .data$count > 0, is.na(.data$mission))
      planes <- planes[map_lgl(planes$plane, \(plane) plane_spec(plane, 1)$class == "fighter"), ]
      if (nrow(waiting) == 1 && nrow(planes) > 0) out <- c(out, list(order_of("assign_pilot", pick_some(planes$squadron), waiting$rating)))
    }
    out
  },
  form_guards = function(state, side) {
    held <- filter(state$prisoners, .data$side %in% .env$side, .data$points > 0, .data$guards == 0)
    units <- filter(free_units(state, side), .data$category == "infantry", .data$hex %in% held$hex)
    map(pick_some(units$unit_id), \(id) order_of("form_guards", id, 1))
  },
  form_raiders = function(state, side) {
    kind <- if (side == "axis") "Almasy" else "LRDG"
    units <- filter(free_units(state, side), .data$category == "recce", .data$morale >= .data$basic_morale, .env$side == "commonwealth" | .data$nation == "German")
    if (sum(str_starts(state$units$name, kind)) >= raider_limits(kind)$max_units) return(list())
    map(pick_some(units$unit_id), \(id) order_of("form_raiders", id, kind))
  },
  upgrade_infantry_unit = function(state, side) {
    spare <- filter(active_units(state, side), .data$category == "replacement", str_detect(.data$name, "(?i)infantry"))
    units <- filter(free_units(state, side), .data$category == "infantry", .data$id_code %in% unit_types$id_code[unit_types$upgrade_from_turn %in% 87])
    if (state$clock$turn < 87 || nrow(spare) == 0 || nrow(units) == 0) return(list())
    pair <- pick_row(inner_join(select(units, "unit_id", "hex"), select(spare, from = "unit_id", "hex"), by = "hex", relationship = "many-to-many"))
    map(seq_len(nrow(pair)), \(i) order_of("upgrade_infantry_unit", pair$unit_id, pair$from))
  },
  upgrade_recce_unit = function(state, side) {
    spare <- filter(active_units(state, side), .data$category == "replacement", .data$training >= training_stages("tank"))
    units <- filter(free_units(state, side), .data$category == "recce")
    pair <- pick_row(inner_join(select(units, "unit_id", "hex"), select(spare, from = "unit_id", "hex"), by = "hex", relationship = "many-to-many"))
    map(seq_len(nrow(pair)), \(i) order_of("upgrade_recce_unit", pair$unit_id, pair$from))
  },
  motorize_supply_unit = function(state, side) {
    if (state$options$logistics) return(list())
    units <- supply_units(state, side)
    pair <- pick_row(inner_join(select(filter(units, .data$motorization == 0), "name", "hex"), select(filter(convoy_units(state, side), .data$medium + .data$heavy >= 30), "unit_id", "hex"),
                                by = "hex", relationship = "many-to-many"))
    map(seq_len(nrow(pair)), \(i) order_of("motorize_supply_unit", pair$name, pair$unit_id, 30))
  },
  rearrange_supply = function(state, side) {
    if (state$options$logistics) return(list())
    units <- filter(supply_units(state, side), !is.na(.data$name), .data$kind == "supply unit")
    pair <- pick_row(inner_join(select(filter(units, .data$ammunition >= 1), from = "name", "hex"), select(filter(units, .data$ammunition < 40), to = "name", "hex"),
                                by = "hex", relationship = "many-to-many"))
    map(seq_len(nrow(pair)), \(i) order_of("rearrange_supply", pair$from, pair$to, ammunition = 1))
  },
  start_project = function(state, side) {
    crew <- filter(engineers_of(state, side), .data$engineering, !.data$headquarters, .data$stacking >= 1)
    crew <- crew[map_lgl(crew$hex, \(hex) pipeline_site_ok(state, hex, side)) %in% TRUE, ]
    if (!state$options$logistics || get_mark(state, side, "pipeline started") > 0) return(list())
    map(pick_some(crew$unit_id), \(id) order_of("start_project", "pipeline", id))
  },
  begin_construction = function(state, side) {
    crew <- pick_row(engineers_of(state, side))
    if (nrow(crew) == 0) return(list())
    spot <- state$map$hexes[match(crew$hex, state$map$hexes$hex), ]
    works <- state$works$kind[state$works$hex == crew$hex]
    under_way <- state$projects$project[state$projects$hex == crew$hex]
    kinds <- tibble(kind = engineer_kind(crew$category, crew$stacking, crew$headquarters, crew$engineering, crew$name), nation = crew$nation,
                    toe = sum(strength_in(state, crew$unit_id)$toe), foot = crew$category == "infantry")
    known <- c("fortification", "rebuild fortification", "minefield", "dummy minefield", "airfield", "landing strip", "rebuild airfield", "flying boat basin",
               "alighting area", "temporary repair facility", "destroy railroad", "rebuild railroad")
    zone <- crew$hex %in% controlled_hexes(state, other_side(side))
    foes <- unique(active_units(state, other_side(side))$hex)
    threatened <- any(hex_distance(crew$hex, foes[on_map(foes)]) <= 5)
    if (line_state(state, crew$hex, "railroad") != "open" || !threatened) known <- setdiff(known, "destroy railroad")
    if (line_state(state, crew$hex, "railroad") != "destroyed") known <- setdiff(known, "rebuild railroad")
    if (length(under_way) > 0 || !weather_effects(weather_at(state$weather, crew$hex, spot$terrain))$construction) return(list())
    fits <- keep(known, \(project) construction_crew_ok(project, kinds) &&
                   construction_site_ok(project, spot$terrain, spot$place, spot$coastal, zone, FALSE, works, under_way))
    if (state$options$logistics) {
      have <- usable_stock(state, crew$hex, side)
      fits <- keep(fits, \(project) {
        plan <- construction_plan(project, weather_at(state$weather, crew$hex, spot$terrain))
        all(unlist(plan[c("ammunition", "fuel", "stores", "water")]) <= unlist(have[c("ammunition", "fuel", "stores", "water")]))
      })
    }
    map(pick_some(fits), \(project) order_of("begin_construction", project, crew$unit_id))
  },
  build_dump = function(state, side) {
    if (!state$options$logistics) return(list())
    units <- filter(fighting_units(state, side), .data$category == "infantry", get_mark(state, .data$hex, "dump built") == 0)
    units <- units[!units$hex %in% controlled_hexes(state, other_side(side)), ]
    units <- units[map_dbl(units$hex, \(hex) usable_stock(state, hex, side)$stores) >= construction_plan("dump")$stores, ]
    map(pick_some(units$unit_id), \(id) order_of("build_dump", id))
  },
  block_port = function(state, side) {
    if (stats::runif(1) > 0.1) return(list())
    ports <- c("Bardia", "Derna", "Tobruk", "Benghazi", "Sollum")
    crew <- engineers_of(state, side)
    pairs <- list_rbind(map(ports, \(port) tibble(port = port, unit_id = crew$unit_id[crew$hex %in% port_hexes(port)])))
    pair <- pick_row(pairs)
    map(seq_len(nrow(pair)), \(i) order_of("block_port", pair$unit_id, pair$port))
  },
  clear_port = function(state, side) {
    ports <- filter(state$ports, .data$blocked > get_mark(state, .data$port, "mines"))$port
    crew <- engineers_of(state, side)
    out <- list()
    for (port in ports) {
      here <- crew$unit_id[crew$hex %in% port_hexes(port) & get_mark(state, crew$unit_id, "harbour work") == 0]
      need <- harbor_work(port, "clear")$engineer_units
      if (length(here) >= need) out <- c(out, list(order_of("clear_port", head(here, need), port)))
    }
    out
  },
  sweep_mines = function(state, side) {
    ports <- state$ports$port[get_mark(state, state$ports$port, "mines") > 0]
    crew <- filter(engineers_of(state, side), .data$cp_spent == 0)
    out <- list()
    for (port in ports) out <- c(out, map(head(crew$unit_id[crew$hex %in% port_hexes(port)], 1), \(id) order_of("sweep_mines", id, port)))
    out
  },
  place_dummy_tanks = function(state, side) {
    dummies <- filter(state$works, .data$kind == "dummy tanks", .data$side == .env$side)
    nation <- if (side == "axis") "German" else "Commonwealth"
    hexes <- unique(filter(free_units(state, side), .data$nation == .env$nation)$hex)
    if (nrow(dummies) >= 3 || length(hexes) == 0) return(list())
    if (state$options$logistics) hexes <- hexes[map_dbl(hexes, \(hex) stock(state, hex, side)$stores) >= 30]
    map(pick_some(setdiff(hexes, dummies$hex)), \(hex) order_of("place_dummy_tanks", hex, nation))
  },
  stop_construction = function(state, side) {
    if (stats::runif(1) > 0.1) return(list())
    crews <- state$projects$units[state$projects$side == side]
    map(pick_some(crews), \(crew) order_of("stop_construction", crew))
  },
  train_units = function(state, side) list(order_of("train_units")),
  train_replacements = function(state, side) list(order_of("train_replacements")),
  load_supplies = function(state, side) {
    if (!state$options$logistics) return(list())
    trucks <- convoy_units(state, side)
    rich <- rich_dumps(state, side)
    out <- list()
    for (i in seq_len(nrow(trucks))) {
      me <- trucks[i, ]
      aboard <- cargo_of(state, me$unit_id)
      if (laden(state, me$unit_id)) next
      dump <- if (me$hex %in% rich) unlist(stock_of_dumps(state, me$hex, side)) else c(ammunition = 0, fuel = 0, stores = 0, water = 0)
      if (identical(water_source(state, me$hex, side), "unlimited")) dump[["water"]] <- Inf
      shared <- sum(trucks$hex == me$hex)
      trucks_here <- c(me$light, me$medium, me$heavy)
      load <- cargo_plan(trucks_here, floor(dump / shared))
      if (!me$hex %in% rich) load <- pmin(load, c(0, 0, 0, sum(trucks_here)))
      load <- pmax(load - aboard[names(load)], 0)
      # 54.2: what is still aboard takes its share of the room.
      share <- cargo_share(trucks_here, load[["ammunition"]], load[["fuel"]], load[["stores"]], load[["water"]])
      load <- floor(load * min(1, max(0, 1 - truck_use(state, me$unit_id)) / max(share, 1e-9)))
      if (sum(load) > 0) out <- c(out, list(do.call(order_of, c(list("load_supplies", me$unit_id), as.list(load)))))
    }
    out
  },
  fill_tanks = function(state, side) {
    if (!state$options$logistics) return(list())
    fuelled <- unique(state$supplies$hex[state$supplies$side == side & state$supplies$fuel > 0 & state$supplies$kind != "load"])
    fields <- filter(state$units, .data$active, .data$category == "sgsu")$hex
    fuelled <- fuelled[!fuelled %in% fields | map_dbl(fuelled, \(hex) usable_stock(state, hex, side)$fuel) > 1000]
    here <- filter(active_units(state, side), .data$hex %in% fuelled, .data$category != "sgsu")
    if (nrow(here) == 0) list() else list(order_of("fill_tanks", here$unit_id))
  },
  issue_ammunition = function(state, side) {
    if (!state$options$logistics) return(list())
    list(order_of("issue_ammunition", filter(fighting_units(state, side), .data$category %in% c("infantry", "tank", "artillery", "anti-tank"))$unit_id))
  },
  ship_supplies = function(state, side) {
    foes <- active_units(state, "axis")$hex
    ports <- c("Mersa Matruh", "Sollum", "Bardia", "Tobruk", "Benghazi")
    open <- ports[map_lgl(ports, \(port) !any(port_hexes(port) %in% foes) && port_level(state, port) > 0)]
    if (!state$options$logistics || length(open) == 0) return(list())
    port <- pick_some(open)
    tons <- min(port_capacity(port, port_level(state, port))$tons, port_capacity("Alexandria", port_level(state, "Alexandria"))$tons)
    load <- floor(pmin(c(0.3 * tons / 4, 0.3 * tons * 8, 0.3 * tons), room_in_dump(state, port_hexes(port)[1], side)[1:3]))
    if (sum(load) == 0) list() else list(order_of("ship_supplies", "Alexandria", port, ammunition = load[[1]], fuel = load[[2]], stores = load[[3]]))
  },
  receive_supply_units = function(state, side) {
    if (state$options$logistics) return(list())
    turn <- state$clock$turn
    c(if (get_mark(state, side, paste("supply units due", turn)) > 0) list(order_of("receive_supply_units", side)),
      if (get_mark(state, side, paste("depots due", turn)) > 0) list(order_of("receive_supply_units", side, kind = "depot")))
  },
  add_sgsu = function(state, side) {
    if (!state$options$air) return(list())
    crews <- active_units(state, side)
    bare <- filter(state$planes, .data$side == .env$side, on_map(.data$base), .data$count > 0, !.data$squadron %in% crews$name[crews$category == "sgsu"])
    bare <- bare[!duplicated(bare$squadron), ]
    one <- pick_row(bare[map_lgl(bare$squadron, \(squadron) sgsu_may_arrive(bare$nation[match(squadron, bare$squadron)], state$clock$turn, FALSE, get_mark(state, squadron, "sgsu lost", NA))), ])
    if (nrow(one) == 0) return(list())
    # 34.82: captured planes go to a unit of an Axis nation with planes in play, or of the Commonwealth.
    own <- intersect(c("Italian", "German"), state$planes$nation[state$planes$side == side])
    nation <- if (side == "commonwealth") "Commonwealth" else if (one$nation != "Commonwealth") one$nation else pick_some(if (length(own) > 0) own else "Italian")
    list(order_of("add_sgsu", one$squadron, pick_some(sgsu_ports(side)), nation))
  },
  move_sgsu = function(state, side) {
    crews <- filter(active_units(state, side), .data$category == "sgsu", on_map(.data$hex), .data$cp_spent == 0)
    crews$base <- state$planes$base[match(crews$name, state$planes$squadron)]
    crews <- crews[which(on_map(crews$base) & crews$hex != crews$base & !map_lgl(crews$base, \(hex) enemy_holds(state, hex, side))), ]
    compact(pmap(crews[pick_some(seq_len(nrow(crews)), 5), c("unit_id", "base")], \(unit_id, base) {
      points <- detect(c(unit_cpa(state, unit_id), 15, 5), \(cp) can_run(state, unit_id, cp)) %||% 1
      way <- way_to(state, unit_id, base, points)
      if (!is.null(way)) order_of("move_unit", unit_id, way$path, off_road = way$off_road)
    }))
  },
  release_from_base = function(state, side) {
    if (state$clock$turn <= 26) return(list())
    held <- active_units(state, side)$unit_id
    held <- held[held_in_base(state, held)]
    map(pick_some(held), \(id) order_of("release_from_base", id))
  },
  return_squadron = function(state, side) {
    lost <- filter(state$units, !.data$active, .data$category == "tank recovery", .data$side == .env$side)
    lost <- lost$unit_id[get_mark(state, lost$unit_id, "returns", Inf) <= state$clock$turn]
    map(lost, \(id) order_of("return_squadron", id, if (side == "axis") "Tripoli" else "E1730"))
  },
  ship_supply_unit = function(state, side) {
    if (state$options$logistics) return(list())
    units <- filter(supply_units(state, side), !is.na(.data$name), .data$kind == "supply unit")
    if (side == "commonwealth") {
      here <- units$name[units$hex %in% port_hexes("Alexandria")]
      open <- !any(port_hexes("Tobruk") %in% active_units(state, "axis")$hex) && port_level(state, "Tobruk") >= 0.5 * port_spec("Tobruk")$level
      return(if (open) map(head(here, 1), \(name) order_of("ship_supply_unit", name)) else list())
    }
    if (current_step(state)$key != "truck convoy") return(list())
    afloat <- pick_row(units[str_starts(units$hex, "at sea"), ])
    if (nrow(afloat) == 1) {
      carriers <- filter(state$supplies, .data$kind == "ship", .data$hex == afloat$hex)$holder
      carriers <- carriers[get_mark(state, carriers, "carries unit") > 0]
      return(list(order_of("ship_supply_unit", afloat$name, "Tripoli", str_remove(afloat$hex, "^.* to "), ships = carriers)))
    }
    ships <- filter(state$supplies, .data$kind == "ship", .data$hex %in% port_hexes("Tripoli"))$holder
    here <- units$name[units$hex %in% port_hexes("Tripoli")]
    if (length(ships) == 0 || length(here) == 0 || any(port_hexes("Benghazi") %in% active_units(state, "commonwealth")$hex)) return(list())
    list(order_of("ship_supply_unit", here[1], "Tripoli", "Benghazi", ships = head(ships[order(-get_mark(state, ships, "tonnage"))], 2)))
  },
  raid_alexandria = function(state, side) if (state$options$air) list() else list(order_of("raid_alexandria", campaign = state$options$group %in% 5)),
  repair_ship = function(state, side) {
    hurt <- filter(state$ships, .data$hex %in% c("Alexandria", "Valletta"), .data$current < .data$gun, .data$current > 0)
    map(hurt$ship, \(ship) order_of("repair_ship", ship))
  },
  sail = function(state, side) {
    ship <- pick_row(filter(state$ships, .data$type != "SG", .data$current > 0))
    if (nrow(ship) == 0) return(list())
    if (ship_recalled(state, ship$ship)) return(list(order_of("sail", ship$ship, "Alexandria")))
    foes <- active_units(state, "axis")$hex
    foes <- unique(foes[on_map(foes)])
    coast <- state$map$hexes$hex[state$map$hexes$coastal %in% TRUE & hex_xy(state$map$hexes$hex)$x >= hex_xy("B0129")$x]
    near <- setdiff(coast[coast %in% unlist(map(foes, hex_neighbours))], foes)
    if (length(near) == 0 || ship$hex == "Valletta" || !ship_may_sail(ship$gun, ship$current, ship$in_port, ship$at_sea, ship$hex, get_mark(state, ship$ship, "below half") > 0)) return(list())
    waiting <- filter(active_units(state, side), commando_kind(.data$name) %in% "Layforce", .data$hex %in% c("Alexandria", port_hexes("Alexandria")),
                      .data$light + .data$medium + .data$heavy == 0, is.na(.data$attached_to))
    waiting <- waiting$unit_id[turns_in_port(state, waiting$unit_id) >= 1]
    list(order_of("sail", ship$ship, pick_some(near), sea_hexes = 60, commandos = if (ship$hex == "Alexandria" && length(waiting) > 0) waiting))
  },
  transfer_planes = function(state, side) {
    if (side == "axis" && !bomber_shares_ok(state)) {
      away <- filter(state$planes, .data$plane %in% based_bombers, .data$fuelled > 0, is.na(.data$mission), base_region(.data$base) != "Crete")
      away <- away[get_mark(state, away$squadron, "role") %in% c(0, 1), ]
      return(map(pick_some(away$squadron), \(squadron) order_of("fly_mission", squadron, "Crete", "transfer")))
    }
    planes <- filter(ready_squadrons(state, side), !on_map(.data$base), base_region(.data$base) != "Malta", .data$role %in% c(0, 1))
    planes <- pick_row(planes[map_lgl(planes$squadron, \(squadron) get_mark(state, squadron, "role") == 0), ])
    if (nrow(planes) == 0) return(list())
    fields <- filter(state$works, .data$side == .env$side, .data$kind %in% air_facilities, .data$level > 0, on_map(.data$hex))
    fields <- fields[map_lgl(fields$kind, \(kind) facility_takes(planes$plane, kind)), ]
    fields <- fields[map_dbl(fields$hex, \(hex) flight_distance(planes$base, hex)) <= 2 * coalesce(plane_spec(planes$plane, 1)$range[1], 0), ]
    map(pick_some(fields$hex), \(hex) order_of("fly_mission", planes$squadron, hex, "transfer"))
  },
  fly_mission = function(state, side) {
    if (current_step(state)$key == "malta raid") {
      if (get_mark(state, "Malta", "raid level") == 0) return(list())
      extra <- unique(state$planes$squadron[table_squadron(state$planes$squadron) & is.na(state$planes$mission) & state$planes$count > 0])
      planes <- filter(ready_squadrons(state, side), .data$base %in% c("Sicily", "Italy"), .data$plane %in% unique(state$planes$plane))
      left <- map_dbl(planes$plane, \(plane) get_mark(state, "Malta", paste("raid in play", plane)) - get_mark(state, "Malta", paste("raid flown box", plane)))
      planes$ready <- pmin(planes$ready, left)
      fields <- filter(state$works, .data$hex %in% malta_fields, .data$level > 0)$hex
      field <- c(fields, "Luqa")[1]
      return(c(map(head(extra, 1), \(squadron) order_of("fly_mission", squadron, field, if (mission_capable(state$planes$plane[match(squadron, state$planes$squadron)], "bomb")) "bomb" else "CAP-O",
                                                        aim = if (mission_capable(state$planes$plane[match(squadron, state$planes$squadron)], "bomb")) "air facility")),
               sortie(state, side, "bomb", field, "air facility", planes[planes$ready > 0, ], 2)))
    }
    mission <- pick_some(c("bomb", "bomb", "strafe", "strafe and bomb", "CAP-O", "CAP-D", "CAP-D", "flak suppression", "reconnaissance", "transport", "mine"))
    foes <- filter(active_units(state, other_side(side)), on_map(.data$hex))
    own <- unique(fighting_units(state, side)$hex)
    if (mission == "transport") {
      fields <- filter(state$works, .data$side == .env$side, .data$kind == "airfield", .data$level > 0, on_map(.data$hex))$hex
      return(sortie(state, side, mission, fields))
    }
    if (mission == "mine") {
      ports <- if (side == "axis") c("Tobruk", "Mersa Matruh", "Alexandria") else c("Benghazi", "Tobruk", "Bardia")
      ports <- ports[map_lgl(ports, \(port) any(port_hexes(port) %in% active_units(state, other_side(side))$hex))]
      return(sortie(state, side, mission, map_chr(ports, \(port) port_hexes(port)[1])))
    }
    flown <- busy_planes(state)
    if (mission == "reconnaissance") {
      cities <- state$map$hexes$hex[state$map$hexes$place %in% "major city"]
      return(sortie(state, side, mission, setdiff(foes$hex, c(cities, flown$target))))
    }
    if (mission == "CAP-D") return(sortie(state, side, mission, c(own, unique(flown$target[flown$side == side & on_map(flown$target)]))))
    if (mission == "CAP-O") return(sortie(state, side, mission, c(foes$hex, flown$target[flown$side != side & on_map(flown$target)])))
    ships <- unique(state$ships$hex[on_map(state$ships$hex)])
    if (side == "axis" && mission == "bomb" && length(ships) > 0 && stats::runif(1) < 0.5) return(sortie(state, side, mission, ships, "fleet"))
    sortie(state, side, mission, unique(foes$hex))
  },
  assign_scramble = function(state, side) {
    planes <- pick_row(filter(capable(ready_squadrons(state, side), "scramble"), on_map(.data$base), .data$role %in% c(0, 1)))
    if (nrow(planes) == 0) return(list())
    list(order_of("assign_scramble", planes$squadron, plane = planes$plane))
  },
  scramble_planes = function(state, side) {
    flown <- filter(busy_planes(state), .data$side != .env$side, on_map(.data$target))
    planes <- filter(state$planes, .data$side == .env$side, is.na(.data$mission), on_map(.data$base))
    planes <- pick_row(planes[get_mark(state, paste(planes$squadron, planes$plane), "scramble assigned") > 0, ])
    if (nrow(planes) == 0 || nrow(flown) == 0) return(list())
    list(order_of("scramble_planes", planes$squadron, flown$target[order(hex_distance(planes$base, flown$target))][1], plane = planes$plane))
  },
  intercept_mission = function(state, side) {
    flown <- busy_planes(state)
    mine <- filter(flown, .data$side == .env$side, .data$mission == "CAP-O", on_map(.data$target), .data$count >= 3)
    moved <- in_transfer(state, unique(state$planes$squadron[state$planes$side != side]))
    foes <- bind_rows(flown, mutate(state$planes[moved, ], target = .data$base)) |> filter(.data$side != .env$side, on_map(.data$target), on_map(.data$base))
    out <- list()
    for (i in seq_len(nrow(mine))) {
      near <- foes[hex_distance(rep(mine$target[i], nrow(foes)), foes$target) <= 1, ]
      if (nrow(near) > 0 && get_mark(state, mine$squadron[i], "intercepted") == 0) return(list(order_of("intercept_mission", mine$squadron[i], near$squadron[1], c(near$base[1], near$target[1]))))
    }
    out
  },
  search_at_night = function(state, side) {
    flown <- busy_planes(state)
    dark <- flown[flight_mark(state, which(!is.na(state$planes$mission) & state$planes$mission != "aborted" & state$planes$count > 0), "night") > 0, ]
    mine <- filter(dark, .data$side == .env$side, .data$mission %in% c("CAP-O", "CAP-D"))
    map(pick_some(mine$squadron), \(squadron) order_of("search_at_night", squadron))
  },
  jettison = function(state, side) {
    foes <- filter(busy_planes(state), .data$side != .env$side)
    mine <- filter(busy_planes(state), .data$side == .env$side, .data$mission %in% c("bomb", "strafe and bomb"), .data$armed > 0, .data$target %in% foes$target)
    if (stats::runif(1) > 0.3) return(list())
    map(pick_some(mine$squadron), \(squadron) order_of("jettison", squadron, "bombs"))
  },
  abort_mission = function(state, side) {
    foes <- filter(busy_planes(state), .data$side != .env$side)
    mine <- filter(busy_planes(state), .data$side == .env$side, .data$mission %in% c("bomb", "strafe", "reconnaissance"), .data$target %in% foes$target)
    if (stats::runif(1) > 0.3) return(list())
    map(pick_some(mine$squadron), \(squadron) order_of("abort_mission", squadron))
  },
  fight_planes = function(state, side) {
    hexes <- unique(busy_planes(state)$target)
    out <- list()
    for (hex in hexes) {
      own <- fighter_rows(state, hex, side)
      fighters <- fighter_rows(state, hex, other_side(side))
      mine <- unique(state$planes$squadron[own])
      foes <- filter(busy_planes(state), .data$side != .env$side, .data$target == .env$hex)
      if (length(mine) == 0 || nrow(foes) == 0) next
      met <- any(flight_mark(state, c(own, fighters), "first wave") > 0)
      if (length(fighters) > 0 && !met) out <- c(out, list(order_of("fight_planes", mine, unique(state$planes$squadron[fighters]))))
      screened <- setdiff(foes$squadron, state$planes$squadron[fighters])
      free <- sum(state$planes$count[own]) - sum(state$planes$count[fighters]) - get_mark(state, paste(hex, side), "attacked screened planes")
      if ((length(fighters) == 0 || met) && length(screened) > 0 && free > 0) out <- c(out, list(order_of("fight_planes", mine, screened, count = free)))
    }
    pick_some(out)
  },
  decline_air_combat = function(state, side) {
    flown <- busy_planes(state)
    hexes <- intersect(flown$target[flown$side == side], flown$target[flown$side != side])
    hexes <- setdiff(hexes[get_mark(state, hexes, "air combat") == 0], flown$target[flown$mission == "CAP-O"])
    map(hexes, \(hex) order_of("decline_air_combat", hex))
  },
  fire_flak = function(state, side) {
    flown <- filter(busy_planes(state), .data$side != .env$side)
    map(unique(flown$target), \(hex) if (ruling("F114") == "B") divided_flak(state, hex, side) else order_of("fire_flak", hex, side))
  },
  drop_bombs = function(state, side) {
    raid <- filter(busy_planes(state), .data$side == .env$side, .data$mission %in% c("bomb", "strafe and bomb"), .data$armed > 0, !str_starts(.data$target, "lane "))
    raid <- cleared(state, raid)
    late <- get_mark(state, flight_key(raid$squadron, raid$target), "night") > 0
    raid <- pick_row(raid[!(late & raid$target %in% raid$target[!late]), ])
    if (nrow(raid) == 0) return(list())
    hex <- raid$target
    if (hex %in% malta_fields) return(list(order_of("drop_bombs", raid$squadron, "air facility")))
    foes <- filter(active_units(state, other_side(side)), .data$hex == .env$hex)
    if (get_mark(state, flight_key(raid$squadron, hex), "aim fleet") > 0) return(if (hex %in% state$ships$hex) list(order_of("drop_bombs", raid$squadron, "fleet")) else list())
    aim <- aim_of(state, raid$squadron, hex)
    targets <- bomb_aims(state, side, hex)
    if (length(aim) > 0) targets <- intersect(targets, aim)
    if (length(targets) == 0) return(list())
    target <- pick_some(targets)
    ids <- if (target == "units") pick_some(foes$unit_id, 3) else if (target == "trucks") foes$unit_id[foes$category == "truck"]
    list(order_of("drop_bombs", raid$squadron, target, units = ids))
  },
  strafe_target = function(state, side) {
    raid <- filter(busy_planes(state), .data$side == .env$side, .data$mission %in% c("strafe", "strafe and bomb"))
    raid <- pick_row(cleared(state, raid[get_mark(state, flight_key(raid$squadron, raid$target), "strafed") == 0, ]))
    if (nrow(raid) == 0) return(list())
    foes <- filter(active_units(state, other_side(side)), .data$hex == raid$target)
    aim <- aim_of(state, raid$squadron, raid$target)
    targets <- strafe_aims(state, side, raid$target, raid$plane, raid$configuration)
    if (length(aim) > 0) targets <- targets[targets %in% aim | (raid$mission == "strafe and bomb" & bombed_as(targets) %in% aim)]
    if (length(targets) == 0) return(list())
    target <- pick_some(targets)
    category <- c(infantry = "infantry", armor = "tank", convoy = "truck")[target]
    list(order_of("strafe_target", raid$squadron, target, units = pick_some(foes$unit_id[foes$category %in% category], 2)))
  },
  reconnoitre_hex = function(state, side) {
    flown <- filter(busy_planes(state), .data$side == .env$side, .data$mission == "reconnaissance") |> cleared(state = state)
    flown <- flown[get_mark(state, flight_key(flown$squadron, flown$target), "reported") == 0, ]
    map(unique(flown$squadron), \(squadron) order_of("reconnoitre_hex", squadron))
  },
  lay_mines = function(state, side) {
    flown <- filter(busy_planes(state), .data$side == .env$side, .data$mission == "mine", .data$armed > 0) |> cleared(state = state)
    map(unique(flown$squadron), \(squadron) order_of("lay_mines", squadron))
  },
  deliver_by_air = function(state, side) {
    flown <- filter(busy_planes(state), .data$side == .env$side, .data$mission == "transport") |> cleared(state = state)
    map(unique(flown$squadron), \(squadron) order_of("deliver_by_air", squadron, stores = 1))
  },
  chariot_attack = function(state, side) {
    planned <- get_mark(state, "chariot raid", "planned")
    here <- current_step(state)$key == if (state$options$air) "air missions" else "fleet"
    if (here && planned > 0 && stage_index(state) - planned == 7) list(order_of("chariot_attack")) else list()
  },
  return_planes = function(state, side) list(order_of("return_planes")),
  land_elsewhere = function(state, side) {
    flown <- filter(busy_planes(state), .data$side == .env$side, on_map(.data$base))
    held <- unique(combat_units(state, other_side(side))$hex)
    map(unique(flown$squadron[flown$base %in% held]), \(squadron) order_of("land_elsewhere", squadron))
  },
  recover_planes = function(state, side) {
    home <- filter(state$planes, .data$side == .env$side, is.na(.data$mission), !table_squadron(.data$squadron))
    names <- unique(home$squadron)
    names <- names[get_mark(state, names, "strafed on the ground") + get_mark(state, names, "shot down") > 0]
    map(names, \(squadron) order_of("recover_planes", squadron))
  },
  ready_planes = function(state, side) {
    now <- current_step(state)$key
    home <- filter(state$planes, .data$side == .env$side, is.na(.data$mission), .data$count > 0, !table_squadron(.data$squadron))
    home <- home[home$refitted < home$count | home$fuelled < home$count | home$armed < home$count, ]
    role <- get_mark(state, home$squadron, "role")
    home <- home[if (now == "strategic maintenance") role == 2 else role != 2, ]
    crews <- filter(active_units(state, side), .data$category == "sgsu")
    home <- home[!on_map(home$base) | home$base %in% crews$hex, ]
    if (state$options$logistics) home <- home[!on_map(home$base) | map_dbl(home$base, \(base) if (on_map(base)) usable_stock(state, base, side)$fuel else Inf) > 30, ]
    map(unique(home$squadron), \(squadron) order_of("ready_planes", squadron))
  },
  set_reserve = function(state, side) map(pick_some(fighting_units(state, side)$unit_id), \(id) order_of("set_reserve", id)),
  move_to_map = function(state, side) {
    if (side != "axis" || !"A2802" %in% state$map$hexes$hex) return(list())
    convoy <- current_step(state)$key == "truck convoy"
    waiting <- filter(active_units(state, side), !on_map(.data$hex), .data$hex %in% off_map_places | str_starts(.data$hex, "in transit"), is.na(.data$attached_to),
                      .data$cp_spent == 0, if (convoy) .data$category %in% c("truck", "replacement", "sgsu") else !.data$category %in% non_combat,
                      collapsed_may("move", .data$cohesion))
    if (!convoy) return(map(pick_some(waiting$unit_id, 3), \(id) order_of("off_map_move", id, "Nofilia")))
    # 8.84, 8.88: convoys bring supplies from the boxes to the map and go back empty for more.
    empty <- waiting$category == "truck" & !map_lgl(waiting$unit_id, \(id) state$options$logistics && laden(state, id))
    back <- empty & str_starts(waiting$hex, "in transit from Nofilia")
    waiting$goal <- if_else(back, transit_of(waiting$hex)$to, "Nofilia")
    waiting <- waiting[!empty | back | !state$options$logistics, ]
    pmap(waiting[pick_some(seq_len(nrow(waiting)), 8), c("unit_id", "goal")], \(unit_id, goal) order_of("off_map_move", unit_id, goal))
  },
  unstack = function(state, side) {
    orders <- list()
    for (hex in movement_overstacks(state)$hex) {
      here <- filter(free_units(state, side), .data$hex == .env$hex)
      for (id in here$unit_id[order(-here$stacking)]) {
        if (stack_ok(state, hex)) break
        # 9.25: where the points fit, the hex has too many units without points.
        points <- stack_points(state, hex, units = with_attached(state, id))
        if ((points > 0) == stack_fits(state, hex)) next
        way <- way_out(state, id)
        if (is.null(way)) next
        order <- order_of("move_unit", id, way$path, off_road = way$off_road)
        done <- carry_out(state, order)
        if (is.na(done$case)) orders <- c(orders, list(order))
        state <- done$state
      }
    }
    orders
  },
  move_unit = function(state, side) {
    units <- movers(state, side)
    if (state$options$logistics) units <- units[units$no_water == 0, ]
    budget <- \(id) min(state$options$play$budget, max(4, floor(unit_cpa(state, id) / 2)))
    # 8.23: after the first segment only units within two hexes of an enemy, released or in reserve move.
    if (nrow(units) > 0 && movement_segment(state, units[1, ])$later) units <- units[units$near_enemy | units$released | units$reserve == 1, ]
    foes <- combat_units(state, other_side(side))$hex
    for (id in pick_some(units$unit_id, 10)) {
      if (!can_run(state, id, min(budget(id), unit_cpa(state, id) - units$cp_spent[units$unit_id == id]))) next
      way <- way_to(state, id, if (stats::runif(1) < 0.6) foes, budget(id))
      if (!is.null(way)) return(list(order_of("move_unit", id, way$path, off_road = way$off_road)))
    }
    list()
  },
  react = function(state, side) {
    crews <- filter(active_units(state, side), get_mark(state, .data$unit_id, "exposed") == 1)
    if (nrow(crews) > 0) {
      foes <- filter(combat_units(state, other_side(side)), on_map(.data$hex))
      away <- setdiff(intersect(hex_neighbours(crews$hex[1]), state$map$hexes$hex), c(enemy_controlled(state, side), active_units(state, other_side(side))$hex))
      away <- away[map_lgl(away, \(hex) !any(hex_distance(rep(hex, nrow(foes)), foes$hex) <= 1))]
      if (length(away) > 0) return(list(order_of("react", crews$unit_id[1], pick_some(away), foes$unit_id[which.min(hex_distance(rep(crews$hex[1], nrow(foes)), foes$hex))])))
    }
    tried <- filter(active_units(state, side), .data$category == "raider", get_mark(state, .data$unit_id, "may react") == 1)
    seeker <- if (nrow(tried) > 0) fighting_units(state, other_side(side)) |> filter(.data$hex == tried$hex[1])
    if (nrow(tried) > 0 && nrow(seeker) > 0) {
      ways <- setdiff(intersect(hex_neighbours(tried$hex[1]), state$map$hexes$hex), active_units(state, other_side(side))$hex)
      if (length(ways) > 0) return(list(order_of("react", tried$unit_id[1], pick_some(ways), seeker$unit_id[1])))
    }
    near <- contacts(state, filter(free_units(state, side), !.data$engaged, !.data$category %in% c("truck", "sgsu", "raider", "replacement")), side)
    near <- near[map_lgl(near$unit_id, \(id) unit_mover(state, id) != "foot"), ]
    came <- filter(combat_units(state, other_side(side)), .data$moved_now)
    near <- near[near$foe_hex %in% came$hex, ]
    pair <- pick_row(near)
    if (nrow(pair) == 0) return(list())
    zones <- enemy_controlled(state, side)
    open <- setdiff(intersect(hex_neighbours(pair$hex), state$map$hexes$hex), c(zones, active_units(state, other_side(side))$hex))
    open <- open[map_lgl(open, \(hex) stack_ok(state, hex, stack_points(state, pair$hex, units = with_attached(state, pair$unit_id))))]
    if (length(open) == 0) return(list())
    list(order_of("react", pair$unit_id, pick_some(open), came$unit_id[came$hex == pair$foe_hex][1]))
  },
  react_supply_unit = function(state, side) {
    if (state$options$logistics) return(list())
    units <- filter(supply_units(state, side), !is.na(.data$name), on_map(.data$hex))
    units <- units[units$motorization >= map_dbl(units$kind, \(kind) supply_unit_limits(kind)$motorization), ]
    came <- filter(combat_units(state, other_side(side)), .data$moved_now, on_map(.data$hex))
    came <- came[supply_unit_reacts(map_dbl(came$unit_id, \(id) unit_cpa(state, id))), ]
    pairs <- list_rbind(map(seq_len(nrow(units)), \(i) tibble(name = units$name[i], kind = units$kind[i], hex = units$hex[i],
                                                             foe = came$unit_id[hex_distance(rep(units$hex[i], nrow(came)), came$hex) == 1])))
    pair <- pick_row(pairs)
    if (nrow(pair) == 0) return(list())
    open <- setdiff(intersect(hex_neighbours(pair$hex), state$map$hexes$hex), c(enemy_controlled(state, side), active_units(state, other_side(side))$hex))
    open <- open[map_lgl(open, \(hex) supply_stack_ok(state, hex, pair$kind) && all(path_cost(state$map, c(pair$hex, hex), "truck", state$weather, minefields_for(state, side))$allowed))]
    map(pick_some(open), \(hex) order_of("react_supply_unit", pair$name, hex, pair$foe))
  },
  off_map_move = function(state, side) {
    if (side != "axis" || stats::runif(1) > 0.2) return(list())
    here <- filter(movers(state, side), .data$hex == "A2802", .data$cp_spent == 0)
    map(pick_some(here$unit_id), \(id) order_of("off_map_move", id, "Tripolitania"))
  },
  supply_raider = function(state, side) {
    raiders <- filter(active_units(state, side), .data$category == "raider", on_map(.data$hex))
    raiders <- raiders[get_mark(state, raiders$unit_id, "raider fuel") == 0 | get_mark(state, raiders$unit_id, "raider water") == 0, ]
    wells <- state$map$hexes$hex[state$map$hexes$place %in% c("oasis", "bir")]
    dumps <- dumps_of(state, side)$hex
    if (state$options$logistics) {
      stocked <- map_lgl(raiders$hex, \(hex) hex %in% dumps && raider_supply_ok(usable_stock(state, hex, side)$ammunition, usable_stock(state, hex, side)$fuel))
      dry <- get_mark(state, raiders$unit_id, "raider water") == 0
      raiders <- raiders[stocked & get_mark(state, raiders$unit_id, "raider fuel") == 0 | dry & raiders$hex %in% wells, ]
    } else {
      raiders <- raiders[raiders$hex %in% c(wells, dumps), ]
    }
    map(raiders$unit_id, \(id) order_of("supply_raider", id))
  },
  move_raider = function(state, side) {
    raiders <- filter(active_units(state, side), .data$category == "raider", on_map(.data$hex), .data$cp_spent < raider_values()$cpa / 2)
    if (state$options$logistics) raiders <- raiders[get_mark(state, raiders$unit_id, "raider waits") == 0, ]
    me <- pick_row(raiders)
    if (nrow(me) == 0) return(list())
    foes <- unique(active_units(state, other_side(side))$hex)
    prey <- setdiff(c(dumps_of(state, other_side(side))$hex, convoy_units(state, other_side(side))$hex), combat_units(state, other_side(side))$hex)
    prey <- prey[on_map(prey)]
    if (state$options$logistics) {
      stores <- setdiff(dumps_of(state, side)$hex, foes)
      stocked <- stores[map_lgl(stores, \(hex) raider_supply_ok(usable_stock(state, hex, side)$ammunition, usable_stock(state, hex, side)$fuel))]
      wet <- stores[map_lgl(stores, \(hex) isTRUE(stock(state, hex, side)$water >= 1))]
      wells <- setdiff(state$map$hexes$hex[state$map$hexes$place %in% c("oasis", "bir")], foes)
      needs <- if (get_mark(state, me$unit_id, "raider water") == 0) c(wells, wet) else if (get_mark(state, me$unit_id, "raider fuel") == 0) stocked
      if (me$hex %in% needs) return(list())
      if (length(needs) > 0) prey <- needs
    }
    found <- reachable_hexes(state$map, me$hex, raider_values()$cpa / 2, foes, character(), raider_values()$moves_as, state$weather, cpa = raider_values()$cpa)
    found <- found[found$hex != me$hex, ]
    if (nrow(found) == 0) return(list())
    goal <- if (length(prey) > 0) found$hex[order(map_dbl(found$hex, \(hex) min(hex_distance(hex, prey))))][1] else pick_some(found$hex)
    path <- cheapest_path(state$map, me$hex, goal, raider_values()$cpa / 2, foes, character(), raider_values()$moves_as, state$weather, cpa = raider_values()$cpa)
    sas <- filter(active_units(state, side), .data$hex == me$hex, commando_kind(.data$name) %in% "SAS", .data$cp_spent == 0)$unit_id
    if (length(path) < 2) list() else if (length(sas) == 0 || str_detect(me$name, "Almasy")) list(order_of("move_raider", me$unit_id, path)) else list(order_of("move_raider", me$unit_id, path, with = sas[1]))
  },
  raid_hex = function(state, side) {
    raiders <- filter(active_units(state, side), .data$category == "raider", on_map(.data$hex))
    if (state$options$logistics) raiders <- raiders[get_mark(state, raiders$unit_id, "raider waits") == 0, ]
    guarded <- combat_units(state, other_side(side))$hex
    places <- bind_rows(tibble(hex = setdiff(dumps_of(state, other_side(side))$hex, guarded), target = "dump"),
                        tibble(hex = setdiff(convoy_units(state, other_side(side))$hex, guarded), target = "convoy"),
                        tibble(hex = setdiff(state$works$hex[state$works$kind == "pipeline" & state$works$side %in% other_side(side)], guarded), target = "pipeline"),
                        tibble(hex = setdiff(state$planes$base[state$planes$side != side & is.na(state$planes$mission) & state$planes$count > 0], guarded), target = "planes"))
    places <- places[on_map(places$hex) & !state$map$hexes$place[match(places$hex, state$map$hexes$hex)] %in% "major city", ]
    pairs <- list_rbind(map(seq_len(nrow(raiders)), \(i) mutate(places[hex_distance(rep(raiders$hex[i], nrow(places)), places$hex) <= 1, ], unit_id = raiders$unit_id[i])))
    pair <- pick_row(pairs)
    map(seq_len(nrow(pair)), \(i) order_of("raid_hex", pair$unit_id, pair$hex, pair$target))
  },
  sas_raid = function(state, side) {
    units <- filter(active_units(state, side), commando_kind(.data$name) %in% "SAS", on_map(.data$hex))
    fields <- state$works$hex[state$works$side != side & state$works$kind %in% air_facilities]
    units <- units[units$hex %in% setdiff(fields, combat_units(state, other_side(side))$hex), ]
    map(units$unit_id, \(id) order_of("sas_raid", id))
  },
  spot_raider = function(state, side) {
    raiders <- filter(active_units(state, other_side(side)), .data$category == "raider", on_map(.data$hex))
    pair <- pick_row(inner_join(select(fighting_units(state, side), "unit_id", "hex"), select(raiders, prey = "unit_id", "hex"), by = "hex", relationship = "many-to-many"))
    map(seq_len(nrow(pair)), \(i) order_of("spot_raider", pair$unit_id, pair$prey))
  },
  land_commandos = function(state, side) {
    units <- filter(active_units(state, side), !is.na(commando_kind(.data$name)), .data$cp_spent == 0, .data$light + .data$medium + .data$heavy == 0, is.na(.data$attached_to))
    base <- c("Alexandria", port_hexes("Alexandria"))
    units <- units[commando_kind(units$name) == "SAS" | (units$hex %in% base & turns_in_port(state, units$unit_id) >= 1), ]
    me <- pick_row(units)
    if (nrow(me) == 0) return(list())
    foes <- active_units(state, "axis")$hex
    fields <- setdiff(state$works$hex[state$works$side == "axis" & state$works$kind %in% air_facilities & on_map(state$works$hex)], controlled_hexes(state, "axis"))
    fields <- fields[hex_terrain(state$map, fields) %in% c("clear", "gravel", "desert")]
    if (commando_kind(me$name) == "SAS" && length(fields) > 0) return(list(order_of("land_commandos", me$unit_id, pick_some(fields), by = "air")))
    ships <- state$ships$hex[state$ships$type != "SG" & state$ships$current > 0 & map_lgl(state$ships$ship, \(ship) me$unit_id %in% commandos_aboard(state, ship))]
    coast <- setdiff(state$map$hexes$hex[state$map$hexes$coastal %in% TRUE & !state$map$hexes$terrain %in% "swamp" & state$map$hexes$hex %in% ships], foes)
    if (length(coast) == 0 || !me$hex %in% base) return(list())
    list(order_of("land_commandos", me$unit_id, pick_some(coast), by = "sea"))
  },
  reembark_commandos = function(state, side) {
    units <- filter(active_units(state, side), commando_kind(.data$name) %in% "Layforce", .data$hex %in% state$ships$hex, on_map(.data$hex))
    map(units$unit_id, \(id) order_of("reembark_commandos", id))
  },
  demolish_dump = function(state, side) {
    if (stats::runif(1) > 0.3) return(list())
    dumps <- dumps_of(state, side)$hex
    units <- filter(fighting_units(state, side), .data$hex %in% dumps, !.data$category %in% c("artillery", "anti-tank", "anti-air"))
    units <- units[get_mark(state, units$hex, "dump captured") > 0 | units$unit_id %in% contacts(state, units, side)$unit_id, ]
    units <- units[units$cp_spent + ceiling_safe(map_dbl(units$unit_id, \(id) unit_cpa(state, id)) / 3) <= map_dbl(units$unit_id, \(id) unit_cpa(state, id)), ]
    map(pick_some(units$unit_id), \(id) order_of("demolish_dump", id))
  },
  tow_captured = function(state, side) {
    taken <- filter(state$marks, .data$mark == "captured", str_starts(.data$subject, "vehicles "))
    if (nrow(taken) == 0) return(list())
    lots <- inner_join(tibble(hex = str_remove(taken$subject, "^vehicles "), unit_id = taken$value),
                       filter(state$vehicles, .data$status %in% c("broken down", "captured"), held_by(.env$state$vehicles) == .env$side), by = "hex", relationship = "many-to-many")
    lot <- pick_row(lots[lots$unit_id %in% active_units(state, side)$unit_id, ])
    if (nrow(lot) == 0) return(list())
    around <- setdiff(intersect(hex_neighbours(lot$hex), state$map$hexes$hex), c(active_units(state, other_side(side))$hex, enemy_controlled(state, side)))
    around <- around[map_lgl(around, \(hex) all(path_cost(state$map, c(lot$hex, hex), "truck", state$weather, minefields_for(state, side))$allowed))]
    map(pick_some(around), \(hex) order_of("tow_captured", lot$unit_id, lot$hex, lot$model, c(lot$hex, hex)))
  },
  move_prisoners_free = function(state, side) {
    held <- filter(state$prisoners, .data$side == .env$side, .data$points > 0, on_map(.data$hex))
    held <- pick_row(held[get_mark(state, held$hex, "prisoners taken") > 0, ])
    if (nrow(held) == 0) return(list())
    closed <- unique(c(active_units(state, other_side(side))$hex, enemy_controlled(state, side)))
    near <- setdiff(intersect(hex_neighbours(held$hex), state$map$hexes$hex), closed)
    near <- near[map_lgl(near, \(hex) hexes_within(state, held$hex, hex, prisoner_limits()$free_hexes, closed, "foot"))]
    exit <- if (side == "axis") "A2802" else "E1730"
    if (length(near) == 0) list() else list(order_of("move_prisoners_free", held$hex, near[which.min(hex_distance(near, rep(exit, length(near))))]))
  },
  siphon_fuel = function(state, side) {
    if (!state$options$logistics) return(list())
    rows <- state$supplies$kind == "wreck" & state$supplies$side == other_side(side) & state$supplies$fuel >= 1
    dry <- filter(fighting_units(state, side), .data$hex %in% state$supplies$hex[rows])
    dry <- dry[map_lgl(dry$unit_id, \(id) fuel_load(state, id) >= 1 + sum(state$supplies$fuel[state$supplies$holder %in% as.character(id)])), ]
    if (nrow(dry) > 0) return(map(pick_some(dry$unit_id), \(id) order_of("siphon_fuel", "vehicles", id, 1)))
    trucks <- convoy_units(state, side)
    trucks <- trucks[map_dbl(trucks$unit_id, \(id) cargo_of(state, id)[["fuel"]]) >= 1, ]
    trucks <- trucks[!trucks$hex %in% dumps_of(state, side)$hex & on_map(trucks$hex), ]
    pair <- pick_row(inner_join(select(filter(fighting_units(state, side), .data$category == "tank"), "unit_id", "hex"), select(trucks, from = "unit_id", "hex"), by = "hex",
                                relationship = "many-to-many"))
    map(seq_len(nrow(pair)), \(i) order_of("siphon_fuel", pair$from, pair$unit_id, 1))
  },
  draw_first = function(state, side) {
    if (!state$options$logistics || stats::runif(1) > 0.2) return(list())
    dumps <- state$supplies$hex[state$supplies$kind == "dump" & state$supplies$side == side & state$supplies$fuel > 0]
    units <- filter(fighting_units(state, side), .data$hex %in% dumps, .data$cp_spent == 0)
    map(pick_some(units$unit_id[get_mark(state, units$unit_id, "draws on dumps") == 0]), \(id) order_of("draw_first", id, "dump"))
  },
  treat_water = function(state, side) {
    wells <- state$map$hexes$hex[state$map$hexes$place %in% c("village", "bir")]
    spoiled <- state$works$hex[state$works$kind == "poisoned well"]
    units <- filter(free_units(state, side), .data$hex %in% wells, .data$cp_spent + 5 <= 10, !.data$category %in% c("truck", "sgsu"))
    foul <- units[units$hex %in% spoiled, ]
    if (nrow(foul) > 0) return(list(order_of("treat_water", foul$unit_id[1], "sweeten")))
    if (stats::runif(1) > 0.1) return(list())
    map(pick_some(units$unit_id), \(id) order_of("treat_water", id, "poison"))
  },
  claim_destroyed_tanks = function(state, side) {
    owner <- if_else(state$vehicles$nation == "Commonwealth", "commonwealth", "axis")
    tank <- is_tank(coalesce(weapons$class[match(state$vehicles$model, weapons$weapon)], ""))
    wrecks <- setdiff(state$vehicles$hex[state$vehicles$status == "destroyed" & owner != side & tank], combat_units(state, other_side(side))$hex)
    units <- filter(fighting_units(state, side), .data$hex %in% wrecks)
    units <- units[!duplicated(units$hex), ]
    map(units$unit_id, \(id) order_of("claim_destroyed_tanks", id, pick_some(c("capture", "eliminate"))))
  },
  recover_vehicles = function(state, side) {
    left <- filter(state$vehicles, .data$status == "abandoned")
    crew <- filter(free_units(state, side), .data$engineering, on_map(.data$hex))
    foes <- unique(combat_units(state, other_side(side))$hex)
    foes <- foes[on_map(foes)]
    out <- list()
    for (i in seq_len(nrow(left))) {
      near <- crew[hex_distance(crew$hex, rep(left$hex[i], nrow(crew))) == 1, ]
      near <- near[map_lgl(near$hex, \(hex) !any(hex_distance(c(hex, left$hex[i]), rep(foes, each = 2)) <= 1)), ]
      if (nrow(near) > 0) return(list(order_of("recover_vehicles", near$unit_id[1], left$hex[i], left$model[i])))
    }
    out
  },
  overrun_sgsu = function(state, side) {
    crews <- filter(active_units(state, other_side(side)), .data$category == "sgsu", on_map(.data$hex), !.data$hex %in% combat_units(state, other_side(.env$side))$hex)
    crews <- crews[map_lgl(crews$hex, \(hex) enemy_next_to(state, hex, other_side(side))), ]
    map(crews$unit_id, \(id) order_of("overrun_sgsu", id))
  },
  destroy_supply_units = function(state, side) {
    if (state$options$logistics) return(list())
    if (stats::runif(1) > 0.3) return(list())
    near <- contacts(state, fighting_units(state, side), side)$hex
    fresh <- filter(active_units(state, side), all(.data$cp_spent == 0), .by = "hex")$hex
    map(pick_some(intersect(intersect(supply_units(state, side)$hex, near), fresh)), \(hex) order_of("destroy_supply_units", hex, side))
  },
  emergency_flight_from = function(state, side) {
    home <- filter(state$planes, .data$side == .env$side, is.na(.data$mission), .data$count > 0, .data$fuelled > 0, on_map(.data$base))
    home <- home[map_lgl(home$base, \(base) enemy_next_to(state, base, side)), ]
    fields <- filter(state$works, .data$side == .env$side, .data$kind %in% air_facilities, .data$level > 0, on_map(.data$hex), !.data$hex %in% home$base)
    fields <- fields[!map_lgl(fields$hex, \(hex) enemy_next_to(state, hex, side)), ]
    out <- list()
    for (i in seq_len(nrow(home))) {
      fits <- fields[map_lgl(fields$kind, \(kind) facility_takes(home$plane[i], kind)), ]
      if (nrow(fits) > 0) out <- c(out, list(order_of("emergency_flight_from", home$squadron[i], fits$hex[which.min(hex_distance(rep(home$base[i], nrow(fits)), fits$hex))])))
    }
    out
  },
  move_supply_unit = function(state, side) {
    if (state$options$logistics || current_step(state)$key == "movement") return(list())
    units <- filter(supply_units(state, side), !is.na(.data$name), .data$kind != "dummy supply unit", on_map(.data$hex))
    units <- units[units$motorization >= map_dbl(units$kind, \(kind) supply_unit_limits(kind)$motorization) & get_mark(state, units$name, "moved in") == 0, ]
    me <- pick_row(units)
    if (nrow(me) == 0) return(list())
    cpa <- supply_unit_limits(me$kind)$cpa
    foes <- c(active_units(state, other_side(side))$hex, setdiff(controlled_hexes(state, other_side(side)), active_units(state, side)$hex))
    found <- reachable_hexes(state$map, me$hex, cpa / 2, foes, character(), "truck", state$weather, cpa = cpa)
    goals <- unique(fighting_units(state, side)$hex)
    if (nrow(found) == 0 || length(goals) == 0) return(list())
    goal <- found$hex[order(map_dbl(found$hex, \(hex) min(hex_distance(hex, goals))))][1]
    path <- cheapest_path(state$map, me$hex, goal, cpa / 2, foes, character(), "truck", state$weather, cpa = cpa)
    if (length(path) < 2) list() else list(order_of("move_supply_unit", me$name, path))
  },
  set_position = function(state, side) {
    if (nrow(state$combat) > 0 || any(str_detect(state$done, "^(barrage|anti-armor|assault) "))) return(list())
    guns <- filter(fighting_units(state, side), .data$category %in% c("artillery", "anti-air"))
    near <- contacts(state, guns, side)
    map(pick_some(unique(near$unit_id)), \(id) order_of("set_position", id, pick_some(c("forward", "back"))))
  },
  fire_barrage = function(state, side) {
    armed <- filter(state$strength, .data$toe > 0, .data$barrage > 0)$unit_id
    guns <- filter(fighting_units(state, side), .data$unit_id %in% armed, .data$reserve == 0)
    guns <- guns[map_lgl(guns$unit_id, \(id) may_fight(state, id, barrages = TRUE)), ]
    near <- contacts(state, with_ammunition(state, guns[guns$unit_id %in% contacts(state, guns, side)$unit_id, ]), side)
    pair <- pick_row(near)
    if (nrow(pair) == 0) return(list())
    foes <- filter(active_units(state, other_side(side)), .data$hex == pair$foe_hex, !.data$category %in% c("truck", "sgsu", "replacement"))
    foes <- foes$unit_id[map_lgl(foes$unit_id, \(id) barrage_target(state, unit_of(state, id)))]
    map(pick_some(foes), \(id) order_of("fire_barrage", pair$unit_id, id))
  },
  barrage_facility = function(state, side) {
    armed <- filter(state$strength, .data$toe > 0, .data$barrage > 0)$unit_id
    guns <- with_ammunition(state, filter(fighting_units(state, side), .data$unit_id %in% armed, .data$reserve == 0))
    guns <- guns[map_lgl(guns$unit_id, \(id) may_fight(state, id, barrages = TRUE)), ]
    places <- bind_rows(tibble(hex = state$works$hex[state$works$kind == "fortification" & state$works$level > 0 & state$works$side != side], facility = "fortification"),
                        tibble(hex = state$works$hex[state$works$kind %in% air_facilities & state$works$side != side], facility = "air facility"),
                        tibble(hex = dumps_of(state, other_side(side))$hex, facility = "dump"))
    pairs <- list_rbind(map(unique(guns$hex), \(hex) mutate(places[places$hex %in% hex_neighbours(hex), ], from = .env$hex)))
    pair <- pick_row(pairs)
    map(seq_len(nrow(pair)), \(i) order_of("barrage_facility", guns$unit_id[guns$hex == pair$from][1], pair$hex, pair$facility))
  },
  fire_at_ships = function(state, side) {
    if (side != "axis") return(list())
    ships <- filter(state$ships, .data$type != "SG", on_map(.data$hex))
    sg <- filter(state$ships, .data$type == "SG", !.data$fired, .data$current > 0)
    near <- ships$ship[map_lgl(ships$hex, \(hex) nrow(sg) > 0 && on_map(sg$hex[1]) && hex_distance(hex, sg$hex[1]) <= 1)]
    if (length(near) > 0) return(list(order_of("fire_at_ships", "San Giorgio", near[1])))
    guns <- filter(free_units(state, side), .data$hex %in% ships$hex, .data$category %in% c("artillery", "anti-air"))
    guns <- guns[map_lgl(guns$unit_id, \(id) {
      table <- filter(strength_in(state, id), .data$toe > 0, coalesce(.data$barrage, 0) > 0)
      nrow(table) > 0 && all(coastal_fire_ok(table$vulnerability, table$cpa))
    }), ]
    map(head(guns$unit_id, 1), \(id) order_of("fire_at_ships", id, ships$ship[match(guns$hex[1], ships$hex)]))
  },
  bombard_from_sea = function(state, side) {
    ship <- pick_row(filter(state$ships, (.data$type == "SG") == (.env$side == "axis"), .data$current > 0, on_map(.data$hex), !.data$fired))
    foes <- filter(combat_units(state, other_side(side)), on_map(.data$hex))
    if (nrow(ship) == 0 || ship_recalled(state, ship$ship)) return(list())
    far <- hex_distance(rep(ship$hex, nrow(foes)), foes$hex)
    able <- foes$unit_id[far <= 4 & map_dbl(far, \(d) if (d <= 4) ship_bombardment(ship$current, ship$type, d) else 0) > 0]
    map(pick_some(able), \(id) order_of("bombard_from_sea", ship$ship, id))
  },
  retreat_before_assault = function(state, side) {
    near <- contacts(state, filter(fighting_units(state, side), !.data$retreated), side)
    if (nrow(near) == 0 || stats::runif(1) > 0.5) return(list())
    id <- pick_some(near$unit_id)
    open <- retreat_before_assault_moves(state, id)
    weight <- stack_points(state, unit_of(state, id)$hex, units = with_attached(state, id))
    open <- filter(open, .data$hex %in% hex_neighbours(unit_of(state, .env$id)$hex))
    open <- open[map_lgl(open$hex, \(hex) stack_ok(state, hex, weight)), ]
    map(pick_some(open$hex), \(hex) order_of("retreat_before_assault", id, hex))
  },
  withdraw_unit = function(state, side) {
    if (!state$options$group %in% 5 || stats::runif(1) > 0.05) return(list())
    base <- c(hexes_of("Cairo"), hexes_of("Alexandria"), "Cairo", "Alexandria")
    units <- filter(free_units(state, side), .data$hex %in% base, .data$category %in% c("infantry", "tank", "artillery", "anti-tank"), .data$stacking >= 1)
    map(pick_some(units$unit_id), \(id) order_of("withdraw_unit", id, voluntary = TRUE))
  },
  return_unit = function(state, side) {
    away <- filter(state$marks, .data$mark == "withdrawn in game-turn", .data$value > 0)
    if (nrow(away) == 0 || stats::runif(1) > 0.05) return(list())
    map(pick_some(away$subject), \(id) order_of("return_unit", as.numeric(id)))
  },
  close_railway = function(state, side) if (stats::runif(1) > 0.1 || railway_closed(state)) list() else list(order_of("close_railway")),
  leave_vehicles = function(state, side) {
    units <- filter(fighting_units(state, side), !.data$retreated, !.data$pinned, on_map(.data$hex))
    marsh <- state$map$hexes$hex[state$map$hexes$terrain == "salt marsh"]
    units <- units[map_lgl(units$hex, \(hex) any(hex_neighbours(hex) %in% marsh)), ]
    if (nrow(units) == 0) return(list())
    near <- contacts(state, units, side)
    id <- pick_some(near$unit_id)
    if (length(id) == 0 || any(retreat_before_assault_moves(state, id)$hex != unit_of(state, id)$hex)) return(list())
    list(order_of("leave_vehicles", id, pick_some(intersect(hex_neighbours(unit_of(state, id)$hex), marsh))))
  },
  withhold_units = function(state, side) {
    units <- filter(fighting_units(state, side), .data$category %in% c("tank", "anti-tank"), !.data$retreated)
    near <- contacts(state, units, side)
    near <- near[map_dbl(near$unit_id, \(id) fired_toe(state, id)) == 0, ]
    map(pick_some(near$unit_id), \(id) order_of("withhold_units", id))
  },
  fire_anti_armor = function(state, side) {
    armed <- filter(state$strength, .data$toe > 0, .data$anti_armor > 0)$unit_id
    units <- filter(fighting_units(state, side), .data$unit_id %in% armed, !.data$retreated, .data$reserve == 0)
    units <- with_ammunition(state, units[!is_back(units) & !is_withheld(state, units$unit_id), ], "anti-armor")
    if (is_phasing(state, side)) units <- units[(!units$headquarters | leads_combat_units(state, units$unit_id)) & !map_lgl(units$unit_id, \(id) out_of_fuel(state, id)), ]
    near <- contacts(state, units, side)
    near <- near[!paste("anti-armor", side, near$foe_hex) %in% state$done, ]
    pair <- pick_row(near)
    map(seq_len(nrow(pair)), \(i) order_of("fire_anti_armor", near$unit_id[near$hex == pair$hex & near$foe_hex == pair$foe_hex], pair$foe_hex))
  },
  close_assault = function(state, side) {
    units <- filter(fighting_units(state, side), .data$reserve == 0, !.data$retreated)
    if (state$options$logistics) units <- units[units$no_water == 0, ]
    units <- units[!is_back(units) & !is_withheld(state, units$unit_id), ]
    units <- units[!units$headquarters | leads_combat_units(state, units$unit_id), ]
    units <- units[map_lgl(units$unit_id, \(id) may_fight(state, id, assault = TRUE) && !out_of_fuel(state, id)), ]
    near <- contacts(state, with_ammunition(state, units[units$unit_id %in% contacts(state, units, side)$unit_id, ], "assault"), side)
    pair <- pick_row(near)
    if (nrow(pair) == 0) return(list())
    ids <- near$unit_id[near$hex == pair$hex & near$foe_hex == pair$foe_hex]
    list(order_of("close_assault", ids, pair$foe_hex))
  },
  choose_player_a = function(state, side) {
    if (!side %in% state$clock$initiative || !is.na(state$clock$player_a) || stats::runif(1) > 0.3) list() else list(order_of("choose_player_a", other_side(side)))
  },
  repeat_movement = function(state, side) {
    held <- filter(active_units(state, side), .data$reserve > 0 | .data$released)
    if (nrow(held) == 0 || stats::runif(1) > 0.3) list() else list(order_of("repeat_movement"))
  },
  release_reserve = function(state, side) {
    held <- filter(active_units(state, side), .data$reserve > 0, is.na(.data$attached_to))
    map(pick_some(held$unit_id), \(id) order_of("release_reserve", id))
  },
  # 53.12, 54.16: the largest convoys go first and spread over the hexes in need.
  haul_supplies = function(state, side) {
    if (!state$options$logistics) return(list())
    trucks <- filter(convoy_units(state, side), on_map(.data$hex), .data$cp_spent == 0, !.data$moved_now)
    needy <- needy_hexes(state, side)
    rich <- rich_dumps(state, side)
    trucks$loaded <- map_lgl(trucks$unit_id, \(id) laden(state, id))
    trucks <- trucks[if_else(trucks$loaded, length(needy) > 0, length(rich) > 0 & !trucks$hex %in% rich), ]
    trucks <- trucks[order(-(trucks$light + trucks$medium + trucks$heavy), stats::runif(nrow(trucks))), ]
    open <- needy
    out <- list()
    for (i in seq_len(min(nrow(trucks), 12))) {
      if (length(open) == 0) open <- needy
      orders <- haul_orders(state, trucks[i, ], open, rich, needy)
      done <- list(state = state, case = NA_character_)
      for (order in orders) if (is.na(done$case)) done <- carry_out(done$state, order)
      if (length(orders) == 0 || !is.na(done$case)) next
      out <- c(out, orders)
      state <- done$state
      at <- state$units$hex[match(trucks$unit_id[i], state$units$unit_id)]
      if (trucks$loaded[i]) open <- open[-which.min(hex_distance(at, open))]
    }
    out
  },
  sail_coastal = function(state, side) {
    if (side != "axis" || !state$options$logistics) return(list())
    ships <- filter(state$supplies, .data$kind == "ship")
    ship <- pick_row(ships[get_mark(state, ships$holder, "ship cp") == 0 & get_mark(state, ships$holder, "carries unit") == 0, ])
    foes <- active_units(state, "commonwealth")$hex
    if (nrow(ship) == 1 && str_starts(ship$hex, "at sea")) {
      ends <- str_match(ship$hex, "^at sea from (.+) to (.+)$")[3:2]
      ends <- ends[map_lgl(ends, \(port) port_level(state, port) > 0 && !any(port_hexes(port) %in% foes))]
      return(map(head(ends, 1), \(port) order_of("sail_coastal", ship$holder, port)))
    }
    ports <- c("Tripoli", "Benghazi", "Derna", "Tobruk", "Bardia")
    open <- ports[map_lgl(ports, \(port) port_level(state, port) > 0 && !any(port_hexes(port) %in% foes))]
    here <- open[map_lgl(open, \(port) nrow(ship) == 1 && ship$hex %in% port_hexes(port))]
    if (nrow(ship) == 0 || length(open) < 2 || length(here) == 0) return(list())
    to <- pick_some(setdiff(open, here))
    kind <- pick_some(c("ammunition", "fuel", "stores"))
    tons <- supply_tons(kind == "ammunition", kind == "fuel", kind == "stores")
    amount <- floor(min(get_mark(state, ship$holder, "tonnage") / tons, stock_of_dumps(state, ship$hex, "axis")[[kind]] / 2, room_in_dump(state, port_hexes(to)[1], side)[[kind]]))
    list(order_of("sail_coastal", ship$holder, to, load = if (amount > 0) set_names(amount, kind), unload = amount > 0))
  },
  move_by_sea = function(state, side) {
    if (side != "commonwealth") return(list())
    units <- filter(free_units(state, side), .data$hex %in% port_hexes("Alexandria"), .data$cp_spent == 0, .data$stacking >= 1, .data$stacking <= 3, !.data$category %in% c("truck", "sgsu"))
    units <- units[!held_in_base(state, units$unit_id), ]
    if (any(port_hexes("Tobruk") %in% active_units(state, "axis")$hex)) return(list())
    map(pick_some(units$unit_id), \(id) order_of("move_by_sea", id))
  },
  # 20.44, 20.46: trained points go to a unit that needs them, in the truck convoy phase only. Points that still
  # train leave a full city hex for Helwan, the training place nearest to it (17.32).
  march_points = function(state, side) {
    spare <- filter(free_units(state, side), .data$category == "replacement", .data$cp_spent == 0)
    if (nrow(spare) == 0) return(list())
    lots <- state$strength[match(spare$unit_id, state$strength$unit_id), ]
    class <- if_else(lots$class %in% c("tank", "recce", "infantry"), lots$class, "gun")
    trained <- spare$training >= training_stages(class)
    crowded <- !map_lgl(spare$hex, \(hex) stack_ok(state, hex, 1))
    units <- filter(free_units(state, side), !.data$category %in% non_combat)
    units <- units[map_dbl(units$unit_id, \(id) sum(strength_in(state, id)$toe)) < units$max_toe, ]
    wanted <- map(seq_len(nrow(spare)), \(i) if (trained[i]) unique(units$hex[units$nation == spare$nation[i] & map_lgl(seq_len(nrow(units)), \(j) takes_points(state, units[j, ], lots[i, ]))]) else
      if (crowded[i] && side == "commonwealth") hexes_of("Helwan"))
    # 9.14, 20.46, 20.76: arrivals take room in Cairo and Alexandria, and points leave in the truck convoy phase only.
    cities <- if (side == "commonwealth") c(hexes_of("Cairo"), hexes_of("Alexandria"))
    blocking <- crowded & spare$hex %in% cities
    going <- which(blocking | lengths(wanted) > 0 & !map2_lgl(spare$hex, wanted, \(hex, goals) hex %in% goals))
    held <- unique(state$units$hex[state$units$active & on_map(state$units$hex)])
    orders <- list()
    going <- going[order(!crowded[going], stats::runif(length(going)))]
    for (i in c(going[blocking[going]], head(going[!blocking[going]], 6))) {
      if (blocking[i] && stack_ok(state, spare$hex[i], 2)) next
      points <- unit_cpa(state, spare$unit_id[i])
      reach <- legal_moves(state, spare$unit_id[i], points)
      reach <- reach[!reach$hex %in% held | map_lgl(reach$hex, \(hex) !hex %in% held || stack_ok(state, hex, ceiling(lots$toe[i] / 5))), ]
      way <- if (length(wanted[[i]]) > 0) way_to(state, spare$unit_id[i], wanted[[i]], points, reach)
      if (blocking[i] && (is.null(way) || tail(way$path, 1) %in% cities)) {
        way <- way_out(state, spare$unit_id[i], cities)
      }
      if (is.null(way)) next
      order <- order_of("move_unit", spare$unit_id[i], way$path, off_road = way$off_road)
      done <- carry_out(state, order)
      if (is.na(done$case)) orders <- c(orders, list(order))
      state <- done$state
    }
    orders
  },
  march_prisoners = function(state, side) {
    held <- pick_row(filter(state$prisoners, .data$side == .env$side, .data$points > 0, on_map(.data$hex)))
    if (nrow(held) == 0 || get_mark(state, held$hex, "prisoners marched") > 0) return(list())
    foes <- active_units(state, other_side(side))$hex
    found <- reachable_hexes(state$map, held$hex, prisoner_limits()$cpa, foes, character(), "foot", state$weather)
    found <- setdiff(found$hex, held$hex)
    if (length(found) == 0) return(list())
    exit <- if (side == "axis") "A2802" else "E1730"
    if (side == "axis" && held$hex == exit) return(list(order_of("march_prisoners", held$hex, "Sirte")))
    list(order_of("march_prisoners", held$hex, found[which.min(hex_distance(found, rep(exit, length(found))))]))
  },
  move_escapees = function(state, side) {
    gone <- pick_row(filter(state$prisoners, .data$side == paste("escaped from", other_side(.env$side)), .data$points > 0, on_map(.data$hex)))
    if (nrow(gone) == 0 || get_mark(state, gone$hex, "escapees moved") > 0) return(list())
    found <- reachable_hexes(state$map, gone$hex, prisoner_limits()$cpa, active_units(state, other_side(side))$hex, character(), "foot", state$weather)
    own <- active_units(state, side)$hex
    own <- unique(own[on_map(own)])
    if (nrow(found) == 0 || length(own) == 0) return(list())
    list(order_of("move_escapees", gone$hex, found$hex[order(map_dbl(found$hex, \(hex) min(hex_distance(hex, own))))][1]))
  },
  intercept_convoy = function(state, side) {
    raiders <- filter(active_units(state, side), .data$category == "raider", on_map(.data$hex))
    raiders <- raiders[get_mark(state, raiders$unit_id, "raider waits") == 0, ]
    prey <- filter(convoy_units(state, other_side(side)), on_map(.data$hex), !.data$hex %in% combat_units(state, other_side(.env$side))$hex)
    pairs <- list_rbind(map(seq_len(nrow(raiders)), \(i) tibble(unit_id = raiders$unit_id[i], prey = prey$unit_id[hex_distance(rep(raiders$hex[i], nrow(prey)), prey$hex) <= 2])))
    pair <- pick_row(pairs)
    map(seq_len(nrow(pair)), \(i) order_of("intercept_convoy", pair$unit_id, pair$prey))
  },
  rail_supplies = function(state, side) {
    if (!state$options$logistics || railway_closed(state)) return(list())
    if (side == "axis") return(if (current_step(state)$key %in% axis_rail_steps()) axis_train(state) else list())
    if (current_step(state)$key != "rail") return(list())
    rails <- rail_hexes(state)
    foes <- c(active_units(state, "axis")$hex, controlled_hexes(state, "axis"))
    rails <- setdiff(rails, foes)
    from <- intersect(c("E3613", "E3714", "E1730"), rails)[1]
    to <- intersect(dumps_of(state, side)$hex, setdiff(rails, from))
    if (is.na(from)) return(list())
    to <- to[get_mark(state, to, "dump built") > 0 & map_lgl(to, \(hex) rail_connected(state, from, hex))]
    if (length(to) == 0) return(list())
    to <- to[which.min(hex_xy(to)$x)]
    if (get_mark(state, paste("commonwealth railway", rail_direction(from, to)), "tons") > 0) return(list())
    kind <- pick_some(c("fuel", "stores", "ammunition"))
    amount <- floor(min(rail_capacity("commonwealth") / supply_tons(kind == "ammunition", kind == "fuel", kind == "stores"), room_in_dump(state, to, side)[[kind]], stock_of_dumps(state, from, side)[[kind]]))
    if (amount == 0) list() else list(order_of("rail_supplies", from, to, kind, amount))
  },
  rail_move = function(state, side) {
    if (side == "axis" && (get_mark(state, "axis", "rolling stock") == 0 || railway_closed(state) || !current_step(state)$key %in% axis_rail_steps())) return(list())
    if (side == "commonwealth" && current_step(state)$key != "rail") return(list())
    rails <- working_rails(state)
    own <- if (side == "axis") axis_rails(state) else c(rails$from, rails$to)
    rails <- filter(rails, .data$from %in% own, .data$to %in% own)
    units <- filter(free_units(state, side), .data$hex %in% c(rails$from, rails$to), .data$cp_spent == 0, !.data$category %in% c("truck", "sgsu"), .data$stacking <= 2,
                    get_mark(state, .data$unit_id, "held in base") == 0)
    me <- pick_row(units[!units$hex %in% controlled_hexes(state, other_side(side)), ])
    if (nrow(me) == 0) return(list())
    forward <- if (side == "axis") -1 else 1
    path <- me$hex
    for (i in 1:6) {
      here <- tail(path, 1)
      ahead <- setdiff(c(rails$to[rails$from == here], rails$from[rails$to == here]), path)
      ahead <- ahead[forward * hex_xy(ahead)$x < forward * hex_xy(here)$x]
      if (length(ahead) == 0) break
      path <- c(path, ahead[1])
    }
    if (length(path) < 2 || !stack_ok(state, tail(path, 1), stack_points(state, me$hex, units = me$unit_id))) list() else list(order_of("rail_move", me$unit_id, path))
  },
  rail_supply_units = function(state, side) {
    if (state$options$logistics || side != "commonwealth" || railway_closed(state)) return(list())
    rails <- rail_hexes(state)
    units <- filter(supply_units(state, side), !is.na(.data$name), .data$hex %in% rails, .data$kind == "supply unit")
    foes <- c(active_units(state, "axis")$hex, controlled_hexes(state, "axis"))
    to <- setdiff(rails, foes)
    if (nrow(units) == 0 || length(to) == 0) return(list())
    list(order_of("rail_supply_units", pick_some(units$name), to[which.min(hex_xy(to)$x)]))
  },
  buy_rolling_stock = function(state, side) {
    if (side != "axis" || !state$options$logistics || get_mark(state, "axis", "rolling stock") > 0) return(list())
    rails <- axis_rails(state)
    if (length(rails) < 5) return(list())
    bill <- rolling_stock_cost(1)
    paid <- rails[map_lgl(rails, \(hex) stock(state, hex, side)$stores >= bill$stores && usable_stock(state, hex, side)$fuel >= bill$fuel)]
    map(head(paid, 1), \(hex) order_of("buy_rolling_stock", hex, 1, length(rails)))
  },
  tow_vehicles = function(state, side) {
    nations <- if (side == "axis") c("German", "Italian") else "Commonwealth"
    broken <- filter(state$vehicles, .data$status == "broken down", .data$nation %in% nations, !.data$towed_stage,
                     str_detect(.data$hex, "^in tow") | on_map(.data$hex) & .data$hex %in% active_units(state, .env$side)$hex)
    one <- pick_row(broken)
    if (nrow(one) == 0) return(list())
    if (!on_map(one$hex) || side == "axis" && one$hex == "A2802") return(list(order_of("tow_vehicles", one$hex, one$model, "Tripoli", side)))
    around <- setdiff(intersect(hex_neighbours(one$hex), state$map$hexes$hex), c(active_units(state, other_side(side))$hex, enemy_controlled(state, side)))
    around <- around[map_lgl(around, \(hex) all(path_cost(state$map, c(one$hex, hex), "truck", state$weather, minefields_for(state, side))$allowed))]
    around <- around[map_lgl(around, \(hex) tow_heads_home(repair_distance(state, one$hex, side), repair_distance(state, hex, side)))]
    map(pick_some(around), \(hex) order_of("tow_vehicles", one$hex, one$model, c(one$hex, hex), side))
  },
  squadron_tow = function(state, side) {
    squads <- filter(active_units(state, side), .data$category == "tank recovery", on_map(.data$hex), get_mark(state, .data$unit_id, "towed") == 0)
    broken <- filter(state$vehicles, .data$status == "broken down", !str_detect(.data$model, " truck$"))
    pair <- pick_row(inner_join(select(squads, "unit_id", "hex"), select(broken, "hex", "model"), by = "hex", relationship = "many-to-many"))
    if (nrow(pair) == 0) return(list())
    around <- setdiff(intersect(hex_neighbours(pair$hex), state$map$hexes$hex), enemy_controlled(state, side))
    around <- around[map_lgl(around, \(hex) all(path_cost(state$map, c(pair$hex, hex), "truck", state$weather)$allowed))]
    around <- around[map_lgl(around, \(hex) tow_heads_home(repair_distance(state, pair$hex, side), repair_distance(state, hex, side)))]
    map(pick_some(around), \(hex) order_of("squadron_tow", pair$unit_id, pair$model, c(pair$hex, hex)))
  },
  repair_hex = function(state, side) {
    waiting <- state$vehicles$status %in% c("broken down", "captured", "destroyed") & on_map(state$vehicles$hex)
    waiting[waiting] <- !repair_rolled(state, state$vehicles$hex[waiting], state$vehicles[waiting, ], side, "field")
    broken <- unique(state$vehicles$hex[waiting])
    held <- setdiff(intersect(broken, active_units(state, side)$hex), controlled_hexes(state, other_side(side)))
    held <- held[map_lgl(held, \(hex) weather_effects(weather_over(state, hex))$field_repair)]
    held <- keep(held, \(hex) repairs_fit(state, hex, filter(state$vehicles, .data$hex == .env$hex, held_by(state$vehicles) == .env$side)))
    box <- filter(state$vehicles, .data$hex == "Tripoli", .data$status %in% c("broken down", "captured", "destroyed"), held_by(.env$state$vehicles) == .env$side)
    if (nrow(box) > 0 && any(!repair_rolled(state, "Tripoli", box, side, "major"))) held <- c(held, "Tripoli")
    map(held, \(hex) order_of("repair_hex", hex, side))
  },
  repair_vehicles = function(state, side) {
    broken <- filter(state$vehicles, .data$status == "broken down", !.data$towed_phase, !.data$towed_stage, .data$hex %in% active_units(state, .env$side)$hex)
    broken <- broken[!broken$hex %in% controlled_hexes(state, other_side(side)) & !repair_rolled(state, broken$hex, broken, side, "field"), ]
    broken <- broken[map_lgl(broken$hex, \(hex) weather_effects(weather_over(state, hex))$field_repair), ]
    one <- pick_row(broken[map_lgl(seq_len(nrow(broken)), \(i) repairs_fit(state, broken$hex[i], pick_rows(broken, i))), ])
    map(seq_len(nrow(one)), \(i) order_of("repair_vehicles", one$hex, one$model, side = side))
  },
  send_patrol = function(state, side) {
    fought <- get_mark(state, side, "anti-armor made") + get_mark(state, side, "assault made") > 0
    units <- filter(fighting_units(state, side), .data$cohesion > -8)
    if (state$options$logistics) units <- with_ammunition(state, units)
    if (fought || nrow(units) == 0) return(list())
    foes <- setdiff(unique(active_units(state, other_side(side))$hex), state$marks$subject[state$marks$mark == "bombarded"])
    foes <- foes[on_map(foes)]
    units <- units[map_dbl(units$unit_id, \(id) sum(patrol_points(state, id))) > 0, ]
    pairs <- list_rbind(map(seq_len(nrow(units)), \(i) tibble(unit_id = units$unit_id[i], from = units$hex[i], hex = foes[hex_distance(rep(units$hex[i], length(foes)), foes) <= 3])))
    pair <- pick_row(pairs)
    if (nrow(pair) == 0 || get_mark(state, pair$from, "patrol points sent") >= 2 || get_mark(state, pair$hex, "patrol points received") >= 3) return(list())
    storm <- map_lgl(c(pair$from, pair$hex), \(hex) weather_effects(weather_over(state, hex))$patrols)
    if (all(storm)) list(order_of("send_patrol", pair$unit_id, pair$hex, 1)) else list()
  }
)

pool_site <- function(state, pool, first = character(), fits = NULL, anywhere = TRUE) {
  side <- pool$side
  own <- unique(c(combat_units(state, side)$hex, dumps_of(state, side)$hex))
  fields <- state$works$hex[state$works$kind %in% air_facilities & state$works$side == side]
  towns <- state$map$hexes$hex[state$map$hexes$place %in% c("major city", "village")]
  whole <- area_hexes(state, pool)
  if (pool$special %in% "air facility") fits <- intersect(fits %||% fields, fields)
  sites <- unique(c(intersect(c(own, fields, towns), whole), unlist(setup_area(pool$area)$hexes)))
  sites <- setdiff(sites[on_map(sites)], active_units(state, other_side(side))$hex)
  if (pool$area %in% boxes) return(pool$area)
  if (!is.null(fits)) sites <- intersect(sites, fits)
  sites <- pick_some(sites, length(sites))
  others <- if (anywhere) setdiff(whole, c(sites, active_units(state, other_side(side))$hex)) else character()
  if (!is.null(fits)) others <- intersect(others, fits)
  detect(c(sites[order(!sites %in% first)], pick_some(others, length(others))), \(hex) isTRUE(pool_hex_ok(state, pool, hex))) %||% character()
}

minefield_ground <- function(map) {
  kinds <- distinct(map$hexes, .data$terrain, .data$place)
  fit <- map_lgl(seq_len(nrow(kinds)), \(i) construction_site_ok("minefield", kinds$terrain[i], kinds$place[i]))
  semi_join(map$hexes, kinds[fit, ], by = c("terrain", "place"))$hex
}

# The hexes worth trying for a pool: the whole map where its area is not a list, a circle or a set of maps.
area_hexes <- function(state, pool) {
  area <- setup_area(pool$area)
  hexes <- state$map$hexes$hex
  if (str_detect(coalesce(pool$special, ""), "^or maps")) {
    free <- stringr::str_match_all(pool$special, "([A-E]) (\\d+)")[[1]]
    open <- free[get_mark(state, paste(pool$side, pool$pool, free[, 2]), "free sites") < as.numeric(free[, 3]), 2]
    return(hexes[str_sub(hexes, 1, 1) %in% open])
  }
  switch(area$kind,
    within = hexes[reduce(map(area$centre, \(centre) hex_distance(hexes, centre)), pmin) <= area$radius],
    maps = hexes[str_sub(hexes, 1, 1) %in% area$maps],
    hex = ,
    hexes = area$hexes,
    hexes
  )
}

# The orders for the first pool that can be placed now: one pool without a place does not hold up the others.
first_pool <- function(pools, orders) {
  for (i in seq_len(nrow(pools))) {
    found <- orders(pools[i, ])
    if (length(found) > 0) return(found)
  }
  list()
}

starting_loads <- function(state) {
  units <- filter(state$units, .data$active, .data$medium + .data$heavy > 0, .data$category != "sgsu")
  convoys <- filter(units, .data$category == "truck", .data$medium + .data$heavy >= 30)
  convoys <- convoys[map_lgl(convoys$hex, \(hex) supply_stack_ok(state, hex, "supply unit")), ]
  if (nrow(convoys) > 0) {
    me <- convoys[1, ]
    field <- state$options$air && air_facility_at(state, me$hex, me$side)
    return(list(order_of("load_starting_points", me$unit_id, depot = field && me$medium + me$heavy >= 50 && supply_stack_ok(state, me$hex, "depot"))))
  }
  units <- units[units$category != "truck" & get_mark(state, units$unit_id, "starting ammunition") + get_mark(state, units$unit_id, "starting fuel") == 0, ]
  id <- detect(units$unit_id, \(id) empty_points(state, id) >= 1)
  if (is.null(id)) return(list())
  points <- empty_points(state, id)
  list(order_of("load_starting_points", id, ammunition = points %/% 2, fuel = attached_point_load(points - points %/% 2, "fuel")))
}

convoy_orders <- function(state, sails) {
  limit <- convoy_tonnage_rolled(state, sails)
  lanes <- filter(convoy_lanes(sails), .data$port != "Bizerta")
  foes <- active_units(state, "commonwealth")$hex
  lanes <- lanes[map_lgl(lanes$port, \(port) !any(port_hexes(port) %in% foes)), ]
  if (is.na(limit) || nrow(lanes) == 0) return(list())
  lanes <- lanes[!duplicated(lanes$port), ]
  booked <- state$convoys[state$convoys$turn == sails, ]
  room <- map_dbl(lanes$port, \(port) 3 * port_tons(state, port, sails) - sum(booked$tons[booked$lane %in% convoy_lanes(sails)$lane[convoy_lanes(sails)$port == port]]))
  left <- limit - convoy_replacement_tons(state, sails) - sum(booked$tons)
  out <- list()
  for (i in seq_len(nrow(lanes))) {
    tons <- floor(min(left, room[i]))
    if (tons < 100) next
    left <- left - tons
    out <- c(out, list(order_of("plan_convoy", lanes$lane[i], ammunition = floor(0.4 * tons / 4), fuel = floor(0.4 * tons * 8), stores = floor(0.2 * tons), turn = sails)))
  }
  out
}

setup_orders <- list(
  convoys = function(state) {
    for (sails in convoys_before_play(state)) {
      if (is.na(convoy_tonnage_rolled(state, sails))) return(list(order_of("roll_convoy_tonnage", turn = sails)))
      orders <- convoy_orders(state, sails)
      if (length(orders) > 0) return(orders)
    }
    list()
  },
  replacements = function(state) {
    for (nation in c("German", "Italian", "Commonwealth")) {
      for (due in replacements_before_play(state, nation)) {
        rolled <- paste("production rolled for", due - replacement_lead("Commonwealth"))
        if (nation == "Commonwealth" && get_mark(state, "commonwealth", rolled) == 0) return(list(order_of("roll_production", arrival = due)))
        listed <- replacement_limits(nation, due - replacement_lead(nation))
        if (nrow(listed) > 0 && !any(state$pool$arrives_turn == due & state$pool$nation == nation & !state$pool$item %in% c("Infantry", "Light trucks", "Medium trucks", "Heavy trucks"))) {
          return(map(pick_some(setdiff(listed$item, "Infantry"), 2), \(item) order_of("plan_replacements", nation, item, 1, arrival = due)))
        }
      }
    }
    list()
  },
  works = function(state) {
    pools <- filter(state$setup_pools, !.data$kind %in% c("dump", "supplies", "trucks", "first line", "supply unit", "depot"), .data$real + .data$dummy > 0)
    first_pool(pools, \(pool) {
      coast <- if (pool$kind %in% c("flying boat basin", "alighting area")) state$map$hexes$coastal %in% TRUE else TRUE
      taken <- state$works$hex[state$works$kind %in% c(pool$kind, paste("dummy", pool$kind))]
      free <- setdiff(state$map$hexes$hex[coast], taken)
      if (pool$kind == "minefield") free <- intersect(free, c(minefield_ground(state$map), setup_area(pool$area)$hexes))
      map(pool_site(state, pool, fits = free), \(hex) order_of("place_setup_work", pool$side, pool$pool, hex, dummy = pool$real < 1))
    })
  },
  pools = function(state) {
    supplies <- c("ammunition", "fuel", "stores", "water")
    # 63.45: four real dumps on map D leave three for the other supplies, none with more than a third of them.
    pools <- state$setup_pools |>
      filter(.data$kind == "dump") |>
      mutate(real = case_when(
        .data$case != "63.45" ~ .data$real,
        rowSums(pick(all_of(.env$supplies))) == 0 ~ 0,
        .data$pool == "map D dumps" ~ pmin(.data$real, 4 - get_mark(state, "axis ten dumps", "real")),
        TRUE ~ .data$real)) |>
      filter(.data$real + .data$dummy > 0)
    first_pool(pools, \(pool) {
      fields <- state$works$hex[state$works$kind %in% air_facilities]
      if (pool$real < 1) return(map(pool_site(state, pool, fits = setdiff(state$map$hexes$hex, fields)), \(hex) order_of("place_setup_dump", pool$side, pool$pool, hex, dummy = TRUE)))
      whole <- pool$real == 1 && is.na(pool$max_pct) && is.na(pool$min_pct)
      part <- floor(unlist(pool[supplies]) / pool$real)
      amounts <- if (whole) list() else as.list(part)
      taken <- get_mark(state, paste(pool$side, pool$pool, state$map$hexes$hex), "dump placed") > 0
      map(pool_site(state, pool, fits = state$map$hexes$hex[!taken]), \(hex) do.call(order_of, c(list("place_setup_dump", pool$side, pool$pool, hex), amounts)))
    })
  },
  supply_units = function(state) {
    pools <- filter(state$setup_pools, .data$kind %in% c("supply unit", "depot"), .data$real + .data$dummy > 0) |>
      arrange(!.data$special %in% "air facility")
    first_pool(pools, \(pool) {
      dummy <- pool$real < 1
      kind <- if (dummy) "dummy supply unit" else pool$kind
      full <- state$map$hexes$hex[state$map$hexes$hex %in% state$supplies$hex]
      full <- full[!map_lgl(full, \(hex) supply_stack_ok(state, hex, kind) && get_mark(state, paste(pool$side, pool$pool, hex), "supply units placed") < pool$per_hex)]
      if (pool$special %in% "four in the rear" && get_mark(state, paste(pool$side, pool$pool), "supply units in the rear") > 3) full <- union(full, state$map$hexes$hex[str_sub(state$map$hexes$hex, 1, 1) != "D"])
      map(pool_site(state, pool, fits = setdiff(state$map$hexes$hex, full)), \(hex) order_of("place_setup_supply_unit", pool$side, pool$pool, hex, dummy = dummy))
    })
  },
  supplies = function(state) {
    supplies <- c("ammunition", "fuel", "stores", "water")
    pools <- filter(state$setup_pools, .data$kind == "supplies", rowSums(pick(all_of(.env$supplies))) > 0)
    first_pool(pools, \(pool) {
      bases <- unique(state$planes$base[state$planes$side == pool$side])
      left <- unlist(pool[supplies])
      part <- pmin(left, ceiling(get_mark(state, paste(pool$side, pool$pool, supplies), "pool total", left) / 4))
      map(pool_site(state, pool, bases), \(hex) do.call(order_of, c(list("place_setup_dump", pool$side, pool$pool, hex), as.list(pmin(left, part)))))
    })
  },
  trucks = function(state) {
    pools <- filter(state$setup_pools, .data$kind == "trucks", .data$light + .data$medium + .data$heavy > 0)
    first_pool(pools, \(pool) {
      dumps <- dumps_of(state, pool$side)$hex
      left <- unlist(pool[c("light", "medium", "heavy")])
      part <- pmin(left, ceiling(left / 4), c(10, 30, 10))
      if (sum(part) == 0) part <- left
      if (!state$options$logistics) return(map(pool_site(state, pool, supply_units(state, pool$side)$hex, anywhere = FALSE), \(hex) order_of("place_setup_trucks", pool$side, pool$pool, hex, unname(part))))
      map(pool_site(state, pool, dumps, anywhere = FALSE), \(hex) order_of("place_setup_trucks", pool$side, pool$pool, hex, unname(part), cargo_plan(part, c(ammunition = Inf, fuel = Inf, stores = Inf, water = Inf))))
    })
  },
  first_line = function(state) {
    pools <- filter(state$setup_pools, .data$kind == "first line", .data$light + .data$medium + .data$heavy > 0)
    units <- filter(state$units, .data$active, .data$nation == "Italian", on_map(.data$hex), !.data$category %in% c("truck", "sgsu"))
    if (nrow(pools) == 0 || nrow(units) == 0) return(list())
    left <- unlist(pools[1, c("light", "medium", "heavy")])
    list(order_of("setup_trucks", "pool", pick_some(units$unit_id), unname(pmin(left, ceiling(left / 4)))))
  },
  upgrades = function(state) {
    if (!state$options$group %in% 4) return(list())
    units <- filter(state$units, .data$active, .data$category %in% c("infantry", "anti-tank", "artillery", "recce", "headquarters"))
    done <- which(get_mark(state, units$unit_id, "upgraded at start") > 0)
    units <- units[seq_len(nrow(units)) > max(done, 0), ]
    id <- detect(units$unit_id, \(id) {
      change <- start_upgrade(state, unit_of(state, id))
      !is.null(change) && get_mark(state, unit_of(state, id)$side, paste("start upgrade", change$kind)) < change$most
    })
    if (is.null(id)) list() else list(order_of("upgrade_at_start", id))
  },
  loads = function(state) {
    if (!state$options$logistics) return(starting_loads(state))
    units <- filter(state$units, .data$active, on_map(.data$hex), !.data$category %in% c("truck", "sgsu", "infantry", "engineer"),
                    .data$light + .data$medium + .data$heavy > 0, !.data$unit_id %in% state$supplies$holder)
    if (nrow(units) == 0) return(list())
    trucks <- c(units$light[1], units$medium[1], units$heavy[1])
    list(order_of("setup_load", units$unit_id[1], cargo_plan(trucks, c(ammunition = Inf, fuel = Inf, stores = Inf, water = Inf), c(ammunition = 0.35, fuel = 0.25, stores = 0.2, water = 0.2))))
  },
  planes = function(state) {
    waiting <- if (state$options$air) filter(setup_planes(state), .data$left > 0)
    if (is.null(waiting) || nrow(waiting) == 0) return(list())
    row <- waiting[1, ]
    fields <- filter(state$works, .data$kind %in% air_facilities, .data$side == row$side, .data$level > 0)
    fields <- fields[map_lgl(fields$kind, \(kind) facility_takes(row$plane, kind)), ]
    bases <- unique(c(fields$hex, if (row$side == "axis") c("Sicily", "Tripoli") else off_map_fields))
    bases <- bases[map_dbl(bases, \(base) base_room(state, base, row$side)) > 0]
    bases <- bases[map_lgl(bases, \(base) nrow(setup_rows(state, row$side, row$plane, base)) > 0)]
    heavy <- row$plane %in% c("He. 111", "Ju. 88D", "Fw. 200 C")
    bombers <- if (state$clock$turn >= 35) "Crete" else "Sicily"
    near <- if (heavy && nrow(setup_rows(state, "axis", row$plane, bombers)) > 0) bombers else if (any(on_map(bases))) bases[on_map(bases)] else bases
    map(pick_some(near), \(base) order_of("place_setup_planes", row$side, row$plane, base))
  },
  ships = function(state) list()
)

#' Players of a simulated game
#'
#' [simulate_game()] asks a player for its orders in every step of the sequence
#' of play. `game_actions()` lists the actions of the package that a player may
#' order, the step each belongs to, which side gives it (`"phasing"`, `"other"`,
#' `"both"` or one side), and whether the order may be given more than once in
#' the step. An action is the name of the function that carries it out, but for a
#' few that stand for a choice between others, such as `"haul_supplies"`, which a
#' player answers with orders to load, move and unload. `play_step()` plays the current step: for each action of the step it
#' asks the player, carries the orders out and counts them. An order that a rule
#' refuses leaves the game as it was and is counted with the case that refused it.
#' `play_step()` does not go on to the next step, [advance()] does.
#'
#' A player is a function of a game, the name of an action and a side. It returns
#' a list of orders, each a list with `action` and `arguments`, or an empty list.
#' `random_player()` picks among what looks possible at random. It plays by the
#' rules and not well: it has no aim beyond the step.
#'
#' `setup_player()` places at random what the set-up of a scenario leaves to the
#' players and [place_setup()] does not cover: dumps, supplies at air facilities,
#' trucks and their loads, works, planes and ships (59.2 to 59.5).
#'
#' @section Units out of play:
#' An order that names a unit that is eliminated, withdrawn or not yet in play is refused
#' (19.62), and so is such a unit as the target of a barrage or of a bombardment from the sea
#' (12.22). The functions that bring a unit back, `return_unit()`, `return_squadron()`,
#' `rebuild_headquarters()` and `absorb_replacements()`, take the units they bring back.
#'
#' @param state A game; for `setup_player()` one started with [scenario_game()].
#' @param player A function such as `random_player()`.
#' @param tries How often the orders that may repeat are asked for; with `Inf` until
#'   the player gives no more.
#' @param stream `NULL`, or an environment with a `seed` from which the choices are
#'   drawn, so that they do not change the dice.
#' @param action Name of an action in `game_actions()`.
#' @param side Side.
#'
#' @returns `game_actions()` a tibble; `random_player()` a list of orders;
#'   `play_step()` and `setup_player()` a list with `state`, the game, and `tally`,
#'   one row for each order with the case that refused it, `NA` if it was played.
#' @family scenarios
#' @export
#' @examples
#' game_actions()
#' game <- game_new(example_map(), strict = FALSE) |>
#'   add_custom_unit("1 Test", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4)) |>
#'   advance_to("movement")
#' random_player(game, "move_unit", "commonwealth")
#' # A player that moves one unit to a fixed hex and orders nothing else
#' east <- function(state, action, side) {
#'   if (action != "move_unit" || side != "commonwealth") return(list())
#'   list(list(action = "move_unit", arguments = list("1 Test", "C2003")))
#' }
#' play_step(game, player = east, tries = 1)$tally
#' set_up <- setup_player(scenario_game("Graziani's Offensive", logistics = TRUE))
#' dplyr::count(set_up$tally, action, case)
game_actions <- function() mutate(step_plan, repeated = .data$action %in% repeated_actions)

#' @rdname game_actions
#' @export
setup_player <- function(state, stream = NULL) {
  tally <- list()
  for (part in names(setup_orders)) {
    refused <- 0
    repeat {
      orders <- with_stream(stream, setup_orders[[part]](state))
      if (length(orders) == 0 || refused >= 20) break
      done <- carry_out(state, orders[[1]])
      refused <- if (is.na(done$case)) 0 else refused + 1
      state <- done$state
      tally[[length(tally) + 1]] <- list(step = "set-up", action = orders[[1]]$action, case = done$case, why = done$why %||% NA_character_)
    }
  }
  if (state$options$air) state <- assign_setup_pilots(state)
  list(state = state, tally = bind_rows(tally))
}

sides_of <- function(state, who) {
  phasing <- phasing_side(state)
  switch(who, both = c("axis", "commonwealth"), engine = NA_character_, phasing = phasing, other = other_side(phasing), who)
}

#' @rdname game_actions
#' @export
random_player <- function(state, action, side) {
  local_rulings(state)
  orders <- random_orders[[action]](state, side)
  if (action %in% stack_actions && length(orders) > 0 && !keeps_stacks(state, orders)) list() else orders
}

stack_actions <- c("absorb_replacements", "attach_unit", "detach_unit", "detach_together", "return_guards", "rebuild_headquarters", "form_battle_group", "form_raiders", "form_guards", "split_trucks")

# 59.2, F160 A: a stack that the printed set-up puts over the limit stands, also before play begins.
crowded_hexes <- function(state) {
  if (get_mark(state, "game", "setup open") > 0 && get_mark(state, "game", "started") == 0 && ruling_or("F160", "A") == "A") state <- mark_setup_stacks(state)
  state <- lapsed_setup_stacks(state)
  over <- overstacked(state)$hex
  over[is.na(get_mark(state, over, setup_stack, NA))]
}

keeps_stacks <- function(state, orders) {
  after <- reduce(orders, \(game, order) carry_out(game, order)$state, .init = state)
  all(crowded_hexes(after) %in% crowded_hexes(state))
}

stack_fits <- function(state, hex) stack_points(state, hex) <= stacking_limit(hex_terrain(state$map, hex))

# 9.31: a unit that has to leave its hex takes a hex in reach at random, and the nearest ones with room if that fails.
way_out <- function(state, id, closed = NULL) {
  points <- detect(seq(floor(unit_cpa(state, id)), 0), \(cp) can_run(state, id, cp))
  if (is.null(points)) return(NULL)
  reach <- filter(legal_moves(state, id, points), !.data$hex %in% closed)
  weight <- stack_points(state, unit_of(state, id)$hex, units = with_attached(state, id))
  room <- keep(reach$hex[order(reach$cp)], \(hex) stack_ok(state, hex, weight))
  if (weight == 0) room <- keep(room, \(hex) !hex %in% state$units$hex || stack_ok(set_units(state, id, hex = hex), hex))
  for (hex in unique(c(pick_some(room, 5), head(room, 40)))) {
    way <- way_to(state, id, hex, points, reach)
    if (!is.null(way)) return(way)
  }
  NULL
}

carry_out <- function(state, order) {
  run <- get(order$action, envir = asNamespace("sandfront"), mode = "function")
  tryCatch(
    list(state = do.call(run, c(list(state), order$arguments)), case = NA_character_),
    rule_violation = function(refused) list(state = state, case = refused$case, why = conditionMessage(refused))
  )
}

#' @rdname game_actions
#' @export
play_step <- function(state, player = random_player, tries = 3, stream = NULL) {
  local_rulings(state)
  now <- current_step(state)
  plan <- step_plan[step_plan$step == now$key, ]
  if (identical(state$options$play$combat, FALSE)) plan <- plan[!plan$action %in% combat_actions, ]
  tally <- list()
  for (i in seq_len(nrow(plan))) {
    for (side in sides_of(state, plan$who[i])) {
      attempt <- 0
      while (attempt < if (plan$action[i] %in% repeated_actions) tries else 1) {
        attempt <- attempt + 1
        orders <- with_stream(stream, player(state, plan$action[i], side))
        if (length(orders) == 0) break
        for (order in orders) {
          done <- carry_out(state, order)
          state <- done$state
          tally[[length(tally) + 1]] <- list(step = now$key, action = order$action, case = done$case, why = done$why %||% NA_character_)
          if (!is.na(done$case)) break
        }
      }
    }
  }
  list(state = state, tally = bind_rows(tally))
}

with_stream <- function(stream, code) {
  if (is.null(stream)) return(code)
  dice <- get(".Random.seed", envir = globalenv())
  assign(".Random.seed", stream$seed, envir = globalenv())
  on.exit({
    stream$seed <- get(".Random.seed", envir = globalenv())
    assign(".Random.seed", dice, envir = globalenv())
  })
  force(code)
}
