case_of <- function(expr) tryCatch({ expr; NA_character_ }, rule_violation = function(refused) refused$case)
at_movement <- function(game, side = "commonwealth") {
  game <- advance_to(game, "movement")
  if (side %in% sandfront:::phasing_side(game)) game else advance_to(advance(game), "movement")
}

test_that("49.17: fuel is taken from abandoned and broken down enemy vehicles, not from destroyed ones", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Pz", "German", "C2005", strength_of("Pz III H", 5))
  wreck <- function(status) {
    game$vehicles <- tibble::tibble(hex = "C2005", nation = "Commonwealth", holder = "commonwealth", model = "medium truck", status = status, toe = 3, towed_stage = FALSE, towed_phase = FALSE)
    sandfront:::put_supplies(game, "C2005", "commonwealth", "wreck", "broken down trucks", fuel = 40)
  }
  done <- siphon_fuel(wreck("broken down"), "vehicles", "Pz", fuel = 30)
  expect_equal(done$supplies$fuel[done$supplies$kind == "wreck"], 10)
  expect_equal(done$supplies$fuel[done$supplies$kind == "load"], 30)
  expect_equal(done$units$cp_spent[1], 3)
  expect_equal(case_of(siphon_fuel(wreck("destroyed"), "vehicles", "Pz", fuel = 30)), "49.17")
  expect_equal(case_of(siphon_fuel(wreck("abandoned"), "vehicles", "Pz", fuel = 41)), "49.17")
})

test_that("20.14: the Layforce commandos arrive in Alexandria, others in Cairo", {
  game <- game_new(example_map(), turn = 19, stage = 2, strict = FALSE)
  layforce <- order_of_battle$unit_id[grepl("Special Service", order_of_battle$name)]
  landed <- arrive(advance_to(game, "arrival"))
  expect_true(landed$units$hex[landed$units$unit_id == layforce] %in% c("E3613", "E3714"))
})

test_that("34.82: more ground support units than printed counters need planes off the map", {
  game <- game_new(example_map(), air = TRUE, strict = FALSE) |>
    add_planes("Bf. 109E", 400, "C2002", "German", "JG 27")
  units <- game$units
  for (i in 1:38) game <- add_custom_unit(game, paste("SGSU", i), "German", "Tripoli", category = "sgsu")
  expect_equal(case_of(add_sgsu(game, "JG 27", "C2002", "German")), "34.82")
  game <- add_planes(game, "Ju. 88C", 180, "Sicily", "German", "LG 1")
  expect_equal(sum(add_sgsu(game, "JG 27", "C2002", "German")$units$category == "sgsu"), 39)
})

test_that("32.65: replacement points sail with an abstract convoy and share its losses", {
  game <- game_new(example_map(), turn = 41, strict = FALSE) |> sandfront:::set_mark("axis", "supply units due 42", 3, "game")
  game$pool <- tibble::tibble(nation = c("Italian", "German", "German", "German"), item = c("CV 33", "Pz II F", "Pz III J", "Pz IV F2"), points = c(1, 2, 2, 2),
                              arrives_turn = 42, arrived = FALSE)
  game <- plan_abstract_convoy(advance_to(game, "convoy schedule"), 2, supply_units = 3)
  game$clock$turn <- 42
  game$convoys$lost_percent <- 10
  landed <- sandfront:::land_convoys(game)
  expect_equal(landed$pool$lost, c(1, 1, 0, 0))
  expect_equal(sandfront:::get_mark(landed, "convoy 42 2", "losses taken"), 1)
})

test_that("32.58: a supply unit reacts unless the enemy unit is fast", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_supply_unit("C2002", "commonwealth", motorization = 30, name = "S1") |>
    add_custom_unit("Foot", "Italian", "C2003", strength_of("s", 6, "Italian")) |>
    add_custom_unit("Cars", "Italian", "C2003", strength_of("Stuart M3", 6), category = "recce")
  game <- at_movement(game, "axis")
  moved <- react_supply_unit(game, "S1", "C2001", "Foot")
  expect_equal(supply_units(moved)$hex, "C2001")
  expect_equal(supply_units(moved)$fuel, 59)
  expect_gte(unit_cpa(game, "Cars"), 35)
  expect_equal(case_of(react_supply_unit(game, "S1", "C2001", "Cars")), "32.58")
})

test_that("27.88: the SAS travels with an LRDG unit on 30 points", {
  game <- game_new(example_map(), turn = 20, strict = FALSE) |>
    add_custom_unit("Cars", "Commonwealth", "C2003", strength_of("Stuart M3", 6), category = "recce") |>
    form_raiders("Cars", "LRDG") |>
    add_custom_unit("Special Air Service Bde", "Commonwealth", "C2003", strength_of("m", 4, "Commonwealth"))
  game <- at_movement(game)
  moved <- move_raider(game, "LRDG 1", c("C2104", "C2105"), with = "Special Air Service Bde")
  expect_equal(moved$units$hex[moved$units$name %in% c("LRDG 1", "Special Air Service Bde")], c("C2105", "C2105"))
  tired <- edit_unit(game, "Special Air Service Bde", cp_spent = 29)
  expect_equal(case_of(move_raider(tired, "LRDG 1", c("C2104", "C2105"), with = "Special Air Service Bde")), "27.88")
  expect_equal(case_of(move_raider(game, "LRDG 1", c("C2104", "C2105"), with = "Cars")), "27.88")
})

# An order can be asked for in every step and still never be carried out, because its builder looks for something
# that no game holds. Each order below is put in a position where the rules allow it.
foot <- function(points = 6) strength_of("s", points, "Italian")
rifles <- function(points = 6) strength_of("m", points, "Commonwealth")
land <- function(...) game_new(example_map(), strict = FALSE, ...)
air <- function(...) land(air = TRUE, ...)
mark <- sandfront:::set_mark
wrecked <- function(game, hex, model, toe, status = "broken down", nation = "Commonwealth") {
  game$vehicles <- dplyr::bind_rows(game$vehicles, tibble::tibble(hex = hex, nation = nation, holder = sandfront:::nation_side(nation), model = model, status = status,
                                                                  toe = toe, towed_stage = FALSE, towed_phase = FALSE))
  game
}
field <- function(game, hex, side, kind = "airfield") {
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = hex, kind = kind, level = 3, max_level = 6, side = side))
  game
}
drafts <- function(game, hex, table, nation, training, name = "Drafts") {
  add_custom_unit(game, name, nation, hex, table, category = "replacement", stacking = 0) |> edit_unit(name, training = training)
}
convoy <- function(game, lane = 2, spotted = TRUE) {
  game$convoys <- dplyr::bind_rows(game$convoys, tibble::tibble(turn = game$clock$turn, lane = lane, tons = 4000, ammunition = 100, fuel = 100, stores = 100, spotted = spotted,
                                                               lost_percent = 0, arrived = FALSE))
  game
}
camp <- function() land() |> add_custom_unit("Foot", "Italian", "C2004", foot(12)) |> add_custom_unit("Rifles", "Commonwealth", "C2004", rifles()) |> surrender_units("Foot", "commonwealth")
raiders <- function(game = land(turn = 20)) {
  add_custom_unit(game, "Cars", "Commonwealth", "C2003", strength_of("Stuart M3", 6), category = "recce") |> form_raiders("Cars", "LRDG")
}
positions <- list(
  augment_anti_tank = \() {
    game <- land(turn = 80) |> add_custom_unit("Unit", "Commonwealth", "C2003", rifles()) |> drafts("C2003", strength_of("6-pounder", 4), "Commonwealth", 99, "Guns")
    game$units$id_code[1] <- with(unit_types, id_code[nation == "Commonwealth" & cpa == 10 & close_assault_attack %in% 1:2 & close_assault_defense %in% 2 & grepl("infantry", type)][1])
    game
  },
  move_sgsu = \() air(turn = 10) |> add_planes("Hurricane Mk. I", 12, "C2005", squadron = "33 Sqn") |> add_custom_unit("33 Sqn", "Commonwealth", "C2002", category = "sgsu"),
  draw_first = \() land(logistics = TRUE) |> add_custom_unit("Tanks", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 4)) |>
    add_dump("C2003", "commonwealth", fuel = 200),
  raid_on_rommel = \() raiders() |> add_custom_unit("Rommel", "German", "C2004", strength_of()[0, ], "headquarters", 0),
  cancel_malta_raid = \() air() |> malta_raid(3, c("S.M. 79 Sparviero" = 12), roll = 6),
  plan_chariot_raid = \() {
    game <- air(turn = 45)
    game$options$group <- 5
    game
  },
  chariot_attack = \() {
    game <- plan_chariot_raid(air(turn = 45, stage = 1) |> add_ship("Queen Elizabeth", "BB", 6, 12))
    game$clock$turn <- 47
    game$clock$stage <- 2
    game
  },
  bomb_convoy = \() air(turn = 20) |> add_planes("Wellington Mk. I", 12, "Luqa", squadron = "37 Sqn") |> convoy() |>
    fly_mission("37 Sqn", "lane 2", "bomb", configuration = 2, distance = 50),
  attack_abstract_convoy = \() convoy(land(turn = 41)),
  return_unit = \() {
    game <- land(turn = 40) |> add_custom_unit("Bn", "Commonwealth", "Cairo", rifles(), stacking = 1) |> withdraw_unit("Bn", voluntary = TRUE)
    game$clock$turn <- 44
    game
  },
  form_guards = camp,
  return_guards = \() {
    game <- form_guards(camp(), "Rifles", 2)
    game$prisoners <- game$prisoners[0, ]
    game
  },
  upgrade_recce_unit = \() land(turn = 40) |> add_custom_unit("Aufkl", "German", "C2102", strength_of("ff", 6, "German"), category = "recce") |>
    drafts("C2102", strength_of("Pz II", 2), "German", 6),
  upgrade_infantry_unit = \() land(turn = 87) |> add_units(order_of_battle$unit_id[match("1st KRRC", order_of_battle$name)], "C2102") |>
    drafts("C2102", rifles(12), "Commonwealth", 6, "Infantry points"),
  rebuild_headquarters = \() {
    game <- land() |> add_custom_unit("Bde HQ", "Commonwealth", "C2002", category = "headquarters", stacking = 2) |> add_custom_unit("1 Bn", "Commonwealth", "C2002", rifles())
    hq <- game$units$unit_id[1]
    edit_unit(game, "1 Bn", assigned_to = hq) |> edit_unit("Bde HQ", active = FALSE) |> mark(hq, "eliminated", 1, "game") |> drafts("C2002", rifles(3), "Commonwealth", 3)
  },
  start_project = \() land(logistics = TRUE) |> add_custom_unit("Pioniere", "German", "C2101", strength_of("m", 3, "German"), category = "engineer", stacking = 1) |>
    add_dump("C2101", "axis", stores = 50),
  receive_supply_units = \() land(turn = 5) |> mark("commonwealth", "supply units due 5", 2, "game"),
  return_squadron = \() {
    game <- land(turn = 20) |> add_custom_unit("1 TDS", "Commonwealth", "C2003", strength_of()[0, ], "tank recovery", 0) |> edit_unit("1 TDS", active = FALSE)
    mark(game, game$units$unit_id[1], "returns", 18, "game")
  },
  raid_alexandria = \() land() |> add_ship("Warspite", "BB", gun = 6, aa = 12, hex = "Alexandria"),
  repair_ship = \() land() |> add_ship("Ajax", "CA", 4, 8) |> hit_ship("Ajax", 2),
  search_at_night = \() air() |> add_planes("Wellington Mk. I", 6, "C2002", squadron = "37 Sqn") |> add_planes("C.R. 42 Falco", 3, "C2009", "Italian", "150a") |>
    fly_mission("37 Sqn", "C2010", "bomb", configuration = 2, night = TRUE, aim = "port") |> fly_mission("150a", "C2010", "CAP-O", night = TRUE),
  jettison = \() air() |> add_planes("Hurricane Mk. IIB", 6, "C2002", squadron = "274 Sqn") |> add_planes("Bf. 109E", 3, "C2009", "German", "JG 27") |>
    fly_mission("274 Sqn", "C2005", "bomb", configuration = 3) |> fly_mission("JG 27", "C2005", "CAP-D"),
  abort_mission = \() air() |> add_planes("Hurricane Mk. IIB", 6, "C2002", squadron = "274 Sqn") |> add_planes("C.R. 42 Falco", 3, "C2009", "Italian", "150a") |>
    fly_mission("274 Sqn", "C2005", "bomb", configuration = 3) |> fly_mission("150a", "C2005", "CAP-D"),
  decline_air_combat = \() air() |> add_planes("Hurricane Mk. I", 6, "C2002", squadron = "33 Sqn") |> add_planes("C.R. 42 Falco", 6, "C2009", "Italian", "150a") |>
    fly_mission("33 Sqn", "C2005", "CAP-D") |> fly_mission("150a", "C2005", "CAP-D"),
  land_elsewhere = \() air() |> add_planes("Hurricane Mk. I", 2, "C2002", squadron = "33 Sqn") |> fly_mission("33 Sqn", "C2008", "CAP-O") |>
    add_custom_unit("Panzer", "German", "C2002", strength_of("Pz III H", 5)),
  react_supply_unit = \() land() |> add_supply_unit("C2002", "commonwealth", motorization = 30, name = "S1") |> add_custom_unit("Foot", "Italian", "C2003", foot()) |>
    edit_unit("Foot", moved_now = TRUE),
  sas_raid = \() air(turn = 20) |> add_custom_unit("Special Air Service Bde", "Commonwealth", "C2004", rifles(4)) |> field("C2004", "axis") |>
    add_planes("Bf. 109E", 12, "C2004", "German", "JG 27"),
  spot_raider = \() raiders() |> add_custom_unit("Panzer", "German", "C2003", strength_of("Pz III H", 5)),
  reembark_commandos = \() land(turn = 20) |> add_custom_unit("\"A\" Bn, Special Service Bde", "Commonwealth", "Alexandria", rifles()) |>
    add_ship("Ajax", "CA", 4, 8) |> sail("Ajax", "C2305", 60, commandos = "\"A\" Bn, Special Service Bde") |> land_commandos("\"A\" Bn, Special Service Bde", "C2305"),
  demolish_dump = \() land(logistics = TRUE) |> add_custom_unit("Pz", "German", "C2004", strength_of("Pz III H", 5)) |> add_dump("C2004", "axis", fuel = 1000) |>
    add_custom_unit("Rifles", "Commonwealth", "C2005", rifles()),
  destroy_supply_units = \() land() |> add_custom_unit("Tanks", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4)) |>
    add_supply_unit("C2002", "commonwealth", name = "S1") |> add_custom_unit("Foot", "Italian", "C2003", foot()),
  siphon_fuel = \() sandfront:::put_supplies(land(logistics = TRUE) |> add_custom_unit("Pz", "German", "C2005", strength_of("Pz III H", 5)) |> wrecked("C2005", "medium truck", 3),
                                             "C2005", "commonwealth", "wreck", "broken down trucks", fuel = 40),
  claim_destroyed_tanks = \() land() |> add_custom_unit("Foot", "Italian", "C2004", foot()) |> wrecked("C2004", "Matilda Mk.II", 2, "destroyed"),
  recover_vehicles = \() land() |> add_custom_unit("Pioniere", "German", "C2004", strength_of("m", 3, "German"), category = "engineer", stacking = 1) |>
    edit_unit("Pioniere", engineering = TRUE) |> wrecked("C1905", "Pz III H", 3, "abandoned", "German"),
  leave_vehicles = \() land() |> add_custom_unit("Tanks", "Commonwealth", "C2004", strength_of("Matilda Mk.II", 5)) |>
    add_custom_unit("Pz 1", "German", "C2005", strength_of("Pz III H", 12), stacking = 3) |> add_custom_unit("Pz 2", "German", "C2003", strength_of("Pz III H", 12), stacking = 3) |>
    add_custom_unit("Pz 3", "German", "C2104", strength_of("Pz III H", 12), stacking = 3),
  buy_rolling_stock = \() land(logistics = TRUE) |> add_dump("C2002", "axis", fuel = 5100, stores = 500) |> add_custom_unit("Pz", "German", "C2002", strength_of("Pz III H", 5)) |>
    move_unit("Pz", sprintf("C20%02d", 2:8)),
  move_by_sea = \() land() |> add_custom_unit("Foot", "Commonwealth", "E3613", rifles(3)),
  move_escapees = \() camp() |> edit_unit("Rifles", hex = "C2009") |> release_unguarded() |> add_custom_unit("Fanti", "Italian", "C2001", foot()),
  squadron_tow = \() land() |> add_custom_unit("1 TDS", "Commonwealth", "C2003", strength_of()[0, ], "tank recovery", 0) |> wrecked("C2003", "Matilda Mk.II", 4) |>
    field("C2008", "commonwealth", "temporary repair facility"),
  intercept_convoy = \() raiders() |> add_custom_unit("Column", "German", "C2005", category = "truck", trucks = c(0, 4, 0)),
  barrage_facility = \() land() |> add_custom_unit("Guns", "Commonwealth", "C2004", strength_of("25-pounder Gun", 6)) |> field("C2005", "axis"),
  fly_supply_unit = \() land() |> add_supply_unit("C2001", "commonwealth", name = "S2") |> add_custom_unit("7 Armd Div", "Commonwealth", "C2006", category = "headquarters", stacking = 5),
  block_port = \() land(logistics = TRUE) |> add_custom_unit("RE", "Commonwealth", "C4807", rifles(3), category = "engineer", stacking = 1) |>
    add_dump("C4807", "commonwealth", ammunition = 500, stores = 500),
  clear_port = \() {
    game <- positions$block_port() |> add_custom_unit("RE 2", "Commonwealth", "C4807", rifles(3), category = "engineer", stacking = 1) |>
      add_custom_unit("RE 3", "Commonwealth", "C4807", rifles(3), category = "engineer", stacking = 1)
    game$ports <- tibble::tibble(port = "Tobruk", level = 3, blocked = 2)
    game
  },
  reconnoitre_lane = \() air(turn = 20) |> add_planes("167 Maryland", 12, "Luqa", squadron = "69 Sqn") |> convoy(spotted = FALSE) |>
    fly_mission("69 Sqn", "lane 2", "convoy reconnaissance"),
  guard_lanes = \() air(turn = 20) |> add_planes("Bf. 110", 12, "Sicily", "German", "ZG 26") |> convoy() |> mark("ZG 26", "role", 2, "turn"),
  bomb_lanes = \() air(turn = 20) |> add_planes("Wellington Mk. I", 12, "Luqa", squadron = "37 Sqn") |> convoy() |> mark("37 Sqn", "role", 2, "turn"),
  designate_strategic = \() air(turn = 20) |> add_planes("Wellington Mk. I", 12, "Luqa", squadron = "37 Sqn"),
  deliver_by_air = \() air() |> add_planes("Bombay Mk. I", 6, "C2002", squadron = "216 Sqn") |> field("C2002", "commonwealth") |> field("C2008", "commonwealth") |>
    add_dump("C2002", "commonwealth", ammunition = 50, stores = 50, fuel = 50) |> fly_mission("216 Sqn", "C2008", "transport", configuration = 2),
  land_commandos = \() land(turn = 20) |> add_custom_unit("Special Air Service Bde", "Commonwealth", "C2004", rifles(4)) |> field("C2009", "axis"),
  overrun_sgsu = \() air() |> add_custom_unit("SGSU 1", "Commonwealth", "C2004", category = "sgsu") |> add_custom_unit("Pz", "German", "C2005", strength_of("Pz III H", 5)),
  emergency_flight_from = \() air() |> field("C2002", "commonwealth") |> field("C2010", "commonwealth") |> add_planes("Hurricane Mk. I", 6, "C2002", squadron = "33 Sqn") |>
    add_custom_unit("Pz", "German", "C2003", strength_of("Pz III H", 5)),
  march_points = \() land() |> add_custom_unit("Weak Bn", "Commonwealth", "C2004", rifles(3)) |> edit_unit("Weak Bn", max_toe = 6) |>
    add_custom_unit("Points", "Commonwealth", "C2007", rifles(3), category = "replacement", stacking = 0) |> edit_unit("Points", training = 3),
  sweep_mines = \() mark(positions$clear_port(), "Tobruk", "mines", 2, "game")
)

carried_out <- function(name) {
  game <- positions[[name]]()
  plan <- game_actions()
  plan <- plan[plan$action == name, ]
  steps <- sequence_of_play(game$options$logistics, game$options$air)
  for (i in which(plan$step %in% steps$key)) {
    for (first in c("commonwealth", "axis")) {
      now <- game
      here <- which(steps$key == plan$step[i])
      now$clock$step <- if (any(steps$stage[here] %in% game$clock$stage)) here[steps$stage[here] %in% game$clock$stage][1] else here[1]
      now$clock$player_a <- first
      now$options$strict <- TRUE
      for (side in sandfront:::sides_of(now, plan$who[i])) {
        for (try in 1:40) {
          orders <- random_player(now, name, side)
          if (length(orders) > 0 && any(vapply(orders, \(order) is.na(sandfront:::carry_out(now, order)$case), logical(1)))) return(TRUE)
        }
      }
    }
  }
  FALSE
}

test_that("the simulated player carries out each rare order in a position where the rules allow it", {
  withr::local_seed(1)
  for (name in names(positions)) expect_true(carried_out(name), label = name)
})

test_that("9.31: the simulated player detaches no units from a full stack", {
  game <- land() |> add_custom_unit("Div HQ", "Italian", "C2004", category = "headquarters", stacking = 5) |>
    add_custom_unit("1 Bn", "Italian", "C2004", foot()) |> add_custom_unit("2 Bn", "Italian", "C2004", foot()) |> add_custom_unit("3 Bn", "Italian", "C2004", foot()) |>
    add_custom_unit("5 Bn", "Italian", "C2004", foot()) |> add_custom_unit("6 Bn", "Italian", "C2004", foot()) |> add_custom_unit("4 Bn", "Italian", "C2004", foot())
  ids <- game$units$unit_id
  game <- edit_unit(game, c("1 Bn", "2 Bn", "3 Bn", "5 Bn", "6 Bn"), assigned_to = ids[1], attached_to = ids[1])
  game <- edit_unit(game, "Div HQ", headquarters = TRUE)
  expect_gt(length(sandfront:::random_orders$detach_together(game, "axis")), 0)
  expect_length(random_player(game, "detach_together", "axis"), 0)
})

test_that("34.81, 35.21: planes that arrive when every field is full fill squadrons with room", {
  game <- game_new(example_map(), turn = 40, air = TRUE, strict = FALSE)
  fields <- c(setdiff(sandfront:::off_map_fields, "Port Said"), sandfront:::hexes_of("Cairo"), sandfront:::hexes_of("Alexandria"))
  for (field in fields) {
    for (i in seq_len(max(0, sandfront:::base_room(game, field, "commonwealth")))) {
      game <- sandfront:::add_planes(game, "Tiger Moth Mk. II", 2, field, "Commonwealth", paste(field, i))
    }
  }
  expect_true(all(map_dbl(fields, \(field) sandfront:::base_room(game, field, "commonwealth")) <= 0))
  before <- sum(game$planes$count)
  landed <- sandfront:::land_planes(game, 40, 1)
  due <- sum(sandfront:::planes_arriving(40, "Commonwealth")$this_turn)
  expect_equal(sum(landed$planes$count[landed$planes$side == "commonwealth"]) - before, due)
  expect_true(all(map_dbl(fields, \(field) sandfront:::base_room(landed, field, "commonwealth")) >= 0))
  totals <- tapply(landed$planes$count, landed$planes$squadron, sum)
  expect_lte(max(totals), 24)
})

test_that("21.41: a unit at the edge of the map starts to move", {
  game <- game_new(example_map(), strict = FALSE)
  edge <- keep(game$map$hexes$hex[game$map$hexes$terrain == "clear"], \(hex) length(intersect(hex_neighbours(hex), game$map$hexes$hex)) < 6)
  pairs <- expand.grid(a = edge, b = edge, stringsAsFactors = FALSE)
  pair <- pairs[hex_distance(pairs$a, pairs$b) == 2 & map2_lgl(pairs$a, pairs$b, \(a, b) length(setdiff(intersect(hex_neighbours(a), hex_neighbours(b)), game$map$hexes$hex)) > 0), ][1, ]
  game <- add_custom_unit(game, "Pz", "German", pair$a, strength_of("Pz III H", 5)) |> add_custom_unit("Foe", "Commonwealth", pair$b, foot(), stacking = 3)
  expect_type(sandfront:::large_enemy_near(game, game$units[1, ], game$units$unit_id[1], "motorized"), "logical")
})

test_that("34.12: the simulated player loads planes in every way the chart allows", {
  withr::local_seed(3)
  game <- air() |> add_planes("Hurricane Mk. IIB", 6, "C2002", squadron = "274 Sqn") |> add_custom_unit("Foot", "Italian", "C2005", foot())
  flown <- map(1:20, \(i) sandfront:::sortie(game, "commonwealth", "bomb", "C2005")[[1]]$arguments$configuration)
  expect_setequal(unlist(flown), 3)
  expect_setequal(unlist(map(1:40, \(i) sandfront:::sortie(game, "commonwealth", "CAP-D", "C2005")[[1]]$arguments$configuration)), 1:3)
})

# Orders that whole games with the logistics, the air and the abstract rules carried out. A new order goes into `positions`.
in_games <- c(
  "absorb_replacements", "add_sgsu", "assign_pilot", "assign_scramble", "assign_unit", "attach_unit", "begin_construction", "bombard_from_sea", "build_dump",
  "choose_player_a",
  "close_assault", "close_railway", "detach_together", "detach_unit", "draw_from_well", "drop_bombs", "fight_planes", "fill_tanks",
  "fire_anti_armor", "fire_at_ships", "fire_barrage", "fire_flak", "fly_mission", "fly_over_malta", "form_battle_group", "form_raiders",
  "haul_supplies", "intercept_mission", "issue_ammunition", "lay_mines", "load_supplies", "malta_raid", "march_prisoners", "motorize_supply_unit",
  "move_on_malta", "move_prisoners_free", "move_raider", "move_supply_unit", "move_to_map", "move_unit", "off_map_move", "place_dummy_tanks",
  "plan_abstract_convoy", "plan_commonwealth", "plan_convoy", "plan_replacements", "plan_supply_units", "raid_hex", "rail_move", "rail_supplies",
  "rail_supply_units", "react", "ready_planes", "rearrange_supply", "reassign_planes", "rebuild_air_facility", "reconnoitre_hex", "reconnoitre_lane",
  "recover_planes", "release_from_base", "release_reserve", "repair_hex", "repair_vehicles", "repeat_movement", "retreat_before_assault",
  "return_planes", "roll_bizerta", "roll_convoy_tonnage", "roll_production", "sail", "sail_coastal", "scramble_planes", "search_lanes",
  "send_malta_flak", "send_patrol", "set_half_rations", "set_position", "set_reserve", "ship_supplies", "ship_supply_unit", "split_trucks",
  "stop_construction", "strafe_target", "supply_raider", "tow_captured", "tow_vehicles", "train_replacements", "train_units", "transfer_planes",
  "treat_water", "unstack", "withdraw_squadron", "withdraw_unit", "withhold_units"
)

test_that("every order of the plan is carried out in a game or in a position", {
  expect_identical(setdiff(game_actions()$action, c(in_games, names(positions))), character())
  expect_identical(setdiff(c(in_games, names(positions)), game_actions()$action), character())
})

# A bare `side` in filter() is the column of the table and not the argument of the function, so such a condition is always true or an error.
test_that("no condition on a table takes its column `side` for the argument", {
  space <- asNamespace("sandfront")
  parts <- function(e) Filter(\(a) !(is.symbol(a) && !nzchar(as.character(a))), as.list(e))
  bare <- function(e) {
    if (is.symbol(e)) return(identical(e, quote(side)))
    if (!is.call(e) || as.character(e[[1]])[1] %in% c("$", "function", "\\")) return(FALSE)
    any(vapply(parts(e)[-1], bare, logical(1)))
  }
  masked <- function(e) {
    if (!is.call(e) && !is.pairlist(e)) return(FALSE)
    here <- is.call(e) && is.symbol(e[[1]]) && as.character(e[[1]]) %in% c("filter", "mutate", "summarise") && any(vapply(parts(e)[-(1:2)], bare, logical(1)))
    here || any(vapply(parts(e), masked, logical(1)))
  }
  functions <- c(Filter(is.function, as.list(space)), space$random_orders)
  expect_identical(as.character(names(Filter(\(f) masked(body(f)), functions))), character())
})

test_that("62.34: the trucks of the enemy do not count against the limit near Tobruk", {
  game <- scenario_game("Operation Crusader", printed_map(), logistics = TRUE)
  pools <- game$setup_pools[game$setup_pools$case == "62.34" & game$setup_pools$side == "commonwealth" & game$setup_pools$kind == "trucks", ]
  skip_if(nrow(pools) == 0)
  town <- sandfront:::port_hexes("Tobruk")[1]
  game <- add_custom_unit(game, "Enemy column", "Italian", "C4507", category = "truck", trucks = c(0, 100, 0))
  expect_no_error(place_setup_trucks(game, "commonwealth", pools$pool[1], town, c(0, 1, 0)))
})
