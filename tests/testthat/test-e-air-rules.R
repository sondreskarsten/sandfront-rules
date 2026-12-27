test_that("34.18: a plane flies only the missions it is rated for", {
  expect_true(mission_capable("Hurricane Mk. I", "CAP-O"))
  expect_false(mission_capable("Blenheim Mk. IV", "CAP-O"))
  expect_true(mission_capable("Blenheim Mk. IV", "transfer"))
  expect_true(mission_capable("Ju. 87B", "strafe and bomb"))
  expect_false(mission_capable("Hurricane Mk. I", "bomb"))
  expect_true(mission_capable("Ju. 52/3m", "transport"))
  expect_false(mission_capable("Ju. 52/3m", "reconnaissance"))
})

test_that("39.42: only night-rated planes fly night missions", {
  expect_true(mission_capable("Wellington Mk. I", "bomb", 2, night = TRUE))
  expect_false(mission_capable("Blenheim Mk. IV", "bomb", night = TRUE))
  expect_false(mission_capable("Hurricane Mk. I", "CAP-O", night = TRUE))
  expect_true(mission_capable("Beaufighter Mk. IF", "CAP-O", night = TRUE))
})

test_that("40.91: night fighters scramble at night, day fighters by day", {
  expect_true(mission_capable("Blenheim Mk. IVF", "scramble", night = TRUE))
  expect_false(mission_capable("Hurricane Mk. I", "scramble", night = TRUE))
  expect_true(mission_capable("Hurricane Mk. I", "scramble"))
  expect_false(mission_capable("Ju. 88D", "scramble"))
})

test_that("34.21 and 45.12: who may start an air combat", {
  expect_true(may_start_air_combat("Hurricane Mk. I", 1, "CAP-O"))
  expect_false(may_start_air_combat("Ju. 88D", 1, "bomb"))
  expect_false(may_start_air_combat("Hurricane Mk. IIB", 3, "bomb"))
  expect_false(may_start_air_combat("Bf. 110", 2, "reconnaissance"))
})

test_that("34.0: kinds of plane", {
  expect_equal(plane_kind("Hurricane Mk. I"), "fighter")
  expect_equal(plane_kind("Hurricane Mk. IIB"), "fighter-bomber")
  expect_equal(plane_kind("Ju. 87B"), "dive-bomber")
  expect_equal(plane_kind("Ju. 52/3m"), "transport")
  expect_equal(plane_kind("Sunderland"), "flying boat")
  expect_equal(plane_kind("He. 111"), "bomber")
})

test_that("34.4 and 36.3: flying boats use basins and alighting areas only", {
  expect_true(facility_takes("Sunderland", "flying boat basin"))
  expect_false(facility_takes("Sunderland", "airfield"))
  expect_false(facility_takes("Hurricane Mk. I", "alighting area"))
  expect_true(facility_takes("Hurricane Mk. I", "landing strip"))
})

test_that("36.12, 36.2, 36.3, 36.4: capacity of air facilities", {
  expect_equal(facility_capacity(c("airfield", "landing strip", "flying boat basin", "alighting area")), c(6, 1, 3, 1))
  expect_equal(sgsu_room("airfield"), 6)
  expect_equal(sgsu_room("airfield", printed = 9), 9)
  expect_false(facility_barrage_ok("alighting area"))
  expect_true(facility_barrage_ok("airfield"))
})

test_that("36.14: an airfield bombed from six to three handles three squadrons", {
  expect_true(facility_handles("airfield", 3, 2))
  expect_false(facility_handles("airfield", 3, 3))
  expect_false(facility_handles("airfield", 0, 0))
})

test_that("37.24: five ground units on an airfield of capacity two leave three squadrons idle", {
  ready <- purrr::map_lgl(0:4, \(done) facility_handles("airfield", 2, done))
  expect_equal(sum(ready), 2)
  expect_equal(sum(!ready), 3)
})

test_that("36.53: the off-map fields of chart 36.53", {
  expect_equal(offmap_facility("Ismailia")$distance, charts[["36.53"]]$rows[[3]][[3]])
  expect_equal(offmap_facility("Port Said")$kind, "flying boat basin")
  expect_equal(offmap_facility("Ethiopia")$max_squadrons, Inf)
  expect_false(offmap_facility("Ethiopia", turn = 34)$open)
  expect_true(offmap_facility("Ethiopia", turn = 35)$open)
})

test_that("44.14: an airfield of six levels on Malta handles 108 planes", {
  expect_equal(malta_plane_capacity(6), 108)
})

test_that("35.14: upkeep of a ground support unit", {
  expect_equal(sgsu_upkeep(TRUE), tibble::tibble(fuel = 1, water = 1, stores = 1))
  expect_equal(sgsu_upkeep(FALSE)$stores, 0)
})

test_that("34.82 and 35.18: when ground support units may enter", {
  expect_true(sgsu_may_arrive("German", 10))
  expect_false(sgsu_may_arrive("German", 11, lost_turn = 10))
  expect_true(sgsu_may_arrive("German", 12, lost_turn = 10))
  expect_false(sgsu_may_arrive("Commonwealth", date_turn(1942, 8, 1) - 1, usaaf = TRUE))
  expect_true(sgsu_may_arrive("Commonwealth", date_turn(1942, 8, 1), usaaf = TRUE))
  expect_true(extra_sgsu_ok("Italian", off_map_share = 0.3))
  expect_false(extra_sgsu_ok("Italian", off_map_share = 0.29))
  expect_false(extra_sgsu_ok("Commonwealth", off_map_full = TRUE, usaaf = TRUE))
})

test_that("34.82: 438 planes allow 39 units, 286 German planes 29", {
  expect_equal(sgsu_limit("Commonwealth", 438), 39)
  expect_equal(sgsu_limit("German", 286), 29)
})

test_that("35.21 and 35.28: what a squadron takes", {
  expect_true(squadron_takes("Italian", "German", "fighter", "Bf. 109E"))
  expect_false(squadron_takes("German", "Italian", "fighter", "C.R. 42 Falco"))
  expect_false(squadron_takes("German", "German", "fighter", "He. 111"))
  expect_true(squadron_takes("Commonwealth", "Commonwealth", "bomber", "Hurricane Mk. IIB"))
})

test_that("35.22: planes change squadron below half the ready capacity", {
  expect_true(may_change_squadron(FALSE, 5, 12))
  expect_false(may_change_squadron(FALSE, 6, 12))
  expect_true(may_change_squadron(TRUE, 12, 12))
})

test_that("35.23: a squadron of capacity 12 holds 16", {
  expect_equal(sum(squadron_capacity("German")), 16)
  expect_equal(squadron_capacity("Italian"), c(ready = 9, reserve = 3))
  expect_equal(unname(squadron_capacity("German")), unlist(charts[["35.23"]]$rows[[2]][2:3]))
})

test_that("38.23: an Italian ground unit refuels 12 planes", {
  expect_equal(maintenance_limit("Italian"), 12)
})

test_that("38.44: one ammunition point loads a bomber whatever its load", {
  expect_equal(maintenance_supplies(1, fuel_each = 2, bombs = 1, tacair = FALSE)$ammunition, 1)
})

test_that("34.81: a tenth of a month's planes may go to Malta", {
  expect_equal(malta_arrival_limit(59), 5)
})

test_that("34.84: the planes of a month are spread over its weeks", {
  weeks <- purrr::map_dbl(0:3, \(w) {
    turn <- date_turn(1941, 1, 1) + w
    sum(planes_arriving(turn, "Commonwealth")$this_turn)
  })
  expect_lte(max(weeks) - min(weeks), 3)
})

test_that("40.13, 40.14, 40.17: stages a pilot waits", {
  expect_equal(pilot_wait("reassigned"), 1)
  expect_equal(pilot_wait("new type"), 3)
  expect_equal(pilot_wait("recovered"), 3)
  expect_equal(ace_rating(11), 2)
})

test_that("40.15: Marseille in a Bf. 109F", {
  skip("40.15 n5 gives 14; chart 34.6 rates the Bf. 109F at 6, so the total is 12")
  expect_equal(pilot_tacair(plane_spec("Bf. 109F", 1)$tacair, 6), 14)
})

test_that("40.15: the pilot's rating is added to the plane's", {
  expect_equal(pilot_tacair(plane_spec("Bf. 109F", 1)$tacair, 6), 12)
  expect_equal(pilot_tacair(4, NA), 4)
})

test_that("40.24 and 41.63: patrols over convoys", {
  expect_false(convoy_cap_ok("axis", "Africa"))
  expect_true(convoy_cap_ok("axis", "Sicily"))
  expect_true(convoy_cap_ok("commonwealth", "Malta"))
  expect_true(convoy_cap_ok("commonwealth", "Africa"))
  local_rulings(list(F50 = "A"))
  expect_false(convoy_cap_ok("commonwealth", "Africa"))
})

test_that("41.37 and 41.38: targets of night bombing", {
  expect_true(night_bombing_ok("port"))
  expect_true(night_bombing_ok("road", coastal = TRUE))
  expect_false(night_bombing_ok("road", coastal = FALSE))
  expect_false(night_bombing_ok("fleet"))
  expect_false(night_bombing_ok("units"))
})

test_that("39.37: twelve escorts screen against 40 fighters, not against 50", {
  expect_true(screen_sufficient(12, 40))
  expect_false(screen_sufficient(12, 50))
  expect_true(may_abort(fighter = FALSE, maneuver = 20, best_enemy = 34, screen = 12, enemy_fighters = 40))
  expect_false(may_abort(fighter = FALSE, maneuver = 20, best_enemy = 34, screen = 12, enemy_fighters = 50))
})

test_that("39.35: ruling F108 decides the direction of the abort test", {
  expect_true(may_abort(maneuver = 30, best_enemy = 38, enemy_fighters = 6))
  expect_false(may_abort(maneuver = 25, best_enemy = 38, enemy_fighters = 6))
  expect_true(may_abort(maneuver = 25, best_enemy = 38, enemy_fighters = 0))
})

test_that("43.23, 43.24, 43.22: bombers in the Mediterranean boxes", {
  expect_true(crete_bombing_ok(7))
  expect_false(crete_bombing_ok(8))
  expect_false(escort_ok("Crete", "Africa"))
  expect_true(escort_ok("Sicily", "Africa"))
  expect_equal(refit_groups(31), c(11, 10, 10))
  expect_equal(refit_groups(6), 6)
  expect_true(bomber_basing_ok(40, africa = 10, italy_sicily = 10, crete = 20))
  expect_false(bomber_basing_ok(40, africa = 10, italy_sicily = 20, crete = 10))
})

test_that("41.81: targets in the Tripoli and Tunisia boxes", {
  expect_true(tripoli_target_ok("port"))
  expect_true(tripoli_target_ok("air facility"))
  expect_false(tripoli_target_ok("dump"))
})

test_that("42.37 and 34.52: what transports carry", {
  expect_true(air_cargo_ok("infantry", trucks = 0))
  expect_false(air_cargo_ok("infantry", trucks = 2))
  expect_false(air_cargo_ok("tank"))
  expect_true(air_cargo_ok("recce", motorcycle = TRUE))
  expect_equal(transport_planes(toe = 5, plane = "Ju. 52/3m"), 5)
  expect_equal(transport_planes(tons = 2.5, plane = "Ju. 52/3m"), 1)
  expect_equal(transport_planes(tons = 11, plane = "Bombay Mk. I"), 2)
})

test_that("42.46 and 42.48: drops", {
  expect_equal(droppable(c("ammunition", "stores", "fuel", "water")), c(TRUE, TRUE, FALSE, FALSE))
  expect_false(airdrop_due(11))
  expect_true(airdrop_due(12))
  expect_false(airdrop_allowed("clear", feature_distance = 3))
  expect_true(airdrop_allowed("desert", feature_distance = 2))
  expect_false(airdrop_allowed("clear", enemy_zoc = TRUE))
  expect_true(airdrop_allowed("clear", 9, enemy_zoc = TRUE, friendly_occupied = TRUE, supplies = TRUE))
  expect_false(airdrop_allowed("rough", enemy_zoc = TRUE, friendly_occupied = TRUE, supplies = TRUE))
})

test_that("42.24: tanks are described first and strength within two", {
  expect_equal(c("artillery", "infantry", "tank")[reveal_order(c("artillery", "infantry", "tank"))], c("tank", "infantry", "artillery"))
  expect_true(all(report_ok(3, 1:5)))
  expect_false(report_ok(3, 6))
})

test_that("41.35: a truck point is lost with each tenth of a dump", {
  expect_equal(dump_truck_loss(c(0, 10, 30, 75)), c(0, 1, 3, 8))
})

test_that("41.73: 160 tons from 30 planes, 17 with torpedoes, count as 200", {
  expect_equal(bomb_points(160, torpedo_share = 17 / 30), 200)
  expect_equal(bomb_points(160, torpedo_share = 14 / 30), 160)
})

test_that("44.27: a level III raid on a roll of 6 gives half the planes and as many again", {
  based <- c("S.M. 79 Sparviero" = 12, "B.R. 20 Cicogna" = 6, "C.R. 42 Falco" = 16, "C.R. 32" = 4)
  out <- malta_planes(3, based, roll = 6)
  expect_equal(out$in_play, c(6, 3, 8, 2))
  expect_equal(out$outside, c(12, 6, 16, 4))
  expect_equal(sum(out$in_play + out$outside), 1.5 * sum(based))
  expect_equal(unlist(charts[["44.42"]]$rows[["6"]][[3]]), c(50, 100))
})

test_that("44.27: planes from Africa stay within the numbers of the table", {
  expect_equal(malta_from_africa(c("S.M. 81 Pipistrello" = 6), c("S.M. 81 Pipistrello" = 9, "Ju. 87B" = 4)),
               c("S.M. 81 Pipistrello" = 6, "Ju. 87B" = 0))
})

test_that("44.28: eight losses with a third of the planes in play cost three", {
  expect_equal(malta_losses(8, in_play = 12, outside = 24), 3)
})

test_that("44.18: flak sent to Malta", {
  expect_equal(malta_flak(10, light = 1), 11)
  expect_equal(malta_flak(10, heavy = 1), 14)
  expect_equal(malta_flak(46, heavy = 1), 48)
  expect_error(malta_flak(10, light = 1, heavy = 1), class = "rule_violation")
})

test_that("46.26: target groups of flak", {
  expect_equal(flak_group(c("bomb", "CAP-D", "strafe", "convoy reconnaissance"), "Ju. 88D"), c("other", "fighter", "low", NA))
  expect_equal(flak_group("bomb", "Ju. 87B"), "low")
  expect_true(is.na(flak_group("flak suppression", "Hurricane Mk. I")))
  local_rulings(list(F52 = "A"))
  expect_equal(flak_group("flak suppression", "Hurricane Mk. I"), "fighter")
})

test_that("46.16 and 46.22: tanks and infantry fire only at strafers and dive-bombers", {
  expect_false(flak_unit_fires("tank", "other"))
  expect_true(flak_unit_fires("tank", "low"))
  expect_true(flak_unit_fires("anti-air", "other"))
  expect_false(flak_unit_fires("replacement", "low"))
})

test_that("46.17 and 46.13: flak units that stack free and their trucks", {
  expect_equal(flak_stacks_free("airfield"), 3)
  expect_equal(flak_stacks_free("landing strip"), 1)
  expect_equal(flak_stacks_free("major city"), Inf)
  expect_equal(flak_trucks(4), 4)
})

test_that("46.3: cells of the flak table", {
  cells <- dplyr::filter(chart_results, chart == "46.3", part == "other destroyed", column == 4)
  cell <- cells[1, ]
  expect_equal(flak(14, "other", planes = 12, rolls = c(cell$low, 66))$destroyed, min(12, as.numeric(cell$result)))
  expect_equal(flak(14, "other", planes = 12, rolls = c(11, 11), overhead = 24),
               flak(18, "other", planes = 12, rolls = c(11, 11)))
  expect_equal(flak(3, "other", planes = 12, rolls = c(11, 11), night = TRUE), tibble::tibble(destroyed = 0, aborted = 0))
})

test_that("40.4: cells of the scramble table", {
  expect_true(scramble(2, roll = 6))
  expect_true(scramble(4, roll = 5))
  expect_false(scramble(4, roll = 6))
  expect_false(scramble(16, roll = 1))
  expect_false(scramble(10, roll = 1, night = TRUE))
})

test_that("30.37: six stages in port mend one gun rating point", {
  expect_equal(ship_repair(5), 0)
  expect_equal(ship_repair(6), 1)
})

test_that("30.42 and 30.45: the raid on Alexandria comes seven stages after planning", {
  expect_true(chariot_raid_ok(turn = 50, stage = 2, planned_turn = 48, planned_stage = 1))
  expect_false(chariot_raid_ok(turn = 50, stage = 1, planned_turn = 48, planned_stage = 1))
  expect_false(chariot_raid_ok(turn = 50, stage = 2, planned_turn = 48, planned_stage = 1, used = TRUE))
  expect_false(chariot_raid_ok(turn = 50, stage = 2, planned_turn = 48, planned_stage = 1, campaign = FALSE))
  expect_false(chariot_raid_ok(turn = 12, stage = 2, planned_turn = 10, planned_stage = 1))
})

test_that("30.46: the chariot table", {
  expect_equal(chariot_raid(roll = 1, dice = c(3, 4, 5)), 12)
  expect_equal(chariot_raid(roll = 6, dice = c(3, 4, 5)), 0)
  expect_equal(charts[["30.46"]]$damage_dice[["1"]], 3)
})

test_that("30.35: which guns fire at ships", {
  expect_true(coastal_fire_ok(6, 10))
  expect_false(coastal_fire_ok(4, 10))
  expect_true(coastal_fire_ok(4, 0))
  expect_equal(coastal_battery(20, 6), 10)
  expect_equal(coastal_battery(20, 2, emplaced = TRUE), 20)
})

test_that("30.34: Ajax at 4 takes two damage points", {
  hit <- damage_ship(gun = 4, aa = 8, damage = 2)
  expect_equal(hit$gun, 2)
  expect_equal(hit$aa, 4)
})

test_that("30.16: three stages at sea ask for six in port", {
  expect_false(ship_may_sail(6, 6, stages_in_port = 5, stages_at_sea = 3))
  expect_true(ship_may_sail(6, 6, stages_in_port = 6, stages_at_sea = 3))
})

test_that("38.26 and 45.7: a plane without its tanks flies its clean configuration", {
  expect_equal(drop_tanks_off("Hurricane Mk. IIB", 1), 2)
  expect_equal(drop_tanks_off("Hurricane Mk. IIB", 2), 2)
  expect_gt(plane_spec("Hurricane Mk. IIB", 2)$maneuver, plane_spec("Hurricane Mk. IIB", 1)$maneuver)
})

test_that("62.33: Operation Crusader has Kabrit, and Abu Seier and Fayid for one squadron each", {
  room <- function(game, base) {
    sandfront:::local_rulings(game)
    sandfront:::base_room(game, base, "commonwealth")
  }
  crusader <- scenario_game("Operation Crusader")
  expect_equal(map_dbl(c("Port Said", "Kabrit", "Abu Seier", "Fayid", "Ismailia", "Deversoir"), \(b) room(crusader, b)), c(3, 9, 1, 1, 0, 0))
  expect_equal(map_dbl(c("Abu Seier", "Fayid", "Ismailia", "Deversoir"), \(b) room(set_rulings(crusader, F218 = "B"), b)), c(1, 1, 9, 9))
  expect_equal(map_dbl(sandfront:::off_map_fields, \(b) room(scenario_game("The Race for Tobruk"), b)), c(9, 9, 9, 9, 9, 3))
  expect_equal(map_dbl(sandfront:::off_map_fields, \(b) room(scenario_game("The Last Chance"), b)), c(9, 9, 9, 9, 9, 3))
  expect_equal(map_dbl(sandfront:::off_map_fields, \(b) room(scenario_game("Graziani's Offensive"), b)), c(9, 9, 9, 9, 9, 3))
  expect_equal(room(game_new(example_map(), strict = FALSE), "Ismailia"), 9)
  full <- add_planes(crusader, "Hurricane Mk. I", 12, "Abu Seier", squadron = "33 Sqn")
  expect_equal(room(full, "Abu Seier"), 0)
  expect_equal(expect_error(add_planes(crusader, "Hurricane Mk. I", 12, "Ethiopia", squadron = "33 Sqn"), class = "rule_violation")$case, "62.33")
})
