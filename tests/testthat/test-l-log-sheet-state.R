lose_trucks <- sandfront:::lose_trucks
lose_points <- sandfront:::lose_points
unit_of <- sandfront:::unit_of
strength_in <- sandfront:::strength_in
land_convoys <- sandfront:::land_convoys
men_aboard <- sandfront:::men_aboard
return_escapees <- sandfront:::return_escapees
convoy_replacement_tons <- sandfront:::convoy_replacement_tons
capture_in_hex <- sandfront:::capture_in_hex

desert <- function(...) game_new(example_map(), strict = FALSE, ...)

test_that("28.24#2: escaped prisoners come back as points of their own nation", {
  taken <- desert() |>
    add_custom_unit("Schuetzen", "German", "C2004", strength_of("s", 6, "German")) |>
    add_custom_unit("Fanti", "Italian", "C2004", strength_of("s", 4, "Italian")) |>
    add_custom_unit("Near", "Italian", "C2005", strength_of("s", 6, "Italian")) |>
    surrender_units(c("Schuetzen", "Fanti"), "commonwealth")
  expect_setequal(paste(taken$prisoners$nation, taken$prisoners$points), c("German 6", "Italian 4"))
  back <- release_unguarded(taken)$pool
  expect_setequal(paste(back$nation, back$item, back$points), c("German Infantry 6", "Italian Infantry 4"))
})

test_that("28.13, 28.17: prisoners of two nations march and are guarded as one group", {
  camp <- desert() |>
    add_custom_unit("Rifles", "Commonwealth", "C2004", strength_of("m", 6, "Commonwealth"))
  camp$prisoners <- tibble::tibble(hex = "C2004", side = "commonwealth", nation = c("German", "Italian"), points = c(3, 3), guards = 0)
  marched <- march_prisoners(camp, "C2004", "C2003", guards = 2)
  expect_equal(sum(marched$prisoners$points), 6)
  expect_setequal(marched$prisoners$nation, c("German", "Italian"))
  expect_equal(nrow(release_unguarded(marched)$pool), 0)
})

test_that("22.14#3, 28.3#1: captured vehicles keep their builder and name their holder", {
  yielded <- desert() |>
    add_custom_unit("Pz", "German", "C2004", strength_of("Pz III H", 4)) |>
    surrender_units("Pz", "commonwealth")
  expect_equal(unlist(yielded$vehicles[c("nation", "holder", "status")], use.names = FALSE), c("German", "commonwealth", "captured"))
  wreck <- desert() |>
    add_custom_unit("Pz", "German", "C2008", strength_of("Pz III H", 4)) |>
    add_custom_unit("RTR", "Commonwealth", "C2004", strength_of("Matilda Mk.II", 6), stacking = 2)
  wreck$vehicles <- tibble::tibble(hex = "C2006", nation = "German", model = "Pz III H", status = "broken down", toe = 3, towed_stage = FALSE, towed_phase = FALSE)
  seized <- move_unit(wreck, "RTR", "C2005")
  expect_equal(unlist(seized$vehicles[c("nation", "holder", "status")], use.names = FALSE), c("German", "commonwealth", "captured"))
  expect_error(tow_vehicles(seized, "C2006", "Pz III H", "C2007", side = "axis"), class = "rule_violation")
  expect_equal(tow_vehicles(seized, "C2006", "Pz III H", "C2005")$vehicles$hex, "C2005")
})

test_that("41.13#3, 41.14: only planes that flew have spent their bombs", {
  wing <- desert(logistics = TRUE, air = TRUE) |>
    add_dump("C2009", "axis", ammunition = 1000, fuel = 1000, stores = 100) |>
    add_planes("Ju. 87B", 12, "C2009", "German", "I/StG 1") |>
    add_sgsu("I/StG 1", "C2009", "German")
  home <- fly_mission(wing, "I/StG 1", "C2004", "bomb", count = 6) |> return_planes()
  expect_equal(home$planes$armed, 6)
  expect_error(fly_mission(home, "I/StG 1", "C2004", "bomb", count = 7), class = "rule_violation")
  ready <- ready_planes(home, "I/StG 1", refuel = FALSE, refit = FALSE)
  expect_equal(ready$planes$armed, 12)
  expect_equal(1000 - sum(ready$supplies$ammunition), maintenance_supplies(0, 0, 6, tacair = FALSE)$ammunition)
})

test_that("27.56#1: a raider finds the dummy that add_dump() places", {
  raid <- desert() |>
    add_dump("C2002", "commonwealth", kind = "dummy") |>
    add_custom_unit("LRDG y", "Italian", "C2003", strength_of("s", 1, "Italian"), "raider") |>
    raid_hex("LRDG y", "C2002", "dump", roll = 1)
  expect_equal(nrow(raid$supplies), 0)
  expect_true("27.56" %in% raid$log$case)
})

depot <- function() add_dump(desert(logistics = TRUE), "C2002", "commonwealth", ammunition = 1e5, fuel = 1e5, stores = 1e5, water = 1e5)

convoy_of <- function(points = 10, fuel = 1200) {
  depot() |>
    add_custom_unit("Column", "Commonwealth", "C2002", category = "truck", trucks = c(0, points, 0)) |>
    load_supplies("Column", fuel = fuel)
}

aboard <- function(state, name) sum(state$supplies$fuel[state$supplies$kind == "cargo" & state$supplies$holder %in% unit_of(state, name)$unit_id])

sound <- function(state) {
  checks <- game_invariants(state)
  checks$ok[checks$check %in% c("cargo fits its trucks", "no supplies with a unit out of play", "no more planes ready than there are")]
}

test_that("12.46#4, 40.62#2, 41.32#2: cargo goes with its trucks, spread evenly", {
  column <- convoy_of()
  hit <- lose_trucks(column, unit_of(column, "Column")$unit_id, 9)
  expect_equal(aboard(hit, "Column"), 120)
  expect_true(all(sound(hit)))
  half <- convoy_of(fuel = 600)
  expect_equal(aboard(lose_trucks(half, unit_of(half, "Column")$unit_id, 5), "Column"), 300)
  none <- lose_trucks(column, unit_of(column, "Column")$unit_id, 10)
  expect_false(unit_of(none, "Column")$active)
  expect_true(all(sound(none)))
})

test_that("12.46#5, 40.61#5: trucks lost with the men they carried take no supplies along", {
  half <- convoy_of(fuel = 600)
  expect_equal(aboard(lose_trucks(half, unit_of(half, "Column")$unit_id, 5, carried_men = TRUE), "Column"), 600)
})

test_that("27.58#3, 27.58#4: a raid destroys one truck point full of the cargo the raider picks", {
  raided <- convoy_of(fuel = 600) |>
    load_supplies("Column", ammunition = 20) |>
    add_custom_unit("LRDG x", "Italian", "C2003", strength_of("s", 1, "Italian"), "raider")
  fuel <- raid_hex(raided, "LRDG x", "C2002", "convoy", roll = 1)
  expect_equal(aboard(fuel, "Column"), 480)
  shells <- raid_hex(raided, "LRDG x", "C2002", "convoy", roll = 1, cargo = "ammunition")
  expect_equal(aboard(shells, "Column"), 600)
  held <- \(state) sum(state$supplies$ammunition[state$supplies$kind == "cargo"])
  expect_equal(held(shells), 20 - min(20, truck_load("medium", "ammunition")))
})

test_that("21.43#1, 21.45#1, 21.66: broken trucks keep the cargo that the others cannot take", {
  column <- edit_unit(convoy_of(), "Column", bp = 60)
  down <- check_breakdowns(column, "Column", rolls = 66)
  lost <- sum(down$vehicles$toe)
  wreck <- \(state) state$supplies[state$supplies$kind == "wreck", ]
  expect_gt(lost, 0)
  expect_equal(aboard(down, "Column"), 1200 - 120 * lost)
  expect_equal(wreck(down)$fuel, 120 * lost)
  expect_equal(stock(down, "C2002")$fuel, stock(column, "C2002")$fuel)
  expect_true(all(sound(down)))
  towed <- tow_vehicles(down, "C2002", "medium truck", "C2003")
  expect_equal(wreck(towed)$hex, "C2003")
  mended <- add_work(down, "C2002", "major repair facility", 2, "commonwealth") |> repair_vehicles("C2002", "medium truck", place = "major", roll = 1)
  back <- 120 * sum(mended$units$medium[mended$units$name != "Column"])
  expect_equal(sum(mended$supplies$fuel[mended$supplies$kind == "cargo"]), aboard(down, "Column") + back)
})

test_that("8.97, 53.11#3: trucks that change hands take their share of the load, or what the owner names", {
  pair <- convoy_of(6, 720) |> add_custom_unit("Foot", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth"))
  shared <- split_trucks(pair, "Foot", "Column", c(0, 2, 0))
  expect_equal(c(aboard(shared, "Column"), aboard(shared, "Foot")), c(480, 240))
  light <- convoy_of(6, 240) |> add_custom_unit("Foot", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth"))
  named <- split_trucks(light, "Foot", "Column", c(0, 2, 0), cargo = c(fuel = 200))
  expect_equal(c(aboard(named, "Column"), aboard(named, "Foot")), c(40, 200))
  expect_true(all(sound(shared), sound(named)))
})

test_that("50.16, 51.16: the captor of loaded trucks gets a third of the ammunition, half of the stores and the fuel", {
  yielded <- convoy_of(10, 240) |> load_supplies("Column", ammunition = 9, stores = 10) |> surrender_units("Column", "axis")
  taken <- yielded$supplies[yielded$supplies$side == "axis", ]
  expect_equal(c(taken$ammunition, taken$fuel, taken$stores), c(3, 240, 5))
  expect_equal(sum(unit_of(yielded, "Column")[c("light", "medium", "heavy")]), 0)
  expect_true(all(sound(yielded)))
})

test_that("8.96#3, 19.62: the parent takes the trucks and load of an eliminated unit; without one they follow ruling F203", {
  pair <- depot() |>
    add_custom_unit("Bde", "Commonwealth", "C2002", strength_of("m", 1, "Commonwealth")) |>
    add_custom_unit("Bn", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth"), trucks = c(0, 6, 0)) |>
    load_supplies("Bn", fuel = 720)
  under <- edit_unit(pair, "Bn", attached_to = unit_of(pair, "Bde")$unit_id)
  passed <- lose_points(under, unit_of(under, "Bn")$unit_id, 6)
  expect_equal(c(unit_of(passed, "Bde")$medium, aboard(passed, "Bde")), c(6, 720))
  alone <- lose_points(pair, unit_of(pair, "Bn")$unit_id, 6)
  expect_equal(sum(alone$supplies$kind == "cargo"), 0)
  under_b <- function(state) {
    sandfront:::local_rulings(state)
    lose_points(state, unit_of(state, "Bn")$unit_id, 6)
  }
  stay <- under_b(set_rulings(pair, F203 = "B"))
  expect_equal(aboard(stay, "trucks of Bn"), 720)
  expect_true(all(sound(passed), sound(alone), sound(stay)))
})

test_that("41.67#1, 41.67#3, 56.24: replacement points share the losses of the convoy they sail in", {
  planned <- game_new(turn = 40, logistics = TRUE, strict = FALSE) |>
    plan_replacements("Italian", "CA M13/40", 2) |>
    plan_replacements("Italian", "CV L.3 or CV 33/35", 5) |>
    plan_replacements("Italian", "Infantry", 10)
  planned$clock$turn <- planned$pool$arrives_turn[1] - 1
  booked <- plan_convoy(planned, 2, fuel = 800, limit = 20000, replacements = TRUE)
  expect_true(all(booked$pool$lane == 2))
  booked$clock$turn <- booked$clock$turn + 1
  half <- sail_convoys(booked, 2, 50) |> land_convoys()
  expect_equal(sum(half$pool$lost[half$pool$item != "Infantry"]), 4)
  expect_equal(half$pool$lost[half$pool$item == "Infantry"], 5)
  ashore <- arrive(half, units = integer())
  expect_equal(sum(ashore$strength$toe), 3 + 5)
  sunk <- sail_convoys(booked, 2, 100) |> land_convoys() |> arrive(units = integer())
  expect_equal(sum(sunk$strength$toe), 0)
  waiting <- arrive(booked, units = integer())
  expect_equal(sum(waiting$strength$toe), 0)
})

test_that("56.24: points booked in no lane go in the largest convoy, and land as before when none sails", {
  planned <- game_new(turn = 40, logistics = TRUE, strict = FALSE) |> plan_replacements("Italian", "Infantry", 10)
  planned$clock$turn <- planned$pool$arrives_turn - 1
  booked <- plan_convoy(planned, 3, fuel = 80, limit = 20000) |> plan_convoy(2, fuel = 800, limit = 20000)
  booked$clock$turn <- booked$clock$turn + 1
  landed <- land_convoys(booked)
  expect_equal(landed$pool$lane, 2)
  planned$clock$turn <- planned$clock$turn + 1
  expect_equal(sum(arrive(land_convoys(planned), units = integer())$strength$toe), 10)
})

test_that("28.24#2, 56.24: escapees that return need no shipping", {
  walked <- return_escapees(game_new(turn = 40, logistics = TRUE, strict = FALSE), "Italian", 25)
  expect_equal(convoy_replacement_tons(walked, walked$pool$arrives_turn), 0)
  expect_no_error(plan_replacements(walked, "Italian", "Infantry", 25))
})

test_that("20.44#1, 27.58#6, 27.58#7: infantry points ride on a convoy and change a raid on it", {
  drafts <- \(toe) convoy_of(10, 600) |>
    add_custom_unit("Drafts", "Commonwealth", "C2002", strength_of("m", toe, "Commonwealth"), "replacement", 0)
  some <- attach_unit(drafts(4), "Drafts", "Column")
  expect_equal(men_aboard(some, unit_of(some, "Column")$unit_id), "some")
  expect_equal(unit_cpa(some, "Column"), 30)
  expect_error(attach_unit(drafts(6), "Drafts", "Column"), class = "rule_violation")
  expect_error(load_supplies(some, "Column", fuel = 600), class = "rule_violation")
  full <- depot() |>
    add_custom_unit("Column", "Commonwealth", "C2002", category = "truck", trucks = c(0, 4, 0)) |>
    add_custom_unit("Drafts", "Commonwealth", "C2002", strength_of("m", 4, "Commonwealth"), "replacement", 0) |>
    attach_unit("Drafts", "Column") |>
    add_custom_unit("LRDG x", "Italian", "C2003", strength_of("s", 1, "Italian"), "raider")
  met <- raid_hex(full, "LRDG x", "C2002", "convoy", roll = 1)
  expect_false(unit_of(met, "LRDG x")$active)
  expect_equal(unit_of(met, "Column")$medium, 4)
  expect_equal(sum(strength_in(lose_trucks(full, unit_of(full, "Column")$unit_id, 1), unit_of(full, "Drafts")$unit_id)$toe), 3)
  off <- detach_unit(full, "Drafts")
  expect_true(is.na(unit_of(off, "Drafts")$attached_to))
})

test_that("54.17: the game knows a dump that was just captured and how far the enemy is", {
  taken <- desert(logistics = TRUE) |>
    add_dump("C2003", "axis", ammunition = 300, fuel = 900) |>
    add_custom_unit("Bn", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth"), stacking = 1)
  taken <- capture_in_hex(taken, unit_of(taken, "Bn")$unit_id, "C2003") |> edit_unit("Bn", hex = "C2003")
  left <- \(state) sum(state$supplies$fuel)
  read <- demolish_dump(taken, "Bn", roll = 3)
  expect_equal(left(read), left(demolish_dump(taken, "Bn", roll = 3, just_captured = TRUE, enemy_cp = 20)))
  expect_lt(left(read), left(demolish_dump(taken, "Bn", roll = 3, just_captured = FALSE, enemy_cp = 20)))
})

test_that("64.75#5: withdrawn battalions earn half a point a week, three at most", {
  gone <- game_new(example_map(), turn = 40, strict = FALSE) |>
    add_custom_unit("Bn", "Commonwealth", "Cairo", strength_of("m", 8, "Commonwealth")) |>
    withdraw_unit("Bn", voluntary = TRUE)
  expect_equal(sum(gone$marks$mark == "withdrawn in game-turn"), 1)
  expect_equal(gone$marks$value[gone$marks$mark == "withdrawn in game-turn"], 40)
  expect_equal(withdrawal_victory_points(44 - 40), 2)
})

test_that("8.95: men walk when their trucks are full of cargo", {
  foot <- depot() |>
    add_custom_unit("Foot", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth"), trucks = c(0, 7, 0))
  expect_equal(unit_cpa(foot, "Foot"), 20)
  expect_equal(unit_cpa(load_supplies(foot, "Foot", fuel = 120), "Foot"), 20)
  expect_equal(unit_cpa(load_supplies(foot, "Foot", fuel = 240), "Foot"), 10)
})
