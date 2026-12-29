case_of <- function(expr) tryCatch({ expr; NA_character_ }, rule_violation = function(refused) refused$case)
at <- function(game, key, side = "axis") {
  steps <- sequence_of_play(game$options$logistics, game$options$air)
  game$clock$player_a <- side
  game$clock$step <- which(steps$key == key)[1]
  game
}
matilda <- function(toe = 6) strength_of("Matilda Mk.II", toe)

# A headquarters with three battalions of 1 stacking point each, all attached and assigned to it.
formation <- function(stacking = 3, size = c(1, 1, 1)) {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("HQ", "Commonwealth", "C2004", strength_of("b", 1, "Commonwealth"), category = "headquarters", stacking = stacking, basic_morale = 3)
  for (i in 1:3) game <- add_custom_unit(game, paste("Bn", i), "Commonwealth", "C2004", matilda(), stacking = size[i], basic_morale = -1)
  hq <- game$units$unit_id[1]
  edit_unit(game, paste("Bn", 1:3), attached_to = hq, assigned_to = hq)
}

test_that("9.14, 9.21, 19.13: a unit attached to a parent in another hex counts its own stacking points", {
  whole <- formation()
  expect_equal(stack_points(whole, "C2004"), 3)
  apart <- edit_unit(whole, c("Bn 1", "Bn 2"), hex = "C2003")
  expect_equal(stack_points(apart, "C2003"), 2)
  expect_equal(stack_points(edit_unit(whole, "Bn 1", attached_to = NA, hex = "C2003"), "C2003"), 1)
})

test_that("9.14, 9.31: a retreat before assault under F113 A does not fill a hex over its limit", {
  game <- formation() |>
    add_custom_unit("Garrison", "Commonwealth", "C2104", matilda(), stacking = 3) |>
    add_custom_unit("Reserve", "Commonwealth", "C2104", matilda(), stacking = 2) |>
    add_custom_unit("Foe", "German", "C2005", strength_of("Pz III H", 9), stacking = 2) |>
    edit_unit("Bn 3", pinned = TRUE) |>
    at("retreat")
  limit <- stacking_limit(hex_terrain(example_map(), "C2104"))
  room <- limit - stack_points(game, "C2104")
  expect_equal(room, 1)
  first <- retreat_before_assault(game, "Bn 1", "C2104")
  expect_equal(stack_points(first, "C2104"), limit)
  expect_equal(case_of(retreat_before_assault(first, "Bn 2", "C2104")), "9.31")
  crowded <- edit_unit(first, "Bn 2", hex = "C2104")
  expect_equal(overstacked(crowded)$hex, "C2104")
  expect_false(game_invariants(crowded)$ok[game_invariants(crowded)$check == "stacking limits hold"])
})

test_that("9.25: companies attached to a parent in another hex count against the five that stand alone", {
  game <- formation(size = c(0, 0, 0))
  game$units$assigned_to <- NA_integer_
  for (i in 1:3) game <- add_custom_unit(game, paste("Coy", i), "Commonwealth", "C2003", matilda(1), stacking = 0)
  expect_true(stack_ok(game, "C2003"))
  expect_false(stack_ok(edit_unit(game, paste("Bn", 1:3), hex = "C2003"), "C2003"))
})

test_that("9.21, 9.26: a formation is a shell when the units that stand with it are too few", {
  whole <- formation()
  expect_false(unit_is_shell(whole, "HQ"))
  expect_true(unit_is_shell(edit_unit(whole, c("Bn 1", "Bn 2"), hex = "C2003"), "HQ"))
})

test_that("17.1, 19.12: a battalion apart from its parent uses its own morale and has its own cohesion and allowance", {
  whole <- formation()
  morale <- function(game) sandfront:::unit_morale(game, "Bn 1")
  apart <- edit_unit(whole, "Bn 1", hex = "C2003", cohesion = -20)
  expect_equal(morale(whole), 3)
  expect_equal(morale(apart), -1)
  expect_equal(unit_cohesion(apart, "HQ"), unit_cohesion(edit_unit(apart, "Bn 1", attached_to = NA), "HQ"))
  slow <- whole
  slow$strength$cpa[slow$strength$unit_id == slow$units$unit_id[2]] <- 5
  expect_equal(unit_cpa(slow, "HQ"), 5)
  expect_gt(unit_cpa(edit_unit(slow, "Bn 1", hex = "C2003"), "HQ"), 5)
})

test_that("19.12: the simulated player moves a unit that stands apart from its parent", {
  apart <- edit_unit(formation(), "Bn 1", hex = "C2003")
  id <- apart$units$unit_id
  expect_equal(sandfront:::has_counter(apart, id), c(TRUE, TRUE, FALSE, FALSE))
  expect_equal(sandfront:::with_attached(apart, id[1]), id[c(1, 3, 4)])
  expect_equal(sandfront:::recorded_under(apart, id[1]), id)
})

test_that("63.82, F75: both rows of supply units can be placed in full under either reading of the labels", {
  skip_on_cran()
  rear <- c("C4807", "C4321", "C4131", "B5925", "A4827", "C4510", "A2109")
  front <- c("D2833", "D2733", "D2632", "D2531", "D2430", "D2329", "D2228", "D2127", "D2026", "D1925", "D2533", "D2429")
  for (reading in c("A", "B")) {
    game <- scenario_game("The Long Retreat", map = printed_map(), rulings = list(F75 = reading))
    rows <- function(game) {
      pools <- setup_pools(game)
      pools[pools$case == "63.82" & pools$side == "axis" & pools$kind == "supply unit", ]
    }
    many <- if (reading == "A") "other dumps" else "map D dumps"
    few <- if (reading == "A") "map D dumps" else "other dumps"
    expect_equal(rows(game)$real[match(c(many, few), rows(game)$pool)], c(14, 2))
    expect_equal(rows(game)$dummy[match(c(many, few), rows(game)$pool)], c(2, 1))
    for (hex in c(rear[1:4], front[1:10])) game <- place_setup_supply_unit(game, "axis", many, hex)
    for (hex in front[11:12]) game <- place_setup_supply_unit(game, "axis", many, hex, dummy = TRUE)
    for (hex in rear[5:6]) game <- place_setup_supply_unit(game, "axis", few, hex)
    game <- place_setup_supply_unit(game, "axis", few, rear[7], dummy = TRUE)
    expect_equal(sum(rows(game)$real + rows(game)$dummy), 0)
  }
})

flak_field <- function(ammunition = 1000, reading = "B") {
  game_new(example_map(), logistics = TRUE, air = TRUE, strict = FALSE) |>
    add_custom_unit("Flak", "German", "C2004", strength_of("Heavy (88mm Flak)", 6, "German"), category = "anti-air") |>
    add_dump("C2004", "axis", ammunition = ammunition) |>
    add_planes("Wellington Mk. I", 12, "C2002", squadron = "37") |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "73") |>
    fly_mission("37", "C2004", "bomb") |>
    fly_mission("73", "C2004", "CAP-D") |>
    set_rulings(F114 = reading)
}
spent <- function(before, after) sum(before$supplies$ammunition) - sum(after$supplies$ammunition)
groups <- c("day other bomb", "day fighter")
each <- strength_of("Heavy (88mm Flak)", 1, "German")$anti_air

test_that("46.0, 50.2, F114 B: a strength point fires at one group and pays for one firing", {
  both <- flak_field(reading = "A")
  expect_equal(spent(both, fire_flak(both, "C2004", "axis", rolls = rep(66, 4))), 2 * 6 * 2)
  game <- flak_field()
  shared <- fire_flak(game, "C2004", "axis", rolls = rep(66, 4), groups = groups, allocation = c(4, 2) * each)
  expect_equal(spent(game, shared), 6 * 2)
  expect_equal(spent(game, fire_flak(game, "C2004", "axis", rolls = rep(66, 4), groups = groups, allocation = c(4, 0) * each)), 4 * 2)
  # the load of the guns is enough for one firing each (50.0), so every division is paid for
  own <- flak_field(12)
  expect_equal(spent(own, fire_flak(own, "C2004", "axis", rolls = rep(66, 4), groups = groups, allocation = c(1, 5) * each)), 12)
})

test_that("46.0, F114 B: points spent on one group are gone for the next order of the step", {
  game <- flak_field()
  first <- fire_flak(game, "C2004", "axis", rolls = c(66, 66), groups = groups[1], allocation = 4 * each)
  expect_equal(case_of(fire_flak(first, "C2004", "axis", rolls = c(66, 66), groups = groups[2], allocation = 3 * each)), "46.0")
  second <- fire_flak(first, "C2004", "axis", rolls = c(66, 66))
  shots <- game_log(second)$text[game_log(second)$case == "46.3"]
  expect_equal(as.numeric(sub(" flak points.*", "", shots)), c(4, 2) * each)
})

test_that("46.14, F114 B: guns that cannot be paid for are silent", {
  game <- flak_field(6)
  fired <- fire_flak(game, "C2004", "axis", rolls = rep(66, 4), groups = groups, allocation = c(2, 4) * each)
  shots <- game_log(fired)$text[game_log(fired)$case == "46.3"]
  expect_equal(as.numeric(sub(" flak points.*", "", shots)), c(2, 1) * each)
  expect_equal(spent(game, fired), 6)
  expect_true("46.14" %in% game_log(fired)$case)
})

test_that("46.0, 46.22, F114 B: the simulated player divides its flak over the groups and the order is carried out", {
  game <- flak_field() |>
    add_custom_unit("Panzers", "German", "C2004", strength_of("Pz III H", 5)) |>
    add_planes("Hurricane Mk. IID", 12, "C2002", squadron = "6") |>
    fly_mission("6", "C2004", "strafe", aim = "armor")
  game$strength$anti_air[game$strength$model == "Pz III H"] <- 1
  sandfront:::local_rulings(game)
  order <- sandfront:::random_orders$fire_flak(game, "axis")[[1]]
  expect_equal(sum(order$arguments$allocation), 6 * each + 5)
  expect_gte(order$arguments$allocation[order$arguments$groups == "day low"], 5)
  done <- sandfront:::carry_out(game, order)
  expect_true(is.na(done$case))
  expect_equal(sum(game_log(done$state)$case == "46.3"), sum(order$arguments$allocation > 0))
  expect_equal(spent(game, done$state), 11 * 2)
})

test_that("34.87, F85: the planes that land follow the ruling of the game", {
  landed <- function(count) {
    game <- set_rulings(game_new(example_map(), turn = 63, air = TRUE, strict = FALSE), F85 = count)
    planes <- sandfront:::land_planes(game, 63, 1)$planes
    sum(planes$count[planes$plane == "B.R. 20 Cicogna"])
  }
  expect_equal(landed(24) - landed(8), 4)
})

test_that("63.5, 30.42: no raid on Alexandria in El Alamein, nor one that falls after the end of a scenario", {
  skip_on_cran()
  late <- function(name, turn, stage) {
    game <- scenario_game(name)
    game$clock$turn <- turn
    game$clock$step <- which(sequence_of_play(game$options$logistics, game$options$air)$stage == stage)[1]
    game
  }
  for (name in c("The Last Chance", "The Long Retreat")) {
    end <- scenario_list()[scenario_list()$name == name, ]
    expect_equal(case_of(plan_chariot_raid(late(name, end$end_turn, end$end_stage))), "63.5")
    expect_equal(case_of(plan_chariot_raid(scenario_game(name))), "63.5")
  }
  end <- scenario_list()[scenario_list()$name == "Operation Crusader", ]
  last <- 3 * (end$end_turn - 1) + end$end_stage - 7
  expect_true(is.na(case_of(plan_chariot_raid(late("Operation Crusader", (last - 1) %/% 3 + 1, (last - 1) %% 3 + 1)))))
  expect_equal(case_of(plan_chariot_raid(late("Operation Crusader", last %/% 3 + 1, last %% 3 + 1))), "30.42")
})

test_that("12.22, 12.31, 30.22: a ship fires at enemy units in play that a barrage may aim at", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Foot", "Italian", "C2305", strength_of("s", 6, "Italian")) |>
    add_custom_unit("Column", "Italian", "C2305", trucks = c(0, 5, 0)) |>
    add_custom_unit("Friend", "Commonwealth", "C2304", matilda()) |>
    add_ship("Valiant", "BB", 6, 12, hex = "C2305") |>
    at("barrage")
  expect_true(is.na(case_of(bombard_from_sea(game, "Valiant", "Foot", roll = 33))))
  expect_equal(case_of(bombard_from_sea(edit_unit(game, "Foot", active = FALSE), "Valiant", "Foot", roll = 33)), "12.22")
  expect_equal(case_of(bombard_from_sea(game, "Valiant", "Column", roll = 33)), "12.22")
  expect_equal(case_of(bombard_from_sea(game, "Valiant", "Friend", roll = 33)), "12.31")
})

test_that("19.62: a unit that is eliminated takes no part in an order", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Bde", "Commonwealth", "C2004", strength_of("b", 1, "Commonwealth"), category = "headquarters", stacking = 3) |>
    add_custom_unit("Bn", "Commonwealth", "C2004", matilda(), stacking = 1) |>
    add_custom_unit("Guns", "Commonwealth", "C2004", strength_of("25-pounder Gun", 6), category = "artillery", stacking = 1) |>
    add_custom_unit("Foe", "Italian", "C2005", strength_of("s", 6, "Italian"), stacking = 1)
  gone <- function(name) edit_unit(game, name, active = FALSE)
  expect_equal(case_of(move_unit(gone("Bn"), "Bn", c("C2004", "C2003"))), "19.62")
  expect_equal(case_of(attach_unit(gone("Bn"), "Bn", "Bde")), "19.62")
  expect_equal(case_of(attach_unit(gone("Bde"), "Bn", "Bde")), "19.62")
  expect_equal(case_of(close_assault(at(gone("Bn"), "assault", "commonwealth"), "Bn", "C2005")), "19.62")
  expect_equal(case_of(close_assault(at(gone("Bn"), "assault", "commonwealth"), c("Guns", "Bn"), "C2005")), "19.62")
  expect_equal(case_of(fire_barrage(at(gone("Guns"), "barrage", "commonwealth"), "Guns", "Foe", roll = 33)), "19.62")
  expect_equal(case_of(fire_barrage(at(gone("Foe"), "barrage", "commonwealth"), "Guns", "Foe", roll = 33)), "12.22")
})

test_that("no order of the simulated player that names a unit is carried out for a unit out of play", {
  skip_on_cran()
  heard <- character()
  accepted <- character()
  units <- c("unit", "units", "parent", "firing", "attackers", "target", "convoy")
  spy <- function(state, action, side) {
    orders <- random_player(state, action, side)
    dice <- get(".Random.seed", envir = globalenv())
    # the target of an interception is a flight, not a unit
    if (action == "intercept_mission") return(orders)
    for (order in orders[seq_len(min(1, length(orders)))]) {
      run <- get(order$action, envir = asNamespace("sandfront"))
      named <- as.list(match.call(run, as.call(c(list(as.name(order$action), NULL), order$arguments))))
      for (part in intersect(names(named), units)) {
        id <- unlist(named[[part]])[1]
        row <- match(id, if (is.character(id)) state$units$name else state$units$unit_id)
        if (is.na(row) || !state$units$active[row] || sum(heard == paste(action, part)) > 1) next
        if (!is.na(sandfront:::carry_out(state, order)$case)) next
        heard <<- c(heard, paste(action, part))
        dead <- state
        dead$units$active[row] <- FALSE
        if (is.na(sandfront:::carry_out(dead, order)$case)) accepted <<- c(accepted, paste(action, part))
      }
    }
    assign(".Random.seed", dice, envir = globalenv())
    orders
  }
  simulate_game("The Race for Tobruk", stages = 1, seed = 1, player = spy)
  expect_gt(length(unique(heard)), 10)
  expect_equal(accepted, character())
})
