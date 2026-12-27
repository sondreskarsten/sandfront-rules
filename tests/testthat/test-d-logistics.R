at_step <- function(state, key, side = NULL) {
  state$options$strict <- TRUE
  steps <- sequence_of_play(state$options$logistics, state$options$air)
  state$clock$step <- which(steps$key == key & steps$stage %in% c(0, 1))[1]
  state$clock$stage <- steps$stage[state$clock$step]
  if (!is.null(side)) state$clock$player_a <- side
  state
}

supply_game <- function() {
  game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Convoy", "Commonwealth", "C1903", category = "truck", trucks = c(0, 10, 0)) |>
    add_custom_unit("Second", "Commonwealth", "C1903", category = "truck", trucks = c(0, 10, 0)) |>
    add_dump("C1903", "commonwealth", ammunition = 10, fuel = 100, stores = 100)
}

test_that("49.13: a rate of 4 over 12 capability points burns 12 fuel, as in the printed example", {
  tank <- strength_of("Matilda Mk.II", 1)
  tank$fuel_rate <- 4
  expect_equal(fuel_use(tank, cp = 12), 12)
  expect_equal(fuel_use(tank, cp = 15), 12)
  expect_equal(fuel_use(tank, cp = 16), 16)
})

test_that("49.14: capacity is the allowance times a fifth times the rate", {
  tank <- strength_of("Matilda Mk.II", 2)
  expect_equal(fuel_capacity(tank), 2 * tank$fuel_rate * tank$cpa / 5)
})

test_that("49.3: evaporation of 6%, 9% for the Commonwealth to August 1941, 5% in hot weather", {
  expect_equal(evaporate(1000, "German", turn = 5), 940)
  expect_equal(evaporate(1000, "Commonwealth", turn = date_turn(1941, 8, 4)), 910)
  expect_equal(evaporate(1000, "Commonwealth", turn = date_turn(1941, 9, 1)), 940)
  expect_equal(evaporate(1000, "German", hot = TRUE), 950)
  expect_equal(evaporate(99, "German"), 94)
})

test_that("50.14: four points of 150mm guns spend 16 ammunition, as in the printed example", {
  expect_equal(ammunition_use(4, "barrage"), 16)
  expect_equal(ammunition_use(3, "anti-armor"), 9)
  expect_equal(ammunition_use(5, "assault", "infantry"), 5)
  expect_equal(ammunition_use(5, "assault", "tank"), 10)
  expect_equal(ammunition_use(1, "anti-air"), charts[["50.2"]]$logistics_played[["anti-aircraft fire at one target group"]])
})

test_that("50.16, 51.16: a third of captured ammunition, rounded up, and half of the stores", {
  taken <- captured_supplies(ammunition = 100, stores = 50, fuel = 70)
  expect_equal(c(taken$ammunition, taken$stores, taken$fuel), c(34, 25, 70))
})

test_that("51.11, 51.13, 51.17, 51.23: stores for a game-turn", {
  expect_equal(stores_use(6), 24)
  expect_equal(stores_use(6, half_rations = TRUE), 12)
  expect_equal(stores_use(9, "headquarters"), 1)
  expect_equal(stores_use(9, "engineer"), 1)
  expect_equal(stores_use(3, "guard"), 6)
})

test_that("51.22: 4% after four game-turns without stores and 6% after six, as in the printed example", {
  expect_equal(starvation(100, 2), 2)
  expect_equal(starvation(100, 4), 4)
  expect_equal(starvation(100, 6), 6)
  expect_equal(starvation(100, 3), 0)
  expect_equal(starvation(100, 1), 0)
})

test_that("52.7: water from wells", {
  expect_equal(draw_water("bir", roll = 5, check = 2)$water, as.numeric(charts[["52.7"]]$bir[[5]]))
  expect_equal(draw_water("village", roll = 2, check = 2)$water, as.numeric(charts[["52.7"]]$town[[2]]))
  expect_equal(draw_water("major city")$water, Inf)
  expect_false(draw_water("oasis")$depleted)
})

test_that("52.16, 52.17, 52.41, 52.42, 52.43, 52.53: wells, need and thirst", {
  expect_true(treat_well("poison", roll = 1))
  expect_false(treat_well("poison", roll = 2))
  expect_true(treat_well("sweeten", roll = 3))
  expect_false(treat_well("sweeten", roll = 4))
  expect_equal(water_use(infantry_units = 3, vehicles = 12), 15)
  expect_equal(water_use(infantry_units = 3, vehicles = 12, weather = "hot"), 30)
  expect_equal(thirst_losses(1), 0)
  expect_equal(thirst_losses(2), 1)
})

test_that("52.6: an Italian battalion without pasta at cohesion -10 acts as at -26", {
  expect_equal(pasta_cohesion(-12, fed = FALSE), -26)
  expect_equal(pasta_cohesion(-9, fed = FALSE), -9)
  expect_equal(pasta_cohesion(-12, fed = TRUE), -12)
})

test_that("54.12, 54.2, 54.5: dump capacity, truck loads and weights", {
  village <- dump_capacity("village")
  expect_equal(c(village$ammunition, village$fuel, village$stores, village$water), as.numeric(unlist(charts[["54.12"]]$rows$village)))
  expect_equal(dump_capacity("major city")$fuel, Inf)
  expect_equal(dump_capacity("no dump")$fuel, 0)
  expect_equal(truck_load("medium", "fuel"), as.numeric(charts[["54.2"]]$rows$medium[[match("fuel", unlist(charts[["54.2"]]$columns))]]))
  expect_equal(truck_cpa("light", 2), 40)
  expect_equal(truck_cpa("heavy", 3), 30)
  expect_equal(supply_tons(ammunition = 1, fuel = 8, stores = 1, water = 6), 7)
})

test_that("54.17: demolition table", {
  expect_equal(blow_dump(roll = 4, stacking = 2, points = 1000), as.numeric(charts[["54.17"]]$percent_destroyed[["4"]]))
  expect_equal(blow_dump(roll = 1, stacking = 1, major_city = TRUE, points = 1000), 0)
  expect_equal(blow_dump(roll = 6, extra_thirds = 2, division = TRUE, stacking = 5, points = 100, just_captured = TRUE), 100)
})

test_that("54.17: a modified roll of -1 destroys nothing and 7 destroys everything (errata)", {
  expect_equal(blow_dump(roll = 1, major_city = TRUE), 0)
  expect_equal(blow_dump(roll = 6, extra_thirds = 1), 100)
})

test_that("54.32, 54.41, 54.43, 54.44: rail capacity", {
  expect_equal(rail_capacity("commonwealth"), 1500)
  expect_equal(rail_capacity("commonwealth", closed = TRUE), 0)
  expect_equal(rail_capacity("axis", stock = 3, hexes = 5), 900)
  expect_equal(rail_capacity("axis", stock = 3, hexes = 4), 0)
  expect_equal(rail_units(stock = 7, hexes = 12), 2)
  expect_equal(rolling_stock_cost(2)$stores, 500)
  expect_true(rail_load_ok("fuel"))
  expect_false(rail_load_ok(c("fuel", "stores")))
  expect_false(rail_load_ok("water"))
  expect_false(rail_load_ok("fuel", troops_same_direction = TRUE))
})

test_that("53.31, 53.32, 49.17: abandoned vehicles", {
  expect_equal(abandoned(enemy_within_3 = TRUE)$infantry, "surrenders")
  expect_equal(abandoned(enemy_within_3 = TRUE, friendly_within_3 = TRUE)$guns, "abandoned")
  expect_true(recovery_allowed(engineering = TRUE)$allowed)
  expect_equal(recovery_allowed(engineering = TRUE)$cp, 10)
  expect_false(recovery_allowed(engineering = TRUE, enemy_adjacent = TRUE)$allowed)
  expect_false(recovery_allowed(engineering = FALSE)$allowed)
  expect_true(siphon_source_ok("broken down"))
  expect_false(siphon_source_ok("destroyed"))
})

test_that("49.16: movement takes fuel from the hex, 49.18: a convoy burns its own cargo", {
  game <- supply_game() |> load_supplies("Convoy", fuel = 50)
  moved <- move_unit(game, "Convoy", "C1904")
  expect_lt(sum(moved$supplies$fuel[moved$supplies$holder %in% "10001"]), 50)
  expect_equal(stock(moved, "C1903", "commonwealth")$fuel, 50)
  dry <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Pz", "German", "C1903", strength_of("Pz III H", 5))
  condition <- expect_error(move_unit(dry, "Pz", "C1904"), class = "rule_violation")
  expect_equal(condition$case, "49.16")
})

test_that("49.16, F62: under reading A a unit draws on the cargo of any truck in its hex", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Pz", "German", "C1903", strength_of("Pz III H", 5)) |>
    add_custom_unit("Kolonne", "German", "C1903", category = "truck", trucks = c(0, 10, 0)) |>
    add_dump("C1903", "axis", fuel = 50) |>
    load_supplies("Kolonne", fuel = 50)
  condition <- expect_error(move_unit(game, "Pz", "C1904"), class = "rule_violation")
  expect_equal(condition$case, "49.16")
  moved <- move_unit(set_rulings(game, F62 = "A"), "Pz", "C1904")
  expect_equal(unit_of(moved, "Pz")$hex, "C1904")
  expect_lt(sum(moved$supplies$fuel[moved$supplies$kind == "cargo"]), 50)
})

test_that("52.51: vehicles without water do not move, men on foot do", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Pz", "German", "C1903", strength_of("Pz III H", 5)) |>
    add_custom_unit("Foot", "German", "C1903", strength_of("m", 6, "German")) |>
    add_dump("C1903", "axis", fuel = 100)
  dry <- sandfront:::spend_water(game)
  expect_equal(dry$units$no_water, c(1, 1))
  expect_true("52.5" %in% dry$log$case)
  condition <- expect_error(move_unit(dry, "Pz", "C1904"), class = "rule_violation")
  expect_equal(condition$case, "52.51")
  expect_equal(move_unit(dry, "Foot", "C1904")$units$hex[2], "C1904")
  wet <- sandfront:::spend_water(add_dump(game, "C1903", "axis", water = 10))
  expect_equal(wet$units$no_water, c(0, 0))
  expect_equal(stock(wet, "C1903", "axis")$water, 9)
  moved <- move_unit(wet, "Pz", "C1904")
  expect_equal(moved$units$hex[1], "C1904")
  expect_equal(stock(moved, "C1903", "axis")$water, 4)
})

test_that("52.13, 52.22, 52.23: major cities and, for the Commonwealth, the railway give water without stock", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("City", "German", "C2001", strength_of("Pz III H", 5)) |>
    add_custom_unit("Rail", "German", "C2005", strength_of("Pz III H", 5)) |>
    add_custom_unit("Tommy", "Commonwealth", "C2006", strength_of("Matilda Mk.II", 4))
  after <- sandfront:::spend_water(game)
  expect_equal(after$units$no_water, c(0, 1, 0))
})

test_that("52.53: infantry loses a point for each stage without water after the first", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Foot", "German", "C1903", strength_of("m", 6, "German"))
  once <- sandfront:::spend_water(game)
  expect_equal(sum(once$strength$toe), 6)
  twice <- sandfront:::spend_water(once)
  expect_equal(sum(twice$strength$toe), 5)
})

test_that("51.11, 51.21: stores are taken each game-turn and a unit without them is disorganized", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Fed", "German", "C1903", strength_of("m", 6, "German")) |>
    add_custom_unit("Hungry", "German", "C1904", strength_of("m", 6, "German")) |>
    add_dump("C1903", "axis", stores = 30)
  after <- sandfront:::spend_stores(game)
  expect_equal(stock(after, "C1903", "axis")$stores, 6)
  expect_equal(after$units$no_stores, c(0, 1))
  expect_equal(after$units$cohesion, c(0, -1))
  expect_true("51.21" %in% after$log$case)
})

test_that("51.22: only infantry-type points starve", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Foot", "German", "C1903", strength_of("m", 60, "German")) |>
    add_custom_unit("Pz", "German", "C1904", strength_of("Pz III H", 60))
  game$units$no_stores <- c(1, 1)
  after <- sandfront:::spend_stores(game)
  expect_equal(after$strength$toe, c(59, 60))
  expect_true("51.22" %in% after$log$case)
})

test_that("51.23: half rations only when stores are short, and then at two a point", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Foot", "German", "C1903", strength_of("m", 6, "German")) |>
    add_dump("C1903", "axis", stores = 12)
  short <- set_half_rations(game, "Foot")
  expect_equal(sandfront:::get_mark(short, 10001, "half rations"), 1)
  expect_equal(tail(short$log$case, 1), "51.23")
  after <- sandfront:::spend_stores(short)
  expect_equal(after$units$no_stores, 0)
  expect_equal(stock(after, "C1903", "axis")$stores, 0)
  plenty <- add_dump(game, "C1903", "axis", stores = 12)
  expect_error(set_half_rations(plenty, "Foot"), class = "rule_violation")
})

test_that("51.12, 51.17: prisoners and guards are fed from the nearest dump", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_dump("C2008", "commonwealth", stores = 50) |>
    add_dump("C1903", "commonwealth", stores = 50)
  game$prisoners <- tibble::tibble(hex = "C2006", side = "commonwealth", points = 12, guards = 2)
  stage <- sandfront:::spend_water(game)
  expect_equal(stock(stage, "C2008", "commonwealth")$stores, 48)
  expect_equal(stock(stage, "C1903", "commonwealth")$stores, 50)
  turn <- sandfront:::spend_stores(game)
  expect_equal(stock(turn, "C2008", "commonwealth")$stores, 46)
})

test_that("52.6: an Italian battalion without its pasta point is marked, and recovers with it", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Bersaglieri", "Italian", "C1903", strength_of("m", 6, "Italian"), stacking = 1) |>
    add_dump("C1903", "axis", stores = 100)
  game$units$cohesion <- -12
  hungry <- sandfront:::spend_stores(game)
  expect_equal(hungry$units$cohesion, -26)
  expect_equal(sandfront:::get_mark(hungry, 10001, "no pasta"), 1)
  expect_true("52.6" %in% hungry$log$case)
  fed <- sandfront:::spend_stores(add_dump(hungry, "C1903", "axis", water = 10))
  expect_equal(fed$units$cohesion, -12)
  expect_lt(stock(fed, "C1903", "axis")$water, 10)
})

test_that("53.24: loading and unloading cost two points outside the supply distribution segment", {
  game <- supply_game()
  loaded <- load_supplies(game, "Convoy", fuel = 50)
  expect_equal(loaded$units$cp_spent[1], 2)
  expect_equal(stock(loaded, "C1903", "commonwealth")$fuel, 50)
  expect_equal(tail(loaded$log$case, 1), "53.24")
  free <- load_supplies(at_step(game, "supply distribution"), "Convoy", fuel = 50)
  expect_equal(free$units$cp_spent[1], 0)
  expect_error(load_supplies(game, "Convoy", fuel = 101), class = "rule_violation")
  expect_error(load_supplies(loaded, "Convoy", fuel = 60, unload = TRUE), class = "rule_violation")
})

test_that("53.24: a convoy with no points left does not unload", {
  game <- supply_game() |> load_supplies("Convoy", fuel = 50)
  game$units$cp_spent[1] <- 29
  condition <- expect_error(load_supplies(game, "Convoy", fuel = 50, unload = TRUE), class = "rule_violation")
  expect_equal(condition$case, "53.24")
})

test_that("54.2, 49.2: a load must fit the trucks, and tanks carry no cargo", {
  game <- supply_game() |> add_dump("C1903", "commonwealth", fuel = 5000) |>
    add_custom_unit("Tanks", "Commonwealth", "C1903", strength_of("Matilda Mk.II", 4))
  expect_equal(sum(load_supplies(game, "Convoy", fuel = 10 * truck_load("medium", "fuel"))$supplies$fuel[2]), 10 * truck_load("medium", "fuel"))
  over <- expect_error(load_supplies(game, "Convoy", fuel = 10 * truck_load("medium", "fuel") + 1), class = "rule_violation")
  expect_equal(over$case, "54.2")
  tank <- expect_error(load_supplies(game, "Tanks", fuel = 1), class = "rule_violation")
  expect_equal(tank$case, "49.2")
})

test_that("53.25: supplies do not leapfrog from truck to truck in one segment and carry their points later", {
  game <- supply_game() |> load_supplies("Convoy", fuel = 100)
  game <- load_supplies(game, "Convoy", fuel = 100, unload = TRUE)
  condition <- expect_error(load_supplies(game, "Second", fuel = 80), class = "rule_violation")
  expect_equal(condition$case, "53.25")
  later <- sandfront:::clear_marks(game, "segment")
  taken <- load_supplies(later, "Second", fuel = 80)
  expect_equal(taken$units$cp_spent, c(4, 6))
  fresh <- supply_game() |> load_supplies("Second", fuel = 80)
  expect_equal(fresh$units$cp_spent[2], 2)
})

test_that("54.13: a hex without a dump takes 50 ammunition and stores and no fuel", {
  game <- supply_game() |> load_supplies("Convoy", fuel = 50, stores = 40) |> move_unit("Convoy", "C1904")
  condition <- expect_error(load_supplies(game, "Convoy", fuel = 10, unload = TRUE), class = "rule_violation")
  expect_equal(condition$case, "54.13")
  down <- load_supplies(game, "Convoy", stores = 40, unload = TRUE)
  expect_equal(stock(down, "C1904", "commonwealth")$stores, 40)
  built <- add_dump(game, "C1904", "commonwealth")
  expect_equal(stock(load_supplies(built, "Convoy", fuel = 10, unload = TRUE), "C1904", "commonwealth")$fuel, 10)
})

test_that("50.16, 51.16, 54.12: an enemy combat unit captures a dump and removes a dummy", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Pz", "German", "C1903", strength_of("Pz III H", 5)) |>
    add_dump("C1903", "axis", fuel = 500) |>
    add_dump("C1904", "commonwealth", ammunition = 100, fuel = 70, stores = 51, water = 8) |>
    add_dump("C1803", "commonwealth", kind = "dummy")
  taken <- move_unit(game, "Pz", "C1904")
  mine <- stock(taken, "C1904", "axis")
  expect_equal(c(mine$ammunition, mine$fuel, mine$water), c(34, 70, 8))
  expect_equal(mine$stores, captured_supplies(stores = 51)$stores)
  expect_equal(stock(taken, "C1904", "commonwealth")$fuel, 0)
  expect_true("50.16" %in% taken$log$case)
  shown <- move_unit(add_dump(taken, "C1904", "axis", fuel = 500), "Pz", "C1803")
  expect_false(any(shown$supplies$kind == "dummy"))
  expect_true("54.12" %in% shown$log$case)
})

test_that("54.14: a non-gun unit blows a dump for a third of its allowance, never past it", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Pz", "German", "C1903", strength_of("Pz III H", 5)) |>
    add_custom_unit("Guns", "German", "C1903", strength_of("Heavy (88mm Flak)", 2)) |>
    add_dump("C1903", "axis", fuel = 1000)
  blown <- demolish_dump(game, "Pz", roll = 4)
  percent <- blow_dump(roll = 4, stacking = 2, points = 1000, enemy_cp = 20)
  expect_equal(stock(blown, "C1903", "axis")$fuel, 1000 - ceiling(1000 * percent / 100))
  expect_equal(blown$units$cp_spent[1], ceiling(unit_cpa(game, "Pz") / 3))
  expect_equal(tail(blown$log$case, 1), "54.17")
  expect_error(demolish_dump(blown, "Pz", roll = 4), class = "rule_violation")
  expect_error(demolish_dump(game, "Guns", roll = 4), class = "rule_violation")
  tired <- game
  tired$units$cp_spent[1] <- unit_cpa(game, "Pz") - 2
  expect_error(demolish_dump(tired, "Pz", roll = 4), class = "rule_violation")
  expect_error(demolish_dump(game, "Pz", extra_thirds = 1, roll = 4, retreating = TRUE), class = "rule_violation")
  expect_match(tail(demolish_dump(game, "Pz", roll = 4, retreating = TRUE)$log$text, 1), "must leave")
  expect_error(demolish_dump(game, "Pz", extra_thirds = 3, roll = 4), class = "rule_violation")
})

test_that("52.13, 52.14, 52.11: drawing water from a well", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Foot", "German", "C1808", strength_of("m", 6, "German")) |>
    add_custom_unit("Lost", "German", "C1805", strength_of("m", 6, "German"))
  drawn <- draw_from_well(game, "Foot", roll = 5, check = 6)
  expect_equal(stock(drawn, "C1808", "axis")$water, draw_water("bir", 5, 6)$water)
  expect_equal(drawn$units$cp_spent[1], 1)
  expect_equal(tail(drawn$log$case, 1), "52.13")
  expect_error(draw_from_well(game, "Lost", roll = 5), class = "rule_violation")
  dry <- drawn
  dry$works <- dplyr::bind_rows(dry$works, tibble::tibble(hex = "C1808", kind = "depleted well", level = 0, max_level = 0, side = "axis"))
  expect_equal(tail(draw_from_well(dry, "Foot", roll = 5)$log$case, 1), "52.14")
})

test_that("52.16, 52.17: poisoning and sweetening a well", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Foot", "German", "C1808", strength_of("m", 6, "German")) |>
    add_custom_unit("Town", "German", "C2001", strength_of("m", 6, "German"))
  poisoned <- treat_water(game, "Foot", "poison", roll = 1)
  expect_true(any(poisoned$works$kind == "poisoned well"))
  expect_equal(tail(poisoned$log$case, 1), "52.16")
  failed <- treat_water(game, "Foot", "poison", roll = 2)
  expect_error(treat_water(failed, "Foot", "poison", roll = 1), class = "rule_violation")
  expect_error(treat_water(game, "Town", "poison", roll = 1), class = "rule_violation")
  sweet <- treat_water(poisoned, "Foot", "sweeten", roll = 3)
  expect_false(any(sweet$works$kind == "poisoned well"))
  expect_equal(tail(sweet$log$case, 1), "52.17")
  tired <- poisoned
  tired$units$cp_spent[1] <- 8
  condition <- expect_error(treat_water(tired, "Foot", "sweeten", roll = 3), class = "rule_violation")
  expect_equal(condition$case, "52.17")
})

test_that("52.21, 52.24, 52.25: a pipeline runs on from a major city, a hex a stage, and an enemy destroys it", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Pioniere", "German", "C2101", strength_of("m", 3, "German"), category = "engineer", stacking = 1) |>
    add_custom_unit("Bau", "German", "C2204", strength_of("m", 3, "German"), category = "engineer", stacking = 1) |>
    add_dump("C2101", "axis", stores = 50) |>
    add_dump("C2204", "axis", stores = 50)
  started <- start_project(game, "pipeline", "Pioniere")
  expect_equal(stock(started, "C2101", "axis")$stores, 40)
  far <- expect_error(start_project(game, "pipeline", "Bau"), class = "rule_violation")
  expect_equal(far$case, "52.21")
  second <- started
  second$units$hex[2] <- "C2102"
  second <- add_dump(second, "C2102", "axis", stores = 50)
  again <- expect_error(start_project(second, "pipeline", "Bau"), class = "rule_violation")
  expect_equal(again$case, "52.24")
  built <- work_projects(started)
  expect_true(any(built$works$kind == "pipeline" & built$works$hex == "C2101"))
  expect_equal(sandfront:::water_source(built, "C2101", "axis"), "unlimited")
  expect_equal(sandfront:::spend_water(built)$units$no_water[1], 0)
  raided <- built |>
    add_custom_unit("Tanks", "Commonwealth", "C2201", strength_of("Matilda Mk.II", 4)) |>
    add_dump("C2201", "commonwealth", fuel = 100)
  raided$units$hex[1] <- "C1810"
  raided <- move_unit(raided, "Tanks", "C2101")
  expect_true(any(raided$works$kind == "destroyed pipeline"))
  expect_true("52.25" %in% raided$log$case)
  expect_true(is.na(sandfront:::water_source(raided, "C2101", "axis")))
})

test_that("49.17: fuel is siphoned between units when the hex holds no other fuel", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Convoy", "German", "C1903", category = "truck", trucks = c(0, 10, 0)) |>
    add_custom_unit("Pz", "German", "C1903", strength_of("Pz III H", 5)) |>
    add_dump("C1903", "axis", fuel = 60) |>
    load_supplies("Convoy", fuel = 60)
  game$units$cp_spent <- 0
  done <- siphon_fuel(game, "Convoy", "Pz", fuel = 50)
  expect_equal(done$supplies$fuel[done$supplies$holder %in% "10002"], 50)
  expect_equal(done$units$cp_spent, c(3, 3))
  expect_equal(tail(done$log$case, 1), "49.17")
  expect_error(siphon_fuel(game, "Convoy", "Pz", fuel = fuel_capacity(strength_of("Pz III H", 5)) + 1), class = "rule_violation")
  expect_error(siphon_fuel(add_dump(game, "C1903", "axis", fuel = 5), "Convoy", "Pz", fuel = 10), class = "rule_violation")
  expect_error(siphon_fuel(at_step(game, "construction"), "Convoy", "Pz", fuel = 10), class = "rule_violation")
})

test_that("53.32: engineers recover abandoned vehicles from an adjacent hex for ten points", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("RE", "Commonwealth", "C1904", strength_of("m", 3, "Commonwealth"), category = "engineer") |>
    add_custom_unit("Foot", "Commonwealth", "C1906", strength_of("m", 3, "Commonwealth"))
  game$vehicles <- tibble::tibble(hex = "C1905", nation = "Commonwealth", model = "medium truck", status = "abandoned", toe = 3,
                                  towed_stage = FALSE, towed_phase = FALSE)
  done <- recover_vehicles(game, "RE", "C1905", "medium truck")
  expect_equal(nrow(done$vehicles), 0)
  expect_equal(done$units$cp_spent[1], 10)
  expect_equal(tail(done$units$medium, 1), 3)
  expect_equal(tail(done$units$attached_to, 1), done$units$unit_id[1])
  expect_equal(tail(done$log$case, 1), "53.32")
  expect_error(recover_vehicles(game, "Foot", "C1905", "medium truck"), class = "rule_violation")
  near <- add_custom_unit(game, "Pz", "German", "C1804", strength_of("Pz III H", 5))
  expect_error(recover_vehicles(near, "RE", "C1905", "medium truck"), class = "rule_violation")
})

test_that("54.32, 54.33, 54.34, 54.35: supplies by rail", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_dump("C2002", "commonwealth", fuel = 20000, stores = 100) |>
    add_dump("C2008", "commonwealth") |>
    add_custom_unit("Convoy", "Commonwealth", "C2008", category = "truck", trucks = c(0, 10, 0))
  expect_equal(expect_error(rail_supplies(game, "C2002", "C2008", "fuel", 5001), class = "rule_violation")$case, "54.13")
  game$map$hexes$place[game$map$hexes$hex == "C2008"] <- "major city"
  sent <- rail_supplies(game, "C2002", "C2008", "fuel", 12000)
  expect_equal(stock(sent, "C2008", "commonwealth")$fuel, 12000)
  expect_equal(tail(sent$log$case, 1), "54.35")
  over <- expect_error(rail_supplies(sent, "C2002", "C2008", "fuel", 1), class = "rule_violation")
  expect_equal(over$case, "54.32")
  mixed <- expect_error(rail_supplies(sent, "C2002", "C2008", "stores", 1), class = "rule_violation")
  expect_equal(mixed$case, "54.33")
  expect_error(rail_supplies(game, "C2002", "C2008", "water", 6), class = "rule_violation")
  held <- expect_error(load_supplies(sent, "Convoy", fuel = 100), class = "rule_violation")
  expect_equal(held$case, "54.35")
  expect_error(rail_supplies(game, "C2002", "C2204", "fuel", 10), class = "rule_violation")
  closed <- close_railway(game)
  expect_equal(tail(closed$log$case, 1), "54.34")
  expect_error(rail_supplies(closed, "C2002", "C2008", "fuel", 10), class = "rule_violation")
  expect_error(close_railway(sandfront:::clear_marks(closed, "stage")), class = "rule_violation")
})

test_that("54.31: supplies do not go the way troops went by rail that stage", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_dump("C2002", "commonwealth", fuel = 2000) |>
    add_dump("C2008", "commonwealth", fuel = 2000) |>
    add_custom_unit("Foot", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth")) |>
    rail_move("Foot", c("C2002", "C2003", "C2004"))
  condition <- expect_error(rail_supplies(game, "C2002", "C2008", "fuel", 100), class = "rule_violation")
  expect_equal(condition$case, "54.31")
  expect_equal(stock(rail_supplies(game, "C2008", "C2002", "fuel", 100), "C2002", "commonwealth")$fuel, 2100)
})

test_that("54.43, 54.45: the Axis runs trains with rolling stock it brings to the line", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_dump("C2002", "axis", fuel = 5100, stores = 500) |>
    add_dump("C2008", "axis")
  expect_error(rail_supplies(game, "C2002", "C2008", "fuel", 100, side = "axis"), class = "rule_violation")
  game <- add_custom_unit(game, "Pz", "German", "C2002", strength_of("Pz III H", 5)) |>
    move_unit("Pz", sprintf("C20%02d", 2:8))
  stocked <- buy_rolling_stock(game, "C2002", sets = 2)
  expect_equal(stock(stocked, "C2002", "axis")$stores, 0)
  expect_equal(stock(stocked, "C2002", "axis")$fuel, stock(game, "C2002", "axis")$fuel - 200)
  expect_equal(tail(stocked$log$case, 1), "54.43")
  sent <- rail_supplies(stocked, "C2002", "C2008", "fuel", 4800, side = "axis")
  expect_equal(stock(sent, "C2008", "axis")$fuel, 4800)
  expect_error(buy_rolling_stock(game, "C2002", sets = 3, hexes = 9), class = "rule_violation")
  expect_error(buy_rolling_stock(game, "C2204", sets = 1, hexes = 9), class = "rule_violation")
  lost <- buy_rolling_stock(stocked, "C2002", sets = 0, hexes = 4)
  expect_equal(sandfront:::get_mark(lost, "axis", "rolling stock"), 0)
  expect_equal(tail(lost$log$case, 1), "54.45")
})

test_that("57.0: Cairo holds unlimited supplies for the Commonwealth", {
  game <- open_cairo(game_new(example_map(), logistics = TRUE, strict = FALSE))
  expect_equal(stock(game, "E1730", "commonwealth")$fuel, Inf)
  expect_equal(tail(game$log$case, 1), "57.0")
  after <- sandfront:::spend_stores(game)
  expect_equal(stock(after, "E1730", "commonwealth")$water, Inf)
})

test_that("51.16: a dump without a limit stays without one when it is captured", {
  expect_equal(captured_supplies(Inf, Inf, Inf), tibble::tibble(ammunition = Inf, stores = Inf, fuel = Inf))
})

test_that("49.16: the owner chooses the source in the hex that a unit draws on first", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Tanks", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 4)) |>
    add_dump("C2003", "commonwealth", fuel = 200) |>
    advance_to("movement") |>
    fill_tanks("Tanks")
  carried <- \(state) sum(state$supplies$fuel[state$supplies$kind == "load"])
  dumped <- \(state) sum(state$supplies$fuel[state$supplies$kind == "dump"])
  own <- move_unit(game, "Tanks", "C2004")
  expect_lt(carried(own), carried(game))
  expect_equal(dumped(own), dumped(game))
  dump <- draw_first(game, "Tanks", "dump") |> move_unit("Tanks", "C2004")
  expect_equal(carried(dump), carried(game))
  expect_equal(carried(game) - carried(own), dumped(game) - dumped(dump))
  back <- draw_first(game, "Tanks", "dump") |> draw_first("Tanks") |> move_unit("Tanks", "C2004")
  expect_equal(carried(back), carried(own))
})
