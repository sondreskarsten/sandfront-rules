ground <- function(game) {
  game$map <- sandfront:::open_ground(map_hexes$hex)
  game
}

waiting_only <- function(game, entries) {
  game$setup$placed[setdiff(seq_len(nrow(game$setup)), entries)] <- TRUE
  game
}

hex_of <- function(game, ids) game$units$hex[match(ids, game$units$unit_id)]

inside <- function(game, entry) {
  ids <- game$setup$units[[entry]]
  all(setup_hex_ok(game$setup$at[entry], hex_of(game, ids), game$map))
}

test_that("59.2, 4.25: the units of a division start attached to it, its battalions to their regiments", {
  race <- ground(scenario_game("The Race for Tobruk"))
  entry <- which(race$setup$unit == "Ariete Div")
  ids <- race$setup$units[[entry]]
  staff <- race$setup$unit_id[entry]
  whole <- place_setup(race, entry, "A1715")
  parent_of <- function(name) unit_of(whole, whole$units$attached_to[whole$units$name == name])$name
  expect_true(whole$setup$placed[entry])
  expect_equal(sum(is.na(whole$units$attached_to[whole$units$unit_id %in% ids])), 1)
  expect_equal(parent_of("VII(M) Tank Bn"), "132 Regt Corazzata HQ")
  expect_equal(parent_of("I(L) Tank Bn"), "Ariete (132nd) Div HQ")
  expect_equal(stack_points(whole, "A1715"), 5)
  expect_false("A1715" %in% overstacked(whole)$hex)
  far <- place_setup(race, entry, "A1616", staff)
  expect_error(place_setup(far, entry, "A1715", setdiff(ids, staff)[1], parent = staff), class = "rule_violation")
})

test_that("59.2: the hexes offered for an entry lie in its area, on the map and hold no enemy", {
  race <- ground(scenario_game("The Race for Tobruk"))
  german <- which(grepl("^all German land units", race$setup$unit))
  offered <- sandfront:::setup_candidates(race, german)
  expect_gt(length(offered), 0)
  expect_true(all(setup_hex_ok(race$setup$at[german], offered)))
  expect_true(all(offered %in% map_hexes$hex))
  expect_true(all(sandfront:::hex_distance(rep("A1816", length(offered)), offered) <= 1))
  taken <- add_custom_unit(race, "Patrol", "Commonwealth", offered[1], strength_of("m", 6, "Commonwealth"))
  expect_false(offered[1] %in% sandfront:::setup_candidates(taken, german))
  expect_setequal(sandfront:::setup_candidates(taken, german), offered[-1])
  cairo <- which(race$setup$unit == "Polish Bde")
  expect_setequal(sandfront:::setup_candidates(race, cairo), sandfront:::hexes_of("Cairo"))
  expect_length(sandfront:::setup_candidates(scenario_game("The Race for Tobruk"), german), 0)
})

test_that("59.2, 61.41: the Germans and Ariete are placed around El Agheila by the seed, inside area and stacking", {
  skip_on_cran()
  race <- ground(scenario_game("The Race for Tobruk"))
  entries <- c(which(grepl("^all German land units", race$setup$unit)), which(race$setup$unit == "Ariete Div"))
  few <- waiting_only(race, entries)
  set.seed(4)
  one <- sandfront:::place_free_setup(few)
  set.seed(4)
  two <- sandfront:::place_free_setup(few)
  expect_identical(one$placement, two$placement)
  expect_identical(one$state$units$hex, two$state$units$hex)
  game <- one$state
  expect_true(all(game$setup$placed))
  expect_true(all(unlist(race$setup$units[entries]) %in% game$units$unit_id))
  expect_true(inside(game, entries[1]))
  expect_true(inside(game, entries[2]))
  expect_false(any(one$placement$hex %in% overstacked(game)$hex))
  expect_equal(sum(one$placement$units), sum(lengths(race$setup$units[entries])))
  expect_true(all(tail(game$log$case, 3) == "59.2"))
  expect_true(all(hex_of(game, unlist(race$setup$units[entries])) %in% c("A1615", "A1616", "A1715", "A1716", "A1814", "A1815", "A1816")))
})

test_that("59.2, 61.41, 61.38: every free entry of the Desert Fox set-up is placed by the rules of its area", {
  skip_on_cran()
  race <- ground(scenario_game("Short campaign"))
  open <- which(!race$setup$placed & lengths(race$setup$units) > 0)
  set.seed(1)
  made <- sandfront:::place_free_setup(race)
  game <- made$state
  expect_true(all(game$setup$placed[open]))
  expect_true(all(vapply(open, \(entry) inside(game, entry), logical(1))))
  expect_false(any(made$placement$hex %in% overstacked(game)$hex))
  on_map <- grepl("^[A-E][0-9]{4}$", game$units$hex)
  expect_true(all(tapply(game$units$side[on_map], game$units$hex[on_map], \(side) length(unique(side))) == 1))
  divisions <- which(grepl("at least two hexes apart", game$setup$at))
  expect_length(divisions, 4)
  staffs <- hex_of(game, game$setup$unit_id[divisions])
  apart <- outer(staffs, staffs, \(a, b) sandfront:::hex_distance(a, b))
  expect_true(all(apart[upper.tri(apart)] > 2))
  cairo <- which(game$setup$unit == "Polish Bde")
  expect_true(all(held_in_base(game, game$setup$units[[cairo]])))
  wrong <- dplyr::filter(game_invariants(game), !.data$ok)
  expect_equal(nrow(wrong), 0) # the 9th Australian Division in Tobruk is a shell of 3 points (9.26, 9.4)
  expect_setequal(made$placement$entry, open)
})

test_that("62.41: Trieste is dealt out about equally and the two tank battalions start attached to an Italian infantry division", {
  skip_on_cran()
  crusader <- ground(scenario_game("Operation Crusader"))
  open <- which(!crusader$setup$placed & lengths(crusader$setup$units) > 0)
  set.seed(1)
  made <- sandfront:::place_free_setup(crusader)
  game <- made$state
  expect_true(all(game$setup$placed[open]))
  expect_false(any(made$placement$hex %in% overstacked(game)$hex))
  trieste <- which(grepl("Trieste", game$setup$unit))
  ids <- game$setup$units[[trieste]]
  load <- tapply(game$units$stacking[match(ids, game$units$unit_id)], hex_of(game, ids), sum)
  expect_setequal(names(load), c("B4432", "C4303", "C4102"))
  expect_lte(diff(range(load)), 5)
  tanks <- which(game$setup$area == "with")
  expect_length(tanks, 2)
  for (entry in tanks) {
    unit <- game$units[match(game$setup$units[[entry]], game$units$unit_id), ]
    host <- game$units[match(unit$attached_to, game$units$unit_id), ]
    expect_equal(host$hex, unit$hex)
    expect_equal(host$nation, "Italian")
    expect_gte(host$stacking, 5)
    expect_false(grepl("Armored", order_of_battle$sheet[match(host$unit_id, order_of_battle$unit_id)]))
  }
  expect_true(all(made$placement$attached[made$placement$entry %in% tanks]))
  trento <- which(grepl("Trento", game$setup$unit))
  expect_true(all(hex_of(game, game$setup$units[[trento]]) %in% c("C4606", "C4706")))
})

test_that("59.11: free placement is on by default and leaves no entry waiting", {
  skip_on_cran()
  plain <- simulate_game("The Race for Tobruk", stages = 1, seed = 3, moves = 2, budget = 3, max_units = 8, place_free = FALSE, combat = FALSE, logistics = FALSE, air = FALSE)
  expect_null(plain$placement)
  expect_gt(sum(plain$units$entries_free), 0)
  run <- simulate_game("The Race for Tobruk", stages = 1, seed = 3, moves = 2, budget = 3, max_units = 8, combat = FALSE, logistics = FALSE, air = FALSE)
  expect_equal(sum(run$units$entries_free), 0)
  expect_gt(sum(run$units$on_map), sum(plain$units$on_map))
  convoys <- sum(run$orders$played[run$orders$action == "place_setup_trucks"])
  expect_equal(sum(run$placement$units) + convoys, sum(run$units$on_map) - sum(plain$units$on_map))
  expect_true(run$ok)
  expect_equal(run$stages, 1)
  expect_equal(run$settings[names(run$settings) != "share"], plain$settings[names(plain$settings) != "share"])
  expect_true(all(run$game$units$hex %in% c(run$game$map$hexes$hex, sandfront:::boxes)))
  more <- simulate_game(resume = run, stages = 1, place_free = FALSE)
  expect_equal(more$stages, 2)
  expect_identical(more$placement, run$placement)
  expect_true(more$ok)
})

test_that("61.73: the simulated player places the supply unit of the air facilities before the roads fill them", {
  state <- scenario_game("Short campaign", map = printed_map(), logistics = FALSE, air = TRUE) |>
    place_setup_work("axis", "airfield", "A2703")
  order <- withr::with_seed(1, sandfront:::setup_orders$supply_units(state))[[1]]
  expect_equal(order$action, "place_setup_supply_unit")
  expect_equal(unname(order$arguments[1:3]), list("axis", "air facilities", "A2703"))
})

test_that("63.35: the simulated player places each dump of a pool in a hex of its own", {
  state <- scenario_game("The Last Chance", map = printed_map(), logistics = TRUE, air = FALSE)
  state$setup_pools <- dplyr::filter(state$setup_pools, .data$kind == "dump", .data$side == "axis")
  sites <- character()
  for (i in 1:30) {
    orders <- withr::with_seed(i, sandfront:::setup_orders$pools(state))
    if (length(orders) == 0) break
    done <- sandfront:::carry_out(state, orders[[1]])
    if (is.na(done$case) && !isTRUE(orders[[1]]$arguments$dummy)) sites <- c(sites, paste(unlist(orders[[1]]$arguments[2:3]), collapse = " "))
    state <- done$state
  }
  expect_gt(length(sites), 5)
  expect_equal(anyDuplicated(sites), 0)
  expect_equal(sum(state$setup_pools$real), 0)
})
