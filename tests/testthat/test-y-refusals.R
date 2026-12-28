# Limits of the rules that no other test set off. Each order is refused for the one thing that is changed in it.
field <- function(...) game_new(example_map(), strict = FALSE, ...)
points <- function(model = "m", toe = 6, nation = "Commonwealth") strength_of(model, toe, nation)
refused <- function(order, case, words) {
  stopped <- expect_error(order, regexp = words, class = "rule_violation")
  expect_equal(stopped$case, case)
}
on <- function(game, key, side = "commonwealth") {
  steps <- sequence_of_play(game$options$logistics, game$options$air)
  game$options$strict <- TRUE
  game$clock$player_a <- side
  game$clock$step <- which(steps$key == key & steps$stage %in% c(0, 1))[1]
  game$clock$stage <- steps$stage[game$clock$step]
  game
}
id <- function(game, name) unit_of(game, name)$unit_id
marked <- function(game, name, mark, value = 1) set_mark(game, id(game, name), mark, value, "game")

facing <- function(...) {
  field(...) |>
    add_custom_unit("Guns", "Commonwealth", "C2102", points("25-pounder Gun", 6), category = "artillery") |>
    add_custom_unit("Foot", "Commonwealth", "C2102", points()) |>
    add_custom_unit("Matildas", "Commonwealth", "C2102", points("Matilda Mk.II", 6)) |>
    add_custom_unit("Panzers", "German", "C2103", points("Pz III H", 6, "German")) |>
    add_custom_unit("Pioneers", "German", "C2103", points("s", 4, "German"))
}

test_that("30.35: guns that fired at ships do not barrage in the same stage", {
  game <- on(facing(), "barrage")
  expect_no_error(fire_barrage(game, "Guns", "Pioneers", roll = 33))
  refused(fire_barrage(marked(game, "Guns", "fired at ships"), "Guns", "Pioneers", roll = 33), "30.35", "fired at ships")
})

test_that("12.31: a barrage is not laid on a friendly unit", {
  game <- on(edit_unit(facing(), "Foot", hex = "C2101"), "barrage")
  refused(fire_barrage(game, "Guns", "Foot", roll = 33), "12.31", "friendly unit")
})

test_that("18.0, 42.34: units in reserve and units flown in do not assault", {
  game <- on(facing(), "assault")
  expect_no_error(assault_hex(game, "Foot", "C2103", attacker_roll = 33, defender_roll = 33))
  refused(assault_hex(edit_unit(game, "Foot", reserve = 1), "Foot", "C2103"), "18.0", "reserve")
  refused(assault_hex(marked(game, "Foot", "air landed"), "Foot", "C2103"), "42.34", "flown in")
})

test_that("15.0: only the side whose turn it is assaults", {
  refused(assault_hex(on(facing(), "assault"), "Pioneers", "C2102"), "15.0", "phasing side")
})

test_that("14.21: a unit that has fired is not withheld", {
  game <- on(facing(), "assignment")
  expect_no_error(withhold_units(game, "Matildas"))
  fired <- fire_anti_armor(on(facing(), "anti-armor"), "Matildas", "C2103", roll = 33)
  refused(withhold_units(on(fired, "assignment"), "Matildas"), "14.21", "has fired")
})

test_that("13.1: only the other side retreats before assault, and not at cohesion -26", {
  game <- on(facing(), "retreat", "axis")
  expect_gt(nrow(retreat_before_assault_moves(game, "Matildas")), 0)
  refused(retreat_before_assault_moves(edit_unit(game, "Matildas", cohesion = -26), "Matildas"), "13.1", "cohesion -26")
  refused(retreat_before_assault(on(facing(), "retreat"), "Matildas", "C2101"), "13.1", "non-phasing")
})

test_that("8.51, 12.44, 18.22: who may react", {
  game <- on(facing(), "movement", "axis") |> edit_unit("Matildas", hex = "C2105") |> edit_unit("Pioneers", hex = "C2104", cpa = 8)
  game <- edit_unit(game, "Panzers", active = FALSE)
  before <- edit_unit(game, "Pioneers", active = TRUE)
  expect_no_error(react(before, "Matildas", "C2106", "Pioneers"))
  refused(react(on(before, "movement"), "Matildas", "C2106", "Pioneers"), "8.51", "non-phasing")
  refused(react(edit_unit(before, "Matildas", pinned = TRUE), "Matildas", "C2106", "Pioneers"), "12.44", "pinned")
  refused(react(edit_unit(before, "Matildas", reserve = 2), "Matildas", "C2106", "Pioneers"), "18.22", "Reserve II")
})

test_that("10.36, 9.35: a unit that must fall back stays out of enemy zones of control and full hexes", {
  game <- field() |>
    add_custom_unit("Foot", "Commonwealth", "C2005", points()) |>
    add_custom_unit("Panzers", "German", "C2006", points("Pz III H", 6, "German"))
  way <- c("C2004", "C2003", "C2002")
  expect_equal(unit_of(fall_back(game, "Foot", way), "Foot")$hex, "C2002")
  flank <- add_custom_unit(game, "Panzers 2", "German", "C1903", points("Pz III H", 6, "German"), stacking = 2)
  refused(fall_back(flank, "Foot", way), "10.36", "zone of control")
  crowd <- add_custom_unit(game, "Crowd", "Commonwealth", "C2002", points(), stacking = stacking_limit("clear"))
  refused(fall_back(crowd, "Foot", way), "9.35", "no room")
})

ready <- function(state, name) set_mark(state, name, "motorization", 200, "game")
as_dummy <- function(state, name) {
  state$supplies$kind[state$supplies$holder == name] <- "dummy supply unit"
  state
}
stocked <- function(...) {
  field(...) |>
    add_supply_unit("C2002", name = "S1", ammunition = 20, fuel = 30) |>
    add_supply_unit("C2002", name = "S2", ammunition = 5, fuel = 5) |>
    add_supply_unit("C2002", name = "D1", ammunition = 0, fuel = 0) |>
    as_dummy("D1") |>
    ready("S1") |>
    ready("S2")
}
panzers <- function(game, hex, name = "Panzers") add_custom_unit(game, name, "German", hex, points("Pz III H", 6, "German"), stacking = 2)
supply_held <- function(state, name) state$supplies$hex[state$supplies$holder == name]
supplied <- function(game, hex) panzers(game, hex) |> add_dump(hex, "axis", ammunition = 50, fuel = 50)
full <- function(game, hex, side = "commonwealth") {
  for (i in 1:9) if (supply_stack_ok(game, hex, "supply unit")) game <- add_supply_unit(game, hex, side, name = paste("Full", i), ammunition = 1, fuel = 1)
  game
}

test_that("32.15, 32.18: supply units give each other only what they hold, and dummies nothing", {
  game <- on(stocked(), "supply distribution")
  expect_no_error(rearrange_supply(game, "S1", "S2", fuel = 30))
  refused(rearrange_supply(game, "S1", "S2", fuel = 31), "32.15", "does not hold")
  refused(rearrange_supply(game, "S1", "S2", ammunition = -1), "32.15", "does not hold")
  refused(rearrange_supply(game, "S1", "D1", fuel = 1), "32.18", "dummy")
})

test_that("32.32: motorization points come from trucks in the hex", {
  game <- on(stocked(), "reorganization") |> add_custom_unit("Convoy", "Commonwealth", "C2002", trucks = c(0, 40, 0))
  expect_no_error(motorize_supply_unit(game, "S1", "Convoy", 30))
  refused(motorize_supply_unit(edit_unit(game, "Convoy", hex = "C2003"), "S1", "Convoy", 30), "32.32", "one hex")
})

test_that("8.13, 10.29, 32.14: where a supply unit may not go in the truck convoy phase", {
  game <- on(stocked(), "truck convoy")
  expect_equal(supply_held(move_supply_unit(game, "S1", c("C2003", "C2004")), "S1"), "C2004")
  refused(move_supply_unit(panzers(game, "C2004"), "S1", c("C2003", "C2004")), "8.13", "enemy-occupied")
  refused(move_supply_unit(panzers(game, "C2005"), "S1", c("C2003", "C2004")), "10.29", "zone of control")
  refused(move_supply_unit(full(game, "C2003"), "S1", "C2003"), "32.14", "Too many supply units")
})

test_that("8.51, 8.13, 8.55, 32.14, 32.32, 32.58: how a supply unit reacts", {
  game <- on(stocked(), "movement", "axis") |>
    add_custom_unit("Pioneers", "German", "C2003", points("s", 4, "German"))
  expect_equal(supply_held(react_supply_unit(game, "S1", "C2001", "Pioneers"), "S1"), "C2001")
  refused(react_supply_unit(on(game, "movement"), "S1", "C2001", "Pioneers"), "8.51", "not phasing")
  refused(react_supply_unit(edit_unit(game, "Pioneers", hex = "C2005"), "S1", "C2001", "Pioneers"), "8.51", "moves adjacent")
  refused(react_supply_unit(set_mark(game, "S1", "motorization", 0, "game"), "S1", "C2001", "Pioneers"), "32.32", "motorization points to move")
  refused(react_supply_unit(game, "S1", "C2003", "Pioneers"), "8.13", "enemy-occupied")
  refused(react_supply_unit(panzers(game, "C1901"), "S1", "C2001", "Pioneers"), "8.55", "zone of control")
  refused(react_supply_unit(game, "S1", "C2203", "Pioneers"), "8.13", "cannot follow")
  refused(react_supply_unit(set_mark(game, "S1", "cp spent", 1000, "stage"), "S1", "C2001", "Pioneers"), "32.58", "allowance")
  refused(react_supply_unit(full(game, "C2102"), "S1", "C2102", "Pioneers"), "32.14", "Too many supply units")
})

test_that("32.34, 32.37, 54.34: the railway takes supply units of the Commonwealth that did not fly", {
  game <- on(stocked(), "rail")
  expect_equal(supply_held(rail_supply_units(game, "S1", "C2008"), "S1"), "C2008")
  refused(rail_supply_units(set_mark(game, "S1", "flown", 1, "stage"), "S1", "C2008"), "32.37", "flown")
  axis <- add_supply_unit(on(field(), "rail"), "C2002", "axis", name = "A1", ammunition = 1, fuel = 1)
  refused(rail_supply_units(axis, "A1", "C2008"), "32.34", "Only the Commonwealth")
})

test_that("32.31, 32.36, 32.37: how the Commonwealth ships a supply unit", {
  game <- on(stocked(), "arrival")
  game$supplies$hex[game$supplies$holder == "S1"] <- port_hexes("Alexandria")[1]
  expect_equal(supply_held(ship_supply_unit(game, "S1", "Alexandria", "Tobruk"), "S1"), port_hexes("Tobruk")[1])
  refused(ship_supply_unit(game, "S2", "Alexandria", "Tobruk"), "32.31", "is not in")
  refused(ship_supply_unit(set_mark(game, "S1", "flown", 1, "stage"), "S1", "Alexandria", "Tobruk"), "32.37", "flown")
  game$done <- c(game$done, "sea transfer Tobruk")
  refused(ship_supply_unit(game, "S1", "Alexandria", "Tobruk"), "32.36", "place of troops")
})

test_that("32.37, 32.14: an airlift needs a headquarters and room at the destination", {
  game <- on(field(), "reorganization") |>
    add_supply_unit("C2010", name = "S1", ammunition = 20, fuel = 30) |>
    add_custom_unit("Division", "Commonwealth", "C2001", points(), stacking = 5) |>
    add_custom_unit("Staff", "Commonwealth", "C2006", points(), stacking = 2) |>
    edit_unit("Staff", headquarters = TRUE)
  expect_equal(supply_held(fly_supply_unit(game, "S1", "C2006"), "S1"), "C2006")
  refused(fly_supply_unit(edit_unit(game, "Staff", headquarters = FALSE), "S1", "C2006"), "32.37", "headquarters")
  refused(fly_supply_unit(full(game, "C2006"), "S1", "C2006"), "32.14", "Too many supply units")
})

test_that("22.65, 22.63: what a tank delivery squadron tows and where it goes", {
  game <- on(field(), "towing") |>
    add_custom_unit("Squadron", "Commonwealth", "C2002", points("m", 1), category = "tank recovery") |>
    add_custom_unit("Foot", "Commonwealth", "C2002", points())
  game <- drop_vehicles(game, "C2002", "Commonwealth", "Matilda Mk.II", "broken down", 2, "commonwealth")
  expect_equal(unit_of(squadron_tow(game, "Squadron", "Matilda Mk.II", "C2003"), "Squadron")$hex, "C2003")
  refused(squadron_tow(game, "Foot", "Matilda Mk.II", "C2003"), "22.65", "no tank delivery squadron")
  refused(squadron_tow(game, "Squadron", "Stuart M3", "C2003"), "22.65", "There is no")
  refused(squadron_tow(panzers(game, "C2004"), "Squadron", "Matilda Mk.II", "C2003"), "22.63", "zone of control")
  refused(squadron_tow(game, "Squadron", "Matilda Mk.II", "C2203"), "22.65", "at most")
  refused(return_squadron(game, "Squadron", "C2002"), "22.63", "not an eliminated")
})

test_that("26.25: a die is thrown for each unit at risk in a minefield", {
  game <- field() |> add_custom_unit("Matildas", "Commonwealth", "C2003", points("Matilda Mk.II", 6))
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = "C2003", kind = "minefield", level = 1, max_level = 1, side = "axis"))
  expect_no_error(enter_minefield(game, "Matildas", rolls = 6))
  refused(enter_minefield(game, "Matildas", rolls = numeric()), "26.25", "One die")
})

builders <- function(...) {
  on(field(...), "construction") |>
    add_custom_unit("Sappers", "Commonwealth", "C2003", points("m", 3), category = "engineer") |>
    add_custom_unit("Railwaymen", "Commonwealth", "C2003", points("m", 3), category = "construction")
}

test_that("24.0, 24.63, 24.65: the crew and the hexes of railroad work", {
  game <- builders()
  spoiled <- function(hex) tibble::tibble(hex = hex, kind = "destroyed railroad", level = 1, max_level = 1, side = "axis")
  game$works <- dplyr::bind_rows(game$works, spoiled(c("C2003", "C2004", "C2006")))
  refused(begin_construction(edit_unit(game, "Sappers", hex = "C2004"), "minefield", c("Sappers", "Railwaymen")), "24.0", "one hex")
  expect_no_error(begin_construction(game, "rebuild railroad", "Sappers", c("C2003", "C2004")))
  refused(begin_construction(game, "rebuild railroad", "Sappers", c("C2003", "C2006")), "24.63", "two next to it")
  refused(begin_construction(panzers(game, "C2005"), "rebuild railroad", "Sappers", c("C2003", "C2004")), "24.65", "enemy-controlled")
})

test_that("54.42, 24.62: only the Commonwealth lays track, one hex at a time next to the crew", {
  game <- builders()
  game$map$routes$state[game$map$routes$type == "railroad" & game$map$routes$from >= "C2003"] <- "unbuilt"
  expect_no_error(begin_construction(game, "railroad", "Railwaymen", "C2004"))
  refused(begin_construction(game, "railroad", "Railwaymen", c("C2004", "C2005")), "24.62", "one hex at a time")
  refused(begin_construction(game, "railroad", "Railwaymen", "C2003"), "24.62", "one hex at a time")
  axis <- on(game, "construction", "axis") |>
    add_custom_unit("Bahnbau", "German", "C2006", points("m", 3, "German"), category = "construction")
  refused(begin_construction(axis, "railroad", "Bahnbau", "C2106"), "54.42", "lays no new track")
})

fleet <- function(key, side = "commonwealth", ...) {
  on(field(air = TRUE), key, side) |>
    add_ship("Warspite", "BB", 6, 12, "C2305") |>
    add_custom_unit("Coast guns", "Italian", "C2305", points("105/28 Gun", 6, "Italian"), category = "artillery")
}

test_that("30.35, 30.37: ships are fired at in the hex of the guns and repaired in port", {
  game <- fleet("barrage", "axis")
  expect_no_error(fire_at_ships(game, "Coast guns", "Warspite", roll = 33))
  refused(fire_at_ships(edit_unit(game, "Coast guns", hex = "C2304"), "Coast guns", "Warspite", roll = 33), "30.35", "own hex")
  hurt <- on(game, "fleet")
  hurt$ships$current <- 3
  refused(repair_ship(hurt, "Warspite"), "30.37", "in port")
  hurt$ships$hex <- "Alexandria"
  expect_no_error(repair_ship(hurt, "Warspite"))
})

test_that("30.41: the raid on Alexandria is made from July 1941", {
  game <- on(field(air = TRUE), "air missions", "axis")
  game$clock$turn <- 1
  refused(chariot_attack(set_mark(game, "chariot raid", "planned", 1, "game")), "30.41", "July 1941")
})

columns <- function(game) {
  add_custom_unit(game, "Lorries", "Commonwealth", "C2002", trucks = c(0, 10, 0)) |>
    add_custom_unit("Drafts", "Commonwealth", "C2002", points("m", 3), category = "replacement") |>
    add_custom_unit("Gunners", "Commonwealth", "C2002", points("25-pounder Gun", 3), category = "replacement")
}

test_that("20.44, 53.24: who rides on trucks, and what loading takes", {
  game <- on(columns(field()), "reorganization")
  loaded <- attach_unit(game, "Drafts", "Lorries")
  expect_equal(unit_of(loaded, "Drafts")$attached_to, id(game, "Lorries"))
  refused(attach_unit(game, "Gunners", "Lorries"), "20.44", "infantry points")
  spent <- unit_cpa(game, id(game, "Lorries"))
  refused(attach_unit(edit_unit(game, "Lorries", cp_spent = spent), "Drafts", "Lorries"), "53.24", "no points left")
  refused(detach_unit(edit_unit(loaded, "Lorries", cp_spent = spent), "Drafts"), "53.24", "no points left")
})

test_that("8.97: trucks change hands in one hex", {
  game <- on(columns(field()), "reorganization") |> add_custom_unit("Foot", "Commonwealth", "C2002", points())
  expect_equal(unit_of(split_trucks(game, "Foot", "Lorries", c(0, 1, 0)), "Foot")$medium, 1)
  refused(split_trucks(edit_unit(game, "Foot", hex = "C2003"), "Foot", "Lorries", c(0, 1, 0)), "8.97", "same hex")
})

test_that("8.73, 54.34: who may take the train", {
  game <- on(field(), "rail") |> add_custom_unit("Foot", "Commonwealth", "C2002", points())
  expect_equal(unit_of(rail_move(game, "Foot", c("C2002", "C2003")), "Foot")$hex, "C2003")
  refused(rail_move(panzers(game, "C2102"), "Foot", c("C2002", "C2003")), "8.73", "do not go by rail")
  axis <- on(game, "convoy schedule", "axis") |> set_mark(sprintf("C20%02d", 4:9), "rail held", 1, "game") |> add_custom_unit("Bersaglieri", "Italian", "C2006", points("m", 6, "Italian")) |>
    set_mark("axis", "rolling stock", 50, "game") |> set_mark("railway", "closed", 1, "stage")
  expect_no_error(rail_move(set_mark(axis, "railway", "closed", 0, "stage"), "Bersaglieri", c("C2006", "C2005")))
  refused(rail_move(axis, "Bersaglieri", c("C2006", "C2005")), "54.34", "closed this stage")
})

test_that("19.71: a battle group is formed from units that are free, within the stacking limit", {
  game <- on(field(), "reorganization", "axis") |>
    add_custom_unit("I Bn", "German", "C2006", points("m", 6, "German")) |>
    add_custom_unit("II Bn", "German", "C2006", points("m", 6, "German"))
  expect_no_error(form_battle_group(game, c("I Bn", "II Bn")))
  taken <- edit_unit(game, "II Bn", attached_to = id(game, "I Bn"))
  refused(form_battle_group(taken, c("I Bn", "II Bn")), "19.71", "not attached")
})

test_that("19.63, 20.43: what revives a headquarters", {
  game <- on(columns(field()), "reorganization") |>
    add_custom_unit("Staff", "Commonwealth", "C2002", category = "headquarters", stacking = 1) |>
    add_custom_unit("Foot", "Commonwealth", "C2003", points()) |>
    edit_unit("Drafts", training = 9) |>
    edit_unit("Gunners", training = 9)
  game <- edit_unit(game, "Staff", headquarters = TRUE, active = FALSE)
  game <- edit_unit(game, "Foot", assigned_to = id(game, "Staff"))
  expect_true(unit_of(rebuild_headquarters(game, "Staff", "Drafts"), "Staff")$active)
  refused(rebuild_headquarters(game, "Staff", "Gunners"), "19.63", "infantry replacement points")
  refused(rebuild_headquarters(edit_unit(game, "Drafts", training = 0), "Staff", "Drafts"), "20.43", "not trained")
})

test_that("54.14, 24.9, 24.17: dumps are built out of the enemy's reach and blown up where they lie", {
  game <- on(field(logistics = TRUE), "construction") |>
    add_custom_unit("Foot", "Commonwealth", "C2002", points()) |>
    add_dump("C2002", "commonwealth", ammunition = 60, fuel = 60, stores = 60, water = 60)
  expect_no_error(build_dump(game, "Foot"))
  signals <- add_custom_unit(game, "Signals", "Commonwealth", "C2002", category = "sgsu")
  refused(build_dump(supplied(edit_unit(signals, "Foot", hex = "C2009"), "C2003"), "Signals"), "24.17", "zone of control")
  refused(build_dump(supplied(game, "C2003"), "Foot"), "24.17", "zone of control")
  refused(build_dump(signals, "Signals"), "24.9", "no strength point")
  expect_no_error(demolish_dump(game, "Foot", roll = 3))
  refused(demolish_dump(edit_unit(game, "Foot", hex = "C2001"), "Foot", roll = 3), "54.14", "no dump")
})

test_that("24.0, 24.15, 24.17, 54.42: the crew and the site of a project", {
  game <- builders()
  expect_no_error(started <- start_project(game, "minefield", "Sappers"))
  refused(start_project(edit_unit(game, "Sappers", hex = "C2004"), "minefield", c("Sappers", "Railwaymen")), "24.0", "one hex")
  refused(start_project(started, "minefield", "Sappers"), "24.15", "one project")
  refused(start_project(edit_unit(game, "Sappers", hex = "C2001"), "minefield", "Sappers"), "24.17", "may not be built")
  refused(start_project(game, "railroad", "Sappers"), "24.17", "cannot build")
  axis <- on(game, "construction", "axis") |> add_custom_unit("Bahnbau", "German", "C2006", points("m", 3, "German"), category = "construction")
  refused(start_project(axis, "railroad", "Bahnbau"), "54.42", "lays no new track")
})

test_that("22.13, 21.63: repair out of the enemy's reach and towing within the allowance", {
  game <- drop_vehicles(field(), "C2002", "Commonwealth", "Matilda Mk.II", "broken down", 2, "commonwealth")
  mended <- repair_vehicles(on(game, "maintenance"), "C2002", "Matilda Mk.II", roll = 6)
  expect_gt(nrow(mended$log), nrow(game$log))
  refused(repair_vehicles(on(panzers(game, "C2003"), "maintenance"), "C2002", "Matilda Mk.II", roll = 6), "22.13", "No repair is possible")
  towed <- tow_vehicles(on(game, "towing"), "C2002", "Matilda Mk.II", "C2003")
  expect_equal(unique(towed$vehicles$hex), "C2003")
  refused(tow_vehicles(on(game, "towing"), "C2002", "Matilda Mk.II", "C2203"), "21.63", "at most")
})

test_that("21.55: captured vehicles are put on a free path", {
  game <- field() |> add_custom_unit("Foot", "Commonwealth", "C2002", points())
  game <- drop_vehicles(game, "C2002", "German", "Pz III H", "captured", 2, "commonwealth") |>
    set_mark("vehicles C2002", "captured", id(game, "Foot"), "segment")
  expect_equal(tow_captured(game, "Foot", "C2002", "Pz III H", "C2003")$vehicles$hex, "C2003")
  refused(tow_captured(game, "Foot", "C2002", "Pz II", "C2003"), "21.55", "no captured")
  refused(tow_captured(panzers(game, "C2004"), "Foot", "C2002", "Pz III H", "C2003"), "21.55", "may not cross")
})

test_that("19.62, 20.41: anti-tank points for a unit in play, in its hex, and no more than there are", {
  game <- on(field(), "reorganization") |>
    add_custom_unit("Foot", "Commonwealth", "C2002", points()) |>
    add_custom_unit("Pieces", "Commonwealth", "C2002", points("6-pounder", 3), category = "replacement") |>
    add_custom_unit("Drafts", "Commonwealth", "C2002", points("m", 3), category = "replacement") |>
    edit_unit("Pieces", training = 9) |>
    edit_unit("Drafts", training = 9)
  refused(augment_anti_tank(edit_unit(game, "Foot", active = FALSE), "Foot", "Pieces"), "19.62", "eliminated")
  refused(augment_anti_tank(edit_unit(game, "Foot", hex = "C2003"), "Foot", "Pieces"), "20.41", "in the hex")
  refused(augment_anti_tank(game, "Foot", "Drafts"), "19.93", "anti-tank replacement points")
  refused(augment_anti_tank(game, "Foot", "Pieces", points = 4), "20.41", "not that many")
})

hauliers <- function(...) {
  field(logistics = TRUE, ...) |>
    add_custom_unit("Convoy", "Commonwealth", "C2002", trucks = c(0, 20, 0)) |>
    add_custom_unit("Lorries", "Commonwealth", "C2002", trucks = c(0, 1, 0)) |>
    add_custom_unit("Matildas", "Commonwealth", "C2002", points("Matilda Mk.II", 2)) |>
    add_custom_unit("Sappers", "Commonwealth", "C2002", points("m", 3), category = "engineer")
}

test_that("49.17: fuel is siphoned in one hex, up to what the taker holds", {
  game <- on(hauliers(), "movement") |> add_dump("C2002", "commonwealth", fuel = 1)
  game$supplies$fuel[] <- 0
  game <- put_supplies(game, "C2002", "commonwealth", "load", as.character(id(game, "Convoy")), fuel = 500)
  expect_no_error(siphon_fuel(game, "Convoy", "Matildas", 1))
  refused(siphon_fuel(edit_unit(game, "Matildas", hex = "C2003"), "Convoy", "Matildas", 1), "49.17", "same hex")
  refused(siphon_fuel(game, "Convoy", "Matildas", 400), "49.17", "holds at most")
  wrecks <- drop_vehicles(game, "C2002", "German", "Pz III H", "abandoned", 2, "axis")
  wrecks <- put_supplies(wrecks, "C2002", "axis", "wreck", NA_character_, fuel = 500)
  refused(siphon_fuel(wrecks, "vehicles", "Matildas", 400), "49.17", "holds at most")
})

test_that("53.32: there must be an abandoned vehicle to recover", {
  game <- on(hauliers(), "movement") |> drop_vehicles("C2003", "Commonwealth", "Matilda Mk.II", "abandoned", 2, "commonwealth")
  expect_equal(nrow(recover_vehicles(game, "Sappers", "C2003", "Matilda Mk.II")$vehicles), 0)
  refused(recover_vehicles(game, "Sappers", "C2003", "Stuart M3"), "53.32", "No abandoned")
})

test_that("54.35, 54.3, 8.78: what the railway carries for the Commonwealth", {
  game <- on(field(logistics = TRUE), "rail") |> add_dump("C2002", "commonwealth", fuel = 100) |> add_dump("C2008", "commonwealth")
  expect_no_error(rail_supplies(game, "C2002", "C2008", "fuel", 100))
  refused(rail_supplies(game, "C2002", "C2008", "fuel", 101), "54.35", "does not hold")
  refused(rail_supplies(on(stocked(), "rail"), "C2002", "C2008", "fuel", 1), "54.3", "Without the logistics game")
  refused(rail_supplies(panzers(game, "C2009"), "C2002", "C2008", "fuel", 100), "8.78", "Axis combat unit")
})

test_that("48.0, 56.21, 56.34: cargo by sea", {
  game <- on(field(logistics = TRUE), "tactical shipping") |> add_dump(port_hexes("Alexandria")[1], "commonwealth", fuel = 100) |> add_dump(port_hexes("Tobruk")[1], "commonwealth")
  expect_no_error(ship_supplies(game, "Alexandria", "Tobruk", fuel = 80))
  refused(ship_supplies(game, "Alexandria", "Tobruk"), "48.0", "Nothing is shipped")
  last <- field(logistics = TRUE)
  last$clock$turn <- max(which(!is.na(purrr::map_chr(1:111, convoy_level))))
  refused(roll_convoy_tonnage(last, 3), "56.21", "no letter")
  tripoli <- on(field(logistics = TRUE), "truck convoy", "axis") |>
    add_coastal_ship("Coaster", "Tripoli", 500) |>
    add_dump(port_hexes("Tripoli")[1], "axis", ammunition = 100, fuel = 100)
  expect_no_error(sail_coastal(tripoli, "Coaster", "Benghazi", c(fuel = 8)))
  tripoli$supplies$ammunition[tripoli$supplies$holder %in% "Coaster"] <- 1
  refused(sail_coastal(tripoli, "Coaster", "Benghazi", c(fuel = 8)), "56.34", "one kind of cargo")
})

test_that("55.22, 55.26, 24.17: harbour work", {
  here <- port_hexes("Tobruk")[1]
  game <- on(field(logistics = TRUE), "construction") |>
    add_custom_unit("Sappers", "Commonwealth", here, points("m", 3), category = "engineer") |>
    add_custom_unit("Pontoniers", "Commonwealth", here, points("m", 3), category = "engineer") |>
    add_dump(here, "commonwealth", ammunition = 500, stores = 500, water = 500)
  blocked <- block_port(game, "Sappers", "Tobruk")
  expect_equal(blocked$ports$blocked[blocked$ports$port == "Tobruk"], 1)
  refused(block_port(set_port(game, "Tobruk", level = 0), "Sappers", "Tobruk"), "55.22", "level zero")
  game$map <- printed_map()
  refused(block_port(supplied(game, "C4806"), "Sappers", "Tobruk"), "24.17", "zone of control")
  refused(clear_port(blocked, "Pontoniers", "Tobruk"), "55.26", "one level")
})

planes_up <- function(...) {
  field(air = TRUE, ...) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    add_planes("Blenheim Mk. IV", 12, "C2002", squadron = "55 Sqn") |>
    add_planes("Wellington Mk. I", 12, "C2002", squadron = "37 Sqn") |>
    add_planes("Bf. 109E", 12, "C2009", "German", "JG 27") |>
    add_planes("Ju. 87B", 9, "C2009", "German", "StG") |>
    add_custom_unit("Foot", "Italian", "C2005", points("s", 6, "Italian")) |>
    add_custom_unit("Tanks", "Italian", "C2005", points("M 13/40", 4, "Italian"))
}
marked_plane <- function(game, squadron, mark, value) set_mark(game, squadron, mark, value, "turn")
emptied <- function(game, squadron, column, value = 0) {
  game$planes[[column]][game$planes$squadron == squadron] <- value
  game
}

test_that("34.12, 37.15, 39.11, 41.14: what is ordered before a flight", {
  game <- planes_up()
  expect_no_error(fly_mission(game, "55 Sqn", "C2005", "bomb"))
  refused(fly_mission(game, "55 Sqn", "C2005", "bomb", configuration = 9), "34.12", "no configuration")
  refused(fly_mission(game, "55 Sqn", "C2005", "picnic"), "39.11", "is no mission")
  refused(fly_mission(emptied(game, "55 Sqn", "armed"), "55 Sqn", "C2005", "bomb"), "41.14", "not armed")
  refused(fly_mission(game, "55 Sqn", "C2005", "bomb", count = 2.5), "37.15", "Whole planes")
})

test_that("41.12, 41.34, 40.52: what kinds of target there are", {
  game <- planes_up()
  expect_no_error(fly_mission(game, "55 Sqn", "C2005", "bomb", aim = "units"))
  refused(fly_mission(game, "55 Sqn", "C2005", "bomb", aim = "morale"), "41.12", "no kind of target")
  refused(fly_mission(game, "33 Sqn", "C2005", "strafe", aim = "morale"), "40.52", "no kind of target")
  refused(fly_mission(game, "55 Sqn", "C2005", "bomb", aim = "coastal shipping"), "41.34", "cannot be bombed")
})

test_that("42.25: a hex is not reconnoitred while it is bombed", {
  game <- planes_up() |> add_planes("167 Maryland", 6, "C2002", squadron = "39 Sqn")
  expect_no_error(fly_mission(game, "39 Sqn", "C2005", "reconnaissance"))
  refused(fly_mission(fly_mission(game, "55 Sqn", "C2005", "bomb"), "39 Sqn", "C2005", "reconnaissance"), "42.25", "being bombed")
})

test_that("41.14, 40.51, 40.53, 40.65: what planes over the target may do", {
  game <- planes_up() |> fly_mission("55 Sqn", "C2005", "bomb") |> fly_mission("33 Sqn", "C2005", "strafe") |>
    add_planes("Hurricane Mk. IID", 6, "C2002", squadron = "6 Sqn") |>
    fly_mission("6 Sqn", "C2005", "strafe", configuration = 2)
  expect_no_error(drop_bombs(game, "55 Sqn", "units", "Foot", roll = 33))
  refused(drop_bombs(emptied(game, "55 Sqn", "armed"), "55 Sqn", "units", "Foot", roll = 33), "41.14", "no bombs")
  refused(strafe_target(game, "55 Sqn", "infantry", "Foot", roll = 33), "40.51", "no strafing mission")
  expect_no_error(strafed <- strafe_target(game, "33 Sqn", "infantry", "Foot", roll = 33, dice = c(1, 1, 1)))
  refused(strafe_target(emptied(strafed, "33 Sqn", "armed", 12), "33 Sqn", "infantry", "Foot", roll = 33), "40.53", "one target")
  expect_no_error(strafe_target(game, "6 Sqn", "armor", "Tanks", roll = 33, dice = c(1, 1, 1)))
  refused(strafe_target(game, "6 Sqn", "armor", "Foot", roll = 33), "40.65", "armor protection rating")
})

test_that("45.11: planes fight enemy planes that are in the air in one hex", {
  game <- planes_up() |>
    fly_mission("33 Sqn", "C2005", "CAP-O") |>
    fly_mission("JG 27", "C2005", "CAP-O", count = 8)
  expect_no_error(resolve_air_combat(game, "33 Sqn", "JG 27", rolls = rep(33, 40)))
  refused(resolve_air_combat(game, integer(), integer()), "45.11", "no planes in the air")
  friends <- fly_mission(game, "55 Sqn", "C2005", "bomb")
  refused(resolve_air_combat(friends, "33 Sqn", "55 Sqn"), "45.11", "enemy planes in one hex")
})

test_that("45.32, 45.25: how many fighters attack the screened planes, once each", {
  game <- planes_up() |>
    fly_mission("33 Sqn", "C2005", "CAP-O") |>
    fly_mission("StG", "C2005", "bomb")
  refused(resolve_air_combat(game, "33 Sqn", "StG", count = 13), "45.32", "12 planes in the hex")
  once <- resolve_air_combat(game, "33 Sqn", "StG", count = 12, rolls = rep(11, 60))
  refused(resolve_air_combat(once, "33 Sqn", "StG", rolls = rep(11, 60)), "45.25", "attacks once")
})

test_that("40.31, 37.15, 40.32, 39.16: planes held back to scramble", {
  game <- planes_up()
  expect_no_error(assign_scramble(game, "33 Sqn", 6))
  refused(assign_scramble(game, "55 Sqn", 6), "40.31", "may not scramble")
  refused(assign_scramble(game, "33 Sqn", 1.5), "37.15", "Whole planes")
  refused(assign_scramble(game, "33 Sqn", 40), "37.15", "planes ready")
  refused(assign_scramble(marked_plane(game, "33 Sqn", "role", 2), "33 Sqn", 6), "39.16", "strategic missions")
})

over <- function(game, ...) fly_mission(game, ...)

test_that("40.31 to 40.34, 39.11: planes scramble to one hex, past no other fighters", {
  game <- over(planes_up(), "StG", "C2005", "bomb")
  expect_no_error(up <- scramble_planes(game, "33 Sqn", "C2005", roll = 6))
  guarded <- over(game, "JG 27", "C2004", "CAP-O", count = 8)
  refused(scramble_planes(guarded, "33 Sqn", "C2005", roll = 6, path = c("C2003", "C2004")), "40.33", "other enemy fighters")
  refused(scramble_planes(panzers(game, "C2003"), "33 Sqn", "C2005", roll = 6), "39.11", "next to")
  refused(scramble_planes(set_mark(game, "33 Sqn", "scrambled to C2004", 1, "stage"), "33 Sqn", "C2005", roll = 6), "40.34", "not split")
  refused(scramble_planes(emptied(game, "33 Sqn", "refitted"), "33 Sqn", "C2005", roll = 6), "37.15", "no planes ready")
  strict <- on(game, "air assignment")
  refused(scramble_planes(strict, "33 Sqn", "C2005", roll = 6), "40.32", "Only planes assigned")
  expect_no_error(scramble_planes(assign_scramble(strict, "33 Sqn", 6), "33 Sqn", "C2005", roll = 6))
})

test_that("40.23, 40.27: who intercepts", {
  game <- over(planes_up(), "StG", "C2005", "bomb")
  patrol <- over(game, "33 Sqn", "C2006", "CAP-O", count = 3)
  expect_no_error(intercept_mission(patrol, "33 Sqn", "StG", c("C2008", "C2007", "C2006", "C2005"), rolls = rep(33, 40)))
  refused(intercept_mission(over(game, "33 Sqn", "C2006", "CAP-O", count = 2), "33 Sqn", "StG", c("C2007", "C2005")), "40.23", "Three fighters")
  refused(intercept_mission(over(game, "33 Sqn", "C2006", "CAP-D"), "33 Sqn", "StG", c("C2007", "C2005")), "40.27", "not on offensive patrol")
})

test_that("41.46, 41.47: a search at night is made by a patrol for a night mission", {
  game <- planes_up() |> add_planes("He. 111", 9, "C2009", "German", "KG 26")
  raid <- over(game, "KG 26", "C2005", "bomb", night = TRUE)
  expect_no_error(search_at_night(over(raid, "33 Sqn", "C2005", "CAP-D"), "33 Sqn", roll = 6))
  refused(search_at_night(over(raid, "55 Sqn", "C2005", "bomb"), "55 Sqn", roll = 6), "41.47", "flies no patrol")
  by_day <- over(game, "KG 26", "C2005", "bomb")
  refused(search_at_night(over(by_day, "33 Sqn", "C2005", "CAP-D"), "33 Sqn", roll = 6), "41.46", "night mission")
})

test_that("45.7: only fighter-bombers jettison bombs", {
  refused(jettison(over(planes_up(), "55 Sqn", "C2005", "bomb"), "55 Sqn", "bombs"), "45.7", "Only fighter-bombers")
})

test_that("37.32, 37.34, 36.15: how far and where to an emergency flight goes", {
  game <- panzers(planes_up(), "C2003") |> add_work("C2008", "airfield", 6, "commonwealth")
  expect_no_error(emergency_flight_from(game, "33 Sqn", "C2008", rolls = rep(3, 12)))
  refused(emergency_flight_from(emptied(game, "33 Sqn", "fuelled"), "33 Sqn", "C2008"), "37.32", "no fuelled planes")
  refused(emergency_flight_from(game, "33 Sqn", "C2008", distance = 900), "37.34", "out of range")
  refused(emergency_flight_from(panzers(game, "C2008", "More panzers"), "33 Sqn", "C2008"), "36.15", "Enemy combat units hold")
})

test_that("36.13, 34.11, 36.15: where planes land whose base was lost", {
  game <- over(planes_up(), "33 Sqn", "C2004", "CAP-O") |> panzers("C2002") |> add_work("C2008", "airfield", 6, "commonwealth")
  expect_no_error(land_elsewhere(game, "33 Sqn", "C2008"))
  refused(land_elsewhere(game, "33 Sqn", "C2007"), "36.13", "no facility")
  refused(land_elsewhere(panzers(game, "C2008", "More panzers"), "33 Sqn", "C2008"), "36.15", "Enemy combat units hold")
})

test_that("41.39, 41.14, 42.21, 42.31, 45.61: orders for a mission the planes do not fly", {
  game <- over(planes_up(), "55 Sqn", "C2005", "bomb")
  refused(lay_mines(game, "55 Sqn"), "41.39", "no mining mission")
  refused(reconnoitre_hex(game, "55 Sqn"), "42.21", "no reconnaissance mission")
  refused(deliver_by_air(game, "55 Sqn"), "42.31", "no transport mission")
  refused(recover_planes(on(game, "air maintenance"), "No Sqn"), "45.61", "no base")
})

test_that("35.21, 35.22, 35.12: which planes a squadron takes over, and who is overrun", {
  game <- planes_up() |> add_planes("Hurricane Mk. I", 4, "C2002", squadron = "73 Sqn")
  expect_no_error(reassign_planes(game, "33 Sqn", "73 Sqn", 2))
  refused(reassign_planes(game, "55 Sqn", "73 Sqn", 2), "35.21", "does not take")
  refused(reassign_planes(game, "33 Sqn", "73 Sqn", 13), "35.22", "has 12 planes")
  refused(overrun_sgsu(game, "Foot"), "35.12", "no ground support unit")
})

test_that("30.15, 30.17, 27.7, 27.72: ships and commandos", {
  game <- on(field(air = TRUE), "fleet") |>
    add_ship("Warspite", "BB", 6, 12, "Alexandria") |>
    add_custom_unit("Foot", "Commonwealth", "Alexandria", points()) |>
    add_custom_unit("Layforce", "Commonwealth", "Alexandria", points())
  expect_no_error(board_commandos(game, "Layforce", "Warspite"))
  refused(board_commandos(game, "Foot", "Warspite"), "27.7", "no commando unit")
  refused(board_commandos(edit_unit(game, "Layforce", hex = "C2002"), "Layforce", "Warspite"), "27.72", "in Alexandria")
  refused(sail(add_ship(game, "San Giorgio", "SG", 4, 4, "C2305"), "San Giorgio", "Alexandria"), "30.17", "may not move")
  refused(sail(edit_unit(game, "Layforce", hex = "Alexandria") |> add_ship("Ajax", "CL", 3, 6, "C2304"), "Ajax", "C2305", commandos = "Layforce"), "30.15", "in Alexandria only")
  off <- printed_map()$hexes
  out <- setdiff(unlist(purrr::map(off$hex[off$coastal %in% TRUE & substr(off$hex, 1, 1) == "D"], hex_neighbours)), off$hex)
  out <- out[purrr::map_lgl(out, is_sea)][1]
  refused(sail(game, "Warspite", out, commandos = "Layforce"), "27.72", "no coastal hex")
})

test_that("30.5, 30.55, 30.56, 30.58: who goes by sea, and through which ports", {
  home <- port_hexes("Alexandria")[1]
  game <- on(field(), "truck convoy") |>
    add_custom_unit("Foot", "Commonwealth", home, points()) |>
    add_custom_unit("Bersaglieri", "Italian", home, points("m", 6, "Italian"))
  alone <- edit_unit(game, "Bersaglieri", hex = "C2002")
  expect_equal(unit_of(move_by_sea(alone, "Foot", "Alexandria", "Tobruk"), "Foot")$hex, port_hexes("Tobruk")[1])
  refused(move_by_sea(alone, "Bersaglieri", "Alexandria", "Tobruk"), "30.5", "Only the Commonwealth")
  refused(move_by_sea(edit_unit(alone, "Foot", hex = "C2003"), "Foot", "Alexandria", "Tobruk"), "30.55", "is not in")
  refused(move_by_sea(game, "Foot", "Alexandria", "Tobruk"), "30.56", "ports the Commonwealth controls")
  refused(move_by_sea(set_port(alone, "Tobruk", blocked = 4), "Foot", "Alexandria", "Tobruk"), "30.58", "handles no troops")
})

raiding <- function(...) {
  on(field(...), "movement") |>
    add_custom_unit("LRDG 1", "Commonwealth", "C2002", strength_of()[0, ], "raider", 0) |>
    add_custom_unit("Cars", "Commonwealth", "C2002", points("Mark VI Light", 3)) |>
    add_custom_unit("Pioneers", "German", "C2005", points("s", 4, "German")) |>
    add_custom_unit("Kolonne", "German", "C2004", trucks = c(0, 10, 0)) |>
    marked("LRDG 1", "raider fuel") |>
    marked("LRDG 1", "raider water")
}

test_that("27.35, 27.43, 27.5, 27.51: what a raider does", {
  game <- raiding()
  expect_no_error(move_raider(game, "LRDG 1", "C2003"))
  watched <- panzers(game, "C2104")
  expect_no_error(move_raider(watched, "LRDG 1", c("C2003", "C2103"), rolls = c(1, 1)))
  refused(move_raider(watched, "LRDG 1", c("C2003", "C2103"), rolls = 1), "27.43", "spotting die")
  expect_equal(unit_of(move_unit(watched, "LRDG 1", "C2003", rolls = 1), "LRDG 1")$active, TRUE)
  expect_false(unit_of(move_unit(watched, "LRDG 1", "C2003", rolls = 6), "LRDG 1")$active)
  refused(move_unit(edit_unit(game, "LRDG 1", cp_spent = raider_values()$cpa), "LRDG 1", "C2003"), "27.37", "never exceed")
  refused(supply_raider(game, "Cars"), "27.35", "no raider")
  near <- edit_unit(game, "LRDG 1", hex = "C2003")
  expect_no_error(raid_hex(near, "LRDG 1", "C2004", "convoy", roll = 3, spot_roll = 1))
  refused(raid_hex(edit_unit(near, "Cars", hex = "C2003"), "Cars", "C2004", "convoy", roll = 3), "27.5", "no raider")
  refused(raid_hex(near, "LRDG 1", "C2004", "canteen", roll = 3), "27.51", "no target of a raid")
})

test_that("27.44: only a unit in the hex of an enemy raider looks for it", {
  game <- raiding()
  expect_no_error(spot_raider(edit_unit(game, "Pioneers", hex = "C2002"), "Pioneers", "LRDG 1", roll = 1))
  refused(spot_raider(game, "Pioneers", "LRDG 1", roll = 1), "27.44", "not in the hex")
  refused(spot_raider(game, "Cars", "LRDG 1", roll = 1), "27.44", "not in the hex")
})

test_that("27.59, 27.37: a raider meets an enemy convoy and leaves for at most five points", {
  game <- on(raiding(), "truck convoy", "axis") |> edit_unit("LRDG 1", hex = "C2003")
  expect_no_error(intercept_convoy(game, "LRDG 1", "Kolonne", roll = 3, spot_roll = 1, exit_path = "C2003"))
  refused(intercept_convoy(game, "Cars", "Kolonne", roll = 3), "27.59", "raider intercepts an enemy truck convoy")
  refused(intercept_convoy(game, "LRDG 1", "Kolonne", roll = 3, spot_roll = 1, exit_path = c("C2104", "C2204", "C2203")), "27.59", "at most five")
  tired <- edit_unit(game, "LRDG 1", cp_spent = raider_values()$cpa - raid_cp("convoy"))
  refused(intercept_convoy(tired, "LRDG 1", "Kolonne", roll = 3, spot_roll = 1, exit_path = "C2003"), "27.37", "too few points")
})

test_that("27.61, 27.72, 27.82: raids that belong to one unit", {
  game <- raiding() |> add_custom_unit("Rommel", "German", "C2003", category = "headquarters")
  refused(raid_on_rommel(game, "Cars", roll = 7), "27.61", "Long Range Desert Group")
  refused(sas_raid(game, "Cars", roll = 3), "27.82", "not the SAS")
  refused(land_commandos(add_custom_unit(game, "Layforce", "Commonwealth", "Alexandria", points()), "Layforce", "C9999"), "27.72", "no hex")
})

test_that("16.14, 16.43: how much goes on patrol, and how many dummy tanks stand", {
  game <- on(raiding(), "patrol")
  expect_no_error(send_patrol(game, "Cars", "C2005", 2, rolls = c(3, 3, 3)))
  refused(send_patrol(set_mark(game, "C2005", "patrol points received", 2, "stage"), "Cars", "C2005", 2, rolls = c(3, 3, 3)), "16.14", "three patrol points")
  works <- on(raiding(), "construction") |> add_custom_unit("Foot", "Commonwealth", "C2002", points())
  expect_no_error(place_dummy_tanks(works, "C2002"))
  for (hex in c("C1801", "C1802", "C1803")) works <- add_work(works, hex, "dummy tanks", 1, "commonwealth")
  refused(place_dummy_tanks(works, "C2002"), "16.43", "at most three")
})

test_that("28.12, 28.14, 28.22, 28.24, 28.25: prisoners, guards and escapees", {
  held <- function(game, hex, side, points) {
    game$prisoners <- dplyr::bind_rows(game$prisoners, tibble::tibble(hex = hex, side = side, points = points, guards = 0, nation = "German"))
    game
  }
  game <- on(field(), "truck convoy") |> add_custom_unit("Foot", "Commonwealth", "C2002", points())
  taken <- held(game, "C2002", "commonwealth", 10) |> set_mark("C2002", "prisoners taken", 1, "stage")
  expect_no_error(move_prisoners_free(taken, "C2002", "C2003"))
  refused(move_prisoners_free(held(game, "C2002", "commonwealth", 10), "C2002", "C2003"), "28.12", "right after the surrender")
  refused(move_prisoners_free(held(taken, "C2003", "commonwealth", 31), "C2002", "C2003"), "28.14", "No more than")
  refused(return_guards(game, "Foot"), "28.22", "no guard unit")
  loose <- held(game, "C2005", "escaped from commonwealth", 5)
  expect_no_error(move_escapees(loose, "C2005", "C2006"))
  refused(move_escapees(game, "C2005", "C2006"), "28.24", "no escapees")
  expect_no_error(recapture_escapees(edit_unit(loose, "Foot", hex = "C2005"), "C2005"))
  refused(recapture_escapees(game, "C2005"), "28.25", "no escapees")
})

opened <- function(...) scenario_game("Graziani's Offensive", ..., map = printed_map())
begun <- function(game) set_mark(game, "game", "setup open", 0, "game")

test_that("59.42, 59.45, 60.31, 60.33, 60.34: before play begins, and never after it", {
  game <- opened(logistics = TRUE, air = TRUE) |>
    add_custom_unit("Foot", "Italian", "C4022", points("m", 6, "Italian"), trucks = c(0, 2, 0)) |>
    add_custom_unit("Column", "Italian", "C4022", trucks = c(0, 2, 0))
  expect_no_error(setup_load(game, "Foot", c(fuel = 10)))
  refused(setup_load(begun(game), "Foot", c(fuel = 10)), "59.45", "before play begins")
  expect_no_error(setup_trucks(game, "Column", "Foot", c(0, 1, 0)))
  refused(setup_trucks(begun(game), "Column", "Foot", c(0, 1, 0)), "59.42", "before play begins")
  refused(setup_trucks(game, "Foot", "Column", c(0, 1, 0)), "59.42", "not to convoys")
  refused(setup_trucks(game, "pool", "Foot", c(0, 1, 0)), "59.42", "no pool")
  expect_no_error(place_setup_trucks(game, "axis", "trucks: Tripoli", "Tripoli", c(0, 1, 0)))
  refused(place_setup_trucks(begun(game), "axis", "trucks: Tripoli", "Tripoli", c(0, 1, 0)), "60.33", "before play begins")
  refused(place_setup_trucks(game, "axis", "trucks: Tripoli", "C4807", c(0, 1, 0)), "60.33", "outside the area")
  refused(place_setup_trucks(game, "axis", "Dump 1", "C4510", c(0, 1, 0)), "60.34", "no second or third line trucks")
  refused(place_setup_dump(game, "axis", "trucks: Tripoli", "Tripoli"), "60.33", "no supplies")
  refused(place_setup_work(game, "axis", "Dump 1", "C4510"), "60.34", "no works")
  refused(place_setup_work(begun(game), "axis", "Dump 1", "C4510"), "60.34", "before play begins")
  refused(place_setup_dump(game, "axis", "Dump 1", "C4510", ammunition = 1e6), "60.34", "does not hold that much")
})

test_that("32.0, 32.14, 60.34, 60.44: supply units at set-up", {
  game <- opened(logistics = FALSE, air = TRUE)
  expect_no_error(once <- place_setup_supply_unit(game, "axis", "Dump 1", "C4510"))
  refused(place_setup_supply_unit(begun(game), "axis", "Dump 1", "C4510"), "60.34", "before play begins")
  refused(place_setup_supply_unit(game, "axis", "trucks: Tripoli", "Tripoli"), "60.33", "no supply units")
  refused(place_setup_supply_unit(game, "axis", "Dump 1", "D3714"), "60.34", "not a place for this pool")
  refused(place_setup_supply_unit(game, "axis", "Dump 1", "C4510", dummy = TRUE), "60.34", "left in this pool")
  refused(place_setup_supply_unit(full(game, "C4510", "axis"), "axis", "Dump 1", "C4510"), "32.14", "Too many supply units")
  refused(place_setup_trucks(game, "axis", "trucks: Tripoli", "Tripoli", c(0, 5, 0), load = c(fuel = 10)), "32.0", "Without the logistics rules")
})

test_that("59.33, 59.31, 59.34, 35.23: planes and pilots at set-up", {
  game <- opened(logistics = TRUE, air = TRUE)
  expect_no_error(placed <- place_setup_planes(game, "axis", "C.R. 42 Falco", "C4507"))
  refused(place_setup_planes(begun(game), "axis", "C.R. 42 Falco", "C4507"), "59.33", "before play begins")
  refused(place_setup_planes(game, "axis", "Ju. 87B", "C4507"), "59.31", "waiting to be placed")
  refused(place_setup_planes(game, "axis", "C.R. 42 Falco", "C4507", count = 5000), "59.31", "are left")
  expect_no_error(assign_setup_pilots(placed))
  refused(assign_setup_pilots(begun(placed)), "59.34", "before play begins")
})

test_that("59.66, 32.14: motorization points that start with a supply unit", {
  game <- opened(logistics = FALSE, air = TRUE) |> add_custom_unit("Column", "Italian", "C4510", trucks = c(0, 60, 0))
  expect_no_error(load_starting_points(game, "Column"))
  refused(load_starting_points(begun(game), "Column"), "59.66", "before play begins")
  refused(load_starting_points(full(game, "C4510", "axis"), "Column"), "32.14", "Too many supply units")
})

test_that("60.35, 30.6: ships at set-up", {
  game <- opened(logistics = TRUE, air = TRUE)
  port <- coastal_start_ports(1)[1]
  expect_no_error(place_setup_ship(game, "A", port))
  refused(place_setup_ship(begun(game), "A", port), "60.35", "before play begins")
  refused(place_setup_ship(game, "A", "Alexandria"), "60.35", "No coastal ship starts")
  refused(place_setup_ship(add_custom_unit(game, "Foot", "Commonwealth", port_hexes(port)[1], points()), "A", port), "60.35", "held by the enemy")
  afloat <- add_ship(game, "Dido", "CL", 3, 6, "Alexandria")
  refused(place_setup_ship(begun(afloat), "Dido", "Valletta"), "30.6", "before play begins")
})

cairo <- function() hexes_of("Cairo")[1]
refitting <- function(turn = 95) {
  game <- field(turn = turn, logistics = FALSE) |> add_units(sheet_unit("102nd Anti-tank Regt"), cairo())
  on(game, "reorganization") |>
    add_custom_unit("Deacons", "Commonwealth", cairo(), points("SP 6-pounder (Deacon)", 6), category = "replacement") |>
    edit_unit("Deacons", training = 9)
}

test_that("4.45: how the 102nd Anti-tank Regiment is refitted", {
  game <- refitting()
  me <- "102nd Anti-tank Regt"
  expect_no_error(begun <- begin_refit(game, me, "Deacons"))
  refused(begin_refit(edit_unit(game, me, hex = "C2002"), me, "Deacons"), "4.45", "refits in Cairo")
  refused(begin_refit(game, me), "4.45", "needs trained points")
  refused(begin_refit(edit_unit(game, "Deacons", training = 0), me, "Deacons"), "4.45", "no trained SP 6-pounder points")
  refused(finish_refit(begun, me), "4.45", "two game-turns")
  begun$clock$turn <- begun$clock$turn + 2
  expect_no_error(finish_refit(begun, me))
})

test_that("20.41, 20.43: upgrades take trained points in the hex of the unit", {
  rifles <- sheet_unit("1st KRRC")
  game <- on(field(turn = 87), "reorganization") |>
    add_units(rifles, "C2002") |>
    add_custom_unit("Drafts", "Commonwealth", "C2003", points("m", 9), category = "replacement")
  refused(upgrade_infantry_unit(game, rifles, "Drafts"), "20.41", "in the hex")
  refused(upgrade_recce_unit(game, rifles, "Drafts"), "20.41", "in the hex")
})

test_that("17.51, 17.52: to whom units surrender", {
  game <- panzers(field(), "C2003") |> add_custom_unit("Foot", "Commonwealth", "C2002", points())
  expect_no_error(voluntary_surrender(game, "C2002", "Panzers"))
  refused(voluntary_surrender(game, "C2001", "Panzers"), "17.51", "No unit in")
  climbing <- panzers(field(), "C2207") |> add_custom_unit("Matildas", "Commonwealth", "C2208", points("Matilda Mk.II", 3))
  refused(voluntary_surrender(climbing, "C2208", "Panzers"), "17.52", "could not move")
})

test_that("34.83: a die total is given for the pilots of each nation that receives them", {
  game <- field(air = TRUE)
  turn <- which(purrr::map_lgl(1:40, \(t) sum(pilots_arriving("Italian", t, 7)) > 0 && sum(pilots_arriving("Commonwealth", t, 7)) > 0))[1]
  expect_no_error(land_pilots(game, turn, 1, c(Commonwealth = 7, German = 7, Italian = 7)))
  refused(land_pilots(game, turn, 1, c(Italian = 7)), "34.83", "Two dice")
  refused(land_pilots(game, turn, 1, c(Commonwealth = 13, German = 7, Italian = 7)), "34.83", "Two dice")
})

test_that("41.45: no torpedoes at night", {
  game <- planes_up() |> add_planes("Beaufort Mk. I", 12, "C2002", squadron = "39 Sqn")
  game$map <- printed_map()
  raid <- fly_mission(game, "39 Sqn", "A4827", "bomb", distance = 10, aim = "port")
  expect_no_error(drop_bombs(raid, "39 Sqn", "port", roll = 33))
  refused(drop_bombs(set_mark(raid, flight_key("39 Sqn", "A4827"), "night", 1, "stage"), "39 Sqn", "port", roll = 33), "41.45", "at night")
})

test_that("39.44: night missions are not intercepted", {
  game <- planes_up() |> add_planes("He. 111", 9, "C2009", "German", "KG 26") |> over("33 Sqn", "C2006", "CAP-O", count = 3)
  expect_no_error(intercept_mission(over(game, "KG 26", "C2005", "bomb"), "33 Sqn", "KG 26", c("C2007", "C2006", "C2005"), rolls = rep(33, 40)))
  refused(intercept_mission(over(game, "KG 26", "C2005", "bomb", night = TRUE), "33 Sqn", "KG 26", c("C2007", "C2006", "C2005")), "39.44", "not intercepted")
})

test_that("36.3, 34.11: planes flee to a facility of their kind and within range", {
  game <- panzers(planes_up(), "C2003") |> add_work("C2008", "airfield", 6, "commonwealth") |> add_work("C2106", "flying boat basin", 1, "commonwealth")
  expect_no_error(emergency_flight_from(game, "37 Sqn", "C2008", rolls = rep(3, 12)))
  refused(emergency_flight_from(game, "37 Sqn", "C2106", rolls = rep(3, 12)), "36.3", "may not use")
  lost <- over(planes_up(), "33 Sqn", "C2004", "CAP-O") |> panzers("C2002") |> add_work("C2008", "airfield", 6, "commonwealth") |>
    add_work("Cairo", "airfield", 6, "commonwealth")
  far <- lost
  far$planes$target[far$planes$squadron == "33 Sqn"] <- "A0101"
  far$map$hexes <- bind_rows(far$map$hexes, mutate(far$map$hexes[1, ], hex = "A0101"))
  expect_no_error(land_elsewhere(lost, "33 Sqn", "C2008"))
  refused(land_elsewhere(far, "33 Sqn", "C2008"), "34.11", "out of range")
})

test_that("41.14: a mining mission without mines", {
  game <- planes_up() |> add_planes("He. 111", 9, "C2009", "German", "KG 26")
  game$map <- printed_map()
  sown <- fly_mission(game, "KG 26", port_hexes("Tobruk")[1], "mine", distance = 10)
  refused(lay_mines(emptied(sown, "KG 26", "armed"), "KG 26"), "41.14", "no mines")
  expect_no_error(lay_mines(sown, "KG 26", rolls = rep(3, 20)))
})

test_that("27.13: a raider is formed from a point", {
  game <- on(field(), "reorganization") |> add_custom_unit("Cars", "Commonwealth", "C2002", points("Stuart M3", 3), category = "recce")
  expect_no_error(form_raiders(game, "Cars"))
  bare <- game
  bare$strength$toe[bare$strength$unit_id == id(game, "Cars")] <- 0
  refused(form_raiders(bare, "Cars"), "27.13", "no point to give")
})

test_that("8.11, 8.13, 8.44, 10.23, 13.1: men who leave their vehicles behind", {
  game <- on(field(), "movement") |>
    add_custom_unit("Lorried", "Commonwealth", "C2004", points(), trucks = c(0, 6, 0))
  expect_equal(unit_of(leave_vehicles(game, "Lorried", "C1905"), "Lorried")$hex, "C1905")
  refused(leave_vehicles(game, "Lorried", "C2006"), "8.11", "not next to")
  refused(leave_vehicles(marked(game, "Lorried", "stopped"), "Lorried", "C1905"), "10.23", "may not move on")
  refused(leave_vehicles(panzers(game, "C1905"), "Lorried", "C1905"), "8.13", "enemy is in")
  refused(leave_vehicles(on(game, "retreat"), "Lorried", "C1905"), "13.1", "non-phasing")
  expect_no_error(leave_vehicles(on(game, "retreat", "axis"), "Lorried", "C1905"))
})

test_that("41.91, 12.44: units pinned by barrage and from the air", {
  game <- on(field(), "movement") |> add_custom_unit("Foot", "Commonwealth", "C2002", points())
  expect_equal(unit_of(move_unit(game, "Foot", "C2003"), "Foot")$hex, "C2003")
  refused(move_unit(edit_unit(game, "Foot", pinned = TRUE), "Foot", "C2003"), "12.44", "is pinned")
  bombed <- edit_unit(game, "Foot", air_pinned = TRUE)
  expect_no_error(move_unit(bombed, "Foot", "C2003"))
  refused(move_unit(panzers(bombed, "C2004"), "Foot", "C2003"), "41.91", "pinned from the air")
})

test_that("51.23: a unit on half rations does not retreat into a zone of control", {
  game <- on(edit_unit(facing(logistics = TRUE), "Matildas", active = FALSE), "retreat", "axis") |> edit_unit("Panzers", active = FALSE)
  flank <- supplied(add_dump(game, "C2202", "commonwealth", ammunition = 50, fuel = 50), "C2302")
  expect_no_error(retreat_before_assault(flank, "Foot", "C2202"))
  hungry <- marked(flank, "Foot", "half rations")
  refused(retreat_before_assault(hungry, "Foot", "C2202"), "51.23", "zone")
})

test_that("19.13, 20.76, 36.12: a second assignment, a wrong base, a full landing strip", {
  game <- on(columns(field()), "reorganization") |> add_custom_unit("Staff", "Commonwealth", "C2002", category = "headquarters", stacking = 1) |>
    edit_unit("Staff", headquarters = TRUE) |> add_custom_unit("Foot", "Commonwealth", "C2002", points())
  refused(assign_unit(edit_unit(game, "Foot", assigned_to = id(game, "Staff")), "Foot", "Staff"), "19.13", "assigned to")
  refused(return_formations(field(), "C2002"), "20.76", "Cairo or Alexandria")
  expect_no_error(return_formations(field(), "E1730"))
  crowded <- planes_up()
  crowded <- crowded |> add_work("C2007", "landing strip", 1, "commonwealth")
  for (i in 1:12) {
    outcome <- tryCatch(add_sgsu(crowded, "33 Sqn", "C2007"), rule_violation = identity)
    if (inherits(outcome, "rule_violation")) break
    crowded <- outcome
  }
  expect_equal(outcome$case, "36.12")
  expect_gt(i, 1)
})

test_that("34.81, 34.84: planes of the week arrive in their number, a tenth of the month at Malta", {
  game <- field(air = TRUE)
  game$clock$turn <- 11
  come <- function(base, count) tibble(plane = "Wellington Mk. I", base = base, count = count)
  most <- malta_arrival_limit(sum(planes_arriving(11)$month))
  expect_no_error(land_planes(game, 11, 1, come("Malta", most)))
  refused(land_planes(game, 11, 1, come("Malta", most + 1)), "34.81", "tenth")
  refused(land_planes(game, 11, 1, come("Cairo", 41)), "34.84", "Only 40")
})

test_that("54.34, 47.35: supply units by rail and by air", {
  game <- field() |> add_supply_unit("C2002", name = "S1")
  expect_no_error(rail_supply_units(game, "S1", "C2008"))
  refused(rail_supply_units(set_mark(game, "railway", "closed", 1, "stage"), "S1", "C2008"), "54.34", "closed this stage")
  depot <- field(air = TRUE) |> add_supply_unit("C2001", kind = "depot", name = "D1") |>
    add_custom_unit("7 Armd Div", "Commonwealth", "C2006", category = "headquarters", stacking = 5)
  refused(fly_supply_unit(depot, "D1", "C2006", planes = 500), "47.35", "Only regular supply units")
})

test_that("32.35, 56.33, 56.34: the ships that carry an Axis supply unit", {
  game <- field() |> add_supply_unit("Tripoli", "axis", name = "A1") |>
    add_coastal_ship("One", "Tripoli", tons = 1000) |> add_coastal_ship("Two", "Tripoli", tons = 1000) |> add_coastal_ship("Three", "Tripoli", tons = 1000)
  sail <- function(game, ships = c("One", "Two")) ship_supply_unit(game, "A1", "Tripoli", "Benghazi", ships = ships)
  sailed <- expect_no_error(sail(game))
  away <- game
  away$supplies$hex[away$supplies$holder == "Two"] <- "A4827"
  refused(sail(away), "32.35", "not where the supply unit is")
  laden <- game
  laden$supplies$fuel[laden$supplies$holder == "Two"] <- 10
  refused(sail(laden), "56.34", "one kind of cargo")
  refused(sail(set_mark(game, "One", "carries unit", 1, "game")), "32.35", "in the ships that carry it")
  refused(sail(add_custom_unit(game, "Raiders", "Commonwealth", "A4827", points())), "56.33", "held by the enemy")
})

test_that("32.61, 55.17, 47.41: what an abstract convoy may be planned for", {
  due <- function(game, item, n) set_mark(game, "axis", paste(item, "due", game$clock$turn + 1), n, "game")
  game <- field(air = TRUE, turn = 41) |> due("supply units", 3) |> due("depots", 1)
  expect_no_error(plan_abstract_convoy(game, 2, supply_units = 3, depots = 1))
  refused(plan_abstract_convoy(game, 2, depots = 2), "47.41", "one depot for each")
  refused(plan_abstract_convoy(field(logistics = TRUE, turn = 41), 2), "32.61", "carry tonnage")
  turns <- purrr::keep(1:110, \(t) any(convoy_lanes(t + 1)$port == "Bizerta"))
  expect_gt(length(turns), 0)
  lane <- filter(convoy_lanes(turns[1] + 1), .data$port == "Bizerta")$lane[1]
  tunis <- field(turn = turns[1])
  expect_no_error(plan_abstract_convoy(set_mark(tunis, "Bizerta", "open", 1, "game"), lane, motorization = 1))
  refused(plan_abstract_convoy(tunis, lane, motorization = 1), "55.17", "Bizerta is closed")
})

test_that("42.52, 41.62, 44.15, 40.65: convoys, their searchers and their bombers", {
  game <- field(air = TRUE, turn = 20) |>
    add_planes("167 Maryland", 4, "Luqa", squadron = "69 Sqn") |>
    add_planes("Wellington Mk. I", 12, "Luqa", squadron = "37 Sqn")
  game$convoys <- bind_rows(game$convoys, tibble(turn = 20, lane = 2, tons = 4000, ammunition = 100, fuel = 100, stores = 100, spotted = TRUE, lost_percent = 0, arrived = FALSE))
  searching <- fly_mission(game, "69 Sqn", "lane 2", "convoy reconnaissance", distance = 50)
  expect_no_error(reconnoitre_lane(searching, "69 Sqn", 2, roll = 66))
  bombing <- fly_mission(searching, "37 Sqn", "lane 2", "bomb", configuration = 2, distance = 50)
  refused(reconnoitre_lane(bombing, "37 Sqn", 2, roll = 66), "42.52", "no planes searching lane")
  expect_no_error(bomb_convoy(bombing, "37 Sqn", 2, roll = 66))
  refused(bomb_convoy(bombing, "69 Sqn", 2, roll = 66), "41.62", "No bombers are over lane")
  game$works <- bind_rows(game$works, tibble(hex = "Hal Far", kind = "airfield", level = 1, max_level = 6, side = "commonwealth"))
  expect_no_error(move_on_malta(game, "37 Sqn", "Hal Far"))
  refused(move_on_malta(marked_plane(game, "37 Sqn", "role", 1), "37 Sqn", "Hal Far"), "44.15", "before missions are given")
})

opening <- function(game) set_mark(game, "game", "setup open", 1, "game")
pooled <- function(which, logistics = TRUE, air = TRUE) {
  game <- opening(field(logistics = logistics))
  game$setup_pools <- setup_pool_table(scenarios[[which]], logistics, air)
  game
}

test_that("61.43: the pooled first line trucks go to Italian units", {
  race <- scenario_game("The Race for Tobruk", logistics = TRUE, map = printed_map())
  pool <- function(to) setup_trucks(race, "pool", to, c(0, 5, 0))
  expect_no_error(pool("102nd Trento Div HQ"))
  foreign <- which(race$units$active & race$units$side == "axis" & race$units$nation == "German")[1]
  refused(pool(race$units$unit_id[foreign]), "61.43", "are Italian")
})

test_that("24.17, 24.36, 24.73, 10.26: a friendly battalion does not lift the enemy zone for the works", {
  works <- function(...) builders(logistics = TRUE, ...) |> add_custom_unit("Foot", "Commonwealth", "C2003", points()) |>
    add_dump("C2003", "commonwealth", ammunition = 500, fuel = 500, stores = 500, water = 500)
  threat <- supplied(works(), "C2004")
  expect_false("C2003" %in% enemy_controlled(threat, "commonwealth"))
  expect_true("C2003" %in% controlled_hexes(threat, "axis"))
  expect_no_error(begin_construction(works(), "minefield", "Sappers"))
  refused(begin_construction(threat, "minefield", "Sappers"), "24.36", "may not be built")
  refused(begin_construction(threat, "landing strip", "Sappers"), "24.73", "may not be built")
  expect_no_error(start_project(works(), "minefield", "Sappers"))
  refused(start_project(threat, "minefield", "Sappers"), "24.17", "may not be built")
})

test_that("24.17, F219: dummy dumps are at most half of the real dumps in play", {
  dump <- function(game, hexes, side, kind = "dump") purrr::reduce(hexes, \(g, h) add_dump(g, h, side, ammunition = if (kind == "dump") 5 else 0, kind = kind), .init = game)
  game <- on(field(), "construction") |> add_custom_unit("Foot", "Commonwealth", "C2002", points())
  two <- dump(game, c("C2005", "C2006"), "commonwealth")
  expect_no_error(build_dump(two, "Foot", "dummy"))
  refused(build_dump(dump(game, "C2005", "commonwealth"), "Foot", "dummy"), "24.17", "half of the real dumps")
  refused(build_dump(dump(two, "C2007", "commonwealth", "dummy"), "Foot", "dummy"), "24.17", "half of the real dumps")
  theirs <- dump(game, c("C2008", "C2009"), "axis")
  refused(build_dump(theirs, "Foot", "dummy"), "24.17", "half of the real dumps")
  expect_no_error(build_dump(set_rulings(theirs, F219 = "B"), "Foot", "dummy"))
})

test_that("35.23: a squadron at set-up holds no more than its number", {
  game <- opened(air = TRUE)
  most <- sum(squadron_capacity("Italian", game$clock$turn))
  place <- function(game, count) place_setup_planes(game, "axis", "C.R. 42 Falco", "C4507", count, "A")
  expect_no_error(place(place(game, most - 1), 1))
  refused(place(place(game, most - 1), 2), "35.23", "A squadron holds")
})

test_that("20.85: a unit that stands in is like the unit it replaces and strong", {
  game <- field() |>
    add_custom_unit("Weak", "Commonwealth", "E1730", points("m", 2)) |>
    add_custom_unit("Strong", "Commonwealth", "E1730", points("m", 6)) |>
    add_custom_unit("Worn", "Commonwealth", "E1730", points("m", 3)) |>
    add_custom_unit("Gunners", "Commonwealth", "E1730", points("25-pounder Gun", 6), category = "artillery")
  game$units$max_toe <- 6
  go <- function(instead) stand_in(game, id(game, "Weak"), id(game, instead), id(game, "Weak"))
  expect_equal(get_mark(go("Strong"), id(game, "Weak"), "stood in by"), id(game, "Strong"))
  refused(go("Worn"), "20.85", "75% of its strength")
  refused(go("Gunners"), "20.85", "not a unit like")
})

test_that("27.32: a raider cannot go where vehicles cannot", {
  game <- raiding()
  game$map <- printed_map()
  expect_false(all(path_cost(game$map, c("C3425", "C3526"), raider_values()$moves_as)$allowed))
  beside <- edit_unit(game, "LRDG 1", hex = "C3425")
  refused(move_raider(beside, "LRDG 1", "C3526"), "27.32", "cannot take this path")
  expect_no_error(move_raider(beside, "LRDG 1", "C3424"))
  lorries <- edit_unit(beside, "Kolonne", hex = "C3526")
  refused(raid_hex(lorries, "LRDG 1", "C3526", "convoy", roll = 3, spot_roll = 1), "27.32", "cannot enter")
})

test_that("14.52: destroyed tanks are claimed once the enemy has left the hex", {
  game <- facing() |> edit_unit("Panzers", hex = "C2105") |> edit_unit("Pioneers", hex = "C2105") |>
    drop_vehicles("C2102", "German", "Pz III H", "destroyed", 2, "axis")
  expect_no_error(claim_destroyed_tanks(game, "Foot", "eliminate"))
  refused(claim_destroyed_tanks(edit_unit(game, "Pioneers", hex = "C2102"), "Foot", "eliminate"), "14.52", "still hold")
})

test_that("49.4: a phasing unit without fuel does not attack armor", {
  game <- facing(logistics = TRUE) |> add_dump("C2102", "commonwealth", ammunition = 50, fuel = 50) |> on("anti-armor")
  expect_no_error(fire_anti_armor(game, "Matildas", "C2103", roll = 33))
  dry <- game
  dry$supplies$fuel <- 0
  refused(fire_anti_armor(dry, "Matildas", "C2103", roll = 33), "49.4", "has no fuel")
})

test_that("41.31, 41.32, 41.37, 41.81, 41.17: what bombers may be sent against", {
  game <- planes_up() |> add_planes("Beaufort Mk. I", 12, "C2002", squadron = "39 Sqn") |> add_custom_unit("Lorries", "Italian", "C2005", trucks = c(0, 10, 0)) |>
    add_custom_unit("Bersaglieri", "Italian", "C2005", points("m", 6, "Italian"), trucks = c(0, 6, 0))
  up <- fly_mission(game, "55 Sqn", "C2005", "bomb")
  expect_no_error(drop_bombs(up, "55 Sqn", "trucks", "Lorries", roll = 33))
  refused(drop_bombs(up, "55 Sqn", "trucks", "Bersaglieri", roll = 33), "41.32", "dual capability")
  refused(fly_mission(game, "37 Sqn", "C2005", "bomb", night = TRUE, aim = "units"), "41.37", "No night mission")
  refused(drop_bombs(set_mark(up, flight_key("55 Sqn", "C2005"), "night", 1, "stage"), "55 Sqn", "units", "Foot", roll = 33), "41.37", "No night mission")
  refused(fly_mission(game, "39 Sqn", "C2005", "bomb", aim = "units"), "41.17", "ships and ports")
  refused(fly_mission(game, "55 Sqn", "Tripoli", "bomb", distance = 10, aim = "units"), "41.81", "Only the port")
  tripoli <- fly_mission(game, "55 Sqn", "Tripoli", "bomb", distance = 10)
  expect_no_error(drop_bombs(tripoli, "55 Sqn", "port", roll = 33))
  refused(drop_bombs(tripoli, "55 Sqn", "units", "Foot", roll = 33), "41.81", "Only the port")
  game$map <- printed_map()
  town <- port_hexes("Tobruk")[1]
  held <- edit_unit(game, "Lorries", hex = town)
  expect_gt(fort_level(held, town), 0)
  refused(drop_bombs(fly_mission(held, "55 Sqn", town, "bomb"), "55 Sqn", "trucks", "Lorries", roll = 33), "41.31", "may not be bombed")
})

test_that("41.44: a regular mission comes before the night missions of a hex", {
  up <- fly_mission(planes_up(), "55 Sqn", "C2005", "bomb")
  refused(drop_bombs(set_mark(up, "C2005", "night missions", 1, "stage"), "55 Sqn", "units", "Foot", roll = 33), "41.44", "regular missions come first")
})

test_that("36.53, 62.33: Ethiopia", {
  game <- field(air = TRUE, turn = 35) |> add_planes("Wellington Mk. I", 12, "Port Said", squadron = "37 Sqn")
  go <- function(game) fly_mission(game, "37 Sqn", "Ethiopia", "transfer", distance = 10)
  expect_no_error(go(game))
  early <- game
  early$clock$turn <- 34
  refused(go(early), "36.53", "opens in game-turn 35")
})

test_that("44.22, 42.15: the planes of the availability table and the strategic missions", {
  game <- planes_up() |> add_planes("He. 111", 9, "Sicily", "German", "Malta table He. 111")
  refused(fly_mission(game, "Malta table He. 111", "C2002", "bomb", distance = 10), "44.22", "only in the raid on Malta")
  refused(designate_strategic(on(game, "air planning"), "Malta table He. 111"), "44.22", "only in the raid on Malta")
  refused(fly_mission(game, "55 Sqn", "lane 2", "transfer", distance = 10), "42.15", "operations stages")
})

test_that("35.24: a pilot flies with his own squadron", {
  game <- enroll_pilot(planes_up(), "33 Sqn", 3) |> enroll_pilot("37 Sqn", 2)
  own <- game$pilots$id[game$pilots$squadron == "33 Sqn"]
  other <- game$pilots$id[game$pilots$squadron == "37 Sqn"]
  expect_equal(board_pilots(game, "33 Sqn", "C2005", 3, own)$pilots$flying[own], "C2005")
  refused(board_pilots(game, "33 Sqn", "C2005", 3, other), "35.24", "not free to fly")
  refused(board_pilots(game, "33 Sqn", "C2005", 3, c(own, own)), "35.24", "not free to fly")
})

test_that("34.81, 34.85: where planes arrive, and withdrawals that are owed", {
  game <- field(air = TRUE)
  expect_no_error(station_planes(game, "axis", "German", "He. 111", "Sicily", 6))
  refused(station_planes(game, "axis", "German", "He. 111", "Benghazi", 6), "34.81", "do not arrive")
  refused(station_planes(game, "commonwealth", "Commonwealth", "Hurricane Mk. I", "Tripoli", 6), "34.81", "do not arrive")
})

test_that("20.14: a unit that was withdrawn by choice needs room to return", {
  game <- field() |> add_custom_unit("Foot", "Commonwealth", "E1730", points()) |> marked("Foot", "withdrawn in game-turn")
  away <- edit_unit(game, "Foot", active = FALSE)
  expect_true(unit_of(return_unit(away, "Foot"), "Foot")$active)
  crowd <- add_custom_unit(away, "Crowd", "Commonwealth", "E1730", points(), stacking = stacking_limit("major city"))
  refused(return_unit(crowd, "Foot"), "20.14", "no room")
})

test_that("20.3, 20.43: heavy weapons units take trained gun points beside the infantry points", {
  heavy <- sheet_unit("III/136 Heavy Wpns Bn")
  drafts <- function(game, name, model) add_custom_unit(game, name, "Italian", "C2006", points(model, 2, "Italian"), category = "replacement") |> edit_unit(name, training = 9)
  game <- on(field(), "reorganization", "axis") |> add_units(heavy, "C2006") |> drafts("Fanti", "s") |> drafts("Pezzi", "105/28 Gun")
  game$strength$toe[game$strength$unit_id == heavy] <- 1
  absorb <- function(game, guns) absorb_replacements(game, heavy, "Fanti", 1, guns = guns)
  expect_no_error(absorb(game, "Pezzi"))
  refused(absorb(game, "Fanti"), "20.3", "no gun points")
  refused(absorb(edit_unit(game, "Pezzi", training = 0), "Pezzi"), "20.43", "stages of training")
})

test_that("59.66, 53.11: loaded motorization points stay, and cargo that is not there is not handed over", {
  game <- on(columns(field(logistics = TRUE)), "reorganization") |> add_custom_unit("Foot", "Commonwealth", "C2002", points(), trucks = c(0, 4, 0))
  give <- function(game, ...) split_trucks(game, "Foot", "Lorries", c(0, -1, 0), ...)
  expect_no_error(give(game))
  refused(give(marked(game, "Foot", "starting fuel", 10)), "59.66", "starting supplies")
  refused(give(game, cargo = c(fuel = 10)), "53.11", "do not carry that much")
})

test_that("19.71, 19.73: a battle group keeps to its size and to the stacking limit", {
  game <- on(field(), "reorganization", "axis") |>
    add_custom_unit("I Bn", "German", "C2006", points("m", 6, "German")) |>
    add_custom_unit("II Bn", "German", "C2006", points("m", 6, "German"))
  crowd <- add_custom_unit(game, "Crowd", "German", "C2006", points("m", 6, "German"), stacking = stacking_limit("clear"))
  refused(form_battle_group(crowd, c("I Bn", "II Bn")), "19.71", "stacking limit")
})

test_that("4.45: one regiment gets the Bishops, not before its time", {
  regiment <- order_of_battle$name[grepl("^11th.*(HAC|RHA|Horse|H.A.C)", order_of_battle$name)][1]
  expect_false(is.na(regiment))
  game <- field(turn = 80) |> add_units(c(sheet_unit(regiment), sheet_unit("1st Armored Div HQ")), cairo()) |> on("reorganization")
  game <- edit_unit(game, regiment, assigned_to = sheet_unit("1st Armored Div HQ"))
  own <- game$strength$unit_id == sheet_unit(regiment)
  expect_true(any(game$strength$model[own] == "25-pounder Gun"))
  expect_no_error(begun <- begin_refit(game, regiment))
  refused(begin_refit(set_mark(game, "commonwealth", "Bishops given", 1, "game"), regiment), "4.45", "One regiment")
  bare <- game
  bare$strength$toe[own] <- 0
  refused(begin_refit(bare, regiment), "4.45", "no 25-pounders")
  begun$clock$turn <- 85
  refused(finish_refit(begun, regiment), "4.45", "before game-turn 92")
  begun$clock$turn <- 93
  expect_no_error(finish_refit(begun, regiment))
  refused(finish_refit(set_mark(begun, "commonwealth", "Bishops given", 1, "game"), regiment), "4.45", "One regiment")
})

test_that("16.5: the owner describes as many units as the patrol has found", {
  here <- tibble(name = c("1 Bn", "2 Bn"), category = "infantry", size = "battalion", toe = 6, motorized = FALSE)
  expect_equal(patrol_report_units(here, 2, chosen = c("2 Bn", "1 Bn"))$name, c("2 Bn", "1 Bn"))
  refused(patrol_report_units(here, 2, chosen = "2 Bn"), "16.5", "must describe 2")
})

test_that("20.63: replacement points are planned for the game-turn of their lead", {
  game <- on(field(turn = 20), "convoy schedule", "axis")
  lead <- replacement_lead("German")
  expect_equal(production_turn(game, "German", 20 + lead), 20)
  refused(production_turn(game, "German", 20 + lead + 1), "20.63", "game-turns ahead")
})

test_that("63.48: a unit changes its guns once before play", {
  chance <- scenario_game("The Last Chance", map = printed_map())
  once <- upgrade_at_start(chance, "605th SP Panzerjaeger Bn")
  refused(upgrade_at_start(once, "605th SP Panzerjaeger Bn"), "63.48", "has been changed")
})

test_that("59.2: an entry of the set-up goes to its area", {
  game <- scenario_game("The Race for Tobruk", map = printed_map())
  waiting <- game$setup[!game$setup$placed, ]
  kinds <- purrr::map_chr(waiting$at, \(at) setup_area(at)$kind)
  expect_gt(nrow(waiting), 0)
  entry <- which(game$setup$at == waiting$at[kinds %in% c("hex", "within", "map", "area", "list")][1])[1]
  expect_false(is.na(entry))
  refused(place_setup(game, entry, "E3101"), "59.2", "outside the area")
})

test_that("20.51: points that upgrade a recce unit are trained", {
  game <- field(turn = 40) |>
    add_custom_unit("Aufkl", "German", "C2102", points("ff", 6, "German"), category = "recce") |>
    add_custom_unit("Pz II points", "German", "C2102", points("Pz II", 2, "German"), category = "replacement", stacking = 0) |>
    edit_unit("Aufkl", max_toe = 8)
  expect_no_error(upgrade_recce_unit(edit_unit(game, "Pz II points", training = 6), "Aufkl", "Pz II points"))
  refused(upgrade_recce_unit(edit_unit(game, "Pz II points", training = 0), "Aufkl", "Pz II points"), "20.43", "need training")
})

test_that("42.41, 42.46, 42.48: what is dropped, where and how often", {
  game <- field(air = TRUE, turn = 20) |>
    add_custom_unit("Folgore para", "Italian", "C2009", points("s", 4, "Italian")) |>
    add_planes("Ju. 52/3m", 6, "C2009", "German", "KGzbV") |>
    fly_mission("KGzbV", "C2005", "airdrop")
  drop <- function(game, ...) deliver_by_air(game, "KGzbV", ...)
  expect_no_error(drop(game, "Folgore para"))
  before <- function(stages) marked(game, "Folgore para", "dropped", stage_index(game) - stages)
  refused(drop(before(11), "Folgore para"), "42.48", "less than twelve stages")
  expect_no_error(drop(before(12), "Folgore para"))
  heavy <- game
  heavy$strength <- dplyr::bind_rows(heavy$strength, dplyr::mutate(points("105/28 Gun", 1, "Italian"), unit_id = id(game, "Folgore para")))
  refused(drop(heavy, "Folgore para"), "42.41", "105/28 Gun")
  expect_no_error(drop(game, ammunition = 1, feature_distance = 2))
  refused(drop(game, ammunition = 1, feature_distance = 3), "42.46", "No supplies may be dropped")
})

test_that("20.85: two weak units do not share a substitute", {
  game <- field(turn = 23, stage = 3) |> add_units(c(4, 14:16), "E1730") |> edit_unit("1st Armored Bde HQ", heavy = 20)
  game$strength$toe[game$strength$unit_id %in% 15:16] <- 1
  expect_no_error(withdraw_formations(game, substitutes = setNames("10th Royal Hussars", 15)))
  refused(withdraw_formations(game, substitutes = setNames(rep("10th Royal Hussars", 2), 15:16)), "20.85", "Each substitute goes for one unit")
})

test_that("19.26: a battalion is exchanged only for one of the brigade it joins", {
  game <- field() |>
    add_custom_unit("Bde HQ", "Commonwealth", "C2102", category = "headquarters", stacking = 2) |>
    add_custom_unit("Other HQ", "Commonwealth", "C2102", category = "headquarters", stacking = 2) |>
    add_custom_unit("2 Bn", "Commonwealth", "C2102", points()) |>
    add_custom_unit("7 RTR", "Commonwealth", "C2102", points("Matilda Mk.II", 4)) |>
    add_custom_unit("Loose Bn", "Commonwealth", "C2102", points())
  game <- edit_unit(game, "2 Bn", assigned_to = id(game, "Bde HQ")) |> edit_unit("7 RTR", assigned_to = id(game, "Other HQ"), attached_to = id(game, "Bde HQ"))
  expect_no_error(assign_unit(game, "7 RTR", "Bde HQ", swap = "2 Bn"))
  refused(assign_unit(game, "7 RTR", "Bde HQ", swap = "Loose Bn"), "19.26", "exchanged between Commonwealth brigades")
})

test_that("60.31: an armored car point goes to a combat unit", {
  game <- scenario_game("Graziani's Offensive")
  car <- game$units$unit_id[grepl("^Autoblinda 40 point", game$units$name)][1]
  combat <- game$units$unit_id[game$units$side == "axis" & game$units$category == "infantry"][1]
  expect_no_error(setup_attach(game, car, combat))
  game <- edit_unit(game, combat, category = "truck")
  refused(setup_attach(game, car, combat), "60.31", "Axis combat unit")
})

test_that("62.33: Ethiopia takes no planes when its scenario lists no facility there", {
  game <- field(air = TRUE, turn = 57) |> add_planes("Wellington Mk. I", 12, "Port Said", squadron = "37 Sqn")
  game$options$scenario <- "Operation Crusader"
  expect_equal(offmap_squadrons(game, "Ethiopia"), 0)
  refused(fly_mission(game, "37 Sqn", "Ethiopia", "transfer", distance = 10), "62.33", "no facility in Ethiopia")
})

test_that("63.45: four supply units of the pool stand on maps A to C", {
  game <- scenario_game("The Last Chance", map = printed_map())
  put <- function(game, hex) place_setup_supply_unit(game, "axis", "other dumps", hex)
  full <- set_mark(game, paste("axis", "other dumps"), "supply units in the rear", 4, "game")
  expect_no_error(put(set_mark(full, paste("axis", "other dumps"), "supply units in the rear", 3, "game"), "C4021"))
  refused(put(full, "C4021"), "63.82", "maps A to C")
  expect_no_error(put(full, "D2720"))
})

test_that("8.56: a unit does not react away when that leaves its headquarters a shell", {
  game <- on(field(), "movement", "axis") |>
    add_custom_unit("Bde HQ", "Commonwealth", "C2303", category = "headquarters", stacking = 2) |>
    add_custom_unit("Cars", "Commonwealth", "C2303", points("ll", 6), category = "recce") |>
    add_custom_unit("Aufkl", "German", "C2304", points("ff", 6, "German"), category = "recce", stacking = 0)
  game <- edit_unit(game, "Cars", attached_to = id(game, "Bde HQ"), assigned_to = id(game, "Bde HQ"))
  expect_no_error(react(game, "Cars", "C2302", "Aufkl"))
  refused(react(game, "Cars", "C2302", "Aufkl", close_assault_declared = TRUE), "8.56", "would become a shell")
})

test_that("63.77: no minefield is laid in a major city", {
  game <- scenario_game("The Last Chance", map = printed_map())
  lay <- function(hex) place_setup_work(game, "axis", "minefields near Tobruk", hex)
  expect_no_error(lay("C4806"))
  refused(lay("C4807"), "63.77", "No minefield can be built")
})

test_that("34.85: air planning waits for the squadrons that leave", {
  turn <- charts[["34.86"]]$arrivals |> purrr::keep(\(r) !is.null(r$withdraw_squadrons)) |> purrr::pluck(1, "turns", 1)
  game <- field(air = TRUE, turn = turn)
  type <- withdrawals_due(game)$type[1]
  expect_no_error(require_withdrawals(game))
  model <- c(`combat air patrol` = "Hurricane Mk. I", bombing = "Wellington Mk. I", reconnaissance = "167 Maryland")[[type]]
  refused(require_withdrawals(add_planes(game, model, 12, "Port Said", squadron = "33 Sqn")), "34.85", "still withdraws")
})

test_that("31.0: a unit that starts with a German unit goes to its hex", {
  game <- scenario_game("Operation Crusader", map = printed_map())
  entry <- which(purrr::map_chr(game$setup$at, \(at) setup_area(at)$kind) == "beside")
  german <- game$units$hex[game$units$active & game$units$nation == "German" & on_map(game$units$hex)][1]
  other <- setdiff(game$units$hex[game$units$active & game$units$nation == "Italian" & on_map(game$units$hex)], game$units$hex[game$units$active & game$units$nation == "German"])[1]
  expect_no_error(place_setup(game, entry, german))
  refused(place_setup(game, entry, other), "31.0", "No German unit stands")
})

test_that("62.41: a unit that starts attached to an Italian division goes to its hex", {
  game <- scenario_game("Operation Crusader", map = printed_map())
  entry <- which(purrr::map_chr(game$setup$at, \(at) setup_area(at)$kind) == "with")[1]
  game <- set_units(game, game$setup$units[[entry]], active = FALSE)
  game$units <- game$units[!game$units$unit_id %in% game$setup$units[[entry]], ]
  expect_no_error(place_setup(game, entry, unit_of(game, "17th Pavia Div HQ")$hex))
  refused(place_setup(game, entry, unit_of(game, "Ariete (132nd) Div HQ")$hex), "62.41", "Italian infantry division")
  refused(place_setup(game, entry, "A1816"), "62.41", "Italian infantry division")
})

test_that("59.2: the set-up keeps to the stacking limit", {
  game <- scenario_game("The Race for Tobruk", map = printed_map())
  entry <- which(game$setup$unit == "Pavia Div")
  expect_no_error(place_setup(game, entry, "A2308"))
  crowd <- game
  for (n in 1:12) crowd <- add_custom_unit(crowd, paste("Battalion", n), "Italian", "A2308", points("s", 6, "Italian"))
  refused(place_setup(crowd, entry, "A2308"), "59.2", "within the stacking limit")
})

test_that("19.42: the 15th Schutzen Brigade holds six battalions, three of them directly", {
  brigade <- "15th Schutzen Bde HQ"
  names <- paste("Schutzen", 1:4)
  game <- field(turn = 30) |> add_units(sheet_unit(brigade), "C2102")
  for (name in names) game <- add_custom_unit(game, name, "German", "C2102", points("s", 4, "German"), category = "infantry")
  game$units$assigned_to[game$units$name %in% names] <- id(game, brigade)
  for (name in names[1:3]) game <- attach_unit(game, name, brigade)
  refused(attach_unit(game, names[4], brigade), "19.42", "at most six infantry battalions")
})

test_that("44.21: the strategic raid on Malta strafes only the air facilities", {
  game <- field(air = TRUE, turn = 30) |> add_planes("Bf. 109E", 9, "Sicily", "German", "JG 53")
  up <- fly_mission(marked_plane(marked_plane(game, "Malta", "raid level", 1), "Malta", "raid in play Bf. 109E", 9), "JG 53", "Valetta", "strafe", distance = 10)
  refused(strafe_target(up, "JG 53", "flak"), "44.21", "air facilities")
})

test_that("19.92: anti-tank points go to a battalion rated 1/2 or 2/2", {
  battalion <- function(code) field(turn = 80) |>
    add_custom_unit("Rifles", "Commonwealth", "C2102", points(code, 6), category = "infantry") |>
    add_custom_unit("Guns", "Commonwealth", "C2102", points("6-pounder", 5), category = "replacement", stacking = 0) |>
    edit_unit("Guns", training = 9)
  give <- function(code) { game <- battalion(code); game$units$id_code[game$units$name == "Rifles"] <- code; augment_anti_tank(on(game, "reorganization"), "Rifles", "Guns", 1) }
  expect_no_error(give("m"))
  refused(give("v"), "19.92", "rated 1/2 or 2/2")
})

test_that("43.1: play does not begin while too few German bombers are based in Italy, Sicily and Crete", {
  game <- scenario_game("The Race for Tobruk", air = TRUE, map = printed_map())
  game$setup$placed <- TRUE
  bombers <- function(base) add_planes(game, "He. 111", 12, base, "German", "KG 26")
  expect_no_error(advance(bombers("Sicily")))
  refused(advance(bombers("Tripoli")), "43.1", "not divided")
})
