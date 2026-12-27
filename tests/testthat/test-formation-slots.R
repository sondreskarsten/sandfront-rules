number <- function(name) order_of_battle$unit_id[match(name, order_of_battle$name)]
slot_game <- function(names, turn = 60, hex = "C2102") {
  game <- game_new(example_map(), turn = turn, strict = FALSE)
  for (name in names) game <- add_units(game, number(name), hex)
  game
}
trained <- function(game, name, model, points, nation, hex = "C2102") {
  game |>
    add_custom_unit(name, nation, hex, strength_of(model, points, nation), category = "replacement", stacking = 0) |>
    edit_unit(name, training = 1)
}

test_that("19.21, 19.3: a place takes only the kind of unit the chart gives", {
  game <- slot_game(c("5th Panzer Regt HQ", "I/5 Panzer Bn", "I/104 Schutzen Bn", "I/8 Panzer Bn", "II/8 Panzer Bn")) |>
    edit_unit(c("I/104 Schutzen Bn", "I/8 Panzer Bn", "II/8 Panzer Bn"), assigned_to = NA, attached_to = number("5th Panzer Regt HQ"))
  err <- expect_error(assign_unit(game, "I/104 Schutzen Bn", "5th Panzer Regt HQ"), class = "rule_violation")
  expect_equal(err$case, "19.21")
  full <- assign_unit(game, "I/8 Panzer Bn", "5th Panzer Regt HQ")
  expect_equal(full$units$assigned_to[4], number("5th Panzer Regt HQ"))
  expect_error(assign_unit(full, "II/8 Panzer Bn", "5th Panzer Regt HQ"), class = "rule_violation")
})

test_that("19.23, 19.3: the place of an eliminated unit stays with its kind", {
  game <- slot_game(c("21st Panzer Div HQ", order_of_battle$name[order_of_battle$parent %in% "21st Panzer Div HQ"], "33rd Pioneer Bn", "I/104 Schutzen Bn"))
  sappers <- game$units$name[game$units$assigned_to %in% number("21st Panzer Div HQ") & game$units$category == "engineer"]
  game <- edit_unit(game, c("33rd Pioneer Bn", "I/104 Schutzen Bn"), assigned_to = NA, attached_to = number("21st Panzer Div HQ"))
  expect_error(assign_unit(game, "33rd Pioneer Bn", "21st Panzer Div HQ"), class = "rule_violation")
  gone <- edit_unit(game, sappers, active = FALSE)
  expect_error(assign_unit(gone, "I/104 Schutzen Bn", "21st Panzer Div HQ"), class = "rule_violation")
  expect_no_error(assign_unit(gone, "33rd Pioneer Bn", "21st Panzer Div HQ"))
})

test_that("19.25: the places of a Commonwealth armored brigade change with the game-turn", {
  places <- function(turn) free_slots(slot_game("4th Armored Bde HQ", turn), "4th Armored Bde HQ")
  expect_equal(places(10)$unit, "tank battalion")
  expect_equal(places(30)$unit, c("tank battalion", "infantry battalion"))
  expect_equal(sum(places(80)$count), 5)
})

test_that("19.32, 19.33: three small units share a place that takes one large one", {
  slots <- tibble::tibble(unit = c("artillery regiment", "engineer battalion"), count = 1)
  names <- c("V Articelere Bn", "VI Articelere Bn", "21st Artillery Bn", "132nd Artillery Regt")
  game <- slot_game(names)
  expect_length(sandfront:::fill_slots(game, number(names[1:3]), slots)$placed, 3)
  expect_equal(sandfront:::fill_slots(game, number(names[1:3]), slots)$left$unit, "engineer battalion")
  expect_length(sandfront:::fill_slots(game, number(names), slots)$placed, 3)
  expect_length(sandfront:::fill_slots(game, number(names[4]), slots)$placed, 1)
})

test_that("19.2, 19.3: units assigned by the order of battle fill the places of their kind", {
  parents <- c("4th Indian Div HQ", "1st South African Div HQ", "132 Regt Corazzata HQ", "1st Libyan Infantry HQ", "164th Light Div HQ", "Ramcke Bde HQ")
  for (parent in parents) {
    names <- order_of_battle$name[order_of_battle$parent %in% parent & !is.na(order_of_battle$id_code)]
    game <- slot_game(c(parent, names))
    over <- game$units[1, ]
    slots <- sandfront:::chart_slots(over, 60)
    expect_length(sandfront:::fill_slots(game, game$units$unit_id[-1], slots)$placed, nrow(game$units) - 1)
  }
})

test_that("19.71, 19.72: the notes of the German battle groups", {
  game <- game_new(example_map(), strict = FALSE)
  foot <- strength_of("s", 6, "Italian")
  for (i in 1:4) game <- add_custom_unit(game, paste("It", i), "Italian", c("C2102", "C2102", "C2103", "C2103")[i], foot, category = "engineer")
  for (i in 1:3) game <- add_custom_unit(game, paste("Gun", i), "German", c("C2102", "C2103", "C2102")[i], strength_of("10.5cm (leFH18) Light Field Howitzer", 4, "German"), category = "artillery")
  expect_error(form_battle_group(edit_unit(game, "Gun 2", hex = "C2102"), c("Gun 1", "Gun 2", "Gun 3")), class = "rule_violation")
  mixed <- form_battle_group(game, c("Gun 1", "It 1", "It 2"), "KG A")
  expect_equal(mixed$units$nation[mixed$units$name == "KG A"], "German")
  expect_equal(mixed$units$cp_spent[1:2], c(2, 2))
  expect_error(form_battle_group(mixed, c("Gun 2", "It 3", "It 4"), "KG B"), class = "rule_violation")
  expect_no_error(form_battle_group(mixed, c("Gun 2", "It 3"), "KG B"))
})

test_that("19.71: a battle group is disbanded when its last unit of its own nation is detached", {
  game <- game_new(example_map(), turn = 75, strict = FALSE) |>
    add_custom_unit("I Pz", "German", "C2102", strength_of("Pz III H", 6)) |>
    add_custom_unit("Pio", "German", "C2102", strength_of("s", 6, "Italian"), category = "engineer") |>
    add_custom_unit("Fanti", "Italian", "C2102", strength_of("s", 6, "Italian"), category = "infantry") |>
    form_battle_group(c("I Pz", "Pio", "Fanti"), "KG Test") |>
    trained("Pak", "5cm Pak 38", 4, "German") |>
    augment_anti_tank("KG Test", "Pak", 4)
  one <- detach_unit(game, "Pio")
  expect_true(one$units$active[one$units$name == "KG Test"])
  lost <- detach_unit(edit_unit(one, "I Pz", active = FALSE, attached_to = NA), "Fanti")
  expect_false(lost$units$active[lost$units$name == "KG Test"])
  none <- detach_unit(one, "I Pz")
  expect_false(none$units$active[none$units$name == "KG Test"])
  expect_true(is.na(none$units$attached_to[none$units$name == "Fanti"]))
  guns <- none$units[none$units$name == "KG Test guns", ]
  expect_equal(guns$category, "replacement")
  expect_equal(none$strength$toe[none$strength$unit_id == guns$unit_id], 4)
})

test_that("19.81 to 19.87: an Axis infantry headquarters takes anti-tank points", {
  game <- slot_game("155th Schutzen Regt HQ", turn = 75) |>
    trained("Pak", "5cm Pak 38", 8, "German") |>
    trained("Old", "3.7cm Pak 35/36", 4, "German") |>
    trained("Elefantino", "47/32 Mod. 37", 4, "Italian")
  hq <- "155th Schutzen Regt HQ"
  case <- \(x) expect_error(x, class = "rule_violation")$case
  expect_equal(case(augment_anti_tank(game, hq, "Pak", 2)), "19.83")
  expect_equal(case(augment_anti_tank(game, hq, "Elefantino", 3)), "19.86")
  expect_equal(case(augment_anti_tank(edit_unit(game, "Pak", training = 0), hq, "Pak", 3)), "19.84")
  done <- augment_anti_tank(game, hq, "Pak", 4)
  expect_equal(unit_cpa(done, hq), 15)
  expect_equal(sum(done$strength$toe[done$strength$unit_id == number(hq)]), 4)
  expect_equal(done$units$cp_spent[1], 2)
  expect_equal(case(augment_anti_tank(done, hq, "Old", 1)), "19.86")
  expect_equal(case(augment_anti_tank(done, hq, "Pak", 3)), "19.86")
  expect_no_error(augment_anti_tank(done, hq, "Pak", 2))
  weak <- add_units(game, number("39th Panzerjaeger Bn"), "C2103") |>
    edit_unit("39th Panzerjaeger Bn", max_toe = 100)
  expect_equal(case(augment_anti_tank(weak, hq, "Pak", 3)), "19.82")
  tanks <- slot_game("5th Panzer Regt HQ", turn = 75) |> trained("Pak", "5cm Pak 38", 8, "German")
  expect_equal(case(augment_anti_tank(tanks, "5th Panzer Regt HQ", "Pak", 3)), "19.81")
  early <- slot_game(hq, turn = 74) |> trained("Pak", "5cm Pak 38", 8, "German")
  expect_equal(case(augment_anti_tank(early, hq, "Pak", 4)), "19.8")
  expect_length(sandfront:::random_orders$augment_anti_tank(early, "axis"), 0)
  expect_length(sandfront:::random_orders$augment_anti_tank(game, "axis"), 1)
})

test_that("19.81: 53 Italian and 9 German headquarters of the unit sheets are infantry", {
  game <- add_units(game_new(example_map(), strict = FALSE), order_of_battle$unit_id[order_of_battle$side == "axis"], "C2102")
  fit <- purrr::map_lgl(seq_len(nrow(game$units)), \(i) sandfront:::infantry_headquarters(game, game$units[i, ]))
  expect_equal(as.integer(table(game$units$nation[fit])[c("Italian", "German")]), c(53L, 9L))
})

test_that("19.91 to 19.97: a Commonwealth infantry battalion takes anti-tank points", {
  names <- c("1st Rifle Brigade", "1/5 Queens")
  game <- slot_game(names, turn = 80) |> trained("Guns", "6-pounder", 5, "Commonwealth")
  case <- \(x) expect_error(x, class = "rule_violation")$case
  two <- augment_anti_tank(game, "1st Rifle Brigade", "Guns", 2)
  expect_equal(two$strength$toe[two$strength$model == "6-pounder"], c(3, 2))
  expect_equal(unit_cpa(two, "1st Rifle Brigade"), 10)
  expect_equal(unit_cpa(edit_unit(two, "1st Rifle Brigade", medium = 20), "1st Rifle Brigade"), unit_cpa(edit_unit(game, "1st Rifle Brigade", medium = 20), "1st Rifle Brigade"))
  expect_equal(case(augment_anti_tank(two, "1st Rifle Brigade", "Guns", 1)), "19.94")
  expect_equal(case(augment_anti_tank(game, "1/5 Queens", "Guns", 2)), "19.94")
  early <- game
  early$clock$turn <- 74
  expect_equal(case(augment_anti_tank(early, "1/5 Queens", "Guns", 1)), "19.91")
  regiment <- order_of_battle$name[order_of_battle$parent %in% "44th Infantry Div HQ" & order_of_battle$id_code %in% c("z", "aa", "bb")][1]
  short <- add_units(game, number(regiment), "C2103")
  short$strength$toe[short$strength$unit_id == number(regiment)] <- 1
  expect_equal(case(augment_anti_tank(short, "1/5 Queens", "Guns", 1)), "19.96")
})
