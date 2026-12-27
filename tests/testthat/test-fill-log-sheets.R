ns <- asNamespace("sandfront")

brigade_game <- function() {
  game_new(example_map(), turn = 40, logistics = TRUE, air = TRUE, strict = FALSE) |>
    add_custom_unit("1 Bde HQ", "Commonwealth", "C2002", category = "headquarters", stacking = 2, trucks = c(2, 12, 1), basic_morale = 1) |>
    add_custom_unit("1 Bn", "Commonwealth", "C2002", strength_of("m", 6, "Commonwealth")) |>
    add_custom_unit("RTR", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Column", "Commonwealth", "C2002", category = "truck", trucks = c(0, 10, 0)) |>
    attach_unit("1 Bn", "1 Bde HQ") |>
    edit_unit("1 Bn", assigned_to = 10001L) |>
    attach_unit("RTR", "1 Bde HQ") |>
    add_dump("C2002", "commonwealth", ammunition = 400, fuel = 2000, stores = 500, water = 500) |>
    load_supplies("1 Bde HQ", fuel = 240) |>
    load_supplies("Column", fuel = 240, ammunition = 20)
}

# What the sheets say, held against the state of the game by another way of reckoning.
sheets_agree <- function(game, sheets = fill_log_sheets(game)) {
  units <- game$units[game$units$active, ]
  counted <- units[!units$category %in% c("truck", "sgsu", "replacement"), ]
  by_hand <- function(ids) sum(game$strength$toe[game$strength$unit_id %in% ids])
  present <- sheets$boxes[!sheets$boxes$detached, ]
  boxed <- unique(present[c("unit_id", "counter_id")])
  expect_false(anyDuplicated(boxed$unit_id) > 0)
  expect_true(all(counted$unit_id %in% boxed$unit_id))
  expect_equal(sum(present$toe, na.rm = TRUE), by_hand(boxed$unit_id))
  expect_setequal(present$counter_id, sheets$counters$unit_id)
  expect_identical(units$hex[match(boxed$unit_id, units$unit_id)], units$hex[match(boxed$counter_id, units$unit_id)])
  for (type in c("light", "medium", "heavy")) expect_equal(sum(sheets$truck_loads$trucks[sheets$truck_loads$truck == type]), sum(units[[type]]))
  goods <- c("ammunition", "fuel", "stores", "water")
  for (kind in goods) {
    aboard <- game$supplies[game$supplies$kind == "cargo", ]
    expect_equal(sum(sheets$truck_loads$points[sheets$truck_loads$cargo == kind]), sum(aboard[[kind]]))
    lying <- game$supplies[game$supplies$kind %in% c("cargo", "load", "dump"), ]
    expect_equal(sum(sheets$supply_stocks[[kind]]), sum(lying[[kind]]))
  }
  expect_true(all(sheets$truck_loads$trucks > 0))
  expect_equal(nrow(sheets$planes), sum(game$planes$count))
  expect_equal(sum(sheets$planes$fuelled), sum(pmin(game$planes$fuelled, game$planes$count)))
  expect_equal(sum(sheets$planes$ready), sum(pmin(game$planes$refitted, game$planes$count)))
  expect_equal(sum(sheets$planes$armed), sum(pmin(game$planes$armed, game$planes$count)))
  expect_equal(sum(sheets$squadrons$planes), sum(game$planes$count))
  expect_equal(sum(sheets$air_missions$planes), sum(game$planes$count[!is.na(game$planes$mission)]))
  expect_equal(sum(sheets$vehicles$toe), sum(game$vehicles$toe))
  expect_equal(sum(sheets$prisoners$points), sum(game$prisoners$points[game$prisoners$side %in% c("axis", "commonwealth")]))
  expect_equal(sum(sheets$naval_replacements$points),
               sum(sheets$naval_convoys$trucks) + sum(sheets$naval_convoys$infantry) + sum(sheets$naval_convoys$other))
  sample <- head(sheets$counters, 25)
  for (i in seq_len(nrow(sample))) {
    one <- sample[i, ]
    ids <- boxed$unit_id[boxed$counter_id == one$unit_id]
    expect_equal(one$cpa, unit_cpa(game, one$unit_id))
    expect_equal(one$cohesion, unit_cohesion(game, one$unit_id))
    expect_equal(one$anti_air, raw_points(ns$able_strength(game, ids), "anti_air"))
    expect_equal(one$barrage, actual_points(raw_points(ns$able_strength(game, ids), "barrage")))
    alone <- !ns$plain_rating(game, one$hex, one$side, "close_assault_defense")
    expect_equal(one$close_assault_defense, actual_points(raw_points(ns$able_strength(game, ids), "close_assault_defense", alone)))
    fuel <- vapply(ids, \(id) fuel_use(ns$fuelled_strength(game, id), unit_cpa(game, id), sum(ns$trucks_of(game, id))), 0)
    expect_equal(one$fuel_need, sum(fuel))
    expect_equal(one$ammunition_need, sum(vapply(ids, \(id) ammunition_load(game, id), 0)))
  }
}

test_that("4.5#5: every printed field of the 13 forms is a column of the filled sheets", {
  sheets <- fill_log_sheets(brigade_game())
  columns <- unlist(purrr::imap(sheets, \(table, name) paste0(name, "$", names(table))), use.names = FALSE)
  places <- unique(unlist(strsplit(log_sheet_fields$filled_in[!is.na(log_sheet_fields$filled_in)], ", ")))
  expect_identical(setdiff(places, columns), character())
  expect_setequal(log_sheet_fields$field[is.na(log_sheet_fields$filled_in)], c("Supply Dump Nr.", "Prisoners Marker"))
  expect_identical(setdiff(names(sheets), sub("\\$.*", "", places)), character())
  expect_false(any(vapply(sheets, \(table) any(vapply(table, is.list, NA)), NA)))
})

test_that("4.52#4, 4.52#24, 4.52#30, 4.52#34: a counter lists what is attached to it, and what is assigned and away", {
  game <- brigade_game()
  sheets <- fill_log_sheets(game)
  expect_equal(sheets$counters$counter, "1 Bde HQ")
  expect_equal(sheets$counters$form, "brigade")
  boxes <- sheets$boxes[match(c("1 Bde HQ", "1 Bn", "RTR"), sheets$boxes$unit), ]
  expect_equal(boxes$section, c("counter", "maneuver", "augmentation"))
  expect_equal(boxes$toe, c(NA, 6, 4))
  sheets_agree(game, sheets)
  gone <- game |> edit_unit("1 Bn", attached_to = NA, hex = "C2005") |> fill_log_sheets()
  expect_setequal(gone$counters$counter, c("1 Bde HQ", "1 Bn"))
  away <- gone$boxes[gone$boxes$unit == "1 Bn" & gone$boxes$counter_id == 10001, ]
  expect_true(away$detached)
  expect_true(is.na(away$toe))
})

test_that("4.52#9, 4.52#26: divisions go on the form of their kind, with support beside the brigades", {
  division <- function(name) order_of_battle$unit_id[match(name, order_of_battle$name)]
  under <- function(id) order_of_battle$unit_id[ns$parent_row(order_of_battle$unit_id) %in% id & !order_of_battle$details_on_other_sheet]
  game <- game_new(example_map(), turn = 60, strict = FALSE)
  for (name in c("Ariete (132nd) Div HQ", "4th Indian Div HQ", "7th Armored Div HQ", "90th Light Div HQ")) {
    ids <- c(division(name), under(division(name)))
    game <- add_units(game, ids, "C2002")
    game$units$attached_to[game$units$unit_id %in% ids[-1]] <- ids[1]
  }
  sheets <- fill_log_sheets(game)
  form <- stats::setNames(sheets$counters$form, sheets$counters$counter)
  expect_equal(form[["4th Indian Div HQ"]], "infantry_division")
  expect_true(all(form[c("Ariete (132nd) Div HQ", "7th Armored Div HQ", "90th Light Div HQ")] == "armored_division"))
  section <- split(sheets$boxes$section, sheets$boxes$counter_id)
  expect_true("support" %in% section[[as.character(division("4th Indian Div HQ"))]])
  expect_false("support" %in% section[[as.character(division("7th Armored Div HQ"))]])
  sheets_agree(game, sheets)
})

test_that("4.52#18, 4.52#19, 4.55#4: trucks by type and load, with men and guns that ride and what is empty", {
  sheets <- fill_log_sheets(brigade_game())
  loads <- sheets$truck_loads
  mine <- loads[loads$unit_id == 10001, ]
  expect_equal(sum(mine$points[mine$cargo == "fuel"]), 240)
  expect_equal(sum(mine$points[mine$cargo == "infantry"]), 6)
  expect_equal(sum(mine$trucks), 15)
  column <- loads[loads$convoy, ]
  expect_equal(column$trucks[column$cargo == "fuel"], trucks_needed(240, "fuel", "medium"))
  expect_equal(column$trucks[column$cargo == "ammunition"], 20 / truck_load("medium", "ammunition"))
  expect_equal(sum(column$trucks), 10)
  riding <- brigade_game() |>
    add_custom_unit("Drafts", "Commonwealth", "C2002", strength_of("m", 2, "Commonwealth"), category = "replacement", stacking = 0) |>
    attach_unit("Drafts", "Column") |>
    fill_log_sheets()
  expect_equal(riding$riders$toe, 2)
  expect_equal(sum(riding$truck_loads$points[riding$truck_loads$convoy & riding$truck_loads$cargo == "infantry"]), 2)
})

test_that("4.52#6, 4.55#7: reserves, needs and what a counter lacks", {
  game <- brigade_game()
  sheets <- fill_log_sheets(game)
  one <- sheets$counters
  expect_equal(one$fuel, 240)
  expect_equal(one$stores_need, stores_use(6) + stores_use(4) + stores_use(kind = "headquarters"))
  expect_equal(one$fuel_step, fuel_use(strength_of("Matilda Mk.II", 4), 5, trucks = 15))
  expect_equal(sheets$requisitions$fuel, max(0, one$fuel_need - 240))
  expect_equal(sheets$requisitions$ammunition, one$ammunition_need - one$ammunition)
  expect_equal(sheets$supply_needs$combat_fuel[sheets$supply_needs$side == "commonwealth"], one$fuel_need)
  hurt <- ns$lose_toe(game, 10002, 2) |> fill_log_sheets(tables = "requisitions")
  expect_equal(hurt$requisitions$replacement_points, 2)
})

test_that("4.53#4, 4.53#6: vehicles by holder, and convoys and coastal ships with their cargo and replacement points", {
  game <- brigade_game() |> add_coastal_ship("Coaster", "Tripoli", 500)
  game$supplies$fuel[game$supplies$holder %in% "Coaster"] <- 800
  game$supplies$hex[game$supplies$holder %in% "Coaster"] <- "at sea from Tripoli to Benghazi"
  game$vehicles <- tibble::tibble(hex = "C2006", nation = "German", holder = c(NA, "commonwealth"), model = "Pz III H", status = c("broken down", "captured"),
                                  toe = c(3, 2), towed_stage = FALSE, towed_phase = FALSE)
  game <- game |>
    plan_replacements("German", "Infantry", 10) |>
    plan_convoy(2, ammunition = 100, fuel = 800, stores = 50, limit = 20000, stage = 2)
  due <- game$pool$arrives_turn[1]
  game$convoys$turn <- due
  game$pool$lane <- 2
  sheets <- fill_log_sheets(game)
  expect_equal(sheets$vehicles$side, c("axis", "commonwealth"))
  expect_equal(sheets$vehicles$nation, c("German", "German"))
  convoy <- sheets$naval_convoys[!is.na(sheets$naval_convoys$lane), ]
  expect_equal(unlist(convoy[c("lane", "arrives_turn", "arrives_stage", "ammunition", "infantry")], use.names = FALSE), c(2, due, 2, 100, 10))
  expect_equal(convoy$tons, supply_tons(100, 800, 50) + ns$convoy_replacement_tons(game, due))
  ship <- sheets$naval_convoys[!is.na(sheets$naval_convoys$ship), ]
  expect_equal(unlist(ship[c("from", "to")], use.names = FALSE), c("Tripoli", "Benghazi"))
  expect_equal(ship$tons, 100)
  sheets_agree(game, sheets)
})

test_that("4.53#7, 28.14#2: prisoners, their guards and the points they marched", {
  camp <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian")) |>
    add_custom_unit("Rifles", "Commonwealth", "C2004", strength_of("m", 6, "Commonwealth")) |>
    surrender_units("Foot", "commonwealth") |>
    form_guards("Rifles", 2)
  held <- fill_log_sheets(camp, "commonwealth")
  expect_true(held$prisoners$camp)
  expect_equal(unlist(held$prisoners[c("points", "cp_spent")], use.names = FALSE), c(6, 0))
  expect_equal(unlist(held$guards[c("marker", "points", "origin")], use.names = FALSE), c("Guards 1", "2", "Rifles"))
  marched <- march_prisoners(camp, "C2004", "C2005")
  on_the_way <- fill_log_sheets(marched, "commonwealth")
  expect_false(on_the_way$prisoners$camp)
  expect_equal(on_the_way$prisoners$cp_spent, sum(path_cost(camp$map, c("C2004", "C2005"), "foot", camp$weather)$cp))
  expect_equal(nrow(fill_log_sheets(camp, "axis")$prisoners), 0)
})

test_that("4.54#4, 4.54#5: a row for each plane with its state, pilot and mission", {
  game <- game_new(example_map(), air = TRUE, strict = FALSE) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn", refitted = 10, fuelled = 8, pilot = 2) |>
    add_sgsu("33 Sqn", "C2002") |>
    fly_mission("33 Sqn", "C2005", "CAP-O", count = 4)
  sheets <- fill_log_sheets(game)
  expect_equal(sheets$planes$id, 1:12)
  expect_equal(sum(sheets$planes$mission %in% "CAP-O"), 4)
  expect_true(all(sheets$planes$target[!is.na(sheets$planes$pilot)] == "C2005"))
  expect_equal(sheets$planes$pilot_rating[!is.na(sheets$planes$pilot)], 2)
  expect_equal(unlist(sheets$air_missions[c("target", "base", "planes")], use.names = FALSE), c("C2005", "C2002", "4"))
  expect_equal(sheets$squadrons$sgsu_id, game$units$unit_id[game$units$name == "33 Sqn"])
  sheets_agree(game, sheets)
})

test_that("4.55#5, 24.9#8: dumps, dummies and supplies that lie outside a dump", {
  game <- brigade_game() |> add_dump("C2005", "commonwealth", kind = "dummy")
  game <- ns$put_supplies(game, "C2006", "commonwealth", "dump", NA_character_, fuel = 30)
  dumps <- fill_log_sheets(game, tables = "dumps")$dumps
  expect_equal(dumps$kind[match(c("C2002", "C2005", "C2006"), dumps$hex)], c("dump", "dummy", "dump"))
  expect_equal(dumps$built[match(c("C2002", "C2005", "C2006"), dumps$hex)], c(TRUE, TRUE, FALSE))
})

test_that("4.5#5: sheets brought up to date are the same as sheets filled in anew, and keep what did not change", {
  game <- brigade_game()
  before <- fill_log_sheets(game)
  expect_identical(fill_log_sheets(game, earlier = before), before)
  later <- add_dump(game, "C2005", "commonwealth", fuel = 100) |> edit_unit("RTR", cp_spent = 3)
  later$clock$stage <- 2
  after <- fill_log_sheets(later, earlier = before)
  expect_identical(after, fill_log_sheets(later))
  marked <- before
  marked$vehicles$model <- "kept"
  marked$dumps$hex <- "redone"
  mixed <- fill_log_sheets(later, earlier = marked)
  expect_identical(mixed$vehicles, marked$vehicles)
  expect_identical(mixed$dumps, after$dumps)
  one_side <- fill_log_sheets(later, "axis", earlier = before)
  expect_identical(one_side, fill_log_sheets(later, "axis"))
  expect_lt(as.numeric(utils::object.size(attr(after, "read"))), 10000)
})

test_that("4.5#5: an empty game has every table with the columns of a full one", {
  empty <- fill_log_sheets(game_new(example_map(), strict = FALSE))
  full <- fill_log_sheets(brigade_game())
  for (name in setdiff(names(full), c("supply_needs", "supply_stocks"))) expect_identical(names(empty[[name]]), names(full[[name]]), label = name)
  expect_true(all(vapply(empty[setdiff(names(empty), c("supply_needs", "supply_stocks"))], nrow, 0L) == 0))
})

test_that("4.5#5: the sheets of a simulated game agree with its state after every stage", {
  skip_on_cran()
  run <- simulate_game("The Race for Tobruk", stages = 1, seed = 3, moves = 2, max_units = 60)
  sheets <- fill_log_sheets(run$game)
  sheets_agree(run$game, sheets)
  run <- simulate_game(resume = run, stages = 1)
  sheets <- fill_log_sheets(run$game, earlier = sheets)
  expect_identical(sheets, fill_log_sheets(run$game))
  sheets_agree(run$game, sheets)
})
