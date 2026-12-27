race <- scenario_game("The Race for Tobruk", logistics = TRUE, air = TRUE)

mark <- function(state, subject, name, value = 1) sandfront:::set_mark(state, subject, name, value, "segment")

test_that("59.2: the kind of unit is the first item in the parentheses", {
  expect_equal(setup_notation("3 RHA (AT, 7 Spt/7)")$type, "anti-tank")
  expect_equal(setup_notation("3 RHA (AT, 7 Spt/7)")$parent, "7 Spt/7")
  expect_equal(setup_notation("X Cp (Ar)")$type, "artillery")
  expect_true(is.na(setup_notation("1 RTR (7/7)")$type))
  expect_equal(setup_notation("III(M) tank Bn")$name, "III(M) tank Bn")
})

test_that("59.2: det, less, assg and att are read as lists", {
  read <- setup_notation("7 Support Group (7; det 11 Hus [R], 4 RHA; assg 1 Light AA, 60 Field Arty)")
  expect_equal(read$det, c("11 Hus [R]", "4 RHA"))
  expect_equal(read$assg, c("1 Light AA", "60 Field Arty"))
  expect_equal(setup_notation("24 Aus Bde (9 Aus; less 2/32 Bn)")$less, "2/32 Bn")
  expect_equal(setup_notation("22 Gds Bde (I; att 1 Buffs, 2 Scots Gds)")$att, c("1 Buffs", "2 Scots Gds"))
  expect_equal(unit_abbreviation(c("Cp", "CCNN", "CLY")), c("corps", "Blackshirts", "County of London Yeomanry"))
})

test_that("59.2: places of the set-up are read as areas", {
  expect_equal(setup_area("Tobruk C4807")$kind, "hex")
  expect_equal(setup_area("Alexandria E3613 and/or E3714")$hexes, c("E3613", "E3714"))
  expect_equal(setup_area("Tripoli")$kind, "box")
  expect_true(setup_hex_ok("within one hex of El Agheila A1816, not east of it", "A1815"))
  expect_false(setup_hex_ok("within one hex of El Agheila A1816, not east of it", "A1817"))
  expect_false(setup_hex_ok("within one hex of El Agheila A1816, not east of it", "A2020"))
  expect_equal(setup_hex_ok("anywhere on map D or E", c("D3714", "C4807")), c(TRUE, FALSE))
  expect_equal(setup_hex_ok("anywhere in Libya", c("B4921", "C4020", "C4021", "D3714")), c(TRUE, TRUE, FALSE, FALSE))
  expect_true(setup_hex_ok("triangle C3916, Sidi Omar C3618, C3922", "C3819"))
  expect_false(setup_hex_ok("triangle C3916, Sidi Omar C3618, C3922", "C4807"))
})

test_that("59.2: entries are matched to the unit sheets with their parts", {
  setup <- scenario_setup("The Race for Tobruk")
  expect_gte(sum(lengths(setup$units) > 0), 51)
  brigade <- setup[setup$unit == "24 Aus Bde (9 Aus; less 2/32 Bn)", ]
  names <- order_of_battle$name[match(brigade$units[[1]], order_of_battle$unit_id)]
  expect_true("2/28 Aus Inf Bn" %in% names)
  expect_false("2/32 Aus Inf Bn" %in% names)
  guards <- setup[grepl("^22 Gds Bde", setup$unit), ]
  attached <- order_of_battle$name[match(guards$attached[[1]], order_of_battle$unit_id)]
  expect_setequal(attached, c("1st Buffs", "2nd Scots Guards", "3rd Coldstream Guards"))
  expect_false(anyDuplicated(unlist(setup$units)) > 0)
})

test_that("59.2: a scenario game places what the set-up fixes and lists the rest", {
  expect_false(anyDuplicated(race$units$unit_id) > 0)
  expect_true(all(race$setup$placed[race$setup$area %in% c("hex", "box") & lengths(race$setup$units) > 0]))
  expect_true(any(!race$setup$placed))
  expect_true("C4807" %in% race$units$hex)
  expect_true("61.2" %in% race$log$case)
  expect_true(all(c("Tripoli") %in% race$units$hex))
})

test_that("59.2: a free entry is placed inside its area only", {
  entry <- which(race$setup$unit == "Ariete Div")
  placed <- place_setup(race, entry, "A1715")
  expect_true(placed$setup$placed[entry])
  expect_true(all(placed$units$hex[placed$units$unit_id %in% race$setup$units[[entry]]] == "A1715"))
  expect_equal(tail(placed$log$case, 1), "59.2")
  expect_error(place_setup(race, entry, "A2020"), class = "rule_violation")
  expect_error(place_setup(placed, entry, "A1715"), class = "rule_violation")
})

test_that("61.41: the Italian divisions set up more than two hexes apart", {
  pavia <- which(race$setup$unit == "Pavia Div")
  bologna <- which(race$setup$unit == "Bologna Div")
  first <- place_setup(race, pavia, "A2308")
  expect_error(place_setup(first, bologna, "A2408"), class = "rule_violation")
  expect_true(place_setup(first, bologna, "A2605")$setup$placed[bologna])
})

test_that("59.2: nothing is set up once play has begun", {
  # Round 2 (R2-L-36): advance() now refuses to leave the first step while the dumps of 61.36 are unplaced,
  # so the pool is emptied here to let play begin.
  expect_error(advance(race), class = "rule_violation")
  placed <- race
  placed$setup_pools[placed$setup_pools$case == "61.36" & placed$setup_pools$kind == "dump", c("real", "dummy")] <- 0
  later <- advance(placed)
  entry <- which(race$setup$unit == "Ariete Div")
  expect_error(place_setup(later, entry, "A1715"), class = "rule_violation")
  expect_error(place_setup_dump(later, "axis", "dumps", "A2308", 100, 100, 100, 100), class = "rule_violation")
})

test_that("59.2: units of one hex are attached freely at the start", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("HQ", "Commonwealth", "C2002", category = "headquarters", stacking = 2) |>
    add_custom_unit("Tanks", "Commonwealth", "C2002", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Guns", "Commonwealth", "C2003", strength_of("25-pounder Gun", 4)) |>
    mark("game", "setup open")
  joined <- setup_attach(game, "Tanks", "HQ")
  expect_equal(joined$units$attached_to[joined$units$name == "Tanks"], joined$units$unit_id[joined$units$name == "HQ"])
  expect_equal(joined$units$cp_spent[joined$units$name == "Tanks"], 0)
  expect_equal(tail(joined$log$case, 1), "59.2")
  expect_true(is.na(setup_attach(joined, "Tanks", "HQ", detach = TRUE)$units$attached_to[2]))
  expect_error(setup_attach(game, "Guns", "HQ"), class = "rule_violation")
  expect_error(setup_attach(advance(game), "Tanks", "HQ"), class = "rule_violation")
})

test_that("59.42: first line trucks are divided among the units of their hex", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Foot", "Italian", "C2002", strength_of("m", 6, "Commonwealth"), trucks = c(10, 25, 10)) |>
    add_custom_unit("Guns", "Italian", "C2002", strength_of("m", 4, "Commonwealth")) |>
    add_custom_unit("Far", "Italian", "C2004", strength_of("m", 4, "Commonwealth")) |>
    mark("game", "setup open")
  shared <- setup_trucks(game, "Foot", "Guns", c(0, 10, 5))
  expect_equal(unlist(shared$units[shared$units$name == "Guns", c("light", "medium", "heavy")], use.names = FALSE), c(0, 10, 5))
  expect_equal(unlist(shared$units[shared$units$name == "Foot", c("light", "medium", "heavy")], use.names = FALSE), c(10, 15, 5))
  expect_equal(tail(shared$log$case, 1), "59.42")
  expect_error(setup_trucks(game, "Foot", "Far", c(0, 1, 0)), class = "rule_violation")
  expect_error(setup_trucks(game, "Foot", "Guns", c(0, 30, 0)), class = "rule_violation")
})

test_that("61.43: the Italian pool of first line trucks is handed out freely", {
  expect_equal(unlist(setup_pools(race)[setup_pools(race)$kind == "first line", c("light", "medium", "heavy")], use.names = FALSE), c(45, 220, 50))
  trento <- race$units$unit_id[race$units$name == "102nd Trento Div HQ"]
  given <- setup_trucks(race, "pool", trento, c(5, 100, 0))
  expect_equal(given$units$medium[given$units$unit_id == trento], 100)
  expect_equal(setup_pools(given)$medium[setup_pools(given)$kind == "first line"], 120)
  expect_equal(tail(given$log$case, 1), "61.43")
  expect_error(setup_trucks(race, "pool", trento, c(0, 300, 0)), class = "rule_violation")
})

test_that("61.36: no dump holds over a quarter of a kind and a real dump at least 50 of each", {
  placed <- place_setup_dump(race, "commonwealth", "dumps", "B4004", ammunition = 400, fuel = 600, stores = 400)
  expect_equal(stock(placed, "B4004", "commonwealth")$fuel, 600)
  expect_equal(setup_pools(placed)$real[setup_pools(placed)$pool == "dumps" & setup_pools(placed)$side == "commonwealth"], 8)
  expect_equal(tail(placed$log$case, 1), "61.36")
  expect_error(place_setup_dump(race, "commonwealth", "dumps", "B4004", ammunition = 500, fuel = 600, stores = 400), class = "rule_violation")
  expect_error(place_setup_dump(race, "commonwealth", "dumps", "B4004", ammunition = 400, fuel = 600, stores = 20), class = "rule_violation")
  expect_error(place_setup_dump(race, "commonwealth", "dumps", "C4807", ammunition = 400, fuel = 600, stores = 400), class = "rule_violation")
  expect_error(require_setup_complete(race), class = "rule_violation")
})

test_that("61.44: an Axis dump holds at most half of a kind, between El Agheila and Nofilia", {
  placed <- place_setup_dump(race, "axis", "dumps", "A2308", ammunition = 1250, fuel = 4800, stores = 400, water = 500)
  expect_equal(stock(placed, "A2308", "axis")$ammunition, 1250)
  expect_error(place_setup_dump(race, "axis", "dumps", "A2308", ammunition = 1300, fuel = 100, stores = 100, water = 100), class = "rule_violation")
  expect_error(place_setup_dump(race, "axis", "dumps", "B4004", ammunition = 100, fuel = 100, stores = 100, water = 100), class = "rule_violation")
})

test_that("59.53: a dummy dump does not share a hex with an air facility", {
  dummy <- place_setup_dump(race, "commonwealth", "dumps", "B5407", dummy = TRUE)
  expect_true(any(dummy$supplies$kind == "dummy" & dummy$supplies$hex == "B5407"))
  expect_equal(tail(dummy$log$case, 1), "59.53")
  expect_error(place_setup_dump(race, "commonwealth", "dumps", "B4004", dummy = TRUE), class = "rule_violation")
})

test_that("59.52: supplies for the air facilities go to an air facility on the map", {
  placed <- place_setup_dump(race, "commonwealth", "air facilities", "C4507", ammunition = 100, fuel = 80)
  expect_equal(stock(placed, "C4507", "commonwealth")$ammunition, 100)
  expect_equal(setup_pools(placed)$ammunition[setup_pools(placed)$pool == "air facilities" & setup_pools(placed)$side == "commonwealth"], 150)
  expect_error(place_setup_dump(race, "commonwealth", "air facilities", "C4406", ammunition = 100), class = "rule_violation")
  expect_error(place_setup_dump(race, "commonwealth", "air facilities", "Port Said", ammunition = 100), class = "rule_violation")
})

test_that("59.43, 59.44, 59.45: convoys start where their trucks may and may be loaded", {
  field <- race |>
    place_setup_work("axis", "airfield", "A1810") |>
    place_setup_trucks("axis", "trucks: air facilities", "A1810", c(0, 5, 0))
  expect_error(place_setup_trucks(race, "axis", "trucks: air facilities", "A2308", c(0, 5, 0)), class = "rule_violation")
  boxed <- place_setup_trucks(race, "axis", "trucks: any purpose", "Tripoli", c(10, 50, 0), load = c(fuel = 100))
  convoy <- tail(boxed$units, 1)
  expect_equal(convoy$category, "truck")
  expect_equal(convoy$medium, 50)
  expect_equal(boxed$supplies$fuel[boxed$supplies$holder %in% as.character(convoy$unit_id)], 100)
  expect_equal(tail(boxed$log$case, 1), "59.45")
  expect_equal(setup_pools(boxed)$medium[setup_pools(boxed)$pool == "trucks: any purpose"], 230)
  expect_error(place_setup_trucks(race, "axis", "trucks: any purpose", "A0101", c(0, 5, 0)), class = "rule_violation")
  expect_error(place_setup_trucks(race, "axis", "trucks: any purpose", "Tripoli", c(0, 1, 0), load = c(fuel = 100000)), class = "rule_violation")
  expect_error(place_setup_trucks(race, "axis", "trucks: any purpose", "Tripoli", c(0, 500, 0)), class = "rule_violation")
  expect_equal(tail(field$units$hex, 1), "A1810")
})

test_that("61.6: four level 1 fortifications go within two hexes of Tobruk", {
  built <- place_setup_work(race, "commonwealth", "fortifications", "C4806")
  expect_true(any(built$works$kind == "fortification" & built$works$hex == "C4806" & built$works$level == 1))
  expect_equal(tail(built$log$case, 1), "61.6")
  expect_error(place_setup_work(race, "commonwealth", "fortifications", "C4507"), class = "rule_violation")
  full <- built |>
    place_setup_work("commonwealth", "fortifications", "C4808") |>
    place_setup_work("commonwealth", "fortifications", "C4707") |>
    place_setup_work("commonwealth", "fortifications", "C4907")
  expect_error(place_setup_work(full, "commonwealth", "fortifications", "C4706"), class = "rule_violation")
})

test_that("61.42: the Axis air facilities go west of El Agheila", {
  expect_true(any(place_setup_work(race, "axis", "airfield", "A1810")$works$hex == "A1810"))
  expect_error(place_setup_work(race, "axis", "airfield", "A1820"), class = "rule_violation")
})

test_that("61.32, 61.38, 61.41: the scenario changes strengths at the start", {
  sabratha <- order_of_battle$unit_id[grepl("^(I|II|III)/8[56] Infantry Bn$", order_of_battle$name)]
  expect_false(any(sabratha %in% race$units$unit_id))
  weak <- order_of_battle$unit_id[order_of_battle$name == "60th Machinegun Bn"]
  expect_equal(sum(race$strength$toe[race$strength$unit_id == weak]), 1)
  cairo <- which(race$setup$unit == "Polish Bde")
  expect_true(all(held_in_base(place_setup(race, cairo, "E1829"), race$setup$units[[cairo]])))
})

test_that("60.7, 61.6, 62.5, 63.74: ports and works stand as the scenario says", {
  expect_equal(race$ports$level[race$ports$port == "Benghazi"], 0)
  expect_equal(race$ports$level[race$ports$port == "Tobruk"], 2)
  crusader <- scenario_conditions("Operation Crusader")
  expect_equal(crusader$where[crusader$what == "railroad ends"], "C3430")
  expect_equal(crusader$value[crusader$what == "fortification" & crusader$side == "commonwealth"], 2)
  alamein <- scenario_conditions("The Long Retreat")
  expect_equal(alamein$value[alamein$what == "port level" & alamein$where == "Benghazi"], 1)
  expect_equal(alamein$value[alamein$what == "port level" & alamein$where == "Tobruk"], 5)
  expect_true(any(race$works$kind == "major repair facility"))
})

test_that("60.34: Dumps 1 and 2 go on map C in Libya away from the Commonwealth", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Guard", "Commonwealth", "C2008", strength_of("m", 6, "Commonwealth")) |>
    mark("game", "setup open")
  game$setup_pools <- sandfront:::setup_pool_table(scenarios[[1]], TRUE, FALSE)
  placed <- place_setup_dump(game, "axis", "Dump 1", "C2002")
  expect_equal(unlist(stock(placed, "C2002", "axis"), use.names = FALSE), c(1000, 1500, 1500, 200))
  expect_equal(tail(placed$log$case, 1), "60.34")
  expect_error(place_setup_dump(game, "axis", "Dump 1", "C2005"), class = "rule_violation")
  expect_error(place_setup_dump(game, "axis", "Dump 1", "C2002", ammunition = 10), class = "rule_violation")
  expect_error(place_setup_dump(game, "axis", "Dump 1", "C2030"), class = "rule_violation")
  expect_error(place_setup_dump(placed, "axis", "Dump 1", "C2003"), class = "rule_violation")
  expect_true(any(place_setup_dump(game, "commonwealth", "Dump I", "C2030")$supplies$hex == "C2030"))
  expect_error(place_setup_dump(game, "commonwealth", "Dump I", "C2002"), class = "rule_violation")
})

test_that("62.35: four of six dumps are active and each gets a fifth of every kind", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |> mark("game", "setup open")
  game$setup_pools <- sandfront:::setup_pool_table(scenarios[[3]], TRUE, TRUE)
  placed <- place_setup_dump(game, "commonwealth", "dumps", "C3532", 100, 100, 50, 175)
  expect_equal(stock(placed, "C3532", "commonwealth")$water, 175)
  expect_error(place_setup_dump(game, "commonwealth", "dumps", "C3532", 100, 100, 50, 100), class = "rule_violation")
  one <- place_setup_dump(game, "commonwealth", "dumps", "C2005", 100, 100, 50, 175)
  expect_error(place_setup_dump(one, "commonwealth", "dumps", "C2006", 100, 100, 50, 175), class = "rule_violation")
  expect_error(place_setup_dump(game, "commonwealth", "dumps", "B2005", 100, 100, 50, 175), class = "rule_violation")
})

test_that("62.34: few trucks start within five hexes of Tobruk", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Garrison", "Commonwealth", "C4807", strength_of("m", 6, "Commonwealth")) |>
    mark("game", "setup open")
  game$setup_pools <- sandfront:::setup_pool_table(scenarios[[3]], TRUE, TRUE)
  expect_equal(tail(place_setup_trucks(game, "commonwealth", "trucks: maps C to E", "C4807", c(10, 20, 10))$units$heavy, 1), 10)
  expect_error(place_setup_trucks(game, "commonwealth", "trucks: maps C to E", "C4807", c(0, 21, 0)), class = "rule_violation")
  axis <- add_custom_unit(game, "Axis trucks", "German", "C4807", trucks = c(10, 20, 10))
  expect_equal(tail(place_setup_trucks(axis, "commonwealth", "trucks: maps C to E", "C4807", c(10, 20, 10))$units$heavy, 1), 10)
})

test_that("63.76, 63.77: minefields are real or dummy within their numbers", {
  game <- game_new(example_map(), strict = FALSE) |> mark("game", "setup open")
  game$setup_pools <- sandfront:::setup_pool_table(scenarios[[4]], FALSE, FALSE)
  real <- place_setup_work(game, "commonwealth", "minefields", "E3101")
  expect_true(any(real$works$kind == "minefield" & real$works$hex == "E3101"))
  expect_equal(tail(real$log$case, 1), "63.76")
  dummy <- place_setup_work(game, "commonwealth", "minefields", "E2901", dummy = TRUE)
  expect_true(any(dummy$works$kind == "dummy minefield"))
  expect_error(place_setup_work(real, "commonwealth", "minefields", "E3101"), class = "rule_violation")
  expect_error(place_setup_work(game, "commonwealth", "minefields", "D2001"), class = "rule_violation")
  expect_true(any(place_setup_work(game, "axis", "minefields near Tobruk", "C4806")$works$hex == "C4806"))
  expect_error(place_setup_work(game, "axis", "minefields near Tobruk", "C4207"), class = "rule_violation")
  expect_error(place_setup_work(game, "axis", "minefields in the rear", "C4806"), class = "rule_violation")
  expect_true(any(place_setup_work(game, "axis", "fortifications", "C4320")$works$kind == "fortification"))
})

test_that("63.45: the Axis has ten dumps at El Alamein, seven real, three dummies and at most five on map D", {
  game <- scenario_game("The Last Chance", logistics = TRUE, air = TRUE)
  left <- function(state) filter(state$setup_pools, .data$case == "63.45", .data$kind == "dump") |> arrange(.data$pool)
  desert <- filter(left(game), .data$pool == "map D dumps")
  quarter <- as.list(unlist(desert[c("ammunition", "fuel", "stores", "water")]) / 4)
  names(quarter) <- c("ammunition", "fuel", "stores", "water")
  for (hex in c("D2833", "D3032", "D3326", "D2831")) game <- do.call(place_setup_dump, c(list(game, "axis", "map D dumps", hex), quarter))
  expect_equal(left(game)$real, c(1, 3))
  expect_error(place_setup_dump(game, "axis", "other dumps", "B4933", 168, 167, 167, 167), class = "rule_violation")
  game <- place_setup_dump(game, "axis", "map D dumps", "D3405", dummy = TRUE)
  expect_equal(left(game)$real, c(0, 3))
  expect_equal(left(game)$dummy, c(0, 2))
  expect_error(place_setup_dump(game, "axis", "map D dumps", "D3406", dummy = TRUE), class = "rule_violation")
  for (hex in c("B4933", "B4432")) game <- place_setup_dump(game, "axis", "other dumps", hex, 167, 167, 167, 167)
  game <- place_setup_dump(game, "axis", "other dumps", "C4504", 166, 166, 166, 166)
  for (hex in c("B4903", "A2308")) game <- place_setup_dump(game, "axis", "other dumps", hex, dummy = TRUE)
  expect_equal(c(left(game)$real, left(game)$dummy), c(0, 0, 0, 0))
  expect_equal(sum(left(game)$ammunition), 0)
  expect_error(place_setup_dump(game, "axis", "other dumps", "C4004", 0, 0, 0, 0), class = "rule_violation")
})
