# Round 2 fixes of the air and logistics lane. Each test drives a strict game to
# the step of the rule and shows the rule firing in the state action.

strict_v2 <- function(...) game_new(example_map(), air = TRUE, strict = TRUE, ...)
case_of <- function(expr) tryCatch({ expr; NA_character_ }, rule_violation = function(e) sub("^\\[([^]]+)\\].*$", "\\1", conditionMessage(e)))
mark_of <- function(game, subject, name) sandfront:::get_mark(game, subject, name)
planes_in <- function(game, squadron) sum(game$planes$count[game$planes$squadron %in% squadron])
# advance_to() rolls for the weather on its way; the tests need a flying day.
fly_to <- function(game, key) {
  set.seed(1)
  game <- advance_to(game, key)
  game$weather <- list(kind = "normal", sections = LETTERS[1:5])
  game
}

raid_v2 <- function() {
  strict_v2() |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "Hurri A") |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "Hurri B") |>
    add_planes("Bf. 109E", 12, "C2009", "German", "JG 27") |>
    add_planes("C.R. 42 Falco", 9, "C2009", "Italian", "150a") |>
    add_planes("Ju. 88D", 12, "C2009", "German", "KG 30") |>
    fly_to("air assignment") |>
    fly_mission("Hurri A", "C2005", "CAP-O") |> fly_mission("Hurri B", "C2005", "CAP-O") |>
    fly_mission("JG 27", "C2005", "CAP-D") |> fly_mission("150a", "C2005", "CAP-D") |>
    fly_mission("KG 30", "C2005", "bomb", aim = "units") |>
    fly_to("air combat")
}

test_that("45.32, 45.18: the fighters in excess attack the screened bombers, a part of a squadron (R2-A-05)", {
  game <- fight_planes(raid_v2(), c("Hurri A", "Hurri B"), c("JG 27", "150a"), rolls = rep(66, 100))
  # 24 Hurricanes against 21 escorts: three in excess, and a squadron has twelve
  expect_equal(case_of(fight_planes(game, "Hurri B", "KG 30", rolls = rep(66, 60))), "45.32")
  expect_equal(case_of(fight_planes(game, "Hurri B", "KG 30", rolls = rep(66, 60), count = 4)), "45.32")
  fought <- fight_planes(game, "Hurri B", "KG 30", rolls = rep(c(66, 11), 30), count = 3)
  expect_true("45.32" %in% game_log(fought)$case)
  expect_match(tail(game_log(fought)$text, 1), "Hurri B loses 0 and KG 30 3 planes")
  expect_equal(planes_in(fought, "KG 30"), 9)
  expect_equal(planes_in(fought, "Hurri B"), 12)
  # three planes fight, not twelve: three dogfights that go against the attacker cost three planes
  expect_equal(planes_in(fight_planes(game, "Hurri B", "KG 30", rolls = rep(11, 60), count = 3), "Hurri B"), 9)
  # the pairing names the planes in excess as well
  paired <- fight_planes(game, "Hurri B", "KG 30", rolls = rep(c(66, 11), 30), pairing = c(1, 2, 3))
  expect_equal(planes_in(paired, "KG 30"), planes_in(fought, "KG 30"))
  expect_equal(case_of(fight_planes(game, "Hurri B", "KG 30", rolls = rep(11, 60), pairing = c(1, 2, 3, 4))), "45.32")
})

test_that("45.11: air combat takes squadron names under the documented arguments (R2-A-15)", {
  game <- raid_v2()
  named <- sandfront:::resolve_air_combat(game, attacker = c("Hurri A", "Hurri B"), defender = c("JG 27", "150a"), rolls = rep(26, 200))
  rows <- sandfront:::resolve_air_combat(game, a = sandfront:::flying_rows(game, c("Hurri A", "Hurri B")),
                                         d = sandfront:::flying_rows(game, c("JG 27", "150a")), rolls = rep(26, 200))
  expect_equal(named$planes, rows$planes)
  expect_equal(named$planes, fight_planes(game, c("Hurri A", "Hurri B"), c("JG 27", "150a"), rolls = rep(26, 200))$planes)
})

rule_v2 <- function(game, ...) {
  game$rulings <- utils::modifyList(as.list(game$rulings), list(...))
  game
}
flak_v2 <- function() {
  strict_v2() |> add_custom_unit("Flak", "German", "C2005", strength_of("Heavy (88mm Flak)", 4, "German")) |>
    add_planes("Blenheim Mk. IV", 12, "C2002", squadron = "45 Sqn") |> add_planes("167 Maryland", 12, "C2002", squadron = "55 Sqn") |>
    add_planes("Hurricane Mk. I", 6, "C2002", squadron = "33 Sqn") |> fly_to("air assignment") |>
    fly_mission("55 Sqn", "C2005", "mine") |> fly_mission("45 Sqn", "C2005", "bomb", aim = "units") |> fly_mission("33 Sqn", "C2005", "CAP-O") |>
    fly_to("flak")
}
flak_down <- function(game, squadron = "45 Sqn") 12 - planes_in(game, squadron)
flak_shots <- function(game) game_log(game)$text[game_log(game)$case == "46.3"]

test_that("erratum 46.4, F115: the density shift counts the group fired at unless ruling B is taken (V332)", {
  expect_equal(open_points$default[open_points$flag == "F115"], "A")
  by_group <- fire_flak(flak_v2(), "C2005", "axis", rolls = c(66, 11), groups = "day other bomb")
  expect_equal(flak_down(by_group), 2)
  by_hex <- fire_flak(rule_v2(flak_v2(), F115 = "B"), "C2005", "axis", rolls = c(66, 11), groups = "day other bomb")
  expect_equal(flak_down(by_hex), 3)
  expect_equal(flak_down(fire_flak(flak_v2(), "C2005", "axis", rolls = c(66, 11), groups = "day other bomb", density = "hex")), 3)
})

test_that("46.0, 46.27: a target group is fired at once in a flak step (R2-A-16)", {
  game <- flak_v2()
  once <- fire_flak(game, "C2005", "axis", rolls = c(56, 11), groups = "day other bomb")
  expect_equal(case_of(fire_flak(once, "C2005", "axis", rolls = c(56, 11), groups = "day other bomb")), "46.27")
  # the other groups may still be fired at, and only they are when none is named
  rest <- fire_flak(once, "C2005", "axis", rolls = rep(c(56, 11), 2))
  expect_length(flak_shots(rest), 3)
  expect_equal(planes_in(rest, "45 Sqn"), planes_in(once, "45 Sqn"))
  expect_equal(case_of(fire_flak(rest, "C2005", "axis", rolls = rep(c(56, 11), 3))), "46.27")
  # the next flak step is a new attack
  later <- fly_to(fly_to(once, "air missions"), "flak")
  expect_equal(mark_of(later, "C2005 axis day other bomb", "flak fired"), 0)
})

test_that("46.27, 46.0, F114: all points fire at each group, or each point at one group under ruling B (R2-L-24)", {
  expect_equal(open_points$default[open_points$flag == "F114"], "A")
  points <- function(game) as.numeric(sub(" flak points.*$", "", flak_shots(game)))
  whole <- fire_flak(flak_v2(), "C2005", "axis", rolls = rep(c(56, 11), 3))
  expect_length(unique(points(whole)), 1)
  total <- points(whole)[1]
  expect_gt(total, 1)
  split <- rule_v2(flak_v2(), F114 = "B")
  expect_equal(case_of(fire_flak(split, "C2005", "axis", rolls = rep(c(56, 11), 3))), "46.0")
  expect_equal(case_of(fire_flak(split, "C2005", "axis", rolls = rep(c(56, 11), 2), groups = c("day other bomb", "day fighter"), allocation = c(total, 1))), "46.0")
  # 46.0#13: whole strength points are told off, and a group of 1 point less takes the last of the four guns too
  each <- total / 4
  shared <- fire_flak(split, "C2005", "axis", rolls = rep(c(56, 11), 2), groups = c("day other bomb", "day fighter"), allocation = c(total - each, each))
  expect_equal(points(shared), c(total - each, each))
  expect_equal(case_of(fire_flak(split, "C2005", "axis", rolls = rep(c(56, 11), 2), groups = c("day other bomb", "day fighter"), allocation = c(total - 1, 1))), "46.0")
  expect_equal(points(fire_flak(split, "C2005", "axis", rolls = c(56, 11), groups = "day other bomb")), total)
})

convoy_v2 <- function(turn = 54) game_new(example_map(), turn = turn, logistics = TRUE, strict = TRUE) |> advance_to("convoy schedule")
# the stock of the Axis dump in a port after the arrival step of a stage of the next game-turn
arrive_v2 <- function(game, stage) {
  turn <- game$clock$turn + as.numeric(game$clock$step < 10 || current_step(game)$key == "convoy schedule")
  while (!(game$clock$turn == turn && current_step(game)$key == "arrival" && current_step(game)$stage == stage)) game <- advance(game)
  advance(game)
}
dump_v2 <- function(game, hex) {
  rows <- game$supplies$hex == hex & game$supplies$side == "axis" & is.na(game$supplies$holder)
  sum(game$supplies$stores[rows])
}

test_that("56.21, 56.22: bookings are tested against the tonnage rolled for the game-turn (R2-A-06)", {
  game <- convoy_v2(54)
  expect_equal(case_of(plan_convoy(game, 2, fuel = 8 * 21001, roll = 4)), "56.22")
  booked <- plan_convoy(game, 2, fuel = 8 * 20000, roll = 4)
  expect_match(game_log(booked)$text[game_log(booked)$case == "56.21"][1], "level E, roll 4: 21000 tons")
  # the tonnage is rolled once: a second die changes nothing, nor does a limit typed above it
  expect_equal(case_of(plan_convoy(booked, 3, stores = 1001, roll = 6)), "56.22")
  expect_equal(case_of(plan_convoy(booked, 3, stores = 1001, roll = 6, limit = 45000)), "56.22")
  expect_equal(case_of(roll_convoy_tonnage(booked, 6)), "56.21")
  expect_equal(sum(plan_convoy(booked, 3, stores = 1000)$convoys$tons), 21000)
  rolled <- roll_convoy_tonnage(game, 1)
  expect_equal(case_of(plan_convoy(rolled, 2, fuel = 8 * 14001, roll = 6)), "56.22")
})

test_that("erratum 56.25: tonnage assigned to an operations stage unloads in that stage (R2-L-06)", {
  game <- convoy_v2(54) |> plan_convoy(3, stores = 1000, roll = 4, stage = 2) |> plan_convoy(2, stores = 500)
  expect_equal(plan_convoy(game, 3, stores = 10, stage = 3)$convoys$stage, c(2, NA, 3))
  expect_equal(case_of(plan_convoy(game, 6, stores = 10, stage = 4)), "56.25")
  first <- arrive_v2(game, 1)
  expect_equal(first$clock$turn, 55)
  expect_equal(dump_v2(first, "Tripoli"), 500)
  expect_equal(dump_v2(first, "A4827"), 0)
  expect_equal(first$convoys$arrived, c(FALSE, TRUE))
  second <- arrive_v2(first, 2)
  expect_equal(dump_v2(second, "A4827"), 1000)
  expect_true(all(second$convoys$arrived))
})

test_that("erratum to chart 55.3: at shipping rate G tonnage over the capacity of the port goes to Tripoli (R2-L-06)", {
  expect_equal(convoy_level(35), "G")
  game <- convoy_v2(34)
  expect_equal(case_of(plan_convoy(game, 3, stores = 9000, roll = 1)), "56.27")
  booked <- plan_convoy(game, 3, stores = 9000, roll = 1, overflow = TRUE)
  landed <- arrive_v2(booked, 1)
  expect_equal(dump_v2(landed, "A4827"), 2500)
  expect_equal(dump_v2(landed, "Tripoli"), 6500)
  expect_true(landed$convoys$arrived)
  expect_true("55.3" %in% game_log(landed)$case)
  # no other rate sends tonnage on
  expect_equal(case_of(plan_convoy(convoy_v2(54), 3, stores = 100, roll = 4, overflow = TRUE)), "55.3")
  plain <- arrive_v2(plan_convoy(game, 3, stores = 7500, roll = 1), 1)
  expect_equal(dump_v2(plain, "Tripoli"), 0)
})

test_that("34.83, charts 34.88 and 34.89: the pilots of the month arrive with arrive() and join squadrons (R2-L-07)", {
  turn <- date_turn(1941, 5, 1)
  due <- pilots_arriving("Commonwealth", turn, 7)
  expect_gt(sum(due), 0)
  game <- game_new(example_map(), turn = turn, air = TRUE, strict = TRUE) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |> advance_to("arrival")
  expect_equal(current_step(game)$stage, 1)
  landed <- arrive(game, pilot_rolls = c(Commonwealth = 7, German = 2, Italian = 12))
  pool <- landed$pilots[landed$pilots$squadron == "Commonwealth pilot pool", ]
  expect_equal(as.numeric(table(factor(pool$rating, names(due)))), as.numeric(due))
  expect_equal(sum(landed$pilots$squadron == "Italian pilot pool"), sum(pilots_arriving("Italian", turn, 12)))
  expect_true("34.83" %in% game_log(landed)$case)
  # once a month: a second call and the later stages bring none
  expect_equal(nrow(arrive(landed, pilot_rolls = c(Commonwealth = 7, German = 2, Italian = 12))$pilots), nrow(landed$pilots))
  later <- landed
  repeat { later <- advance(later); if (current_step(later)$key == "arrival") break }
  expect_equal(current_step(later)$stage, 2)
  expect_equal(nrow(arrive(later, pilot_rolls = c(Commonwealth = 7, German = 7, Italian = 7))$pilots), nrow(landed$pilots))
  # the pilot who joins a squadron is one of those who arrived
  rating <- pool$rating[1]
  joined <- assign_pilot(landed, "33 Sqn", rating)
  expect_equal(nrow(joined$pilots), nrow(landed$pilots))
  expect_equal(sum(joined$pilots$squadron == "33 Sqn"), 1)
  expect_equal(sum(joined$pilots$squadron == "Commonwealth pilot pool"), nrow(pool) - 1)
  # Marseille arrives without a roll (34.83)
  ace <- game_new(example_map(), turn = 29, air = TRUE, strict = TRUE) |> advance_to("arrival") |> arrive()
  expect_equal(ace$pilots$rating[ace$pilots$squadron == "German pilot pool"], 6)
})

test_that("30.22, 12.45, 16.21: a bombardment from the sea is a barrage in the combat record (R2-L-16)", {
  game <- strict_v2() |> add_custom_unit("Foot", "Italian", "C2302", strength_of("s", 6, "Italian")) |>
    add_custom_unit("Scouts", "Commonwealth", "C2303", strength_of("Stuart M3", 6), category = "recce") |>
    add_ship("Valiant", "BB", 6, 12, "Alexandria") |> fly_to("fleet") |> sail("Valiant", "C2302", sea_hexes = 40) |> fly_to("barrage")
  toe <- function(x) sum(sandfront:::strength_in(x, sandfront:::find_unit(x, "Foot"))$toe)
  shelled <- bombard_from_sea(game, "Valiant", "Foot", roll = 66)
  expect_match(tail(game_log(shelled)$text, 1), "6 points at Foot, roll 66: pinned, 1 points lost")
  # the unit is in the combat record as barraged and the loss waits for the end of the barrages (12.45)
  expect_true(shelled$combat$barraged[shelled$combat$unit_id == sandfront:::find_unit(shelled, "Foot")])
  expect_equal(toe(shelled), 6)
  expect_equal(mark_of(shelled, "C2302", "bombarded"), 1)
  expect_equal(mark_of(shelled, "Valiant", "bombarded"), sandfront:::stage_index(shelled))
  done <- advance(shelled)
  expect_equal(toe(done), 5)
  expect_true("12.45" %in% game_log(done)$case)
  # a hex that was barraged is not reconnoitered in that stage (16.21)
  patrol <- done
  while (!(current_step(patrol)$key == "patrol" && current_step(patrol)$side %in% "commonwealth")) patrol <- advance(patrol)
  expect_equal(patrol$clock$stage, shelled$clock$stage)
  expect_equal(case_of(send_patrol(patrol, "Scouts", "C2302", rolls = c(3, 3, 3))), "16.21")
})

bomb_v2 <- function(zone = TRUE) {
  game <- strict_v2() |> add_custom_unit("Foot", "Italian", "C2005", strength_of("s", 6, "Italian")) |>
    add_planes("Blenheim Mk. IV", 12, "C2002", squadron = "55 Sqn")
  if (zone) game <- add_custom_unit(game, "Guards", "Commonwealth", "C2004", strength_of("Matilda Mk.II", 12), stacking = 3)
  game |> fly_to("air assignment") |> fly_mission("55 Sqn", "C2005", "bomb", aim = "units") |> fly_to("air missions")
}

test_that("41.31: bombs on units need the units named (R2-A-18)", {
  game <- bomb_v2()
  expect_equal(case_of(drop_bombs(game, "55 Sqn", "units", roll = 66)), "41.31")
  expect_equal(case_of(drop_bombs(game, "55 Sqn", "units", "Guards", roll = 66)), "41.31")
  bombed <- drop_bombs(game, "55 Sqn", "units", "Foot", roll = 66)
  expect_true(bombed$units$air_pinned[bombed$units$name == "Foot"])
})

test_that("41.91: the pin from the air records whether the unit is in an enemy zone of control (R2-L-05)", {
  id <- function(x) sandfront:::find_unit(x, "Foot")
  near <- drop_bombs(bomb_v2(TRUE), "55 Sqn", "units", "Foot", roll = 66)
  expect_true(near$units$air_pinned[near$units$name == "Foot"])
  expect_equal(mark_of(near, id(near), "air pinned in zone"), 1)
  expect_equal(near$marks$until[near$marks$mark == "air pinned in zone"], "turn")
  far <- drop_bombs(bomb_v2(FALSE), "55 Sqn", "units", "Foot", roll = 66)
  expect_true(far$units$air_pinned[far$units$name == "Foot"])
  expect_equal(mark_of(far, id(far), "air pinned in zone"), 0)
  expect_equal(nrow(far$marks[far$marks$mark == "air pinned in zone", ]), 1)
})

step_v2 <- function(game, key, side = NULL, stage = NULL) {
  hit <- function(x) current_step(x)$key == key && (is.null(side) || current_step(x)$side %in% side) && (is.null(stage) || current_step(x)$stage == stage)
  while (!hit(game)) game <- advance(game)
  game$weather <- list(kind = "normal", sections = LETTERS[1:5])
  game
}
rail_v2 <- function(turn) {
  game_new(example_map(), turn = turn, logistics = TRUE, strict = TRUE) |>
    add_dump("C2002", "commonwealth", fuel = 20000, stores = 100) |> add_dump("C2008", "commonwealth")
}

test_that("54.34: a month without a closed stage closes the railway in its last operations stage (R2-L-41)", {
  turn <- date_turn(1941, 6, 1) - 1
  expect_false(turn_date(turn)$month == turn_date(turn + 1)$month)
  open <- rail_v2(turn) |> step_v2("rail", "commonwealth", 2)
  expect_no_error(rail_supplies(open, "C2002", "C2008", "fuel", 1000))
  last <- step_v2(open, "rail", "commonwealth", 3)
  expect_equal(case_of(rail_supplies(last, "C2002", "C2008", "fuel", 1000)), "54.34")
  # the player who named the stage earlier in the month uses the last one
  named <- rail_v2(turn) |> step_v2("rail", "commonwealth", 1) |> close_railway()
  expect_equal(case_of(rail_supplies(named, "C2002", "C2008", "fuel", 1000)), "54.34")
  expect_no_error(rail_supplies(step_v2(named, "rail", "commonwealth", 3), "C2002", "C2008", "fuel", 1000))
  # and the third stage of any other game-turn of the month is open
  expect_no_error(rail_supplies(step_v2(rail_v2(turn - 1), "rail", "commonwealth", 3), "C2002", "C2008", "fuel", 1000))
})

test_that("24.9, 24.13: build_dump() in the construction step (R2-L-42)", {
  game <- game_new(example_map(), logistics = TRUE, strict = TRUE) |>
    add_custom_unit("RE", "Commonwealth", "C2004", strength_of("m", 3, "Commonwealth"), category = "engineer") |>
    add_dump("C2004", "commonwealth", stores = 50)
  expect_equal(case_of(build_dump(game, "RE")), "5.2")
  step <- step_v2(game, "construction")
  built <- build_dump(step, "RE")
  expect_equal(tail(game_log(built)$case, 1), "24.9")
  expect_equal(built$units$cp_spent, construction_plan("dump")$cp)
  expect_equal(sum(built$supplies$stores), sum(step$supplies$stores) - construction_plan("dump")$stores)
})

wreck_v2 <- function() {
  game <- game_new(example_map(), logistics = TRUE, strict = TRUE) |> add_dump("C1905", "commonwealth", stores = 500, fuel = 500)
  game$vehicles <- tibble::tibble(hex = "C1905", nation = "Commonwealth", model = "medium truck", status = "broken down", toe = 3,
                                  towed_stage = FALSE, towed_phase = FALSE)
  game
}

test_that("21.61, 21.63: tow_vehicles() in the towing step (R2-L-42)", {
  game <- wreck_v2()
  expect_equal(case_of(tow_vehicles(game, "C1905", "medium truck", c("C1905", "C1906"))), "5.2")
  step <- step_v2(game, "towing", "commonwealth")
  towed <- tow_vehicles(step, "C1905", "medium truck", c("C1905", "C1906"))
  expect_equal(towed$vehicles$hex, "C1906")
  expect_true(towed$vehicles$towed_stage)
  expect_equal(tail(game_log(towed)$case, 1), "21.63")
  expect_equal(case_of(tow_vehicles(step, "C1905", "Pz III H", c("C1905", "C1906"))), "21.61")
  expect_equal(case_of(tow_vehicles(step_v2(game, "towing", "axis"), "C1905", "medium truck", c("C1905", "C1906"))), "5.2")
})

test_that("22.11, 22.8: repair_vehicles() in the maintenance step (R2-L-42)", {
  game <- wreck_v2()
  expect_equal(case_of(repair_vehicles(game, "C1905", "medium truck", roll = 1)), "5.2")
  step <- step_v2(game, "maintenance", "commonwealth")
  mended <- repair_vehicles(step, "C1905", "medium truck", roll = 1)
  back <- repair("truck", "broken down", "field", 3, 1, FALSE, controller = "commonwealth", owner = "Commonwealth")$repaired
  expect_gt(back, 0)
  expect_equal(sum(mended$units$medium), back)
  expect_equal(sum(mended$vehicles$toe), 3 - back)
  expect_true("22.8" %in% game_log(mended)$case)
  expect_equal(case_of(repair_vehicles(step, "C1906", "medium truck", roll = 1)), "22.11")
})

test_that("30.55, 30.52: move_by_sea() in the truck convoy step (R2-L-42)", {
  game <- game_new(strict = TRUE) |> add_custom_unit("Foot", "Commonwealth", "Alexandria", strength_of("m", 3, "Commonwealth"))
  expect_equal(case_of(move_by_sea(game, "Foot")), "5.2")
  step <- step_v2(game, "truck convoy")
  moved <- move_by_sea(step, "Foot")
  expect_equal(moved$units$hex, unlist(locations$hex[locations$place == "Tobruk"])[1])
  expect_equal(tail(game_log(moved)$case, 1), "30.55")
  expect_equal(case_of(move_by_sea(moved, "Foot", "Tobruk", "Alexandria")), "30.55")
  other <- add_custom_unit(moved, "More", "Commonwealth", "Alexandria", strength_of("m", 3, "Commonwealth"))
  expect_equal(case_of(move_by_sea(other, "More")), "30.54")
  expect_equal(case_of(move_by_sea(other, "More", "Alexandria", "Bardia")), "30.54")
  expect_equal(case_of(move_by_sea(set_units(other, other$units$unit_id[2], hex = moved$units$hex[1]), "More", "Tobruk", "Alexandria")), "30.52")
})

test_that("30.54, 55.3: units share a transfer up to the smaller port, and a small port takes one unit without points", {
  game <- game_new(strict = TRUE)
  for (name in c("One", "Two", "Three")) game <- add_custom_unit(game, name, "Commonwealth", "Alexandria", strength_of("m", 1, "Commonwealth"), stacking = 0)
  step <- step_v2(game, "truck convoy")
  both <- step |> move_by_sea("One") |> move_by_sea("Two")
  expect_equal(both$units$hex[1:2], rep(unlist(locations$hex[locations$place == "Tobruk"])[1], 2))
  expect_equal(case_of(move_by_sea(both, "Three")), "30.54")
  small <- move_by_sea(step, "One", "Alexandria", "Bardia")
  expect_equal(case_of(move_by_sea(small, "Two", "Alexandria", "Bardia")), "30.54")
})

test_that("20.84, 20.9, 64.75: withdraw_unit() takes a unit out of play (R2-L-42)", {
  game <- game_new(strict = TRUE) |> add_custom_unit("Foot", "Commonwealth", "Alexandria", strength_of("m", 3, "Commonwealth")) |>
    add_custom_unit("Far", "Commonwealth", "C4807", strength_of("m", 3, "Commonwealth")) |> step_v2("arrival")
  gone <- withdraw_unit(game, "Foot")
  expect_false(gone$units$active[gone$units$name == "Foot"])
  expect_equal(tail(game_log(gone)$case, 1), "20.84")
  expect_equal(tail(game_log(withdraw_unit(game, "Foot", voluntary = TRUE))$case, 1), "20.9")
  expect_equal(case_of(withdraw_unit(game, "Far", voluntary = TRUE)), "64.75")
  forced <- withdraw_unit(game, "Far")
  expect_match(tail(game_log(forced)$text, 1), "eliminated because it could not withdraw")
})
