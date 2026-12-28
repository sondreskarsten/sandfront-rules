# Parts of rule cases that the test of the case named in untested_cases.csv did not hold.
on <- function(game, key, side = "commonwealth") {
  steps <- sequence_of_play(game$options$logistics, game$options$air)
  game$options$strict <- TRUE
  game$clock$player_a <- side
  game$clock$step <- which(steps$key == key & steps$stage %in% c(0, 1))[1]
  game$clock$stage <- steps$stage[game$clock$step]
  game
}
field <- function(...) game_new(example_map(), strict = FALSE, ...)
case_of <- function(expr) expect_error(expr, class = "rule_violation")$case
named <- function(game, name) game$units[game$units$name == name, ]
toe_of <- function(game, name) sum(game$strength$toe[game$strength$unit_id == named(game, name)$unit_id])
foot <- function(toe = 6, nation = "Commonwealth") strength_of("m", toe, nation)
worked <- function(game, hex, kind, level = 6, side = "commonwealth") {
  game$works <- dplyr::bind_rows(game$works, tibble::tibble(hex = hex, kind = kind, level = level, max_level = level, side = side))
  game
}
sky <- function() {
  field(air = TRUE) |>
    add_planes("Ju. 87B", 9, "C2009", "German", "StG") |>
    add_planes("Hurricane Mk. I", 16, "C2002", squadron = "33 Sqn")
}
placed <- function(name, ...) as.data.frame(setup_pools(scenario_game(name, ...)))
on_the_map <- sandfront:::on_map
unit_of <- sandfront:::unit_of
logged <- function(game, case) game$log$text[game$log$case %in% case]

test_that("6.25: positive cohesion raises the morale in an assault and negative cohesion lowers it", {
  rolls <- c(outer(1:6 * 10, 1:6, `+`))
  adjusted <- \(cohesion) purrr::map_dbl(rolls, \(roll) morale_check(1, cohesion, roll)$morale)
  expect_true(any(adjusted(3) > 1))
  expect_true(any(adjusted(-12) < 1, na.rm = TRUE))
  expect_true(all(adjusted(-12) <= adjusted(3), na.rm = TRUE))
})

test_that("8.81: Tripolitania, Tripoli, Gabes and Tunis are places, and a unit between two of them is in transit", {
  boxes <- c("Tripolitania", "Tripoli", "Gabes", "Tunis")
  game <- field()
  for (box in boxes) game <- add_custom_unit(game, paste("Foot", box), "German", box, foot(nation = "German"))
  for (box in boxes) {
    start <- if (box == "Tripoli") "Foot Tunis" else "Foot Tripoli"
    expect_match(named(off_map_move(on(game, "movement", "axis"), start, box), start)$hex, box)
  }
  expect_equal(case_of(off_map_move(on(game, "movement", "axis"), "Foot Tripoli", "Atlantis")), "8.81")
  gone <- off_map_move(on(game, "movement", "axis"), "Foot Tunis", "Tripoli")
  expect_false(named(gone, "Foot Tunis")$hex %in% c("Tunis", "Tripoli"))
  expect_equal(unlist(in_transit(gone, "Foot Tunis")[c("from", "to")], use.names = FALSE), c("Tunis", "Tripoli"))
})

test_that("10.25: a unit passes next to an enemy unit that controls no hexes", {
  row <- c("C2004", "C2005", "C2006")
  beside <- setdiff(intersect(hex_neighbours("C2004"), hex_neighbours("C2005")), "C2003")[1]
  held <- \(size) field() |>
    add_custom_unit("Foot", "Commonwealth", "C2003", foot(), stacking = 1) |>
    add_custom_unit("Enemy", "German", beside, foot(6, "German"), stacking = size)
  weak <- held(1)
  strong <- held(2)
  expect_false("C2004" %in% controlled_hexes(weak, "axis"))
  expect_true("C2004" %in% controlled_hexes(strong, "axis"))
  expect_equal(named(move_unit(weak, "Foot", row), "Foot")$hex, "C2006")
  expect_error(move_unit(strong, "Foot", row), class = "rule_violation")
})

test_that("11.3, 11.31: strengths fight as a tenth of points times rating, anti-air undivided", {
  expect_equal(actual_points(raw_points(strength_of("m", 15, "Commonwealth"))), 3)
  guns <- strength_of("25-pounder Gun", 6)
  game <- field() |>
    add_custom_unit("Guns", "Commonwealth", "C2003", guns, "artillery", 1) |>
    add_custom_unit("Enemy", "German", "C2004", foot(6, "German"), "infantry", 1)
  text <- logged(fire_barrage(on(game, "barrage"), "Guns", "Enemy", roll = 33), "12.6")
  expect_match(text[1], paste0("\\b", actual_points(6 * guns$barrage[1]), "\\b"))
  bofors <- strength_of("Light AA (Bofors 40mm)", 4)
  expect_equal(unname(flak_points(bofors)[1]), 4 * bofors$anti_air[1])
})

test_that("12.21: each unit of a formation in the hex can be named as the target", {
  game <- field() |>
    add_custom_unit("Division", "German", "C2004", category = "headquarters", stacking = 5) |>
    add_custom_unit("I Bn", "German", "C2004", foot(6, "German"), "infantry", 1) |>
    add_custom_unit("II Bn", "German", "C2004", foot(6, "German"), "infantry", 1) |>
    attach_unit("I Bn", "Division") |> attach_unit("II Bn", "Division")
  game <- add_custom_unit(game, "Guns", "Commonwealth", "C2003", strength_of("25-pounder Gun", 6), "artillery", 1)
  hit <- fire_barrage(on(game, "barrage"), "Guns", "II Bn", roll = 66)
  expect_match(tail(logged(hit, "12.6"), 1), "points on II Bn,")
  expect_equal(c(named(hit, "I Bn")$pinned, named(hit, "II Bn")$pinned), c(FALSE, TRUE))
})

test_that("12.41: one table gives the result against infantry, armor and guns, with the loss of trucks beside it", {
  for (target in c("infantry", "armor", "gun")) {
    light <- barrage(4, target, roll = 11, truck_roll = 11)
    heavy <- barrage(40, target, roll = 66, truck_roll = 66)
    expect_gt(heavy$toe_loss, light$toe_loss)
    expect_gt(heavy$truck_loss, light$truck_loss)
  }
})

test_that("13.21: a retreat before assault costs capability points, fuel and breakdown points like other movement", {
  game <- field(logistics = TRUE) |>
    add_custom_unit("Tanks", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 6), "tank", 1) |>
    add_custom_unit("Enemy", "German", "C2004", foot(6, "German"), "infantry", 1)
  game <- add_dump(game, "C2003", "commonwealth", ammunition = 100, fuel = 100)
  back <- retreat_before_assault(on(game, "retreat", "axis"), "Tanks", "C2002")
  expect_gt(named(back, "Tanks")$cp_spent, 0)
  expect_gt(named(back, "Tanks")$bp, 0)
  expect_lt(stock(back, "C2003", "commonwealth")$fuel, 100)
})

test_that("12.52: a barrage on a facility is refused and paid for like any other barrage", {
  game <- field() |>
    add_custom_unit("Guns", "Commonwealth", "C2003", strength_of("25-pounder Gun", 6), "artillery", 1) |>
    add_dump("C2004", "axis", fuel = 1000) |> add_dump("C2006", "axis", fuel = 1000)
  expect_equal(case_of(barrage_facility(on(game, "movement"), "Guns", "C2004", "dump", roll = 66)), "5.2")
  expect_equal(case_of(barrage_facility(on(game, "barrage"), "Guns", "C2006", "dump", roll = 66)), "12.31")
  fired <- barrage_facility(on(game, "barrage"), "Guns", "C2004", "dump", roll = 66)
  expect_lt(stock(fired, "C2004", "axis")$fuel, 1000)
  expect_equal(case_of(barrage_facility(fired, "Guns", "C2004", "dump", roll = 66)), "12.32")
})

test_that("15.11: a unit without a close assault rating may take part and adds nothing", {
  game <- field() |>
    add_custom_unit("Foot", "Commonwealth", "C2003", foot(9), "infantry", 1) |>
    add_custom_unit("Guns", "Commonwealth", "C2003", strength_of("18-pounder Gun", 4), "artillery", 1) |>
    add_custom_unit("Enemy", "German", "C2004", foot(6, "German"), "infantry", 1)
  raw <- function(who) {
    after <- close_assault(game, who, "C2004", attacker_roll = 33, defender_roll = 33, morale_rolls = c(33, 33), capture_rolls = c(1, 1))
    as.numeric(sub(".*: ([0-9]+) against.*", "\\1", grep("raw points", after$log$text, value = TRUE)[1]))
  }
  expect_equal(raw(c("Foot", "Guns")), raw("Foot"))
})

test_that("15.61: the difference of the adjusted morales shifts the assault by as many columns", {
  expect_equal(morale_shift(2, -1), 3)
  expect_equal(morale_shift(-1, 2), -3)
  shifted <- \(morale) sum(assault_differential(20, 20, morale = morale) |> dplyr::filter(step == "final differential") |> dplyr::pull(columns))
  expect_equal(shifted(3) - shifted(0), 3)
  expect_equal(shifted(-2) - shifted(0), -2)
})

test_that("6.25, 15.61: the cohesion of the attacker shifts the column of a close assault", {
  final <- function(cohesion) {
    game <- field() |>
      add_custom_unit("Foot", "Commonwealth", "C2003", foot(9), "infantry", 1) |>
      add_custom_unit("Enemy", "German", "C2004", foot(6, "German"), "infantry", 1) |>
      edit_unit("Foot", cohesion = cohesion)
    close_assault(game, "Foot", "C2004", attacker_roll = 33, defender_roll = 33, morale_rolls = c(44, 44), capture_rolls = c(1, 1))$log$text
  }
  column <- \(cohesion) as.numeric(sub(".*differential (-?[0-9]+).*", "\\1", grep("differential", final(cohesion), value = TRUE)[1]))
  expect_lt(column(-9), column(0))
})

test_that("16.31: patrol and patrolled unit are both checked for losses", {
  game <- field() |>
    add_custom_unit("Cars", "Commonwealth", "C2003", strength_of("Stuart M3", 6), "recce", 1) |>
    add_custom_unit("Enemy", "German", "C2004", foot(6, "German"), "infantry", 1)
  sent <- \(rolls) send_patrol(on(game, "patrol"), "Cars", "C2004", points = 2, rolls = rolls)
  expect_equal(toe_of(sent(c(6, 1, 1)), "Cars"), 5)
  expect_equal(toe_of(sent(c(6, 1, 1)), "Enemy"), 6)
  expect_equal(toe_of(sent(c(1, 1, 6)), "Cars"), 6)
  expect_equal(toe_of(sent(c(1, 1, 6)), "Enemy"), 5)
})

test_that("20.13, 61.45, 62.38: units that arrive in a scenario move in the same stage like all others", {
  for (name in c("The Race for Tobruk", "Operation Crusader")) for (side in c("axis", "commonwealth")) {
    game <- scenario_game(name, printed_map())
    due <- arrival_dates(name)
    ours <- if (side == "axis") due$nation != "Commonwealth" else due$nation == "Commonwealth"
    late <- due[ours & due$arrives_turn * 3 + due$arrives_stage > game$clock$turn * 3 + 3 & !due$unit_id %in% game$units$unit_id, ]
    if (name == "Operation Crusader" && nrow(late) == 0) next
    one <- late[order(late$arrives_turn, late$arrives_stage), ][1, ]
    game$options$strict <- FALSE
    game$clock$turn <- one$arrives_turn
    steps <- sequence_of_play(game$options$logistics, game$options$air)
    game$clock$stage <- one$arrives_stage
    game$clock$step <- which(steps$key == "arrival" & steps$stage %in% one$arrives_stage)[1]
    landed <- on(arrive(game), "movement", side)
    here <- unit_of(landed, one$unit_id)$hex
    if (side == "axis") {
      expect_equal(here, "Tripoli", info = name)
      moved <- unit_of(off_map_move(landed, one$unit_id, "Tripolitania"), one$unit_id)$hex
      expect_true(grepl("Tripolitania", moved), info = name)
    } else {
      ways <- legal_moves(landed, one$unit_id)
      to <- ways$hex[ways$hex != here][1]
      expect_equal(unit_of(move_unit(landed, one$unit_id, to), one$unit_id)$hex, to, info = name)
    }
  }
})

test_that("62.38: replacements and production are taken in Operation Crusader as in the campaign", {
  game <- scenario_game("Operation Crusader", printed_map(), logistics = TRUE)
  expect_true(all(purrr::map_lgl(c("axis", "commonwealth"), \(side) sandfront:::scenario_allows(game, "production", side))))
  planned <- plan_replacements(on(game, "arrival"), "German", "Infantry", 1)
  expect_equal(sum(planned$pool$points) - sum(game$pool$points), 1)
})

test_that("22.4: tanks of the enemy that are brought to a facility are repaired like one's own", {
  game <- worked(field(), "C2003", "major repair facility", 2) |> add_custom_unit("Foot", "Commonwealth", "C2003", foot())
  wreck <- \(nation, model) dplyr::mutate(tibble::tibble(hex = "C2003", nation = nation, holder = "commonwealth", model = model, status = "destroyed", toe = 2,
                                                       towed_stage = FALSE, towed_phase = FALSE))
  mended <- function(nation, model) {
    game$vehicles <- wreck(nation, model)
    after <- repair_vehicles(on(game, "maintenance"), "C2003", model, "destroyed", place = "major", side = "commonwealth", roll = c(1, 1))
    c(sum(after$vehicles$toe), sum(after$strength$toe[after$strength$model == model]))
  }
  expect_equal(mended("German", "Pz III H"), c(0, 2))
  expect_equal(mended("Commonwealth", "Matilda Mk.II"), c(0, 2))
})

test_that("24.41: fortifications have two levels, and the level a city lost is rebuilt", {
  expect_true(fortification_step_ok(1, "clear"))
  expect_false(fortification_step_ok(2, "clear"))
  expect_equal(max_fortification("clear"), 2)
  city <- field() |>
    add_custom_unit("RE", "Commonwealth", "C2001", category = "engineer", stacking = 1) |>
    add_custom_unit("Rifles", "Commonwealth", "C2001", foot())
  expect_equal(city$map$hexes$place[city$map$hexes$hex == "C2001"], "major city")
  expect_error(begin_construction(on(city, "construction"), "rebuild fortification", c("RE", "Rifles")), class = "rule_violation")
  city <- worked(city, "C2001", "fortification", 1)
  city$works$max_level <- 2
  back <- begin_construction(on(city, "construction"), "rebuild fortification", c("RE", "Rifles"))
  back$options$strict <- FALSE
  for (i in 1:3) back <- progress_construction(back)
  expect_equal(back$works$level[back$works$kind == "fortification"], 2)
})

test_that("24.6: no train runs on the line from Benghazi to Barce", {
  game <- game_new(printed_map(), strict = FALSE) |>
    add_custom_unit("Foot", "Commonwealth", "A4828", foot()) |>
    add_custom_unit("East", "Commonwealth", "E3613", foot())
  line <- game$map$routes[game$map$routes$type == "railroad", ]
  joined <- \(a, b) any(line$from == a & line$to == b | line$from == b & line$to == a)
  expect_true(joined("A4828", "A4829"))
  expect_equal(case_of(rail_move(on(game, "rail"), "Foot", c("A4828", "A4829"))), "8.76")
  open <- c(line$to[line$from == "E3613"], line$from[line$to == "E3613"])[1]
  expect_equal(named(rail_move(on(game, "rail"), "East", c("E3613", open)), "East")$hex, open)
})

test_that("27.33: a raider comes onto the map in the hex where it raids or is spotted", {
  game <- field() |>
    add_custom_unit("Cars", "Commonwealth", "C2003", strength_of("Stuart M3", 6), category = "recce") |>
    form_raiders("Cars", "LRDG") |>
    add_dump("C2004", "axis", fuel = 1000)
  raider <- named(game, "LRDG 1")$unit_id
  game <- sandfront:::set_mark(game, raider, "on map", 0, "game")
  shown <- \(game) sandfront:::get_mark(game, raider, "on map")
  raided <- raid_hex(game, "LRDG 1", "C2004", "dump", roll = 1)
  expect_equal(shown(raided), 1)
  expect_equal(named(raided, "LRDG 1")$hex, "C2004")
  guarded <- add_custom_unit(game, "Foot", "Italian", "C2004", foot(3, "Italian"))
  seen <- raid_hex(guarded, "LRDG 1", "C2004", "dump", roll = 1, guard_roll = 12, spot_roll = 6)
  expect_false(named(seen, "LRDG 1")$active)
  expect_equal(named(seen, "LRDG 1")$hex, "C2004")
  expect_equal(stock(seen, "C2004", "axis")$fuel, 1000)
})

test_that("28.21: prisoners without guards are free, and guards beside them hold them", {
  held <- field() |>
    add_custom_unit("Foot", "Italian", "C2004", foot(6, "Italian")) |>
    add_custom_unit("Rifles", "Commonwealth", "C2004", foot()) |>
    surrender_units("Foot", "commonwealth")
  guarded <- form_guards(held, "Rifles", 1)
  expect_equal(release_unguarded(guarded)$prisoners$side, guarded$prisoners$side)
  away <- edit_unit(guarded, "Guards 1", hex = "C2009")
  expect_match(release_unguarded(away)$prisoners$side, "escaped")
})

test_that("30.31: bombs, coastal guns and chariots each damage a ship", {
  game <- field(air = TRUE, turn = 50) |> add_ship("Ajax", "CA", 4, 8, hex = "Alexandria")
  left <- \(state) sum(state$ships$current[state$ships$ship == "Ajax"])
  sea <- field(air = TRUE, turn = 50) |> add_ship("Ajax", "CA", 4, 8, hex = "C2305") |>
    add_custom_unit("Battery", "Italian", "C2305", strength_of("105/28 Gun", 6, "Italian")) |>
    add_planes("He. 111", 12, "C2009", "German", "KG 26")
  expect_lt(left(fire_at_ships(sea, "Battery", "Ajax", roll = 66)), 4)
  bombed <- fly_mission(sea, "KG 26", "C2305", "bomb", aim = "fleet") |> drop_bombs("KG 26", "fleet", roll = 66)
  expect_lt(left(bombed), 4)
  charioted <- sandfront:::set_mark(game, "chariot raid", "planned", sandfront:::stage_index(game) - 7, "game") |>
    on("air missions", "axis") |> chariot_attack("Ajax", roll = 1, dice = c(1, 1, 1))
  expect_lt(left(charioted), 4)
})

test_that("32.2: supply units run down as they are used, and the fleet needs none", {
  game <- field() |> add_supply_unit("C2002", "commonwealth", ammunition = 40, fuel = 60, name = "S1") |>
    add_custom_unit("Guns", "Commonwealth", "C2003", strength_of("25-pounder Gun", 6), "artillery", 1)
  used <- spend_abstract_ammunition(game, "Guns", "barrage", phasing = TRUE)
  expect_lt(supply_units(used)$ammunition, 40)
  sea <- add_ship(game, "Ajax", "CA", 4, 8, hex = "Alexandria") |> sail("Ajax", "C2305", sea_hexes = 60)
  expect_equal(supply_units(sea)$fuel, 60)
})

test_that("32.31: a supply unit moves by land, rail, sea and air", {
  game <- game_new(printed_map(), strict = FALSE) |> add_supply_unit("E3613", "commonwealth", name = "S1", motorization = 30)
  expect_equal(supply_units(ship_supply_unit(game, "S1", "Alexandria", "Tobruk"))$hex, "C4807")
  line <- field() |> add_supply_unit("C2002", "commonwealth", name = "S1", motorization = 30)
  expect_equal(supply_units(rail_supply_units(on(line, "rail"), "S1", "C2008"))$hex, "C2008")
  expect_equal(supply_units(move_supply_unit(on(line, "truck convoy"), "S1", "C2003"))$hex, "C2003")
  staff <- add_custom_unit(line, "7 Armd Div", "Commonwealth", "C2006", category = "headquarters", stacking = 5)
  staff$units$headquarters[staff$units$name == "7 Armd Div"] <- TRUE
  staff$supplies$hex <- "C2001"
  expect_equal(supply_units(fly_supply_unit(staff, "S1", "C2006"))$hex, "C2006")
})

test_that("32.53: motorization points carry units on foot and guns", {
  expect_true(can_motorize(6, c(0, 6, 0), basic_cpa = 10))
  expect_true(can_motorize(6, c(0, 6, 0), basic_cpa = 0, guns = TRUE))
  expect_false(can_motorize(6, c(0, 5, 0), basic_cpa = 0, guns = TRUE))
  expect_false(can_motorize(6, c(0, 6, 0), basic_cpa = 25))
})

test_that("34.17: a mission burns the whole load of fuel, near or far", {
  left <- \(distance) sum(fly_mission(sky(), "33 Sqn", "C2003", "CAP-O", count = 4, distance = distance)$planes$fuelled)
  expect_equal(left(1), left(40))
  expect_equal(left(1), sum(sky()$planes$fuelled) - 4)
})

test_that("34.22: every fighter and fighter-bomber patrols, and strafing follows the chart of planes", {
  kinds <- purrr::map_chr(unique(aircraft$plane), plane_kind)
  fighters <- unique(aircraft$plane)[kinds %in% c("fighter", "fighter-bomber")]
  patrols <- purrr::map_lgl(fighters, \(plane) mission_capable(plane, "CAP-O"))
  expect_true(all(patrols))
  expect_true(mission_capable("Hurricane Mk. I", "strafe"))
  rated <- purrr::map_lgl(fighters, \(plane) !is.na(plane_spec(plane, 1)$strafe))
  expect_equal(purrr::map_lgl(fighters, \(plane) mission_capable(plane, "strafe")), rated)
})

test_that("35.0: a ground support unit has no combat strength, has the allowance printed on its counter and serves one class of plane", {
  game <- sky() |> add_sgsu("33 Sqn", "C2002")
  crew <- game$units[game$units$category == "sgsu", ]
  expect_equal(nrow(game$strength[game$strength$unit_id == crew$unit_id, ]), 0)
  expect_equal(unit_cpa(game, crew$unit_id), 25)
  expect_true(squadron_takes("Commonwealth", "Commonwealth", "fighter", "Hurricane Mk. I"))
  expect_false(squadron_takes("Commonwealth", "Commonwealth", "fighter", "Wellington Mk. I"))
})

test_that("35.25: planes change squadron on the ground in the reorganization segment, and elsewhere by a transfer", {
  game <- field(air = TRUE) |>
    add_planes("Hurricane Mk. I", 6, "C2002", squadron = "33 Sqn") |>
    add_planes("Hurricane Mk. I", 4, "C2002", squadron = "80 Sqn") |>
    add_planes("Hurricane Mk. I", 4, "C2009", squadron = "73 Sqn")
  moved <- reassign_planes(on(game, "reorganization"), "33 Sqn", "80 Sqn", 2)
  expect_equal(sum(moved$planes$count[moved$planes$squadron == "80 Sqn"]), 6)
  expect_error(reassign_planes(on(game, "air missions"), "33 Sqn", "80 Sqn", 2), class = "rule_violation")
  expect_equal(case_of(reassign_planes(on(game, "reorganization"), "33 Sqn", "73 Sqn", 2)), "35.22")
})

test_that("38.3: a plane that is not refitted flies a transfer and nothing else", {
  game <- worked(sky(), "C2003", "landing strip")
  game$planes$refitted <- 0
  expect_error(fly_mission(game, "33 Sqn", "C2003", "CAP-O", count = 4), class = "rule_violation")
  expect_no_error(fly_mission(game, "33 Sqn", "C2003", "transfer", count = 4))
})

test_that("38.33: a ground support unit refits another squadron's planes with one added to the die", {
  game <- field(air = TRUE, logistics = FALSE) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn", refitted = 0, fuelled = 0) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "80 Sqn", refitted = 0, fuelled = 0)
  own <- add_sgsu(game, "33 Sqn", "C2002")
  other <- add_sgsu(game, "80 Sqn", "C2002")
  fit <- \(state, roll) state |> ready_planes("33 Sqn", roll = roll) |> purrr::pluck("planes") |> dplyr::filter(squadron == "33 Sqn") |> dplyr::pull(refitted) |> sum()
  for (roll in 1:5) expect_equal(fit(other, roll), fit(own, roll + 1))
  expect_false(all(purrr::map_dbl(1:5, \(roll) fit(own, roll)) == purrr::map_dbl(1:5, \(roll) fit(other, roll))))
})

test_that("40.73: flak is suppressed after the air battle and before the flak fires", {
  steps <- unique(sequence_of_play(TRUE, TRUE)$key)
  expect_lt(match("air combat", steps), match("flak", steps))
  game <- field(air = TRUE) |>
    add_custom_unit("Light", "German", "C2005", strength_of("Light (20mm and 37mm Flak)", 4, "German")) |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    add_planes("Blenheim Mk. IV", 12, "C2002", squadron = "55 Sqn") |>
    fly_mission("55 Sqn", "C2005", "bomb")
  shots <- \(game) as.numeric(sub(" flak points.*", "", logged(fire_flak(game, "C2005", "axis", rolls = c(66, 66)), "46.3")[1]))
  expect_lt(shots(fly_mission(game, "33 Sqn", "C2005", "flak suppression", count = 5)), shots(game))
})

test_that("41.15: a bomber does not open an air battle but fires back when it is attacked", {
  expect_false(may_start_air_combat("Blenheim Mk. IV", mission = "bomb"))
  expect_true(may_start_air_combat("Hurricane Mk. I", mission = "CAP-O"))
  spec <- plane_spec("Blenheim Mk. IV", 1)
  bomber <- tibble::tibble(tacair = spec$tacair, pilot = 0, maneuver = spec$maneuver, fighter = FALSE, armed = TRUE, bonus = 0, dive = FALSE)
  hunter <- tibble::tibble(tacair = 4, pilot = 0, maneuver = 30, fighter = TRUE, armed = TRUE)
  fired <- \(armed) air_battle(hunter, dplyr::mutate(bomber, armed = .env$armed), 1, screened = TRUE, rolls = rep(11, 3))$shot_down[1]
  expect_true(fired(TRUE))
  expect_false(fired(FALSE))
})

test_that("41.83: the port of Tripoli is bombed with the results of any other port", {
  bombed <- function(port) {
    game <- game_new(printed_map(), strict = FALSE, air = TRUE, turn = 30) |> add_planes("Wellington Mk. I", 12, "C2002", squadron = "37 Sqn")
    hex <- sandfront:::port_hexes(port)[1]
    before <- sandfront:::port_level(game, port)
    after <- fly_mission(game, "37 Sqn", if (port == "Tripoli") "Tripoli" else hex, "bomb", aim = "port", distance = 40, night = TRUE, configuration = 2) |>
      drop_bombs("37 Sqn", "port", roll = 66)
    before - sandfront:::port_level(after, port)
  }
  expect_gt(bombed("Tripoli"), 0)
  expect_equal(bombed("Tripoli"), bombed("Benghazi"))
})

test_that("42.56: planes are put on a lane before it is searched, as many as the player likes", {
  game <- field(air = TRUE, turn = 40) |>
    add_planes("167 Maryland", 6, "Luqa", squadron = "69 Sqn") |>
    add_planes("167 Maryland", 6, "Luqa", squadron = "70 Sqn")
  expect_error(fly_mission(on(game, "air combat"), "69 Sqn", "lane 2", "convoy reconnaissance", distance = 1), class = "rule_violation")
  over <- on(game, "air planning") |>
    designate_strategic(c("69 Sqn", "70 Sqn")) |>
    fly_mission("69 Sqn", "lane 2", "convoy reconnaissance", distance = 1) |>
    fly_mission("70 Sqn", "lane 2", "convoy reconnaissance", distance = 1)
  expect_equal(sum(over$planes$count[over$planes$mission %in% "convoy reconnaissance"]), 12)
})

test_that("43.21: bombers in the Mediterranean boxes refit without a ground support unit and without supplies", {
  game <- field(air = TRUE, logistics = TRUE, turn = 30) |>
    add_dump("C2009", "axis", fuel = 100, stores = 100, ammunition = 100) |>
    add_planes("He. 111", 10, "Sicily", "German", "KG 26", refitted = 0, fuelled = 0)
  game$planes$armed <- 0
  ready <- ready_planes(on(game, "air maintenance", "axis"), "KG 26", roll = 6)
  expect_gt(ready$planes$refitted, 0)
  expect_equal(ready$planes$fuelled, 10)
  expect_equal(ready$planes$armed, 10)
  expect_equal(stock(ready, "C2009", "axis"), stock(game, "C2009", "axis"))
})

test_that("43.25: bombers from Sicily meet African fighters over their target, those from Crete do not", {
  expect_true(escort_ok("Italy", "Africa"))
  expect_false(escort_ok("Crete", "Africa"))
  game <- field(air = TRUE, turn = 30) |> add_planes("He. 111", 10, "Sicily", "German", "KG 26") |> add_planes("He. 111", 10, "Crete", "German", "KG 27")
  set <- on(game, "air planning", "axis") |> designate_strategic(c("KG 26", "KG 27"))
  expect_equal(case_of(fly_mission(set, "KG 27", "Luqa", "bomb", distance = 10)), "44.21")
  raid <- malta_raid(on(set, "malta raid", "axis"), 3, roll = 7)
  expect_equal(sum(fly_mission(raid, "KG 26", "Luqa", "bomb", distance = 10)$planes$mission %in% "bomb"), 1)
})

test_that("45.15, 45.31: a patrol must attack planes without escort, and need not attack screened ones", {
  raid <- field(air = TRUE) |>
    add_planes("Ju. 87B", 9, "C2009", "German", "StG") |>
    add_planes("Hurricane Mk. I", 12, "C2002", squadron = "33 Sqn") |>
    fly_mission("StG", "C2005", "bomb") |>
    fly_mission("33 Sqn", "C2005", "CAP-O")
  alone <- sandfront:::meet_patrols(raid)
  expect_match(paste(logged(alone, "45.5"), collapse = " "), "33 Sqn.*StG")
  escorted <- add_planes(raid, "Bf. 109E", 3, "C2009", "German", "JG 27") |> fly_mission("JG 27", "C2005", "CAP-D")
  expect_equal(case_of(fight_planes(escorted, "33 Sqn", "StG", rolls = rep(66, 60))), "45.18")
  fought <- sandfront:::meet_patrols(escorted)
  expect_match(paste(logged(fought, "45.5"), collapse = " "), "JG 27")
  expect_no_match(paste(logged(fought, "45.5"), collapse = " "), "StG")
})

test_that("54.46: the Axis moves troops and supplies by rail under the limits of the Commonwealth", {
  line <- function(side) {
    game <- field(logistics = TRUE) |> add_dump("C2002", side, fuel = 30000) |> add_dump("C2008", side) |>
      add_custom_unit("Foot", if (side == "axis") "German" else "Commonwealth", "C2002", strength_of(if (side == "axis") "Pz III H" else "Matilda Mk.II", 4)) |>
      move_unit("Foot", sprintf("C20%02d", 2:8)) |>
      edit_unit("Foot", hex = "C2002", cp_spent = 0)
    sandfront:::set_mark(game, "axis", "rolling stock", 3, "game") |> sandfront:::set_mark("axis", "rail hexes", 7, "game")
  }
  sent <- \(side, fuel) rail_supplies(on(line(side), if (side == "axis") sandfront:::axis_rail_steps()[1] else "rail", side), "C2002", "C2008", "fuel", fuel, side = side)
  expect_equal(stock(sent("axis", 100), "C2008", "axis")$fuel, stock(sent("commonwealth", 100), "C2008", "commonwealth")$fuel)
  expect_error(sent("axis", 29000), class = "rule_violation", regexp = "54.43")
  expect_error(sent("commonwealth", 29000), class = "rule_violation", regexp = "54.32")
  ride <- \(side) rail_move(on(line(side), if (side == "axis") sandfront:::axis_rail_steps()[1] else "rail", side), "Foot", sprintf("C20%02d", 2:8))
  for (side in c("axis", "commonwealth")) expect_equal(named(ride(side), "Foot")$hex, "C2008")
})

test_that("55.16: the capacity of a port is one figure for the whole game-turn", {
  game <- field(logistics = TRUE, turn = 40)
  whole <- sandfront:::port_tons(game, "Benghazi", 40)
  booked <- plan_convoy(on(game, "convoy schedule", "axis"), 3, stores = 3 * whole - 100, limit = Inf)
  expect_no_error(plan_convoy(booked, 4, stores = 100))
  expect_error(plan_convoy(booked, 4, stores = 101), class = "rule_violation")
})

test_that("56.13, 56.26: bombers over the lane of a located convoy take a share of its cargo", {
  game <- field(air = TRUE, logistics = TRUE, turn = 40) |> plan_convoy(2, stores = 1000)
  game$clock$turn <- 41
  game$convoys$spotted <- TRUE
  game <- add_planes(game, "Wellington Mk. I", 12, "Luqa", squadron = "37 Sqn") |> on("air planning") |> designate_strategic("37 Sqn") |> on("convoy resolution") |>
    fly_mission("37 Sqn", "lane 2", "bomb", distance = 1)
  hit <- bomb_convoy(game, "37 Sqn", 2, roll = 66)
  expect_gt(hit$convoys$lost_percent, 0)
  hidden <- game
  hidden$convoys$spotted <- FALSE
  expect_equal(case_of(bomb_convoy(hidden, "37 Sqn", 2, roll = 66)), "41.64")
})

test_that("59.33, 59.35: set-up planes go to any owned air facility, in one class to a squadron", {
  game <- scenario_game("Operation Crusader", printed_map(), logistics = TRUE, air = TRUE)
  rows <- setup_planes(game) |> dplyr::filter(left > 0, side == "commonwealth")
  kinds <- purrr::map_chr(rows$plane, plane_kind)
  fields <- game$works$hex[game$works$kind == "airfield" & game$works$side == "commonwealth"]
  put <- \(state, row, hex) place_setup_planes(state, "commonwealth", rows$plane[row], hex, 1, "First")
  fighter <- which(kinds %in% c("fighter", "fighter-bomber"))[1]
  bomber <- which(kinds == "bomber")[1]
  for (hex in fields[1:2]) expect_equal(put(game, fighter, hex)$planes$base[nrow(game$planes) + 1], hex)
  expect_error(put(put(game, fighter, fields[1]), bomber, fields[1]), class = "rule_violation")
  enemy <- game$works$hex[game$works$kind == "airfield" & game$works$side == "axis"][1]
  expect_error(put(game, fighter, enemy), class = "rule_violation")
})

test_that("59.64: a unit that starts attached is detached in play", {
  game <- setup_player(sandfront:::place_free_setup(scenario_game("Operation Crusader", printed_map()))$state)$state
  child <- game$units[!is.na(game$units$attached_to) & game$units$active & on_the_map(game$units$hex), ][1, ]
  loose <- detach_unit(on(game, "organization", child$side), child$unit_id)
  expect_true(is.na(unit_of(loose, child$unit_id)$attached_to))
})

test_that("63.75: works stand around Tobruk, and the Axis has three for the hexes beside Bardia", {
  game <- scenario_game("The Last Chance", printed_map())
  beside <- \(place) game$map$hexes$hex[hex_distance(game$map$hexes$hex, place) == 1]
  forts <- game$works[game$works$kind == "fortification" & game$works$level == 1, ]
  expect_setequal(forts$hex[forts$side == "axis" & forts$hex %in% beside("C4807")], c("C4907", "C4806", "C4707", "C4708"))
  pool <- game$setup_pools[game$setup_pools$kind == "fortification" & game$setup_pools$side == "axis", ]
  expect_equal(sum(pool$real), 3)
  expect_error(place_setup_work(game, "axis", "fortifications", "C4807"), class = "rule_violation")
  bardia <- c("C4220", "C4221", "C4320", "C4420")
  for (hex in bardia[1:3]) game <- place_setup_work(game, "axis", "fortifications", hex)
  expect_equal(sum(game$works$hex %in% bardia[1:3] & game$works$kind == "fortification" & game$works$level == 1), 3)
  expect_error(place_setup_work(game, "axis", "fortifications", bardia[4]), class = "rule_violation")
})

test_that("64.4: a campaign takes the initiative of the scenario it starts from, and dice after that", {
  expect_equal(scenario_initiative(scenario_game("Full campaign", printed_map())), "axis")
  expect_equal(scenario_initiative(scenario_game("Short campaign", printed_map())), "axis")
  later <- scenario_game("Short campaign", printed_map())
  later$clock$turn <- 28
  expect_true(is.na(scenario_initiative(later)))
})

test_that("64.6: a campaign without the logistics and air games is set up with supply units", {
  game <- setup_player(sandfront:::place_free_setup(scenario_game("Short campaign", printed_map()))$state)$state
  expect_gt(nrow(supply_units(game)), 0)
  expect_false(game$options$logistics)
  expect_equal(nrow(game$planes), 0)
})

test_that("20.24: Commonwealth points are planned by type, up to what the chart gives of each", {
  game <- field(logistics = TRUE, turn = 39) |> on("arrival")
  limits <- replacement_limits("Commonwealth", 40)
  guns <- limits[limits$item == "25-pounder", ]
  plan <- \(item, points) plan_replacements(game, "Commonwealth", item, points)
  expect_equal(sum(plan("25-pounder", guns$max)$pool$points), guns$max)
  expect_equal(case_of(plan("25-pounder", guns$max + 1)), "20.61")
  expect_equal(case_of(plan("Tiger I", 1)), "20.66")
})
