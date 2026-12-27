# Round 2, combat lane: links between the combat actions and the helpers of other files.

v2c_gear <- function(model, class, toe, ...) {
  row <- strength_of("Matilda Mk.II", toe)
  row[1, 4:17] <- NA
  row$model <- model
  row$class <- class
  extra <- list(...)
  for (n in names(extra)) row[[n]] <- extra[[n]]
  row
}
v2c_foot <- function(toe = 6, attack = 2, defense = 2) v2c_gear("infantry", "infantry", toe, close_assault_attack = attack, close_assault_defense = defense)
v2c_mortars <- function(toe = 6) v2c_gear("mortar", "artillery", toe, barrage = 8, vulnerability = 6)
v2c_guns <- function(toe = 6) v2c_gear("gun", "artillery", toe, barrage = 8, vulnerability = 6, close_assault_attack = 1, close_assault_defense = 1)
v2c_unit <- function(game, name) game$units[game$units$name == name, ]
v2c_toe <- function(game, name) sum(game$strength$toe[game$strength$unit_id == v2c_unit(game, name)$unit_id])
v2c_case <- function(code) {
  tryCatch({
    code
    NA_character_
  }, rule_violation = function(condition) condition$case)
}
v2c_step <- function(game, key = "assault", side = "commonwealth", nth = 1) {
  game$clock$player_a <- side
  steps <- sequence_of_play(game$options$logistics, game$options$air)
  game$clock$step <- which(steps$key == key & (steps$player %in% "A" | is.na(steps$player)))[nth]
  game
}
v2c_melee <- function() {
  game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Riflemen", "Commonwealth", "C2003", v2c_foot(8)) |>
    add_custom_unit("Sappers", "Commonwealth", "C2003", v2c_foot(6)) |>
    add_custom_unit("Fanti", "Italian", "C2004", v2c_foot(6)) |>
    v2c_step("assault", "commonwealth")
}
v2c_push <- function(game, attackers = c("Riflemen", "Sappers"), ...) {
  close_assault(game, attackers, "C2004", attacker_roll = 34, defender_roll = 42, morale_rolls = c(33, 33), ...)
}

# V512, R2-L-08 -----------------------------------------------------------

test_that("15.93 (V512, R2-L-08): after a probe neither side is in contact and breaking off costs nothing", {
  game <- game_new(example_map(), strict = TRUE) |>
    add_custom_unit("Panzer", "German", "C2005", strength_of("Pz III H", 9), stacking = 2) |>
    add_custom_unit("Rifles", "Commonwealth", "C2004", strength_of("m", 8, "Commonwealth"), stacking = 3) |>
    v2c_step("assault", "axis")
  probed <- close_assault(game, "Panzer", "C2004", toe = 1, attacker_roll = 34, defender_roll = 42, morale_rolls = c(33, 33),
                          retreat_path = character())
  expect_match(tail(game_log(probed)$text[game_log(probed)$case == "15.79"], 1), "^probe of C2004")
  ids <- c(v2c_unit(probed, "Panzer")$unit_id, v2c_unit(probed, "Rifles")$unit_id)
  expect_equal(sandfront:::get_mark(probed, ids, "no contact"), c(1, 1))
  later <- v2c_step(probed, "movement", "axis", 2) |> edit_unit("Panzer", cp_spent = 0, near_enemy = TRUE)
  moved <- move_unit(later, "Panzer", "C2006")
  expect_equal(v2c_unit(moved, "Panzer")$cp_spent, 0.5)
  expect_equal(sandfront:::get_mark(moved, ids, "no contact"), c(0, 1))
})

test_that("15.93 (V512): a full close assault leaves the units in contact", {
  game <- v2c_push(v2c_melee(), retreat_path = character())
  expect_false("no contact" %in% game$marks$mark)
  probed <- close_assault(v2c_melee(), "Riflemen", "C2004", toe = 1, attacker_roll = 34, defender_roll = 42, morale_rolls = c(33, 33),
                          retreat_path = character())
  expect_true("no contact" %in% probed$marks$mark)
  probed$done <- character()
  again <- v2c_push(probed, retreat_path = character())
  expect_false("no contact" %in% again$marks$mark)
})

# R2-L-17 -----------------------------------------------------------------

test_that("52.51, 52.52, 52.6, 51.23 (R2-L-17): the close assault takes what a short unit may do from supply_limits()", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Riflemen", "Commonwealth", "C1903", v2c_foot(8)) |>
    add_custom_unit("Fanti", "Italian", "C1904", v2c_foot(6)) |>
    add_dump("C1903", "commonwealth", ammunition = 100, water = 100) |>
    add_dump("C1904", "axis", ammunition = 100, water = 100) |>
    v2c_step("assault", "commonwealth")
  fight <- function(game) close_assault(game, "Riflemen", "C1904", attacker_roll = 34, defender_roll = 42, morale_rolls = c(33, 33), retreat_path = character())
  expect_match(tail(game_log(fight(game))$text, 4)[1], "16 against 12 raw points")
  thirsty <- tryCatch(fight(edit_unit(game, "Riflemen", no_water = 1)), rule_violation = function(e) e)
  expect_equal(thirsty$case, supply_limits(edit_unit(game, "Riflemen", no_water = 1), "Riflemen")$case)
  expect_match(conditionMessage(thirsty), "lacks water")
  dry <- fight(edit_unit(game, "Fanti", no_water = 1))
  expect_match(game_log(dry)$text[game_log(dry)$case == "15.79"], "16 against 6 raw points")
  expect_match(game_log(dry)$text[game_log(dry)$case %in% c("52.51", "52.52")], "Fanti lacks water and defends with 0.5")
  short <- function(unit, assault, factor, case) {
    function(state, unit_asked) {
      me <- state$units$name[match(sandfront:::find_unit(state, unit_asked), state$units$unit_id)]
      hit <- me == unit
      tibble::tibble(lacks = if (hit) "rations" else NA_character_, case = if (hit) case else NA_character_, may_move = TRUE,
                     may_assault = !hit || assault, may_exceed_cpa = TRUE, may_enter_zoc = TRUE, defence_multiplier = if (hit) factor else 1)
    }
  }
  local({
    testthat::local_mocked_bindings(supply_limits = short("Riflemen", FALSE, 1, "51.23"), .package = "sandfront")
    expect_equal(v2c_case(fight(game)), "51.23")
  })
  local({
    testthat::local_mocked_bindings(supply_limits = short("Fanti", TRUE, 0.5, "52.6"), .package = "sandfront")
    halved <- fight(game)
    expect_match(game_log(halved)$text[game_log(halved)$case == "15.79"], "16 against 6 raw points")
    expect_true("52.6" %in% game_log(halved)$case)
  })
})

# V153 --------------------------------------------------------------------

test_that("52.6, 15.29 (V153): a battalion without pasta that combat takes to -10 or worse is disorganized as at -26", {
  game <- game_new(example_map(), logistics = TRUE, strict = TRUE) |>
    add_custom_unit("II Bn", "Italian", "C1903", strength_of("m", 6, "Italian")) |>
    add_custom_unit("Foe", "Commonwealth", "C1904", strength_of("m", 8, "Commonwealth"), stacking = 2) |>
    add_dump("C1903", "axis", fuel = 100, stores = 100, ammunition = 100) |>
    add_dump("C1904", "commonwealth", fuel = 100, stores = 100, ammunition = 100, water = 100)
  game$clock$initiative <- "commonwealth"
  game$clock$player_a <- "commonwealth"
  game <- advance_to(game, "assault", side = "commonwealth")
  hungry <- v2c_unit(game, "II Bn")$unit_id
  expect_equal(sandfront:::get_mark(game, hungry, "no pasta"), 1)
  game <- edit_unit(game, "II Bn", cohesion = -8)
  beaten <- close_assault(game, "Foe", "C1903", defender_toe = 0)
  expect_equal(v2c_unit(beaten, "II Bn")$cohesion, -26)
  expect_equal(sandfront:::get_mark(beaten, hungry, "cohesion before pasta"), -11)
  expect_match(tail(game_log(beaten)$text[game_log(beaten)$case == "52.6"], 1), "disorganized as at -26")
  fed <- close_assault(sandfront:::set_mark(game, hungry, "no pasta", 0, "turn"), "Foe", "C1903", defender_toe = 0)
  expect_equal(v2c_unit(fed, "II Bn")$cohesion, -11)
})

test_that("52.6, 15.87 (V153): heavy losses in a close assault count for the pasta rule too", {
  game <- game_new(example_map(), logistics = TRUE, strict = FALSE) |>
    add_custom_unit("Riflemen", "Commonwealth", "C1903", v2c_foot(8, attack = 6)) |>
    add_custom_unit("Fanti", "Italian", "C1904", v2c_foot(6)) |>
    edit_unit("Fanti", cohesion = -8) |>
    add_dump("C1903", "commonwealth", ammunition = 100, water = 100) |>
    add_dump("C1904", "axis", ammunition = 100, water = 100) |>
    v2c_step("assault", "commonwealth")
  game <- sandfront:::set_mark(game, v2c_unit(game, "Fanti")$unit_id, "no pasta", 1, "turn")
  fought <- close_assault(game, "Riflemen", "C1904", attacker_roll = 66, defender_roll = 11, morale_rolls = c(11, 11), retreat_path = character())
  skip_if_not(any(game_log(fought)$case == "15.87" & stringr::str_detect(game_log(fought)$text, "Fanti")) && v2c_unit(fought, "Fanti")$active)
  expect_equal(v2c_unit(fought, "Fanti")$cohesion, -26)
})

# V164, R2-L-18 -----------------------------------------------------------

test_that("52.42, 11.2 (V164, R2-L-18): vehicles that spend capability points only in combat take their water", {
  game <- game_new(example_map(), logistics = TRUE, strict = TRUE) |>
    add_custom_unit("Tanks", "Commonwealth", "C1903", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Idle", "Commonwealth", "C2001", strength_of("Matilda Mk.II", 4)) |>
    add_custom_unit("Fanti", "Italian", "C1904", strength_of("m", 6, "Italian"), stacking = 3) |>
    add_dump("C1903", "commonwealth", water = 20, fuel = 100, ammunition = 100, stores = 100) |>
    add_dump("C2001", "commonwealth", water = 20, fuel = 100, ammunition = 100, stores = 100) |>
    add_dump("C1904", "axis", water = 20, fuel = 100, ammunition = 100, stores = 100)
  game$clock$initiative <- "commonwealth"
  game$clock$player_a <- "commonwealth"
  # The weather is rolled on the way: hot weather doubles the water of vehicles (52.42 gives 8, not 4), so the roll is fixed at normal.
  steps <- sequence_of_play(logistics = TRUE)
  repeat {
    coming <- steps$key[game$clock$step %% nrow(steps) + 1]
    game <- advance(game, rolls = if (coming == "weather") c(33, 1))
    if (current_step(game)$key == "assault" && current_step(game)$side %in% "commonwealth") break
  }
  expect_equal(game$weather$kind, "normal")
  water <- function(state, hex = "C1903") stock(state, hex, "commonwealth")$water
  before <- water(game)
  expect_equal(sandfront:::get_mark(game, v2c_unit(game, "Tanks")$unit_id, "water due"), 4)
  fought <- close_assault(game, "Tanks", "C1904", attacker_roll = 34, defender_roll = 42, morale_rolls = c(33, 33), retreat_path = character())
  expect_equal(water(fought), before)
  paid <- advance(fought)
  expect_gt(v2c_unit(paid, "Tanks")$cp_spent, 0)
  expect_equal(water(paid), before - 4)
  expect_match(tail(game_log(paid)$text[game_log(paid)$case == "52.42"], 1), "Tanks uses capability points and takes 4 water")
  expect_equal(v2c_unit(paid, "Idle")$cp_spent, 0)
  expect_equal(water(paid, "C2001"), water(game, "C2001"))
})

# V200, R2-L-09 -----------------------------------------------------------

test_that("9.35 (V200, R2-L-09): a forced retreat along a named path does not end in a hex without room", {
  game <- v2c_melee() |>
    add_custom_unit("Full1", "Italian", "C2005", v2c_foot(6), stacking = 3) |>
    add_custom_unit("Full2", "Italian", "C2005", v2c_foot(6), stacking = 3) |>
    edit_unit("Fanti", stacking = 2)
  stood <- close_assault(game, "Riflemen", "C2004", defender_toe = 0, retreat_path = "C2005")
  expect_equal(v2c_unit(stood, "Fanti")$hex, "C2004")
  expect_equal(nrow(overstacked(stood)), 0)
  expect_true("9.35" %in% game_log(stood)$case)
  expect_match(game_log(stood)$text[game_log(stood)$case == "15.82"], "stand", all = FALSE)
  around <- close_assault(game, "Riflemen", "C2004", defender_toe = 0, retreat_path = c("C2104", "C2105", "C2005"))
  expect_equal(v2c_unit(around, "Fanti")$hex, "C2105")
  expect_equal(nrow(overstacked(around)), 0)
  free <- close_assault(edit_unit(game, "Full2", hex = "C2010"), "Riflemen", "C2004", defender_toe = 0, retreat_path = "C2005")
  expect_equal(v2c_unit(free, "Fanti")$hex, "C2005")
  expect_false("9.35" %in% game_log(free)$case)
})

test_that("9.35, 15.82 (V200): a hex of the named path that is full counts as a hex short", {
  game <- v2c_melee() |>
    add_custom_unit("Full1", "Italian", "C2005", v2c_foot(6), stacking = 3) |>
    add_custom_unit("Full2", "Italian", "C2005", v2c_foot(6), stacking = 3) |>
    edit_unit("Fanti", stacking = 2)
  # no breakdown check after the retreat (21.24): only the assault costs strength here
  game$strength$bar <- NA_real_
  open <- v2c_push(game, retreat_path = "C2104")
  skip_if_not(v2c_unit(open, "Fanti")$hex == "C2104")
  blocked <- v2c_push(game, retreat_path = "C2005")
  standing <- v2c_push(game, retreat_path = character())
  expect_equal(v2c_unit(blocked, "Fanti")$hex, "C2004")
  expect_equal(v2c_toe(blocked, "Fanti"), v2c_toe(standing, "Fanti"))
  expect_lt(v2c_toe(blocked, "Fanti"), v2c_toe(open, "Fanti"))
})

# R2-A-09 -----------------------------------------------------------------

test_that("12.23, 12.24 (R2-A-09): a barrage is fired at the label that barrage_targets() gives", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Guns", "Commonwealth", "C2003", v2c_guns()) |>
    add_custom_unit("Carri", "Italian", "C2004", strength_of("M 13/40", 6, "Italian")) |>
    add_custom_unit("Fanti", "Italian", "C2004", v2c_foot(6)) |>
    add_custom_unit("Bersaglieri", "Italian", "C2004", v2c_foot(6)) |>
    v2c_step("barrage", "commonwealth")
  listed <- barrage_targets(game, "C2004")
  expect_true(all(is.na(listed$unit_id)))
  expect_equal(listed$target[3], "infantry 2")
  blind <- fire_barrage(game, "Guns", "infantry 2", roll = 65)
  named <- fire_barrage(game, "Guns", "Bersaglieri", roll = 65)
  expect_equal(blind$units$pinned, named$units$pinned)
  expect_equal(blind$marks, named$marks)
  expect_match(tail(game_log(blind)$text, 1), "points on infantry 2 in C2004")
  expect_false(any(stringr::str_detect(game_log(blind)$text, "Bersaglieri")))
  expect_equal(v2c_case(fire_barrage(blind, "Guns", "infantry 2", roll = 65)), "12.32")
  expect_equal(v2c_case(fire_barrage(game, "Guns", "infantry 3", roll = 65)), "12.24")
  both <- add_custom_unit(game, "Arditi", "Italian", "C2103", v2c_foot(6))
  expect_true(hexes_adjacent("C2003", "C2103"))
  expect_equal(v2c_case(fire_barrage(both, "Guns", "infantry 1", roll = 65)), "12.24")
  there <- fire_barrage(both, "Guns", "infantry 1", roll = 65, target_hex = "C2103")
  expect_match(tail(game_log(there)$text, 1), "infantry 1 in C2103")
})

# R2-A-10 -----------------------------------------------------------------

v2c_division <- function() {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Div HQ", "Commonwealth", "C2003", category = "headquarters", stacking = 1) |>
    add_custom_unit("Bn A", "Commonwealth", "C2003", v2c_foot(8)) |>
    add_custom_unit("Bn B", "Commonwealth", "C2003", v2c_foot(8)) |>
    add_custom_unit("Mortars", "Commonwealth", "C2003", v2c_mortars()) |>
    add_custom_unit("Fanti", "Italian", "C2004", v2c_foot(6)) |>
    v2c_step("assault", "commonwealth")
  hq <- v2c_unit(game, "Div HQ")$unit_id
  edit_unit(game, "Bn A", attached_to = hq) |> edit_unit("Bn B", attached_to = hq) |> edit_unit("Mortars", attached_to = hq)
}

test_that("15.22 (R2-A-10, V525): a headquarters named as attacker assaults with the units attached to it", {
  game <- v2c_division()
  expect_true(v2c_unit(game, "Div HQ")$headquarters)
  fought <- v2c_push(game, "Div HQ", retreat_path = character())
  expect_match(game_log(fought)$text[game_log(fought)$case == "15.79"], "assault on C2004: 32 against 12 raw points")
  expect_equal(v2c_unit(fought, "Bn A")$assaults, 1)
  expect_equal(v2c_unit(fought, "Bn B")$assaults, 1)
  typed <- v2c_push(game, c("Div HQ", "Bn A", "Bn B", "Mortars"), retreat_path = character())
  expect_equal(fought$strength$toe, typed$strength$toe)
})

test_that("12.44 (R2-A-10): pinned units are left out of the assault with a line in the log; the others assault", {
  game <- v2c_division() |> edit_unit("Bn B", pinned = TRUE)
  for (attackers in list("Div HQ", c("Div HQ", "Bn A", "Bn B", "Mortars"))) {
    fought <- v2c_push(game, attackers, retreat_path = character())
    expect_match(game_log(fought)$text[game_log(fought)$case == "12.44"], "Bn B pinned and left out")
    expect_match(game_log(fought)$text[game_log(fought)$case == "15.79"], "assault on C2004: 16 against 12 raw points")
    expect_equal(v2c_unit(fought, "Bn B")$assaults, 0)
  }
  expect_equal(v2c_case(v2c_push(game, "Bn B")), "12.44")
  expect_equal(v2c_case(v2c_push(edit_unit(game, "Bn A", pinned = TRUE), "Div HQ")), "15.29")
})

test_that("15.29 (R2-A-10): units with nothing to commit are refused; a commitment of 0 is the attacker's choice", {
  game <- v2c_division()
  expect_equal(v2c_case(v2c_push(game, "Mortars")), "15.29")
  alone <- edit_unit(game, "Bn A", attached_to = NA_integer_) |> edit_unit("Bn B", attached_to = NA_integer_) |>
    edit_unit("Mortars", attached_to = NA_integer_)
  expect_equal(v2c_case(v2c_push(alone, "Div HQ")), "3.33")
  chosen <- v2c_push(game, "Bn A", toe = 0)
  expect_equal(tail(game_log(chosen)$case, 1), "15.29")
  expect_false("15.79" %in% game_log(chosen)$case)
})

test_that("6.24 (R2-A-10): a unit that committed nothing to the assault earns no reorganization points", {
  game <- v2c_division() |> edit_unit(c("Div HQ", "Bn A", "Bn B", "Mortars"), cohesion = -5)
  cleared <- v2c_push(game, c("Bn A", "Bn B", "Mortars"))
  expect_false(v2c_unit(cleared, "Fanti")$hex == "C2004" && v2c_unit(cleared, "Fanti")$active)
  expect_equal(v2c_unit(cleared, "Bn A")$cohesion, -2)
  expect_equal(v2c_unit(cleared, "Bn B")$cohesion, -2)
  expect_equal(v2c_unit(cleared, "Mortars")$cohesion, -5)
  expect_match(game_log(cleared)$text[game_log(cleared)$case == "6.24"], "^Bn A, Bn B earn")
  by_hq <- v2c_push(game, "Div HQ")
  expect_equal(v2c_unit(by_hq, "Div HQ")$cohesion, -5)
  expect_equal(v2c_unit(by_hq, "Bn A")$cohesion, -2)
})
