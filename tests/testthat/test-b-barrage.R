gear <- function(model, class, toe, ...) {
  row <- strength_of("Matilda Mk.II", toe)
  row[1, 4:17] <- NA
  row$model <- model
  row$class <- class
  extra <- list(...)
  for (n in names(extra)) row[[n]] <- extra[[n]]
  row
}

phase <- function(game, key = "barrage", side = "axis") {
  game$clock$player_a <- side
  game$clock$step <- which(sequence_of_play()$key == key)[1]
  game
}

foot <- function(toe = 6) gear("infantry", "infantry", toe, close_assault_attack = 2, close_assault_defense = 2)
guns <- function(toe = 6, barrage = 8) gear("gun", "artillery", toe, barrage = barrage, vulnerability = 6, anti_armor = 5, close_assault_attack = 1, close_assault_defense = 1)

field <- function() {
  game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Guns", "Commonwealth", "C2003", guns()) |>
    add_custom_unit("More guns", "Commonwealth", "C2104", guns()) |>
    add_custom_unit("Foot", "German", "C2004", foot()) |>
    add_custom_unit("Flak", "German", "C2004", gear("88", "artillery", 4, barrage = 9, vulnerability = 5)) |>
    add_custom_unit("Lorries", "German", "C2004", trucks = c(0, 5, 0)) |>
    phase("barrage", "commonwealth")
}

test_that("chart 12.6: cells for armor, infantry, guns and trucks", {
  expect_equal(chart_result("12.6", "armor", 4, 25), "none")
  expect_equal(chart_result("12.6", "armor", 4, 45), "pinned")
  expect_equal(chart_result("12.6", "infantry", 3, 61), "pinned")
  expect_equal(chart_result("12.6", "gun", 5, 31), "1")
  expect_equal(chart_result("12.6", "truck", 5, 64), "2")
  expect_equal(charts[["12.6"]]$dice, "d66")
})

test_that("12.33: twelve points on guns in a level two fortification use the 7-8 column", {
  expect_equal(barrage_shift("clear", fortification = 2, target = "gun"), -2)
  expect_equal(chart_column("12.6", 12, barrage_shift("clear", fortification = 2, target = "gun")), chart_column("12.6", 7))
})

test_that("12.34: a shift past the first column leaves no effect", {
  hit <- barrage(2, "infantry", shift = -1, roll = 66)
  expect_false(hit$pinned)
  expect_equal(hit$toe_loss, 0)
})

test_that("12.34: only the best single benefit counts", {
  expect_equal(barrage_shift("rough", fortification = 2), -2)
})

test_that("12.44, 12.45: guns lose points but are never pinned; infantry is pinned with its loss", {
  gun <- barrage(9, "gun", roll = 66)
  expect_false(gun$pinned)
  expect_equal(gun$toe_loss, 1)
  inf <- barrage(9, "infantry", roll = 66)
  expect_true(inf$pinned)
  expect_equal(inf$toe_loss, 1)
})

test_that("12.46: ten points on infantry roll again on the ten-point truck column", {
  hit <- barrage(10, "infantry", roll = 11, truck_roll = 56)
  expect_equal(hit$truck_loss, 1)
  expect_equal(barrage(10, "infantry", roll = 11, truck_roll = 55)$truck_loss, 0)
})

test_that("12.46 addendum: trucks get no terrain benefit", {
  expect_equal(barrage(10, "infantry", shift = -2, roll = 11, truck_roll = 56)$truck_loss, 1)
})

test_that("12.18: vulnerability 7 becomes 4 in an offensive close assault", {
  expect_equal(gun_vulnerability(7, "assault"), 4)
})

test_that("12.19: artillery that fires anti-armor has vulnerability 2", {
  expect_equal(gun_vulnerability(7, "anti-armor"), 2)
})

test_that("12.11: a gun unit is placed forward or back and the placing is logged", {
  game <- field() |> phase("position", "commonwealth") |> set_position("Guns", "back")
  expect_true(game$units$back[game$units$name == "Guns"])
  expect_equal(tail(game_log(game)$case, 1), "12.11")
})

test_that("12.11: a unit without guns has no position", {
  expect_error(set_position(field(), "Foot", "back"), class = "rule_violation")
})

test_that("12.12: positions do not change once combat has begun", {
  game <- field() |> fire_barrage("Guns", "Foot", roll = 11)
  expect_error(set_position(game, "More guns", "back"), class = "rule_violation")
})

test_that("12.0: a barrage pins its target and is logged with chart 12.6", {
  game <- field() |> fire_barrage("Guns", "Foot", roll = 42)
  expect_true(game$units$pinned[game$units$name == "Foot"])
  expect_true("12.6" %in% game_log(game)$case)
})

test_that("12.13: forward artillery in different hexes combines its fire", {
  game <- field() |> fire_barrage(c("Guns", "More guns"), "Foot", roll = 11)
  expect_match(tail(game_log(game)$text, 1), "^10 points")
})

test_that("12.14: Italian artillery does not combine fire across hexes", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Cannoni", "Italian", "C2003", guns()) |>
    add_custom_unit("Kanonen", "German", "C2104", guns()) |>
    add_custom_unit("Foot", "Commonwealth", "C2004", foot()) |>
    phase("barrage", "axis")
  expect_error(fire_barrage(game, c("Cannoni", "Kanonen"), "Foot", roll = 11), class = "rule_violation")
})

test_that("12.15: forward artillery splits its strength points over two targets", {
  game <- field() |>
    fire_barrage("Guns", "Foot", toe = 4, roll = 11) |>
    fire_barrage("Guns", "Flak", toe = 2, roll = 11)
  expect_equal(sum(game_log(game)$case == "12.6"), 2)
  expect_match(game_log(game)$text[game_log(game)$case == "12.6"][2], "^2 points")
})

test_that("12.15: strength points that have fired do not fire again", {
  game <- field() |> fire_barrage("Guns", "Foot", roll = 11)
  expect_error(fire_barrage(game, "Guns", "Flak", roll = 11), class = "rule_violation")
})

test_that("12.16: artillery that is back neither combines nor splits its fire", {
  game <- field() |> phase("position", "commonwealth") |> set_position("Guns", "back") |> phase("barrage", "commonwealth")
  expect_error(fire_barrage(game, c("Guns", "More guns"), "Foot", roll = 11), class = "rule_violation")
  once <- fire_barrage(game, "Guns", "Foot", toe = 3, roll = 11)
  expect_error(fire_barrage(once, "Guns", "Flak", roll = 11), class = "rule_violation")
})

test_that("12.22: trucks and headquarters without troops are no targets", {
  game <- field() |> add_custom_unit("Staff", "German", "C2004", category = "headquarters", strength = gear("staff", "headquarters", 0))
  expect_error(fire_barrage(game, "Guns", "Lorries", roll = 11), class = "rule_violation")
  expect_error(fire_barrage(game, "Guns", "Staff", roll = 11), class = "rule_violation")
})

test_that("12.23, 12.24: the owner gives the number and class of the targets, not their names", {
  seen <- barrage_targets(field(), "C2004")
  expect_equal(seen$target, c("infantry 1", "gun 1"))
  expect_true(all(is.na(seen$name)))
  known <- barrage_targets(field(), "C2004", known = field()$units$unit_id[field()$units$name == "Foot"])
  expect_equal(known$name, c("Foot", NA))
})

test_that("12.31: artillery fires only at adjacent hexes", {
  game <- field() |> add_custom_unit("Far", "German", "C2006", foot())
  expect_error(fire_barrage(game, "Guns", "Far", roll = 11), class = "rule_violation")
})

test_that("12.32: a target is barraged once from each hex", {
  game <- field() |> fire_barrage("Guns", "Foot", toe = 3, roll = 11)
  expect_error(fire_barrage(game, "Guns", "Foot", toe = 3, roll = 11), class = "rule_violation")
  expect_no_error(fire_barrage(game, "More guns", "Foot", roll = 11))
})

test_that("12.45: losses are taken only when all barrages are over", {
  game <- field() |> fire_barrage("Guns", "Flak", toe = 6, roll = 66)
  toe <- function(g) sum(g$strength$toe[g$strength$unit_id == g$units$unit_id[g$units$name == "Flak"]])
  expect_equal(toe(game), 4)
  expect_match(tail(game_log(game)$text, 1), "1 points lost")
  done <- resolve_barrages(game)
  expect_equal(toe(done), 3)
  expect_true("12.45" %in% game_log(done)$case)
  expect_equal(toe(resolve_barrages(done)), 3)
})

test_that("12.46: infantry carried in trucks loses a truck point with each point destroyed", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Guns", "Commonwealth", "C2003", guns(12)) |>
    add_custom_unit("Lorried", "German", "C2004", foot(), trucks = c(0, 6, 0)) |>
    phase("barrage", "commonwealth") |>
    fire_barrage("Guns", "Lorried", roll = 66, truck_roll = 11) |>
    resolve_barrages()
  expect_equal(game$units$medium[game$units$name == "Lorried"], 5)
  expect_equal(sum(game$strength$toe), 12 + 5)
  expect_true("12.46" %in% game_log(game)$case)
})

test_that("12.51, 12.53: a major city is shelled on the barrage line of chart 41.5", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Guns", "Commonwealth", "C2002", guns(12)) |>
    phase("barrage", "commonwealth")
  shelled <- barrage_facility(game, "Guns", "C2001", "major city", roll = 66)
  expect_equal(tail(game_log(shelled)$case, 1), "12.53")
  expect_match(tail(game_log(shelled)$text, 1), "^10 actual barrage points")
  expect_equal(nrow(shelled$combat), 1)
})

test_that("12.51: there must be a facility to shell", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Guns", "Commonwealth", "C2003", guns(12)) |>
    phase("barrage", "commonwealth")
  expect_error(barrage_facility(game, "Guns", "C2104", "fortification", roll = 66), class = "rule_violation")
  expect_error(barrage_facility(game, "Guns", "C2104", "dump", roll = 66), class = "rule_violation")
})

test_that("12.54: 78 raw barrage points use the 41-80 column", {
  column <- chart_column("41.5", 78)
  expect_equal(chart_columns$label[chart_columns$chart == "41.5" & chart_columns$column == column], "41-80")
})

test_that("12.54: a dump is shelled with raw points on the bomb line", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Guns", "Commonwealth", "C2003", guns(12)) |>
    phase("barrage", "commonwealth")
  game$supplies <- tibble::tibble(hex = "C2004", side = "axis", kind = "dump", holder = NA_character_, ammunition = 100,
                                  fuel = 100, stores = 100, water = 100)
  shelled <- barrage_facility(game, "Guns", "C2004", "dump", roll = 66)
  expect_equal(tail(game_log(shelled)$case, 1), "12.54")
  expect_match(tail(game_log(shelled)$text, 1), "^96 raw barrage points")
})
