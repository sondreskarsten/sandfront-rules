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

test_that("11.32: 11.4 becomes 11 and 11.5 becomes 12", {
  expect_equal(actual_points(c(114, 115)), c(11, 12))
})

test_that("11.33: four raw points or fewer give no actual points", {
  expect_equal(actual_points(c(4, 5)), c(0, 1))
})

test_that("11.33: raw points are actual points when both sides have fewer than ten", {
  expect_equal(assault_points(8, 6), c(attacker = 8, defender = 6))
  expect_equal(assault_points(18, 6), c(attacker = 2, defender = 1))
})

test_that("11.35: 27 and 81 raw barrage points make 108 raw and 11 actual", {
  first <- gear("10.5cm", "artillery", 3, barrage = 9)
  second <- dplyr::bind_rows(gear("15cm", "artillery", 3, barrage = 18), gear("10.5cm", "artillery", 3, barrage = 9))
  expect_equal(raw_points(first, "barrage"), 27)
  expect_equal(raw_points(second, "barrage"), 81)
  expect_equal(raw_points(dplyr::bind_rows(first, second), "barrage"), 108)
  expect_equal(actual_points(108), 11)
})

test_that("11.35: two of three strength points at rating 9 fire two actual points", {
  expect_equal(actual_points(2 * 9), 2)
})

test_that("11.35: 65 raw close assault points are 7 actual", {
  expect_equal(42 + 9 + 14, 65)
  expect_equal(actual_points(65), 7)
})

test_that("11.37: anti-aircraft rating 4 at strength 2 is 8 points, not divided", {
  expect_equal(raw_points(gear("Bofors", "anti-air", 2, anti_air = 4), "anti_air"), 8)
})

test_that("11.38: armor protection and vulnerability are not multiplied by strength", {
  expect_equal(absorb_damage(gear("tank", "tank", 5, armor_protection = 4), 4)$lost, 1)
  expect_equal(gun_vulnerability(6, "barrage"), 6)
})

test_that("11.1: unit_ratings names the ratings a table has", {
  found <- unit_ratings(gear("gun", "artillery", 6, barrage = 8, vulnerability = 6, anti_armor = 5))
  expect_true(all(found[c("barrage", "vulnerability", "anti_armor")]))
  expect_false(any(found[c("armor_protection", "anti_air")]))
})

test_that("11.21: a non-phasing unit pays 3 when attacked or barraging and 2 for a probe", {
  expect_equal(combat_cp(phasing = FALSE, assault = TRUE), 3)
  expect_equal(combat_cp(phasing = FALSE, barrages = TRUE), 3)
  expect_equal(combat_cp(phasing = FALSE, barraged = TRUE), 3)
  expect_equal(combat_cp(phasing = FALSE, probe = TRUE), 2)
})

test_that("11.22, 11.23: a phasing unit pays 5 for an attack, 2 for a probe and 3 under barrage", {
  expect_equal(combat_cp(phasing = TRUE, assault = TRUE), 5)
  expect_equal(combat_cp(phasing = TRUE, barrages = TRUE), 5)
  expect_equal(combat_cp(phasing = TRUE, probe = TRUE), 2)
  expect_equal(combat_cp(phasing = TRUE, barraged = TRUE), 3)
})

test_that("11.24: no more than 5 for phasing and 3 for non-phasing units", {
  expect_equal(combat_cp(phasing = TRUE, assault = TRUE, barrages = TRUE, barraged = TRUE), 5)
  expect_equal(hex_combat_cp(c(5, 7), phasing = TRUE), 5)
  expect_equal(hex_combat_cp(c(3, 5), phasing = FALSE), 3)
})

test_that("11.26: probing units whose hex also barrages pay 5", {
  expect_equal(combat_cp(phasing = TRUE, probe = TRUE, barrages = TRUE), 5)
})

test_that("11.27: defending at -4 or worse costs 1", {
  expect_equal(combat_cp(phasing = FALSE, assault = TRUE, differential = -4), 1)
  expect_equal(combat_cp(phasing = FALSE, assault = TRUE, differential = -3), 3)
})

test_that("15.96: defending against a probe worse than -3 costs nothing", {
  expect_equal(combat_cp(phasing = FALSE, probe = TRUE, differential = -4), 0)
  expect_equal(combat_cp(phasing = FALSE, probe = TRUE, differential = -3), 2)
})

test_that("11.25: a unit withheld from the assault pays the 5 points of its hex", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Armour", "Commonwealth", "C2003", gear("tank", "tank", 8, close_assault_attack = 4, close_assault_defense = 4)) |>
    add_custom_unit("1 KRRC", "Commonwealth", "C2003", gear("infantry", "infantry", 6, close_assault_attack = 2, close_assault_defense = 2)) |>
    add_custom_unit("Foot", "Italian", "C2004", gear("infantry", "infantry", 6, close_assault_attack = 2, close_assault_defense = 2)) |>
    phase("assault", "commonwealth")
  fought <- close_assault(game, "Armour", "C2004", attacker_roll = 44, defender_roll = 44, morale_rolls = c(11, 11)) |>
    end_combat()
  spent <- setNames(fought$units$cp_spent, fought$units$name)
  expect_equal(spent[["Armour"]], 5)
  expect_equal(spent[["1 KRRC"]], 5)
  expect_equal(spent[["Foot"]], 3)
  expect_true("11.2" %in% game_log(fought)$case)
})

test_that("11.25: a hex whose artillery alone barrages pays 5 for every unit", {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Guns", "Commonwealth", "C2003", gear("gun", "artillery", 6, barrage = 8, vulnerability = 6)) |>
    add_custom_unit("Riflemen", "Commonwealth", "C2003", gear("infantry", "infantry", 6, close_assault_attack = 2, close_assault_defense = 2)) |>
    add_custom_unit("Foot", "Italian", "C2004", gear("infantry", "infantry", 6, close_assault_attack = 2, close_assault_defense = 2)) |>
    add_custom_unit("More foot", "Italian", "C2004", gear("infantry", "infantry", 6, close_assault_attack = 2, close_assault_defense = 2)) |>
    phase("barrage", "commonwealth")
  fought <- fire_barrage(game, "Guns", "Foot", roll = 11) |> end_combat()
  spent <- setNames(fought$units$cp_spent, fought$units$name)
  expect_equal(unname(spent[c("Guns", "Riflemen")]), c(5, 5))
  expect_equal(unname(spent[c("Foot", "More foot")]), c(3, 3))
})
