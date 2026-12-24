test_that("23.0, 23.13, 23.14: kinds of engineers", {
  expect_equal(engineer_kind("engineer", 1), "engineer battalion")
  expect_equal(engineer_kind("engineer", 0), "engineer company")
  expect_equal(engineer_kind("headquarters", 3, TRUE, TRUE), "engineer hq")
  expect_equal(engineer_kind("headquarters", 3, TRUE, FALSE), "other")
  expect_equal(engineer_kind("infantry", 1, FALSE, FALSE), "infantry")
})

test_that("23.23, 23.26: abilities", {
  all <- engineer_abilities()
  expect_false(any(all$bridges))
  expect_true(engineer_abilities("engineer battalion")$airfields)
  expect_false(engineer_abilities("engineer company")$airfields)
  expect_false(engineer_abilities("engineer hq", "German")$minefields)
  expect_true(engineer_abilities("engineer hq", "Commonwealth")$minefields)
  expect_true(engineer_abilities("railroad")$build_railroad)
  expect_false(engineer_abilities("railroad")$roads)
  expect_true(engineer_abilities("road construction")$roads)
})

test_that("23.11, 23.12: engineers as units", {
  expect_equal(engineer_strength(1, with_combat_unit = TRUE), 0)
  expect_equal(engineer_strength(1, with_combat_unit = FALSE), 1)
  expect_true(engineer_may_enter(enemy_zoc = TRUE, friendly_units = TRUE))
  expect_false(engineer_may_enter(enemy_zoc = TRUE, friendly_units = FALSE))
  expect_true(engineer_rebuild_ok())
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("RE", "Commonwealth", "C2003", strength_of("Matilda Mk.II", 1), category = "engineer")
  expect_equal(nrow(sandfront:::combat_units(game, "commonwealth")), 0)
  expect_length(controlled_hexes(game, "commonwealth"), 0)
})

test_that("25.0 to 25.24: fortification levels and effects", {
  expect_equal(fortification_level("major city", "Cairo"), 3)
  expect_equal(fortification_level("major city", "Tobruk", lost = 3), 0)
  expect_equal(fortification_level("village"), 0)
  expect_equal(fortification_level(built = 2, lost = 1), 1)
  expect_true(fortification_reduced_by("air bombardment"))
  expect_false(fortification_reduced_by("close assault"))
  expect_false(fortification_reduced_by("owner"))
  expect_equal(fortification_effects(1)$close_assault_shift, -2)
  expect_equal(fortification_effects(2)$barrage_shift, -2)
  expect_equal(fortification_effects(0)$close_assault_shift, 0)
  expect_equal(fortification_effects(2)$movement_cp, 0)
  expect_true(fortification_effects(3)$ignores_pins)
  expect_false(fortification_effects(3)$bombable)
  expect_true(fortification_effects(2)$bombable)
})

test_that("26.21: an artillery unit pays 15 capability points for an enemy minefield", {
  expect_equal(minefield_entry_cp(motorized = TRUE, field = "enemy", cpa = 15), 15)
  expect_equal(step_cost("clear", minefield = "enemy", cpa = 15)$cp - step_cost("clear")$cp, 15)
})

test_that("26.22, 26.24, 23.21: minefield costs", {
  expect_equal(minefield_entry_cp(FALSE, "enemy"), 4)
  expect_equal(minefield_entry_cp(TRUE, "friendly"), 4)
  expect_equal(minefield_entry_cp(FALSE, "friendly"), 1)
  expect_equal(minefield_entry_cp(TRUE, "friendly", engineers = TRUE), 0)
  expect_equal(minefield_entry_cp(TRUE, "enemy", engineers = TRUE), 4)
  expect_equal(minefield_entry_cp(FALSE, "enemy", engineers = TRUE), 2)
  with_b <- function() {
    local_rulings(list(F36 = "B"))
    minefield_entry_cp(TRUE, "enemy", engineers = TRUE)
  }
  expect_equal(with_b(), 6)
})

test_that("26.26: the defender gains a column around minefields, not in a barrage", {
  expect_equal(minefield_combat_shift("close assault", attacker_in_field = TRUE), 1)
  expect_equal(minefield_combat_shift("anti-armor", defender_in_field = TRUE), 1)
  expect_equal(minefield_combat_shift("barrage", attacker_in_field = TRUE), 0)
  expect_equal(minefield_combat_shift("close assault"), 0)
})

mine_game <- function() {
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Panzer", "German", "C2004", strength_of("Pz III H", 5))
  game$works <- tibble::tibble(hex = "C2004", kind = "minefield", level = 1, max_level = 1, side = "commonwealth")
  game
}

test_that("26.25: vehicles in an enemy minefield without engineers roll for losses", {
  expect_equal(minefield_losses(c(4, 5, 6)), c(0, 1, 1))
  hit <- enter_minefield(mine_game(), "Panzer", rolls = 5)
  expect_equal(sum(strength_in(hit, find_unit(hit, "Panzer"))$toe), 4)
  expect_true(all(c("26.15", "26.25") %in% hit$log$case))
  safe <- enter_minefield(mine_game(), "Panzer", rolls = 4)
  expect_equal(sum(strength_in(safe, find_unit(safe, "Panzer"))$toe), 5)
  led <- enter_minefield(mine_game(), "Panzer", engineers = TRUE, rolls = 6)
  expect_equal(sum(strength_in(led, find_unit(led, "Panzer"))$toe), 5)
  own <- mine_game()
  own$works$side <- "axis"
  expect_error(enter_minefield(own, "Panzer", rolls = 5), class = "rule_violation")
})

test_that("26.14, 26.15, 26.23: a dummy minefield shows itself and goes when the segment ends", {
  game <- set_mark(mine_game(), "C2004", "dummy minefield", 1, until = "game")
  shown <- enter_minefield(game, "Panzer", rolls = 6)
  expect_equal(sum(strength_in(shown, find_unit(shown, "Panzer"))$toe), 5)
  expect_equal(nrow(shown$works), 1)
  expect_true("26.23" %in% shown$log$case)
  gone <- remove_dummy_minefields(shown)
  expect_equal(nrow(gone$works), 0)
  expect_true("26.14" %in% gone$log$case)
  expect_true(dummy_minefield_removed(TRUE, TRUE))
  expect_false(dummy_minefield_removed(TRUE, FALSE))
  expect_true(minefield_revealed(TRUE))
})

test_that("23.22, 24.38, 26.13: engineers that stay a stage remove a real minefield", {
  expect_true(minefield_cleared(engineer = TRUE, cp_spent = 0))
  expect_false(minefield_cleared(engineer = TRUE, cp_spent = 2))
  expect_false(minefield_cleared(engineer = FALSE))
  expect_true(minefield_cleared(engineer = FALSE, scorpions = 6))
  expect_false(minefield_cleared(engineer = TRUE, dummy = TRUE))
  game <- mine_game() |> add_custom_unit("Pioniere", "German", "C2004", strength_of("Pz I", 1), category = "engineer")
  cleared <- clear_minefields(game)
  expect_equal(nrow(cleared$works), 0)
  expect_true("26.13" %in% cleared$log$case)
  moved <- clear_minefields(edit_unit(game, "Pioniere", cp_spent = 3))
  expect_equal(nrow(moved$works), 1)
  expect_equal(nrow(clear_minefields(mine_game())$works), 1)
})
