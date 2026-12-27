test_that("32.16: supply range is half the allowance, as in the printed example", {
  expect_equal(supply_range(10), 5)
  expect_equal(supply_range(20), 10)
  expect_equal(supply_range(45), 23)
})

test_that("32.21: ammunition by battalion-equivalent, chart 50.2 for the phasing assault", {
  expect_equal(abstract_ammunition("barrage", phasing = TRUE, units = 1), 4)
  expect_equal(abstract_ammunition("barrage", phasing = FALSE, units = 2), 4)
  expect_equal(abstract_ammunition("assault", phasing = FALSE), 1)
  expect_equal(abstract_ammunition("assault", phasing = TRUE), charts[["50.2"]]$logistics_abstracted[["assault, phasing"]])
  local_rulings(list(F106 = "A"))
  expect_equal(abstract_ammunition("assault", phasing = TRUE), 2)
})

test_that("32.24: fuel by kind of counter", {
  expect_equal(abstract_unit_fuel("tank", stacking = 1), 2)
  expect_equal(abstract_unit_fuel("tank", stacking = 0), 1)
  expect_equal(abstract_unit_fuel("artillery", stacking = 1), 1)
  expect_equal(abstract_unit_fuel("recce", stacking = 1, name = "Camel Recce"), 0)
  expect_equal(abstract_unit_fuel("infantry", stacking = 1, trucks = 0), 0)
  expect_equal(abstract_unit_fuel("infantry", stacking = 1, trucks = 6), 1)
  expect_equal(abstract_unit_fuel("truck", stacking = 0, trucks = 20), 0)
  expect_equal(abstract_unit_fuel("replacement", stacking = 0, trucks = 5), 0)
})

test_that("32.14, 32.15, 32.32, 47.14, 47.31, 47.33, 47.34: figures of supply units", {
  regular <- supply_unit_limits("supply unit")
  expect_equal(c(regular$ammunition, regular$fuel, regular$motorization, regular$cpa), c(40, 60, 30, 15))
  depot <- supply_unit_limits("depot")
  expect_equal(c(depot$ammunition, depot$fuel, depot$motorization, depot$rail_equivalent, depot$coastal_tons), c(40, 180, 50, 2, 3000))
  expect_equal(supply_unit_limits("dummy supply unit")$motorization, 6)
  expect_equal(supply_stack_limit("major city"), 5)
  expect_equal(supply_stack_limit(NA), 3)
  expect_equal(supply_stack_limit(NA, off_map = TRUE), Inf)
})

test_that("32.18, 32.42, 32.54, 32.58: dummies, Alexandria, motorization order, reaction", {
  expect_equal(dummies_allowed(2), 0)
  expect_equal(dummies_allowed(7), 2)
  expect_equal(alexandria_share(3), 0)
  expect_equal(alexandria_share(6), 2)
  expect_true(motorization_order_ok(historic = c(TRUE, FALSE), motorized = c(TRUE, TRUE)))
  expect_false(motorization_order_ok(historic = c(TRUE, FALSE), motorized = c(FALSE, TRUE)))
  expect_true(supply_unit_reacts(34))
  expect_false(supply_unit_reacts(35))
})

test_that("32.46, 32.47: supply availability charts", {
  expect_equal(supply_units_arriving("axis", turn = 40, roll = 4), as.numeric(charts[["32.46"]]$rows[[convoy_level(40)]][[4]]))
  expect_equal(supply_units_arriving("commonwealth", turn = 10, roll = 2), as.numeric(charts[["32.47"]]$periods[[1]][[2]]))
  expect_equal(supply_units_arriving("commonwealth", turn = 100, roll = 6), as.numeric(charts[["32.47"]]$periods[[3]][[6]]))
})

test_that("32.65: 10% takes the CV 33 point and one German point, as in the printed example", {
  lost <- replacement_convoy_losses(c(Italian = 1, German = 6), percent = 10)
  expect_equal(unname(lost), c(1, 1))
})

test_that("32.65: results on an abstract convoy", {
  low <- abstract_convoy_losses(10, supply_units = 3, motorization = 19, replacements = 4)
  expect_equal(c(low$supply_units, low$motorization, low$replacements), c(0, 1, 1))
  high <- abstract_convoy_losses(20, supply_units = 3, motorization = 20, replacements = 4)
  expect_equal(c(high$supply_units, high$motorization, high$replacements), c(1, 4, 1))
  expect_equal(sum(abstract_convoy_losses(0, 3, 20, 4)), 0)
})

test_that("47.65: depots are spared at 20% and counted with supply units from 30%", {
  b <- abstract_convoy_losses(20, supply_units = 2, motorization = 25, replacements = 5, depots = 3)
  expect_equal(c(b$supply_units, b$depots, b$either), c(1, 0, 0))
  c30 <- abstract_convoy_losses(30, supply_units = 2, motorization = 25, replacements = 5, depots = 3)
  expect_equal(c(c30$supply_units, c30$depots, c30$either), c(0, 0, 1))
  expect_equal(abstract_convoy_losses(40, supply_units = 5, depots = 5)$either, 4)
})

test_that("47.14, 47.22, 47.23, 47.35, 47.41, 47.42: depots, squadrons and airlift", {
  expect_true(depot_becomes_regular(60))
  expect_false(depot_becomes_regular(61))
  expect_equal(squadron_supplies("axis", fighters = TRUE)$fuel, 1)
  expect_equal(squadron_supplies("axis", fighters = FALSE)$fuel, 2)
  expect_equal(squadron_supplies("commonwealth", fighters = FALSE)$fuel, 3)
  expect_equal(squadron_supplies("commonwealth", fighters = FALSE)$ammunition, 1)
  expect_equal(supply_unit_airlift("axis", "part")$planes, 30)
  expect_equal(supply_unit_airlift("commonwealth", "full")$planes, 50)
  expect_equal(supply_unit_airlift("axis", "dummy")$planes, 10)
  expect_equal(depots_arriving("axis", supply_units = 2), 2)
  expect_equal(depots_arriving("commonwealth", supply_units = 4, turn = 10), 1)
  expect_equal(depots_arriving("commonwealth", supply_units = 0, turn = date_turn(1941, 6, 1)), 2)
  expect_equal(depots_arriving("commonwealth", supply_units = 0, turn = date_turn(1942, 6, 1)), 3)
})

test_that("32.81, 32.82, 32.83, 32.84: what goes without the air game", {
  expect_true(abstract_anti_air("German", "z")$unit_removed)
  expect_false(abstract_anti_air("German", "a")$unit_removed)
  expect_true(abstract_anti_air("German", "a", "Light (20mm and 37mm Flak)")$points_removed)
  expect_false(abstract_anti_air("German", "a", "Heavy (88mm Flak)")$points_removed)
  expect_true(abstract_anti_air("Italian", "tt")$unit_removed)
  expect_true(abstract_anti_air("Italian", "kk", "Heavy (90/53)")$points_removed)
  expect_false(abstract_anti_air("Italian", "kk", "Light (20mm M/35 Breda)")$points_removed)
  expect_true(abstract_anti_air("Italian", "pp", "Light (20mm M/35 Breda)")$points_removed)
  expect_equal(abstract_anti_air("Italian", "a", "Light (20mm M/35 Breda)")$replacements_per_month, 1)
  expect_equal(abstract_anti_air("Italian", "a", "Heavy (90/53)")$replacements_per_month, 0)
  expect_true(abstract_anti_air("Commonwealth", "a", "Heavy AA (3.7\")")$points_removed)
})

test_that("58.42: 10% of 50 light, 100 medium and 50 heavy, as in the printed example", {
  lost <- spread_truck_losses(convoy = c(40, 10, 0), attached = c(10, 90, 50), percent = 10)
  expect_equal(lost$convoy, c(4, 1, 0))
  expect_equal(lost$attached, c(1, 9, 5))
})

test_that("58.3, 58.43, 58.5: fuel for the air force, trucks kept back, loss chart", {
  expect_equal(fuel_after_air_share(1000), 250)
  expect_equal(trucks_after_air_share(25), 22)
  expect_equal(trucks_after_air_share(10), 9)
  row <- charts[["58.5"]]$rows[["1940-10"]]
  expect_equal(truck_losses(date_turn(1940, 11, 1), "commonwealth", 200), round_half_up(200 * row[[1]] / 100))
  expect_equal(truck_losses(date_turn(1940, 11, 1), "axis", 200), round_half_up(200 * row[[2]] / 100))
})

test_that("32.9, 47.81, 58.42: the switches of the abstract rules", {
  plain <- abstract_rules(logistics = FALSE, air = FALSE)
  expect_true(plain$applies[plain$rule == "road and track stacking limits are ignored"])
  expect_equal(plain$case[plain$rule == "road and track stacking limits are ignored"], "32.9")
  expect_true(plain$applies[plain$case == "32.57"])
  with_air <- abstract_rules(logistics = FALSE, air = TRUE)
  expect_false(with_air$applies[with_air$case == "32.57"])
  expect_true(with_air$applies[with_air$case == "47.82"])
  full <- abstract_rules(logistics = TRUE, air = TRUE)
  expect_false(any(full$applies))
  expect_true(abstract_rules(logistics = TRUE, air = FALSE)$applies[9])
})

test_that("32.72, 32.74: raids on the fleet", {
  expect_equal(fleet_attacks(roll = 3), 3)
  expect_equal(fleet_attacks(roll = 3, campaign = TRUE), 5)
  expect_equal(attack_fleet(roll = 1, dice = 11), bombard("fleet", 1, roll = 11))
})

test_that("32.66: bomb points by lane and position of the westernmost division", {
  far_west <- abstract_convoy_bombs(1, "C0101")
  expect_gte(far_west, abstract_convoy_bombs(1, "E3030"))
  expect_equal(abstract_convoy_bombs(2, "E3232"), 0)
})

test_that("32.66: the row counts for a division beyond the hexrow, not for one standing in it", {
  expect_equal(abstract_convoy_bombs(1, "C0101"), 0)
  expect_equal(abstract_convoy_bombs(1, "B0134"), 0)
  expect_equal(abstract_convoy_bombs(1, "B0133"), 21)
  expect_equal(abstract_convoy_bombs(2, "C2116"), 21)
  expect_equal(abstract_convoy_bombs(2, "C2115"), 41)
})
