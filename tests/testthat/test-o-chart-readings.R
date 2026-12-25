wing <- function(plane, squadron, nation, base = "C2009") {
  game_new(example_map(), air = TRUE, logistics = TRUE, strict = FALSE) |>
    add_dump(base, if (nation == "Commonwealth") "commonwealth" else "axis", ammunition = 100, fuel = 1000, stores = 100) |>
    add_planes(plane, 6, base, nation, squadron) |>
    add_sgsu(squadron, base, nation)
}
rounds <- function(game) 100 - sum(game$supplies$ammunition)
rearm <- function(game, squadron) rounds(ready_planes(game, squadron, refuel = FALSE, refit = FALSE))
kinds <- function(name) {
  id <- order_of_battle$unit_id[match(name, order_of_battle$name)]
  game <- add_units(game_new(example_map(), turn = 95, strict = FALSE), id, "C2102")
  sandfront:::slot_kinds(game, game$units[1, ])
}

test_that("19.32: the third battalion of a Bersaglieri regiment is a motorcycle or another infantry battalion", {
  names <- c("10th Bersaglieri Regt HQ", "16th Bersaglieri Mtr Bn", "34th Bersaglieri Mtr Bn", "35th Bersaglieri Mtr Bn")
  ids <- order_of_battle$unit_id[match(names, order_of_battle$name)]
  game <- game_new(example_map(), turn = 60, strict = FALSE)
  for (id in ids) game <- add_units(game, id, "C2102")
  game <- edit_unit(game, names[4], assigned_to = NA, attached_to = ids[1])
  expect_equal(assign_unit(game, names[4], names[1])$units$assigned_to[4], ids[1])
  expect_false("Bersaglieri infantry battalion" %in% kinds("22nd Bersaglieri Mitrg Coy"))
  slots <- unlist(formation_chart("italian", "Bersaglieri infantry regiment")$unit)
  expect_false(any(grepl("company", slots)))
})

test_that("19.33: the Ramcke battalions are heavy weapons parachute infantry and no infantry battalion", {
  expect_true("heavy weapons parachute infantry battalion" %in% kinds("I Bn (Kroh)"))
  expect_false("infantry battalion" %in% kinds("I Bn (Kroh)"))
  expect_true("infantry battalion" %in% kinds("I/104 Schutzen Bn"))
})

test_that("50.2, 38.43: a patrol that meets nobody has its ammunition left", {
  game <- wing("Hurricane Mk. I", "33 Sqn", "Commonwealth", "C2002") |> fly_mission("33 Sqn", "C2004", "CAP-O")
  home <- return_planes(game)
  expect_equal(home$planes$armed, 6)
  expect_equal(rearm(home, "33 Sqn"), 0)
  back <- abort_mission(game, "33 Sqn") |> return_planes()
  expect_equal(back$planes$armed, 6)
})

test_that("50.2, 40.75: strafing, air combat and flak suppression spend the TacAir", {
  game <- wing("Hurricane Mk. I", "33 Sqn", "Commonwealth", "C2002") |> add_custom_unit("Foot", "Italian", "C2004", strength_of("s", 6, "Italian"))
  strafed <- fly_mission(game, "33 Sqn", "C2004", "strafe", aim = "infantry") |> strafe_target("33 Sqn", "infantry", "Foot", roll = 11) |> return_planes()
  expect_equal(rearm(strafed, "33 Sqn"), 1)
  hushed <- fly_mission(game, "33 Sqn", "C2004", "flak suppression") |> return_planes()
  expect_equal(rearm(hushed, "33 Sqn"), 1)
  fought <- add_planes(game, "Bf. 109E", 3, "C2009", "German", "JG 27") |>
    fly_mission("33 Sqn", "C2005", "CAP-O") |>
    fly_mission("JG 27", "C2005", "CAP-D") |>
    fight_planes("33 Sqn", "JG 27", rolls = rep(66, 40)) |>
    return_planes()
  expect_equal(fought$planes$armed[fought$planes$squadron == "33 Sqn"], 0)
})

test_that("50.2, 38.45: a bomber that met no fighter pays for its bombs and not for its TacAir", {
  game <- wing("Ju. 87B", "StG 1", "German") |> fly_mission("StG 1", "C2004", "bomb")
  home <- return_planes(game)
  expect_equal(home$planes$armed, 0)
  expect_equal(rearm(home, "StG 1"), 6)
  met <- add_planes(game, "Hurricane Mk. I", 3, "C2002", squadron = "33 Sqn") |>
    fly_mission("33 Sqn", "C2004", "CAP-O") |>
    fight_planes("33 Sqn", "StG 1", rolls = rep(11, 40)) |>
    return_planes()
  left <- met$planes$count[met$planes$squadron == "StG 1"]
  expect_equal(rearm(met, "StG 1"), left + 1)
  armed <- ready_planes(met, "StG 1", refuel = FALSE, refit = FALSE)
  expect_equal(armed$planes$armed[armed$planes$squadron == "StG 1"], left)
})

test_that("54.5, 8.75: small units, trucks and replacement points weigh on the train", {
  foot <- strength_of("m", 1, "Commonwealth")
  game <- game_new(example_map(), strict = FALSE)
  for (name in paste("Coy", 1:5)) game <- add_custom_unit(game, name, "Commonwealth", "C2002", foot, stacking = 0)
  expect_no_error(move_by_rail(game, paste("Coy", 1:4), c("C2002", "C2003")))
  err <- expect_error(move_by_rail(game, paste("Coy", 1:5), c("C2002", "C2003")), class = "rule_violation")
  expect_equal(err$case, "8.75")
  convoy <- \(points) game_new(example_map(), strict = FALSE) |> add_truck_unit("Convoy", "Commonwealth", "C2002", c(light = 0, medium = points, heavy = 0))
  ride <- \(game) move_by_rail(game, game$units$name[1], c("C2002", "C2003"))
  expect_equal(ride(convoy(20))$units$hex, "C2003")
  expect_error(ride(convoy(21)), class = "rule_violation")
})

test_that("4.43: a unit with a comma in its name is one unit", {
  named <- unlist(lapply(reinforcements$units, \(u) if (is.data.frame(u)) u$unit))
  expect_true(all(c("1st, The Royal Dragoons", "10th, QVOC Guides", paste("Desert Tank Delivery Squadron", c("A", "B", "C"))) %in% named))
  expect_false(any(c("1st", "10th", "B and C") %in% named))
})
