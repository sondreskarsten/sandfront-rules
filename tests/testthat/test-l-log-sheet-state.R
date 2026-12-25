desert <- function(...) game_new(example_map(), strict = FALSE, ...)

test_that("28.24#2: escaped prisoners come back as points of their own nation", {
  taken <- desert() |>
    add_custom_unit("Schuetzen", "German", "C2004", strength_of("s", 6, "German")) |>
    add_custom_unit("Fanti", "Italian", "C2004", strength_of("s", 4, "Italian")) |>
    add_custom_unit("Near", "Italian", "C2005", strength_of("s", 6, "Italian")) |>
    surrender_units(c("Schuetzen", "Fanti"), "commonwealth")
  expect_setequal(paste(taken$prisoners$nation, taken$prisoners$points), c("German 6", "Italian 4"))
  back <- release_unguarded(taken)$pool
  expect_setequal(paste(back$nation, back$item, back$points), c("German Infantry 6", "Italian Infantry 4"))
})

test_that("28.13, 28.17: prisoners of two nations march and are guarded as one group", {
  camp <- desert() |>
    add_custom_unit("Rifles", "Commonwealth", "C2004", strength_of("m", 6, "Commonwealth"))
  camp$prisoners <- tibble::tibble(hex = "C2004", side = "commonwealth", nation = c("German", "Italian"), points = c(3, 3), guards = 0)
  marched <- march_prisoners(camp, "C2004", "C2003", guards = 2)
  expect_equal(sum(marched$prisoners$points), 6)
  expect_setequal(marched$prisoners$nation, c("German", "Italian"))
  expect_equal(nrow(release_unguarded(marched)$pool), 0)
})

test_that("22.14#3, 28.3#1: captured vehicles keep their builder and name their holder", {
  yielded <- desert() |>
    add_custom_unit("Pz", "German", "C2004", strength_of("Pz III H", 4)) |>
    surrender_units("Pz", "commonwealth")
  expect_equal(unlist(yielded$vehicles[c("nation", "holder", "status")], use.names = FALSE), c("German", "commonwealth", "captured"))
  wreck <- desert() |>
    add_custom_unit("Pz", "German", "C2008", strength_of("Pz III H", 4)) |>
    add_custom_unit("RTR", "Commonwealth", "C2004", strength_of("Matilda Mk.II", 6), stacking = 2)
  wreck$vehicles <- tibble::tibble(hex = "C2006", nation = "German", model = "Pz III H", status = "broken down", toe = 3, towed_stage = FALSE, towed_phase = FALSE)
  seized <- move_unit(wreck, "RTR", "C2005")
  expect_equal(unlist(seized$vehicles[c("nation", "holder", "status")], use.names = FALSE), c("German", "commonwealth", "captured"))
  expect_error(tow_vehicles(seized, "C2006", "Pz III H", "C2007", side = "axis"), class = "rule_violation")
  expect_equal(tow_vehicles(seized, "C2006", "Pz III H", "C2005")$vehicles$hex, "C2005")
})

test_that("41.13#3, 41.14: only planes that flew have spent their bombs", {
  wing <- desert(logistics = TRUE, air = TRUE) |>
    add_dump("C2009", "axis", ammunition = 1000, fuel = 1000, stores = 100) |>
    add_planes("Ju. 87B", 12, "C2009", "German", "I/StG 1") |>
    add_sgsu("I/StG 1", "C2009", "German")
  home <- fly_mission(wing, "I/StG 1", "C2004", "bomb", count = 6) |> return_planes()
  expect_equal(home$planes$armed, 6)
  expect_error(fly_mission(home, "I/StG 1", "C2004", "bomb", count = 7), class = "rule_violation")
  ready <- ready_planes(home, "I/StG 1", refuel = FALSE, refit = FALSE)
  expect_equal(ready$planes$armed, 12)
  expect_equal(1000 - sum(ready$supplies$ammunition), maintenance_supplies(0, 0, 6)$ammunition)
})

test_that("27.56#1: a raider finds the dummy that add_dump() places", {
  raid <- desert() |>
    add_dump("C2002", "commonwealth", kind = "dummy") |>
    add_custom_unit("LRDG y", "Italian", "C2003", strength_of("s", 1, "Italian"), "raider") |>
    raid_hex("LRDG y", "C2002", "dump", roll = 1)
  expect_equal(nrow(raid$supplies), 0)
  expect_true("27.56" %in% raid$log$case)
})
