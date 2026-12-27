sappers <- function(game, name = "RE", hex = "C2003", nation = "Commonwealth", stacking = 1) {
  add_custom_unit(game, name, nation, hex, strength_of("Matilda Mk.II", 1), category = "engineer", stacking = stacking)
}

build_game <- function(...) game_new(example_map(), strict = FALSE, ...) |> sappers()

test_that("24.32: a minefield begun in one stage is finished by the next", {
  game <- build_game() |> begin_construction("minefield", "RE")
  expect_equal(game$projects$needed, 1)
  done <- progress_construction(game)
  expect_equal(done$works$kind, "minefield")
  expect_equal(nrow(done$projects), 0)
  expect_true(all(c("24.11", "24.32") %in% done$log$case))
})

test_that("24.17, 24.18: chart cells", {
  expect_equal(charts[["24.17"]]$rows[[1]][[4]], "30 stores")
  expect_equal(as.numeric(charts[["24.17"]]$rows[[1]][[5]]), 3)
  expect_equal(charts[["24.17"]]$rows[[2]][[4]], "15 ammo + 15 stores")
  expect_equal(charts[["24.18"]]$rows[[10]][[5]], "100 ammo + 50 stores")
  expect_equal(construction_plan("minefield")$ammunition, 15)
  expect_equal(construction_plan("dummy minefield")$stores, 3)
  expect_equal(construction_plan("airfield")$stages, 3)
  expect_equal(construction_plan("landing strip")$stages, 1)
  expect_equal(demolition_plan("temporary repair facility")$returned_stores, 120)
})

test_that("24.21, 29.32: a site needs ten water points in hot weather", {
  expect_equal(construction_plan("fortification", "hot")$water, 10)
  expect_equal(construction_plan("dump", "hot")$water, 0)
})

test_that("24.33, 24.34, 24.13: minefields are paid for at the start", {
  game <- build_game(logistics = TRUE) |> add_dump("C2003", "commonwealth", stores = 20, ammunition = 15)
  real <- begin_construction(game, "minefield", "RE")
  expect_equal(stock(real, "C2003")$stores, 5)
  expect_equal(stock(real, "C2003")$ammunition, 0)
  dummy <- begin_construction(game, "dummy minefield", "RE")
  expect_equal(stock(dummy, "C2003")$stores, 17)
  poor <- build_game(logistics = TRUE)
  expect_error(begin_construction(poor, "minefield", "RE"), class = "rule_violation")
})

test_that("24.35, 24.36: where minefields go", {
  expect_true(construction_site_ok("minefield", "clear"))
  expect_false(construction_site_ok("minefield", "mountain"))
  expect_false(construction_site_ok("minefield", "clear", existing = "minefield"))
  expect_false(construction_site_ok("minefield", "clear", enemy_zoc = TRUE))
  expect_false(construction_site_ok("minefield", "major city", place = "major city"))
  game <- build_game() |> begin_construction("minefield", "RE") |> progress_construction()
  expect_error(begin_construction(game, "dummy minefield", "RE"), class = "rule_violation")
  city <- game_new(example_map(), strict = FALSE) |> sappers(hex = "C2001")
  expect_error(begin_construction(city, "minefield", "RE"), class = "rule_violation")
  near <- build_game() |> add_custom_unit("Panzer", "German", "C2004", strength_of("Pz III H", 12), stacking = 2)
  expect_error(begin_construction(near, "minefield", "RE"), class = "rule_violation")
})

test_that("24.31: who lays minefields", {
  crew <- function(kind, nation = "Commonwealth", toe = 1) tibble::tibble(kind = kind, nation = nation, toe = toe)
  expect_true(construction_crew_ok("minefield", crew("engineer company")))
  expect_true(construction_crew_ok("minefield", crew("engineer hq")))
  expect_false(construction_crew_ok("minefield", crew("engineer hq", "German")))
  expect_false(construction_crew_ok("minefield", crew("infantry", toe = 6)))
  game <- game_new(example_map(), strict = FALSE) |>
    add_custom_unit("Rifles", "Commonwealth", "C2003", strength_of("m", 6, "Commonwealth"))
  expect_error(begin_construction(game, "minefield", "Rifles"), class = "rule_violation")
})

test_that("24.42, 24.43: a fortification level takes engineers, infantry and three stages", {
  game <- build_game() |> add_custom_unit("Rifles", "Commonwealth", "C2003", strength_of("m", 6, "Commonwealth"))
  expect_error(begin_construction(game, "fortification", "RE"), class = "rule_violation")
  work <- begin_construction(game, "fortification", c("RE", "Rifles"))
  expect_equal(work$projects$needed, 3)
  one <- progress_construction(work)
  expect_equal(one$projects$done, 1)
  built <- one |> progress_construction() |> progress_construction()
  expect_equal(built$works$level[built$works$kind == "fortification"], 1)
  expect_true("24.42" %in% built$log$case)
  second <- built |> begin_construction("fortification", c("RE", "Rifles")) |> progress_construction() |> progress_construction() |> progress_construction()
  expect_equal(second$works$level[second$works$kind == "fortification"], 2)
  expect_error(begin_construction(second, "fortification", c("RE", "Rifles")), class = "rule_violation")
  expect_equal(construction_plan("fortification")$stores, 30)
})

test_that("24.44, 24.45: new fortifications keep off barred ground, lost levels come back anywhere", {
  expect_false(construction_site_ok("fortification", "salt marsh"))
  expect_false(construction_site_ok("fortification", "major city", place = "major city"))
  expect_false(construction_site_ok("fortification", "clear", enemy_zoc = TRUE))
  expect_true(construction_site_ok("rebuild fortification", "major city", place = "major city", enemy_zoc = TRUE))
  city <- game_new(example_map(), strict = FALSE) |> sappers(hex = "C2001") |>
    add_custom_unit("Rifles", "Commonwealth", "C2001", strength_of("m", 6, "Commonwealth"))
  expect_error(begin_construction(city, "rebuild fortification", c("RE", "Rifles")), class = "rule_violation")
  city$works <- tibble::tibble(hex = "C2001", kind = "fortification", level = 1, max_level = 2, side = "commonwealth")
  back <- begin_construction(city, "rebuild fortification", c("RE", "Rifles")) |>
    progress_construction() |> progress_construction() |> progress_construction()
  expect_equal(back$works$level, 2)
})

test_that("24.46: nothing else is built where a fortification is under way", {
  game <- build_game() |> add_custom_unit("Rifles", "Commonwealth", "C2003", strength_of("m", 6, "Commonwealth")) |> sappers("RE 2") |>
    begin_construction("fortification", c("RE", "Rifles"))
  expect_error(begin_construction(game, "minefield", "RE 2"), class = "rule_violation")
  expect_false(construction_site_ok("minefield", "clear", in_progress = "fortification"))
  expect_true(construction_site_ok("alighting area", "clear", coastal = TRUE, in_progress = "fortification"))
})

test_that("24.48, 25.12, 25.13: levels", {
  expect_equal(max_fortification("major city", "Alexandria"), 3)
  expect_equal(max_fortification("major city", "Tobruk"), 2)
  expect_equal(max_fortification(), 2)
  expect_true(fortification_step_ok(1))
  expect_false(fortification_step_ok(2))
  expect_true(fortification_step_ok(2, "major city", "Cairo"))
})

test_that("24.12, 24.22, 24.23: stages that do not count", {
  game <- build_game() |> add_custom_unit("Rifles", "Commonwealth", "C2003", strength_of("m", 6, "Commonwealth")) |>
    begin_construction("fortification", c("RE", "Rifles"))
  busy <- edit_unit(game, "Rifles", cp_spent = 2) |> progress_construction()
  expect_equal(busy$projects$done, 0)
  expect_true("24.12" %in% busy$log$case)
  pinned <- edit_unit(game, "RE", pinned = TRUE) |> progress_construction()
  expect_equal(pinned$projects$done, 0)
  storm <- game
  storm$weather <- list(kind = "rainstorm", sections = "C")
  expect_equal(progress_construction(storm)$projects$done, 0)
  left <- edit_unit(game, "RE", hex = "C2008") |> progress_construction()
  expect_equal(nrow(left$projects), 0)
  expect_true("24.22" %in% left$log$case)
  expect_error(begin_construction(storm |> sappers("RE 2", "C2008"), "minefield", "RE 2"), class = "rule_violation")
  expect_error(begin_construction(build_game() |> edit_unit("RE", pinned = TRUE), "minefield", "RE"), class = "rule_violation")
  expect_true(construction_done("fortification", c(TRUE, TRUE, FALSE, TRUE)))
  expect_false(construction_done("fortification", c(TRUE, TRUE, FALSE)))
})

test_that("24.15, 24.16: one project for a unit, and it may stop", {
  game <- build_game() |> begin_construction("minefield", "RE")
  expect_error(begin_construction(game, "dummy minefield", "RE"), class = "rule_violation")
  stopped <- stop_construction(game, "RE")
  expect_equal(nrow(stopped$projects), 0)
  expect_true("24.16" %in% stopped$log$case)
  expect_error(stop_construction(stopped, "RE"), class = "rule_violation")
})

road_map <- function() {
  map <- example_map()
  map$routes$state[map$routes$type == "road" & (map$routes$from %in% c("C2004", "C2005") | map$routes$to %in% c("C2004", "C2005"))] <- "unbuilt"
  map
}

test_that("24.51 to 24.55: road work", {
  crew <- function(kind, toe = 1) tibble::tibble(kind = kind, nation = "Commonwealth", toe = toe)
  expect_equal(work_hexes("road", crew("infantry", 3)), 1)
  expect_equal(work_hexes("road", crew("engineer company")), 1)
  expect_equal(work_hexes("road", crew("engineer battalion")), 3)
  expect_equal(work_hexes("road", crew(c("engineer hq", "infantry"), c(0, 4))), 3)
  expect_equal(work_hexes("road", crew("road construction")), 1)
  expect_equal(work_stores("road", 3), 6)
  expect_true(road_work_ok("destroyed"))
  expect_false(road_work_ok("open"))
  expect_false(road_work_ok("unbuilt", enemy_zoc = TRUE))
  game <- game_new(road_map(), strict = FALSE, logistics = TRUE) |> sappers(hex = "C2004") |> add_dump("C2004", "commonwealth", stores = 10)
  expect_equal(route_between(game$map, "C2004", "C2005"), "track")
  work <- begin_construction(game, "road", "RE", c("C2004", "C2005"))
  expect_equal(stock(work, "C2004")$stores, 6)
  done <- progress_construction(work)
  expect_equal(route_between(done$map, "C2004", "C2005"), "road")
  expect_true("24.53" %in% done$log$case)
  expect_error(begin_construction(game, "road", "RE", c("C2004", "C2006")), class = "rule_violation")
  expect_error(begin_construction(game, "road", "RE", "C2104"), class = "rule_violation")
  company <- game_new(road_map(), strict = FALSE) |> sappers(hex = "C2004", stacking = 0)
  expect_error(begin_construction(company, "road", "RE", c("C2004", "C2005")), class = "rule_violation")
  foe <- game_new(road_map(), strict = FALSE) |> sappers(hex = "C2004") |>
    add_custom_unit("Panzer", "German", "C2006", strength_of("Pz III H", 12), stacking = 2)
  expect_error(begin_construction(foe, "road", "RE", "C2005"), class = "rule_violation")
})

rail_map <- function() {
  map <- example_map()
  map$routes <- dplyr::bind_rows(map$routes, tibble::tibble(from = c("C2101", "C2102", "C2103"), to = c("C2102", "C2103", "C2104"),
                                                            type = "railroad", state = c("open", "unbuilt", "unbuilt")))
  map
}

railway_men <- function(game, name, hex) add_custom_unit(game, name, "Commonwealth", hex, strength_of("m", 1, "Commonwealth"), category = "construction", stacking = 0)

test_that("24.61 to 24.67: railroad work", {
  expect_equal(engineer_kind("construction", 0, FALSE, FALSE, "10th NZ RR Construction Coy"), "railroad")
  expect_equal(engineer_kind("construction", 1, FALSE, FALSE, "1st SA Road Construction Bn"), "road construction")
  crew <- function(kind) tibble::tibble(kind = kind, nation = "Commonwealth", toe = 1)
  expect_true(construction_crew_ok("railroad", crew("railroad")))
  expect_false(construction_crew_ok("railroad", crew("engineer battalion")))
  expect_false(construction_crew_ok("minefield", crew("railroad")))
  expect_true(construction_crew_ok("rebuild railroad", crew("railroad")))
  expect_false(construction_crew_ok("railroad", crew("road construction")))
  expect_equal(work_hexes("railroad", crew(c("railroad", "railroad"))), 1)
  expect_equal(work_hexes("rebuild railroad", crew("engineer company")), 3)
  expect_equal(work_stores("railroad", 2), 2)
  expect_true(rail_work_ok("unbuilt"))
  expect_false(rail_work_ok("unbuilt", next_to_railhead = FALSE))
  expect_false(rail_work_ok("unbuilt", enemy_occupied = TRUE))
  expect_false(rail_work_ok("unbuilt", line = "Benghazi-Barce"))
  game <- game_new(rail_map(), strict = FALSE) |> railway_men("10th NZ RR Construction Coy", "C2102") |> railway_men("13th NZ RR Construction Coy", "C2102")
  both <- c("10th NZ RR Construction Coy", "13th NZ RR Construction Coy")
  work <- begin_construction(game, "railroad", both, "C2103")
  expect_equal(work$projects$needed, 1)
  done <- progress_construction(work)
  expect_equal(route_between(done$map, "C2102", "C2103"), "railroad")
  expect_true("24.62" %in% done$log$case)
  skip_ahead <- game |> edit_unit("10th NZ RR Construction Coy", hex = "C2103") |> edit_unit("13th NZ RR Construction Coy", hex = "C2103")
  expect_error(begin_construction(skip_ahead, "railroad", both, "C2104"), class = "rule_violation")
  expect_error(begin_construction(game |> sappers(hex = "C2102"), "railroad", "RE", "C2103"), class = "rule_violation")
  held <- game |> add_custom_unit("Foot", "Italian", "C2103", strength_of("s", 6, "Italian"))
  expect_error(begin_construction(held, "railroad", both, "C2103"), class = "rule_violation")
})

test_that("24.63, 24.66: railroad hexes are destroyed and rebuilt", {
  game <- game_new(rail_map(), strict = FALSE) |> sappers(hex = "C2101")
  torn <- begin_construction(game, "destroy railroad", "RE") |> progress_construction()
  expect_true("destroyed railroad" %in% torn$works$kind)
  expect_true("24.66" %in% torn$log$case)
  expect_error(begin_construction(torn, "destroy railroad", "RE"), class = "rule_violation")
  mended <- begin_construction(torn, "rebuild railroad", "RE", "C2101") |> progress_construction()
  expect_false("destroyed railroad" %in% mended$works$kind)
  expect_error(begin_construction(mended, "rebuild railroad", "RE", "C2101"), class = "rule_violation")
  off <- game_new(example_map(), strict = FALSE) |> sappers(hex = "C2105")
  expect_error(begin_construction(off, "destroy railroad", "RE"), class = "rule_violation")
})

test_that("24.72, 24.73, 24.74, 24.76 to 24.78: air facilities", {
  crew <- function(kind, nation = "Commonwealth") tibble::tibble(kind = kind, nation = nation, toe = 1)
  expect_true(construction_crew_ok("airfield", crew("engineer battalion", "German")))
  expect_false(construction_crew_ok("airfield", crew("engineer company")))
  expect_true(construction_crew_ok("airfield", crew("sgsu")))
  expect_false(construction_crew_ok("airfield", crew("sgsu", "German")))
  expect_true(construction_crew_ok("landing strip", crew("sgsu", "German")))
  expect_true(construction_site_ok("airfield", "desert"))
  expect_false(construction_site_ok("airfield", "mountain"))
  expect_false(construction_site_ok("airfield", "clear", enemy_zoc = TRUE))
  expect_true(construction_site_ok("flying boat basin", "mountain", coastal = TRUE))
  expect_false(construction_site_ok("alighting area", "clear", coastal = FALSE))
  expect_true(air_facility_printed("E1829"))
  expect_false(air_facility_printed("C4807"))
  expect_equal(air_facility_rebuild("airfield"), "rebuild airfield")
  expect_equal(air_facility_rebuild("landing strip"), "landing strip")
  game <- build_game() |> begin_construction("landing strip", "RE") |> progress_construction()
  expect_true("landing strip" %in% game$works$kind)
  expect_error(begin_construction(build_game(), "rebuild airfield", "RE"), class = "rule_violation")
  company <- game_new(example_map(), strict = FALSE) |> sappers(stacking = 0)
  expect_error(begin_construction(company, "airfield", "RE"), class = "rule_violation")
})

test_that("24.81 to 24.88: temporary repair facilities", {
  expect_true(construction_site_ok("temporary repair facility", "clear", place = "village"))
  expect_false(construction_site_ok("temporary repair facility", "clear"))
  expect_false(construction_site_ok("temporary repair facility", "clear", place = "village", enemy_zoc = TRUE))
  expect_true(construction_site_ok("dismantle repair facility", "clear", place = "village", enemy_zoc = TRUE, existing = "temporary repair facility"))
  expect_true(repair_facility_limit_ok(1))
  expect_false(repair_facility_limit_ok(2))
  game <- game_new(example_map(), strict = FALSE) |> sappers(hex = "C2006")
  expect_error(begin_construction(build_game(), "temporary repair facility", "RE"), class = "rule_violation")
  work <- begin_construction(game, "temporary repair facility", "RE")
  built <- work
  for (i in seq_len(work$projects$needed)) built <- progress_construction(built)
  expect_true("temporary repair facility" %in% built$works$kind)
  expect_true("24.83" %in% built$log$case)
  full <- game
  full$works <- tibble::tibble(hex = c("C2001", "C2010"), kind = "temporary repair facility", level = 1, max_level = 1, side = "commonwealth")
  expect_error(begin_construction(full, "temporary repair facility", "RE"), class = "rule_violation")
  taking_down <- begin_construction(built, "dismantle repair facility", "RE")
  taking_down$vehicles <- tibble::tibble(hex = "C2006", nation = "Commonwealth", model = "Matilda Mk.II", status = "broken down", toe = 2,
                                         towed_stage = FALSE, towed_phase = FALSE)
  expect_error(repair_hex(taking_down, "C2006", rolls = 1), class = "rule_violation")
  gone <- progress_construction(taking_down)
  expect_false("temporary repair facility" %in% gone$works$kind)
  expect_equal(c(stock(gone, "C2006")$stores, stock(gone, "C2006")$fuel), c(120, 25))
  expect_true("24.86" %in% gone$log$case)
  expect_error(begin_construction(gone, "dismantle repair facility", "RE"), class = "rule_violation")
})

test_that("24.84: the repair facility of a city waits for the city level", {
  city <- game_new(example_map(), strict = FALSE) |> sappers(hex = "C2001")
  city$works <- tibble::tibble(hex = "C2001", kind = "fortification", level = 1, max_level = 2, side = "commonwealth")
  expect_error(begin_construction(city, "rebuild repair facility", "RE"), class = "rule_violation")
  city$works$level <- 2
  expect_equal(nrow(begin_construction(city, "rebuild repair facility", "RE")$projects), 1)
})

test_that("24.9: a dump is built with build_dump, not as a project", {
  expect_error(begin_construction(build_game(), "dump", "RE"), class = "rule_violation")
  expect_equal(construction_plan("dump")$cp, 3)
})

test_that("22.34: a facility of either kind in a city that lost levels repairs less", {
  expect_equal(repair("tank", place = "temporary", toe = 20, roll = 1, city_levels_lost = 1), repair("tank", place = "temporary", toe = 20, roll = 2))
  expect_equal(repair("tank", place = "major", toe = 20, roll = 1, city_levels_lost = 3), repair("tank", place = "major", toe = 20, roll = 3))
  expect_equal(repair("tank", place = "temporary", toe = 20, roll = 6, city_levels_lost = 2)$repaired, 2)
})

test_that("24.11, 24.32: work of the stage is finished at the start of the next construction segment", {
  key <- function(game) current_step(game)$key
  onward <- function(game, to) {
    game <- advance(game)
    while (key(game) != to) game <- advance(game)
    game
  }
  game <- build_game()
  if (key(game) != "construction") game <- onward(game, "construction")
  game$weather <- list(kind = "normal", sections = LETTERS[1:5])
  night <- begin_construction(game, "minefield", "RE") |> onward("stage end")
  expect_equal(night$projects$done, 1)
  expect_false("minefield" %in% night$works$kind)
  morning <- onward(night, "construction")
  expect_equal(nrow(morning$projects), 0)
  expect_true("minefield" %in% morning$works$kind)
})
