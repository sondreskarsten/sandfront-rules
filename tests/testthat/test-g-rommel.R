test_that("31.0: Rommel arrives with game-turn 20, stage 2", {
  row <- order_of_battle[order_of_battle$name == "Rommel", ]
  expect_equal(nrow(row), 1)
  expect_equal(c(row$arrives_turn, row$arrives_stage), c(20, 2))
})

test_that("31.0: Rommel waits to be placed in every scenario that starts after his arrival", {
  id <- order_of_battle$unit_id[order_of_battle$name == "Rommel"]
  waits <- \(name) id %in% unlist(scenario_game(name)$setup$units)
  expect_true(all(purrr::map_lgl(c("The Race for Tobruk", "Operation Crusader", "The Last Chance", "The Long Retreat"), waits)))
  expect_false(waits("Graziani's Offensive"))
})

test_that("31.0: Rommel starts with a German unit", {
  expect_equal(setup_area("with any German unit"), list(kind = "beside", nation = "German"))
})
