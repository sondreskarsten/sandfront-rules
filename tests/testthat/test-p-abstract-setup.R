test_that("59.62, 59.63, 59.65: a simulated game without logistics starts with its supply units and motorization points placed", {
  skip_on_cran()
  run <- simulate_game("Graziani's Offensive", stages = 0, seed = 1, logistics = FALSE, air = FALSE)
  pools <- run$game$setup_pools
  expect_equal(sum(pools$real + pools$dummy + pools$medium + pools$heavy), 0)
  expect_true("place_setup_supply_unit" %in% run$orders$action)
  expect_true(run$ok)
})
