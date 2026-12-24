# Round 2, data lane. These tests read the rebuilt datasets (Rscript data-raw/build.R).

point <- function(flag) open_points[open_points$flag == flag, ]

test_that("16.21, 48.0: F59 has its two readings and set_rulings() takes B (R2-L-25)", {
  row <- point("F59")
  expect_false(is.na(row$question))
  expect_match(row$a, "16.21", fixed = TRUE)
  expect_match(row$b, "48.0", fixed = TRUE)
  expect_equal(ruling("F59"), "A")
  game <- set_rulings(game_new(), F59 = "B")
  expect_equal(game$rulings$F59, "B")
  expect_equal(rulings(game)$choice[rulings(game)$flag == "F59"], "B")
  expect_error(set_rulings(game_new(), F59 = "C"), class = "unknown_ruling")
})

test_that("52.11, chart 52.7: F112 has readings and no default (X-V148)", {
  row <- point("F112")
  expect_true(is.na(row$default))
  expect_equal(row$status, "ruling needed")
  expect_false(anyNA(c(row$a, row$b, row$c)))
  expect_error(ruling("F112"), class = "ruling_needed")
  expect_true("F112" %in% rulings(open = TRUE)$flag)
  expect_no_error(set_rulings(game_new(), F112 = "A"))
})

test_that("12.44, 13.1: the default of F113 is the literal text, the detachment of 19.43 is reading C (X-V498)", {
  row <- point("F113")
  expect_equal(row$default, "A")
  expect_equal(row$status, "ruling needed")
  expect_match(row$a, "13.1#2", fixed = TRUE)
  expect_match(row$a, "12.44#2", fixed = TRUE)
  expect_no_match(row$a, "19.43", fixed = TRUE)
  expect_match(row$c, "19.43", fixed = TRUE)
  expect_no_error(set_rulings(game_new(), F113 = "C"))
})

test_that("26.23, 49.3, 20.72: defaults follow the order of authority (F125, F133, F129)", {
  expect_equal(point("F125")$default, "B")
  expect_match(point("F125")$basis, "26.23#3", fixed = TRUE)
  expect_equal(point("F133")$default, "B")
  expect_match(point("F133")$basis, "49.3#3", fixed = TRUE)
  expect_equal(point("F129")$default, "A")
  expect_match(point("F129")$basis, "20.63#2", fixed = TRUE)
  expect_match(point("F129")$basis, "20.72#2", fixed = TRUE)
})

test_that("46.0, 16.33, 8.7, 17.1, 4.44: status after the print was read again", {
  expect_equal(point("F114")$status, "ruling needed")
  expect_match(point("F114")$basis, "47.21#1", fixed = TRUE)
  expect_equal(point("F114")$default, "A")
  expect_equal(point("F126")$status, "inferred")
  expect_equal(point("F126")$default, "A")
  expect_equal(point("F135")$status, "verified")
  expect_equal(point("F124")$status, "ruling needed")
  expect_equal(point("F137")$status, "verified")
  expect_match(point("F137")$a, "chart 4.44", fixed = TRUE)
  expect_match(point("F139")$basis, "19.32", fixed = TRUE)
  expect_true(all(open_points$status %in% c("verified", "inferred", "unverifiable", "ruling needed", NA)))
})

test_that("59.2, 11.32: the errata rows are complete (V186, V472)", {
  toe <- errata[errata$id == "59.2", ]
  expect_match(toe$text, "table of organization and equipment", fixed = TRUE)
  expect_equal(toe$params[[1]]$Cp, "Corps")
  sign <- errata[errata$id == "11.32", ]
  expect_equal(sign$params[[1]]$line, 3)
  expect_equal(sign$params[[1]]$from, "+")
  expect_equal(sign$params[[1]]$to, "x")
  kept <- resolutions[resolutions$point == "11.32 erratum", ]
  expect_equal(nrow(kept), 1)
  expect_match(kept$basis, "11.33#1", fixed = TRUE)
  expect_match(kept$resolution, "divided by 10", fixed = TRUE)
  expect_equal(actual_points(24), 2)
})

test_that("4.44: the key of the aircraft charts names the classes that need no pilot (V340)", {
  key <- chart("4.44")$key
  expect_setequal(unlist(key$needs_pilot), c("fighter", "fighter-bomber"))
  expect_setequal(unlist(key$no_pilot), c("bomber", "flying boat", "transport", "reconnaissance"))
  expect_setequal(unique(aircraft$class), names(key$class_in_data))
  expect_equal(chart("38.38")$id, "38.37")
})

test_that("10.31, 60.34, 9.14: the open points asked for in round 1 are recorded from F143", {
  new <- open_points[open_points$flag %in% paste0("F", 143:159), ]
  expect_equal(nrow(new), 17)
  expect_false(anyNA(new$question))
  expect_false(anyNA(new$a))
  expect_false(anyNA(new$basis))
  expect_false(anyNA(new$status))
  open <- new[is.na(new$default), ]
  expect_true(all(open$status == "ruling needed"))
  expect_equal(point("F143")$default, "A")
  expect_equal(point("F157")$default, "A")
  expect_true(is.na(point("F158")$default))
  expect_match(point("F158")$basis, "C4507", fixed = TRUE)
  expect_no_error(set_rulings(game_new(), F158 = "B", F144 = "A"))
})

test_that("chart 12.6: chart_result(check = TRUE) refuses a roll that two dice cannot give (R2-L-28, V332)", {
  expect_error(chart_result("12.6", "infantry", 4, 37, check = TRUE), class = "invalid_roll")
  expect_error(chart_result("46.3", "other destroyed", 3, 70, check = TRUE), class = "invalid_roll")
  expect_equal(chart_result("12.6", "infantry", 4, 65, check = TRUE), chart_result("12.6", "infantry", 4, 65))
  expect_no_error(chart_result("15.79", "attacker captured", 5, 7, check = TRUE))
  expect_no_error(chart_result("12.6", "infantry", 4, 37))
})
