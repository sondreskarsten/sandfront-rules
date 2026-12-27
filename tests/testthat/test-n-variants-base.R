# The base of the game is the print and its errata. These tests fail when a reading from any other source becomes a default.

test_that("every default is held by the print, or by the package where the print settles nothing", {
  asked <- rule_points
  chosen <- dplyr::filter(rule_readings, standing %in% c("print", "print-inferred", "own-fill"))
  expect_setequal(chosen$flag, asked$flag[!is.na(asked$default)])
  expect_false(any(duplicated(chosen$flag)))
  deciding <- dplyr::inner_join(chosen, dplyr::filter(rule_holders, role == "decides"), by = c("flag", "reading"))
  authority <- rule_sources$authority[match(deciding$source, rule_sources$source)]
  settled <- deciding$standing %in% c("print", "print-inferred")
  expect_true(all(tapply(authority[settled] == "base", deciding$flag[settled], any)))
  expect_true(all(tapply(authority[!settled] == "fill", deciding$flag[!settled], any)))
  expect_setequal(deciding$flag, chosen$flag)
})

test_that("a point that the print leaves open has no reading with the standing of the print", {
  open <- rule_points$flag[rule_points$status %in% c("ruling needed", "unverifiable")]
  expect_true(all(rule_readings$standing[rule_readings$flag %in% open] %in% c("own-fill", "print-open")))
  closed <- rule_readings[!rule_readings$flag %in% open, ]
  expect_true(all(closed$standing %in% c("print", "print-inferred", "alternative")))
})

test_that("the rulings of the package are labelled by standing, and other sources are named", {
  base <- rulings()
  expect_true(all(base$standing %in% c("print", "print-inferred", "own-fill", "none")))
  expect_identical(base$standing == "none", is.na(base$choice))
  expect_match(base$held_by[base$flag == "F20"], "Living Rules")
  changed <- rulings(set_rulings(game_new(), F20 = "B", F26 = "40", F112 = "B"))
  expect_identical(changed$standing[match(c("F20", "F26", "F112"), changed$flag)], c("alternative", "alternative", "print-open"))
  expect_identical(changed$label[changed$flag == "F112"], "Not settled by the print")
})

test_that("every open point that a function asks for is in the catalogue, with every reading", {
  code <- unlist(lapply(ls(asNamespace("sandfront")), \(name) {
    object <- get(name, asNamespace("sandfront"))
    if (is.function(object)) deparse(object) else character()
  }))
  asked <- unique(unlist(regmatches(code, gregexpr('(?<=")F[0-9]+(?=")', code, perl = TRUE))))
  expect_gt(length(asked), 50)
  expect_identical(setdiff(asked, rule_points$flag), character())
  expect_setequal(rule_points$flag[rule_points$effect == "code"], asked)
  expect_identical(setdiff(rulings()$flag, rule_readings$flag), character())
})

test_that("the text files of the catalogue are the tables of the package", {
  for (name in c("points", "readings", "sources", "holders")) {
    file <- system.file("variants", paste0(name, ".csv"), package = "sandfront")
    stored <- utils::read.csv(file, na.strings = "", colClasses = "character")
    mine <- as.data.frame(lapply(get(paste0("rule_", name)), as.character))
    expect_identical(stored, mine, label = name)
  }
  expect_true(all(rule_holders$source %in% rule_sources$source))
})

test_that("a choice at a point that no function reads is labelled as not played and leaves the hash alone", {
  idle <- rule_points$flag[rule_points$effect == "none" & rule_points$kind == "reading" & rule_points$default %in% "A"][1]
  game <- do.call(set_rulings, c(list(game_new()), rlang::set_names(list("B"), idle)))
  expect_match(rulings(game)$label[rulings(game)$flag == idle], "not played")
  hash <- \(state) sandfront:::rules_hash(sandfront:::resolved_rulings(state, played = TRUE))
  expect_identical(hash(game), hash(game_new()))
  expect_false(identical(hash(set_rulings(game_new(), F16 = "B")), hash(game_new())))
})
