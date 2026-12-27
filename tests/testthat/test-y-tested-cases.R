# A rule counts as built when a test holds a function to it. A case is tested when a test names it in its title
# or expects a rule violation with its number. The others stand in untested_cases.csv with the reason, or with the
# case (`see`) whose test holds the same rule; "partly" when that test holds only a part of it,
# "overruled" when the case contradicts it and the ruling follows the other. "not built" is a gap that is known.
between_cases <- function(text, ids) {
  parts <- str_extract_all(text, "\\d{1,2}\\.\\d{1,2}(\\s*(to|-)\\s*\\d{1,2}\\.\\d{1,2})?")[[1]]
  map(parts, \(part) {
    ends <- str_extract_all(part, "\\d{1,2}\\.\\d{1,2}")[[1]]
    at <- match(ends, ids)
    if (length(ends) == 1 || anyNA(at) || at[2] < at[1]) return(ends)
    between <- ids[at[1]:at[2]]
    between[nchar(between) >= min(nchar(ends))]
  }) |> unlist()
}

tested_cases <- function(path = ".") {
  lines <- list.files(path, "^test.*[.]R$", full.names = TRUE) |> map(readLines, warn = FALSE) |> unlist()
  titles <- str_match(lines, "^\\s*test_that\\(\\s*\"(.*)\"\\s*,")[, 2]
  expected <- str_extract_all(lines[str_detect(lines, "case_of|rule_violation|\\$case|game_log")], "(?<=\")\\d{1,2}\\.\\d{1,2}(?=\")")
  unique(c(unlist(map(titles[!is.na(titles)], between_cases, unique(sandfront::sentences$rule_id))), unlist(expected)))
}

rule_cases <- function() {
  held <- filter(sandfront::sentences, .data$kind == "rule", !str_detect(.data$rule_id, "ADD"))
  unique(held$rule_id)
}

listed <- read.csv(test_path("untested_cases.csv"), colClasses = "character")

test_that("every rule case has a test under its number, or a reason why it has none", {
  expect_equal(setdiff(rule_cases(), c(tested_cases(test_path()), listed$case)), character())
})

test_that("the list of cases without a test has no stale row", {
  expect_equal(intersect(listed$case, tested_cases(test_path())), character())
  expect_equal(setdiff(listed$case, rule_cases()), character())
  expect_equal(anyDuplicated(listed$case), 0)
  expect_setequal(listed$reason, c("chart", "counters and records", "description", "heading", "no order does it", "not built", "nothing is forbidden", "overruled", "partly", "same as"))
})

test_that("a case that is the same as another points to one that has a test", {
  same <- listed$reason %in% c("overruled", "partly", "same as")
  expect_equal(setdiff(listed$see[same], tested_cases(test_path())), character())
  expect_true(all(listed$see[!same] == ""))
})
