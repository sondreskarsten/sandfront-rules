# A column that no function reads is easily taken for a rule that the game applies. Each one is listed in
# unread_columns.csv with what is known about it. A new column without a reader fails here.

test_that("every column of the rules data is read by a function or listed with its reason", {
  skip_if_not_installed("codetools")
  space <- asNamespace("sandfront")
  seen <- new.env()
  seen$words <- character()
  walker <- codetools::makeCodeWalker(
    handler = \(v, w) NULL,
    call = \(e, w) for (part in as.list(e)) if (!missing(part)) codetools::walkCode(part, w),
    leaf = \(e, w) if (is.symbol(e) || is.character(e)) seen$words <- union(seen$words, as.character(e))
  )
  everything <- mget(ls(space), space)
  functions <- c(Filter(is.function, everything), unlist(Filter(\(x) is.list(x) && !is.data.frame(x) && all(vapply(x, is.function, NA)), everything)))
  for (one in functions) {
    codetools::walkCode(body(one), walker)
    for (default in as.list(formals(one))) if (!missing(default)) codetools::walkCode(default, walker)
  }
  tables <- c("order_of_battle", "weapons", "aircraft", "unit_types", "reinforcements", "formation_moves", "terrain", "chart_columns",
              "chart_results", "locations", "map_hexes", "map_sides", "map_routes", "sequence_steps")
  unread <- unlist(lapply(tables, \(table) {
    columns <- setdiff(names(space[[table]] %||% getExportedValue("sandfront", table)), seen$words)
    if (length(columns) == 0) character() else paste(table, columns)
  }))
  listed <- utils::read.csv(test_path("unread_columns.csv"))
  expect_identical(setdiff(unread, paste(listed$table, listed$column)), character(), label = "columns that no function reads and the list does not have")
  expect_identical(setdiff(paste(listed$table, listed$column), unread), character(), label = "listed columns that a function reads now")
  expect_true(all(nzchar(listed$why)))
})
