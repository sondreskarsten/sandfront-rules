# A rule function that no function of the game uses is easily taken for a rule that the game applies, because
# its cases count as covered. Each one is listed in unreached_functions.csv with what is known about it:
#   applied      the game applies the case in another function, named in `where` (read, not run)
#   lookup       a table or an entry point for the user
#   open         the game does not apply the case
#   not checked  nobody has looked yet
# A new function without a caller fails here: use it in an action, or add a line that says why not.

test_that("every exported function that the game does not use is listed with its reason", {
  space <- asNamespace("sandfront")
  functions <- Filter(\(name) is.function(space[[name]]), ls(space))
  used_by <- lapply(stats::setNames(functions, functions), \(name) {
    intersect(c(all.names(body(space[[name]])), unlist(lapply(as.list(formals(space[[name]])), all.names))), functions)
  })
  reached <- Filter(\(name) identical(names(formals(space[[name]]))[1], "state"), functions)
  repeat {
    more <- setdiff(unlist(used_by[reached]), reached)
    if (length(more) == 0) break
    reached <- c(reached, more)
  }
  unreached <- sort(setdiff(intersect(getNamespaceExports("sandfront"), functions), reached))
  listed <- utils::read.csv(test_path("unreached_functions.csv"))
  expect_identical(setdiff(unreached, listed$name), character(), label = "functions that no action uses and the list does not have")
  expect_identical(setdiff(listed$name, unreached), character(), label = "listed functions that an action uses now")
  expect_true(all(listed$status %in% c("applied", "lookup", "open", "not checked")))
  named <- unique(unlist(regmatches(listed$where, gregexpr("[a-z_]+(?=\\(\\))", listed$where, perl = TRUE))))
  expect_identical(setdiff(named, functions), character())
})

test_that("every action of the players' plan exists, and every order builder has a step", {
  plan <- unique(sandfront:::step_plan$action)
  orders <- names(sandfront:::random_orders)
  expect_identical(setdiff(plan, orders), character())
  expect_identical(setdiff(orders, plan), character())
})
