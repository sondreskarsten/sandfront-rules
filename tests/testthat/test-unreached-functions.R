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
  used_by <- lapply(stats::setNames(functions, functions), \(name) intersect(codetools::findGlobals(space[[name]]), functions))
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

# The simulated games once skipped every step of logistics and air, and nothing failed.
test_that("a played game asks the player for every action in its step, in every step of the sequence", {
  skip_on_cran()
  asked <- new.env()
  asked$seen <- character()
  watch <- function(state, action, side) {
    asked$seen <- union(asked$seen, paste(current_step(state)$key, action))
    list()
  }
  for (name in c("Graziani's Offensive", "Full campaign")) {
    asked$seen <- character()
    run <- simulate_game(name, stages = 4, player = watch)
    plan <- game_actions()
    now <- plan$step %in% sequence_of_play(TRUE, TRUE)$key
    expect_identical(setdiff(paste(plan$step, plan$action)[now], asked$seen), character(), label = paste("orders never asked for in", name))
  }
})

test_that("every function that changes a game is played by the simulated player, called by another or listed", {
  space <- asNamespace("sandfront")
  exports <- Filter(\(name) is.function(space[[name]]) && identical(names(formals(space[[name]]))[1], "state"), getNamespaceExports("sandfront"))
  everything <- Filter(\(name) is.function(space[[name]]), ls(space))
  called <- unique(unlist(c(lapply(everything, \(name) setdiff(codetools::findGlobals(space[[name]]), name)), lapply(c(space$setup_orders, space$random_orders), codetools::findGlobals))))
  setup <- unlist(lapply(c(space$setup_orders, mget(everything, space)), \(part) {
    text <- paste(deparse(part), collapse = " ")
    regmatches(text, gregexpr("(?<=order_of\\(\")[a-z_]+", text, perl = TRUE))[[1]]
  }))
  idle <- sort(setdiff(exports, c(called, space$step_plan$action, setup)))
  listed <- utils::read.csv(test_path("unplayed_functions.csv"))
  expect_identical(setdiff(idle, listed$name), character(), label = "functions that nobody plays, calls or lists")
  expect_identical(setdiff(listed$name, idle), character(), label = "listed functions that are used now")
})

# Of two functions with one name the later file wins without a word, and the rule of the first is gone.
test_that("no function name is defined twice in the package", {
  files <- list.files(test_path("..", "..", "R"), "[.]R$", full.names = TRUE)
  skip_if(length(files) == 0, "no source files")
  lines <- unlist(lapply(files, readLines))
  names <- sub(" <- function.*", "", grep("^[A-Za-z_.0-9]+ <- function", lines, value = TRUE))
  expect_identical(names[duplicated(names)], character())
})
