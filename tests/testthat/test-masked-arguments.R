# Inside filter() a bare `side` is the column of the table, not the argument of the function around it.
# The comparison is then true for every row, or an if () stops the game with "the condition has length > 1".

masked_arguments <- function(code, columns, arguments = character(), verbs = c("filter", "mutate", "summarise", "arrange", "transmute")) {
  bare <- function(x) {
    if (is.name(x)) return(intersect(as.character(x), intersect(columns, arguments)))
    if (!is.call(x) || as.character(x[[1]])[1] %in% c("$", "function")) return(character())
    unlist(lapply(as.list(x)[-1], \(part) if (identical(part, quote(expr = ))) character() else bare(part)))
  }
  if (is.pairlist(code)) return(unlist(lapply(as.list(code), \(part) if (identical(part, quote(expr = ))) character() else masked_arguments(part, columns, arguments))))
  if (!is.call(code)) return(character())
  if (identical(code[[1]], as.name("function"))) arguments <- union(arguments, names(code[[2]]))
  found <- if (is.name(code[[1]]) && as.character(code[[1]]) %in% verbs && length(code) > 2 && length(unlist(lapply(as.list(code)[-(1:2)], bare))) > 0) deparse1(code)
  c(found, unlist(lapply(as.list(code), \(part) if (identical(part, quote(expr = ))) character() else masked_arguments(part, columns, arguments))))
}

test_that("no table verb reads a column where the argument of the same name is meant", {
  expect_length(masked_arguments(quote(function(units, side) filter(units, .data$side == side)), "side"), 1)
  expect_length(masked_arguments(quote(function(units, side) filter(units, .data$side == .env$side)), "side"), 0)
  space <- asNamespace("sandfront")
  functions <- c(Filter(is.function, as.list(space)), space$random_orders, space$setup_orders)
  found <- lapply(functions, \(f) masked_arguments(body(f), c("side", "hex", "unit_id", "nation", "kind", "turn", "stage"), names(formals(f))))
  expect_identical(as.character(unique(unlist(found))), character())
})

test_that("the simulated player gives anti-tank points to a unit of either side", {
  for (side in c("axis", "commonwealth")) {
    nation <- if (side == "axis") "German" else "Commonwealth"
    game <- game_new(example_map(), strict = FALSE) |>
      add_custom_unit("Unit", nation, "C4807", strength_of("m", 6, nation)) |>
      add_custom_unit("Guns", nation, "C4807", strength_of("m", 6, nation), category = "replacement", stacking = 0)
    game$units$training[2] <- 99
    game$units$headquarters[1] <- side == "axis"
    game$units$category[1] <- "infantry"
    game$strength$class[game$strength$unit_id == game$units$unit_id[2]] <- "anti-tank"
    game$clock$turn <- 80
    orders <- sandfront:::random_orders$augment_anti_tank(game, side)
    expect_length(orders, 1)
  }
})
