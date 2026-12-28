#' Rules, errata and charts
#'
#' `rule()` returns numbered cases with everything recorded about them. A section
#' number returns the whole section, a case its sub-cases too. `rule_errata()`
#' returns the 1979 errata and the rulebook's own addenda for a case. `chart()`
#' returns a chart as it was printed.
#'
#' @param id Case or section number, such as `"15.4"` or `"15"`, or a chart number.
#' @param exact Return only the case itself.
#'
#' @returns `rule()` and `rule_errata()` return a tibble, `chart()` a list.
#' @family rulebook
#' @export
#' @examples
#' rule("15.4")
#' rule_errata("8.17")
#' chart("15.89")$rows[[1]]
rule <- function(id = "1", exact = FALSE) {
  if (exact) return(filter(rules, .data$id == .env$id))
  if (!str_detect(id, "\\.")) return(filter(rules, .data$section == as.integer(.env$id)))
  stem <- str_remove(id, "0$")
  if (str_detect(id, "\\.0$")) return(filter(rules, .data$id == .env$id))
  filter(rules, str_starts(.data$id, stringr::fixed(stem)))
}

#' @rdname rule
#' @export
rule_errata <- function(id = "8.17") {
  bind_rows(
    errata |> mutate(source = "errata 1979"),
    addenda |> mutate(source = "rulebook addenda")
  ) |>
    filter(.data$id == .env$id)
}

#' @rdname rule
#' @export
chart <- function(id = "8.37") {
  id <- coalesce(chart_aliases$chart[match(id, chart_aliases$alias)], id)
  if (!id %in% names(charts)) abort(paste0("There is no chart ", id, "."))
  charts[[id]]
}

rule_violation <- function(case, message) {
  abort(paste0("[", case, "] ", message), class = "rule_violation", case = case)
}

require_rule <- function(ok, case, message) {
  if (!isTRUE(all(ok))) rule_violation(case, message)
  invisible(TRUE)
}

#' Look up a chart
#'
#' `chart_column()` finds the column that a value falls in and shifts it.
#' `chart_result()` reads the cell for a roll. Shifts are in columns, negative to
#' the left. With `clamp = FALSE` a shift past the first column gives `0`, which
#' stands for no effect. With `check = TRUE`, and where every cell of the part is
#' keyed by two dice read as tens and units, `chart_result()` stops with an error
#' of class `invalid_roll` for a roll that is no such value, such as 37 or 70.
#' Without it such a roll is read in the band it falls in or gives `NA`.
#'
#' @param chart Chart number.
#' @param value Value that selects the column.
#' @param shift Columns to shift.
#' @param clamp Whether to stop at the first column.
#' @param part Part of the chart, see `chart_results$part`.
#' @param column Column number.
#' @param roll Dice roll.
#' @param check Whether to refuse a roll that two dice read as tens and units
#'   cannot give.
#'
#' @returns `chart_column()` returns column numbers, `chart_result()` a character
#'   vector with `NA` where the chart has no entry.
#' @family dice and charts
#' @export
#' @examples
#' chart_column("12.6", 12, shift = -2)
#' chart_result("12.6", "infantry", 4, 65)
chart_column <- function(chart = "12.6", value = 1, shift = 0, clamp = FALSE) {
  columns <- pick_rows(chart_columns, which(chart_columns$chart == chart))
  base <- map_int(value, \(v) {
    hit <- columns$column[columns$from <= v & columns$to >= v]
    if (length(hit) == 0) 0L else hit[[1]]
  })
  shifted <- pmin(base + shift, max(columns$column))
  lowest <- if (clamp) 1 else 0
  if_else(base == 0L, 0, pmax(shifted, lowest))
}

#' @rdname chart_column
#' @export
chart_result <- function(chart = "12.6", part = "infantry", column = 1, roll = roll_d66(), check = FALSE) {
  cells <- pick_rows(chart_results, which(chart_results$chart == chart & chart_results$part == part))
  ends <- c(cells$low, cells$high)
  ends <- ends[is.finite(ends)]
  if (check && length(ends) > 0 && all(is_d66(ends)) && !all(is_d66(roll) | is.na(roll))) {
    abort(paste0("Chart ", chart, " (", part, ") is read with two dice as tens and units, 11 to 66; ",
                 paste(unique(roll[!is_d66(roll) & !is.na(roll)]), collapse = ", "), " is not such a roll."),
          class = "invalid_roll")
  }
  map2_chr(column, roll, \(k, r) {
    hit <- cells$result[cells$column == k & cells$low <= r & cells$high >= r]
    if (length(hit) == 0) NA_character_ else hit[[1]]
  })
}

is_d66 <- function(x) !is.na(x) & x == floor(x) & (x %/% 10) %in% 1:6 & (x %% 10) %in% 1:6

#' Rulings on open points
#'
#' Where the rulebook contradicts itself, the package follows the reading that the
#' documentation supports best and records it in [open_points] with its evidence.
#' Every such reading can be changed. `rulings()` lists the points with their
#' options, `set_rulings()` records other choices in a game and `ruling()` returns
#' the choice in force. `local_rulings()` puts choices in force until the calling
#' function ends, which is how the rule functions that take no game are tried
#' with another reading. Given a game, it puts exactly the choices of that game
#' in force: a function that takes a game plays by the rulings the game records
#' and by no others. A function that reaches a point without a reading stops
#' with an error of class `ruling_needed`. A point may have readings and no
#' default: that is so where the documentation supports none of them, and
#' `rulings(open = TRUE)` lists those points.
#'
#' Every choice has a `standing`, so that a reading that is not the print's is
#' never taken for one: `print` (an erratum, a chart value or the wording of a
#' case settles the point), `print-inferred` (settled by the order of authority),
#' `own-fill` (the print settles nothing and the package follows the literal
#' wording), `alternative` (another reading that the print bears, which the
#' package does not follow), `print-open` (a reading at a point that the print
#' leaves open) and `none`. `held_by` names the other sources that decide for the
#' choice, from [rule_holders], and `label` puts standing and sources in words.
#' `effect` is `code` where a function reads the point and `none` where none
#' does: at such a point the package plays its default whatever is chosen, and
#' the label of another choice says so.
#'
#' @param state A game, or `NULL` for the readings of the package.
#' @param ... Named choices such as `F13 = "A"`. Where the ruling is a number,
#'   give the number.
#' @param flag Name of the point.
#' @param open Return only points without a choice.
#' @param choices A game or a named list of choices.
#' @param frame The environment whose end restores the previous choices.
#'
#' @returns `rulings()` returns a tibble, `set_rulings()` the game, `ruling()` the
#'   choice and `local_rulings()` the previous choices, invisibly.
#' @family rulebook
#' @export
#' @examples
#' rulings()[, c("flag", "question", "choice", "status")]
#' game <- set_rulings(game_new(), F13 = "A")
#' rulings(game)$choice[rulings(game)$flag == "F13"]
#' ruling("F13")
#' with_a <- function() {
#'   local_rulings(list(F108 = "A"))
#'   may_abort(maneuver = 45, best_enemy = 30, enemy_fighters = 6)
#' }
#' with_a()
rulings <- function(state = NULL, open = FALSE) {
  chosen <- if (is.null(state)) active_rulings() else as.list(state$rulings)
  out <- open_points |>
    filter(!is.na(.data$question)) |>
    mutate(choice = map2_chr(.data$flag, .data$default, \(f, d) as.character(chosen[[f]] %||% d))) |>
    label_rulings()
  if (open) filter(out, is.na(.data$choice)) else out
}

standing_labels <- c(
  print = "Print", "print-inferred" = "Print, our reading", "own-fill" = "Sandfront fill", alternative = "Other reading of the print",
  "print-open" = "Not settled by the print", variant = "Variant", "optional-print" = "Optional (print)", none = "No reading chosen"
)

label_rulings <- function(table) {
  valued <- table$flag %in% rule_points$flag[rule_points$kind == "value"]
  key <- if_else(valued, "value", table$choice)
  standing <- rule_readings$standing[match(paste(table$flag, key), paste(rule_readings$flag, rule_readings$reading))]
  changed <- !is.na(table$choice) & (is.na(table$default) | table$choice != table$default)
  standing[valued & changed] <- "alternative"
  standing[is.na(table$choice)] <- "none"
  holds <- filter(rule_holders, .data$role == "decides", !.data$source %in% c("spi-1979", "sandfront"))
  held <- map2_chr(table$flag, key, \(f, k) {
    at <- match(holds$source[holds$flag == f & holds$reading %in% k], rule_sources$source)
    if (length(at) == 0) NA_character_ else paste(paste0(rule_sources$name[at], ", ", rule_sources$edition[at]), collapse = "; ")
  })
  label <- unname(standing_labels[standing])
  named <- !is.na(held) & !standing %in% c("print", "print-inferred")
  label[named] <- paste0(label[named], ": ", held[named])
  effect <- rule_points$effect[match(table$flag, rule_points$flag)]
  unplayed <- effect == "none" & changed
  label[unplayed] <- paste0(label[unplayed], " (not played: no function reads this point)")
  mutate(table, standing = standing, held_by = held, effect = effect, label = label)
}

#' @rdname rulings
#' @export
set_rulings <- function(state, ...) {
  choices <- list(...)
  known <- filter(open_points, !is.na(.data$question))
  unknown <- setdiff(names(choices), known$flag)
  if (length(unknown) > 0) abort(paste0("Not an open point: ", paste(unknown, collapse = ", "), "."), class = "unknown_ruling")
  iwalk(choices, \(choice, name) {
    row <- filter(known, .data$flag == name)
    letters_ok <- c("A", "B", "C")[!is.na(c(row$a, row$b, row$c))]
    if (length(letters_ok) > 1 && !choice %in% letters_ok) {
      abort(paste0(name, " takes one of ", paste(letters_ok, collapse = ", "), "."), class = "unknown_ruling")
    }
  })
  state$rulings <- utils::modifyList(as.list(state$rulings), choices)
  state
}

#' @rdname rulings
#' @export
ruling <- function(flag = "F9") {
  defaults <- default_rulings()
  if (!flag %in% names(defaults)) abort(paste0("There is no open point ", flag, "."), class = "unknown_ruling")
  choice <- as.character(active_rulings()[[flag]] %||% defaults[[flag]])
  if (!is.na(choice)) return(choice)
  row <- filter(open_points, .data$flag == .env$flag, !is.na(.data$question))
  options <- c(A = row$a, B = row$b, C = row$c)
  options <- options[!is.na(options)]
  abort(
    c(paste0("Ruling ", flag, " is needed: ", row$question),
      set_names(paste0(names(options), ": ", options), rep("*", length(options))),
      i = paste0("Set it with set_rulings(state, ", flag, " = ...).")),
    class = "ruling_needed", flag = flag
  )
}

ruling_store <- new.env(parent = emptyenv())

played_readings <- function() {
  if (is.null(ruling_store$played)) ruling_store$played <- set_names(coalesce(rule_points$default, rule_points$played_as), rule_points$flag)
  ruling_store$played
}

played_reading <- function(flag) as.character(active_rulings()[[flag]] %||% played_readings()[[flag]])

default_rulings <- function() {
  if (is.null(ruling_store$defaults)) ruling_store$defaults <- set_names(rule_points$default, rule_points$flag)
  ruling_store$defaults
}

#' Versions of the game
#'
#' A version is the print of 1979 with its errata, or that print as another
#' edition or table reads it: a named set of readings of open points, each with
#' the source that holds it. `versions()` lists them with what they change:
#' `readings` counts the points at which the version departs from the print and
#' `played` those of them that a function reads, so that a game shows them.
#' `version_rulings()` gives the readings of one version as [set_rulings()] takes
#' them. [game_new()], [scenario_game()] and [simulate_game()] take `version`; a
#' game records it and its rulings carry the readings, on top of which single
#' rulings may be set.
#'
#' @param version Name of a version, see `versions()`.
#'
#' @returns `versions()` a tibble, `version_rulings()` a named list.
#' @family rulebook
#' @export
#' @examples
#' versions()
#' version_rulings("vassal-2.1.0")
#' rulings(game_new(version = "vassal-2.1.0"))[rulings()$flag == "F130", c("choice", "label")]
versions <- function() {
  changes <- left_join(version_readings, select(rule_points, "flag", "effect"), by = "flag")
  rule_versions |>
    mutate(readings = map_int(.data$version, \(v) sum(changes$version == v)),
           played = map_int(.data$version, \(v) sum(changes$version == v & changes$effect == "code")),
           cells = map_int(.data$version, \(v) sum(version_overlays$version == v)))
}

#' @rdname versions
#' @export
version_rulings <- function(version = "spi-1979") {
  if (!version %in% rule_versions$version) abort(paste0("There is no version ", version, "."), class = "unknown_version")
  mine <- filter(version_readings, .data$version == .env$version)
  if (nrow(mine) == 0) return(list())
  as.list(set_names(mine$reading, mine$flag))
}

#' @rdname rulings
#' @export
local_rulings <- function(choices = list(), frame = parent.frame()) {
  active <- active_rulings()
  if (inherits(choices, "sandfront_game")) {
    own <- as.list(choices$rulings)
    version <- choices$version %||% "spi-1979"
    if (identical(active, own) && identical(active_version(), version)) return(invisible(active))
    rlang::local_options(sandfront.rulings = own, sandfront.version = version, .frame = frame)
    return(invisible(active))
  }
  if (length(choices) == 0 || identical(active[names(choices)], as.list(choices))) return(invisible(active))
  rlang::local_options(sandfront.rulings = utils::modifyList(active, as.list(choices)), .frame = frame)
}

active_rulings <- function() as.list(getOption("sandfront.rulings", list()))

active_version <- function() getOption("sandfront.version", "spi-1979")

# The tables in which a version may differ from the print, each with a column `key`. A function that reads one of
# them takes it from tab(), which lays the cells of the version in force over the base (version_overlays).
version_tables <- function() {
  list(box_flak = tibble(key = names(box_flak), points = unname(box_flak)),
       port_start = tibble(key = paste("Tobruk", 1:2), level = unname(tobruk_levels[[default_rulings()[["F69"]]]])),
       set_up = set_up_places(),
       sgsu_cpa = tibble(key = names(sgsu_allowances), cpa = unname(sgsu_allowances)),
       track_events = track_events,
       arrivals = printed_arrivals(),
       stacking = tibble(key = as.character(order_of_battle$unit_id), points = order_of_battle$stacking_points),
       training_box = tibble(key = "axis", box = "Tripoli"))
}

overlay_store <- new.env(parent = emptyenv())

tab <- function(name) {
  version <- active_version()
  slot <- paste(version, name)
  if (is.null(overlay_store[[slot]])) {
    overlay_store[[slot]] <- overlaid(version_tables()[[name]], filter(version_overlays, .data$version == .env$version, .data$table == .env$name))
  }
  overlay_store[[slot]]
}

# A cell is laid over the base only while the base still holds the value the overlay was written against.
overlaid <- function(base, cells) {
  for (i in seq_len(nrow(cells))) {
    row <- match(cells$key[i], base$key)
    now <- base[[cells$column[i]]][row]
    if (is.na(row) || !identical(as.character(now), cells$base_value[i])) {
      abort(paste0("Version ", cells$version[i], " changes ", cells$table[i], " ", cells$key[i], " from ", cells$base_value[i], ", which the table does not hold."),
            class = "stale_overlay")
    }
    base[[cells$column[i]]][row] <- if (is.numeric(now)) as.numeric(cells$value[i]) else cells$value[i]
  }
  base
}

version_cells <- function(version = "spi-1979") {
  mine <- filter(version_overlays, .data$version == .env$version)
  set_names(mine$value, paste(mine$table, mine$key, mine$column, sep = "/"))
}

resolved_rulings <- function(state, played = FALSE) {
  table <- rulings(state)
  if (played) table <- filter(table, .data$effect == "code")
  set_names(table$choice, table$flag)
}

rules_hash <- function(resolved, cells = character()) {
  resolved <- c(resolved, cells)
  path <- tempfile()
  on.exit(unlink(path))
  link <- file(path, "wb")
  writeLines(sort(paste0(names(resolved), "=", resolved)), link, sep = "\n")
  close(link)
  unname(tools::md5sum(path))
}

#' Rule coverage
#'
#' `coverage()` shows which functions carry out a rule case, from the case numbers
#' written in their documentation and code. `coverage_ledger()` does the same for
#' every printed sentence of [sentences]: a sentence that states a rule is `cited`
#' when a function names its case and `open` when none does.
#'
#' @param id Case or section number. `NULL` returns everything.
#'
#' @returns A tibble.
#' @family rulebook
#' @export
#' @examples
#' coverage("15.4")
#' dplyr::count(coverage_ledger("15"), disposition)
coverage <- function(id = NULL) {
  if (is.null(id)) return(rule_coverage)
  semi_join(rule_coverage, rule(id), by = "id")
}

#' @rdname coverage
#' @export
coverage_ledger <- function(id = NULL) {
  if (is.null(id)) return(sentences)
  semi_join(sentences, rule(id), by = c("rule_id" = "id"))
}
