#' Hexes
#'
#' Hex names are a map section A to E and four digits: the first two count
#' northward and the last two eastward. Adjacent sections lie 33 hexes apart, so
#' `A4834` and `B4801` are the same hex. The geometry reproduces 179 of the 190
#' distances of chart 37.42; the other 11 are listed in the chart's own note.
#'
#' `hex_distance()` counts hexes, `hex_neighbours()` lists the six neighbours,
#' `hex_ring()` all hexes within a distance and `hexes_adjacent()` tests adjacency.
#' `hex_same()` tells whether two names are the same place.
#'
#' @param hex,from,to Hex names.
#' @param x,y Column and row on the joined map.
#' @param radius Distance in hexes.
#'
#' @returns `hex_xy()` a tibble with `x` and `y`, `hex_name()`, `hex_neighbours()`
#'   and `hex_ring()` hex names, `hex_distance()` numbers, the others logicals.
#' @family map
#' @export
#' @examples
#' hex_xy(c("C4807", "B4801"))
#' hex_name(x = 73, y = 48)
#' hex_distance("C4807", "C4321")
#' hex_neighbours("C4807")
#' hex_ring("C4807", radius = 1)
#' hexes_adjacent("C4807", "C4808")
#' hex_same("A4834", "B4801")
hex_xy <- function(hex = "C4807") tibble::new_tibble(list(x = hex_column(hex), y = hex_row(hex)), nrow = length(hex))

hex_column <- function(hex) 33 * (match(substr(hex, 1, 1), LETTERS) - 1) + as.integer(substr(hex, 4, 5))

hex_row <- function(hex) as.integer(substr(hex, 2, 3))

#' @rdname hex_xy
#' @export
hex_name <- function(x = 73, y = 48) {
  section <- pmin(pmax((x - 1) %/% 33, 0), 4)
  sprintf("%s%02d%02d", LETTERS[section + 1], as.integer(y), as.integer(x - 33 * section))
}

hex_slant <- function(hex) {
  y <- hex_row(hex)
  -hex_column(hex) - (y - y %% 2) / 2
}

#' @rdname hex_xy
#' @export
hex_distance <- function(from = "C4807", to = "C4321") {
  dq <- hex_row(from) - hex_row(to)
  dr <- hex_slant(from) - hex_slant(to)
  pmax(abs(dq), abs(dr), abs(dq + dr))
}

#' @rdname hex_xy
#' @export
hex_neighbours <- function(hex = "C4807") {
  column <- hex_column(hex)
  row <- hex_row(hex)
  step <- if (row %% 2 == 0) c(0, 1) else c(-1, 0)
  x <- column + c(1, step[2], step[1], -1, step[1], step[2])
  y <- row + c(0, 1, 1, 0, -1, -1)
  hex_name(x[y >= 0 & x >= 1], y[y >= 0 & x >= 1])
}

#' @rdname hex_xy
#' @export
hex_ring <- function(hex = "C4807", radius = 1) {
  column <- hex_column(hex)
  row <- hex_row(hex)
  x <- seq(max(1, column - radius), column + radius)
  y <- seq(max(0, row - radius), row + radius)
  names <- hex_name(rep(x, each = length(y)), rep(y, times = length(x)))
  names[hex_distance(rep(hex, length(names)), names) <= radius]
}

#' @rdname hex_xy
#' @export
hexes_adjacent <- function(from = "C4807", to = "C4808") hex_distance(from, to) == 1

#' @rdname hex_xy
#' @export
hex_same <- function(from = "A4834", to = "B4801") hex_distance(from, to) == 0

#' Printed distances
#'
#' `place_distance()` returns printed distances between places: by road (56.26),
#' over land (37.42), by air between boxes and bases (37.4), or from convoy lanes
#' (56.18). `off_map_stages()` gives the operations stages needed between the boxes
#' west of map A (8.89).
#'
#' @param from,to Place names as on the chart. For lanes, `from` is the lane number.
#' @param by One of `"road"`, `"land"`, `"air"` or `"lane"`.
#' @param cpa Capability point allowance of the moving unit.
#'
#' @returns A number, `NA` where the chart has no direct route.
#' @family map
#' @export
#' @examples
#' place_distance("Tobruk", "Cairo")
#' place_distance("Malta", "Sicily", by = "air")
#' off_map_stages("Tunis", "Tripoli", cpa = 20)
place_distance <- function(from = "Tobruk", to = "Cairo", by = c("road", "land", "air", "lane")) {
  by <- match.arg(by)
  if (by %in% c("road", "land")) {
    source <- charts[[if (by == "road") "56.26" else "37.42"]]
    places <- map_chr(source$places, \(p) if (is.list(p)) p$name else p)
    at <- sort(match(c(from, to), places))
    if (length(at) < 2) abort("Unknown place.")
    if (at[1] == at[2]) return(0)
    return(as.numeric(source$lower_triangle[[at[2]]][[at[1]]]))
  }
  if (by == "lane") {
    source <- charts[["56.18"]]
    row <- detect(source$rows, \(r) r[[1]] == from)
    return(as.numeric(row[[match(to, unlist(source$columns))]] %||% NA))
  }
  pairs <- charts[["37.4"]]$axis_north_africa
  hit <- detect(pairs, \(p) setequal(c(p[[1]], p[[2]]), c(from, to)))
  if (!is.null(hit)) return(as.numeric(hit[[3]]))
  sea <- charts[["37.4"]]$mediterranean
  read <- function(row_name, column_name) {
    row <- detect(sea$rows, \(r) r[[1]] == row_name)
    if (is.null(row) || !column_name %in% unlist(sea$columns)) return(NULL)
    row[[match(column_name, unlist(sea$columns))]]
  }
  value <- read(from, to) %||% read(to, from)
  if (is.null(value) || identical(value, "P")) NA_real_ else as.numeric(value)
}

#' @rdname place_distance
#' @export
off_map_stages <- function(from = "Tripoli", to = "Tripolitania", cpa = 20) {
  row <- detect(charts[["8.89"]]$rows, \(r) setequal(c(r[[1]], r[[2]]), c(from, to)))
  if (is.null(row)) return(NA_real_)
  as.numeric(row[[3]][[case_when(cpa >= 25 ~ 1L, cpa >= 15 ~ 2L, .default = 3L)]])
}
