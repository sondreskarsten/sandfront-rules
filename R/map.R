#' Maps
#'
#' A map is three tibbles. `printed_map()` builds the game map from [map_hexes],
#' [map_sides] and [map_routes], which were read from the scans of map sections A to
#' E. `example_map()` is a small invented map for examples and tests; it is not a
#' part of the game map.
#'
#' `hexes` needs `hex` and `terrain` (a hex terrain of chart 8.37) and may have
#' `place` (`"major city"`, `"village"`, `"bir"`, `"oasis"`), `name`, `coastal` and
#' `region`. `sides` lists hexsides: `from`, `to` and `feature`, one of `"ridge"`,
#' `"slope"`, `"escarpment"`, `"wadi"`, `"major river"`, `"minor river"`, `"sea"` or
#' `"lake"`. For slopes and escarpments `from` is the upper side. `routes` lists
#' connections between neighbouring hexes: `from`, `to`, `type` (`"road"`,
#' `"track"`, `"railroad"`, `"pipeline"`) and `state` (`"open"`, `"unbuilt"`,
#' `"destroyed"`).
#'
#' @param hexes,sides,routes Tibbles as described.
#' @param sections Map sections to include, any of `"A"` to `"E"`.
#' @param map A map.
#' @param hex,from,to Hex names.
#'
#' @returns `campaign_map()`, `printed_map()` and `example_map()` a map, `hex_terrain()` a character
#'   vector, `hexside()` a tibble of features and `route_between()` the best open
#'   route.
#' @family map
#' @export
#' @examples
#' map <- example_map()
#' hex_terrain(map, "C2003")
#' hexside(map, "C2004", "C2005")
#' tobruk <- printed_map("C")
#' hex_terrain(tobruk, "C4807")
#' route_between(map, "C2002", "C2003")
#' tiny <- campaign_map(
#'   tibble::tibble(hex = c("C2001", "C2002"), terrain = c("clear", "rough")),
#'   routes = tibble::tibble(from = "C2001", to = "C2002", type = "track")
#' )
#' tiny
#' route_between(tiny, "C2001", "C2002")
campaign_map <- function(hexes, sides = NULL, routes = NULL) {
  defaults <- list(place = NA_character_, name = NA_character_, coastal = FALSE, region = NA_character_)
  for (column in setdiff(names(defaults), names(hexes))) hexes[[column]] <- defaults[[column]]
  sides <- sides %||% tibble(from = character(), to = character(), feature = character())
  routes <- routes %||% tibble(from = character(), to = character(), type = character(), state = character())
  if (!"state" %in% names(routes)) routes$state <- "open"
  known <- filter(terrain, .data$kind == "hex")$terrain
  odd <- setdiff(hexes$terrain, known)
  if (length(odd) > 0) abort(paste0("Unknown terrain: ", paste(odd, collapse = ", "), "."))
  structure(
    list(
      hexes = hexes |> as_tibble() |> mutate(hex = hex_id(.data$hex)) |> distinct(.data$hex, .keep_all = TRUE),
      sides = sides |> as_tibble() |> mutate(from = hex_id(.data$from), to = hex_id(.data$to)),
      routes = routes |> as_tibble() |> mutate(from = hex_id(.data$from), to = hex_id(.data$to))
    ),
    class = "sandfront_map"
  )
}

hex_id <- function(hex) {
  if (length(hex) == 0) return(character())
  known <- grepl("^[A-E]\\d{2}(00|3[4-9]|[4-9]\\d)$", hex, perl = TRUE)
  out <- hex
  if (any(known)) out[known] <- hex_name(hex_column(hex[known]), hex_row(hex[known]))
  out
}

map_indexes <- new.env(parent = emptyenv())

map_index <- function(map) {
  kept <- map_indexes$kept
  for (i in seq_along(kept)) {
    index <- kept[[i]]
    if (identical(index$hexes, map$hexes) && identical(index$sides, map$sides) && identical(index$routes, map$routes)) {
      if (i > 1) map_indexes$kept <- c(kept[i], kept[-i])
      return(index)
    }
  }
  index <- index_map(map)
  map_indexes$kept <- head(c(list(index), kept), 4)
  index
}

index_map <- function(map) {
  lookup <- function(values, keys) list2env(set_names(as.list(values), keys), parent = emptyenv())
  hexes <- map$hexes$hex
  first <- which(!duplicated(hexes) & !is.na(hexes) & nzchar(hexes))
  sides <- map$sides
  sloped <- sides$feature %in% c("slope", "escarpment")
  joined <- !is.na(sides$from) & !is.na(sides$to)
  down <- which(joined)
  up <- which(joined & sides$from != sides$to)
  at <- order(c(down, up))
  features <- c(if_else(sloped, paste("down", sides$feature), sides$feature)[down], if_else(sloped, paste("up", sides$feature), sides$feature)[up])
  crossings <- c(paste(sides$from[down], sides$to[down], sep = "|"), paste(sides$to[up], sides$from[up], sep = "|"))
  routes <- map$routes
  ranked <- c("road", "track", "railroad")
  rank <- match(case_when(
    routes$type == "road" & routes$state != "open" ~ "track",
    routes$state != "open" ~ NA_character_,
    .default = routes$type
  ), ranked)
  linked <- which(!is.na(routes$from) & !is.na(routes$to) & !is.na(rank))
  best <- map_int(split(rep(rank[linked], 2), c(paste(routes$from[linked], routes$to[linked], sep = "|"), paste(routes$to[linked], routes$from[linked], sep = "|"))), min)
  index <- new.env(parent = emptyenv())
  index$hexes <- map$hexes
  index$sides <- sides
  index$routes <- routes
  index$plain <- !any(grepl("|", c(hexes, sides$from, sides$to, routes$from, routes$to), fixed = TRUE))
  index$rows <- lookup(first, hexes[first])
  marked <- split(features[at], crossings[at])
  index$features <- lookup(marked, names(marked))
  index$best <- lookup(ranked[best], names(best))
  index$near <- new.env(parent = emptyenv())
  index$steps <- new.env(parent = emptyenv())
  index$ways <- new.env(parent = emptyenv())
  index$zones <- new.env(parent = emptyenv())
  index
}

simple_hex <- function(hex) is.character(hex) && length(hex) == 1 && !is.na(hex) && nzchar(hex)

map_row <- function(map, hex, index = map_index(map)) {
  if (!simple_hex(hex)) return(match(hex, map$hexes$hex))
  index$rows[[hex]] %||% NA_integer_
}

map_near <- function(map, hex, index = map_index(map)) {
  if (!simple_hex(hex)) return(intersect(hex_neighbours(hex), map$hexes$hex))
  if (is.null(index$near[[hex]])) index$near[[hex]] <- intersect(hex_neighbours(hex), map$hexes$hex)
  index$near[[hex]]
}

side_features <- function(map, a, b, index = map_index(map)) {
  if (!(index$plain && simple_hex(a) && simple_hex(b))) {
    found <- map$sides |>
      filter((.data$from == a & .data$to == b) | (.data$from == b & .data$to == a)) |>
      transmute(feature = case_when(
        .data$feature %in% c("slope", "escarpment") & .data$from == a ~ paste("down", .data$feature),
        .data$feature %in% c("slope", "escarpment") ~ paste("up", .data$feature),
        .default = .data$feature
      ))
    return(found$feature)
  }
  index$features[[paste(a, b, sep = "|")]] %||% character()
}

best_route <- function(map, a, b, index = map_index(map)) {
  if (index$plain && simple_hex(a) && simple_hex(b)) return(index$best[[paste(a, b, sep = "|")]] %||% "none")
  found <- map$routes |>
    filter((.data$from == a & .data$to == b) | (.data$from == b & .data$to == a)) |>
    mutate(type = case_when(
      .data$type == "road" & .data$state != "open" ~ "track",
      .data$state != "open" ~ NA_character_,
      .default = .data$type
    ))
  for (type in c("road", "track", "railroad")) if (type %in% found$type) return(type)
  "none"
}

#' @rdname campaign_map
#' @export
printed_map <- function(sections = c("A", "B", "C", "D", "E")) {
  hexes <- filter(map_hexes, .data$section %in% .env$sections)
  campaign_map(
    select(hexes, "hex", "terrain", "place", "name", "coastal", "region"),
    filter(map_sides, .data$from %in% hexes$hex | .data$to %in% hexes$hex),
    filter(map_routes, .data$from %in% hexes$hex, .data$to %in% hexes$hex)
  )
}

#' @rdname campaign_map
#' @export
example_map <- function() {
  grid <- expand_grid(row = 18:23, column = 1:10) |>
    mutate(hex = sprintf("C%02d%02d", .data$row, .data$column), terrain = "clear")
  changes <- tribble(
    ~hex, ~terrain, ~place, ~name,
    "C2001", "major city", "major city", "West Town",
    "C2010", "major city", "major city", "East Town",
    "C2006", "clear", "village", "Midway",
    "C2106", "rough", NA, NA,
    "C1904", "gravel", NA, NA,
    "C1905", "salt marsh", NA, NA,
    "C1804", "desert", NA, NA,
    "C2203", "mountain", NA, NA,
    "C2207", "heavy vegetation", NA, NA,
    "C1808", "clear", "bir", "Bir Example"
  )
  hexes <- grid |>
    left_join(changes, by = "hex") |>
    transmute(hex = .data$hex, terrain = coalesce(.data$terrain.y, .data$terrain.x), place = .data$place,
              name = .data$name, coastal = .data$row == 23, region = "example")
  sides <- tribble(
    ~from, ~to, ~feature,
    "C2104", "C2105", "ridge",
    "C1906", "C1907", "wadi",
    "C2107", "C2108", "slope",
    "C2207", "C2208", "escarpment",
    "C1902", "C1903", "minor river",
    "C2004", "C2005", "wadi"
  )
  road <- sprintf("C20%02d", 1:10)
  track <- sprintf("C19%02d", 1:8)
  routes <- bind_rows(
    tibble(from = road[-10], to = road[-1], type = "road"),
    tibble(from = track[-8], to = track[-1], type = "track"),
    tibble(from = "C2207", to = "C2208", type = "track"),
    tibble(from = road[-10], to = road[-1], type = "railroad")
  )
  campaign_map(hexes, sides, routes)
}

#' @rdname campaign_map
#' @export
hex_terrain <- function(map = example_map(), hex = "C2003") {
  found <- map$hexes$terrain[map_row(map, hex_id(hex))]
  if (anyNA(found)) abort(paste0("The map has no hex ", paste(hex[is.na(found)], collapse = ", "), "."))
  found
}

#' @rdname campaign_map
#' @export
hexside <- function(map = example_map(), from = "C2004", to = "C2005") {
  feature <- side_features(map, hex_id(from), hex_id(to))
  tibble::new_tibble(list(feature = feature), nrow = length(feature))
}

#' @rdname campaign_map
#' @export
route_between <- function(map = example_map(), from = "C2002", to = "C2003") {
  best_route(map, hex_id(from), hex_id(to))
}

#' @export
print.sandfront_map <- function(x, ...) {
  cat("<map> ", nrow(x$hexes), " hexes, ", nrow(x$sides), " marked hexsides, ", nrow(x$routes), " route links\n", sep = "")
  invisible(x)
}

is_sea <- function(hex) {
  shores <- which(map_sides$feature == "lake")
  on_map(hex) & !hex %in% c(map_hexes$hex, map_sides$from[shores], map_sides$to[shores])
}
