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
  known <- str_detect(hex, "^[A-E]\\d{4}$") %in% TRUE
  out <- hex
  if (any(known)) {
    p <- hex_xy(hex[known])
    out[known] <- hex_name(p$x, p$y)
  }
  out
}

#' @rdname campaign_map
#' @export
printed_map <- function(sections = c("A", "B", "C", "D", "E")) {
  hexes <- filter(map_hexes, .data$section %in% .env$sections)
  campaign_map(
    select(hexes, "hex", "terrain", "place", "name", "coastal", "region"),
    filter(map_sides, .data$from %in% hexes$hex, .data$to %in% hexes$hex),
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
  found <- map$hexes$terrain[match(hex_id(hex), map$hexes$hex)]
  if (anyNA(found)) abort(paste0("The map has no hex ", paste(hex[is.na(found)], collapse = ", "), "."))
  found
}

#' @rdname campaign_map
#' @export
hexside <- function(map = example_map(), from = "C2004", to = "C2005") {
  a <- hex_id(from)
  b <- hex_id(to)
  map$sides |>
    filter((.data$from == a & .data$to == b) | (.data$from == b & .data$to == a)) |>
    transmute(feature = case_when(
      .data$feature %in% c("slope", "escarpment") & .data$from == a ~ paste("down", .data$feature),
      .data$feature %in% c("slope", "escarpment") ~ paste("up", .data$feature),
      .default = .data$feature
    ))
}

#' @rdname campaign_map
#' @export
route_between <- function(map = example_map(), from = "C2002", to = "C2003") {
  a <- hex_id(from)
  b <- hex_id(to)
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

#' @export
print.sandfront_map <- function(x, ...) {
  cat("<map> ", nrow(x$hexes), " hexes, ", nrow(x$sides), " marked hexsides, ", nrow(x$routes), " route links\n", sep = "")
  invisible(x)
}
