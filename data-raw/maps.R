library(dplyr)
library(purrr)
library(tidyr)
library(tibble)
library(stringr)

map_dir <- "data-raw/maps"
sections <- c("A", "B", "C", "D", "E")

hex_codes <- c(c = "clear", g = "gravel", r = "rough", m = "mountain", d = "desert", a = "salt marsh",
               v = "desert", l = "delta", s = "sea")
side_codes <- c(E = "escarpment", L = "slope", R = "ridge", W = "wadi", V = "major river", N = "minor river")
route_codes <- list(r = "road", t = "track", a = "railroad", b = c("road", "railroad"), c = c("track", "railroad"))

read_lines_checked <- function(file) {
  lines <- readLines(file.path(map_dir, file))
  body <- str_remove(lines, " \\|\\d+$")
  sums <- as.integer(str_extract(lines, "\\d+$"))
  stopifnot(all(map_int(body, \(x) sum(utf8ToInt(x)) %% 97L) == sums))
  body
}

read_hexes <- function(section = "A") {
  body <- read_lines_checked(paste0(section, "_hex.txt"))
  tibble(row = as.integer(str_sub(body, 1, 2)), cells = str_remove_all(str_sub(body, 4), " ")) |>
    mutate(code = str_split(.data$cells, "")) |>
    unnest_longer("code", indices_to = "column") |>
    filter(.data$code != ".") |>
    transmute(section = section, row = .data$row, column = .data$column, code = .data$code)
}

read_edges <- function(section = "A") {
  body <- read_lines_checked(paste0(section, "_edge.txt"))
  token <- unlist(str_split(str_squish(body), " "))
  tibble(
    section = section,
    row = as.integer(str_sub(token, 1, 2)),
    column = as.integer(str_sub(token, 3, 4)),
    direction = as.integer(str_sub(token, 5, 5)),
    side = str_sub(token, 6, 6),
    route = str_sub(token, 7, 7)
  ) |>
    mutate(
      shift = as.integer(.data$row %% 2 == 0),
      row_to = .data$row + as.integer(.data$direction > 0),
      column_to = case_when(
        .data$direction == 0 ~ .data$column + 1L,
        .data$direction == 1 ~ .data$column + .data$shift,
        .default = .data$column + .data$shift - 1L
      )
    )
}

joined_name <- function(section, row, column) {
  x <- 33L * (match(section, LETTERS) - 1L) + column
  part <- pmin(pmax((x - 1L) %/% 33L, 0L), 4L)
  sprintf("%s%02d%02d", LETTERS[part + 1L], row, x - 33L * part)
}

neighbour_names <- function(section, row, column) {
  shift <- as.integer(row %% 2 == 0)
  list(
    joined_name(section, row, column + 1L), joined_name(section, row, column - 1L),
    joined_name(section, row + 1L, column + shift), joined_name(section, row + 1L, column + shift - 1L),
    joined_name(section, row - 1L, column + shift), joined_name(section, row - 1L, column + shift - 1L)
  )
}

raw_hexes <- map(sections, read_hexes) |>
  list_rbind() |>
  filter(!(.data$section == "A" & .data$row >= 53 & .data$column <= 8)) |>
  filter(!(.data$section == "A" & ((.data$row == 57 & .data$column %in% c(15, 21)) | (.data$row == 59 & .data$column == 15)))) |>
  mutate(
    code = if_else(.data$section != "E" & str_to_lower(.data$code) == "l", "d", .data$code),
    hex = joined_name(.data$section, .data$row, .data$column),
    terrain = unname(hex_codes[str_to_lower(.data$code)]),
    water_in_hex = .data$code != str_to_lower(.data$code)
  ) |>
  distinct(.data$hex, .keep_all = TRUE)

sea <- filter(raw_hexes, .data$terrain == "sea")$hex
land <- filter(raw_hexes, .data$terrain != "sea")

beside_sea <- neighbour_names(land$section, land$row, land$column) |>
  map(\(n) n %in% sea) |>
  reduce(`|`)

load("data/locations.rda")
named <- locations |>
  transmute(name = .data$place, major_city = .data$major_city, port = .data$port, hex = .data$hex) |>
  unnest_longer("hex") |>
  filter(str_detect(.data$hex, "^[A-E]\\d{4}$")) |>
  mutate(hex = joined_name(str_sub(.data$hex, 1, 1), as.integer(str_sub(.data$hex, 2, 3)), as.integer(str_sub(.data$hex, 4, 5)))) |>
  distinct(.data$hex, .keep_all = TRUE)

map_hexes <- land |>
  mutate(coastal = .data$water_in_hex & beside_sea) |>
  left_join(named, by = "hex") |>
  transmute(
    hex = .data$hex,
    terrain = if_else(.data$major_city %in% TRUE, "major city", .data$terrain),
    place = case_when(
      .data$major_city %in% TRUE ~ "major city",
      str_detect(.data$name, "^Bir ") ~ "bir",
      .default = NA_character_
    ),
    name = .data$name,
    coastal = .data$coastal | (.data$port %in% TRUE),
    region = case_when(str_sub(.data$hex, 1, 1) %in% c("A", "B") ~ "Libya",
                       str_sub(.data$hex, 1, 1) %in% c("D", "E") ~ "Egypt",
                       .default = NA_character_),
    section = .data$section,
    scan_terrain = .data$terrain,
    scan_coastal = .data$coastal
  )

edges <- map(sections, read_edges) |>
  list_rbind() |>
  mutate(a = joined_name(.data$section, .data$row, .data$column),
         b = joined_name(.data$section, .data$row_to, .data$column_to)) |>
  filter(.data$a %in% map_hexes$hex, .data$b %in% map_hexes$hex)

map_sides <- edges |>
  filter(.data$side != "n") |>
  transmute(
    from = if_else(.data$side %in% c("e", "l"), .data$b, .data$a),
    to = if_else(.data$side %in% c("e", "l"), .data$a, .data$b),
    feature = unname(side_codes[str_to_upper(.data$side)])
  ) |>
  distinct(pmin(.data$from, .data$to), pmax(.data$from, .data$to), .keep_all = TRUE) |>
  select("from", "to", "feature")

path_types <- tribble(
  ~word, ~type, ~state,
  "road", "road", "open",
  "railroad", "railroad", "open",
  "unfinished_road", "road", "unbuilt",
  "dashedroad", "road", "unbuilt",
  "unfinished_railroad", "railroad", "unbuilt"
)

read_paths <- function(section = "A") {
  lines <- str_squish(readLines(file.path(map_dir, paste0(section, "_paths.txt"))))
  lines <- lines[nzchar(lines)]
  map(lines, \(line) {
    part <- str_split_1(line, " ")
    hex <- joined_name(str_sub(part[-1], 1, 1), as.integer(str_sub(part[-1], 2, 3)), as.integer(str_sub(part[-1], 4, 5)))
    tibble(word = part[1], from = head(hex, -1), to = tail(hex, -1))
  }) |>
    list_rbind()
}

pair_key <- function(from, to) paste(pmin(from, to), pmax(from, to))

traced <- map(sections, read_paths) |>
  list_rbind() |>
  left_join(path_types, by = "word") |>
  filter(.data$from %in% map_hexes$hex, .data$to %in% map_hexes$hex) |>
  arrange(.data$state != "open") |>
  distinct(pair_key(.data$from, .data$to), .data$type, .keep_all = TRUE) |>
  select("from", "to", "type", "state")

scanned_tracks <- edges |>
  filter(.data$route %in% c("t", "c")) |>
  transmute(from = .data$a, to = .data$b, type = "track", state = "open") |>
  filter(!pair_key(.data$from, .data$to) %in% pair_key(traced$from, traced$to)) |>
  distinct(pair_key(.data$from, .data$to), .keep_all = TRUE) |>
  select("from", "to", "type", "state")

map_routes <- bind_rows(traced, scanned_tracks)

save(map_hexes, file = "data/map_hexes.rda", compress = "xz")
save(map_sides, file = "data/map_sides.rda", compress = "xz")
save(map_routes, file = "data/map_routes.rda", compress = "xz")
