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
    filter(.data$code != ".", .data$column < 34 | .data$row %% 2 == 1) |>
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

read_records <- function(suffix, fields) {
  map(sections, \(section) {
    file <- file.path(map_dir, paste0(section, "_", suffix, ".txt"))
    if (!file.exists(file)) return(NULL)
    lines <- str_squish(readLines(file))
    tibble(line = lines[nzchar(lines)])
  }) |>
    list_rbind() |>
    separate_wider_delim("line", " ", names = fields, too_many = "merge", too_few = "align_start")
}

sheet_name <- function(hex) joined_name(str_sub(hex, 1, 1), as.integer(str_sub(hex, 2, 3)), as.integer(str_sub(hex, 4, 5)))

terrain_fixes <- read_records("terrain_fix", c("printed", "terrain")) |>
  mutate(doubt = str_detect(.data$terrain, " \\?$"), terrain = str_remove(.data$terrain, " \\?$"), lake = .data$terrain == "lake",
         terrain = if_else(.data$terrain == "lake", "sea", .data$terrain), hex = sheet_name(.data$printed)) |>
  distinct(.data$hex, .keep_all = TRUE)

raw_hexes <- raw_hexes |>
  mutate(doubt = FALSE) |>
  rows_upsert(
    terrain_fixes |>
      transmute(hex = .data$hex, terrain = .data$terrain, doubt = .data$doubt, section = str_sub(.data$printed, 1, 1),
                row = as.integer(str_sub(.data$printed, 2, 3)), column = as.integer(str_sub(.data$printed, 4, 5))),
    by = "hex"
  ) |>
  mutate(water_in_hex = coalesce(.data$water_in_hex, TRUE))

sea <- filter(raw_hexes, .data$terrain == "sea")$hex
open_sea <- setdiff(sea, terrain_fixes$hex[terrain_fixes$lake])
land <- filter(raw_hexes, .data$terrain != "sea")

beside_sea <- neighbour_names(land$section, land$row, land$column) |>
  map(\(n) n %in% open_sea) |>
  reduce(`|`)

load("data/locations.rda")
named <- locations |>
  transmute(name = .data$place, major_city = .data$major_city, port = .data$port, hex = .data$hex) |>
  unnest_longer("hex") |>
  filter(str_detect(.data$hex, "^[A-E]\\d{4}$")) |>
  mutate(hex = joined_name(str_sub(.data$hex, 1, 1), as.integer(str_sub(.data$hex, 2, 3)), as.integer(str_sub(.data$hex, 4, 5)))) |>
  distinct(.data$hex, .keep_all = TRUE)

printed_places <- read_records("places", c("printed", "kind", "printed_name")) |>
  mutate(hex = sheet_name(.data$printed), printed_name = na_if(.data$printed_name, "-")) |>
  arrange(is.na(.data$printed_name)) |>
  distinct(.data$hex, .keep_all = TRUE) |>
  select("hex", "kind", "printed_name")

printed_coast <- map(sections, \(section) unlist(str_split(readLines(file.path(map_dir, paste0(section, "_coast.txt"))), " "))) |> unlist()

map_hexes <- land |>
  mutate(scan_terrain = .data$terrain, scan_coastal = .data$water_in_hex & beside_sea, coastal = .data$hex %in% printed_coast) |>
  left_join(named, by = "hex") |>
  left_join(printed_places, by = "hex") |>
  transmute(
    hex = .data$hex,
    terrain = if_else(.data$major_city %in% TRUE, "major city", .data$terrain),
    place = case_when(
      .data$major_city %in% TRUE ~ "major city",
      .data$kind %in% c("village", "bir", "oasis") ~ .data$kind,
      str_detect(.data$name, "^Bir ") ~ "bir",
      .default = NA_character_
    ),
    name = coalesce(.data$name, .data$printed_name),
    printed_name = .data$printed_name,
    black_dot = .data$kind %in% "blackdot",
    doubt = .data$doubt,
    coastal = .data$coastal | (.data$port %in% TRUE),
    region = case_when(str_sub(.data$hex, 1, 1) %in% c("A", "B") ~ "Libya",
                       str_sub(.data$hex, 1, 1) %in% c("D", "E") ~ "Egypt",
                       .default = NA_character_),
    section = .data$section,
    scan_terrain = .data$scan_terrain,
    scan_coastal = .data$scan_coastal
  )

edges <- map(sections, read_edges) |>
  list_rbind() |>
  mutate(a = joined_name(.data$section, .data$row, .data$column),
         b = joined_name(.data$section, .data$row_to, .data$column_to)) |>
  filter(.data$a %in% map_hexes$hex, .data$b %in% map_hexes$hex)

side_fixes <- read_records("sides_fix", c("action", "rest")) |>
  mutate(
    feature = str_extract(.data$rest, "^(major river|minor river|ridge|slope|escarpment|wadi|sea)"),
    hexes = str_extract_all(.data$rest, "[A-E]\\d{4}"),
    from = sheet_name(map_chr(.data$hexes, 1)), to = sheet_name(map_chr(.data$hexes, 2))
  )

rivers <- read_records("rivers", c("class", "a", "b")) |>
  transmute(from = sheet_name(.data$a), to = sheet_name(.data$b),
            feature = unname(c(major = "major river", minor = "minor river", lake = "lake")[.data$class]))

pair_key <- function(from, to) paste(pmin(from, to), pmax(from, to))

scanned_sides <- edges |>
  filter(.data$side != "n") |>
  transmute(
    from = if_else(.data$side %in% c("e", "l"), .data$b, .data$a),
    to = if_else(.data$side %in% c("e", "l"), .data$a, .data$b),
    feature = unname(side_codes[str_to_upper(.data$side)])
  ) |>
  filter(!(str_detect(.data$feature, "river") & str_sub(.data$from, 1, 1) %in% c("D", "E") & str_sub(.data$to, 1, 1) %in% c("D", "E") & (str_sub(.data$from, 1, 1) == "E" | str_sub(.data$to, 1, 1) == "E")))

map_sides <- bind_rows(
  filter(side_fixes, .data$action == "set") |> select("from", "to", "feature"),
  rivers,
  filter(scanned_sides, !pair_key(.data$from, .data$to) %in% pair_key(side_fixes$from, side_fixes$to))
) |>
  filter(.data$from %in% c(map_hexes$hex, sea), .data$to %in% c(map_hexes$hex, sea),
         .data$from %in% map_hexes$hex | .data$to %in% map_hexes$hex) |>
  distinct(pair_key(.data$from, .data$to), .data$feature, .keep_all = TRUE) |>
  select("from", "to", "feature")

path_types <- tribble(
  ~word, ~type, ~state,
  "road", "road", "open",
  "railroad", "railroad", "open",
  "unfinished_road", "road", "unbuilt",
  "dashedroad", "road", "unbuilt",
  "unfinished_railroad", "railroad", "unbuilt"
)

read_paths <- function(section = "A", suffix = "paths") {
  lines <- str_squish(readLines(file.path(map_dir, paste0(section, "_", suffix, ".txt"))))
  lines <- lines[nzchar(lines)]
  map(lines, \(line) {
    part <- str_split_1(line, " ")
    hex <- joined_name(str_sub(part[-1], 1, 1), as.integer(str_sub(part[-1], 2, 3)), as.integer(str_sub(part[-1], 4, 5)))
    tibble(word = part[1], from = head(hex, -1), to = tail(hex, -1))
  }) |>
    list_rbind()
}

traced <- map(sections, read_paths) |>
  list_rbind() |>
  left_join(path_types, by = "word") |>
  filter(.data$from %in% map_hexes$hex, .data$to %in% map_hexes$hex) |>
  arrange(.data$state != "open") |>
  distinct(pair_key(.data$from, .data$to), .data$type, .keep_all = TRUE) |>
  select("from", "to", "type", "state")

tracks <- map(sections, read_paths, suffix = "tracks") |>
  list_rbind() |>
  transmute(from = .data$from, to = .data$to, type = "track", state = "open") |>
  filter(.data$from %in% map_hexes$hex, .data$to %in% map_hexes$hex) |>
  filter(!pair_key(.data$from, .data$to) %in% pair_key(traced$from, traced$to)[traced$type == "road" & traced$state == "open"]) |>
  distinct(pair_key(.data$from, .data$to), .keep_all = TRUE) |>
  select("from", "to", "type", "state")

map_routes <- bind_rows(traced, tracks)

border <- read_records("border", c("a", "b")) |>
  transmute(key = pair_key(sheet_name(.data$a), sheet_name(.data$b)))

west_of_border <- function(hexes = map_hexes, start = "C0101") {
  inside <- hexes$hex[str_sub(hexes$hex, 1, 1) == "C"]
  reached <- start
  front <- start
  while (length(front) > 0) {
    row <- as.integer(str_sub(front, 2, 3))
    column <- as.integer(str_sub(front, 4, 5))
    section <- str_sub(front, 1, 1)
    steps <- map(neighbour_names(section, row, column), \(to) tibble(from = front, to = to)) |> list_rbind()
    steps <- filter(steps, .data$to %in% inside, !.data$to %in% reached, !pair_key(.data$from, .data$to) %in% border$key)
    front <- unique(steps$to)
    reached <- c(reached, front)
  }
  reached
}

libya <- west_of_border()
map_hexes <- mutate(map_hexes, region = case_when(
  str_sub(.data$hex, 1, 1) %in% c("A", "B") | .data$hex %in% libya ~ "Libya",
  .default = "Egypt"
))

save(map_hexes, file = "data/map_hexes.rda", compress = "xz")
save(map_sides, file = "data/map_sides.rda", compress = "xz")
save(map_routes, file = "data/map_routes.rda", compress = "xz")
