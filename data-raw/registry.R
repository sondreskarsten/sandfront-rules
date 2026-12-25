sentence_source <- as_tibble(read.csv("data-raw/map/sentence_map.csv", colClasses = "character", na.strings = character(), encoding = "UTF-8"))

sentences <- sentence_source |>
  mutate(order = row_number()) |>
  group_by(rule_id) |>
  mutate(sentence = row_number()) |>
  ungroup() |>
  transmute(
    sentence_id = paste0(rule_id, "#", sentence),
    rule_id,
    sentence,
    printed_n = as.integer(n),
    section = suppressWarnings(as.integer(str_extract(rule_id, "^\\d+(?=\\.)"))),
    kind,
    meaning,
    values = na_if(values, ""),
    in_extraction,
    issue = na_if(issue, "")
  )

pair_table <- function(x) {
  parts <- str_split(x, ";\\s*")[[1]]
  parts <- parts[str_detect(parts, "=")]
  tibble(key = str_squish(str_extract(parts, "^[^=]+")), value = str_squish(str_remove(parts, "^[^=]+=")))
}

sentence_values <- sentences |>
  filter(!is.na(values)) |>
  mutate(pairs = map(values, pair_table)) |>
  select(sentence_id, rule_id, kind, pairs) |>
  unnest(pairs)

examples <- sentences |>
  filter(kind == "example") |>
  left_join(count(sentence_values, sentence_id, name = "figures"), by = "sentence_id") |>
  mutate(figures = coalesce(figures, 0L)) |>
  select(sentence_id, rule_id, meaning, values, figures)

printed_refs <- sentence_values |>
  filter(str_detect(key, "^(printed_)?refs?$")) |>
  mutate(to = str_extract_all(value, "\\d{1,2}\\.\\d{1,2}")) |>
  unnest(to) |>
  transmute(from = rule_id, to, source = "printed", sentence_id)

used_refs <- rules |>
  select(from = id, to = refs) |>
  unnest(to) |>
  mutate(source = "used", sentence_id = NA_character_)

rule_references <- bind_rows(printed_refs, used_refs) |>
  distinct(from, to, source, .keep_all = TRUE) |>
  group_by(from, to) |>
  mutate(status = case_when(n() == 2 ~ "printed and used", source == "printed" ~ "printed only", .default = "used only")) |>
  ungroup() |>
  distinct(from, to, status) |>
  arrange(from, to)

probe <- as_tibble(read.csv("data-raw/map/probe_resolutions.csv", colClasses = "character", na.strings = character(), encoding = "UTF-8"))

resolutions <- probe |>
  transmute(point = id, source, allocation, resolution, evidence = tag, basis)

open_points <- open_points |>
  left_join(probe |> filter(str_detect(id, "^F\\d+$")) |> select(flag = id, allocation, resolution, probe_tag = tag), by = "flag") |>
  mutate(status = coalesce(status, probe_tag)) |>
  select(-probe_tag)

source_files <- list.files("R", "\\.R$", full.names = TRUE)
case_pattern <- "(?<![\\d.])\\d{1,2}\\.\\d{1,2}(?![\\d.])"

function_cases <- map(source_files, \(file) {
  lines <- readLines(file)
  starts <- which(str_detect(lines, "^[A-Za-z_][A-Za-z0-9_.]* <- function"))
  if (length(starts) == 0) return(NULL)
  ends <- c(starts[-1] - 1, length(lines))
  map2(starts, ends, \(a, b) {
    doc <- a - 1
    while (doc >= 1 && str_detect(lines[doc], "^#'")) doc <- doc - 1
    block <- lines[(doc + 1):b]
    tibble(
      fn = str_extract(lines[a], "^[A-Za-z_][A-Za-z0-9_.]*"),
      file = basename(file),
      id = unique(unlist(str_extract_all(block, case_pattern)))
    )
  }) |> list_rbind()
}) |>
  list_rbind() |>
  semi_join(rules, by = "id")

chart_cases <- tibble(id = names(charts), fn = "chart", file = "rulebook.R")

rule_coverage <- rules |>
  select(id, section, title) |>
  left_join(
    bind_rows(function_cases, chart_cases) |> group_by(id) |> summarise(functions = list(sort(unique(fn))), .groups = "drop"),
    by = "id"
  ) |>
  mutate(functions = map(functions, \(f) f %||% character()), n_functions = lengths(functions))

rule_kinds <- c("rule", "procedure", "definition", "chart note", "footnote")
covered <- rule_coverage$id[rule_coverage$n_functions > 0]
sentences <- sentences |>
  mutate(disposition = case_when(
    !kind %in% c(rule_kinds, "example", "cross-reference") ~ "not a rule",
    kind == "cross-reference" ~ "reference",
    kind == "example" ~ "example",
    rule_id %in% covered ~ "cited",
    .default = "open"
  ))

test_titles <- list.files("tests/testthat", "^test-.*\\.R$", full.names = TRUE) |>
  map(\(file) str_match(readLines(file), "test_that\\(\"(.*)\",")[, 2]) |>
  unlist()
tested_ids <- unlist(str_extract_all(test_titles[!is.na(test_titles)], "\\d+\\.\\d+#\\d+"))
sentences <- mutate(sentences, tested = sentence_id %in% tested_ids)

chart_aliases <- tibble(alias = c("54.13", "58.5", "32.59"), chart = c("54.12", "58.44", "58.44")) |>
  filter(chart %in% names(charts))

sequence_steps <- source("data-raw/sequence.R")$value
